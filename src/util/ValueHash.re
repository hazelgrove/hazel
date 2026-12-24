/* A Merkle hash of an immutable OCaml value, by its runtime structure,
   remembered per object in a JS WeakMap: two values built the same way,
   ids and all, hash alike, and two values that hash alike are built the
   same way, but for two 32-bit hashes colliding together. A number that
   is not a small integer hashes by its 64 bits, the way Equality compares
   float literals (FloatUtil.same): 0.0 and -0.0 hash apart, every NaN
   alike.
   Hashing a value costs a walk of the parts not seen before; asking again
   about an object already hashed is one lookup. The walk keeps its own
   stack, so a value of any depth (a list of any length) has a hash.

   What it is for: recognizing that two terms are identical without
   walking them, where they come from different places -- the eval
   worker's cached elaboration and the one in a new request, unmarshaled
   into fresh objects every time. Identical terms are equal under any of
   Equality's settings, so `same` can short-circuit a structural
   comparison; see Equality.equality's ~hash_shortcut.

   It assumes the value is not mutated after it is hashed (terms are
   immutable). A value it cannot hash soundly -- a function, a lazy value
   not yet forced, an object with no printed form, a cycle -- has no hash,
   and `same` answers false, so callers compare as before. */
open Js_of_ocaml;

let impl: Lazy.t(Js.Unsafe.any) =
  lazy(
    Js.Unsafe.js_expr(
      {js|(function () {
  const memo = new WeakMap();
  const BUSY = {}, NONE = {};
  const bits = new DataView(new ArrayBuffer(8));
  /* The blocks being walked, innermost last: each block, the next field
     to mix in, and its hash so far. An explicit stack, not recursion, so
     that a value of any depth has a hash (an OCaml list is one block per
     cell). Each is marked BUSY in memo while it is on the stack. */
  const stack = [];
  /* After an exception (a custom value's printed form throwing), clear
     the walk's BUSY marks: left BUSY, they would read as a cycle and never
     get a hash. */
  const unwind = () => {
    for (const f of stack) memo.delete(f.v);
    stack.length = 0;
  };
  const fnv = (s, a, b) => {
    for (let i = 0; i < s.length; i++) {
      const c = s.charCodeAt(i);
      a = Math.imul(a ^ c, 16777619);
      b = Math.imul(b + c, 2654435761) ^ (b >>> 13);
    }
    return [a >>> 0, b >>> 0];
  };
  /* A finalizer per lane after each step. An xor and a multiply alone
     carry a difference only toward the high bits, so two parts that
     differ in the same high bit could cancel: (1, 1, 1) and
     (1 lxor 1 lsl 30, 1 lxor 1 lsl 30, 1) hashed alike. The shifts bring
     the high bits back down, so every bit of a part reaches every bit of
     the state. (Murmur3's fmix32, and lowbias32 for the second lane.) */
  const fin0 = h => {
    h ^= h >>> 16; h = Math.imul(h, 0x85ebca6b);
    h ^= h >>> 13; h = Math.imul(h, 0xc2b2ae35);
    return (h ^ (h >>> 16)) >>> 0;
  };
  const fin1 = h => {
    h ^= h >>> 16; h = Math.imul(h, 0x7feb352d);
    h ^= h >>> 15; h = Math.imul(h, 0x846ca68b);
    return (h ^ (h >>> 16)) >>> 0;
  };
  const mix = (h, x, y) => {
    h[0] = fin0(Math.imul(h[0] ^ x, 16777619));
    h[1] = fin1(Math.imul(h[1] ^ y, 2246822519) + 0x9e3779b9);
  };
  /* A block not yet hashed, pushed onto the stack to be walked. */
  const PUSHED = {};
  /* One value met by the walk: its hash when that is known at once (a
     leaf, or an object hashed before), null when it has none, or PUSHED
     for a block, whose fields the walk then mixes in. */
  const enter = v => {
    switch (typeof v) {
      case "number":
        if (Number.isInteger(v) && Math.abs(v) < 2147483648 && !Object.is(v, -0))
          return [(v ^ 0x5bd1e995) >>> 0, Math.imul(v, 0x27d4eb2d) >>> 0];
        /* any other number by its 64 bits, as FloatUtil.same compares
           floats: 0.0 and -0.0 differ (1.0 /. x tells them apart) */
        if (v !== v) return fnv("fNaN", 0x811c9dc5, 7); /* one NaN, as there */
        bits.setFloat64(0, v);
        return fnv("f" + bits.getUint32(0) + ":" + bits.getUint32(4), 0x811c9dc5, 7);
      case "string": return fnv(v, 0x811c9dc5 ^ 0x51, 0x2545f491);
      case "boolean": return v ? [1, 3] : [2, 5];
      case "bigint": return fnv("n" + v, 3, 11);
      case "undefined": return [7, 13];
      case "object": {
        if (v === null) return [17, 19];
        const m = memo.get(v);
        if (m === BUSY || m === NONE) return null; /* a cycle, or no hash */
        if (m !== undefined) return m;
        if (Array.isArray(v)) {
          /* an OCaml block: [tag, field, ...]; an unforced lazy holds a
             function, which has no hash */
          memo.set(v, BUSY);
          stack.push({v, i: 0, h: [0x9747b28c ^ v.length, 0x85ebca6b ^ v.length]});
          return PUSHED;
        }
        /* bytes, big integers and other custom values: by their printed
           form and kind, or not at all */
        if (typeof v.toString !== "function" || v.toString === Object.prototype.toString) { memo.set(v, NONE); return null; }
        const kind = v.constructor && v.constructor.name ? v.constructor.name : "?";
        const h = fnv(kind + ":" + String(v), 0x165667b1, 0xc2b2ae35);
        memo.set(v, h);
        return h;
      }
      default: return null; /* functions, symbols */
    }
  };
  /* A post-order walk: a block's hash is remembered when its last field
     is mixed in, then mixed into the block below it. A part with no hash
     leaves every block on the stack, which contains it, with none. */
  const hash = v => {
    const r = enter(v);
    if (r !== PUSHED) return r;
    for (;;) {
      const f = stack[stack.length - 1];
      if (f.i < f.v.length) {
        const c = enter(f.v[f.i++]);
        if (c === null) {
          for (const g of stack) memo.set(g.v, NONE);
          stack.length = 0;
          return null;
        }
        if (c !== PUSHED) mix(f.h, c[0], c[1]);
      } else {
        stack.pop();
        memo.set(f.v, f.h);
        if (stack.length === 0) return f.h;
        mix(stack[stack.length - 1].h, f.h[0], f.h[1]);
      }
    }
  };
  const same = (a, b) => {
    try {
      const x = hash(a), y = hash(b);
      return x !== null && y !== null && x[0] === y[0] && x[1] === y[1];
    } catch (_) {
      unwind();
      return false; /* a printed form threw: compare as before */
    }
  };
  /* the hash itself, for hash_of: null when the value has none */
  same.hash = v => { try { return hash(v); } catch (_) { unwind(); return null; } };
  return same;
})()|js},
    )
  );

/* Whether two values are built the same way, by their hashes. False when
   either has no hash: the caller then compares them itself. The same
   block is built the same way; the same number is not, for JS's `===`
   takes 0.0 for -0.0, so numbers go to the hash. */
let same = (a: 'a, b: 'a): bool =>
  phys_equal(a, b)
  && Obj.is_block(Obj.repr(a))
  || Js.to_bool(
       Js.Unsafe.fun_call(
         Lazy.force(impl),
         [|Js.Unsafe.inject(a), Js.Unsafe.inject(b)|],
       ),
     );

/* A value's hash, its two 32-bit lanes, or None when it has none: for the
   census in Test_ValueHash, which groups a corpus's subterms by hash. */
let hash_of = (a: 'a): option((int, int)) => {
  let h: Js.Unsafe.any =
    Js.Unsafe.fun_call(
      Js.Unsafe.get(Lazy.force(impl), "hash"),
      [|Js.Unsafe.inject(a)|],
    );
  if (Js.Unsafe.equals(h, Js.null)) {
    None;
  } else {
    let lane = i => int_of_float(Js.float_of_number(Js.Unsafe.get(h, i)));
    Some((lane(0), lane(1)));
  };
};

/* Answers remembered for pairs of objects, by the identity of both: for a
   comparison of immutable values that would otherwise be repeated on the
   same pair. One answer per left object (the last pair asked about),
   held weakly. Values that are not objects (numbers, strings) are not
   remembered. */
module Pairs = {
  type t = Js.Unsafe.any;
  let create = (): t =>
    Js.Unsafe.new_obj(Js.Unsafe.get(Js.Unsafe.global, "WeakMap"), [||]);
  let find_impl: Lazy.t(Js.Unsafe.any) =
    lazy(
      Js.Unsafe.js_expr(
        {js|(function (m, a, b) {
  if (typeof a !== "object" || a === null) return -1;
  const e = m.get(a);
  return e !== undefined && e[0] === b ? e[1] : -1;
})|js},
      )
    );
  let add_impl: Lazy.t(Js.Unsafe.any) =
    lazy(
      Js.Unsafe.js_expr(
        {js|(function (m, a, b, r) {
  if (typeof a === "object" && a !== null) m.set(a, [b, r]);
})|js},
      )
    );
  let find = (m: t, a: 'a, b: 'a): option(bool) =>
    switch (
      Js.Unsafe.fun_call(
        Lazy.force(find_impl),
        [|m, Js.Unsafe.inject(a), Js.Unsafe.inject(b)|],
      )
    ) {
    | (-1) => None
    | r => Some(r == 1)
    };
  let add = (m: t, a: 'a, b: 'a, r: bool): unit =>
    Js.Unsafe.fun_call(
      Lazy.force(add_impl),
      [|
        m,
        Js.Unsafe.inject(a),
        Js.Unsafe.inject(b),
        Js.Unsafe.inject(r ? 1 : 0),
      |],
    );
};
