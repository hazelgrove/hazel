/* A Merkle hash of a type: computed from its constructor and its children's
   hashes, ignoring ids, so two copies of the same type hash alike. Each type
   object's hash is remembered in a table by the object itself, so
   asking again about an object already seen is one lookup, and a type built
   from parts already seen costs only its new nodes.

   What it is for: answering a question about two types -- is_consistent,
   say -- once per pair of types, however many copies of them come by. The
   evaluator asks is_consistent of a constructor's own sum type against the
   type it is ascribed, for every constructor application it ascribes, every
   step; the two are copies of the same sum type. On the livelits branch,
   whose Html views are trees of such applications, the answers were 88% of
   a click on a drawing editor in Firefox.

   Three 30-bit lanes make the key, about 90 bits: two different types
   sharing one is negligible at any size, and the price of it would be one
   wrong cached answer to a question about those two types. Each lane runs
   its own finalizer after every step, so a difference in any bit of a part
   reaches every bit of the lane, and two parts that differ the same way
   cannot cancel. (With a multiply alone, a difference only moved toward
   the high bits: two of three parts flipped in bit 28 or 29 hashed alike.)
   The lanes are independent only above the leaves: a leaf is one int, and
   all three lanes are derived from it (of_int). Names become leaves by
   interning (of_string), so source text cannot choose them.

   A type holding an expression, a signature as written or projector data gets no hash
   (None), and callers then compute as if there were no cache. Binder names
   count, so alpha-equivalent types hash differently: a missed reuse, never a
   wrong one. The explicit dynamic type counts. Hole provenance does not count, nor what its hole holds,
   which can be an expression; callers whose answer depends on it must not use
   this, or ask TermBase.holds_other_terms. */
type t = (int, int, int);

let mask = 0x3FFFFFFF;
/* A 30-bit finalizer, the shape of Murmur3's fmix32: the xor-shifts bring
   the high bits down and the odd multiplies carry them up. Every step is
   invertible, so no two inputs meet. The products are taken mod 2^30, the
   same in native code and under js_of_ocaml, whose ints are 32 bits. */
let fin = (k1: int, k2: int, h: int): int => {
  let h = h lxor h lsr 15;
  let h = h * k1 land mask;
  let h = h lxor h lsr 13;
  let h = h * k2 land mask;
  h lxor h lsr 16;
};
let fin0 = fin(0x05ebca6b, 0x02b2ae35);
let fin1 = fin(0x3feb352d, 0x046ca68b);
let fin2 = fin(0x27d4eb2d, 0x165667b1);
let mix = ((a, b, c): t, (x, y, z): t): t => (
  fin0(a lxor x),
  fin1(b lxor y),
  fin2(c lxor z),
);
/* A leaf: all three lanes from one 30-bit int, each lane a bijection of
   it, so two leaves meet only if their ints do. */
let of_int = (n: int): t => (
  fin0(n land mask),
  fin1(n lxor 0x2545f491 land mask),
  fin2(n lxor 0x1e3779b9 land mask),
);
/* (Cyrus's review of #2661: names hashed by Stdlib.Hashtbl.hash, Murmur3's
   block mix, under three seeds, could be made to collide on purpose, since
   Murmur3's differentials hold for every seed; a pair of constructor names
   found in a minute made a failing cast pass) each name is interned: the
   first time it is seen, a number of its own, from 2^20 up so no tag
   (n * 1009 + 17, n small) meets one; and the number hashed as an int. */
let new_strings = () => Hashtbl.create(~size=256, (module String));
let new_tyvars = () => Hashtbl.create(~size=256, (module TyVar));
let interned: ref(Hashtbl.t(string, int)) = ref(new_strings());
let interned_tyvars: ref(Hashtbl.t(TyVar.t, int)) = ref(new_tyvars());
/* Keep counting across resets so old cache keys miss. This does not
   cover sessions spanning 2^30 allocations: of_int masks off the high
   bits, and answers from before rollover could still be cached. */
let next_number = ref(0x100000);
let number = (table: ref(Hashtbl.t('name, int)), name: 'name): t =>
  of_int(
    Hashtbl.find_or_add(
      table^,
      name,
      ~default=() => {
        let n = next_number^;
        next_number := n + 1;
        n;
      },
    ),
  );
let of_string: string => t = number(interned);
let of_tyvar: TyVar.t => t = number(interned_tyvars);
let tag = (n: int): t => of_int(n * 1009 + 17);
/* The fold starts from the tag and the number of parts, so two arities are
   apart before the first part. Otherwise a parent's running hash can equal
   the hash of a child made of its first parts, and mixing the child in xors
   a value with itself: (A, B, (A, B)) hashed to (0, 0, 0). The number is
   offset by 2^29 to keep it from any tag or interned name: an arity equal
   to the tag would start the fold at zero. */
let combine = (n: int, parts: list(t)): t =>
  List.fold(
    parts,
    ~init=mix(tag(n), of_int(0x20000000 lor List.length(parts))),
    ~f=mix,
  );

let resets = ref([]);
let global_cache = make => {
  let cache = ref(make());
  resets := [() => cache := make(), ...resets^];
  cache;
};

/* Each object's hash. VALID until start_over: names use the current
   numbering and ids are left out. So who keeps an
   answer by hash has to see to two things: that the names in the types mean the
   same wherever it is asked, and that the answer is right for types with other
   ids and another provenance of `?`. Only under js_of_ocaml: elsewhere nothing is remembered,
   and [hash] gives None, so that callers compute as if there were no cache. */
type cache = ObjectTable.t(TermBase.Typ.t, option(t));
let hashes: ref(cache) = global_cache(ObjectTable.create);
let casts: ref(cache) = global_cache(ObjectTable.create);
let remember_cast = (ty, compute) =>
  ObjectTable.find_or_add(casts^, ty, compute);
let on_js =
  switch (Stdlib.Sys.backend_type) {
  | Other("js_of_ocaml") => true
  | Native
  | Bytecode
  | Other(_) => false
  };

let rec hash = (ty: TermBase.Typ.t): option(t) =>
  on_js ? ObjectTable.find_or_add(hashes^, ty, () => compute(ty)) : None
and compute = (ty: TermBase.Typ.t): option(t) => {
  open Util.OptUtil.Syntax;
  let all = (n, tys) => {
    let+ hs = Option.all(List.map(tys, ~f=hash));
    combine(n, hs);
  };
  switch (Grammar.written(ty).term) {
  | Unknown(Dynamic) => Some(tag(45))
  | Unknown(_) => Some(tag(1))
  | Atom(c) => Some(combine(2, [of_int(Hashtbl.hash(c))]))
  | DrvQuoteTy(s) => Some(combine(3, [of_int(Hashtbl.hash(s))]))
  | Var(x) => Some(combine(4, [of_tyvar(x)]))
  | List(t) => all(5, [t])
  | Arrow(a, b) => all(6, [a, b])
  | Sum(m) =>
    let+ entries =
      Option.all(
        List.map(
          ~f=
            (v: ConstructorMap.variant(TermBase.Typ.t)) =>
              switch (v) {
              | Variant(c, _, None) => Some(combine(31, [of_string(c)]))
              | Variant(c, _, Some(t)) =>
                let+ h = hash(t);
                combine(32, [of_string(c), h]);
              | BadEntry(t) =>
                let+ h = hash(t);
                combine(33, [h]);
              },
          m,
        ),
      );
    combine(7, entries);
  | Prod(ts) =>
    let+ entries = Option.all(List.map(ts, ~f=entry));
    combine(8, entries);
  | Label(l) => Some(combine(10, [of_string(l)]))
  | Parens(t) => all(12, [t])
  | Rec(p, t) =>
    let* hp = tpat(p);
    let+ ht = hash(t);
    combine(14, [hp, ht]);
  | Poly(p, t) =>
    let* hp = tpat(p);
    let+ ht = hash(t);
    combine(15, [hp, ht]);
  | ProdProjection(t, l) =>
    let* ht = hash(t);
    let+ hl = label(l);
    combine(16, [ht, hl]);
  | Path(Select(p, selection, l)) =>
    let* hp = hash(p);
    let+ hl = label(l);
    combine(
      switch (selection) {
      | ModuleStep => 38
      | TypeStep => 39
      },
      [hp, hl],
    );
  | Path(Literal(_)) => None
  | Path(Call(p, a)) => all(42, [p, a])
  | Path(Instantiate(p, a)) => all(40, [p, a])
  | Path(Narrow(p, a)) => all(41, [p, a])
  | Path(This) => Some(tag(44))
  | Path(Hidden({ name, _ })) => Some(combine(43, [of_tyvar(name)]))
  | ProdExtension(a, b) => all(17, [a, b])
  | TypAbs(p, t) =>
    let* hp = tpat(p);
    let+ ht = hash(t);
    combine(18, [hp, ht]);
  | TypParamAp(a, b) => all(19, [a, b])
  | TypTuple(ts) => all(20, ts)
  | Deferral => Some(tag(30))
  | TypeMember({ up, root }) =>
    let (kind, name) =
      switch (root) {
      | ValueRoot(name) => (0, name)
      | TypeRoot(name) => (1, name)
      };
    Some(combine(27, [of_int(up), of_int(kind), of_string(name)]));
  | Sig(Closed(items)) =>
    let+ hs = Option.all(List.map(ClosedSig.items(items), ~f=sig_item));
    combine(28, hs);
  | Projector(_)
  /* Not read yet: what its items refer to depends on their order. */
  | Sig(Open(_)) => None
  };
}
/* An item of a closed signature: what it declares, whatever it is written as. */
and sig_item = (item: TermBase.Sig.t): option(t) => {
  open Util.OptUtil.Syntax;
  let rec value = (~ty=None, p: TermBase.Pat.t) =>
    switch (p.term) {
    | Var(x) => member(34, x, ty)
    /* As in Sig.read_item, the outermost annotation declares the
       member. Any inner one is checked against that declaration. */
    | Asc(p, inner) => value(~ty=Option.first_some(ty, Some(inner)), p)
    | Parens(p) => value(~ty, p)
    /* Any other pattern declares no plain member. */
    | _ => None
    }
  and member = (n, x, ty) =>
    switch (ty) {
    | None => Some(combine(n, [of_string(x)]))
    | Some(ty) =>
      let+ h = hash(ty);
      combine(n, [of_string(x), h]);
    };
  switch (item.term) {
  | SigLet(p) => value(p)
  | SigModule({ term: Asc({ term: Var(x), _ }, ty), _ }) =>
    member(35, x, Some(ty))
  | SigType(p, None) =>
    let+ hp = tpat(p);
    combine(36, [hp]);
  | SigType(p, Some(ty)) =>
    let* hp = tpat(p);
    let+ h = hash(ty);
    combine(36, [hp, h]);
  | SigHole([], args) =>
    let+ h = hash(args);
    combine(37, [h]);
  | SigHole(_, _) => None
  | EmptyHole => Some(tag(37))
  /* Rare, and nothing is lost by not remembering them. */
  | SigModule(_)
  | Invalid(_)
  | MultiHole(_) => None
  };
}
/* A labeled entry differs from its value alone, and an explicit `_ =`
   from no label at all: types equal only up to these hash apart, which
   costs a missed reuse and never a wrong one. */
and entry =
    (e: Grammar.tuple_entry(IdTagged.IdTag.t, TermBase.Typ.t)): option(t) =>
  switch (e) {
  | Unlabeled(t) => hash(t)
  | Labeled(_, l, t) =>
    open Util.OptUtil.Syntax;
    let* hl = label(l);
    let+ ht = hash(t);
    combine(11, [hl, ht]);
  }
and label = (l: TermBase.Label.t): option(t) =>
  switch (l.term) {
  | Label(name) => Some(combine(27, [of_string(name)]))
  | ExplicitNonlabel => Some(tag(9))
  | EmptyHole => Some(tag(28))
  | Invalid(s) => Some(combine(29, [of_string(s)]))
  | MultiHole(_) => None
  }
and tpat = (p: TermBase.TPat.t): option(t) => {
  Util.OptUtil.Syntax.(
    switch (p.term) {
    | Var(x) => Some(combine(21, [of_tyvar(x)]))
    | EmptyHole => Some(tag(22))
    | Invalid(s) => Some(combine(23, [of_string(s)]))
    | Nonrec(p) =>
      let+ hp = tpat(p);
      combine(30, [hp]);
    | Param(head, ps) =>
      let* hh = tpat(head);
      let+ hps = Option.all(List.map(ps, ~f=tpat));
      combine(24, [hh, ...hps]);
    | Tuple(ps) =>
      let+ hps = Option.all(List.map(ps, ~f=tpat));
      combine(25, hps);
    | Parens(p) =>
      let+ hp = tpat(p);
      combine(26, [hp]);
    | MultiHole(_) => None
    }
  );
};

/* How many names are numbered before the tables start over. A program has some
   thousands; every name typed on the way to it, and every binder that was ever
   in it, is one more. */
let names_kept = 50_000;
let names_known = (): int =>
  Hashtbl.length(interned^) + Hashtbl.length(interned_tyvars^);

let start_over = (): unit =>
  if (names_known() > names_kept) {
    /* Replace rather than clear so a large spike's backing array is freed too. */
    interned := new_strings();
    interned_tyvars := new_tyvars();
    /* Cached hashes and the tables indexed by them share one lifetime. */
    List.iter(resets^, ~f=reset => reset());
  };
