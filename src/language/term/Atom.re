open Util;

/* ========== DEFINITIONS ========== */

[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Int
  | SInt
  | Nat
  | Float
  | Bool
  | String;

/* This type is like cls, but each variant is associated with a type, allowing
   us to use the ocaml type checker to check we're using payloads correctly */
type kind('a) =
  | Int: kind(Bigint.t)
  | SInt: kind(int)
  | Nat: kind(Bigint.t)
  | Float: kind(float)
  | Bool: kind(bool)
  | String: kind(string);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  | Int(Bigint.t)
  | SInt(int)
  | Nat(Bigint.t)
  /* Two floats are equal when they print alike: `to_literal` writes each one
     so that it reads back as itself. */
  | Float([@equal FloatUtil.same] float)
  | Bool(bool)
  | String(string);

/* `show` is no such text: it rounds a float to 12 digits. */
let key = (a: t): string =>
  switch (a) {
  | Int(n) => "i" ++ Bigint.to_string(n)
  | SInt(n) => "s" ++ Int.to_string(n)
  | Nat(n) => "n" ++ Bigint.to_string(n)
  | Float(x) => "f" ++ Int64.to_string(FloatUtil.bits(x))
  | Bool(b) => "b" ++ Bool.to_string(b)
  | String(s) => "t" ++ s
  };

/* The minus in the literal's spelling, including that of negative zero. */
let is_negative = (a: t) =>
  switch (a) {
  | Int(n) => Bigint.(n < zero)
  | SInt(n) => n < 0
  | Float(f) => Float.ieee_negative(f)
  | Nat(_)
  | String(_)
  | Bool(_) => false
  };

let cls_of_kind = (type a, kind: kind(a)): cls =>
  switch (kind) {
  | Int => Int
  | SInt => SInt
  | Nat => Nat
  | Float => Float
  | Bool => Bool
  | String => String
  };

let cls_of_t: t => cls =
  fun
  | Int(_) => Int
  | SInt(_) => SInt
  | Nat(_) => Nat
  | Float(_) => Float
  | Bool(_) => Bool
  | String(_) => String;

let cls_string_lower: cls => string =
  fun
  | Int => "int"
  | SInt => "sint"
  | Nat => "nat"
  | Float => "float"
  | Bool => "bool"
  | String => "string";

/* ========== MATCHING ========== */

let unbox = (type a, request: kind(a), e: t): option(a) =>
  switch (request, e) {
  | (Int, Int(i)) => Some(i)
  | (Int, _) => None
  | (SInt, SInt(i)) => Some(i)
  | (SInt, _) => None
  | (Nat, Nat(i)) => Some(i)
  | (Nat, _) => None
  | (Float, Float(f)) => Some(f)
  | (Float, _) => None
  | (Bool, Bool(b)) => Some(b)
  | (Bool, _) => None
  | (String, String(s)) => Some(s)
  | (String, _) => None
  };

// Note[Matt]: return wrapper needed for polymorphic types
type wrapper =
  | V('a, kind('a)): wrapper;

let unpack = (e: t): wrapper =>
  switch (e) {
  | Int(i) => V(i, Int)
  | SInt(i) => V(i, SInt)
  | Nat(i) => V(i, Nat)
  | Float(f) => V(f, Float)
  | Bool(b) => V(b, Bool)
  | String(s) => V(s, String)
  };

let repack = (type a, kind: kind(a), x: a): t =>
  switch (kind) {
  | Int => Int(x)
  | SInt => SInt(x)
  | Nat => Nat(x)
  | Float => Float(x)
  | Bool => Bool(x)
  | String => String(x)
  };

// Mpte[Matt]: return wrapper needed for polymorphic types
type cls_wrapper =
  | W(kind('a)): cls_wrapper;

let (let.cls) = (type b, cls: cls, f: cls_wrapper => b): b =>
  switch (cls) {
  | Int => f(W(Int))
  | SInt => f(W(SInt))
  | Nat => f(W(Nat))
  | Float => f(W(Float))
  | Bool => f(W(Bool))
  | String => f(W(String))
  };

/* ========== CONVERSION ========== */

/* A float as the `string_of_float` builtin returns it. Code writes the finite
   ones so too; see `to_literal`. */
let string_of_float = (f: float): string =>
  if (!Float.is_finite(f)) {
    sprintf("%f", f);
  } else {
    /* `f` rounded to the fewest significant digits that read back as it (17
       always do). A few powers of two, such as 2^-44, have a decimal one
       digit shorter that is not `f` rounded. Written out in full, since
       menhirParser's lexer reads no exponent. */
    let shortest =
      List.range(1, 17, ~stop=`inclusive)
      |> List.find_map_exn(~f=p => {
           let text = sprintf("%.*g", p, f);
           Option.some_if(Float.equal(float_of_string(text), f), text);
         });
    let (sign, unsigned) =
      String.is_prefix(shortest, ~prefix="-")
        ? ("-", String.drop_prefix(shortest, 1)) : ("", shortest);
    let (mantissa, exponent) =
      switch (String.lsplit2(unsigned, ~on='e')) {
      | Some((m, e)) => (m, int_of_string(e))
      | None => (unsigned, 0)
      };
    let (whole, fraction) =
      switch (String.lsplit2(mantissa, ~on='.')) {
      | Some((w, f)) => (w, f)
      | None => (mantissa, "")
      };
    let digits = whole ++ fraction;
    let point = String.length(whole) + exponent;
    let zeros = n => String.make(n, '0');
    sign
    ++ (
      if (point <= 0) {
        "0." ++ zeros(- point) ++ digits;
      } else if (point >= String.length(digits)) {
        digits ++ zeros(point - String.length(digits)) ++ ".0";
      } else {
        String.prefix(digits, point)
        ++ "."
        ++ String.drop_prefix(digits, point);
      }
    );
  };

/* Conversion to a big integer truncates a finite float. On either infinity
   or NaN it would raise instead of reporting a failed conversion. */
let bigint_of_float = f =>
  Float.is_finite(f)
    ? Ok(Bigint.of_float(f)) : Error(InvalidOperationError.NonFiniteFloat);

let sint_of_bigint = n =>
  switch (Bigint.to_int(n)) {
  | Some(i) => Ok(i)
  | None => Error(InvalidOperationError.IntegerTooBig)
  };

/* Zarith on JS reads an empty digit sequence as zero, even after a
   sign or base prefix. Require a first digit and leave the base, range of
   digits and separators to the parser. */
let bigint_of_string = s => {
  let n = String.length(s);
  let first =
    n > 0 && (Char.equal(s.[0], '+') || Char.equal(s.[0], '-')) ? 1 : 0;
  let prefixed =
    n >= first
    + 2
    && Char.equal(s.[first], '0')
    && String.contains("xXbBoO", s.[first + 1]);
  let digit = prefixed ? first + 2 : first;
  if (digit >= n || !Char.is_hex_digit(s.[digit])) {
    None;
  } else {
    Bigint.of_string_opt(s);
  };
};

let convert =
    (type a, type b, from: kind(a), to_: kind(b), v: a)
    : result(b, InvalidOperationError.t) => {
  switch (from, to_) {
  | (Int, Int) => Ok(v)
  | (Int, SInt) => sint_of_bigint(v)
  | (Int, Nat) =>
    Bigint.(v < zero) ? Error(InvalidOperationError.NegativeNat) : Ok(v)
  | (Int, Float) => Ok(Bigint.to_float(v))
  | (Int, Bool) => Ok(!Bigint.equal(v, Bigint.zero))
  | (Int, String) => Ok(Bigint.to_string(v))

  | (SInt, SInt) => Ok(v)
  | (SInt, Int) => Ok(Bigint.of_int(v))
  | (SInt, Nat) =>
    v < 0 ? Error(InvalidOperationError.NegativeNat) : Ok(Bigint.of_int(v))
  | (SInt, Bool) => Ok(v != 0)
  | (SInt, Float) => Ok(float_of_int(v))
  | (SInt, String) => Ok(string_of_int(v))

  | (Nat, Nat) => Ok(v)
  | (Nat, SInt) => sint_of_bigint(v)
  | (Nat, Int) => Ok(v)
  | (Nat, Bool) => Ok(!Bigint.equal(v, Bigint.zero))
  | (Nat, Float) => Ok(Bigint.to_float(v))
  | (Nat, String) => Ok(Bigint.to_string(v))

  | (Float, Float) => Ok(v)
  | (Float, SInt) => Result.bind(bigint_of_float(v), ~f=sint_of_bigint)
  | (Float, Int) => bigint_of_float(v)
  | (Float, Nat) =>
    Float.is_finite(v) && Float.(v < 0.0)
      ? Error(InvalidOperationError.NegativeNat) : bigint_of_float(v)
  | (Float, Bool) => Ok(!Float.equal(v, 0.0))
  | (Float, String) => Ok(string_of_float(v))

  | (Bool, Bool) => Ok(v)
  | (Bool, SInt) => Ok(v ? 1 : 0)
  | (Bool, Nat) => Ok(v ? Bigint.one : Bigint.zero)
  | (Bool, Int) => Ok(v ? Bigint.one : Bigint.zero)
  | (Bool, Float) => Ok(v ? 1.0 : 0.0)
  | (Bool, String) => Ok(string_of_bool(v))

  | (String, String) => Ok(v)
  | (String, SInt) =>
    switch (int_of_string_opt(v)) {
    | Some(i) => Ok(i)
    | None => Error(InvalidOperationError.InvalidOfString)
    }
  | (String, Int) =>
    switch (bigint_of_string(v)) {
    | Some(i) => Ok(i)
    | None => Error(InvalidOperationError.InvalidOfString)
    }
  | (String, Nat) =>
    switch (bigint_of_string(v)) {
    | Some(i) =>
      Bigint.(i < zero) ? Error(InvalidOperationError.NegativeNat) : Ok(i)
    | None => Error(InvalidOperationError.InvalidOfString)
    }
  | (String, Float) =>
    switch (float_of_string_opt(v)) {
    | Some(f) => Ok(f)
    | None => Error(InvalidOperationError.InvalidOfString)
    }
  | (String, Bool) =>
    switch (bool_of_string_opt(v)) {
    | Some(b) => Ok(b)
    | None => Error(InvalidOperationError.InvalidBoolOfString)
    }
  };
};

let to_literal = (e: t): string =>
  switch (e) {
  | Int(i) => i |> Bigint.to_string
  | Nat(i) => i |> Bigint.to_string
  | SInt(i) => i |> string_of_int
  /* Code reads no `inf`: the infinities go by the names of their builtins,
     as `nan` does. A program's own variable of such a name captures it. */
  | Float(f) when Float.equal(f, Float.infinity) => "infinity"
  | Float(f) when Float.equal(f, Float.neg_infinity) => "neg_infinity"
  | Float(f) => string_of_float(f)
  | Bool(b) => b |> string_of_bool
  | String(s) => "\"" ++ s ++ "\""
  };

/* ========== BUILTINS ========== */

type builtin =
  | OneFun(kind('a), kind('b), 'a => result('b, InvalidOperationError.t))
    : builtin
  | TwoFun(
      kind('a),
      kind('b),
      kind('c),
      ('a, 'b) => result('c, InvalidOperationError.t),
    )
    : builtin;

/* Comparator data per class: kind (carries type info) plus the underlying
 * OCaml compare function. BuiltinsADT.of_atom_compare consumes this to
 * derive the Ord builtin. Bool has no builtin compare. */
type compare_entry =
  | Cmp(kind('a), ('a, 'a) => int): compare_entry;

/* Single source of truth for compare builtins. Exhaustive on cls so adding
 * a new class forces a decision here (compile error). */
let compare_of_cls: cls => option(compare_entry) =
  fun
  | Int => Some(Cmp(Int, Bigint.compare))
  | SInt => Some(Cmp(SInt, Int.compare))
  | Nat => Some(Cmp(Nat, Bigint.compare))
  | Float => Some(Cmp(Float, Float.compare))
  | String => Some(Cmp(String, String.compare))
  | Bool => None;

let compare_builtin = (cls: cls): option(string) =>
  compare_of_cls(cls)
  |> Option.map(~f=_ => cls_string_lower(cls) ++ "_compare");

let compare_builtins: list((string, compare_entry)) =
  all_of_cls
  |> List.filter_map(~f=cls =>
       compare_of_cls(cls)
       |> Option.map(~f=entry =>
            (cls_string_lower(cls) ++ "_compare", entry)
          )
     );

let conversions_from = (from_: cls): list((string, cls)) =>
  all_of_cls
  |> List.filter_map(~f=to_ =>
       if (equal_cls(from_, to_)) {
         None;
       } else {
         Some((
           cls_string_lower(to_) ++ "_of_" ++ cls_string_lower(from_),
           to_,
         ));
       }
     );

let converter_builtins =
  all_of_cls
  |> List.concat_map(~f=cls1 =>
       conversions_from(cls1)
       |> List.map(~f=((name, cls2)) =>
            (
              name,
              {
                let.cls W(cls1) = cls1;
                let.cls W(cls2) = cls2;
                OneFun(cls1, cls2, convert(cls1, cls2));
              },
            )
          )
     );
