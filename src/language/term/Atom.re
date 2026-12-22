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
  | Float
      // This equality condition is used to say that two floats are equal if they are equal in the ExpToSegment serialization
      (
        [@equal
          (a, b) =>
            Printf.(String.equal(sprintf("%f", a), sprintf("%f", b)))
        ] float,
      )
  | Bool(bool)
  | String(string);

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

let same = (a: t, b: t): bool =>
  switch (a, b) {
  | (Int(m), Int(n))
  | (Nat(m), Nat(n)) => Bigint.equal(m, n)
  | (SInt(m), SInt(n)) => Int.equal(m, n)
  | (Float(x), Float(y)) => FloatUtil.same(x, y)
  | (Bool(p), Bool(q)) => Bool.equal(p, q)
  | (String(s), String(t)) => String.equal(s, t)
  | (Int(_), _)
  | (SInt(_), _)
  | (Nat(_), _)
  | (Float(_), _)
  | (Bool(_), _)
  | (String(_), _) => false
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

let convert =
    (type a, type b, from: kind(a), to_: kind(b), v: a)
    : result(b, InvalidOperationError.t) => {
  switch (from, to_) {
  | (Int, Int) => Ok(v)
  | (Int, SInt) =>
    switch (Bigint.to_int(v)) {
    | Some(i) => Ok(i)
    | None => Error(InvalidOperationError.IntegerTooBig)
    }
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
  | (Nat, SInt) =>
    switch (Bigint.to_int(v)) {
    | Some(i) => Ok(i)
    | None => Error(InvalidOperationError.IntegerTooBig)
    }
  | (Nat, Int) => Ok(v)
  | (Nat, Bool) => Ok(!Bigint.equal(v, Bigint.zero))
  | (Nat, Float) => Ok(Bigint.to_float(v))
  | (Nat, String) => Ok(Bigint.to_string(v))

  | (Float, Float) => Ok(v)
  | (Float, SInt) => Ok(int_of_float(v))
  | (Float, Int) => Ok(Bigint.of_float(v))
  | (Float, Nat) =>
    Float.(v < 0.0)
      ? Error(InvalidOperationError.NegativeNat) : Ok(Bigint.of_float(v))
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
    switch (Bigint.of_string_opt(v)) {
    | Some(i) => Ok(i)
    | None => Error(InvalidOperationError.InvalidOfString)
    }
  | (String, Nat) =>
    switch (Bigint.of_string_opt(v)) {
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
    | None => Error(InvalidOperationError.InvalidOfString)
    }
  };
};

/* The shortest decimal that reads back as exactly [f]: 17 significant digits
   always suffice for a double, but fewer usually do, and %f (fixed six
   places) loses everything past the sixth ("3.141593", "0.000000"). Shaped
   to lex as a Hazel float: the exponent drops its "+" ("1e+20" is not a
   float token), and a whole number keeps its trailing "." ("3.") so it does
   not lex as an int. Non-finite values print as %g has them ("inf", "nan"). */
let float_to_literal = (f: float): string => {
  let rec shortest = precision => {
    let s = sprintf("%.*g", precision, f);
    precision >= 17 || Float.equal(float_of_string(s), f)
      ? s : shortest(precision + 1);
  };
  /* Starting at 15 digits keeps %g from switching to exponent form for small
     whole numbers (100. would print as "1e+02"). Denormals carry fewer
     significant bits, so from 15 digits 5e-324 would print as
     4.94065645841247e-324; search them from one digit. */
  let start = Float.O.(abs(f) < Float.min_positive_normal_value) ? 1 : 15;
  let s =
    String.substr_replace_all(shortest(start), ~pattern="e+", ~with_="e");
  Float.is_finite(f)
  && !String.exists(s, ~f=c => Char.equal(c, '.') || Char.equal(c, 'e'))
    ? s ++ "." : s;
};

let to_literal = (e: t): string =>
  switch (e) {
  | Int(i) => i |> Bigint.to_string
  | Nat(i) => i |> Bigint.to_string
  | SInt(i) => i |> string_of_int
  | Float(f) => float_to_literal(f)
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
