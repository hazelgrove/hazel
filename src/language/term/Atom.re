open Util;

/* ========== DEFINITIONS ========== */

/* The classes with a mod builtin. Defined before cls so that an unqualified
   Int still means a cls. */
[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type num_cls =
  | Int
  | SInt
  | Nat
  | Float;

/* The classes with a compare builtin. */
[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type comparable_cls =
  | Int
  | SInt
  | Nat
  | Float
  | String;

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

let cls_of_num_cls: num_cls => cls =
  fun
  | Int => Int
  | SInt => SInt
  | Nat => Nat
  | Float => Float;

let comparable_cls_of_cls: cls => option(comparable_cls) =
  fun
  | Int => Some(Int)
  | SInt => Some(SInt)
  | Nat => Some(Nat)
  | Float => Some(Float)
  | String => Some(String)
  | Bool => None;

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

let to_literal = (e: t): string =>
  switch (e) {
  | Int(i) => i |> Bigint.to_string
  | Nat(i) => i |> Bigint.to_string
  | SInt(i) => i |> string_of_int
  | Float(f) => sprintf("%f", f)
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
 * derive the Ord builtin. */
type compare_entry =
  | Cmp(kind('a), ('a, 'a) => int): compare_entry;

let compare_of_cls: comparable_cls => compare_entry =
  fun
  | Int => Cmp(Int, Bigint.compare)
  | SInt => Cmp(SInt, Int.compare)
  | Nat => Cmp(Nat, Bigint.compare)
  | Float => Cmp(Float, Float.compare)
  | String => Cmp(String, String.compare);

/* Remainder per class, for the mod builtins; dividing by zero is an error. */
type mod_entry =
  | Mod(kind('a), ('a, 'a) => result('a, InvalidOperationError.t))
    : mod_entry;

let mod_of_cls: num_cls => mod_entry = {
  let by_nonzero = (is_zero, rem, m, n) =>
    is_zero(n) ? Error(InvalidOperationError.DivideByZero) : Ok(rem(m, n));
  fun
  | Int => Mod(Int, by_nonzero(Bigint.equal(Bigint.zero), Bigint.(%)))
  | SInt => Mod(SInt, by_nonzero(n => n == 0, (m, n) => m mod n))
  | Nat => Mod(Nat, by_nonzero(Bigint.equal(Bigint.zero), Bigint.(%)))
  | Float => Mod(Float, by_nonzero(Float.equal(0.0), Float.mod_float));
};

/* A conversion from one class to a different one, e.g. IntOfFloat. */
[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type conversion =
  | SIntOfInt
  | NatOfInt
  | FloatOfInt
  | BoolOfInt
  | StringOfInt
  | IntOfSInt
  | NatOfSInt
  | FloatOfSInt
  | BoolOfSInt
  | StringOfSInt
  | IntOfNat
  | SIntOfNat
  | FloatOfNat
  | BoolOfNat
  | StringOfNat
  | IntOfFloat
  | SIntOfFloat
  | NatOfFloat
  | BoolOfFloat
  | StringOfFloat
  | IntOfBool
  | SIntOfBool
  | NatOfBool
  | FloatOfBool
  | StringOfBool
  | IntOfString
  | SIntOfString
  | NatOfString
  | FloatOfString
  | BoolOfString;

/* (from, to_) */
let classes_of_conversion: conversion => (cls, cls) =
  fun
  | SIntOfInt => (Int, SInt)
  | NatOfInt => (Int, Nat)
  | FloatOfInt => (Int, Float)
  | BoolOfInt => (Int, Bool)
  | StringOfInt => (Int, String)
  | IntOfSInt => (SInt, Int)
  | NatOfSInt => (SInt, Nat)
  | FloatOfSInt => (SInt, Float)
  | BoolOfSInt => (SInt, Bool)
  | StringOfSInt => (SInt, String)
  | IntOfNat => (Nat, Int)
  | SIntOfNat => (Nat, SInt)
  | FloatOfNat => (Nat, Float)
  | BoolOfNat => (Nat, Bool)
  | StringOfNat => (Nat, String)
  | IntOfFloat => (Float, Int)
  | SIntOfFloat => (Float, SInt)
  | NatOfFloat => (Float, Nat)
  | BoolOfFloat => (Float, Bool)
  | StringOfFloat => (Float, String)
  | IntOfBool => (Bool, Int)
  | SIntOfBool => (Bool, SInt)
  | NatOfBool => (Bool, Nat)
  | FloatOfBool => (Bool, Float)
  | StringOfBool => (Bool, String)
  | IntOfString => (String, Int)
  | SIntOfString => (String, SInt)
  | NatOfString => (String, Nat)
  | FloatOfString => (String, Float)
  | BoolOfString => (String, Bool);

let conversions_from = (from_: cls): list(conversion) =>
  List.filter(all_of_conversion, ~f=c =>
    equal_cls(fst(classes_of_conversion(c)), from_)
  );

let converter = (c: conversion): builtin => {
  let (from, to_) = classes_of_conversion(c);
  let.cls W(k1) = from;
  let.cls W(k2) = to_;
  OneFun(k1, k2, convert(k1, k2));
};
