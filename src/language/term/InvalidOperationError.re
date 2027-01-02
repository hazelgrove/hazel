open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  | InvalidOfString
  | InvalidBoolOfString
  | InvalidEscape
  | InvalidPattern
  | IndexOutOfBounds
  | DivideByZero
  | NegativeExponent
  | NegativeNat
  | IntegerTooBig
  | NonFiniteFloat
  | EmptyList
  | ListIndexOutOfBounds
  | NoMatchingElement
  | MissingKey
  | Incomparable
  | DuplicateLabel(string);

let all: list(t) = [
  InvalidOfString,
  InvalidBoolOfString,
  InvalidEscape,
  InvalidPattern,
  IndexOutOfBounds,
  DivideByZero,
  NegativeExponent,
  NegativeNat,
  IntegerTooBig,
  NonFiniteFloat,
  EmptyList,
  ListIndexOutOfBounds,
  NoMatchingElement,
  MissingKey,
  Incomparable,
  DuplicateLabel("a"),
];

let to_string = (err: t): string => Sexplib.Sexp.to_string(sexp_of_t(err));

let of_string_opt = (s: string): option(t) =>
  try(Some(t_of_sexp(Sexplib.Sexp.of_string(s)))) {
  | Sexplib.Conv.Of_sexp_error(_)
  | Sexplib.Sexp.Parse_error(_)
  | Failure(_) => None
  };

/* What the inspector says at the operation that is marked. */
let err_msg = (err: t): string =>
  switch (err) {
  | InvalidOfString => "This text cannot be read as a number of this type"
  | InvalidBoolOfString => "This text is neither true nor false"
  | InvalidEscape => "This text has an invalid escape sequence or an unescaped double quote"
  | InvalidPattern => "This search pattern is malformed"
  | IndexOutOfBounds => "This range goes outside the text"
  | DivideByZero => "Division by zero has no result"
  | NegativeExponent => "An integer cannot be raised to a negative power"
  | NegativeNat => "This number is negative, and a Nat is 0 or more"
  | IntegerTooBig => "This operation cannot take an integer of this size"
  | NonFiniteFloat => "nan and the infinities are not whole numbers"
  | EmptyList => "An empty list has no head or tail"
  | ListIndexOutOfBounds => "This index is outside the list"
  | NoMatchingElement => "No list element satisfies the predicate"
  | MissingKey => "This key is absent from the list"
  | Incomparable => "These values cannot be compared with each other"
  | DuplicateLabel(label) =>
    Printf.sprintf(
      "Duplicate label `%s`: a tuple cannot have the same label twice",
      label,
    )
  };

/* The same where there is little room, as in a probe that is narrow. */
let short_msg = (err: t): string =>
  switch (err) {
  | InvalidOfString => "invalid number"
  | InvalidBoolOfString => "not a Bool"
  | InvalidEscape => "bad escaped text"
  | InvalidPattern => "bad pattern"
  | IndexOutOfBounds => "out of range"
  | DivideByZero => "division by 0"
  | NegativeExponent => "negative power"
  | NegativeNat => "negative Nat"
  | IntegerTooBig => "out of range"
  | NonFiniteFloat => "not a whole number"
  | EmptyList => "empty list"
  | ListIndexOutOfBounds => "index out of range"
  | NoMatchingElement => "no match"
  | MissingKey => "missing key"
  | Incomparable => "not comparable"
  | DuplicateLabel(label) => "duplicate label `" ++ label ++ "`"
  };
