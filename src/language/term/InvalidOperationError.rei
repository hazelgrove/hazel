[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type t =
  | InvalidOfString
  | IndexOutOfBounds
  | DivideByZero
  | NegativeExponent
  | NegativeNat
  | IntegerTooBig
  | NonFiniteFloat
  | Incomparable;
