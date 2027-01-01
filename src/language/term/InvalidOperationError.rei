[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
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
  | RepeatedLabel([@enumerate.custom ["a"]] string)
  | Incomparable;

let err_msg: t => string;
let short_msg: t => string;
