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

let all: list(t);
let to_string: t => string;
let of_string_opt: string => option(t);
let err_msg: t => string;
let short_msg: t => string;
