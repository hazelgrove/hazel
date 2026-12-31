[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type t =
  | AnyExp
  | AnyValue;

let token =
  fun
  | AnyExp => "$e"
  | AnyValue => "$v";

let of_token = s =>
  String.is_prefix(s, ~prefix="$")
    ? List.find(all, ~f=w => String.equal(token(w), s)) : None;
