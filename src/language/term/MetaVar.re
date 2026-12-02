/* A stepper filter's meta-variable: in a filter's pattern, `$e` matches
   any expression and `$v` any value */
[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
type t =
  | AnyExp
  | AnyValue;

let to_string =
  fun
  | AnyExp => "$e"
  | AnyValue => "$v";

let of_string = (s: string): option(t) =>
  List.find(all, ~f=m => String.equal(to_string(m), s));
