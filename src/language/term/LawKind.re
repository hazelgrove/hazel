/* The kinds of law a fact can be declared as, `name : kind` (`Law`). */
[@deriving (show({with_path: false}), sexp, yojson, eq, enumerate)]
type t =
  | Assoc;

let to_string: t => string =
  fun
  | Assoc => "assoc";

let of_string = (name: string): option(t) =>
  List.find(all, ~f=k => String.equal(to_string(k), name));
