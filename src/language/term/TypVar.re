open Util;

[@deriving (show({with_path: false}), yojson)]
type t = string;

let of_string = (s: string): option(t) =>
  Token.is_typ_var(s) ? Some(s) : None;

let of_literal = (s: string): t =>
  switch (of_string(s)) {
  | Some(x) => x
  | None => failwith("TypVar.of_literal: not a type variable's name: " ++ s)
  };

let of_constructor = (c: Constructor.t): t => Constructor.to_string(c);

let numbered = (x: t, n: int): t => x ++ "_α" ++ string_of_int(n);

let sexp_of_t = sexp_of_string;
let t_of_sexp = (sexp: Sexplib.Sexp.t): t =>
  switch (of_string(string_of_sexp(sexp))) {
  | Some(x) => x
  | None => Sexplib.Conv.of_sexp_error("not a type variable's name", sexp)
  };

let t_of_yojson = (json: Yojson.Safe.t): t =>
  switch (of_string(t_of_yojson(json))) {
  | Some(x) => x
  | None =>
    raise(
      Ppx_yojson_conv_lib.Yojson_conv.Of_yojson_error(
        Failure("not a type variable's name"),
        json,
      ),
    )
  };

let to_string = (x: t): string => x;
let equal = String.equal;
let compare = String.compare;
