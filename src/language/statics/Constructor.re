open Util;

[@deriving (show({with_path: false}), yojson)]
type t = string;

let of_string = (s: string): option(t) => Token.is_ctr(s) ? Some(s) : None;

let of_literal = (s: string): t =>
  switch (of_string(s)) {
  | Some(c) => c
  | None => failwith("Constructor.of_literal: not a constructor name: " ++ s)
  };

let sexp_of_t = sexp_of_string;
let t_of_sexp = (sexp: Sexplib.Sexp.t): t =>
  switch (of_string(string_of_sexp(sexp))) {
  | Some(c) => c
  | None => Sexplib.Conv.of_sexp_error("not a constructor name", sexp)
  };

let t_of_yojson = (json: Yojson.Safe.t): t =>
  switch (of_string(t_of_yojson(json))) {
  | Some(c) => c
  | None =>
    raise(
      Ppx_yojson_conv_lib.Yojson_conv.Of_yojson_error(
        Failure("not a constructor name"),
        json,
      ),
    )
  };

let filter_any_exp = "$e";
let filter_any_value = "$v";

let to_string = (c: t): string => c;

let equal = String.equal;
let compare = String.compare;
