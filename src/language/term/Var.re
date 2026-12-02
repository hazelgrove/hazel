open Util;

[@deriving (show({with_path: false}), yojson, eq)]
type t = string;

let of_string = (s: string): option(t) => {
  let unprimed = String.rstrip(s, ~drop=c => Char.equal(c, '\''));
  !String.is_empty(unprimed)
  && (Token.is_var(unprimed) || Token.is_ctr(unprimed))
  && Option.is_none(MetaVar.of_string(s))
    ? Some(s) : None;
};

let of_literal = (s: string): t =>
  switch (of_string(s)) {
  | Some(x) => x
  | None => failwith("Var.of_literal: not a variable's name: " ++ s)
  };

let sexp_of_t = sexp_of_string;
let t_of_sexp = (sexp: Sexplib.Sexp.t): t =>
  switch (of_string(string_of_sexp(sexp))) {
  | Some(x) => x
  | None => Sexplib.Conv.of_sexp_error("not a variable's name", sexp)
  };

let t_of_yojson = (json: Yojson.Safe.t): t =>
  switch (of_string(t_of_yojson(json))) {
  | Some(x) => x
  | None =>
    raise(
      Ppx_yojson_conv_lib.Yojson_conv.Of_yojson_error(
        Failure("not a variable's name"),
        json,
      ),
    )
  };

let of_constructor = (c: Constructor.t): t => Constructor.to_string(c);

let to_string = (x: t): string => x;
let compare = String.compare;

let next_name = (x: t): t => x ++ "'";

let rec free_name = (x: t, bound: list(t)): t =>
  List.mem(bound, x, ~equal) ? free_name(next_name(x), bound) : x;
