open Util;

[@deriving (show({with_path: false}), yojson)]
type t = string;

let of_string = (s: string): option(t) =>
  String.exists(s, ~f=c => Char.equal(c, '`') || Char.equal(c, '\n'))
    ? None : Some(s);

let of_literal = (s: string): t =>
  switch (of_string(s)) {
  | Some(l) => l
  | None => failwith("LabelName.of_literal: not a label: " ++ s)
  };

let of_token = (token: string): option(t) =>
  of_string(
    Token.is_quoted_label(token)
      ? Token.strip_quotes(~quote=Token.label_delim, token) : token,
  );

let sanitize = (s: string): t =>
  String.filter(s, ~f=c => !(Char.equal(c, '`') || Char.equal(c, '\n')));

let of_var = (x: Var.t): t => Var.to_string(x);

let of_typ_var = (x: TypVar.t): t => TypVar.to_string(x);

let sexp_of_t = sexp_of_string;
let t_of_sexp = (sexp: Sexplib.Sexp.t): t =>
  switch (of_string(string_of_sexp(sexp))) {
  | Some(l) => l
  | None => Sexplib.Conv.of_sexp_error("not a label", sexp)
  };

let t_of_yojson = (json: Yojson.Safe.t): t =>
  switch (of_string(t_of_yojson(json))) {
  | Some(l) => l
  | None =>
    raise(
      Ppx_yojson_conv_lib.Yojson_conv.Of_yojson_error(
        Failure("not a label"),
        json,
      ),
    )
  };

let to_string = (l: t): string => l;
let equal = String.equal;
let compare = String.compare;
