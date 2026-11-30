/* A tuple entry's label: any text without a backtick or a line break, so
   that it can always be written, quoted as `…` when it is not a name. */

[@deriving (show({with_path: false}), sexp, yojson)]
type t = pri string;

/* None when the string holds a backtick or a line break. */
let of_string: string => option(t);

/* For a label written in OCaml source (a builtin's): raises when it is not
   a label, which the tests that load the builtins catch. */
let of_literal: string => t;

/* The label a token writes: a quoted label (`a b`) without its quotes, or
   any other token as it is. None when that is not a label. */
let of_token: string => option(t);

/* The label s reads as once its backticks and line breaks are dropped */
let sanitize: string => t;

/* A variable's name is a label: it holds no backtick or line break. */
let of_var: Var.t => t;

/* A type variable's name is a label: it holds no backtick or line break. */
let of_typ_var: TypVar.t => t;

let to_string: t => string;
let equal: (t, t) => bool;
let compare: (t, t) => int;
