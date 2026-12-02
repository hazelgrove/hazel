/* A constructor name: a capitalized name, as Token.is_ctr accepts, or one of
   the two filter meta-variables below. Sum variants, constructor
   expressions and patterns are named by these. */

[@deriving (show({with_path: false}), sexp, yojson)]
type t = pri string;

/* None when the string is not a constructor name. */
let of_string: string => option(t);

/* For a name written in OCaml source (a builtin type's variants): raises
   when it is not a constructor name, which the tests that load the
   builtins catch. */
let of_literal: string => t;

let to_string: t => string;

let equal: (t, t) => bool;
let compare: (t, t) => int;
