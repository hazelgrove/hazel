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

/* `$e` and `$v`: in a stepper filter's pattern they match any expression
   and any value. Statics gives them the variants of a sum type of their
   own, so they are constructors there, though no user can write one as a
   constructor. */
let filter_any_exp: t;
let filter_any_value: t;

let to_string: t => string;

let equal: (t, t) => bool;
let compare: (t, t) => int;
