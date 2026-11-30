/* A type variable's name, as Token.is_typ_var accepts: a variable name or a
   capitalized one. Type variables, type aliases and the binders of
   recursive and polymorphic types are named by these. */

[@deriving (show({with_path: false}), sexp, yojson)]
type t = pri string;

/* None when the string is not a type variable's name. */
let of_string: string => option(t);

/* For a name written in OCaml source (a builtin type): raises when it is not
   a type variable's name, which the tests that load the builtins catch. */
let of_literal: string => t;

/* A constructor name is also a type variable's name. */
let of_constructor: Constructor.t => t;

/* A name made from x and n, for renaming apart. It is a type variable's
   name whenever x is, but it may be a name a user also wrote, so callers
   check it is fresh. */
let numbered: (t, int) => t;

let to_string: t => string;
let equal: (t, t) => bool;
let compare: (t, t) => int;
