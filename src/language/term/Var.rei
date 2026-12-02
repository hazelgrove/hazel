/* A variable's name: a name Token.is_var accepts (including a
   module-qualified `M.x`, but not a filter's meta-variable, MetaVar), or a
   capitalized name, which names a module (a module pattern's, and the
   variable statics binds a module to), either with primes after it, as
   next_name adds when renaming apart. A written expression's or pattern's
   variable is never capitalized: WrittenVar. */

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t = pri string;

/* None when the string is not a variable's name */
let of_string: string => option(t);

/* For a name written in OCaml source (a builtin, the prelude): raises when
   it is not a variable's name, which the tests that load them catch. */
let of_literal: string => t;

/* A constructor's name names a module when it is bound as a variable */
let of_constructor: Constructor.t => t;

let to_string: t => string;
let compare: (t, t) => int;

/* x with a prime after it: a name distinct from x, and still a variable's */
let next_name: t => t;

/* x, or x primed until it is not in bound */
let free_name: (t, list(t)) => t;
