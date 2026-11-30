/* A livelit's name, without the caret it is written with: `^slider` names
   the livelit `slider`. */

[@deriving (show({with_path: false}), sexp, yojson)]
type t = pri string;

/* None when the caret followed by the string is not a livelit token
   (Token.is_livelit). */
let of_string: string => option(t);

/* For a name written in OCaml source (a builtin livelit): raises when it is
   not a livelit's name, which the tests that load the builtins catch. */
let of_literal: string => t;

/* The name a livelit token (`^slider`) is written with; None when the
   string is not one. */
let of_token: string => option(t);

let to_string: t => string;
let equal: (t, t) => bool;
let compare: (t, t) => int;
