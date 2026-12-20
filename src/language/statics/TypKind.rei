/* Kinds: `Type` for proper types, `Arrow(args, result)` for type
   functions, and `Unknown` where there is no evidence either way. */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t =
  | Unknown /* consistent with every other kind */
  | Type
  | Arrow(list(t), t);

/* Whether two kinds could be equal under some refinement of `Unknown`. */
let consistent: (t, t) => bool;

/* `Arrow(args, result)`, or just [result] when there are no [args]. */
let arrows: (list(t), t) => t;

/* The kind of one application of a callee of kind [fn_kind] to argument
   slots, each the kind of a supplied argument or None for a deferred one
   (`_`); `Unknown` when the application is ill-kinded. */
let apply_slots_kind: (t, list(option(t))) => t;

/* [apply_slots_kind] of a well-kinded application, None for an ill-kinded
   one (arity mismatch, wrong argument kind, or a callee of kind `Type`). */
let apply_slots: (t, list(option(t))) => option(t);

/* The kind of a type function of [n] parameters: `Type` for 0,
   `(Type, …) -> Type` otherwise. */
let of_param_count: int => t;

let to_string: t => string;
