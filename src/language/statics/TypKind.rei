/* Kinds: `Type` for proper types, `Arrow(args, result)` for type
   functions, and `Unknown` where there is no evidence either way. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  | Unknown /* consistent with every other kind */
  | Type
  | Arrow(list(t), t);

/* Whether two kinds could be equal under some refinement of `Unknown`. */
let consistent: (t, t) => bool;

/* `Arrow(args, result)`, or just [result] when there are no [args]. */
let arrows: (list(t), t) => t;

/* The result kind of one application of a callee of kind [fn_kind] to
   argument slots, each Some for a supplied argument or None for a
   deferred one (`_`): `Unknown` for a callee of kind `Type` or `Unknown`
   or an arity mismatch, else an arrow from the deferred slots to the
   callee's result. When every slot is supplied (no deferred slots) the
   result is the callee's result kind itself, not a nullary arrow: an
   `Arrow([Type, Type], Type)` callee applied to two supplied arguments
   has kind `Type`. Supplied argument kinds are not checked here (a
   wrongly-kinded argument still yields that result kind); use
   [apply_slots] to validate them. */
let apply_slots_kind: (t, list(option('a))) => t;

/* [apply_slots_kind] of a well-kinded application, None for an ill-kinded
   one (arity mismatch, wrong argument kind, or a callee of kind `Type`). */
let apply_slots: (t, list(option(t))) => option(t);

/* The kind of a type function of [n] parameters: `Type` for 0,
   `(Type, …) -> Type` otherwise. */
let of_param_count: int => t;

let to_string: t => string;

/* [name], a type function of kind [kind], applied to as many arguments as it
   takes, for a message to give as an example: `T(Int, Int)`. */
let example_application: (~name: string, t) => string;

/* A type name may be applied several times before its result must
   have the kind required by its surroundings. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type use =
  | Expect(t)
  | Apply(list(option(t)), use);

let fits: (use, t) => bool;
