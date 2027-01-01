let transition:
  (~recursive: bool=?, DHExp.t) => option(Grammar.exp_t(IdTagged.IdTag.t));
let transition_multiple: DHExp.t => DHExp.t;
/* A member visible through all the signatures on this module. */
let module_member: (DHExp.t, string) => option(DHExp.t);
let cast: (DHExp.t, Typ.t) => DHExp.t;
let cast_elements: (list(DHExp.t), ~from: Typ.t, Typ.t) => list(DHExp.t);
/* Finished data and functions, without going into their bodies. */
let is_finished: DHExp.t => bool;
/* The argument of a call of `fn` that is stuck, cast to the type that `fn` takes
   if that shows, or gives, the labels it asks for */
let cast_to_labels: (~fn: DHExp.t, DHExp.t) => option(DHExp.t);

/* What a type is, as statics finds it (Typ.head). */
let head_of: Typ.t => Typ.t;

/* Constructor compatibility, directly after unrolling the first
   type or remembered by hash. A payload checks its own signature. */
let unrolled_consistent: (Typ.t, Typ.t) => bool;
let consistent_by_hash: (Typ.t, Typ.t) => bool;

/* has_type: what each value is already known to have, by type hash. */
let forget_known_types: unit => unit;
let known_to_have: (DHExp.t, Typ.t) => bool;
/* Remembers that a value has a type, and says whether that was new. */
let remember_has: (Obj.t, TypHash.t) => bool;

/* A function under a cast that stays on it, with the argument and result type it
   is cast to, unrolled if the type is recursive; None if [d] is no such cast. */
let cast_function: DHExp.t => option((DHExp.t, Typ.t, Typ.t));

/* The same for a constructor that takes types: their binders, and its type under
   them. */
let cast_constructor: DHExp.t => option((DHExp.t, TPat.t, Typ.t));

/* Whether a cast of an expression, a constructor that takes an argument or a type,
   says nothing that the constructor does not. */
let says_nothing_new: (DHExp.t, Typ.t) => bool;

/* Whether an expression is a constructor that takes no argument. */
let is_nullary: DHExp.t => bool;
