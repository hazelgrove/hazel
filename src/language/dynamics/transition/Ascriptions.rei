let transition:
  (~recursive: bool=?, DHExp.t) => option(Grammar.exp_t(IdTagged.IdTag.t));
let transition_multiple: DHExp.t => DHExp.t;
/* The items of a module with a hole item that went through `?`. It stays in a cast
   to `{ ? }`: what its members are is known of those after the holes only, as a
   hole item can be an item of any name. */
let through_unknown: DHExp.t => option(list(Mod.t));
let cast: (DHExp.t, Typ.t) => DHExp.t;
let cast_elements: (list(DHExp.t), ~from: Typ.t, Typ.t) => list(DHExp.t);
/* The argument of a call of `fn` that is stuck, cast to the type that `fn` takes
   if that shows, or gives, the labels it asks for */
let cast_to_labels: (~fn: DHExp.t, DHExp.t) => option(DHExp.t);

/* [ty] with its recursive structure exposed, as statics finds a sum
   (Typ.unfold_recursive); None for a self-loop. */
let unroll: Typ.t => option(Typ.t);

/* Whether [ty_rec], unrolled, meets [ty] for good. A self-loop has no
   unrolling and meets nothing. */
let unrolled_consistent: (Typ.t, Typ.t) => bool;
let consistent_by_hash: (Typ.t, Typ.t) => bool;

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

/* Finished data has no holes or failed casts. Functions wait for application. */
let is_finished: DHExp.t => bool;
