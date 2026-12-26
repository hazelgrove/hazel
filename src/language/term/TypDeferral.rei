/* Deferred argument slots of type applications: `T(String, _)` is the
   type function `abs d -> T(String, d)`. Works on bare `TermBase.Typ`
   terms. */

/* Whether [slot], one argument of a type application, is a bare `_`. */
let is_deferral: TermBase.Typ.t => bool;

/* The argument slots of a multi-argument group `T(a, b)`, None for a
   single argument `T(a)`. */
let group: TermBase.Typ.t => option(list(TermBase.Typ.t));

/* The argument slots of a type application's argument: the elements of a
   multi-argument group, else the argument itself. */
let slots: TermBase.Typ.t => list(TermBase.Typ.t);

/* A type application's argument with a function applied to each slot. */
let map_slots:
  (~f: TermBase.Typ.t => TermBase.Typ.t, TermBase.Typ.t) => TermBase.Typ.t;

/* Whether any slot of a type application's argument is deferred. */
let has_deferral: TermBase.Typ.t => bool;

/* The application of [fn] to [arg] as the type function its deferred
   slots make it, one fresh binder per deferred slot in slot order; the
   application keeps [annotation]'s ids. None when no slot is deferred. */
let expand:
  (~annotation: IdTagged.IdTag.t, TermBase.Typ.t, TermBase.Typ.t) =>
  option(TermBase.Typ.t);

/* [expand] of a type application; None for any other type. */
let expand_ap: TermBase.Typ.t => option(TermBase.Typ.t);
