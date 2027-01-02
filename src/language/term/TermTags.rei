/* The term with [change] of the tag of every node in it, of any sort, also in
   derivations, the types of constructors and captured environments, and of what
   has a tag but is no node: the `=` of a labeled entry and the name of a
   constructor in a sum. Each captured environment is rebuilt once. A node's tag is changed
   before those inside it. With [keep_singletons], a singleton tuple or
   product drawn by its `=` gives that tile its new ids too, without a
   second call to [change].

   [types] says how long a changed type is remembered, so that a type object
   shared by many places stays one: TypWalk.once, TypWalk.once_in_term, or
   Fn.id for each written occurrence. Hidden runtime types stay shared. */
type type_callback =
  (TermBase.Typ.t => TermBase.Typ.t, TermBase.Typ.t) => TermBase.Typ.t;

let exp:
  (
    ~types: type_callback => type_callback,
    IdTagged.IdTag.t => IdTagged.IdTag.t,
    TermBase.Exp.t
  ) =>
  TermBase.Exp.t;
let typ:
  (
    ~types: type_callback => type_callback,
    ~keep_singletons: bool=?,
    IdTagged.IdTag.t => IdTagged.IdTag.t,
    TermBase.Typ.t
  ) =>
  TermBase.Typ.t;

/* A pure tag map over types, remembered by object for the life of the
   returned function. Only for a [change] that depends on the tag alone. */
let typ_by_object:
  (IdTagged.IdTag.t => IdTagged.IdTag.t, TermBase.Typ.t) => TermBase.Typ.t;

/* Observe the same tags starting at a term of any sort. For printing,
   [syntax_only] skips captured environments and cached constructor types. */
let iter:
  (
    ~types: type_callback => type_callback,
    ~syntax_only: bool=?,
    ~on_any: TermBase.Any.t => unit=?,
    IdTagged.IdTag.t => unit,
    TermBase.Any.t
  ) =>
  unit;

/* Value copies retain the sites of binders and the evidence carried by casts. */
let copy_exp: TermBase.Exp.t => TermBase.Exp.t;
let copy_typ: TermBase.Typ.t => TermBase.Typ.t;
