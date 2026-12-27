/* The term with [change] of the tag of every node in it, of any sort, also in
   derivations, the types of constructors and captured environments, and of what
   has a tag but is no node: the `=` of a labeled entry and the name of a
   constructor in a sum. The ids of environments stay. A node's tag is changed
   before those inside it. With [keep_singletons], a singleton tuple or
   product drawn by its `=` gives that tile its new ids too, without a
   second call to [change].

   [types] says how long a changed type is remembered, so that a type object
   shared by many places stays one: TypWalk.once, TypWalk.once_in_term, or
   Fn.id to change each occurrence by itself. The function before the term is
   the map_term of its sort. */
let map:
  (
    ~types:
      (
        (TermBase.Typ.t => TermBase.Typ.t, TermBase.Typ.t) => TermBase.Typ.t,
        TermBase.Typ.t => TermBase.Typ.t,
        TermBase.Typ.t
      ) =>
      TermBase.Typ.t,
    ~keep_singletons: bool=?,
    IdTagged.IdTag.t => IdTagged.IdTag.t,
    (
      ~f_exp:
        (TermBase.Exp.t => TermBase.Exp.t, TermBase.Exp.t) => TermBase.Exp.t=?,
      ~f_pat:
        (TermBase.Pat.t => TermBase.Pat.t, TermBase.Pat.t) => TermBase.Pat.t=?,
      ~f_typ:
        (TermBase.Typ.t => TermBase.Typ.t, TermBase.Typ.t) => TermBase.Typ.t=?,
      ~f_tpat:
        (TermBase.TPat.t => TermBase.TPat.t, TermBase.TPat.t) =>
        TermBase.TPat.t
          =?,
      ~f_rul:
        (TermBase.Rul.t => TermBase.Rul.t, TermBase.Rul.t) => TermBase.Rul.t=?,
      ~f_mod:
        (TermBase.Mod.t => TermBase.Mod.t, TermBase.Mod.t) => TermBase.Mod.t=?,
      ~f_sig:
        (TermBase.Sig.t => TermBase.Sig.t, TermBase.Sig.t) => TermBase.Sig.t=?,
      ~f_mpat:
        (TermBase.MPat.t => TermBase.MPat.t, TermBase.MPat.t) =>
        TermBase.MPat.t
          =?,
      ~f_label:
        (TermBase.Label.t => TermBase.Label.t, TermBase.Label.t) =>
        TermBase.Label.t
          =?,
      ~f_eq: IdTagged.IdTag.t => IdTagged.IdTag.t=?,
      ~f_any:
        (TermBase.Any.t => TermBase.Any.t, TermBase.Any.t) => TermBase.Any.t=?,
      'term
    ) =>
    'term,
    'term
  ) =>
  'term;

/* Observe the same tags as map, starting at a term of any sort. */
let iter:
  (
    ~types:
      (
        (TermBase.Typ.t => TermBase.Typ.t, TermBase.Typ.t) => TermBase.Typ.t,
        TermBase.Typ.t => TermBase.Typ.t,
        TermBase.Typ.t
      ) =>
      TermBase.Typ.t,
    IdTagged.IdTag.t => unit,
    TermBase.Any.t
  ) =>
  unit;
