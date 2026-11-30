/* Traversals over the term types in TermBase.

   map_term rebuilds a term. Each argument says what happens at a node of
   its sort: it receives a `continue` function, which rebuilds the node's
   children with this same map, and the node. A function that doesn't call
   `continue` stops the traversal there; a sort with no function just
   continues. Each sum constructor name is shown to the traversal as a Var
   node, so passes that rename ids reach it. */

type map_term('t) =
  (
    ~f_exp:
      (TermBase.Exp.t => TermBase.Exp.t, TermBase.Exp.t) => TermBase.Exp.t=?,
    ~f_pat:
      (TermBase.Pat.t => TermBase.Pat.t, TermBase.Pat.t) => TermBase.Pat.t=?,
    ~f_typ:
      (TermBase.Typ.t => TermBase.Typ.t, TermBase.Typ.t) => TermBase.Typ.t=?,
    ~f_tpat:
      (TermBase.TPat.t => TermBase.TPat.t, TermBase.TPat.t) => TermBase.TPat.t
        =?,
    ~f_rul:
      (TermBase.Rul.t => TermBase.Rul.t, TermBase.Rul.t) => TermBase.Rul.t=?,
    ~f_mod:
      (TermBase.Mod.t => TermBase.Mod.t, TermBase.Mod.t) => TermBase.Mod.t=?,
    ~f_sig:
      (TermBase.Sig.t => TermBase.Sig.t, TermBase.Sig.t) => TermBase.Sig.t=?,
    ~f_mpat:
      (TermBase.MPat.t => TermBase.MPat.t, TermBase.MPat.t) => TermBase.MPat.t
        =?,
    ~f_label:
      (TermBase.Label.t => TermBase.Label.t, TermBase.Label.t) =>
      TermBase.Label.t
        =?,
    ~f_any:
      (TermBase.Any.t => TermBase.Any.t, TermBase.Any.t) => TermBase.Any.t=?,
    't
  ) =>
  't;

module Any: {
  let map_term: map_term(TermBase.Any.t);

  /* The nodes directly under this one, in source order. Drv terms have
     their own traversals (DrvTermBase), so they have no children here. */
  let children: TermBase.Any.t => list(TermBase.Any.t);

  /* Folds over x and every node under it, parents before children. */
  let fold:
    (TermBase.Any.t, ~init: 'acc, ~f: ('acc, TermBase.Any.t) => 'acc) => 'acc;

  /* x and every node under it, parents before children. */
  let subterms: TermBase.Any.t => list(TermBase.Any.t);
};

module Exp: {
  let map_term: map_term(TermBase.Exp.t);
};
module Pat: {
  let map_term: map_term(TermBase.Pat.t);
};
module Typ: {
  let map_term: map_term(TermBase.Typ.t);
};
module TPat: {
  let map_term: map_term(TermBase.TPat.t);
};
module Rul: {
  let map_term: map_term(TermBase.Rul.t);
};
module Mod: {
  let map_term: map_term(TermBase.Mod.t);
};
module Sig: {
  let map_term: map_term(TermBase.Sig.t);
};
module MPat: {
  let map_term: map_term(TermBase.MPat.t);
};
module Label: {
  let map_term: map_term(TermBase.Label.t);
};
module StepperFilterKind: {
  let map_term: map_term(TermBase.StepperFilterKind.t);
};
