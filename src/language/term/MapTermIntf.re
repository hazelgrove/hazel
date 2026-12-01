/* Traversals over a stage's term types (TermBase.Make).

   map_term rebuilds a term. Each argument says what happens at a node of
   its sort: it receives a `continue` function, which rebuilds the node's
   children with this same map, and the node. A function that doesn't call
   `continue` stops the traversal there; a sort with no function just
   continues. Each sum constructor name is shown to the traversal as a Var
   node, so passes that rename ids reach it. */

module type S = {
  type any;
  type exp;
  type pat;
  type typ;
  type tpat;
  type rul;
  type mod_;
  type sig_;
  type mpat;
  type label;
  type stepper_filter_kind;

  type map_term('t) =
    (
      ~f_exp: (exp => exp, exp) => exp=?,
      ~f_pat: (pat => pat, pat) => pat=?,
      ~f_typ: (typ => typ, typ) => typ=?,
      ~f_tpat: (tpat => tpat, tpat) => tpat=?,
      ~f_rul: (rul => rul, rul) => rul=?,
      ~f_mod: (mod_ => mod_, mod_) => mod_=?,
      ~f_sig: (sig_ => sig_, sig_) => sig_=?,
      ~f_mpat: (mpat => mpat, mpat) => mpat=?,
      ~f_label: (label => label, label) => label=?,
      ~f_any: (any => any, any) => any=?,
      't
    ) =>
    't;

  module Any: {
    let map_term: map_term(any);

    /* The nodes directly under this one, in source order. Drv terms have
       their own traversals (DrvTermBase), so they have no children here. */
    let children: any => list(any);

    /* Folds over x and every node under it, parents before children. */
    let fold: (any, ~init: 'acc, ~f: ('acc, any) => 'acc) => 'acc;

    /* x and every node under it, parents before children. */
    let subterms: any => list(any);
  };

  module Exp: {
    let map_term: map_term(exp);
  };
  module Pat: {
    let map_term: map_term(pat);
  };
  module Typ: {
    let map_term: map_term(typ);
  };
  module TPat: {
    let map_term: map_term(tpat);
  };
  module Rul: {
    let map_term: map_term(rul);
  };
  module Mod: {
    let map_term: map_term(mod_);
  };
  module Sig: {
    let map_term: map_term(sig_);
  };
  module MPat: {
    let map_term: map_term(mpat);
  };
  module Label: {
    let map_term: map_term(label);
  };
  module StepperFilterKind: {
    let map_term: map_term(stepper_filter_kind);
  };
};
