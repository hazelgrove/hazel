/* The term types of a stage (Stage), specialised to IdTag annotations: one
   module per sort. They are defined in Grammar.re, and the traversals over
   them are in MapTerm.re. They are all in one file because the sorts are
   mutually recursive: Exp.re, Pat.re, ... include these and add their own
   functions. The top level is the Internal stage's. */

module Make = (S: Stage.S) => {
  module G = Grammar.Make(S);

  [@deriving (show({with_path: false}), sexp, yojson)]
  type type_hole = G.type_hole(IdTagged.IdTag.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type type_provenance = G.type_provenance(IdTagged.IdTag.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type filter = G.filter(IdTagged.IdTag.t);

  module Any = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.any_t(IdTagged.IdTag.t);
  };

  module Exp = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type term = G.exp_term(IdTagged.IdTag.t);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.exp_t(IdTagged.IdTag.t);
  };

  module Pat = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type term = G.pat_term(IdTagged.IdTag.t);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.pat_t(IdTagged.IdTag.t);
  };

  module Typ = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type term = G.typ_term(IdTagged.IdTag.t);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.typ_t(IdTagged.IdTag.t);

    type sum_map = ConstructorMap.t(t);
  };

  module TPat = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type term = G.tpat_term(IdTagged.IdTag.t);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.tpat_t(IdTagged.IdTag.t);
  };

  module Rul = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type term = G.rul_term(IdTagged.IdTag.t);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.rul_t(IdTagged.IdTag.t);
  };

  module Mod = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type term = G.mod_term(IdTagged.IdTag.t);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.mod_t(IdTagged.IdTag.t);
  };

  module Sig = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type term = G.sig_term(IdTagged.IdTag.t);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.sig_t(IdTagged.IdTag.t);
  };

  module MPat = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type term = G.mpat_term(IdTagged.IdTag.t);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.mpat_t(IdTagged.IdTag.t);
  };

  module Label = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type term = G.label_term(IdTagged.IdTag.t);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.label_t(IdTagged.IdTag.t);
  };

  module StepperFilterKind = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.stepper_filter_kind_t(IdTagged.IdTag.t);
  };
};

module Internal = Make(Stage.Internal);
include Internal;

/* A computed type (TyBase), at IdTag annotations */
module Ty = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = TyBase.term(IdTagged.IdTag.t, Internal.Exp.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = TyBase.t(IdTagged.IdTag.t, Internal.Exp.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type entry = TyBase.entry(IdTagged.IdTag.t, Internal.Exp.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type binder = TyBase.binder(IdTagged.IdTag.t);

  type sum_map = ConstructorMap.t(t);
};
