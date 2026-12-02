/* The term types of a stage (Stage), at the stage's tag (IdTag): one
   module per sort. They are defined in Grammar.re, and the traversals over
   them are in MapTerm.re. They are all in one file because the sorts are
   mutually recursive: Exp.re, Pat.re, ... include these and add their own
   functions. The top level is the Internal stage's. */

module Make = (S: Stage.S) => {
  module G = Grammar.Make(S);

  /* The stage's tag */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type tag = IdTag.tag(S.Tag.w);

  [@deriving (show({with_path: false}), sexp, yojson)]
  type type_hole = G.type_hole(tag);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type type_provenance = G.type_provenance(tag);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type filter = G.filter(tag);

  module Any = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.any_t(tag);
  };

  module Exp = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type term = G.exp_term(tag);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.exp_t(tag);
  };

  module Pat = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type term = G.pat_term(tag);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.pat_t(tag);
  };

  module Typ = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type term = G.typ_term(tag);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.typ_t(tag);

    type sum_map = ConstructorMap.t(t);
  };

  module TPat = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type term = G.tpat_term(tag);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.tpat_t(tag);
  };

  module Rul = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type term = G.rul_term(tag);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.rul_t(tag);
  };

  module Mod = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type term = G.mod_term(tag);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.mod_t(tag);
  };

  module Sig = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type term = G.sig_term(tag);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.sig_t(tag);
  };

  module MPat = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type term = G.mpat_term(tag);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.mpat_t(tag);
  };

  module Label = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type term = G.label_term(tag);
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.label_t(tag);
  };

  module StepperFilterKind = {
    [@deriving (show({with_path: false}), sexp, yojson)]
    type t = G.stepper_filter_kind_t(tag);
  };
};

module Internal = Make(Stage.Internal);
include Internal;

/* A computed type (TyBase), at internal tags */
module Ty = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = TyBase.term(IdTag.internal, Internal.Exp.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = TyBase.t(IdTag.internal, Internal.Exp.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type entry = TyBase.entry(IdTag.internal, Internal.Exp.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type binder = TyBase.binder(IdTag.internal);

  type sum_map = ConstructorMap.t(t);
};
