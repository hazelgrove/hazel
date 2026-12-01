/* The term types, specialised to IdTag annotations: one module per sort.
   They are defined in Grammar.re, and the traversals over them are in
   MapTerm.re. They are all in one file because the sorts are mutually
   recursive: Exp.re, Pat.re, ... include these and add their own
   functions. */

[@deriving (show({with_path: false}), sexp, yojson)]
type type_hole = Grammar.type_hole(IdTagged.IdTag.t);
[@deriving (show({with_path: false}), sexp, yojson)]
type type_provenance = Grammar.type_provenance(IdTagged.IdTag.t);
[@deriving (show({with_path: false}), sexp, yojson)]
type filter = Grammar.filter(IdTagged.IdTag.t);

module Any = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = Grammar.any_t(IdTagged.IdTag.t);
};

module Exp = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = Grammar.exp_term(IdTagged.IdTag.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = Grammar.exp_t(IdTagged.IdTag.t);
};

module Pat = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = Grammar.pat_term(IdTagged.IdTag.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = Grammar.pat_t(IdTagged.IdTag.t);
};

module Typ = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = Grammar.typ_term(IdTagged.IdTag.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = Grammar.typ_t(IdTagged.IdTag.t);

  type sum_map = ConstructorMap.t(t);
};

/* A computed type (TyBase), at IdTag annotations */
module Ty = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = TyBase.term(IdTagged.IdTag.t, Exp.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = TyBase.t(IdTagged.IdTag.t, Exp.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type entry = TyBase.entry(IdTagged.IdTag.t, Exp.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type binder = TyBase.binder(IdTagged.IdTag.t);

  type sum_map = ConstructorMap.t(t);
};

module TPat = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = Grammar.tpat_term(IdTagged.IdTag.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = Grammar.tpat_t(IdTagged.IdTag.t);
};

module Rul = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = Grammar.rul_term(IdTagged.IdTag.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = Grammar.rul_t(IdTagged.IdTag.t);
};

module Mod = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = Grammar.mod_term(IdTagged.IdTag.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = Grammar.mod_t(IdTagged.IdTag.t);
};

module Sig = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = Grammar.sig_term(IdTagged.IdTag.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = Grammar.sig_t(IdTagged.IdTag.t);
};

module MPat = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = Grammar.mpat_term(IdTagged.IdTag.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = Grammar.mpat_t(IdTagged.IdTag.t);
};

module Label = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type term = Grammar.label_term(IdTagged.IdTag.t);
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = Grammar.label_t(IdTagged.IdTag.t);
};

module StepperFilterKind = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = Grammar.stepper_filter_kind_t(IdTagged.IdTag.t);
};
