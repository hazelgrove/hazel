type transform =
  | Rowwise(Language.Exp.t)
  | Listwise(Language.Exp.t);
let get_column_type_from_ty:
  (Language.Typ.t, string) => option(Language.Typ.t);
let get_columns: Language.Typ.t => option(list(string));
let is_option_type: Language.Typ.t => bool;
let strip_parens:
  (
    ~f_pat:
      (
        Language.TermBase.Pat.t => Language.TermBase.Pat.t,
        Language.TermBase.Pat.t
      ) =>
      Language.TermBase.Pat.t
        =?,
    ~f_typ:
      (
        Language.TermBase.Typ.t => Language.TermBase.Typ.t,
        Language.TermBase.Typ.t
      ) =>
      Language.TermBase.Typ.t
        =?,
    ~f_tpat:
      (
        Language.TermBase.TPat.t => Language.TermBase.TPat.t,
        Language.TermBase.TPat.t
      ) =>
      Language.TermBase.TPat.t
        =?,
    ~f_rul:
      (
        Language.TermBase.Rul.t => Language.TermBase.Rul.t,
        Language.TermBase.Rul.t
      ) =>
      Language.TermBase.Rul.t
        =?,
    ~f_mod:
      (
        Language.TermBase.Mod.t => Language.TermBase.Mod.t,
        Language.TermBase.Mod.t
      ) =>
      Language.TermBase.Mod.t
        =?,
    ~f_sig:
      (
        Language.TermBase.Sig.t => Language.TermBase.Sig.t,
        Language.TermBase.Sig.t
      ) =>
      Language.TermBase.Sig.t
        =?,
    ~f_mpat:
      (
        Language.TermBase.MPat.t => Language.TermBase.MPat.t,
        Language.TermBase.MPat.t
      ) =>
      Language.TermBase.MPat.t
        =?,
    ~f_any:
      (
        Language.TermBase.Any.t => Language.TermBase.Any.t,
        Language.TermBase.Any.t
      ) =>
      Language.TermBase.Any.t
        =?,
    Language.Exp.t
  ) =>
  Language.Exp.t;
let get_type_from_info: ProjectorBase.info => option(Language.Typ.t);
let get_dynamic_type: Language.Exp.t => option(Language.Typ.t);
let can_move_column: (option(list(string)), string, bool) => bool;
let atom_cls_of_typ: Language.Typ.t => option(Language.Atom.cls);
let apply_transforms: (Language.Exp.t, list(transform)) => Language.Exp.t;
let to_segment:
  (ProjectorBase.info, list(transform)) => option(Base.segment);
let drop_column: string => transform;
let convert_column: (string, string) => transform;
let rename_column: (string, string) => transform;
let add_column: unit => transform;
let clear_column: string => transform;
let noop_column: string => transform;
let group_by_column: string => transform;
let filter_by_column: (Language.Operators.op_bin, string) => transform;
let custom_filter: unit => transform;
let string_match_filter: string => transform;
let drop_nones_column: string => transform;
let provide_default_column: string => transform;
let move_column: (option(Language.Typ.t), string, bool) => option(transform);
let sort_column:
  (option(Language.Typ.t), string, bool) => option(list(transform));
