module Info = Info;
module Map: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = Id.Map.t(Info.t);
  let empty: Id.Map.t('c);
  let lookup: (Util.Id.Key.t, Id.Map.t('a)) => option('a);
  let add_info: (list(Id.t), Info.t, t) => t;
  let add_missing_info: (list(Id.t), Info.t, t) => t;
  let error_ids: t => list(Id.t);
  let warning_ids: t => list(Id.t);
  let refs_in: (t, Id.t) => Binding.s;
  let bound_in: (t, Id.t) => Binding.s;
  /* Where the name INFO refers to is bound: Info.get_binding_site, or for
     the label of a qualified type access `M.T`, the alias declaration in
     the module, found through the map. */
  let binding_site_of: (t, Info.t) => option(Id.t);
  let ids_referencing_binding: (t, Id.t) => Id.Set.t;
  let var_highlight_ids: (t, Info.t) => list(Id.t);
  let parent_ci_of: (t, Id.t) => option(Info.t);
  let parent_term_of: (t, Id.t) => option(Any.t);
  let enclosing_let_of_binding:
    (~statics: t, ~binding_id: Id.t) => option(Id.t);
  let lookup_exp: (Id.t, t) => option(Info.exp);
  let lookup_pat: (Id.t, t) => option(Info.pat);
  let lookup_typ: (Id.t, t) => option(Info.typ);
  let ty_of: (Id.t, t) => option(Typ.t);
  let ctx_of: (Id.t, t) => option(Ctx.t);
  let ancestors_of: (Id.t, t) => list(Id.t);
};
let set_marks_exp: (Map.t, Exp.t, list(Mark.t)) => Map.t;
let append_mark_exp: (Map.t, Exp.t, list(Mark.t)) => Map.t;
let set_label_sort_exp: (Map.t, Exp.t, bool) => Map.t;
let set_dot_labels_exp: (Map.t, Exp.t, list(string)) => Map.t;
let map_m:
  (('a, Map.t) => Core.Tuple2.t('b, Map.t), list('a), Map.t) =>
  Core.Tuple2.t(list('b), Map.t);
let map_m2:
  (('a, 'b, Map.t) => ('c, Map.t), list('a), list('b), Map.t) =>
  (list('c), Map.t);
let syn: Typ.t;
/* What becomes of a module that has members its expected signature lacks, or
   shows types that it hides. */
type fit =
  /* It does not fit: signatures must agree. */
  | Agree
  /* The other members are left out. What the signature hides stays known: only
     the module around this one is sealed. */
  | Narrow
  /* The other members are left out, and the types hidden. */
  | Seal;
let fixed_typ: (Ctx.t, Typ.t, Typ.t) => Typ.t;
let refined_where_consistent: (Ctx.t, Typ.t, Typ.t) => Typ.t;
let fix_body_ana: (Ctx.t, Map.t, Typ.t, Pat.t) => Typ.t;
let refined_by_ana: Info.exp => Typ.t;
let meet_syn_types: (Ctx.t, ~settled: Typ.t, list(Typ.t)) => Typ.t;
let patch_syn_tys_exp: (Map.t, Exp.t, Typ.t) => Map.t;
let ana_skip_explicit_nonlabel: Typ.t => Typ.t;
let should_emit_nomeet_mark: (Ctx.t, Typ.t, Typ.t) => bool;
/* Three things that follow from how a node's type (the last) fits what is
   expected of it (the one before): the type it settles on, its message, and
   its mark if it does not fit. [met] is the Typ.meet of the two, which statics
   finds once for all three. A `?` meets every type. */
let settled_typ: (~met: option(Typ.t), Typ.t, Typ.t) => Typ.t;
let syn_ana_ok_common:
  (~met: option(Typ.t), Typ.t, Typ.t) => Message.ok_common;
let expectation_mismatch_mark:
  (~written_size: int=?, ~met: option(Typ.t), Typ.t, Typ.t) => option(Mark.t);
let mark_misfit_ascription:
  (Ctx.t, ~ann: Typ.t, ~ana: Typ.t, Map.t) => (bool, Map.t);
let prepend_pat_mark:
  (Info.pat, Mark.t, ~warnings: list(Warning.list_item)=?, unit) => Info.pat;
let embedded_typ: (Ctx.t, Typ.t) => Typ.t;
let ascribe: (Ctx.t, Exp.t, Typ.t, option(Typ.t)) => Exp.t;
let coerced: (Ctx.t, Exp.t, Typ.t, Typ.coercion) => Exp.t;
let cast_unless_equal: (Ctx.t, Exp.t, Typ.t, Typ.t) => Exp.t;
let ascribe_argument: (Ctx.t, Exp.t, Typ.t, Typ.t) => Exp.t;
let ascribe_pat: (Ctx.t, Pat.t, ~of_: Typ.t, Typ.t) => Pat.t;
let ascribe_branch:
  (Ctx.t, ~marks: list(Mark.t), ~met: Typ.t, Exp.t, Typ.t) => Exp.t;
let without_inserted_ascription: Exp.t => Exp.t;
let fold_patterns_with_modes:
  (
    ~analyze:
      (
        ~ctx: Ctx.t,
        ~ana: Typ.t,
        ~duplicate_bindings: list(string),
        Pat.t,
        Map.t
      ) =>
      (Info.pat, Pat.t, Map.t),
    ~ctx: Ctx.t,
    ~duplicate_bindings: list(string)=?,
    list(Pat.t),
    list(Typ.t),
    Map.t
  ) =>
  (
    Ctx.t,
    list(Typ.t),
    list(Coverage.Constraint.t),
    Map.t,
    list(Info.pat),
    list(Pat.t),
  );
module type ExpressionStatics = {
  let uexp_to_info_map:
    (
      ~ctx: Ctx.t,
      ~ana: Typ.t=?,
      ~is_in_filter: bool=?,
      ~ancestors: Info.ancestors=?,
      Exp.t,
      Map.t
    ) =>
    (Info.exp, Exp.t, Map.t);
  let add:
    (
      ~user_term: Exp.t=?,
      ~elab_term: Exp.t,
      ~elab_syn_ty: Typ.t,
      ~syn_ty: Typ.t=?,
      ~marks: list(Mark.t)=?,
      ~warnings: list(Warning.list_item)=?,
      ~ctx: Ctx.t=?,
      ~ana: Typ.t=?,
      ~ancestors: Info.ancestors=?,
      ~co_ctx: CoCtx.t,
      ~probe_targets: SubexpProbeTargets.t=?,
      ~message: Message.t=?,
      ~label_inference: option(Info.label_inference(Info.exp))=?,
      ~inferred_label: option(string)=?,
      ~label_sort: bool=?,
      ~dot_labels: list(string)=?,
      ~cls: Cls.t=?,
      ~mark_mismatch: bool=?,
      ~refined_by_ana: bool=?,
      ~written_size: int=?,
      Map.t
    ) =>
    (Info.exp, Exp.t, Map.t);
};
