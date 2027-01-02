[@deriving (show({ with_path: false }), sexp, yojson)]
type ancestors = list(Util.Id.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type label_inference('a) =
  | SingletonLabelInference({
      label: LabeledTuple.label,
      pre_labeled_info: 'a,
    })
  | MultiLabelInference({
      reordered: bool,
      introduced_labels: list(LabeledTuple.label),
      /* The values of the entries, by their ids, in the order of the fields
         they were matched with. */
      matched: list(Util.Id.t),
    });

/* That of a value lifted into a tuple of each of these labels, one in the other,
   outermost first. [entry] gives the info of the value for another inference
   than its own, which is [within]. */
let singleton_label_inferences:
  (
    list(LabeledTuple.label),
    ~within: option(label_inference('a)),
    ~entry: option(label_inference('a)) => 'a
  ) =>
  option(label_inference('a));
[@deriving (show({ with_path: false }), sexp, yojson)]
type program = {
  program_term: Exp.t,
  inserted: list(Exp.t),
  co_ctx: CoCtx.t,
  probe_targets: SubexpProbeTargets.t,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type exp = {
  user_term: Exp.t,
  elab_term: Exp.t,
  program,
  ancestors,
  ctx: Ctx.t,
  typ_ctx: Ctx.t,
  ana: Typ.t,
  /* For a containing module still being checked. Where this literal
     disagrees with its signature, its type as defined and with those
     members left unknown to the items that follow. */
  disputed: option((Typ.t, Typ.t)),
  /* Which thing it is, and which its parts are (Path). */
  known: Known.t,
  elab_syn_ty: Typ.t,
  syn_ty: Typ.t,
  marks: list(Mark.t),
  co_ctx: CoCtx.t,
  probe_targets: SubexpProbeTargets.t,
  cls: Cls.t,
  message: Message.t,
  warnings: list(Warning.list_item),
  label_inference: option(label_inference(exp)),
  inferred_label: option(LabeledTuple.label),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type pat = {
  user_term: Pat.t,
  elab_term: Pat.t,
  ancestors,
  ctx: Ctx.t,
  co_ctx: CoCtx.t, /* of the pattern's scope */
  typ_co_ctx: CoCtx.t, /* what the types written in the pattern use */
  probe_targets: SubexpProbeTargets.t, /* Equality witness for incremental eval cache invalidation */
  ana: Typ.t,
  syn_ty: Typ.t, /* What the pattern demands on its own, built from its parts' syn_ty */
  marks: list(Mark.t),
  cls: Cls.t,
  message: Message.t, /* DERIVED: non-error inspector payload (Pat only) */
  warnings: list(Warning.list_item),
  ty: Typ.t, /* The type of the value it matches: settled on ana, and what parents build from */
  constraint_: Coverage.Constraint.t,
  label_inference: option(label_inference(pat)),
  inferred_label: option(LabeledTuple.label),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type typ = {
  user_term: Typ.t,
  ty: Typ.t, /* the type the annotation denotes: [user_term] closed (TypeDecl.close) */
  ancestors,
  ctx: Ctx.t,
  /* What the type uses of the values in scope: the modules its paths start at,
     and what the expressions in it use. */
  co_ctx: CoCtx.t,
  expects: TypExpectation.t,
  typ_kind: TypKind.t,
  cls: Cls.t,
  marks: list(Mark.t),
  message: option(Message.t) /* Some(TypOk(_)) when marks = [] */
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type tpat = {
  user_term: TPat.t,
  ancestors,
  ctx: Ctx.t,
  co_ctx: CoCtx.t, /* what the terms in a hole in it use */
  cls: Cls.t,
  marks: list(Mark.t),
  message: option(Message.t) /* Some(TPatOk(_)) when marks = [] */
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type mod_ = {
  id: Id.t,
  user_term: Mod.t,
  cls: Cls.t,
  sort: Sort.t,
  ctx: Ctx.t,
  ancestors,
  marks: list(Mark.t),
  ty: option(Typ.t), /* of the binder a let or module item declares; a type item's definition */
  co_ctx: CoCtx.t, /* of the item and the items after it, its bindings consumed */
  scope_co_ctx: CoCtx.t /* of the items after it, which its bindings scope over */
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type sig_ = {
  id: Id.t,
  user_term: Sig.t,
  cls: Cls.t,
  sort: Sort.t,
  ctx: Ctx.t,
  ancestors,
  marks: list(Mark.t),
  member: option(Sig.member) /* the member the item declares, closed */
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type mpat = {
  in_signature: bool,
  id: Util.Id.t,
  user_term: MPat.t,
  cls: Cls.t,
  sort: Sort.t,
  ctx: Ctx.t,
  ancestors,
  marks: list(Mark.t),
};

/* The name of a fact has no type. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type hyp = {
  id: Util.Id.t,
  user_term: Hyp.t,
  cls: Cls.t,
  ctx: Ctx.t,
  ancestors,
  marks: list(Mark.t),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type label = {
  user_term: Label.t,
  cls: Cls.t,
  ctx: Ctx.t,
  ancestors,
  marks: list(Mark.t),
  /* Available labels when in dot-access position. Made when they are shown: each
     dot after a module can offer all that is in it. */
  dot_labels: lazy_t(list(string)),
  /* Those of them that name a type function where a type is expected, and so
     are to be applied */
  labels_to_apply: lazy_t(list(string)),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type secondary = {
  id: Util.Id.t,
  cls: Cls.t,
  sort: Sort.t,
  ctx: Ctx.t,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t =
  | InfoDrv(DrvInfo.t)
  | InfoExp(exp)
  | InfoPat(pat)
  | InfoTyp(typ)
  | InfoTPat(tpat)
  | InfoMod(mod_)
  | InfoSig(sig_)
  | InfoHyp(hyp)
  | InfoMPat(mpat)
  | InfoLabel(label)
  | Secondary(secondary);
let sort_of: t => Sort.t;
let refine_sort_from_mold:
  (~info_map: Util.Id.Map.t(t), ~id: Util.Id.t, Sort.t) => Sort.t;
let class_of: t => string;
let cls_of: t => Cls.t;
let is_type_variable: (typ, TyVar.t) => bool;
let is_type_parameter: tpat => bool;
let builtin_function_type:
  (~ctx: Ctx.t, ~syn_ty: Typ.t, Exp.term) => option(Typ.t);
let cls_label: t => string;
let any_of: t => option(Any.t);
let ctx_of: t => Ctx.t;
/* The context that the types of the term are read in, to show them. It differs
   from [ctx_of] in a definition with an implicit `typfun`: its type is that of
   the `typfun`, which does not bind the names yet. */
let typ_ctx_of: t => Ctx.t;
/* The context that the types of one of the term's marks are read in. */
let ctx_of_mark: (exp, Mark.t) => Ctx.t;
let map_exp_ctx:
  (
    ~parents: ancestors => option(ancestors)=?,
    Ctx.t => option(Ctx.t),
    exp
  ) =>
  option(exp);
let map_pat_ctx:
  (
    ~parents: ancestors => option(ancestors)=?,
    Ctx.t => option(Ctx.t),
    pat
  ) =>
  option(pat);
let map_ctx:
  (~parents: ancestors => option(ancestors)=?, Ctx.t => option(Ctx.t), t) =>
  option(t);
/* The terms this one is in, innermost first. With [all_ancestors_of], also
   those that statics put around it, such as the `typfun` of a definition whose
   type variables are quantified implicitly: they have no syntax to go to. */
let ancestors_of: t => ancestors;
let all_ancestors_of: t => ancestors;
/* The first match among at most [within] written ancestors. */
let find_ancestor:
  (~within: int=?, ~f: Util.Id.t => bool, t) => option(Util.Id.t);
let parent_id_of: t => option(Util.Id.t);
let id_of: t => Util.Id.t;
let marks_of: t => list(Mark.t);
let is_error: t => bool;
let warnings_of: t => list(Warning.list_item);
let is_warning: t => bool;
let is_typable_term: option(t) => bool;
let exp_co_ctx: exp => CoCtx.t;
let exp_probe_targets: exp => SubexpProbeTargets.t;
let pat_probe_targets: pat => SubexpProbeTargets.t;
let pat_constraint: pat => Coverage.Constraint.t;
let is_syntax_error: t => bool;
let projection_label: t => option(Label.t);
let is_label: t => bool;
/* The function position of a value application under transparent wrappers. */
let callee: t => option(Exp.t);
/* The use site and name of a called variable under transparent wrappers. */
let var_callee: t => option((Util.Id.t, string));
/* Resolve a written variable in the calling context, excluding builtins. */
let var_binding_site: (Ctx.t, string) => option(Util.Id.t);
let selection_label: t => option(Label.t);
let get_binding_site: t => option(Util.Id.t);
/* For a source edit, follow an implicit type binder to the annotation
   that names it. A written typfun still binds at its own parameter. */
let written_binding_site: t => option(Util.Id.t);
let typ_is_constructor_expected: typ => bool;
let pre_labeled_info: t => t;
