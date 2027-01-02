open Util;
open OptUtil.Syntax;

/* INFO.re — cursor statics bundle per AST node.

   Statics supplies the types, marks, optional warnings, and inspector message
   payloads; Info stores/queries the resulting per-node data.

   An expression has three types. ana is what its parent expects, passed
   down. syn_ty is the type of what is written, passed up with any errors in
   it. elab_syn_ty is the type its elaboration synthesizes, which parents
   build theirs from: the type this node's rule builds from its children's
   elab_syn_ty, or ana where that is inconsistent with ana. The
   inconsistency is marked here and goes no further up. Where ana agrees
   with it but says more (a hole expected to be an Int), elab_syn_ty stays as
   the rule built it: the elaboration is not ascribed for that. Only a
   constructor settles on that type, and is ascribed it. So elab_syn_ty is
   never more than the elaboration has (see `add` in Statics.re, and
   test/statics/Test_Statics_ElabTypes.re).

   A pattern has ana and syn_ty too, syn_ty being what it demands on its own.
   Its ty is the type of the value it matches: the type its rule builds from
   its children's ty, refined by ana, or ana where the two are inconsistent
   (marked here, as for an expression). Parents build from ty. Unlike an
   expression's elab syn type, it takes in what ana says: a variable's type
   comes from ana alone, and the elaboration records it (a function's
   parameter type).
   Marks on Info are statics errors; use marks_of for problem display.

   See Message.re for inspector payload types; statics computes marks/messages.
   */

/* ==================================== TYPES ======================================== */

/* The ids of a term's ancestors in the AST */
[@deriving (show({ with_path: false }), sexp, yojson)]
type ancestors = list(Id.t);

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
      matched: list(Id.t),
    });

/* That of a value lifted into a tuple of each of [labels], one in the other,
   outermost first: the inspector reads all the labels from it. [entry] is the
   info of the value, whose own is [within], with another one. */
let singleton_label_inferences =
    (
      labels: list(LabeledTuple.label),
      ~within: option(label_inference('a)),
      ~entry: option(label_inference('a)) => 'a,
    )
    : option(label_inference('a)) =>
  List.fold_right(labels, ~init=within, ~f=(label, label_inference) =>
    Some(
      SingletonLabelInference({
        label,
        pre_labeled_info: entry(label_inference),
      }),
    )
  );

/* What the elaborated program has at the id of an expression. Where no rule
   above it changed that, it is the same as in the expression's own Info. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type program = {
  program_term: Exp.t, /* The expression with this id there */
  /* Casts, fixpoints and singleton tuples inserted around the expression,
     outermost first. Each has a stable id for reuse. They have no Info
     of their own for the cursor or the error list. */
  inserted: list(Exp.t),
  /* At least the names that program_term depends on. Only the keys
     matter here. For use sites, read the expression's own co_ctx. */
  co_ctx: CoCtx.t,
  probe_targets: SubexpProbeTargets.t /* At least the probes inside it */
};

/* user_term, elab_term, co_ctx and probe_targets are of the expression as it
   is written, on its own: the inspector, the rules for what is around it,
   renaming and warnings read those. `program` is for what starts from the
   program that runs: EvalInfo gives it to the evaluator, whose cache compares
   it. Statics.in_program keeps it true. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type exp = {
  user_term: Exp.t, /* The term under consideration */
  elab_term: Exp.t,
  program,
  ancestors, /* Ascending list of containing term ids */
  ctx: Ctx.t, /* Typing context for the term */
  /* Where [ana] and the types of the term are read: [ctx], but for a term that
     has an implicit `typfun` around it (ImplicitQuantification), whose types
     are the `typfun`'s, the context around that. */
  typ_ctx: Ctx.t,
  ana: Typ.t, /* Parental type expectations  */
  /* For a containing module still being checked. Where the expression
     disagrees with its signature, its type as defined and with those
     members left unknown to the items that follow. */
  disputed: option((Typ.t, Typ.t)),
  /* Which thing it is, and which its parts are (Path). */
  known: Known.t,
  elab_syn_ty: Typ.t, /* Synthesized type of the elaborated expression */
  syn_ty: Typ.t, /* Synthesized type of the user's expression, errors included */
  marks: list(Mark.t), /* Error marks from statics */
  co_ctx: CoCtx.t, /* Locally free variables */
  probe_targets: SubexpProbeTargets.t, /* The probes inside, and what they capture */
  cls: Cls.t, /* DERIVED: Syntax class (i.e. form name) */
  message: Message.t, /* DERIVED: non-error inspector payload (Exp only) */
  warnings: list(Warning.list_item),
  label_inference: option(label_inference(exp)), /* Label inference information for the tuple */
  inferred_label: option(LabeledTuple.label) /* Inferred label for an expression within the tuple */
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
  member: option(Sig.member) /* the member the item declares, as [ctx] names its types */
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type mpat = {
  in_signature: bool,
  id: Id.t,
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
  id: Id.t,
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
  /* Type functions in a type, and constructors with payloads. */
  labels_to_apply: lazy_t(list(string)),
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type secondary = {
  id: Id.t, // Id of term static info is sourced from
  cls: Cls.t, // Cls of secondary, not source term
  sort: Sort.t, // from source term
  ctx: Ctx.t // from source term
};

/* The static information collated for each term */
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

/* ==================================== Getters ==================================== */

let sort_of: t => Sort.t =
  fun
  | InfoDrv(drv) => Drv(DrvInfo.sort_of(drv))
  | InfoExp(_) => Exp
  | InfoPat(_) => Pat
  | InfoTyp(_) => Typ
  | InfoTPat(_) => TPat
  | InfoMod(_) => Mod
  | InfoSig(_) => Sig
  | InfoHyp(_) => Hyp
  | InfoMPat(_) => MPat
  | InfoLabel(_) => Label
  | Secondary(s) => s.sort;

/* The grammar's mold system uses a single `Drv(Exp)` outer sort for all of
   `Drv(Jdmt)`, `Drv(Ctx)`, `Drv(Prop)`, and `Drv(Exp)` (see DrvSort.re on the
   "remolding issue"). Statics disambiguates these sub-sorts, so the info_map
   is the source of truth when we need the precise Drv sub-sort (e.g. to pick
   a CSS class like `.token.Drv` vs `.token.Exp`). For any non-Drv mold or
   when no InfoDrv entry is present, we defer to the mold's outer sort. */
let refine_sort_from_mold =
    (~info_map: Id.Map.t(t), ~id: Id.t, mold_out: Sort.t): Sort.t =>
  switch (mold_out) {
  | Drv(_) =>
    switch (Id.Map.find(info_map, id)) {
    | Some(InfoDrv(drv)) => Drv(DrvInfo.sort_of(drv))
    | Some(
        InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) | InfoMod(_) |
        InfoSig(_) |
        InfoHyp(_) |
        InfoMPat(_) |
        InfoLabel(_) |
        Secondary(_),
      )
    | None => mold_out
    }
  | Any
  | Pat
  | Typ
  | TPat
  | Rul
  | Exp
  | Mod
  | Sig
  | MPat
  | Hyp
  | Label => mold_out
  };

let class_of = (i: t): string => sort_of(i) |> Sort.class_of;

let cls_of: t => Cls.t =
  fun
  | InfoDrv(drv) => DrvInfo.cls_of(drv)
  | InfoExp({ cls, _ })
  | InfoPat({ cls, _ })
  | InfoTyp({ cls, _ })
  | InfoTPat({ cls, _ })
  | InfoMod({ cls, _ })
  | InfoSig({ cls, _ })
  | InfoHyp({ cls, _ })
  | InfoMPat({ cls, _ })
  | InfoLabel({ cls, _ })
  | Secondary({ cls, _ }) => cls;

/* Whether [name], where [info] is, is a type variable, and not the name of a
   type. What a `rec` binds is one, though it stands for the `rec`: that is then
   around it, as no definition of an alias is. */
let is_type_variable = ({ ctx, ancestors, _ }: typ, name: TyVar.t): bool =>
  switch (Ctx.lookup_tvar(ctx, name)) {
  | Some(Abstract) => true
  | Some(Singleton(def)) =>
    switch (Typ.written_term(def)) {
    | Rec(_) => List.mem(ancestors, Typ.rep_id(def), ~equal=Id.equal)
    /* Only a recursive binder can contain a use of its own definition here. */
    | _ => false
    }
  | Some(Called(_))
  | None => false
  };

/* Whether a name bound as a type is a parameter (of `poly`, `typfun`, `abs`,
   `rec` or an alias's head), and not an alias. */
let is_type_parameter = ({ message, marks, _ }: tpat): bool =>
  switch (message) {
  | Some(TPatOk(TypeParameter(_))) => true
  /* Only parameters are bound in lists, where one can repeat. */
  | None =>
    List.exists(
      marks,
      ~f=
        fun
        | Mark.DuplicateVar(_) => true
        /* Only that mark is sought. */
        | _ => false,
    )
  | Some(TPatOk(TypeAlias(_) | Empty | Default) | Exp(_) | Pat(_) | TypOk(_)) =>
    false
  };

/* A source name can be shadowed. An evaluated primitive already names
   the function it denotes, even under a new binding of the same name. */
let builtin_function_type = (~ctx, ~syn_ty: Typ.t, term: Exp.term) =>
  switch (term) {
  | Var(name) =>
    let* entry = Ctx.lookup_var(ctx, name);
    switch (TyVar.site(entry.name)) {
    | Some(Builtin) => Typ.written_arrow(entry.typ) ? Some(entry.typ) : None
    | Some(Binder(_) | PathRoot(_))
    | None => None
    };
  | BuiltinFun(_) => Typ.written_arrow(syn_ty) ? Some(syn_ty) : None
  /* Only these two references name a primitive. Computing the same value
     with any other expression does not make that expression a reference. */
  | _ => None
  };

/* Display label for a term's cls. The parser always builds numeric
   negation as the Int op; statics may re-kind it (replace_un_op_cls),
   so UnOp labels come from the elaborated op. A type variable pattern
   is a parameter or an alias according to its statics. */
let cls_label = (info: t): string =>
  switch (cls_of(info), info) {
  | (Exp(Var) as cls, InfoExp({ ctx, syn_ty, user_term, _ })) =>
    Option.is_some(builtin_function_type(~ctx, ~syn_ty, user_term.term))
      ? Cls.show(Exp(BuiltinFun)) : Cls.show(cls)
  | (Exp(UnOp(_)) as cls, InfoExp({ elab_term, _ })) =>
    switch (Exp.term_of(elab_term)) {
    | UnOp(op, _) => Operators.show_unop(op)
    | _ => Cls.show(cls)
    }
  | (
      Pat(ApFunc),
      InfoPat({ user_term: { term: TypeParams(_, tp), _ }, _ }),
    ) =>
    List.length(TPat.binders_of(tp)) > 1
      ? "Type parameters" : "Type parameter"
  | (TPat(Var), InfoTPat(tpat)) when is_type_parameter(tpat) => "Type parameter"
  | (TPat(Var) as cls, InfoTPat({ message, _ })) =>
    switch (message) {
    | Some(TPatOk(TypeAlias(_))) => "Type alias"
    /* Only a type parameter or alias is named by its role; any other status
       keeps the class name. */
    | _ => Cls.show(cls)
    }
  /* Each class supplies its own label. Only a contextual refinement
     above can replace it, regardless of the accompanying info. */
  | (cls, _) => Cls.show(cls)
  };

let any_of: t => option(Any.t) =
  fun
  | InfoDrv({ term, _ }) => Some(Drv(term))
  | InfoExp({ user_term, _ }) => Some(Exp(user_term))
  | InfoPat({ user_term, _ }) => Some(Pat(user_term))
  | InfoTyp({ user_term, _ }) => Some(Typ(user_term))
  | InfoTPat({ user_term, _ }) => Some(TPat(user_term))
  | InfoMod({ user_term, _ }) => Some(Mod(user_term))
  | InfoSig({ user_term, _ }) => Some(Sig(user_term))
  | InfoHyp({ user_term, _ }) => Some(Hyp(user_term))
  | InfoMPat({ user_term, _ }) => Some(MPat(user_term))
  | InfoLabel({ user_term, _ }) => Some(Label(user_term))
  | Secondary(_) => None;

let ctx_of: t => Ctx.t =
  fun
  | InfoDrv(_) => Ctx.empty_pre_elaboration
  | InfoExp({ ctx, _ })
  | InfoPat({ ctx, _ })
  | InfoTyp({ ctx, _ })
  | InfoTPat({ ctx, _ })
  | InfoMod({ ctx, _ })
  | InfoSig({ ctx, _ })
  | InfoHyp({ ctx, _ })
  | InfoMPat({ ctx, _ })
  | InfoLabel({ ctx, _ })
  | Secondary({ ctx, _ }) => ctx;

/* Statics puts the marks of a term on the term, and with them those of the
   implicit `typfun` around it, which has nothing but a mismatch with [ana]. */
let ctx_of_mark = ({ ctx, typ_ctx, ana, _ }: exp, m: Mark.t): Ctx.t =>
  switch (m) {
  | ExpectationMismatch({ ana: expected, _ })
      when !phys_equal(ctx, typ_ctx) && Typ.fast_equal(expected, ana) => typ_ctx
  /* The implicit `typfun` is a node of its own that only its type is checked of:
     whatever else is marked, now or later, is marked on what is written. */
  | _ => ctx
  };

let typ_ctx_of = (info: t): Ctx.t =>
  switch (info) {
  | InfoExp({ typ_ctx, _ }) => typ_ctx
  | InfoDrv(_)
  | InfoPat(_)
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoHyp(_)
  | InfoMPat(_)
  | InfoLabel(_)
  | Secondary(_) => ctx_of(info)
  };

/* Replace every ctx an info holds, including those of the pre-labeled
   infos kept for label inference. None from F means the info cannot be
   mapped, and so neither can the whole. */
let map_label_inference_ctx =
    (go: 'a => option('a), li: option(label_inference('a)))
    : option(option(label_inference('a))) =>
  switch (li) {
  | Some(SingletonLabelInference({ label, pre_labeled_info })) =>
    let+ pre_labeled_info = go(pre_labeled_info);
    Some(
      SingletonLabelInference({
        label,
        pre_labeled_info,
      }),
    );
  | Some(MultiLabelInference(_))
  | None => Some(li)
  };

let rec map_exp_ctx =
        (~parents=Option.some, f: Ctx.t => option(Ctx.t), i: exp)
        : option(exp) => {
  let* ancestors = parents(i.ancestors);
  let* ctx = f(i.ctx);
  let* typ_ctx = phys_equal(i.typ_ctx, i.ctx) ? Some(ctx) : f(i.typ_ctx);
  let+ label_inference =
    map_label_inference_ctx(map_exp_ctx(~parents, f), i.label_inference);
  {
    ...i,
    ancestors,
    ctx,
    typ_ctx,
    label_inference,
  };
};

let rec map_pat_ctx =
        (~parents=Option.some, f: Ctx.t => option(Ctx.t), i: pat)
        : option(pat) => {
  let* ancestors = parents(i.ancestors);
  let* ctx = f(i.ctx);
  let+ label_inference =
    map_label_inference_ctx(map_pat_ctx(~parents, f), i.label_inference);
  {
    ...i,
    ancestors,
    ctx,
    label_inference,
  };
};

let map_ctx =
    (~parents=Option.some, f: Ctx.t => option(Ctx.t), info: t): option(t) => {
  let exp = map_exp_ctx(~parents, f);
  let pat = map_pat_ctx(~parents, f);
  switch (info) {
  | InfoDrv(i) =>
    let* ancestors = parents(i.ancestors);
    let+ ctx = f(i.ctx);
    InfoDrv({
      ...i,
      ancestors,
      ctx,
    });
  | InfoExp(i) =>
    let+ i = exp(i);
    InfoExp(i);
  | InfoPat(i) =>
    let+ i = pat(i);
    InfoPat(i);
  | InfoTyp(i) =>
    let* ancestors = parents(i.ancestors);
    let+ ctx = f(i.ctx);
    InfoTyp({
      ...i,
      ancestors,
      ctx,
    });
  | InfoTPat(i) =>
    let* ancestors = parents(i.ancestors);
    let+ ctx = f(i.ctx);
    InfoTPat({
      ...i,
      ancestors,
      ctx,
    });
  | InfoMod(i) =>
    let* ancestors = parents(i.ancestors);
    let+ ctx = f(i.ctx);
    InfoMod({
      ...i,
      ancestors,
      ctx,
    });
  | InfoSig(i) =>
    let* ancestors = parents(i.ancestors);
    let+ ctx = f(i.ctx);
    InfoSig({
      ...i,
      ancestors,
      ctx,
    });
  | InfoHyp(i) =>
    let* ancestors = parents(i.ancestors);
    let+ ctx = f(i.ctx);
    InfoHyp({
      ...i,
      ancestors,
      ctx,
    });
  | InfoMPat(i) =>
    let* ancestors = parents(i.ancestors);
    let+ ctx = f(i.ctx);
    InfoMPat({
      ...i,
      ancestors,
      ctx,
    });
  | InfoLabel(i) =>
    let* ancestors = parents(i.ancestors);
    let+ ctx = f(i.ctx);
    InfoLabel({
      ...i,
      ancestors,
      ctx,
    });
  | Secondary(i) =>
    let+ ctx = f(i.ctx);
    Secondary({
      ...i,
      ctx,
    });
  };
};

let all_ancestors_of: t => ancestors =
  fun
  | InfoDrv(drv) => DrvInfo.ancestors_of(drv)
  | InfoExp({ ancestors, _ })
  | InfoPat({ ancestors, _ })
  | InfoTyp({ ancestors, _ })
  | InfoTPat({ ancestors, _ })
  | InfoMod({ ancestors, _ })
  | InfoSig({ ancestors, _ })
  | InfoHyp({ ancestors, _ })
  | InfoMPat({ ancestors, _ })
  | InfoLabel({ ancestors, _ }) => ancestors
  | Secondary(_) => []; //TODO

let written = id => !Id.is_implicit(id);

let ancestors_of = (info: t): ancestors =>
  List.filter(all_ancestors_of(info), ~f=written);

/* A warning at each let in a chain must not walk up the whole
   chain at each step to find its immediate written parent. */
let find_ancestor = (~within=Int.max_value, ~f, info) => {
  let rec go = (n, ids) =>
    switch (ids) {
    | [] => None
    | [_, ..._] when n <= 0 => None
    | [id, ...rest] when !written(id) => go(n, rest)
    | [id, ...rest] => f(id) ? Some(id) : go(n - 1, rest)
    };
  go(within, all_ancestors_of(info));
};

let parent_id_of = info => find_ancestor(~f=_ => true, info);

let id_of: t => Id.t =
  fun
  | InfoDrv(drv) => DrvInfo.id_of(drv)
  | InfoExp(i) => Exp.rep_id(i.user_term)
  | InfoPat(i) => Pat.rep_id(i.user_term)
  | InfoTyp(i) => Typ.rep_id(i.user_term)
  | InfoTPat(i) => TPat.rep_id(i.user_term)
  | InfoMod({ id, _ })
  | InfoSig({ id, _ })
  | InfoHyp({ id, _ }) => id
  | InfoMPat({ id, _ }) => id
  | InfoLabel(i) => Label.rep_id(i.user_term)
  | Secondary(s) => s.id;

let callee = (info: t) =>
  switch (info) {
  | InfoExp({ user_term: { term: Ap(_, head, _), _ }, _ }) =>
    Some(Exp.strip_wrappers(head))
  /* Only a value application has a callee for a call sample. */
  | _ => None
  };

let var_callee = info => {
  let* head = callee(info);
  switch (head.term) {
  | Var(name) => Some((Exp.rep_id(head), name))
  /* Only a variable has a name and a variable use site to resolve. */
  | _ => None
  };
};

let marks_of: t => list(Mark.t) =
  fun
  | InfoExp({ marks, _ })
  | InfoPat({ marks, _ }) => marks
  | InfoTyp({ marks, _ })
  | InfoTPat({ marks, _ })
  | InfoHyp({ marks, _ })
  | InfoLabel({ marks, _ })
  | InfoMPat({ marks, _ })
  | InfoMod({ marks, _ })
  | InfoSig({ marks, _ }) => marks
  | InfoDrv(_) /* Drv errors are tracked separately via DrvInfo.error_of. */
  | Secondary(_) => [];

/* Determines whether any term is in an error hole. Drv info uses its own
   status representation; everything else reports via the unified marks list. */
let is_error = (ci: t): bool =>
  switch (ci) {
  | InfoDrv(drv) => DrvInfo.is_error(drv)
  | InfoExp(_)
  | InfoPat(_)
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoHyp(_)
  | InfoMPat(_)
  | InfoLabel(_)
  | Secondary(_) => !List.is_empty(marks_of(ci))
  };

let warnings_of: t => list(Warning.list_item) =
  fun
  | InfoExp({ warnings, _ })
  | InfoPat({ warnings, _ }) => warnings
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoDrv(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoHyp(_)
  | InfoMPat(_)
  | InfoLabel(_)
  | Secondary(_) => [];

let is_warning = (ci: t): bool => !List.is_empty(warnings_of(ci));

/* A term is "typable" if it can meaningfully be assigned a type and will
   have a runtime value. This includes expressions and patterns, but excludes
   types, type patterns, and certain expression forms (deferrals, labels,
   type aliases) that don't produce useful values for probing/statics display. */
let is_typable_term: option(t) => bool =
  fun
  | Some(
      InfoExp({
        user_term: { term: Deferral(_) | LabelLit(_) | TyAlias(_), _ },
        _,
      }),
    ) =>
    false
  | Some(
      InfoTyp(_) | InfoTPat(_) | InfoMod(_) | InfoSig(_) | InfoHyp(_) |
      InfoMPat(_) |
      InfoLabel(_) |
      InfoDrv(_) |
      Secondary(_),
    ) =>
    false
  | Some(InfoExp(_) | InfoPat(_)) => true
  | None => false;

let exp_co_ctx: exp => CoCtx.t = ({ co_ctx, _ }) => co_ctx;
let exp_probe_targets: exp => SubexpProbeTargets.t = ({ probe_targets, _ }) => probe_targets;
let pat_probe_targets: pat => SubexpProbeTargets.t = ({ probe_targets, _ }) => probe_targets;
let pat_constraint: pat => Coverage.Constraint.t = ({ constraint_, _ }) => constraint_;

/* Thin dispatcher; detection logic lives in Mark.is_syntax_error. */
let is_syntax_error = (ci: t): bool =>
  Mark.is_syntax_error(sort_of(ci), marks_of(ci));

/* The dot and its label indicate the same projection. */
let projection_label = (info: t) =>
  switch (info) {
  | InfoExp({ user_term: { term: Dot(_, label), _ }, _ }) => Some(label)
  | InfoTyp({ user_term, _ }) =>
    switch (Typ.written_term(user_term)) {
    | ProdProjection(_, label)
    | Path(Select(_, _, label)) => Some(label)
    /* Only selections and product projections end in a label. */
    | _ => None
    }
  /* Other nodes have no projection label. */
  | _ => None
  };

let is_label = (info: t): bool =>
  switch (info) {
  | InfoTyp({ user_term, _ }) =>
    switch (Typ.written_term(user_term)) {
    | Label(_) => true
    /* Only a literal label counts at this site. */
    | _ => false
    }
  | InfoExp({ user_term: { term: LabelLit(_), _ }, _ })
  | InfoPat({ user_term: { term: LabelLit(_), _ }, _ })
  | InfoLabel(_) => true
  | InfoExp(_)
  | InfoPat(_)
  | InfoDrv(_)
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoHyp(_)
  | InfoMPat(_)
  | Secondary(_) => false
  };

let typ_is_constructor_expected = t =>
  switch (t) {
  | {
      expects:
        TypExpectation.ConstructorExpected(_) |
        TypExpectation.VariantExpected(_),
      _,
    } =>
    true
  | {
      expects:
        TypExpectation.TypeExpected | TypExpectation.AnyKindExpected |
        TypExpectation.ProductExpected |
        TypExpectation.EntryExpected |
        TypExpectation.ProjectionExpected,
      _,
    } =>
    false
  };

/* Typ.bind_local keeps the original id for paths resolved before
   substitution. Navigation follows the binder in this copy. */
let value_site = ({ name, id, _ }: Ctx.var_entry) => {
  let site =
    switch (TyVar.site(name)) {
    | Some(Binder(site) | PathRoot(site)) => site
    | Some(Builtin)
    | None => id
    };
  Id.equal(site, Id.invalid) ? None : Some(site);
};

let var_binding_site = (ctx, name) =>
  switch (Ctx.lookup_value(ctx, name)) {
  | Some(Variable(entry)) => value_site(entry)
  | Some(Constructor(_))
  | None => None
  };

/* The selected name, including through an unknown receiver. */
let selection_label = info =>
  switch (info) {
  | InfoPat({ user_term: { term: Qualified(_, label), _ }, _ }) =>
    Some(label)
  /* Only patterns extend the projections with a qualified label. */
  | _ => projection_label(info)
  };

/* If the info represents some kind of name binding which
   exists in the context, return the id where the binding occurs.

   `Var(name)` in `InfoTyp` is a type-variable reference only when the
   typ is in `TypeExpected` position. In a constructor-declaration
   position (`+ A(a)` / `+ B(b)` etc.) the `Var(name)` is the
   constructor's name being introduced, not a tvar reference; we
   return `None` there so the `var_highlight_ids` fallback uses the
   declaration's own id as the binding site. */
let binding_site = (~written, info: t): option(Id.t) => {
  /* Use the declaration selected by statics, including through aliases
     and module projections. Capitalized module names bind as variables. */
  let ctr_binding_id = (~ctx, ~ana, ~syn_ty, name) => {
    /* A synthetic arrow or poly demands an argument but says nothing
       about which declaration the application found in the result type. */
    let (ctx, target) =
      switch (Typ.written_term(ana), Typ.written_term(syn_ty)) {
      | (Poly(_), Poly(binder, body)) when Typ.is_syn_plus(ana) =>
        let (ctx, _, body) = Typ.under_binder(ctx, binder, body);
        (ctx, body);
      | (Arrow(_) | Poly(_), _) when Typ.is_syn_plus(ana) => (ctx, syn_ty)
      /* A written type selects the declaration. */
      | _ => (ctx, ana)
      };
    switch (MatchedTyp.ana_ctr_decl(ctx, name, target)) {
    | DeclaredInAna(id) => id
    | NotInAna =>
      let* entry = Ctx.lookup_ctr(ctx, name);
      Id.equal(entry.id, Id.invalid) ? None : Some(entry.id);
    };
  };
  let variable = (ctx, name) =>
    Option.bind(Ctx.lookup_var(ctx, name), ~f=value_site);
  switch (info) {
  /* Statics records a variable use even for a capitalized module name,
     but none for the metavariables in a filter. */
  | InfoExp({
      user_term: { term: Var(name) | Constructor(name, _), _ },
      co_ctx,
      ctx,
      _,
    })
      when CoCtx.has_any(co_ctx, [name]) =>
    variable(ctx, name)
  | InfoExp({
      user_term: { term: Var(_) | Constructor(_, Some(None)), _ },
      _,
    }) =>
    None
  | InfoDrv({
      term:
        Exp({ term: Quote(name), _ }) | Pat({ term: Quote(name), _ }) |
        Typ({ term: Quote(name), _ }) |
        TPat({ term: Quote(name), _ }),
      ctx,
      _,
    }) =>
    variable(ctx, name)
  | InfoExp({
      user_term: { term: Constructor(name, _), _ },
      ctx,
      ana,
      syn_ty,
      _,
    }) =>
    ctr_binding_id(~ctx, ~ana, ~syn_ty, name)
  | InfoPat({
      user_term: { term: Constructor(name, _), _ },
      ctx,
      ana,
      syn_ty,
      _,
    }) =>
    ctr_binding_id(~ctx, ~ana, ~syn_ty, name)
  | InfoTyp({ user_term, ctx, expects, _ } as typ_info) =>
    let* name = Typ.var_of(user_term);
    /* A constructor's own binding site in a sum is not a reference. */
    if (typ_is_constructor_expected(typ_info)) {
      None;
    } else {
      let* id =
        switch (expects) {
        | ProjectionExpected =>
          Option.bind(Ctx.lookup_var_named(ctx, name), ~f=value_site)
        | TypeExpected
        | AnyKindExpected
        | ProductExpected
        | EntryExpected
        | ConstructorExpected(_)
        | VariantExpected(_) =>
          let+ { id, written_at, _ } = Ctx.lookup_tvar_entry(ctx, name);
          /* An edit targets the written name even if its binder is implicit
             or identified by the parentheses around the parameter. */
          written ? Option.value(written_at, ~default=id) : id;
        };
      Id.equal(id, Id.invalid) ? None : Some(id);
    };
  | InfoDrv(_)
  /* The binders are not uses, and the other forms are not names. A livelit's
     name is one, but livelits are built in and have no binding site. */
  | InfoExp({
      user_term:
        {
          term:
            Invalid(_) | EmptyHole | MultiHole(_) | DynamicErrorHole(_) |
            Deferral(_) |
            Undefined |
            Atom(_) |
            DrvQuote(_) |
            ListLit(_) |
            Fun(_) |
            TypFun(_) |
            Tuple(_) |
            LabelLit(_) |
            Dot(_) |
            LivelitName(_) |
            Let(_) |
            Theorem(_) |
            Forall(_) |
            FixF(_) |
            TyAlias(_) |
            Use(_) |
            Ap(_) |
            TypAp(_) |
            DeferredAp(_) |
            If(_) |
            Seq(_) |
            Test(_) |
            HintedTest(_) |
            Filter(_) |
            Closure(_) |
            Parens(_) |
            Projector(_) |
            Cons(_) |
            ListConcat(_) |
            UnOp(_) |
            BinOp(_) |
            BuiltinFun(_) |
            Match(_) |
            TupleExtension(_) |
            Asc(_) |
            Module(_) |
            ModuleExp(_),
          _,
        },
      _,
    })
  | InfoPat({
      user_term:
        {
          term:
            Invalid(_) | EmptyHole | MultiHole(_) | Wild | Atom(_) | ListLit(_) |
            Cons(_) |
            Var(_) |
            Tuple(_) |
            LabelLit(_) |
            Qualified(_) |
            TypeParams(_) |
            Parens(_) |
            Projector(_) |
            Ap(_) |
            Asc(_),
          _,
        },
      _,
    })
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoHyp(_)
  | InfoMPat(_)
  | InfoLabel(_)
  | Secondary(_) => None
  };
};

let get_binding_site = binding_site(~written=false);
let written_binding_site = binding_site(~written=true);

let rec pre_labeled_info = (info: t): t =>
  switch (info) {
  | InfoExp({
      label_inference:
        Some(SingletonLabelInference({ pre_labeled_info: pli, _ })),
      _,
    }) =>
    pre_labeled_info(InfoExp(pli))
  | InfoPat({
      label_inference:
        Some(SingletonLabelInference({ pre_labeled_info: pli, _ })),
      _,
    }) =>
    pre_labeled_info(InfoPat(pli))
  | _ => info
  };
