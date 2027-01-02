/* STATICS.re

      This module determines the statics semantics of a program. This
      includes the type information and the elaboration for expressions
      and patterns.

   */

open Util;

/* During a traversal of a large type there is one map in use. Accumulate
   its new infos in a table and build the search tree once. Otherwise a
   record with n² projections takes n² log n work to index its tiles.
   Publish before going into a different sort or marking an earlier info. */
module Written = {
  type t = ref(option(Hashtbl.t(Id.t, Info.t)));
  let start = pending =>
    if (Option.is_none(pending^)) {
      pending := Some(Hashtbl.create((module Id)));
    };
  let put = (pending, ids, info, m) =>
    switch (pending^) {
    | None => StaticsBase.Map.add_info(ids, info, m)
    | Some(table) =>
      List.iter(ids, ~f=key => Hashtbl.set(table, ~key, ~data=info));
      m;
    };
  let lookup_typ = (pending, m, id) =>
    switch (Option.bind(pending^, ~f=table => Hashtbl.find(table, id))) {
    | Some(Info.InfoTyp(info)) => Some(info)
    /* An entry of another sort still shadows an older type at this id. */
    | Some(_) => None
    | None => StaticsBase.Map.lookup_typ(id, m)
    };
  let publish = (pending, m) =>
    switch (pending^) {
    | None => m
    | Some(table) =>
      pending := None;
      let added = Id.Map.of_table(table);
      Id.Map.merge_skewed(m, added, ~combine=(~key as _, _, info) => info);
    };
};

/* The infos of the types gone through in one written type: of each object, by
   whether a type is expected (or one of any kind). See
   resolved_utyp_to_info_map. */
type typ_infos = {
  infos: TypWalk.visits(list((bool, Info.typ))),
  pending: Written.t,
};
let new_typ_infos = () => {
  infos: TypWalk.visits(),
  pending: ref(None),
};

/* A binder changes only the entries that depend on it. An outer record T
   read under a fresh rec U can still use all the results for T's fields. */
let under_names = (names, seen: typ_infos) => {
  infos: TypWalk.under(names, seen.infos),
  pending: seen.pending,
};
let under_type_binder = tp => under_names(TPat.tyvars_of(tp));
include StaticsBase;
open DefinitionWalk;
let add_info = Map.add_info;
let add_missing_info = Map.add_missing_info;

/* A dot asks for all the labels that can follow it. Judge their kinds
   only if a type function would need to be applied at that dot. */
type product = {
  head: Typ.t,
  labels: list(string),
  to_apply: Lazy.t(list(string)),
};
let product: (~path: bool=?, typ_infos, Ctx.t, Typ.t) => product = {
  let read = (~path, ctx, ty) => {
    let head =
      path ? Typ.projection_head(ctx, ty) : MatchedTyp.head(ctx, ty);
    let fields =
      switch (Typ.written_tuple(head)) {
      | Entries(ts) => List.filter_map(ts, ~f=Typ.match_tup_label)
      | NoTuple
      | MayBeTuple => []
      };
    {
      head,
      labels: List.map(fields, ~f=fst),
      to_apply:
        lazy(
          List.filter_map(fields, ~f=((name, ty)) =>
            switch (Kinding.kind_of_typ(ctx, ty)) {
            | Arrow(_) => Some(name)
            | Unknown
            | Type => None
            }
          )
        ),
    };
  };
  /* VALID while checking one written type in one scope. Each use of
     A(t) has ids of its own. They have no part in the labels or the
     shape shown in the inspector. The actual projection keeps them. */
  let scopes = ObjectTable.create();
  (~path=false, seen, ctx, ty) =>
    switch (TypHash.hash(ty)) {
    | None => read(~path, ctx, ty)
    | Some(key) =>
      let table =
        ObjectTable.find_or_add(
          scopes, TypWalk.table_for([ty], seen.infos), () =>
          Hashtbl.Poly.create()
        );
      Hashtbl.find_or_add(table, (path, key), ~default=() =>
        read(~path, ctx, Typ.all_ids_temp(ty))
      );
    };
};

/* The custom statics of a call's head: a builtin named by a variable, or
   the builtin value itself, which a stuck call keeps as its head after
   evaluation (#3289) */
let custom_statics_of_head =
    (ctx: Ctx.t, fn: Exp.t): option(Ctx.custom_statics) =>
  switch (Exp.strip_wrappers(fn).term) {
  | Var(v) =>
    switch (Ctx.lookup_value(ctx, v)) {
    | Some(Variable({ custom_statics, _ })) => custom_statics
    | Some(Constructor(_))
    | None => None
    }
  | BuiltinFun(name) =>
    Ctx.lookup_var(Builtins.ctx_init(None), name)
    |> Option.bind(_, ~f=(e: Ctx.var_entry) => e.custom_statics)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
  | Let(_)
  | Theorem(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Module(_)
  | ModuleExp(_)
  | Parens(_)
  | Projector(_) => None
  };

/* Whether a branch of the ifs and cases that give `e`'s value is of unknown
   type, given the infos `e` was synthesized with. */
let has_branch_of_unknown_type = (m: Map.t, e: Exp.t): bool => {
  let is_unknown = (branch: Exp.t) =>
    switch (Map.lookup_exp(Exp.rep_id(branch), m)) {
    | Some({ elab_syn_ty, ctx, _ }) => Typ.is_unknown(ctx, elab_syn_ty)
    | None => false
    };
  LabeledTupleStaticsHelpers.exists_in_value_positions(~f=is_unknown, e);
};

/* The first pass finds each checked member's own type, including those
   nested in it. A second pass to report errors may have a more precise
   signature from outside, so compare the type again there, without running
   another first pass at every level (see binding_item). */
type trial = {
  bindings: list((string, Typ.t)),
  fits: bool,
};
type settling =
  | Unsettled
  | Trying(ref(Id.Map.t(trial)))
  | Settled(Id.Map.t(trial));

/* The items of a module body checked in order: see [uexp_to_info_map]'s
   `Module` arm. */
type checked_items = {
  items: list(Mod.t),
  members: list(Sig.t), /* export types, still inside the body */
  inner: Ctx.t,
  siblings: Ctx.TyVarMap.t(Grammar.member_root),
  checked: list(Var.t), /* value members checked against the signature on their item */
  /* A disagreement at this level or below. What the member defines
     and what the following items see. */
  disputes: list((Grammar.member_root, (Typ.t, Typ.t))),
  /* What is known of its values, by their labels. */
  known: list((string, Known.t)),
  co_ctx: CoCtx.t,
  probe_targets: SubexpProbeTargets.t,
};

let directly_applied =
  fun
  | TypeArgument(_)
  | Direct(_) => true
  | BeforeDot
  | Unapplied
  | Deferred(_) => false;

let applied_to_value =
  fun
  | Direct(_)
  | Deferred(_) => true
  | BeforeDot
  | Unapplied
  | TypeArgument(_) => false;

let constructor_target = (head, ana) =>
  switch (head) {
  | BeforeDot
  | Unapplied => ana
  | TypeArgument(target)
  | Direct(target)
  | Deferred(target) => target
  };

/* Resolve the head of C(x) at the constructor declared by the result.
   If C takes no argument we still know which C it is. Check it against
   the same arrow as any other function position. */
let any_fn = Arrow(syn, syn) |> Typ.temp;
let constructor_head = (~deferred=false, ctx, ana, name) =>
  switch (ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana, name)) {
  /* The expected result identifies the family even under several arrows.
     A deferred call still has its input arrow. Only a full call
     needs another arrow for owner_args to count. */
  | Some(_) when Typ.is_arrow(ctx, ana) => (
      any_fn,
      deferred ? ana : Arrow(syn, ana) |> Typ.temp,
    )
  | Some(ty) => (Typ.written_arrow(ty) ? ty : any_fn, ty)
  | None => (any_fn, any_fn)
  };

/* A capitalized name may name a variable, as a module's name does. */
let fn_ana = (~deferred, ctx: Ctx.t, ana: Typ.t, fn: Exp.t) => {
  let names_variable = name =>
    switch (Ctx.lookup_value(ctx, name)) {
    | Some(Variable(_)) => true
    | Some(Constructor(_))
    | None => false
    };
  switch (Exp.strip_wrappers(fn).term) {
  | Constructor(name, _) when !names_variable(name) =>
    constructor_head(~deferred, ctx, ana, name)
  /* C@<T> needs the result to find C's family. The type arguments
     themselves determine which instance is applied here. */
  | Dot(_)
  | TypAp(_) => (any_fn, ana)
  /* Any other function synthesizes its type. */
  | _ => (any_fn, any_fn)
  };
};

/* Does the pattern name a field the type leaves open, including inside
   nested tuples? A written label hole (?=1, b=2) must stay on the value. */
let rec names_open_field = (ctx, p: Pat.t, ty: Typ.t): bool => {
  let named = entry => Option.is_some(TupleEntry.known_label_name(entry));
  let bare = Pat.unannotated(p);
  let source =
    switch (Pat.strip_wrappers(p).term) {
    | Asc(_, ty) => ty
    /* Only an explicit pattern ascription supplies its own type. */
    | _ => ty
    };
  switch (bare.term) {
  | Tuple(ps) =>
    let has_labeled =
      Option.is_some(LabeledTupleStaticsHelpers.labeled_pattern(bare));
    switch (Typ.tuple_type(ctx, source)) {
    | Entries(ts) when List.length(ts) == List.length(ps) =>
      List.exists2_exn(ps, ts, ~f=(p_entry, t_entry) =>
        has_labeled
        && Poly.equal(Typ.label_claim(t_entry), Open)
        && named(p_entry)
        || names_open_field(
             ctx,
             TupleEntry.value(p_entry),
             TupleEntry.value(t_entry),
           )
      )
    | MayBeTuple =>
      has_labeled
      && List.exists(ps, ~f=named)
      || List.exists(ps, ~f=p_entry =>
           names_open_field(ctx, TupleEntry.value(p_entry), source)
         )
    | Entries(_)
    | NoTuple => false
    };
  /* Only tuple patterns carry field labels. */
  | _ => false
  };
};

/* Check a label demand at the boundary where the definition meets the
   pattern. In (a=x,y):? the tuple under the ? supplies the labels. In
   (p:T):? it is T that comes next. Using p's labels instead could reorder
   the value before T has seen it. */
let cast_for_let_labels = (ctx, p, pat_ty, d, def_ty, m) =>
  if (names_open_field(ctx, p, def_ty)) {
    let p = Pat.strip_wrappers(p);
    let (inner, source) =
      switch (p.term) {
      | Asc(inner, ty) => (Pat.strip_wrappers(inner), ty)
      /* With no annotation the pattern meets the definition itself. */
      | _ => (p, def_ty)
      };
    let target =
      switch (Map.lookup_pat(Pat.rep_id(inner), m)) {
      | Some(info) => info.ty
      | None => pat_ty
      };
    let d =
      phys_equal(source, def_ty)
        ? d : cast_unless_equal(ctx, source, d, def_ty);
    Typ.is_consistent(ctx, source, target)
      ? cast_in_program(ascribe_argument(ctx, target), d, source, m)
      : (d, m);
  } else {
    (d, m);
  };

/* Whether every variable `p` binds is under an ascription, which alone then
   says the variable's type: what the pattern is matched with does not refine
   it, also where the ascription has a `?` in it. Nor does that reorder a
   tuple's entries, so that another of two variables with one name would be the
   last: it was settled against the pattern's own type. */
let rec ascribes_all_variables = (p: Pat.t): bool =>
  switch (p.term) {
  | Var(_) => false
  | TypeParams(_)
  | Asc(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | LabelLit(_)
  | Qualified(_)
  | Constructor(_) => true
  | Parens(p)
  | Projector(_, p) => ascribes_all_variables(p)
  | Tuple(ps) =>
    List.for_all(ps, ~f=entry =>
      ascribes_all_variables(TupleEntry.value(entry))
    )
  | ListLit(ps) => List.for_all(ps, ~f=ascribes_all_variables)
  | Cons(p1, p2) => ascribes_all_variables(p1) && ascribes_all_variables(p2)
  /* The head binds nothing (Pat.bindings). */
  | Ap(_, p) => ascribes_all_variables(p)
  };

/* The parts of `e` that its type does not depend on, so that a pass for the
   type alone leaves them out. This is the one place that says so: a rule goes
   to its parts as ever, and its `go` does nothing at these.
   `go` knows them by object, not by place. That is enough, as no term has one
   object in two places: substitution copies a value wherever it puts it.

   It lists the parts that are checked against a type written elsewhere. A
   labeled tuple type written there has the part looked at twice, once for its
   type alone (see the end of uexp_to_info_map). If that pass went into such
   parts of its own, the passes would double at each level of nesting.

   Nothing may read what comes of such a part, be it by way of the info map. */
let parts_type_ignores = (ctx: Ctx.t, e: Exp.t): list(Exp.t) => {
  /* The binders have their types in the scope from the definition, unless
     each is ascribed one. Function sugar is checked as the binding it stands
     for, whose function has the ascription in it. */
  let of_binding = (p: Pat.t, def: Exp.t) =>
    Option.is_none(SugaredLet.detect(p)) && ascribes_all_variables(p)
      ? [def] : [];
  switch (e.term) {
  | Asc(e, _) => [e]
  /* A fact binds no value whose type the body could need. Only the
     full pass needs the statement, to check it and record the rule. */
  | Theorem(_, statement, _) => [statement]
  | Let(p, def, _) => of_binding(p, def)
  | Module(items) =>
    List.concat_map(items, ~f=(item: Mod.t) =>
      switch (item.term) {
      | ModLet(p, def)
      | ModRenamed(_, p, def) => of_binding(p, def)
      | ModuleMod(mp, def) => of_binding(MPat.to_pat(mp), def)
      | ModType(_)
      | ModExp(_)
      | ModVal(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => []
      }
    )
  /* A call has the type the function returns, whatever it is given. But a
     builtin with statics of its own reads the type of its argument. */
  | Ap(_, fn, arg) =>
    Option.is_none(custom_statics_of_head(ctx, fn)) ? [arg] : []
  /* What is left to give depends on which arguments are a `_`, and on their
     labels, which are not among these, but not on what the others are. Nor
     does it for those builtins, which read a type only once they have all. */
  | DeferredAp(_, args) => List.map(args, ~f=TupleEntry.value)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | TypAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Parens(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  /* The rule goes only to the let this stands for. */
  | ModuleExp(_)
  | Projector(_) => []
  };
};

/* What stands for the info of a part that is left out: nothing reads it but to
   build other parts of an info that nothing reads. */
let ignored_info = (~ctx, ~ana: Typ.t, ~ancestors, e: Exp.t): Info.exp => {
  cls: Cls.Exp(Exp.cls_of_term(e.term)),
  known: Known.nothing,
  elab_syn_ty: ana,
  disputed: None,
  syn_ty: ana,
  marks: [],
  ana,
  message: Message.Exp(Default),
  warnings: [],
  ctx,
  typ_ctx: ctx,
  co_ctx: CoCtx.empty,
  probe_targets: SubexpProbeTargets.empty,
  ancestors,
  user_term: e,
  elab_term: e,
  program: {
    program_term: e,
    inserted: [],
    co_ctx: CoCtx.empty,
    probe_targets: SubexpProbeTargets.empty,
  },
  label_inference: None,
  inferred_label: None,
};

/* First name what leaves the pattern. Of the hidden names in the result,
   preserve those already known from the given scope and type. */
let project_pattern_type = (~ctx, ~only_type, ~inner, ~preserve, ty) => {
  let (scope, ana) = preserve;
  Path.result(
    ~ctx,
    ~inner=scope,
    ~only_type,
    ~ana,
    ~expected=syn,
    ~typ=ty,
    Known.nothing,
  ).
    typ(
    Typ.leave_scope(~inner, ~outer=ctx, ()).typ(ty),
  );
};

/* The type of a part of a list pattern outside of it. What it asks of its own
   names nothing there can say. A name that had ended before is not its own: it
   stays, as it is what tells two hidden types apart. */
let outside_part = (~ctx, ~only_type, ~inner, ty) =>
  project_pattern_type(~ctx, ~only_type, ~inner, ~preserve=(inner, ty), ty);

/* On the spine of a cons chain, the preview needs only the synthesized
   type. The binding pass then knows it for every tail. Coverage needs the
   whole elaborated pattern but no further refinement. It has the map of
   the pass that made the elaboration, if there was one. */
type list_pass =
  | Refine
  | PreviewTail
  | RefinedTail
  | Unrefined(Map.t);

/* only_type is set when the caller reads nothing but the type of the
   expression it is working out. An expression inside a type, or inside a hole
   of any sort but expressions, has no part in that type, so the functions below
   for the other sorts then go no further than the node they are given. Patterns
   are still walked, for the types they bind.

   A label says what it is itself, so nothing inside a malformed one is walked
   either.

   All of these take only_type as a required argument, so that a new rule cannot
   forget to pass it on: one full pass where the type would do makes the time
   exponential in the nesting of recursive lets (see Let). */
let rec any_to_info_map =
        (
          ~defining,
          ~only_type: bool,
          ~ctx: Ctx.t,
          ~ancestors,
          ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
          any: Any.t,
          m: Map.t,
        )
        : (CoCtx.t, Any.t, Map.t) =>
  switch (any) {
  /* Whatever the sort: a type does not depend on it (see above). */
  | _ when only_type => (CoCtx.empty, any, m)
  | Exp(e) =>
    let ({ co_ctx, _ }: Info.exp, elab, m) =
      uexp_to_info_map(~defining, ~ctx, ~ancestors, ~probe_ids, e, m);
    (co_ctx, Exp(elab), m);
  | Pat(p) =>
    let (info, elab, m) =
      upat_to_info_map(
        ~defining,
        /* A pattern in a hole has no body in which to use its names. */
        ~warn_unused=false,
        ~only_type,
        ~is_synswitch=false,
        ~co_ctx=CoCtx.empty,
        ~ancestors,
        ~ctx,
        ~probe_ids,
        p,
        m,
      );
    (info.typ_co_ctx, Pat(elab), m);
  | TPat(tp) =>
    let (info, m) = utpat_to_info_map(~only_type, ~ctx, ~ancestors, tp, m);
    (info.co_ctx, TPat(tp), m);
  | Typ(ty) =>
    let (info, m) = utyp_to_info_map(~only_type, ~ctx, ~ancestors, ty, m);
    (info.co_ctx, Typ(ty), m);
  | Drv(drv) =>
    let (co_ctx, m) = drv_to_info_map(drv, m, ~ctx, ~ancestors, ~sort=Jdmt);
    (co_ctx, Drv(drv), m);
  | Rul(r) =>
    rul_to_info_map(~defining, ~only_type, ~ctx, ~ancestors, ~probe_ids, r, m)
  | Mod(m_term) =>
    mod_to_info_map(
      ~defining,
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids,
      m_term,
      m,
    )
  | Sig(s_term) =>
    sig_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, s_term, m)
  | MPat(mp_term) =>
    mpat_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, mp_term, m)
  | Label(l) =>
    let (co_ctx, l, m) =
      label_to_info_map(
        ~defining,
        ~only_type,
        ~ctx,
        ~ancestors,
        ~probe_ids,
        l,
        m,
      );
    (co_ctx, Label(l), m);
  | Hyp(h) =>
    let (co_ctx, h, m) =
      hyp_to_info_map(
        ~defining,
        ~only_type,
        ~ctx,
        ~ancestors,
        ~probe_ids,
        h,
        m,
      );
    (co_ctx, Hyp(h), m);
  | Any () => (CoCtx.empty, Any(), m)
  }
and multi =
    (
      ~defining,
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      m,
      tms,
    )
    : (list(CoCtx.t), list(Any.t), Map.t) => {
  let part =
    any_to_info_map(~defining, ~only_type, ~ctx, ~ancestors, ~probe_ids);
  let (m, results) =
    List.fold_map(
      tms,
      ~init=m,
      ~f=(m, any) => {
        let (co_ctx, any_elab, m) = part(any, m);
        (m, (co_ctx, any_elab));
      },
    );
  let (co_ctxs, tms_elab) = List.unzip(results);
  (co_ctxs, tms_elab, m);
}
/* With the variables that the derivation quotes, which are uses of them. */
and drv_to_info_map =
    (drv: Drv.Any.t, m: Map.t, ~ctx, ~ancestors, ~sort: DrvSort.t)
    : (CoCtx.t, Map.t) => {
  let quoted = ref([]);
  let rec go = (drv: Drv.Any.t, m, ~sort: DrvSort.t) => {
    let add = info => add_info(Drv.Any.ids(drv), InfoDrv(info));
    let info = DrvInfo.derived(drv, ~ctx, ~ancestors, ~sort);
    let add_quote = (x, m) => {
      quoted :=
        [
          CoCtx.singleton(
            x,
            Drv.Any.rep_id(drv),
            DrvQuoteTy(sort) |> Typ.temp,
          ),
          ...quoted^,
        ];
      /* Its type can be named by an alias. */
      let typ =
        Ctx.lookup_var(ctx, x)
        |> Option.map(~f=({ typ, _ }: Ctx.var_entry) => Typ.head(ctx, typ));
      switch (typ, Option.map(typ, ~f=Typ.written_term)) {
      | (_, Some(DrvQuoteTy(s))) when DrvSort.equal(sort, s) =>
        m |> add(info)
      | (_, Some(Unknown(_))) => m |> add(info)
      | (Some(typ), _) =>
        m
        |> add({
             ...info,
             status: InHole(VarNoJoin(sort, typ)),
           })
      | (None, _) =>
        m
        |> add({
             ...info,
             status: InHole(FreeVar),
           })
      };
    };
    let add = add(info);
    switch (drv) {
    | Exp(exp) =>
      switch (exp.term) {
      | Hole(hole) => m |> go_hole(hole, ~sort) |> add
      | Var(_) => m |> add
      | Quote(x) => m |> add_quote(x)
      | Parens(e) => m |> go(Exp(e), ~sort) |> add
      | Val(e) => m |> go_exp(e) |> add
      | Eval(e1, e2) => m |> go_exp(e1) |> go_exp(e2) |> add
      | Entail(ctx, p) => m |> go_ctx(ctx) |> go_prop(p) |> add
      | Consistent(t1, t2) => m |> go_typ(t1) |> go_typ(t2) |> add
      | MatchedArrow(t1, t2)
      | MatchedProd(t1, t2)
      | MatchedSum(t1, t2) => m |> go_typ(t1) |> go_typ(t2) |> add
      | Ctx(es) =>
        List.fold_left(~f=(m, e) => m |> go_prop(e), ~init=m, es) |> add
      | Cons(e1, e2) => m |> go_prop(e1) |> go_ctx(e2) |> add
      | Concat(e1, e2) => m |> go_ctx(e1) |> go_ctx(e2) |> add
      | And(p1, p2)
      | Or(p1, p2)
      | Impl(p1, p2) => m |> go_prop(p1) |> go_prop(p2) |> add
      | Truth
      | Falsity => m |> add
      | Type(t) => m |> go_typ(t) |> add
      | HasType(e, t)
      | Syn(e, t)
      | Ana(e, t) => m |> go_exp(e) |> go_typ(t) |> add
      | NumLit(_) => m |> add
      | Neg(e) => m |> go_exp(e) |> add
      | BinOp(_, e1, e2) => m |> go_exp(e1) |> go_exp(e2) |> add
      | True
      | False => m |> add
      | If(e1, e2, e3) =>
        m |> go_exp(e1) |> go_exp(e2) |> go_exp(e3) |> add
      | Let(p, e1, e2) => m |> go_pat(p) |> go_exp(e1) |> go_exp(e2) |> add
      | Fix(p, e)
      | Fun(p, e) => m |> go_pat(p) |> go_exp(e) |> add
      | Ap(e1, e2) => m |> go_exp(e1) |> go_exp(e2) |> add
      | Tuple(es) =>
        List.fold_left(~f=(m, e) => m |> go_exp(e), ~init=m, es) |> add
      | Pair(e1, e2) => m |> go_exp(e1) |> go_exp(e2) |> add
      | Triv => m |> add
      | PrjL(e)
      | PrjR(e) => m |> go_exp(e) |> add
      | InjL(e)
      | InjR(e) => m |> go_exp(e) |> add
      | Roll(e) => m |> go_exp(e) |> add
      | Unroll(e) => m |> go_exp(e) |> add
      | ExpHole => m |> add
      | Case(e, x, e1, y, e2) =>
        m
        |> go_exp(e)
        |> go_pat(x)
        |> go_exp(e1)
        |> go_pat(y)
        |> go_exp(e2)
        |> add
      }
    | Pat(pat) =>
      switch (pat.term) {
      | Hole(hole) => m |> go_hole(hole, ~sort) |> add
      | Quote(x) => m |> add_quote(x)
      | Var(_) => m |> add
      | Parens(p) => m |> go_pat(p) |> add
      | Cast(p, t) => m |> go_pat(p) |> go_typ(t) |> add
      | Pair(p1, p2) => m |> go_pat(p1) |> go_pat(p2) |> add
      | InjL(p)
      | InjR(p) => m |> go_pat(p) |> add
      }
    | Typ(ty) =>
      switch (ty.term) {
      | Hole(hole) => m |> go_hole(hole, ~sort) |> add
      | Quote(x) => m |> add_quote(x)
      | Var(_) => m |> add
      | Parens(t) => m |> go_typ(t) |> add
      | Num => m |> add
      | Bool => m |> add
      | Arrow(t1, t2) => m |> go_typ(t1) |> go_typ(t2) |> add
      | Prod(t1, t2) => m |> go_typ(t1) |> go_typ(t2) |> add
      | Unit => m |> add
      | Sum(t1, t2) => m |> go_typ(t1) |> go_typ(t2) |> add
      | Rec(p, t) => m |> go_tpat(p) |> go_typ(t) |> add
      | TypHole => m |> add
      }
    | TPat(tp) =>
      switch (tp.term) {
      | Hole(hole) => m |> go_hole(hole, ~sort) |> add
      | Quote(x) => m |> add_quote(x)
      | Var(_) => m |> add
      }
    };
  }
  /* What is quoted in the parts of a malformed term is read too. An expression
     among them is taken to be of the sort of the place, SORT, where that is one
     that expressions have: a judgement, a context or a proposition too. */
  and go_hole = (hole: DrvTermBase.type_hole, m, ~sort: DrvSort.t) =>
    switch (hole) {
    | MultiHole(parts) =>
      let sort_of = (part: Drv.Any.t) =>
        switch (part) {
        | Exp(_) =>
          switch (sort) {
          | Jdmt
          | Ctx
          | Prop
          | Exp => sort
          | Pat
          | Typ
          | TPat => Exp
          }
        | Pat(_)
        | Typ(_)
        | TPat(_) => Drv.Any.sort(part)
        };
      List.fold_left(
        ~f=(m, part) => m |> go(part, ~sort=sort_of(part)),
        ~init=m,
        parts,
      );
    | AbbrNotVar
    | AbbrNotFound
    | AbbrNotDrvTerm
    | Invalid(_)
    | EmptyHole => m
    }
  and go_ctx = ctx => go(Exp(ctx), ~sort=Ctx)
  and go_prop = prop => go(Exp(prop), ~sort=Prop)
  and go_exp = exp => go(Exp(exp), ~sort=Exp)
  and go_pat = pat => go(Pat(pat), ~sort=Pat)
  and go_typ = typ => go(Typ(typ), ~sort=Typ)
  and go_tpat = tpat => go(TPat(tpat), ~sort=TPat);
  let m = go(drv, m, ~sort);
  (CoCtx.union(List.rev(quoted^)), m);
}
and uexp_to_info_map =
    /* Names of enclosing module definitions, for diagnostics only.
       An outer binding of the same name is still in scope. */
    (
      ~defining=[],
      ~plain_scope=None,
      ~pass=None,
      ~result=false,
      ~ctx: Ctx.t,
      ~ana=syn,
      ~is_in_filter=false,
      /* At an application head, the type to use for constructor lookup.
         A constructor there needs no cast to itself (ascribe_constructor). */
      ~ap_head=Unapplied,
      /* Whether the caller reads nothing but the type this gives UEXP. The
         co_ctx, elaboration and infos may then lack those of the parts that
         are left out (see parts_type_ignores), or come from an earlier pass
         over a definition than the final one (see Let). Leaving this out is
         always right, and only costs time. */
      ~only_type=false,
      /* Whether ana is written at UEXP, as S is in `(UEXP : S)`. Then a module
         may have more members than S (ModuleHelpers.fits). */
      ~ana_written=false,
      /* The enclosing signature can guide a nested literal without
         sealing it before the rest of the module has been checked. */
      ~guide=None,
      ~settling=Unsettled,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      /* What the let that [uexp] is the definition of quantifies it over, and
         what the annotation around it lets it name
         (ImplicitQuantification.wrap_exp) */
      ~own_tvars=[],
      ~scope=ImplicitQuantification.empty_scope,
      ~chain=ImplicitQuantification.empty_chain,
      uexp: Exp.t,
      m: Map.t,
    )
    : (Info.exp, Exp.t, Map.t) => {
  run(
    exp_step(
      ~defining,
      ~plain_scope,
      ~pass,
      ~result,
      ~ctx,
      ~ana,
      ~is_in_filter,
      ~ap_head,
      ~only_type,
      ~ana_written,
      ~guide,
      ~settling,
      ~ancestors,
      ~probe_ids,
      ~own_tvars,
      ~scope,
      ~chain,
      uexp,
      m,
    ),
  );
}
and exp_step =
    (
      ~defining,
      ~plain_scope=None,
      ~pass,
      ~result,
      ~ctx,
      ~ana,
      ~is_in_filter,
      ~ap_head=Unapplied,
      ~only_type,
      ~ana_written=false,
      ~guide,
      ~settling,
      ~ancestors,
      ~probe_ids,
      ~own_tvars=[],
      ~scope,
      ~chain=ImplicitQuantification.empty_chain,
      uexp,
      m,
    ) => {
  /* The pass is a permission to split at item boundaries. A type-only
     analysis can be incomplete. Disputed trials must write their table. */
  let pass =
    switch (settling) {
    | Unsettled when !only_type => active(pass)
    | _ => None
    };
  let scope = ImplicitQuantification.enter(scope, uexp);
  let check = (pass, m) => {
    let go =
      uexp_to_info_map_core(
        ~defining,
        ~plain_scope,
        ~pass,
        ~guide,
        ~result,
        ~is_in_filter,
        ~ana_written,
        ~settling,
        ~only_type,
        ~ancestors,
        ~probe_ids,
        ~scope,
      );
    switch (
      ImplicitQuantification.wrap_exp(
        ~ctx,
        ~ana,
        ~own=own_tvars,
        ~scope,
        ~chain,
        uexp,
      )
    ) {
    | None => go(~ctx, ~ana, ~ap_head, ~chain, uexp, m)
    | Some((wrapped, chain)) =>
      /* The user sees the body of an implicit typfun. Lifting it into a
         singleton returns the tuple's types to the caller, but records the
         entry's types, marks and inferred labels on the wrapper. */
      let (info, elab, m) = run(go(~ctx, ~ana, ~chain, wrapped, m));
      let entry =
        Map.lookup_exp(Exp.rep_id(wrapped), m)
        |> Option.value(~default=info);
      let m = set_marks_exp(m, wrapped, []);
      Done(
        switch (Map.lookup_exp(Exp.rep_id(uexp), m)) {
        | Some(inner) =>
          let marks = inner.marks @ entry.marks;
          let visible = (source: Info.exp): Info.exp => {
            ...inner,
            typ_ctx: source.typ_ctx,
            ana: source.ana,
            syn_ty: source.syn_ty,
            elab_syn_ty: source.elab_syn_ty,
            known: source.known,
            /* The labels can be put around the typfun or in it. */
            label_inference:
              Option.first_some(
                source.label_inference,
                inner.label_inference,
              ),
            marks,
            message: source.message,
          };
          /* If the body itself was lifted, the cursor is on its innermost
             entry, inside the implicit function. A lift around the function
             instead leaves the function as the entry at the cursor. */
          let written =
            switch (inner.label_inference) {
            | Some(SingletonLabelInference(_)) => inner
            | Some(MultiLabelInference(_))
            | None => entry
            };
          let m =
            add_info(Exp.info_ids(uexp), InfoExp(visible(written)), m);
          /* The enclosing expression uses the elaboration of the whole wrapper. */
          let value = visible(info);
          (
            {
              ...value,
              elab_term: elab,
              co_ctx: info.co_ctx,
              probe_targets: info.probe_targets,
            },
            elab,
            m,
          );
        | None => (info, elab, m)
        },
      );
    };
  };
  switch (pass) {
  | None => check(None, m)
  | Some(walk) =>
    switch (Exp.strip_wrappers(uexp).term) {
    | Module(_)
    | ModuleExp(_)
    | Let(_)
    | Seq(_)
    | TyAlias(_)
    | Use(_)
    | Filter(_)
    | Theorem(_) => check(pass, m)
    | _ =>
      let source = {
        term: uexp,
        result,
        ana,
        guide,
        ap_head,
        chain,
        own_tvars,
      };
      Done(
        DefinitionWalk.statement(
          ~pass=walk,
          ~mode={
            defining,
            scope,
            ana_written,
            is_in_filter,
          },
          ~ctx,
          ~ancestors,
          source,
          m,
          m =>
          run(check(None, m))
        ),
      );
    }
  };
}
and uexp_to_info_map_core =
    (
      ~defining,
      ~plain_scope=None,
      ~pass,
      ~guide=None,
      ~result,
      ~ctx: Ctx.t,
      ~ana,
      ~ana_written=false,
      ~settling,
      ~is_in_filter,
      ~ap_head=Unapplied,
      ~only_type: bool,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit),
      ~scope,
      ~chain,
      uexp: Exp.t,
      m: Map.t,
    )
    : walk((Info.exp, Exp.t, Map.t)) => {
  let ids = Exp.info_ids(uexp);
  let (term, rewrap) = Exp.unwrap(uexp);
  let leaves_out_at_ana: leaves_out = ana_written ? At_signature : Nothing;
  /* How what is known of an expression of type [ty] lets it fit ana. */
  let fit_at = (~known, ~leaves_out: leaves_out, ~ctx, ~ana, ty) => {
    let (seal, holes) =
      switch (leaves_out) {
      | Nothing => (false, Sig.no_holes)
      | At_signature => (true, Sig.no_holes)
      | If_written_out(holes) => (true, holes)
      };
    ModuleHelpers.fits(~seal, ~holes, ctx, ~known, ~ana, ty);
  };
  let add =
      (
        ~user_term=uexp,
        ~elab_term as program_term: Exp.t,
        /* The casts that the rule puts around that, outermost first */
        ~casts: Exp.t => list(Exp.t)=_ => [],
        ~elab_syn_ty: Typ.t,
        ~syn_ty=elab_syn_ty,
        ~disputed: Typ.t => option((Typ.t, Typ.t))=_ => None,
        /* None is kept of what has an error: it has the type that its place
           expects of it, whatever it is. */
        ~known: Known.t=Known.nothing,
        ~marks: list(Mark.t)=[],
        ~warnings: list(Warning.list_item)=[],
        ~ctx=ctx,
        ~ana=ana,
        ~ancestors=ancestors,
        ~co_ctx: CoCtx.t,
        ~probe_targets: SubexpProbeTargets.t=SubexpProbeTargets.empty,
        ~message: option(Message.t)=?,
        ~label_inference: option(Info.label_inference(Info.exp))=None, // TODO[Matt]: combine with message
        ~inferred_label: option(string)=None,
        ~cls: Cls.t=Cls.Exp(Exp.cls_of_term(user_term.term)),
        /* Whether a mismatch with ana is marked on this node. False where
           the rule's own marks already say why it does not fit; it settles
           on ana either way. */
        ~mark_mismatch=true,
        ~fits_without_marked=lazy(false),
        /* Whether the node settles on what ana says beyond [elab_syn_ty], as a
           constructor does. */
        ~refined_by_ana=false,
        /* How many entries a tuple is written with, for that mark. */
        ~written_size: option(int)=?,
        ~leaves_out=leaves_out_at_ana,
        m: Map.t,
      )
      : (Info.exp, Exp.t, Map.t) => {
    let met = Typ.meet(ctx, ana, elab_syn_ty);
    let casts = casts(program_term);
    /* It can still fit by what is known of it and by its parts. Then it is one of
       ana from here on, in the elaboration too. */
    let fit = fit_at(~known, ~leaves_out, ~ctx, ~ana);
    let (coerced, is_undecided) =
      switch (met) {
      | Some(_) => (None, false)
      | None =>
        switch (fit(elab_syn_ty)) {
        | Undecided => (None, true)
        | fit => (
            Option.some_if(
              Compare.does_fit(fit),
              ModuleHelpers.at_expected(
                ~keep_definitions=false,
                ~self=?Path.here(ctx, known),
                ctx,
                fit,
                ~ana,
                elab_syn_ty,
              ),
            ),
            false,
          )
        }
      };
    let (casts, elab_syn_ty, syn_ty, met) =
      switch (coerced) {
      | Some(kept) => (
          add_cast(
            ModuleHelpers.leave_out(ctx, ~kept, _, elab_syn_ty),
            program_term,
            casts,
          ),
          kept,
          kept,
          Typ.meet(ctx, ana, kept),
        )
      | None => (casts, elab_syn_ty, syn_ty, met)
      };
    /* Its other members are not why a module that is written out does not
       fit. */
    let reported = ty =>
      switch (met, leaves_out) {
      | (None, If_written_out(_)) =>
        ModuleHelpers.at_odds(~seal=true, ctx, fit(ty), ~ana, ty)
      | (None, Nothing) when Typ.hides_members(ctx, ty) =>
        ModuleHelpers.at_odds(
          ~seal=false,
          ~self=?Path.here(ctx, known),
          ctx,
          fit(ty),
          ~ana,
          ty,
        )
      | (None, At_signature | Nothing)
      | (Some(_), _) => ty
      };
    /* The elaboration determines whether this fits. Both the mark and
       the inspector describe the expression as written, before the
       casts at unknown types erase its members. */
    let found = reported(syn_ty);
    let mismatch =
      expectation_mismatch_mark(
        ~written_size?,
        ~is_undecided,
        ~met,
        ana,
        found,
      );
    let marks =
      switch (mismatch) {
      | None => marks
      | Some(_) when !mark_mismatch || Lazy.force(fits_without_marked) => marks
      /* Beside any other marks: the node settles on ana either way, so a
         mismatch left out here would be reported nowhere. */
      | Some(m) => marks @ [m]
      };
    let message =
      Option.value_or_thunk(message, ~default=() =>
        Typ.is_syn_switch(ana)
          ? Message.Exp(Default)
          : {
            let met =
              phys_equal(found, elab_syn_ty)
                ? met : Typ.meet(ctx, ana, found);
            Message.Exp(Common(syn_ana_ok_common(~met, ana, found)));
          }
      );
    /* INVARIANT: the type recorded is the one the elaboration has. A rule gives
       both, and builds the type from those of the parts, as they are. Here only
       can the node settle on another, and then the elaboration is cast to it.
       A rule that says more than it built has a value go on under a type it
       knows nothing of. test/statics/Test_Statics_ElabTypes.re checks this.

       If the rule's type fails ana (marked here), use ana, so
       the failure goes no further up. Keep what the rule inferred where
       ana asked for synthesis. A synthetic ana, such as a function
       position's, leaves the rule's type as it is. */
    let settled =
      switch (mismatch, met) {
      | (Some(_), _) when !Typ.is_syn_plus(ana) =>
        Some(Typ.match_synswitch(~ctx, ana, elab_syn_ty))
      | (None, Some(met)) when refined_by_ana => Some(met)
      | (Some(_), _)
      | (None, _) => None
      };
    let (elab_syn_ty, casts) =
      switch (settled) {
      | Some(ty) => (
          ty,
          add_cast(
            ascribe(ctx, settled, _, elab_syn_ty),
            program_term,
            casts,
          ),
        )
      | None => (elab_syn_ty, casts)
      };
    /* Even a constructor refined by ana can say more than ana about
       modules in its result. */
    let (elab_syn_ty, casts) =
      switch (
        at_unknown(ctx, ~ana, with_casts(program_term, casts), elab_syn_ty)
      ) {
      | Some((ty, casted)) => (
          ty,
          add_cast(_ => casted, program_term, casts),
        )
      | None => (elab_syn_ty, casts)
      };
    let elab_term = with_casts(program_term, casts);
    let self_id = Exp.rep_id(user_term);
    let probe_targets =
      SubexpProbeTargets.add_self(
        ~is_probed=Id.Map.mem(probe_ids, self_id),
        ~captures=() => CoCtx.bindings(ctx, co_ctx),
        self_id,
        probe_targets,
      );
    let info: Info.exp = {
      cls,
      disputed:
        switch (disputed(elab_syn_ty)) {
        | None when Option.is_some(mismatch) =>
          ModuleHelpers.supplied(ctx, ~ana, found)
        | other => other
        },
      known:
        List.is_empty(marks) && Option.is_none(mismatch)
          ? known : Known.nothing,
      elab_syn_ty,
      syn_ty,
      marks,
      ana,
      message,
      warnings,
      ctx,
      typ_ctx: ctx,
      co_ctx,
      probe_targets,
      ancestors,
      user_term,
      elab_term,
      program: {
        program_term,
        inserted: casts,
        co_ctx,
        probe_targets,
      },
      label_inference,
      inferred_label,
    };
    (info, elab_term, add_info(Exp.info_ids(user_term), InfoExp(info), m));
  };
  let missing = (name, otherwise) =>
    List.mem(defining, name, ~equal=String.equal)
      ? Mark.ModuleSelfReference(name) : otherwise;
  /* A qualified constructor elaborates just as the bare one at the
     same declaration. Its qualifier names a type, not a runtime field. */
  let constructor = (~qualified=?, ~co_ctx=CoCtx.empty, ctr, ty, m) => {
    /* Where elaboration has recorded a type, the constructor is known. */
    let stands_for =
      switch (ty) {
      | _ when Option.is_some(qualified) => None
      | Some(Some(_)) => None
      | Some(None)
      | None => Ctx.lookup_value(ctx, ctr)
      };
    switch (stands_for) {
    /* A capitalized variable, in particular a module name, has
       no constructor schema to resolve. */
    | Some(Variable({ typ, _ } as v)) =>
      add(
        ~cls=Exp(Var),
        ~elab_term=Var(ctr) |> rewrap,
        ~elab_syn_ty=typ,
        ~known=Path.of_var(v),
        ~co_ctx=CoCtx.singleton(ctr, Exp.rep_id(uexp), ana),
        m,
      )
    | Some(Constructor(_))
    | None =>
      let { annotation, type_args, typ: syn_ty, marks }: ConstructorStaticsHelpers.resolved =
        ConstructorStaticsHelpers.resolve(
          ~qualified?,
          ~explicit=
            switch (ap_head) {
            | TypeArgument(_) => true
            | BeforeDot
            | Unapplied
            | Direct(_)
            | Deferred(_) => false
            },
          ctx,
          ctr,
          constructor_target(ap_head, ana),
          ty,
        );
      switch (marks) {
      | [FreeConstructor(_) as mark] =>
        let marks =
          Option.is_none(qualified) ? [missing(ctr, mark)] : marks;
        let elab_term = Constructor(ctr, Some(None)) |> rewrap;
        add(
          ~elab_term,
          ~elab_syn_ty=syn_ty,
          ~marks,
          ~mark_mismatch=false,
          ~co_ctx=CoCtx.empty,
          m,
        );
      | _ =>
        let marks =
          ConstructorStaticsHelpers.applied_marks(
            ~applied=applied_to_value(ap_head),
            ctr,
            syn_ty,
            marks,
          );
        /* Embed the selected schema once, even when this use supplies
           its arguments implicitly. */
        let annotation = embedded_typ(ctx, annotation) |> Typ.all_ids_temp;
        let selected = e =>
          Option.is_none(qualified) ? e : IdTagged.checked_selection(e);
        let elab_term =
          switch (type_args) {
          | [] =>
            Constructor(ctr, Some(Some(annotation))) |> rewrap |> selected
          | [_, ..._] =>
            let elab_type_args =
              List.map(type_args, ~f=arg =>
                Kinding.erase_kind_errors(ctx, arg)
                |> embedded_typ(ctx)
                |> Typ.all_ids_temp
              );
            ConstructorStaticsHelpers.wrap_typ_param_aps(
              ~rewrap,
              IdTagged.mk_internal(
                [Id.derive_implicit(~salt="elab-ctor", Exp.rep_id(uexp))],
                Constructor(ctr, Some(Some(annotation))): Exp.term,
              )
              |> selected,
              elab_type_args,
            );
          };
        /* The type the annotation gives it, at the type arguments. add refines it
           by ana, which keeps names written there, `List(Int)`, for messages and
           for the surrounding `Ap` to pass on to nested constructors. */
        add(
          ~elab_term,
          ~casts=
            d =>
              directly_applied(ap_head)
                ? [] : add_cast(ascribe_constructor, d, []),
          ~elab_syn_ty=syn_ty,
          ~refined_by_ana=true,
          ~mark_mismatch=List.is_empty(marks),
          ~marks,
          ~cls=Exp(Constructor),
          ~co_ctx,
          m,
        );
      };
    };
  };
  /* Whether [add] finds that an expression of type [ty] fits ana. */
  let fits = (~known=Known.nothing, ~leaves_out=leaves_out_at_ana, ty) =>
    Typ.is_consistent(ctx, ana, ty)
    || Compare.does_fit(fit_at(~known, ~leaves_out, ~ctx, ~ana, ty));
  /* Replacing the node itself keeps the ancestors of the original. */
  let outer_ancestors = ancestors;
  /* What a part has when it leaves the scope [inner] of what this binds. All types
     that it has leave alike. */
  let leaving = (~inner) => Typ.leave_scope(~inner, ~outer=ctx, ());
  let leave_by = (e: Info.exp, leave: Typ.leaving) => {
    ...e,
    elab_syn_ty: leave.typ(e.elab_syn_ty),
    syn_ty: leave.typ(e.syn_ty),
    disputed: ModuleHelpers.map_dispute(e.disputed, ~f=leave.typ),
    known: leave.known(e.known),
  };
  /* The branches of this expression, as they are outside of it. */
  let outside_of_branches = es => {
    let branches =
      Path.branches(
        ctx,
        ~ana,
        ~branching=Exp.rep_id(uexp),
        List.map(es, ~f=(e: Info.exp) => (e.elab_syn_ty, e.known)),
      );
    (List.map2_exn(es, branches.outside, ~f=leave_by), branches);
  };
  /* The same where the part stands for many things: the body of a function, or an
     element of a list. What nothing in it can name any more is marked. */
  let leaving_many =
      (~ctx=ctx, ~inner=ctx, ~ana, ~parameter=_ => false, e: Info.exp, m) => {
    let leave = Typ.leave_scope(~inner, ~outer=ctx, ());
    let elab = leave.typ(e.elab_syn_ty);
    let ending =
      Path.result(
        ~ctx,
        ~only_type,
        ~ana,
        ~expected=leave.typ(e.ana),
        ~typ=elab,
        leave.known(e.known),
      );
    let (elab_syn_ty, lost) = ending.typ(elab);
    let other = ty => fst(ending.typ(leave.typ(ty)));
    let m =
      switch (lost) {
      | None => m
      | Some({ path, owner }) =>
        let (name, by) = (Typ.pretty_print(path), TyVar.written(owner));
        /* A parameter's own member can be shared by quantifying its type. What a
           call gives needs a module of its own. */
        let error =
          parameter(owner) && !Typ.has_call(path)
            ? Mark.Dependent(name, by) : Escapes(name, by);
        append_mark_exp(
          m,
          ModuleNames.result_of(e.user_term),
          [HiddenType(error)],
        );
      };
    let ended = {
      ...e,
      elab_syn_ty,
      syn_ty:
        phys_equal(e.syn_ty, e.elab_syn_ty) ? elab_syn_ty : other(e.syn_ty),
      disputed: ModuleHelpers.map_dispute(e.disputed, ~f=other),
      known: ending.known,
    };
    (ended, m);
  };
  /* The type of a pattern outside of it. What it asks of its own names nothing
     there can say. */
  let outside_pattern = (~ctx=ctx, ~inner, ty) =>
    project_pattern_type(~ctx, ~only_type, ~inner, ~preserve=(ctx, syn), ty);
  /* Both a function and a fixpoint bind a pattern. Check what
     leaves it in the body even if the pattern said nothing about
     that type. A dependent annotation already marks the escape. */
  let leaving_binder = (~inner: Ctx.t, ~pat, written, body: Info.exp, m) => {
    let (parameter, lost) = outside_pattern(~inner, written);
    let of_parameter = x =>
      Option.is_some(Ctx.lookup_var_named(inner, x))
      && Option.is_none(Ctx.lookup_var_named(ctx, x));
    let (body, marked) =
      leaving_many(~inner, ~ana, ~parameter=of_parameter, body, m);
    let m =
      switch (lost) {
      | None => marked
      | Some({ path, owner }) =>
        let mark = [
          Mark.HiddenType(
            Dependent(Typ.pretty_print(path), TyVar.written(owner)),
          ),
        ];
        /* The smallest type written there that has it. An inferred entry can
           have none. */
        let rec at_type = ty =>
          switch (outside_pattern(~inner, ty)) {
          | (_, None) => None
          | (_, Some(_)) =>
            Option.first_some(
              List.find_map(TypWalk.parts(ty), ~f=at_type),
              append_mark_typ(m, ty, mark),
            )
          };
        Option.value_or_thunk(at_type(written), ~default=() =>
          append_mark_any(m, Pat(pat), mark)
        );
      };
    (parameter, body, m);
  };
  let ancestors_inclusive = [Exp.rep_id(uexp)] @ ancestors;
  // Deliberately shadowed so there's no risk of using it by mistake. Nothing
  // reads it, which is the point, so it is exempt from the unused warning.
  [@warning "-26"]
  let ancestors = ();
  let ignored = only_type ? parts_type_ignores(ctx, uexp) : [];
  /* A tuple's scopes end at the entry, before entering its body. */
  let plain_scope =
    switch (term) {
    | Tuple(_)
    | Dot(_)
    | Projector(_)
    | Parens(_)
    | Asc(_) => plain_scope
    | _ => None
    };
  let ignore_part = (ctx, gives, e) =>
    List.exists(ignored, ~f=phys_equal(e))
    && !Typ.may_have_module(ctx, gives);
  let go =
      (
        ~defining=defining,
        ~plain_scope=plain_scope,
        ~pass=None,
        ~result=false,
        ~ctx=ctx,
        ~ana=syn,
        ~is_in_filter=is_in_filter,
        ~ap_head=Unapplied,
        ~only_type=only_type,
        ~ana_written=false,
        ~guide=None,
        ~settling=settling,
        ~ancestors=ancestors_inclusive,
        ~own_tvars=[],
        ~scope=scope,
        ~chain=ImplicitQuantification.empty_chain,
        /* What tells whether the type of the whole can depend on which module
           this part is, beside its type (§5). */
        ~gives=ana,
        uexp: Exp.t,
        m: Map.t,
      )
      : (Info.exp, Exp.t, Map.t) =>
    ignore_part(ctx, gives, uexp)
      ? (ignored_info(~ctx, ~ana, ~ancestors, uexp), uexp, m)
      : {
        let (ctx, plain_scope) =
          switch (plain_scope) {
          | Some((outer, g)) when RecursiveBinding.outside(g, uexp) => (
              outer,
              None,
            )
          | _ => (ctx, plain_scope)
          };
        uexp_to_info_map(
          ~defining,
          ~pass,
          ~plain_scope,
          ~result,
          ~guide,
          ~ctx,
          ~ana,
          ~is_in_filter,
          ~ap_head,
          ~only_type,
          ~ana_written,
          ~settling,
          ~ancestors,
          ~probe_ids,
          ~own_tvars,
          ~scope,
          ~chain,
          uexp,
          m,
        );
      };
  let map_m_go = (~guide=None, m, anas, es) => {
    let (pairs, m) =
      map_m2(
        (ana, e, m) =>
          go(~guide, ~ana, e, m) |> (((e, elab, m)) => ((e, elab), m)),
        anas,
        es,
        m,
      );
    (List.unzip(pairs), m);
  };
  let go_pat =
    upat_to_info_map(
      ~defining,
      ~only_type,
      ~ctx,
      ~ancestors=ancestors_inclusive,
      ~probe_ids,
    );
  /* What the pattern of a binder binds, for the rule to check the scope with
     before it has the co_ctx that the pattern's infos need; and the infos of its
     parts, for the names of modules it binds. */
  let binder_infos =
      (
        ~ctx=ctx,
        ~ancestors=ancestors_inclusive,
        ~is_synswitch=false,
        ~is_param=false,
        ~modules=ModuleNames.empty,
        ~at_binder=[],
        ~ana=?,
        p,
      )
      : (Info.pat, Map.t) => {
    let (info, _, m) =
      upat_to_info_map(
        ~defining,
        ~only_type=true,
        ~ctx,
        ~ancestors,
        ~probe_ids,
        ~is_synswitch,
        ~is_param,
        ~modules,
        ~at_binder,
        ~co_ctx=CoCtx.empty,
        ~ana?,
        p,
        Map.empty,
      );
    (info, m);
  };
  let binder_info =
      (~ctx=?, ~ancestors=?, ~is_synswitch=?, ~is_param=?, ~ana=?, p)
      : Info.pat =>
    fst(
      binder_infos(~ctx?, ~ancestors?, ~is_synswitch?, ~is_param?, ~ana?, p),
    );
  /* Matching the two tuples tells us which paths their binders stand
     for. A later annotation in the pattern can already use an earlier
     path. Check such patterns with each alias in scope from its binder. */
  let bound_scope =
      (
        ~ctx=ctx,
        ~ancestors=ancestors_inclusive,
        ~at_binder=[],
        ~declared=[],
        ~synthesized=?,
        ~ana,
        p,
        known,
      ) => {
    let check = binder_infos(~ctx, ~ancestors, ~at_binder);
    let (info, m_p) = check(~ana, p);
    let modules =
      ModuleNames.note(~ctx, ~scope=info.ctx, ~declared, (p, m_p), known);
    let (scope, ana) =
      if (Ctx.TyVarMap.is_empty(modules)) {
        (info.ctx, ana);
      } else {
        switch (Pat.term_of(Pat.strip_wrappers(p))) {
        | Tuple(_)
            when
              Id.Map.exists(
                m_p,
                ~f=
                  fun
                  | InfoPat({ user_term: { term: Asc(_), _ }, _ }) => true
                  | _ => false,
              ) =>
          let check = ty => fst(check(~ana=ty, ~modules, p));
          /* A let checked its definition at the type of the pattern
             before these names were known. Take the names from matching
             its own type if that gives the same type for the binding. */
          let ty =
            switch (synthesized) {
            | None => ana
            | Some(ty) when phys_equal(ty, ana) => ana
            | Some(synthesized) =>
              let pattern = check(synthesized);
              let (ty, _) =
                outside_pattern(~ctx, ~inner=pattern.ctx, pattern.ty);
              Typ.equal_up_to_aliases(ctx, ty, ana) ? ty : ana;
            };
          (check(ty).ctx, ty);
        | _ => (Ctx.note_known(modules, info.ctx), ana)
        };
      };
    (scope, modules, ana);
  };
  /* `let p = def` before the scope it binds over is analyzed. The
     definition is analyzed against the pattern's own type, the parts the
     pattern leaves open taken from [expectation], the signature's on the
     binding when it is a module item. [ctx_scope] binds the pattern
     at [ty_p], the definition's type met with that expectation. */
  let let_binding =
      (~pass, ~ctx, ~ancestors, ~settling, ~signature, source: binding, m)
      : (let_binding, Map.t) => {
    let {
      p,
      def,
      expectation,
      guide,
      at_binder,
      user_pat: _,
      prefer_signature: _,
    } = source;
    let (ana_pat, declared) =
      switch (expectation) {
      | Some({ ty, names }) => (Some(ty), names)
      | None => (None, [])
      };
    let is_ascribed =
      switch (Pat.strip_wrappers(p).term) {
      | Asc(_) => true
      /* No other pattern is a type written at the definition as a whole. */
      | _ => false
      };
    /* A signature that is written at a module is written at those in it. */
    let around_is_written =
      ana_written && (Option.is_some(ana_pat) || Option.is_some(guide));
    let go =
      go(
        ~ancestors,
        ~settling,
        ~guide,
        ~ana_written=is_ascribed || around_is_written,
      );
    /* `let x : a -> a = …` quantifies the annotation over `a`, and
       `let f = fun (x : a) -> …` the definition. */
    let (p, own_tvars) = ImplicitQuantification.quantify_pat(~ctx, ~def, p);
    let binder_info = binder_info(~ctx, ~ancestors);
    let bound = lazy(Pat.bound_vars(p));
    let names_binders = lazy(Exp.mentions(Lazy.force(bound), def));
    let fn_shaped = RecursiveBinding.possible(Pat.get_num_of_vars(p), def);
    let is_recursive = RecursiveDefinition.fits(ctx, def);
    /* The pattern pass has already inferred labels from its annotation.
       Match functions against those labels before introducing their names. */
    let (p_syn_ty, probe_ctx, group, rec_pat) =
      switch (p.term) {
      | Var(_) when !fn_shaped => (syn, ctx, None, p)
      | _ =>
        let pattern = binder_info(~is_synswitch=true, ~ana=syn, p);
        let ty = fst(outside_pattern(~ctx, ~inner=pattern.ctx, pattern.ty));
        let group =
          if (fn_shaped) {
            let g = RecursiveBinding.group(pattern.elab_term, def);
            Option.some_if(
              !List.is_empty(g.plain)
              || List.length(g.delayed) > 1
              || List.length(Lazy.force(bound)) != 1
              || List.is_empty(g.functions),
              g,
            );
          } else {
            None;
          };
        switch (group) {
        | None => (ty, pattern.ctx, None, p)
        | Some(g)
            when List.length(g.functions) == List.length(Lazy.force(bound)) => (
            ty,
            pattern.ctx,
            group,
            p,
          )
        | Some(g) =>
          let rec_pat = RecursiveBinding.pattern(g, p);
          let probe = binder_info(~is_synswitch=true, ~ana=syn, rec_pat);
          (ty, probe.ctx, group, rec_pat);
        };
      };
    let go_def =
      go(
        ~defining=
          if (Exp.is_module(Exp.strip_value_wrappers(def))) {
            switch (Pat.is_var(p)) {
            | Some(name) => [name, ...defining]
            | None => defining
            };
          } else {
            defining;
          },
        ~pass,
        ~own_tvars,
        ~plain_scope=Option.map(group, ~f=g => (ctx, g)),
        ~scope=ImplicitQuantification.(annotate(ctx, written_type(p), def)),
      );
    /* The type the Asc rule gives a definition, before checking its body. */
    let ascription = (~ctx, def) =>
      switch (Exp.strip_wrappers(def).term) {
      | Asc(_, ty) =>
        let (_, ty, _) =
          utyp_to_ty_and_info_map(
            ~only_type=true,
            ~ctx,
            ~ancestors,
            ty,
            Map.empty,
          );
        Some(ty);
      | _ => None
      };
    /* A module in one that is written out may itself be ascribed a signature with
       more members than the one around expects of it. It has them in the body
       around it, which leaves them out. */
    let rec for_binding = (p: Pat.t, def, own: Typ.t, expected: Typ.t) => {
      let at_ascription = own =>
        !Typ.is_consistent(ctx, expected, own)
        && Compare.does_fit(
             ModuleHelpers.fits(~seal=true, ctx, ~ana=expected, own),
           )
          ? None : Some(expected);
      switch (
        Pat.strip_wrappers(p).term,
        Typ.written_term(own),
        Typ.written_term(expected),
      ) {
      /* The tuple groups several members. Only an ascription on the
         member itself can give it a wider signature here. */
      | (Tuple(ps), Prod(tys), Prod(es))
          when
            List.length(ps) == List.length(tys)
            && List.length(ps) == List.length(es) =>
        let defs =
          switch (Option.map(def, ~f=Exp.strip_wrappers)) {
          | Some({ term: Tuple(ds), _ })
              when List.length(ds) == List.length(ps) =>
            TupleEntry.arrange(
              ~place=Typ.label_claim,
              ~entry=TupleEntry.term_claim,
              es,
              ds,
            )
            |> List.map(~f=d => Some(TupleEntry.value(d)))
          | _ => List.map(ps, ~f=_ => None)
          };
        let entries =
          List.map3_exn(
            List.zip_exn(ps, defs), tys, es, ~f=((p, def), ty, e) =>
            TupleEntry.map(
              expected =>
                for_binding(
                  TupleEntry.value(p),
                  def,
                  TupleEntry.value(ty),
                  expected,
                )
                |> Option.value(~default=syn),
              e,
            )
          );
        Some(Prod(entries) |> Typ.temp);
      | (Asc(_), _, _) => at_ascription(own)
      | (Var(_), _, _) =>
        Option.bind(def, ~f=ascription(~ctx))
        |> Option.value_map(~default=Some(expected), ~f=at_ascription)
      | _ => Some(expected)
      };
    };
    let check_at = for_binding(p, Some(def), p_syn_ty);
    let ana_pat = Option.bind(ana_pat, ~f=check_at);
    /* A trial can leave a disputed type open in the expectation. The
       signature still tells us which values differ for the next items. */
    let checked_at =
      phys_equal(signature, expectation)
        ? ana_pat : Option.bind(signature, ~f=e => check_at(e.ty));
    let def_ana =
      switch (ana_pat) {
      | None => p_syn_ty
      | Some(expected) => Typ.match_synswitch(p_syn_ty, expected)
      };
    /* Passes MULTIPLY with let nesting, since each re-analyzes the whole
       definition. A definition that is not function-shaped cannot be
       recursive, nor can one that the pattern's annotation or its own
       ascription gives a type that is not a function's: it gets one pass,
       in ctx. Any other may need three:

       1. the probe, with its binders at the pattern's type (? when
          unannotated), whose type is the one the binders get;
       2. one with the binders at that type;
       3. the final one, whose infos and elaboration are kept. It has the
          inputs of 2, unless 2 gave an unannotated binder another type than
          the probe did: then that binder's part of the definition is
          analyzed against the probe's type.

       Two facts keep the passes from multiplying, and both are exact:

       - Of 1 and 2, only the type is read. The type of a let depends on its
         definition only through the probe: that is the type the binders have
         in the body, and no rule takes a type from a co_ctx, an elaboration
         or an info inside the definition. So under ~only_type a recursive
         let needs no more than its probe, and passes 1 and 2 take one pass
         over each definition nested in this one.
       - The probe IS the final pass when what the ctx says about the binders
         is the same in both, as when they are annotated, or when the
         definition does not mention them. It only recorded another ctx,
         which reuse_probe repairs. This is exact whatever the binders
         shadow (but for the id of a tuple definition's expected type, which
         the final pass would build afresh). The co_ctx does not record
         every mention (it leaves out uses
         types and in the labels of patterns and types), so names_binders,
         which looks at the definition itself, must find none either.

       So the probe must run in full when it may be the final pass, and for
       its type alone when it may not. may_be_final guesses which. A wrong
       guess costs time only: reuse_probe is what decides. But a full probe
       that is then thrown away doubles the passes at every level of nesting,
       so whatever makes reuse_probe refuse must make may_be_final false.

       The probe starts from an empty info map, so that its map holds
       exactly the infos it added. */
    let may_be_final =
      lazy(
        !Typ.has_unknown(p_syn_ty)
        && is_recursive(p_syn_ty)
        || !Lazy.force(names_binders)
      );
    let probe =
      lazy(
        go_def(
          ~ctx=probe_ctx,
          ~ana=def_ana,
          ~only_type=only_type || !Lazy.force(may_be_final),
          def,
          Map.empty,
        )
      );
    let is_rec =
      fn_shaped
      && {
        let rec_check_ty =
          if (Typ.is_syn_switch(Typ.head(ctx, def_ana))) {
            switch (ascription(~ctx=probe_ctx, def)) {
            | Some(ty) => ty
            /* The probe is right for every form, and only costs time. */
            | None =>
              let (def_probe, _, _) = Lazy.force(probe);
              def_probe.elab_syn_ty;
            };
          } else {
            def_ana;
          };
        is_recursive(rec_check_ty);
      };
    /* The probe's analysis as if run in ONTO, the ctx of the final pass:
       every ctx it recorded has its tail probe_ctx swapped for ONTO,
       in time proportional to the definition's size. None if the
       final pass could differ, or an info cannot be repaired that way. */
    let reuse_probe = (onto: Ctx.t): option((Info.exp, Exp.t, Map.t)) => {
      open OptUtil.Syntax;
      let* (def_info, def_elab, m_def) =
        fn_shaped && Lazy.force(may_be_final)
          ? Some(Lazy.force(probe)) : None;
      let same_binders = lazy(Ctx.same_entries(onto, probe_ctx));
      let mentions_binders =
        CoCtx.has_any(def_info.co_ctx, Pat.bound_vars(p))
        || Lazy.force(names_binders);
      let* () = !mentions_binders || Lazy.force(same_binders) ? Some() : None;
      let retail = Ctx.retail(~from=probe_ctx, ~onto, ~preserve=ctx, ());
      let* m = Map.map_ctx(retail, m, m_def);
      let+ def_info = Info.map_exp_ctx(retail, def_info);
      (def_info, def_elab, m);
    };
    let (def, def_elab, def_ty, m) =
      if (!is_rec) {
        /* The probe only if is_rec has run it: where an annotation, or an
           ascription of the definition, says that the let is not recursive,
           one pass in ctx is all it takes. */
        let probed = Lazy.is_val(probe) ? reuse_probe(ctx) : None;
        let (def, def_elab, m) =
          switch (probed) {
          | Some(reused) => reused
          | None => go_def(~ctx, ~ana=def_ana, def, m)
          };
        (def, def_elab, def.elab_syn_ty, m);
      } else {
        let (def_base, def_base_elab, m_base) = Lazy.force(probe);
        /* RULE. No entry speaks of itself. The probe has the names at [p_syn_ty], and
           what its type says of them ends with it: the `a` that `f(a).T -> ()` names
           for `let a = fun (x : f(a).T) -> ()` is not the one that gets this type. */
        let (def_ty, _) =
          outside_pattern(~ctx, ~inner=probe_ctx, def_base.elab_syn_ty);
        /* Analyze pattern to incorporate def type into ctx */
        let def_ctx = binder_info(~ana=def_ty, rec_pat).ctx;
        /* It is the body of a `fix`, where its own names end. */
        let ended = (def, def_elab, m) => {
          let (def, m) =
            leaving_many(~ctx, ~inner=def_ctx, ~ana=def_ana, def, m);
          (def, def_elab, def_ty, m);
        };
        /* Where the probe is reused, pass 2 would give its type, so
           ana_ty_fn would pick def_ana, and pass 3 would repeat it. */
        switch (
          only_type
            ? Some((def_base, def_base_elab, m)) : reuse_probe(def_ctx)
        ) {
        | Some((def, def_elab, m)) => ended(def, def_elab, m)
        | None =>
          let (def_base2, _, _) =
            go_def(~ctx=def_ctx, ~ana=def_ana, ~only_type=true, def, m);
          /* What the probe found to go out of scope is not known in its type, and has
             an error that only the last pass keeps. Asked for that type, it would find
             nothing wrong. */
          let loses_a_type =
            lazy(
              Id.Map.exists(m_base, ~f=info =>
                List.exists(
                  Info.marks_of(info),
                  ~f=
                    fun
                    | Mark.HiddenType(Escapes(_) | Dependent(_)) => true
                    /* No other error leaves out a type that is known. */
                    | _ => false,
                )
              )
            );
          let ana_ty_fn = ((ty_fn1, ty_fn2), ty_p) => {
            Typ.is_syn_switch(ty_p)
            && !Typ.equal(ty_fn1, ty_fn2)
            && !Lazy.force(loses_a_type)
              ? ty_fn1 : ty_p;
          };
          let ana =
            switch (
              (
                def_base.elab_syn_ty |> Typ.written_term,
                def_base2.elab_syn_ty |> Typ.written_term,
              ),
              def_ana |> Typ.written_term,
            ) {
            /* A type that repeats a label has more entries as written than
               the definition, which is given it once. */
            | ((Prod(ty_fns1), Prod(ty_fns2)), Prod(ty_ps))
                when
                  List.length(ty_fns1) == List.length(ty_ps)
                  && List.length(ty_fns2) == List.length(ty_ps) =>
              let tys =
                List.map2_exn(
                  List.zip_exn(ty_fns1, ty_fns2),
                  ty_ps,
                  ~f=((fn1, fn2), ty_p) =>
                  TupleEntry.map(
                    ty_p =>
                      ana_ty_fn(
                        (TupleEntry.value(fn1), TupleEntry.value(fn2)),
                        ty_p,
                      ),
                    ty_p,
                  )
                );
              Prod(tys) |> Typ.temp;
            | ((_, _), _) =>
              ana_ty_fn(
                (def_base.elab_syn_ty, def_base2.elab_syn_ty),
                def_ana,
              )
            };
          let (def, def_elab, m) = go_def(~ctx=def_ctx, ~ana, def, m);
          ended(def, def_elab, m);
        };
      };
    let ty_p =
      switch (ana_pat) {
      | None => def_ty
      /* A disagreement on one name must still let the definition fill
         the parts the signature leaves open for the others. */
      | Some(expected) =>
        /* During a trial the cast to the incomplete outer signature can
           forget what a nested module synthesized in its open parts. */
        let inferred =
          switch (settling) {
          | Trying(_) => def.syn_ty
          | Unsettled
          | Settled(_) => def_ty
          };
        refined_where_consistent(ctx, inferred, expected);
      };
    let (ctx_scope, modules, ty_p) =
      bound_scope(
        ~ctx,
        ~ancestors,
        ~at_binder,
        ~declared,
        ~synthesized=def.syn_ty,
        ~ana=ty_p,
        p,
        def.known,
      );
    (
      {
        p,
        def,
        def_elab,
        ty_p,
        ctx_scope,
        modules,
        declared,
        is_rec,
        group,
        checked_at,
        at_binder,
        own_ty: Typ.match_synswitch(p_syn_ty, def.syn_ty),
      },
      m,
    );
  };
  /* The binding completed once its scope, of co-context [scope_co_ctx], is
     analyzed: the pattern as bound over it, and the definition as a fixpoint
     where it is recursive. */
  let let_finish =
      (
        ~ctx,
        ~ancestors=ancestors_inclusive,
        ~user_pat,
        b: let_binding,
        ~scope_co_ctx,
        m,
      )
      : (let_finished, Map.t) => {
    /* A sibling can use a function even when the body never names it.
       A self-call alone still leaves a function unused. */
    let filter_uses = (co_ctx: CoCtx.t, keep) => {
      ...co_ctx,
      uses: List.filter(co_ctx.uses, ~f=((x, _)) => keep(x)),
    };
    let scope_uses =
      switch (b.group) {
      | Some(group) when b.is_rec =>
        let calls =
          List.filter_map(group.delayed, ~f=e =>
            Option.map(Map.lookup_exp(Exp.rep_id(e), m), ~f=(i: Info.exp) =>
              filter_uses(i.co_ctx, x =>
                RecursiveBinding.binds(~except=e, group, x)
              )
            )
          );
        CoCtx.union([scope_co_ctx, ...calls]);
      | _ => scope_co_ctx
      };
    let (p_ana, p_elab, m) =
      upat_to_info_map(
        ~defining,
        ~only_type,
        ~ctx,
        ~ancestors,
        ~probe_ids,
        ~is_synswitch=false,
        ~is_of_value=true,
        ~modules=b.modules,
        ~co_ctx=scope_uses,
        /* A signature can give a member more than its definition says.
           The value must have that type already where later items use
           the binding. As in a list pattern, cast the variables there.
           An annotation on the pattern still supplies its own cast. */
        ~cast_variables=
          Option.is_some(b.checked_at)
          && !Typ.equal_up_to_aliases(ctx, b.ty_p, b.def.elab_syn_ty),
        ~at_binder=b.at_binder,
        ~ana=b.ty_p,
        b.p,
        m,
      );
    let p_constraint = Info.pat_constraint(p_ana);
    let marks =
      if (Coverage.Constraint.is_irrefutable(p_constraint)) {
        [];
      } else {
        let Coverage.CheckMatrix.{ exhaustiveness, _ } =
          check_coverage(~ctx, Typ.normalize(p_ana.ctx, p_ana.ty), [p_ana]);
        switch (exhaustiveness) {
        | Exhaustive => []
        | Inexhaustive(unseen_pattern) => [
            Mark.InexhaustiveMatch([], unseen_pattern),
          ]
        };
      };
    let scope_co_ctx = CoCtx.mk(ctx, p_ana.ctx, scope_co_ctx);
    let recursive_pat =
      Option.value_map(b.group, ~default=p_elab, ~f=g =>
        RecursiveBinding.pattern(g, p_elab)
      );
    let recursive_names = Pat.bound_vars(recursive_pat);
    let requires_fixf =
      b.is_rec
      && CoCtx.has_any(
           CoCtx.union([b.def.co_ctx, scope_co_ctx, p_ana.typ_co_ctx]),
           recursive_names,
         );
    /* The same spelling may be recursive in a function and free in a
       plain entry. Restore precisely the latter uses from their infos. */
    let without_bound =
      switch (b.group) {
      | None => CoCtx.mk(ctx, p_ana.ctx)
      | Some(group) =>
        let reads =
          List.filter_map(group.plain, ~f=e =>
            Option.map(Map.lookup_exp(Exp.rep_id(e), m), ~f=(i: Info.exp) =>
              filter_uses(i.co_ctx, x => RecursiveBinding.binds(group, x))
            )
          );
        (
          uses =>
            CoCtx.union([
              filter_uses(uses, x => !RecursiveBinding.binds(group, x)),
              ...reads,
            ])
        );
      };
    let co_ctx =
      CoCtx.union([
        requires_fixf ? without_bound(b.def.co_ctx) : b.def.co_ctx,
        scope_co_ctx,
        p_ana.typ_co_ctx,
      ]);
    let (value, value_ty, m) =
      if (!requires_fixf) {
        let (d, m) =
          in_program(Exp.add_name(Pat.is_var(b.p)), b.def_elab, m);
        (d, b.def.elab_syn_ty, m);
      } else {
        let whole = binder_typ(ctx, m, b.ty_p, p_elab);
        let avoid =
          lazy(Pat.bound_vars(b.p) @ List.map(b.def.co_ctx.uses, ~f=fst));
        let (body, wrap, m) =
          !Option.exists(b.group, ~f=g => !List.is_empty(g.plain))
            ? (b.def_elab, Fn.id, m)
            : RecursiveDefinition.share(~avoid, b.def_elab, m);
        let to_fixpoint = def_elab => {
          let def_elab =
            def_elab
            |> Exp.add_name(Option.map(~f=s => s ++ "+", Pat.is_var(b.p)));
          /* Give the wrapped fixpoint the definition's surface id (which IS in
           * info_map, so it gets a cache entry), and give the inner Fun a
           * derived id (which isn't in info_map, but that's fine — the
           * FixF's cache entry subsumes it). This makes the function->closure
           * evaluation itself a reusable computation: on a second run with
           * an unrelated edit, reuse_check at the FixF id short-circuits
           * before the FixF unwrap, so no fresh substitution ids are
           * introduced into the cached closure value. */
          let fun_id = Exp.rep_id(def_elab);
          let def_elab = IdTagged.fresh_deterministic(fun_id, def_elab.term);
          let fixf =
            fixpoint(
              ctx,
              ~whole,
              recursive_pat,
              def_elab,
              b.def.elab_syn_ty,
              None,
            );
          IdTagged.mk_internal([fun_id], wrap(fixf));
        };
        /* The fixpoint binds the names that the function uses recursively. A
           probe at this id samples where they are not bound yet. So they go
           from the names of the expression itself too. */
        let fun_id = Exp.rep_id(b.def_elab);
        let m =
          switch (Map.lookup_exp(fun_id, m)) {
          | Some({ program, _ } as info) =>
            let program = {
              ...program,
              co_ctx: without_bound(program.co_ctx),
            };
            put_exp(
              fun_id,
              {
                ...info,
                co_ctx: without_bound(info.co_ctx),
                program,
              },
              m,
            );
          /* A cast that statics put around the function */
          | None => m
          };
        /* The fixpoint has the pattern in it too. */
        let (fixf, m) =
          in_program(
            ~probe_targets=p_ana.probe_targets,
            to_fixpoint,
            body,
            m,
          );
        (fixf, whole, m);
      };
    let (def_elab, m) =
      cast_for_let_labels(ctx, p_elab, p_ana.ty, value, value_ty, m);
    let (targets, m) =
      FunctionSugar.add_binder_infos(
        ~probe_ids,
        ~user_pat,
        p_ana.probe_targets,
        m,
      );
    (
      {
        p_ana,
        p_elab,
        def_elab,
        marks,
        co_ctx,
        probe_targets:
          SubexpProbeTargets.union_all([targets, b.def.probe_targets]),
      },
      m,
    );
  };
  let mode = {
    defining,
    scope,
    ana_written,
    is_in_filter,
  };
  let complete =
      (
        ~ctx,
        ~ancestors,
        ~user_pat,
        ~prefer_signature,
        b: let_binding,
        scope_co_ctx,
        m,
      ) => {
    /* Refining the expectation can pick the inferred spelling. Show
       the signature's when the meet added no information. Do this
       inside the finish callback so the walk records the local map. */
    let b =
      switch (prefer_signature, b.checked_at) {
      | (true, Some(ty)) when Typ.equal_up_to_aliases(ctx, ty, b.ty_p) => {
          ...b,
          ty_p: ty,
          own_ty: ty,
        }
      | _ => b
      };
    let_finish(~ctx, ~ancestors, ~user_pat, b, ~scope_co_ctx, m);
  };
  /* Keep an ordinary right hand side intact, even when it is itself
     a chain. Only a module literal delegates to its own members. */
  let prepare = (~ctx, ~ancestors, source: binding, m) => {
    let finish =
      complete(
        ~ctx,
        ~ancestors,
        ~user_pat=source.user_pat,
        ~prefer_signature=source.prefer_signature,
      );
    /* Only a dispute can have an expectation different from the
       signature. Those trials call let_binding directly below. */
    let compute =
      let_binding(
        ~ctx,
        ~ancestors,
        ~settling,
        ~signature=source.expectation,
        source,
      );
    switch (active(pass)) {
    | Some(walk) when !Exp.is_module(Exp.strip_wrappers(source.def)) =>
      DefinitionWalk.prepare(
        ~pass=walk,
        ~mode,
        ~ctx,
        ~ancestors,
        source,
        m,
        compute(~pass=None),
        finish,
      )
    | pass =>
      let (b, m) = compute(~pass, m);
      let b =
        switch (pass) {
        | None => b
        | Some(pass) => DefinitionWalk.container(~pass, ~ctx, source.p, b)
        };
      (b, m, finish(b));
    };
  };
  let declaration =
      (~resolve=(TypeDecl.resolve, false), ~ctx, ~ancestors, p, t, m) => {
    let (read, forward) = resolve;
    let compute = m =>
      type_decl_to_info_map(
        ~only_type,
        ~ctx,
        ~ancestors,
        ~decl=read(ctx, p, t),
        p,
        t,
        m,
      );
    /* A group with forward references depends on later definitions,
       which are absent from the incoming context and the cache key. */
    switch (forward ? None : active(pass)) {
    | Some(pass) =>
      DefinitionWalk.declaration(
        ~pass,
        ~mode,
        ~ctx,
        ~ancestors,
        (p, t),
        m,
        compute,
      )
    | None => compute(m)
    };
  };
  /* A value where a tuple of one label is expected is lifted into it:

       e <= ty  ~>  d
       ---------------------
       e <= (l=ty)  ~>  (l=d)

     The premise is the only analysis of [e] at [ty], and all that is known of
     the lifted value comes from it. To analyze [e] a second time inside the
     tuple would double the work at each level of a nested value.
     [inner_labels] are those of further such tuples within it, outermost
     first. */
  let lift_into_singleton = (~inner_labels=[], l, entry_ty, m) => {
    /* The written value keeps its ids for probes and test reports.
       Its implicit typfuns continue those around the inserted tuple,
       or the two wrappers would get the same id. */
    let (entry, entry_elab, m) =
      go(~ana=entry_ty, ~ancestors=outer_ancestors, ~chain, uexp, m);
    /* As for casts, each inserted tuple needs a stable id and a
       program entry so that an edit can reuse the whole result. */
    let labels = [l, ...inner_labels];
    let tuple =
      List.fold_right(labels, ~init=entry_elab, ~f=(l, value) =>
        IdTagged.derived(
          ~salt="singleton-label",
          Exp.rep_id(value),
          Tuple([TupleEntry.labeled(l, value)]): Exp.term,
        )
      );
    let singleton_type = value_ty =>
      List.fold_right(labels, ~init=value_ty, ~f=(l, ty) =>
        Prod([Typ.labeled_entry(l, ty)]) |> Typ.temp
      );
    let (info, elab, _) =
      add(
        ~elab_term=tuple,
        ~elab_syn_ty=singleton_type(entry.elab_syn_ty),
        ~syn_ty=singleton_type(entry.syn_ty),
        ~disputed=
          _ => ModuleHelpers.map_dispute(entry.disputed, ~f=singleton_type),
        ~known=
          List.fold(labels, ~init=entry.known, ~f=(k, _) =>
            Known.entries([k])
          ),
        ~message=entry.message,
        ~co_ctx=entry.co_ctx,
        ~probe_targets=entry.probe_targets,
        ~label_inference=
          Info.singleton_label_inferences(
            labels, ~within=entry.label_inference, ~entry=label_inference =>
            {
              ...entry,
              label_inference,
            }
          ),
        m,
      );
    /* The cursor is on the original value. Keep its program entry,
       marks and type, adding only what the inspector needs for the lift. */
    let m =
      Map.update_exp(
        ~default=entry,
        Exp.rep_id(uexp),
        written =>
          {
            ...written,
            label_inference: info.label_inference,
          },
        m,
      );
    (info, elab, record_program(Exp.value_path(elab), m));
  };

  /* A tuple literal with labels of its own where one other label, `l`, is
     expected. That is the error, on each label that is not `l`, or on the tuple
     if there is none, as in (a=1, 2) for (a=(a=Int, Int)). The rest is checked,
     and runs, as if the missing labels were around it. */
  let refused_literal = (entries, inner_ty, l, ~inner_labels, m) => {
    let (info, elab, m) = lift_into_singleton(~inner_labels, l, inner_ty, m);
    let unexpected =
      List.filter_map(entries, ~f=entry =>
        switch (entry) {
        | Grammar.Labeled(_, { term: Label(name), _ } as label, _)
            when !LabeledTuple.equal_label(name, l) =>
          Some((name, label))
        | Labeled(
            _,
            {
              term:
                Label(_) | ExplicitNonlabel | EmptyHole | Invalid(_) |
                MultiHole(_),
              _,
            },
            _,
          )
        | Unlabeled(_) => None
        }
      );
    let m =
      switch (unexpected) {
      | [] =>
        let tuple = Exp.strip_wrappers(uexp);
        let syn =
          switch (Map.lookup_exp(Exp.rep_id(tuple), m)) {
          | Some({ syn_ty, _ }) => syn_ty
          | None => Unknown(Internal) |> Typ.temp
          };
        append_mark_exp(
          m,
          tuple,
          [
            ExpectationMismatch({
              ana,
              syn,
              written_size: Some(List.length(entries)),
              is_undecided: false,
            }),
          ],
        );
      | [_, ..._] =>
        List.fold(unexpected, ~init=m, ~f=(m, (name, label)) =>
          set_marks_label(m, label, [InvalidLabel(name, [l])])
        )
      };
    (info, elab, m);
  };

  /* Only expressions in a multi-hole survive elaboration. Their probes
     are still live, whether the hole is an expression or a module item. */
  let hole_parts = (~ctx, ~ancestors, m, tms) => {
    let part =
      any_to_info_map(~defining, ~only_type, ~ctx, ~ancestors, ~probe_ids);
    let (m, results) =
      List.fold_map(tms, ~init=m, ~f=(m, any: Any.t) =>
        switch (any) {
        | Exp(e) =>
          let (e_info, e_elab, m) = go(~ctx, ~ancestors, ~ana=syn, e, m);
          (m, (e_info.co_ctx, Some((e_info.probe_targets, e_elab))));
        | Pat(_)
        | Typ(_)
        | TPat(_)
        | Rul(_)
        | Drv(_)
        | Mod(_)
        | Sig(_)
        | Hyp(_)
        | MPat(_)
        | Label(_)
        | Any(_) =>
          let (co_ctx, _any_elab, m) = part(any, m);
          (m, (co_ctx, None));
        }
      );
    let exp_co_ctxs = List.map(results, ~f=fst);
    let (exp_probe_targets, exp_elabs) =
      List.unzip(List.filter_map(results, ~f=snd));
    (exp_co_ctxs, exp_probe_targets, exp_elabs, m);
  };

  // This is the case where we aren't a singleton labeled tuple
  let immediate = () => {
    switch (term) {
    | Closure(env, e) =>
      // TODO: implement closure type checking properly - see how dynamic type assignment does it
      let (e, e_elab, m) = go(~ana, e, m);
      add(
        ~elab_term=Closure(env, e_elab) |> rewrap,
        ~elab_syn_ty=e.elab_syn_ty,
        ~syn_ty=e.syn_ty,
        ~disputed=_ => e.disputed,
        ~known=e.known,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | MultiHole(tms) =>
      /* Elaborate MultiHole as right-associative Seq through all Exp children;
       * non-Exp children still get info-mapped but are dropped from elaboration. */
      let (exp_co_ctxs, exp_probe_targets, exp_elabs, m) =
        hole_parts(~ctx, ~ancestors=ancestors_inclusive, m, tms);
      /* Only the outermost sequence has the hole's id. The value and the
         samples kept for an id are those of one expression. */
      let rec nest_seqs = (~wrap=rewrap, exps: list(Exp.t)): Exp.t =>
        switch (exps) {
        | [] => EmptyHole |> wrap
        | [e] => e
        | [e, ...rest] =>
          let own_id =
            IdTagged.derived(~salt="multihole-seq", Exp.rep_id(e));
          Seq(e, nest_seqs(~wrap=own_id, rest)) |> wrap;
        };
      /* An unknown-infix multihole (operator token recorded as the
         lexeme, two exp kids) is a stuck application, not transient
         juxtaposition: elaborate it to a MultiHole, which the dynamics
         treats as Indet, instead of evaluating to the last kid. */
      let elab_term =
        switch (uexp.annotation.lexeme, exp_elabs) {
        | (Some(_), [e1, e2]) => MultiHole([Exp(e1), Exp(e2)]) |> rewrap
        | _ => nest_seqs(exp_elabs)
        };
      add(
        ~elab_term,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[IsMulti],
        ~co_ctx=CoCtx.union(exp_co_ctxs),
        ~probe_targets=SubexpProbeTargets.union_all(exp_probe_targets),
        m,
      );
    | Asc(e, t2) =>
      let (t, t_ty, m) =
        utyp_to_ty_and_info_map(
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          t2,
          m,
        );
      let scope = ImplicitQuantification.annotate(ctx, t2, e);
      let (e, e_elab, m) =
        go(~ana=t_ty, ~ana_written=true, ~ctx=t.ctx, ~scope, e, m);
      /* The annotation carries the expectation, so an ascription the body's
         rule added to settle on it would only repeat it. */
      let (e_elab, m) = in_program(without_inserted_ascription, e_elab, m);
      /* If the ascribed type does not fit what is expected, the mark goes
         on the part of the written type that does not fit. Whether it fits
         is decided on the desugared type, which meets at least as much as
         the written one, so a misfit always has a written part. */
      let misfit = !fits(~known=Path.ascribed(ctx, t_ty, e.known), t_ty);
      let (marked_in_type, m) =
        misfit
          ? MisfitAscription.mark(ctx, ~ann=t.user_term, ~ana, m)
          : (false, m);
      add(
        ~elab_term=Asc(e_elab, embedded_typ(ctx, t_ty)) |> rewrap,
        ~elab_syn_ty=t_ty,
        /* Writing the same signature here or on the binding gives
           the next item the same information. */
        ~disputed=
          _ =>
            misfit
              ? ModuleHelpers.supplied(~at_binding=true, ctx, ~ana, t_ty)
              : Option.filter(e.disputed, ~f=_ =>
                  Typ.equal_up_to_aliases(ctx, ana, t_ty)
                ),
        ~known=Path.ascribed(ctx, t_ty, e.known),
        ~marks=[],
        ~mark_mismatch=!marked_in_type,
        ~co_ctx=CoCtx.union([t.co_ctx, e.co_ctx]),
        ~probe_targets=e.probe_targets,
        m,
      );
    | Invalid(token) =>
      add(
        ~elab_term=Invalid(token) |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[BadToken(token)],
        ~co_ctx=CoCtx.hole,
        m,
      )
    | EmptyHole =>
      add(
        ~elab_term=EmptyHole |> rewrap,
        ~known=Known.hole,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[],
        ~co_ctx=CoCtx.hole,
        m,
      )
    | Deferral(position) =>
      let (elab_term, marks: list(Mark.t), message: option(Message.t)) =
        switch (position) {
        | InAp
        | InApNth(_) => (
            Deferral(position) |> rewrap,
            [],
            Some(Exp(AnaDeferralConsistent(ana))),
          )
        /* A deferral anywhere else would survive elaboration and could be
           moved around by later rewrites, so it elaborates to a hole. */
        | OutsideAp => (EmptyHole |> rewrap, [IsDeferral(position)], None)
        };
      add(
        ~elab_term,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks,
        ~message?,
        ~co_ctx=CoCtx.empty,
        m,
      );
    | Undefined =>
      add(
        ~elab_term=Undefined |> rewrap,
        ~elab_syn_ty=Unknown(Hole(EmptyHole)) |> Typ.temp,
        ~marks=[],
        ~co_ctx=CoCtx.empty,
        m,
      )
    | DrvQuote(term, sort) =>
      let (co_ctx, m) =
        drv_to_info_map(term, m, ~ctx, ~ancestors=ancestors_inclusive, ~sort);
      add(
        ~elab_term=DrvQuote(term, sort) |> rewrap,
        ~elab_syn_ty=DrvQuoteTy(sort) |> Typ.temp,
        ~marks=[],
        ~co_ctx,
        m,
      );
    | Atom(c) =>
      // Replace literal if necessary due to `use` or ana
      let c =
        Operators.replace_literal(
          c,
          MatchedTyp.atom(ctx, ana),
          ctx.use_mode,
        );
      switch (c) {
      | Ok(c) =>
        let ty = Atom(Atom.cls_of_t(c)) |> Typ.temp;
        add(
          ~elab_term=Atom(c) |> rewrap,
          ~elab_syn_ty=ty,
          ~known=Path.of_literal(c),
          ~marks=[],
          ~co_ctx=CoCtx.empty,
          m,
        );
      | Error(BadInt(str)) =>
        add(
          ~elab_term=Invalid(str) |> rewrap,
          ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
          ~marks=[BadToken(str)],
          ~co_ctx=CoCtx.empty,
          m,
        )
      };

    | LivelitName(name) =>
      let (syn_lit, marks_lit) =
        switch (Ctx.lookup_livelit(ctx, name)) {
        | None => (SynTy.unknown_internal(), [Mark.Free(name)])
        | Some(livelit) => (livelit.expansion_t, [])
        };
      add(
        ~elab_term=LivelitName(name) |> rewrap,
        ~elab_syn_ty=syn_lit,
        ~marks=marks_lit,
        /* Livelits have names of their own: this reads no variable. */
        ~co_ctx=CoCtx.empty,
        m,
      );
    | ListLit((es, elem_ty)) =>
      let ids = List.map(~f=Exp.rep_id, es);
      let inner_ana_ty = MatchedTyp.list_tolerant(ctx, ana);
      let anas = List.init(List.length(es), ~f=_ => inner_ana_ty);
      let ((es, es_elabs), m) =
        map_m_go(
          ~guide=Option.map(guide, ~f=MatchedTyp.list_tolerant(ctx)),
          m,
          anas,
          es,
        );
      let (m, es) =
        List.fold_map(
          es,
          ~init=m,
          ~f=(m, e) => {
            let (e, m) = leaving_many(~ana=inner_ana_ty, e, m);
            (m, e);
          },
        );
      let syn_tys = List.map(~f=(e: Info.exp) => e.elab_syn_ty, es);
      /* As for Cons and ListConcat, keep the element type already on
         an evaluated list. Dropping one element's cast to ? must not let
         it decide the type of all the others, as in [(), []].x. */
      let recorded = carried_elem_typ(ctx, elem_ty, syn_tys);
      let meet_ty =
        switch (recorded) {
        | Some(_) => recorded
        | None =>
          Typ.meet_all(~empty=Unknown(Internal) |> Typ.temp, ctx, syn_tys)
        };
      /* Checked against `[t]`, a literal is a list of `t` where it is
         written: its elements are cast to `t` and it carries `t`. Elements
         inconsistent with `t` keep their own meet, so the marks stay on
         them. */
      let meet_ty =
        switch (meet_ty) {
        | Some(ty) when !Typ.written_unknown(inner_ana_ty) =>
          Some(Typ.meet(ctx, ty, inner_ana_ty) |> Option.value(~default=ty))
        | Some(_)
        | None => meet_ty
        };
      let (m, ds) =
        switch (meet_ty) {
        | Some(ty) =>
          let cast = ascribe_element(ctx, ty);
          List.fold_map(
            List.zip_exn(es_elabs, syn_tys),
            ~init=m,
            ~f=(m, (d, t)) => {
              let (d, m) = cast_in_program(cast, d, t, m);
              (m, d);
            },
          );
        | None => (m, es_elabs)
        };
      let disputed = ty =>
        if (List.exists(es, ~f=(e: Info.exp) => Option.is_some(e.disputed))) {
          ModuleHelpers.join_disputes(
            ctx,
            List.map(es, ~f=(e: Info.exp) =>
              ModuleHelpers.map_dispute(e.disputed, ~f=t =>
                Typ.temp(List(t))
              )
            ),
            ty,
          );
        } else {
          None;
        };
      /* A result displays the type it carries, even when there are
         no elements from which to infer it again. */
      let list_syn_ty =
        List(
          Option.value_or_thunk(recorded, ~default=() =>
            meet_syn_types(
              ctx,
              ~settled=
                Option.value(
                  meet_ty,
                  ~default=Unknown(Internal) |> Typ.temp,
                ),
              List.map(~f=(e: Info.exp) => e.syn_ty, es),
            )
          ),
        )
        |> Typ.temp;
      switch (meet_ty) {
      | None =>
        let unknown = Unknown(Internal) |> Typ.temp;
        let syn_no_meet = SynTy.meet_of(List, unknown);
        /* As in ascribe_branch: of one type, `?`, with the disagreement at the
           mark. */
        let ds =
          List.map2_exn(
            es_elabs,
            syn_tys,
            ~f=cast_unless_equal(ctx, unknown),
          );
        add(
          ~elab_term=ListLit((ds, unknown)) |> rewrap,
          ~elab_syn_ty=syn_no_meet,
          ~syn_ty=list_syn_ty,
          ~disputed,
          ~marks=
            should_emit_nomeet_mark(ctx, ana, syn_no_meet)
              ? [NoMeet(List, Typ.add_source(ids, syn_tys))] : [],
          ~co_ctx=CoCtx.union(List.map(~f=Info.exp_co_ctx, es)),
          ~probe_targets=
            SubexpProbeTargets.union_all(
              List.map(~f=Info.exp_probe_targets, es),
            ),
          m,
        );
      | Some(ty) =>
        add(
          ~elab_term=
            ListLit((ds, embedded_typ(ctx, ty) |> Typ.all_ids_temp))
            |> rewrap,
          ~elab_syn_ty=List(ty) |> Typ.temp,
          ~syn_ty=list_syn_ty,
          ~known=
            Known.elements(
              Path.common(
                ctx,
                ty,
                List.map(es, ~f=(e: Info.exp) => e.known),
              ),
            ),
          ~disputed,
          ~marks=[],
          ~co_ctx=CoCtx.union(List.map(~f=Info.exp_co_ctx, es)),
          ~probe_targets=
            SubexpProbeTargets.union_all(
              List.map(~f=Info.exp_probe_targets, es),
            ),
          m,
        )
      };
    | Cons(hd, tl, elem_ty) =>
      let head_ana_ty = MatchedTyp.list_tolerant(ctx, ana);
      let (hd, hd_elab, m) =
        go(
          ~guide=Option.map(guide, ~f=MatchedTyp.list_tolerant(ctx)),
          ~ana=head_ana_ty,
          hd,
          m,
        );
      let (hd, m) = leaving_many(~ana=head_ana_ty, hd, m);
      /* The head's elab syn type is the element type: it is already settled
         against the element-level ana. Beside the term it is read in ctx, and
         keeps its names. Only the term holds it expanded and with temporary ids,
         one object for all the cells. A term elaborated before has its element
         type already, as a list literal does. */
      let recorded = carried_elem_typ(ctx, elem_ty, [hd.elab_syn_ty]);
      let elem_ty = Option.value(recorded, ~default=hd.elab_syn_ty);
      let tail_ana_ty = Typ.match_synswitch(ana, List(elem_ty) |> Typ.temp);
      let (tl, tl_elab, m) = go(~guide, ~ana=tail_ana_ty, tl, m);
      /* Of the names of the head's type, those that the tail's has too. */
      let inner_elab_syn_ty =
        Option.value_or_thunk(recorded, ~default=() =>
          MatchedTyp.list_tolerant(ctx, tl.elab_syn_ty)
          |> Typ.called_as(ctx, elem_ty)
        );
      let elab_term =
        Cons(
          ascribe(ctx, Some(inner_elab_syn_ty), hd_elab, hd.elab_syn_ty),
          ascribe(
            ctx,
            Some(List(inner_elab_syn_ty) |> Typ.temp),
            tl_elab,
            tl.elab_syn_ty,
          ),
          embedded_typ(ctx, inner_elab_syn_ty) |> Typ.all_ids_temp,
        )
        |> rewrap;
      add(
        ~elab_term,
        ~elab_syn_ty=List(inner_elab_syn_ty) |> Typ.temp,
        ~disputed=
          ModuleHelpers.join_disputes(
            ctx,
            [
              ModuleHelpers.map_dispute(hd.disputed, ~f=t =>
                Typ.temp(List(t))
              ),
              tl.disputed,
            ],
          ),
        ~syn_ty=
          List(
            meet_syn_types(
              ctx,
              ~settled=inner_elab_syn_ty,
              [hd.syn_ty, MatchedTyp.list_tolerant(ctx, tl.syn_ty)],
            ),
          )
          |> Typ.temp,
        ~known=
          Known.elements(
            Path.common(
              ctx,
              inner_elab_syn_ty,
              [hd.known, Known.element_of(tl.known)],
            ),
          ),
        ~marks=[],
        ~co_ctx=CoCtx.union([hd.co_ctx, tl.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([hd.probe_targets, tl.probe_targets]),
        m,
      );
    | ListConcat(e1, e2, elem_ty) =>
      let inner_ana_ty =
        List(MatchedTyp.list_tolerant(ctx, ana)) |> Typ.temp;
      let ids = List.map(~f=Exp.rep_id, [e1, e2]);
      let (e1, e1_elab, m) = go(~guide, ~ana=inner_ana_ty, e1, m);
      let (e2, e2_elab, m) = go(~guide, ~ana=inner_ana_ty, e2, m);
      /* Project each argument's synthesized type to its list element type.
         `list_tolerant` returns `?` when the arg's syn isn't a list, which
         is the correct behaviour for e.g. `A @ A` (where each `A` syns to
         a non-list constructor type but the result should still be `[?]`). */
      let elem_ty1 = MatchedTyp.list_tolerant(ctx, e1.elab_syn_ty);
      let elem_ty2 = MatchedTyp.list_tolerant(ctx, e2.elab_syn_ty);
      let elem_meet =
        Typ.meet_all(
          ~empty=Unknown(Internal) |> Typ.temp,
          ctx,
          [elem_ty1, elem_ty2],
        );
      /* As for Cons. */
      let elem_meet =
        Option.first_some(
          carried_elem_typ(ctx, elem_ty, [elem_ty1, elem_ty2]),
          elem_meet,
        );
      let syn_ty =
        List(
          meet_syn_types(
            ctx,
            ~settled=
              Option.value(
                elem_meet,
                ~default=Unknown(Internal) |> Typ.temp,
              ),
            [
              MatchedTyp.list_tolerant(ctx, e1.syn_ty),
              MatchedTyp.list_tolerant(ctx, e2.syn_ty),
            ],
          ),
        )
        |> Typ.temp;
      /* The elements of both go on under one type. */
      let concat = elem_ty => {
        let cast = cast_unless_equal(ctx, List(elem_ty) |> Typ.temp);
        let part = (e: Info.exp, elab) => cast(elab, e.elab_syn_ty);
        ListConcat(
          part(e1, e1_elab),
          part(e2, e2_elab),
          embedded_typ(ctx, elem_ty) |> Typ.all_ids_temp,
        )
        |> rewrap;
      };
      switch (elem_meet) {
      | None =>
        let syn_no_meet = SynTy.meet_of(List, Unknown(Internal) |> Typ.temp);
        add(
          ~elab_term=concat(Unknown(Internal) |> Typ.temp),
          ~disputed=
            ModuleHelpers.join_disputes(ctx, [e1.disputed, e2.disputed]),
          ~elab_syn_ty=syn_no_meet,
          ~syn_ty,
          ~marks=
            should_emit_nomeet_mark(ctx, ana, syn_no_meet)
              ? [
                NoMeet(
                  List,
                  Typ.add_source(ids, [e1.elab_syn_ty, e2.elab_syn_ty]),
                ),
              ]
              : [],
          ~co_ctx=CoCtx.union([e1.co_ctx, e2.co_ctx]),
          ~probe_targets=
            SubexpProbeTargets.union_all([
              e1.probe_targets,
              e2.probe_targets,
            ]),
          m,
        );
      | Some(elem_ty) =>
        add(
          ~elab_term=concat(elem_ty),
          ~disputed=
            ModuleHelpers.join_disputes(ctx, [e1.disputed, e2.disputed]),
          ~elab_syn_ty=List(elem_ty) |> Typ.temp,
          ~syn_ty,
          ~known=
            Known.elements(
              Path.common(
                ctx,
                elem_ty,
                List.map([e1, e2], ~f=(e: Info.exp) =>
                  Known.element_of(e.known)
                ),
              ),
            ),
          ~marks=[],
          ~co_ctx=CoCtx.union([e1.co_ctx, e2.co_ctx]),
          ~probe_targets=
            SubexpProbeTargets.union_all([
              e1.probe_targets,
              e2.probe_targets,
            ]),
          m,
        )
      };
    | Var(("$e" | "$v") as name) when is_in_filter =>
      /* Inside a filter, the meta-variables `$e` and `$v` stand for any
         expression/value, so we synthesize to `?` without consulting the ctx. */
      add(
        ~elab_term=Var(name) |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[],
        ~co_ctx=CoCtx.empty,
        m,
      )
    | Var(name) =>
      let co_ctx = CoCtx.singleton(name, Exp.rep_id(uexp), ana);

      let (syn_v, known, marks_v) =
        /* A newer constructor of this name does not hide the variable: a module
           reads its members by such names, also a module M beside
           type T = + M + B. */
        switch (Ctx.lookup_var(ctx, name)) {
        | Some({ typ, _ } as v) => (typ, Path.of_var(v), [])
        | None => (
            SynTy.unknown_internal(),
            Known.nothing,
            [missing(name, Mark.Free(name))],
          )
        };
      add(
        ~elab_term=Var(name) |> rewrap,
        ~elab_syn_ty=syn_v,
        ~known,
        ~marks=marks_v,
        ~co_ctx,
        m,
      );
    | DynamicErrorHole(operation, err) =>
      let (e, e_elab, m) = go(~ana, operation, m);
      let m = append_mark_exp(m, operation, [DynamicError(err)]);
      add(
        ~elab_term=DynamicErrorHole(e_elab, err) |> rewrap,
        ~elab_syn_ty=e.elab_syn_ty,
        ~syn_ty=e.syn_ty,
        ~disputed=_ => e.disputed,
        ~known=e.known,
        /* What is inside is marked. The hole itself is not shown, so a mark
           on it would be drawn on what is around it. */
        ~mark_mismatch=false,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | Parens(e) =>
      let (e, e_elab, m) =
        go(~pass, ~result, ~ana, ~guide, ~ana_written, ~ap_head, e, m);
      add(
        ~elab_term=Parens(e_elab) |> rewrap,
        ~elab_syn_ty=e.elab_syn_ty,
        ~syn_ty=e.syn_ty,
        ~disputed=_ => e.disputed,
        ~known=e.known,
        /* What is inside is marked. */
        ~mark_mismatch=false,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | Projector(data, e) =>
      let (e, e_elab, m) =
        go(~pass, ~result, ~ana, ~guide, ~ana_written, ~ap_head, e, m);
      add(
        ~elab_term=Projector(data, e_elab) |> rewrap,
        ~elab_syn_ty=e.elab_syn_ty,
        ~syn_ty=e.syn_ty,
        ~disputed=_ => e.disputed,
        ~known=e.known,
        /* What is inside is marked. */
        ~mark_mismatch=false,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | UnOp(raw_op, e) =>
      let op = Operators.replace_un_op(raw_op, ctx.use_mode); // Replace op if necessary due to `use`
      /* A numeric negation takes its kind from ana, else from its operand, so
         `-1.5` is float negation. Only an unelaborated `-` (parsed as Int)
         under an ambient mode: use_mode None or a non-Int op means the term
         is already elaborated, and its kind decided. */
      let (op, peek) =
        switch (ctx.use_mode, raw_op) {
        | (None, Int(_) | Nat(_) | Float(_) | SInt(_) | Bool(_))
        | (Some(_), Bool(_) | Nat(_) | Float(_) | SInt(_)) => (op, None)
        | (Some(_), Int(_)) =>
          switch (MatchedTyp.atom(ctx, ana)) {
          | Some(Int | Nat | Float | SInt) as ana_cls => (
              Operators.replace_un_op_cls(op, ana_cls, None),
              None,
            )
          | Some(Bool | String)
          | None =>
            let (e_info, e_elab, _) =
              go(~ana=syn, ~only_type=true, e, Map.empty);
            (
              Operators.replace_un_op_cls(
                op,
                None,
                MatchedTyp.atom(ctx, e_info.elab_syn_ty),
              ),
              Some((e_info, e_elab, m)),
            );
          }
        };
      /* The peek tells the kind and no more: the operand is then checked
         against that kind, as one part of it can decide the kind of another
         (`- (if b then 1.5 else (fix x -> 5))`). Where only the type is asked for, the
         kind is all there is to know. Without this, a negation within the
         operand would be checked twice as often at each level. */
      let check_operand = (~ana) =>
        switch (peek) {
        | Some(peek) when only_type => peek
        | Some(_)
        | None => go(~ana, e, m)
        };
      let op_semantics = Operators.semantics_of_un_op(op);
      switch (op_semantics) {
      | Undefined(msg) =>
        let (e, e_elab, m) = check_operand(~ana=syn);
        add(
          ~elab_term=UnOp(op, e_elab) |> rewrap,
          ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
          ~marks=[BadOperator(msg)],
          ~co_ctx=e.co_ctx,
          ~probe_targets=e.probe_targets,
          m,
        );
      | Defined(ty_in, ty_out, _) =>
        let ty_in = Atom(Atom.cls_of_kind(ty_in)) |> Typ.temp;
        let ty_out = Atom(Atom.cls_of_kind(ty_out)) |> Typ.temp;
        let (e, e_elab, m) = check_operand(~ana=ty_in);
        add(
          ~elab_term=UnOp(op, e_elab) |> rewrap,
          ~elab_syn_ty=ty_out,
          ~marks=[],
          ~co_ctx=e.co_ctx,
          ~probe_targets=e.probe_targets,
          m,
        );
      };
    | BinOp(op, e1, e2) =>
      let op = Operators.replace_bin_op(op, ctx.use_mode); // Replace op if necessary due to `use`
      let op_semantics = Operators.semantics_of_bin_op(op);
      switch (op_semantics) {
      | Undefined(msg) =>
        let (e1, e1_elab, m) = go(~ana=syn, e1, m);
        let (e2, e2_elab, m) = go(~ana=syn, e2, m);
        add(
          ~elab_term=BinOp(op, e1_elab, e2_elab) |> rewrap,
          ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
          ~marks=[BadOperator(msg)],
          ~co_ctx=CoCtx.union([e1.co_ctx, e2.co_ctx]),
          ~probe_targets=
            SubexpProbeTargets.union_all([
              e1.probe_targets,
              e2.probe_targets,
            ]),
          m,
        );
      | DefinedPoly(_) =>
        let ids = List.map(~f=Exp.rep_id, [e1, e2]);
        /* Infer both operands. Their common type tells us whether a
           comparison could inspect a function or a private value. */
        let ((es, es_elabs), m) = map_m_go(m, [syn, syn], [e1, e2]);
        let tys = List.map(~f=(e: Info.exp) => e.elab_syn_ty, es);
        let elab_poly =
          BinOp(op, List.nth_exn(es_elabs, 0), List.nth_exn(es_elabs, 1))
          |> rewrap;
        let co_poly = CoCtx.union(List.map(~f=Info.exp_co_ctx, es));
        let probe_targets_poly =
          SubexpProbeTargets.union_all(
            List.map(~f=Info.exp_probe_targets, es),
          );
        switch (Typ.meet_all(~empty=Unknown(Internal) |> Typ.temp, ctx, tys)) {
        | None =>
          add(
            ~elab_term=elab_poly,
            ~elab_syn_ty=Atom(Bool) |> Typ.fresh,
            ~marks=[NoMeet(PolyEq, Typ.add_source(ids, tys))],
            ~co_ctx=co_poly,
            ~probe_targets=probe_targets_poly,
            m,
          )
        | Some(ty) =>
          add(
            ~elab_term=elab_poly,
            ~elab_syn_ty=Atom(Bool) |> Typ.fresh,
            ~marks=
              switch (Typ.comparison_error(ctx, ty)) {
              | Some(HiddenPath(path)) => [
                  HiddenType(CompareHidden(Typ.pretty_print(path))),
                ]
              | Some(AbstractMember(name)) => [
                  HiddenType(CompareHidden(name)),
                ]
              | Some(FunctionValue(found)) => [
                  CompareFun({
                    ty,
                    found,
                  }),
                ]
              | None => []
              },
            ~co_ctx=co_poly,
            ~probe_targets=probe_targets_poly,
            m,
          )
        };
      | Defined(ty1, ty2, ty_out, _) =>
        let ty1 = Atom(Atom.cls_of_kind(ty1)) |> Typ.temp;
        let ty2 = Atom(Atom.cls_of_kind(ty2)) |> Typ.temp;
        let ty_out = Atom(Atom.cls_of_kind(ty_out)) |> Typ.temp;
        let (e1, e1_elab, m) = go(~ana=ty1, e1, m);
        let (e2, e2_elab, m) = go(~ana=ty2, e2, m);
        add(
          ~elab_term=BinOp(op, e1_elab, e2_elab) |> rewrap,
          ~elab_syn_ty=ty_out,
          ~marks=[],
          ~co_ctx=CoCtx.union([e1.co_ctx, e2.co_ctx]),
          ~probe_targets=
            SubexpProbeTargets.union_all([
              e1.probe_targets,
              e2.probe_targets,
            ]),
          m,
        );
      };
    | TupleExtension(e1, e2) =>
      let (t1, e1_elab, m) = go(e1, m);
      let m =
        switch (Typ.tuple_type(ctx, t1.elab_syn_ty)) {
        | Entries(_)
        | MayBeTuple => m
        | NoTuple => append_mark_exp(m, e1, [TupleExtensionRequiresTuples])
        };
      let (t2, e2_elab, m) = go(e2, m);
      let m =
        switch (Typ.tuple_type(ctx, t2.elab_syn_ty)) {
        | Entries(_)
        | MayBeTuple => m
        | NoTuple => append_mark_exp(m, e2, [TupleExtensionRequiresTuples])
        };

      let co_ctx = CoCtx.union([t1.co_ctx, t2.co_ctx]);
      let probe_targets =
        SubexpProbeTargets.union_all([t1.probe_targets, t2.probe_targets]);
      let elab_term = TupleExtension(e1_elab, e2_elab) |> rewrap;
      let unknown = IdTagged.FreshGrammar.Typ.unknown(Internal);
      let elab_unknown = (~left=[], ~right=[], ()) => {
        let editable = e =>
          switch (TupleEntry.type_claim(e)) {
          | Open => true
          | Closed
          | Written(_) => false
          };
        let hide = (info: Info.exp, elab, entries) =>
          /* An editable hole can take a label. A collision it might
             cause makes the extension unknown. Record that here: in
             the elaboration the hole is already an unlabeled value. */
          if (List.exists(entries, ~f=editable)) {
            cast_unless_equal(ctx, unknown, elab, info.elab_syn_ty);
          } else {
            at_unknown(ctx, ~ana=unknown, elab, info.elab_syn_ty)
            |> Option.value_map(~default=elab, ~f=snd);
          };
        TupleExtension(hide(t1, e1_elab, left), hide(t2, e2_elab, right))
        |> rewrap;
      };

      switch (
        Typ.tuple_type(ctx, t1.elab_syn_ty),
        Typ.tuple_type(ctx, t2.elab_syn_ty),
      ) {
      | (Entries(ts1), Entries(ts2)) =>
        let (elab_term, ty) =
          switch (Typ.product_extension(ts1, ts2)) {
          | Some(ty) => (elab_term, ty)
          | None => (elab_unknown(~left=ts1, ~right=ts2, ()), unknown)
          };
        add(
          ~elab_term,
          ~elab_syn_ty=ty,
          ~marks=[],
          ~co_ctx,
          ~probe_targets,
          m,
        );
      | (MayBeTuple | NoTuple, _)
      | (Entries(_), MayBeTuple | NoTuple) =>
        add(
          ~elab_term=elab_unknown(),
          ~elab_syn_ty=unknown,
          ~marks=[],
          ~co_ctx,
          ~probe_targets,
          m,
        )
      };

    | Tuple(es) =>
      /* TupleEntry.take_repeated_labels has the rule. */
      let taken = TupleEntry.take_repeated_labels(es);
      let expected_labels =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana, taken);
      let expected_as_written =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana, es);
      let original_labels = List.map(~f=TupleEntry.known_label_name, taken);
      /* A label hole could still be filled with a label inferred for another
         entry, which then has it only in its type. */
      let labels_known = !List.exists(es, ~f=TupleEntry.label_unknown);
      let (inferred_es, ana_tys, fits_without_unexpected) =
        LabeledTupleStaticsHelpers.match_entries(
          ctx,
          ~expected_labels,
          ana,
          taken,
        );
      let new_labels =
        List.map(inferred_es, ~f=((inferred, e)) =>
          Option.first_some(TupleEntry.known_label_name(e), inferred)
        );
      /* Each entry's type in the tuple's elab syn type and in its syn type:
         the same label on its value's elab syn type and syn type. */
      let guides =
        switch (Option.map(guide, ~f=Typ.written_term)) {
        | Some(Prod(ts)) when List.length(ts) == List.length(ana_tys) =>
          TupleEntry.arrange(
            ~place=TupleEntry.term_claim,
            ~entry=Typ.label_claim,
            List.map(inferred_es, ~f=snd),
            ts,
          )
        | _ => []
        };
      let (entry_infos, es_elab, m, _) =
        List.fold2_exn(
          ana_tys,
          inferred_es,
          ~init=([], [], m, guides),
          ~f=((infos, elabs, m, guides), ana, (inferred_label, entry)) => {
            let (guide, guides) =
              switch (guides) {
              | [g, ...gs] => (Some(TupleEntry.value(g)), gs)
              | [] => (None, [])
              };
            let (taken_label, value) = TupleEntry.value(entry);
            let (value_info, value_elab, m) =
              go(~guide, ~ana=TupleEntry.value(ana), value, m);
            let (value_info, m) =
              LabeledTupleStaticsHelpers.apply_inferred_label_exp(
                ~inferred_label,
                value_info,
                m,
              );
            let with_label =
                (label: option(Label.t))
                : (TupleEntry.t(Typ.t), TupleEntry.t(Typ.t)) =>
              switch (label) {
              | Some(l) => (
                  Labeled(IdTagged.IdTag.temp(), l, value_info.elab_syn_ty),
                  Labeled(IdTagged.IdTag.temp(), l, value_info.syn_ty),
                )
              | None =>
                let type_of_unlabeled =
                  LabeledTupleStaticsHelpers.type_of_unlabeled(ctx, value);
                (
                  type_of_unlabeled(value_info.elab_syn_ty),
                  type_of_unlabeled(value_info.syn_ty),
                );
              };
            let entry_label_to_info_map =
              entry_label_to_info_map(
                ~defining,
                ~only_type,
                ~ctx,
                ~ancestors=ancestors_inclusive,
                ~probe_ids,
              );
            /* A label that was taken away still has its error. */
            let (taken_co_ctx, m) =
              switch (taken_label) {
              | Some((_, l)) =>
                let (co_ctx, _, m) =
                  entry_label_to_info_map(
                    ~expected_labels=expected_as_written,
                    ~is_repeated=true,
                    l,
                    m,
                  );
                (co_ctx, m);
              | None => (CoCtx.empty, m)
              };
            let (entry_tys, elab, label_co_ctx, m) =
              switch (entry) {
              | Unlabeled(_) =>
                switch (inferred_label) {
                | Some(name) => (
                    with_label(Some(Label.temp(Label(name)))),
                    labels_known
                      ? TupleEntry.labeled(name, value_elab)
                      : Unlabeled(value_elab),
                    taken_co_ctx,
                    m,
                  )
                | None => (
                    with_label(None),
                    Unlabeled(value_elab),
                    taken_co_ctx,
                    m,
                  )
                }
              | Labeled(eq, l, _) =>
                let (label_co_ctx, l_elab, m) =
                  entry_label_to_info_map(
                    ~expected_labels,
                    ~is_repeated=false,
                    l,
                    m,
                  );
                let elab: TupleEntry.t(Exp.t) =
                  Labeled(eq, l_elab, value_elab);
                (
                  with_label(Some(Label.for_type(l))),
                  elab,
                  label_co_ctx,
                  m,
                );
              };
            (
              [(value_info, entry_tys, label_co_ctx), ...infos],
              [elab, ...elabs],
              m,
              guides,
            );
          },
        );
      let (entry_infos, es_elab) = (
        List.rev(entry_infos),
        List.rev(es_elab),
      );
      let value_infos =
        List.map(~f=((value_info, _, _)) => value_info, entry_infos);
      let elab_tys =
        List.map(~f=((_, (elab_ty, _), _)) => elab_ty, entry_infos);
      let syn_tys =
        List.map(~f=((_, (_, syn_ty), _)) => syn_ty, entry_infos);
      let elab_syn_ty = Prod(elab_tys) |> Typ.temp;
      let elab_term = Tuple(es_elab) |> rewrap;
      /* The labels that are only in its type are for a cast to give, or to wait
         for what the holes are filled with. */
      let casts = elab_term =>
        labels_known
          ? []
          : {
            let values =
              List.map(value_infos, ~f=(e: Info.exp) => e.elab_syn_ty);
            let own_ty =
              Prod(TupleEntry.with_values(es_elab, values)) |> Typ.temp;
            add_cast(
              ascribe(ctx, Some(elab_syn_ty), _, own_ty),
              elab_term,
              [],
            );
          };
      add(
        ~elab_term,
        ~casts,
        ~elab_syn_ty,
        ~syn_ty=Prod(syn_tys) |> Typ.temp,
        ~disputed=
          _ =>
            ModuleHelpers.tuple_disputes(
              elab_tys, value_infos, ~of_entry=(v: Info.exp) =>
              v.disputed
            ),
        ~known=
          Known.entries(List.map(value_infos, ~f=(e: Info.exp) => e.known)),
        /* The errors on its labels may already say why it does not fit. */
        ~mark_mismatch=
          !fits_without_unexpected
          && !
               LabeledTupleStaticsHelpers.repeats_explain_misfit(
                 ctx,
                 ~ana,
                 ~written=List.length(es),
                 ~distinct=LabeledTupleStaticsHelpers.count_distinct(es),
               ),
        ~written_size=List.length(es),
        ~co_ctx=
          CoCtx.union(
            List.map(entry_infos, ~f=((value_info, _, label_co_ctx)) =>
              CoCtx.union([value_info.co_ctx, label_co_ctx])
            ),
          ),
        ~probe_targets=
          SubexpProbeTargets.union_all(
            List.map(~f=Info.exp_probe_targets, value_infos),
          ),
        ~label_inference=
          Some(
            LabeledTupleHelpers.derive_label_inference_info(
              ~matched=
                List.map(inferred_es, ~f=((_, entry)) =>
                  Exp.rep_id(snd(TupleEntry.value(entry)))
                ),
              original_labels,
              new_labels,
            ),
          ),
        m,
      );
    | LabelLit(name) =>
      add(
        ~elab_term=LabelLit(name) |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[UnexpectedLabelSort(name)],
        ~co_ctx=CoCtx.empty,
        m,
      )
    | BuiltinFun(string) =>
      /* Only the names in Builtins.forms_init have an OCaml implementation
         that Transition can apply. Builtins.ctx_init also types the builtins
         written in Hazel and the constants, which are no BuiltinFun. */
      let fn_entry =
        VarMap.contains(Builtins.forms_init, string)
          ? Ctx.lookup_var(Builtins.ctx_init(None), string) : None;
      switch (fn_entry) {
      | Some(var) =>
        add(
          ~elab_term=BuiltinFun(string) |> rewrap,
          ~elab_syn_ty=var.typ,
          ~marks=[],
          ~co_ctx=CoCtx.empty,
          m,
        )
      | None =>
        /* Transition raises InvalidBuiltin on any other name. Invalid is
           Indet there and synthesizes the same Unknown(Internal). Not Var,
           which would resolve against an enclosing binding of that name. */
        add(
          ~elab_term=Invalid(string) |> rewrap,
          ~elab_syn_ty=SynTy.unknown_internal(),
          ~marks=[Mark.Free(string)],
          ~co_ctx=CoCtx.empty,
          m,
        )
      };

    | Dot(e1, l) =>
      let (info_e1, e1_elab, m) = go(~ana=syn, ~ap_head=BeforeDot, e1, m);
      let unknown = Unknown(Internal) |> Typ.temp;
      /* [labels] are the names that could stand on the right. */
      let dot =
          (
            ~cls: Exp.cls,
            ~checked_selection=?,
            ~labels_to_apply=[],
            ~qualified=?,
            ~label_cls=?,
            ~marks=[],
            ~message=?,
            ~label_marks,
            ~labels,
            ~known=Known.nothing,
            elab_syn_ty,
          ) => {
        let label_marks =
          switch (l.term) {
          | ExplicitNonlabel => [Mark.BadLabel(Label(l)), ...label_marks]
          | Label(_)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => label_marks
          };
        let (label_co_ctx, l_elab, m) =
          label_to_info_map(
            ~defining,
            ~only_type,
            ~ctx,
            ~ancestors=ancestors_inclusive,
            ~probe_ids,
            ~cls=?label_cls,
            ~marks=label_marks,
            ~dot_labels=Lazy.from_val(labels),
            ~labels_to_apply=Lazy.from_val(labels_to_apply),
            l,
            m,
          );
        /* A step rebuilds the context around a call. Its label
           travels with the selection through every such context. */
        let l_elab =
          switch (checked_selection) {
          | Some(checked) => {
              ...l_elab,
              annotation: {
                ...l_elab.annotation,
                checked,
              },
            }
          | None => l_elab
          };
        let co_ctx = CoCtx.union([info_e1.co_ctx, label_co_ctx]);
        switch (qualified) {
        | Some((name, q)) =>
          constructor(~qualified=q, ~co_ctx, name, None, m)
        | None =>
          add(
            ~cls=Cls.Exp(cls),
            ~elab_term=Dot(e1_elab, l_elab) |> rewrap,
            ~elab_syn_ty,
            ~known,
            ~marks,
            ~message?,
            ~co_ctx,
            ~probe_targets=info_e1.probe_targets,
            m,
          )
        };
      };
      switch (Typ.head_sig(ctx, info_e1.elab_syn_ty)) {
      | Some(s) =>
        /* `m.x`: the module's value member x. A missing member, or a type
           member named as a value, is marked on the label; the dot carries
           the same as a message. Unless a hole item in the signature could
           declare x: then x is unknown.

           Read through the path the left side is, if it is one, a member's
           type names the path's type members (`M.x : M.T`); otherwise each
           member stands alone. No type path reaches a module inside a labeled
           tuple (`p.a`), so there it does too. */
        /* Replacing the maker in two calls can lose the shared
           owner even while both names for their results remain.
           In that case use the same erasure as when the receiver
           itself was substituted. */
        let self = Path.here(ctx, info_e1.known);
        let self =
          switch (l.annotation.checked) {
          | SelectedAt(owner) =>
            Option.filter(self, ~f=p =>
              Typ.same_path(
                ~same_type=Typ.is_consistent(ctx),
                owner,
                Typ.canonical_path(ctx, p),
              )
            )
          | _ => self
          };
        let members = Sig.members(Sig.items(s));
        let exported = ConstructorStaticsHelpers.exports(ctx, s);
        let labels = exported.labels;
        let before_dot =
          IdTagged.IdTag.selected(l.annotation)
          || (
            switch (ap_head) {
            | BeforeDot => true
            | _ => false
            }
          );
        let (elab_syn_ty, label_marks, message, qualified) =
          switch (l.term) {
          | Label(name) =>
            switch (exported.select(~self?, ~before_dot, name)) {
            | Variant(q) => (q.schema, [], None, Some((name, q)))
            | NeedsPath => (unknown, [Mark.TypWantPath], None, None)
            | Field(ty) => (ty, [], None, None)
            | _ when Sig.holes(Sig.items(s)).values => (
                unknown,
                [],
                None,
                None,
              )
            | _ =>
              let (mark: Mark.t, message: Message.exp) =
                Sig.has_type(members, name)
                  ? (ModuleMemberIsType(name), ModuleMemberIsType(name))
                  : {
                    let not_found: Mark.member_not_found = {
                      name,
                      members: labels,
                    };
                    (
                      ModuleMemberNotFound(not_found),
                      ModuleMemberNotFound(not_found),
                    );
                  };
              (unknown, [mark], Some(Message.Exp(message)), None);
            }
          | ExplicitNonlabel
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => (unknown, [], None, None)
          };
        let (elab_syn_ty, known) =
          switch (self, l.term) {
          /* RULE (the page, §6). `e.x` for an e without a path is
             `let z = e in z.x`. So z ends as any other name does. */
          | (None, Label(name)) when !IdTagged.IdTag.selected(l.annotation) =>
            let (inner, z) =
              Typ.bind_var(
                ctx,
                ~name="it",
                ~id=Exp.rep_id(e1),
                ~typ=info_e1.elab_syn_ty,
                (),
              );
            let inner =
              Ctx.note_known(
                Ctx.TyVarMap.set(
                  Ctx.TyVarMap.empty,
                  ~key=z,
                  ~data=info_e1.known,
                ),
                inner,
              );
            let self = Typ.temp(Var(z));
            let leave = leaving(~inner);
            let exported = ConstructorStaticsHelpers.exports(inner, s);
            let typ =
              switch (exported.select(~self, ~before_dot, name)) {
              | Field(ty) => leave.typ(ty)
              /* A constructor needs a path that is written, and what is
                 missing is `?`: they have their marks. */
              | Variant(_)
              | NeedsPath
              | Missing => elab_syn_ty
              };
            (
              typ,
              leave.known(
                Path.member(
                  {
                    ...info_e1.known,
                    at: Some(self),
                  },
                  name,
                ),
              ),
            );
          /* After substitution there is no longer a path to the
             sealed value. Its selections have already been checked
             at the abstract type and now run at its erasure. */
          | (None, Label(name)) => (
              Typ.map_dependencies(elab_syn_ty, ~f=(~out, ~call as _, _, ty) =>
                out == 0 ? unknown : ty
              ),
              Path.member(info_e1.known, name),
            )
          | (Some(_), Label(name)) => (
              elab_syn_ty,
              Path.member(info_e1.known, name),
            )
          | (_, ExplicitNonlabel | Invalid(_) | EmptyHole | MultiHole(_)) => (
              elab_syn_ty,
              Known.nothing,
            )
          };
        dot(
          ~cls=ModuleProjection,
          ~qualified?,
          ~checked_selection=
            switch (self) {
            | Some(path) when Typ.has_projection(elab_syn_ty) =>
              let owner = Typ.canonical_path(ctx, path);
              phys_equal(path, owner) ? Selected : SelectedAt(owner);
            /* What stands there before a step is not what stands there after it. */
            | Some(_)
            | None => IdTagged.IdTag.Selected
            },
          ~labels_to_apply=exported.with_payload,
          ~label_cls=Cls.Exp(ModuleMember),
          ~message?,
          ~label_marks,
          ~labels,
          ~known,
          elab_syn_ty,
        );
      | None =>
        /* `t.x`: the entry x of a tuple, or the column x of a list of
           tuples, at the type [projected] from the entry's. */
        let project = (~unplaced=_ => Known.nothing, ts, ~projected, ~known) => {
          let labels =
            List.filter_map(~f=Typ.match_tup_label, ts) |> List.map(~f=fst);
          let (elab_syn_ty, known, label_marks) =
            switch (l.term) {
            | Label(name) =>
              switch (Typ.project_type_at(ts, name)) {
              | Some((place, typ)) => (
                  projected(typ),
                  switch (place) {
                  | Some(i) => known(i)
                  | None => unplaced(name)
                  },
                  [],
                )
              | None => (
                  unknown,
                  Known.nothing,
                  [Mark.LabelNotFound(name, labels)],
                )
              }
            | Invalid(_)
            | EmptyHole
            | MultiHole(_)
            | ExplicitNonlabel => (unknown, Known.nothing, [])
            };
          dot(
            ~cls=TupleProjection,
            ~label_marks,
            ~labels,
            ~known,
            elab_syn_ty,
          );
        };
        let not_a_tuple = () =>
          dot(
            ~cls=Dot,
            ~marks=[DotOperatorRequiresTuple],
            ~label_marks=[],
            ~labels=[],
            unknown,
          );
        switch (Typ.view(ctx, info_e1.elab_syn_ty)) {
        | Prod(ts) =>
          project(
            ts,
            ~projected=Fun.id,
            ~known=Path.entry(ctx, info_e1.elab_syn_ty, info_e1.known),
            /* An open entry can supply the field even before its position is known. */
            ~unplaced=Path.member(info_e1.known),
          )
        | List(elem) =>
          switch (Typ.view(ctx, elem)) {
          | Prod(ts) =>
            project(
              ts,
              ~projected=typ => List(typ) |> Typ.fresh,
              ~known=
                i =>
                  Known.elements(
                    Known.entry(Known.element_of(info_e1.known), i),
                  ),
            )
          | Unknown(_) =>
            dot(
              ~cls=TupleProjection,
              ~label_marks=[],
              ~labels=[],
              List(unknown) |> Typ.temp,
            )
          | Atom(_)
          | DrvQuoteTy(_)
          | TypTuple(_)
          | Variable(_)
          | List(_)
          | Arrow(_)
          | Sum(_)
          | TypAbs(_)
          | Label(_)
          | Poly(_)
          | Hidden(_)
          | Sig(_) => not_a_tuple()
          }
        /* a hole may be filled with a tuple, or with a module: `•.m = •` */
        | Unknown(_) =>
          let known =
            switch (l.term) {
            | Label(name) => Path.member(info_e1.known, name)
            | ExplicitNonlabel
            | Invalid(_)
            | EmptyHole
            | MultiHole(_) => Known.nothing
            };
          dot(
            ~cls=TupleProjection,
            ~label_marks=[],
            ~labels=[],
            ~known,
            unknown,
          );
        | Atom(_)
        | DrvQuoteTy(_)
        | TypTuple(_)
        | Variable(_)
        | Arrow(_)
        | Sum(_)
        | TypAbs(_)
        | Label(_)
        | Poly(_)
        | Hidden(_)
        | Sig(_) => not_a_tuple()
        };
      };
    | Test(e) =>
      let (e, e_elab, m) = go(~ana=Atom(Bool) |> Typ.temp, e, m);
      add(
        ~elab_term=Test(e_elab) |> rewrap,
        ~elab_syn_ty=Prod([]) |> Typ.temp,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | HintedTest(e, hint) =>
      let (e, e_elab, m) = go(~ana=Atom(Bool) |> Typ.temp, e, m);
      /* No expected type: a hint of another type is told the same as any
         other that is not a literal, not first that its type is wrong. A
         hole cannot be wrong, and still says what to write. */
      let is_hole = Poly.equal(Exp.strip_wrappers(hint).term, EmptyHole);
      let hint_ana = is_hole ? Atom(String) |> Typ.temp : syn;
      let (hint, hint_elab, m) = go(~ana=hint_ana, hint, m);
      /* The hint is never evaluated, so it has to be written out. One that
         is not elaborates to a hole: evaluation gets a string or nothing. */
      let core = Exp.strip_wrappers(hint.user_term);
      let (hint_elab, m) =
        switch (Unboxing.unbox(Atom(String), core)) {
        | Matches(_) => (hint_elab, m)
        | DoesNotMatch
        | IndetMatch =>
          /* One error is enough, and a hole is not one. */
          let needs_mark =
            !is_hole
            && Map.lookup_exp(Exp.rep_id(core), m)
            |> Option.for_all(~f=(info: Info.exp) =>
                 List.is_empty(info.marks)
               );
          let (hint_elab, m) =
            /* Discard any inserted casts along with the rejected hint.
               Its own id is the one with the program entry. */
            in_program(
              e =>
                {
                  ...e,
                  term: EmptyHole,
                },
              hint.user_term,
              m,
            );
          (
            hint_elab,
            needs_mark
              ? append_mark_exp(m, hint.user_term, [ExpectedStringLiteral])
              : m,
          );
        };
      add(
        ~elab_term=HintedTest(e_elab, hint_elab) |> rewrap,
        ~elab_syn_ty=Prod([]) |> Typ.temp,
        ~marks=[],
        ~co_ctx=CoCtx.union([e.co_ctx, hint.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([e.probe_targets, hint.probe_targets]),
        m,
      );
    | Constructor(ctr, ty) => constructor(ctr, ty, m)
    | Ap(dir, fn, arg) =>
      switch (Exp.strip_wrappers(fn).term) {
      | LivelitName(s) =>
        let livelit = Ctx.lookup_livelit(ctx, s);
        let (expansion_t, model_t) =
          switch (livelit) {
          | Some({ expansion_t, model_t, _ }) => (expansion_t, model_t)
          | None => (SynTy.unknown_internal(), SynTy.unknown_internal())
          };
        let (fn, fn_elab, m) = go(~ana=expansion_t, fn, m);
        let (arg, arg_elab, m) = go(~ana=model_t, arg, m);
        let application = (arg): Exp.term => Ap(dir, fn_elab, arg);
        let (term, marks, m) =
          switch (livelit) {
          | None => (application(arg_elab), [], m)
          | Some({ expand, _ }) =>
            switch (expand(arg.user_term)) {
            | Some(expanded) => (expanded.term, [], m)
            | None =>
              /* A model that cannot expand stays an application.
                 Its argument still needs the declared input type. */
              let (model, m) =
                cast_in_program(
                  ascribe_argument(ctx, model_t),
                  arg_elab,
                  arg.elab_syn_ty,
                  m,
                );
              (application(model), [Mark.BadLivelitModel(expansion_t)], m);
            }
          };
        /* The expansion takes the application's id. Only the model
           reads variables, whether or not expansion succeeded. */
        add(
          ~elab_term=rewrap(term),
          ~elab_syn_ty=expansion_t,
          ~marks,
          ~co_ctx=arg.co_ctx,
          ~probe_targets=
            SubexpProbeTargets.union_all([
              fn.probe_targets,
              arg.probe_targets,
            ]),
          m,
        );
      | _ =>
        /* If this is a builtin with custom statics */
        let custom_statics = custom_statics_of_head(ctx, fn);

        let (fn_ana, lookup) = fn_ana(~deferred=false, ctx, ana, fn);
        let (fn, fn_elab, m) =
          go(~ana=fn_ana, ~ap_head=Direct(lookup), fn, m);
        switch (custom_statics) {
        | Some(kind) =>
          CustomStatics.custom_statics_ap(
            ~annotation=uexp.annotation,
            ~ctx,
            ~fn_info=fn,
            kind,
            (module
             {
               let uexp_to_info_map =
                   (~ctx, ~ana=?, ~is_in_filter=?, ~ancestors=?, exp, m) =>
                 go(~ctx, ~ana?, ~is_in_filter?, ~ancestors?, exp, m);
               let add =
                 add(
                   ~disputed=?None,
                   ~known=?None,
                   ~fits_without_marked=?None,
                 );
             }),
            m,
            arg,
          )
        | None =>
          let (ty_in, ty_out) =
            MatchedTyp.arrow_tolerant(ctx, fn.elab_syn_ty);
          let (arg, arg_elab, m) = go(~ana=ty_in, ~gives=ty_out, arg, m);
          let (arg_elab, m) =
            cast_in_program(
              ascribe_argument_of(ctx, ~fn=fn_elab, ty_in),
              arg_elab,
              arg.elab_syn_ty,
              m,
            );
          let elab_term = Ap(dir, fn_elab, arg_elab) |> rewrap;
          let co_ap = CoCtx.union([fn.co_ctx, arg.co_ctx]);
          let probe_targets_ap =
            SubexpProbeTargets.union_all([
              fn.probe_targets,
              arg.probe_targets,
            ]);
          IdTagged.IdTag.is_nullary_ap(arg.user_term.annotation)
          && !Typ.is_consistent(ctx, ty_in, Prod([]) |> Typ.temp)
            ? add(
                ~elab_term,
                ~elab_syn_ty=ty_out,
                ~marks=[BadTrivAp(ty_in)],
                ~co_ctx=co_ap,
                ~probe_targets=probe_targets_ap,
                m,
              )
            : add(
                ~elab_term,
                ~elab_syn_ty=ty_out,
                ~known=Path.call(ctx, fn.known, arg.elab_syn_ty, arg.known),
                ~marks=[],
                ~co_ctx=co_ap,
                ~probe_targets=probe_targets_ap,
                m,
              );
        };
      }
    | TypAp(fn, utyp) =>
      let typfn_ana = Poly(EmptyHole |> TPat.fresh, syn) |> Typ.temp;
      let (fn, fn_elab, m) =
        go(
          ~ana=typfn_ana,
          ~ap_head=TypeArgument(constructor_target(ap_head, ana)),
          fn,
          m,
        );
      let (arg, arg_ty, m) =
        utyp_to_ty_and_info_map(
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          utyp,
          m,
        );
      let elab_term = TypAp(fn_elab, embedded_typ(ctx, arg_ty)) |> rewrap;
      let own_cast = add_cast(ascribe_constructor, _, []);
      let casts = d => directly_applied(ap_head) ? [] : own_cast(d);
      let unknown = Unknown(Internal) |> Typ.temp;
      let (option_name, ty_body) =
        MatchedTyp.poly_pair_tolerant(ctx, fn.elab_syn_ty);
      /* `e@<T1, T2>` (a `TypTuple`) instantiates every binder of a
         multi-binder `poly a, b -> …` at once. On an arity mismatch the
         result is unknown, so the body's binders don't leak out. */
      let (casts, elab_syn_ty, marks) =
        switch (option_name) {
        | None => (casts, ty_body, []) /* invalid name matches with no free type variables. */
        /* It takes any arguments, and names none in its body. */
        | Some(name) when TPat.binds_any_number(name) => (
            casts,
            ty_body,
            [],
          )
        | Some(name) =>
          let binders = TPat.binders_of(name);
          let args = TypDeferral.slots(arg_ty);
          let (expected, actual) = (
            List.length(binders),
            List.length(args),
          );
          if (expected == actual) {
            (casts, Typ.subst_many(args, binders, ty_body), []);
          } else {
            /* Evaluation goes on with `?` for each binder (DHExp.type_args), and
               the type that gives is cast to `?`, so that the mark is the only
               one. */
            let ty =
              Typ.subst_many(
                List.map(binders, ~f=_ => unknown),
                binders,
                ty_body,
              );
            (
              (
                d =>
                  add_cast(
                    cast_unless_equal(ctx, unknown, _, ty),
                    d,
                    own_cast(d),
                  )
              ),
              unknown,
              [
                Mark.TypFunApplyArityMismatch({
                  expected,
                  actual,
                }),
              ],
            );
          };
        };
      /* A capitalized name may also be a module. Only the elaborated
         constructor carries its schema. */
      let extra =
        if (applied_to_value(ap_head)
            && Option.is_some(DHExp.constructor_type(fn_elab))) {
          switch (Exp.ctr_name(fn_elab)) {
          | Some(name) =>
            ConstructorStaticsHelpers.applied_marks(
              ~applied=true,
              name,
              elab_syn_ty,
              [],
            )
          | None => []
          };
        } else {
          [];
        };
      add(
        ~elab_term,
        ~casts,
        ~elab_syn_ty,
        ~mark_mismatch=List.is_empty(extra),
        ~known=Path.instantiate(ctx, fn.known, arg_ty),
        ~marks=marks @ extra,
        ~co_ctx=CoCtx.union([fn.co_ctx, arg.co_ctx]),
        ~probe_targets=fn.probe_targets,
        m,
      );
    | DeferredAp(fn, args) =>
      /* If this is a builtin with custom statics */
      let custom_statics = custom_statics_of_head(ctx, fn);

      let (fn_ana, lookup) = fn_ana(~deferred=true, ctx, ana, fn);
      let (fn, fn_elab, m) =
        go(~ana=fn_ana, ~ap_head=Deferred(lookup), fn, m);
      /* Parentheses and projectors leave the mark on the inner head. */
      let head = Exp.strip_wrappers(fn.user_term);
      let head_info =
        phys_equal(head, fn.user_term)
          ? fn
          : Option.value(Map.lookup_exp(Exp.rep_id(head), m), ~default=fn);
      let extra_argument =
        switch (head_info.marks) {
        | [CtrExtraArg(_)] => true
        /* Only that diagnostic already accounts for the missing function. */
        | _ => false
        };
      let arg_values = List.map(~f=TupleEntry.value, args);
      let (ty_in, ty_out) = MatchedTyp.arrow_tolerant(ctx, fn.elab_syn_ty);
      /* As for a tuple */
      let taken = TupleEntry.take_repeated_labels(args);
      let expected_labels =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ty_in, taken);
      let expected_as_written =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ty_in, args);
      let entry_label_to_info_map =
        entry_label_to_info_map(
          ~defining,
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ~probe_ids,
        );
      let as_written = args;
      /* The arguments with their labels elaborated */
      let ((label_co_ctxs, m), args) =
        List.fold_map(taken, ~init=([], m), ~f=((co_ctxs, m), arg) =>
          switch (arg) {
          | Grammar.Labeled(eq, l, (_, value)) =>
            let (co_ctx, l_elab, m) =
              entry_label_to_info_map(
                ~expected_labels,
                ~is_repeated=false,
                l,
                m,
              );
            (
              ([co_ctx, ...co_ctxs], m),
              Grammar.Labeled(eq, l_elab, value),
            );
          | Unlabeled((Some((_, l)), value)) =>
            let (co_ctx, _, m) =
              entry_label_to_info_map(
                ~expected_labels=expected_as_written,
                ~is_repeated=true,
                l,
                m,
              );
            (([co_ctx, ...co_ctxs], m), Unlabeled(value));
          | Unlabeled((None, value)) => ((co_ctxs, m), Unlabeled(value))
          }
        );
      /* The variables the function and the argument labels use */
      let fn_co_ctx = CoCtx.union([fn.co_ctx, ...label_co_ctxs]);

      let (info, elab, m) =
        switch (custom_statics) {
        | Some(kind) =>
          CustomStatics.custom_statics_deferred_ap(
            ~annotation=uexp.annotation,
            ~ctx,
            ~ana,
            ~fn_info={
              ...fn,
              co_ctx: fn_co_ctx,
            },
            kind,
            (module
             {
               let uexp_to_info_map =
                   (~ctx, ~ana=?, ~is_in_filter=?, ~ancestors=?, exp, m) =>
                 go(~ctx, ~ana?, ~is_in_filter?, ~ancestors?, exp, m);
               let add =
                 add(
                   ~disputed=?None,
                   ~known=?None,
                   ~fits_without_marked=?None,
                 );
             }),
            m,
            ~as_written,
            args,
          )
        | None =>
          let num_args = List.length(args);
          switch (MatchedTyp.args(ctx, ty_in, num_args)) {
          | Ok(fields) =>
            let partial =
              LabeledTupleStaticsHelpers.partial_application(
                ctx,
                ~ana,
                fields,
                args,
              );
            let (fields, args) = List.unzip(partial.placed);
            let arg_values = List.map(args, ~f=TupleEntry.value);
            let ty_ins = List.map(fields, ~f=TupleEntry.value);
            let ((args_infos, args_elabs), m) =
              map_m_go(m, ty_ins, arg_values);
            let (args_elabs, m) =
              cast_arguments(ctx, ty_ins, args_infos, args_elabs, m);
            let arg_co_ctx =
              CoCtx.union(List.map(~f=Info.exp_co_ctx, args_infos));
            let arg_probe_targets =
              SubexpProbeTargets.union_all(
                List.map(~f=Info.exp_probe_targets, args_infos),
              );
            /* An argument whose label cannot be its field's, such as an
               explicit _ at a labeled field, misfits the input type as it
               would in a tuple. A label already marked unexpected is not
               reported again. */
            let marked_unexpected = arg =>
              switch (TupleEntry.known_label_name(arg), expected_labels) {
              | (Some(name), Some(expected)) =>
                !Set.mem(expected.set, name)
              | (Some(_), None)
              | (None, _) => false
              };
            let misplaced =
              List.exists2_exn(fields, args, ~f=(field, arg) =>
                switch (
                  TupleEntry.line_up(
                    Typ.label_claim(field),
                    TupleEntry.term_claim(arg),
                  )
                ) {
                | Differ => !marked_unexpected(arg)
                | Agree(_)
                | NotKnownYet(_) => false
                }
              );
            /* A single argument is a tuple if it is labeled, if only with `_`,
               or has got its field's name, and otherwise a value by itself.
               It misfits as the argument of a full application would. */
            let misfit_alone =
              switch (fields, args) {
              | ([field], [arg]) =>
                switch (arg, Typ.tuple_type(ctx, ty_in)) {
                | (Labeled(eq, l, _), NoTuple) when !marked_unexpected(arg) =>
                  Some(
                    Prod([Labeled(eq, l, TupleEntry.value(field))])
                    |> Typ.temp,
                  )
                | (Unlabeled(_), Entries(_)) =>
                  Some(TupleEntry.value(field))
                | (Labeled(_), NoTuple | Entries(_) | MayBeTuple)
                | (Unlabeled(_), NoTuple | MayBeTuple) => None
                }
              | ([] | [_, _, ..._], _)
              | ([_], [] | [_, _, ..._]) => None
              };
            let marks =
              switch (misfit_alone) {
              | Some(syn) => [
                  Mark.ExpectationMismatch({
                    ana: ty_in,
                    syn,
                    written_size: None,
                    is_undecided: false,
                  }),
                ]
              | None =>
                misplaced
                  ? [
                    Mark.ExpectationMismatch({
                      ana: ty_in,
                      syn:
                        Prod(
                          TupleEntry.with_values(
                            args,
                            List.map(args_infos, ~f=(info: Info.exp) =>
                              info.syn_ty
                            ),
                          ),
                        )
                        |> Typ.temp,
                      written_size: None,
                      is_undecided: false,
                    }),
                  ]
                  : []
              };
            add(
              ~elab_term=
                DeferredAp(fn_elab, TupleEntry.with_values(args, args_elabs))
                |> rewrap,
              ~casts=
                LabeledTupleStaticsHelpers.ascribe_partial_application(
                  ctx,
                  ~ty_out,
                  partial,
                ),
              ~elab_syn_ty=Arrow(partial.left, ty_out) |> Typ.temp,
              ~mark_mismatch=!extra_argument,
              ~marks,
              ~co_ctx=CoCtx.union([fn_co_ctx, arg_co_ctx]),
              ~probe_targets=
                SubexpProbeTargets.union_all([
                  fn.probe_targets,
                  arg_probe_targets,
                ]),
              m,
            );
          | Error(expected) =>
            let ty_ins =
              List.init(num_args, ~f=_ => Unknown(Internal) |> Typ.temp);
            let ((arg_infos, args_elabs), m) =
              map_m_go(m, ty_ins, arg_values);
            let arg_co_ctx =
              CoCtx.union(List.map(~f=Info.exp_co_ctx, arg_infos));
            let arg_probe_targets =
              SubexpProbeTargets.union_all(
                List.map(~f=Info.exp_probe_targets, arg_infos),
              );
            add(
              ~elab_term=
                DeferredAp(fn_elab, TupleEntry.with_values(args, args_elabs))
                |> rewrap,
              ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
              ~marks=[
                IsBadPartialAp(
                  ArityMismatch({
                    expected,
                    actual: num_args,
                  }),
                ),
              ],
              ~co_ctx=CoCtx.union([fn_co_ctx, arg_co_ctx]),
              ~probe_targets=
                SubexpProbeTargets.union_all([
                  fn.probe_targets,
                  arg_probe_targets,
                ]),
              m,
            );
          };
        };
      (info, elab, m);
    | Fun(p, e, typ, n) =>
      let (mode_pat, mode_body) = MatchedTyp.arrow_tolerant(ctx, ana);
      /* The type elaboration recorded, whose names are read where the function
         now stands: a step can put it under a binder of the same name. */
      let mode_pat =
        Option.value_map(typ, ~default=mode_pat, ~f=Typ.resolve_vars(ctx));
      let p' = binder_info(~is_param=true, ~ana=mode_pat, p);
      let (e, e_elab, m) = go(~ctx=p'.ctx, ~ana=mode_body, e, m);
      /* Second pass: re-analyze the pattern to attach the body's co_ctx, at
         what the first pass knew of the argument, as a `let`, a `case` and a
         `fix` do: what the pattern itself says more, its variables cast to. */
      let (p, p_elab, m) =
        go_pat(
          ~is_synswitch=false,
          ~is_param=true,
          ~from_call=true,
          ~co_ctx=e.co_ctx,
          ~ana=mode_pat,
          p,
          m,
        );
      let (p_ty, returned, m) =
        leaving_binder(~inner=p.ctx, ~pat=p.user_term, p.ty, e, m);
      let elab_syn_ty_fun = Arrow(p_ty, returned.elab_syn_ty) |> Typ.temp;
      /* Once, for the coverage check and the elaboration: it can be large. */
      let param_ty = embedded_typ(ctx, p_ty);
      /* Irrefutable patterns exhaust any type: skip the coverage check. */
      let p_constraint = Info.pat_constraint(p);
      let marks_fun =
        if (Coverage.Constraint.is_irrefutable(p_constraint)) {
          [];
        } else {
          let Coverage.CheckMatrix.{ exhaustiveness, _ } =
            check_coverage(~ctx, param_ty, [p]);
          switch (exhaustiveness) {
          | Exhaustive => []
          | Inexhaustive(unseen_pattern) => [
              Mark.InexhaustiveMatch([], unseen_pattern),
            ]
          };
        };
      let elab_term =
        Fun(cast_param(ctx, p_elab, p_ty), e_elab, Some(param_ty), n)
        |> rewrap;
      add(
        ~elab_term,
        ~elab_syn_ty=elab_syn_ty_fun,
        ~syn_ty=Arrow(p_ty, returned.syn_ty) |> Typ.temp,
        ~known=Known.result(returned.known),
        ~marks=marks_fun,
        ~co_ctx=CoCtx.union([p.typ_co_ctx, CoCtx.mk(ctx, p.ctx, e.co_ctx)]),
        ~probe_targets=
          SubexpProbeTargets.union_all([p.probe_targets, e.probe_targets]),
        m,
      );
    | Forall(p, e) =>
      let p' = binder_info(p);
      let (e, e_elab, m) =
        go(~ctx=p'.ctx, ~ana=Atom(Bool) |> Typ.temp, e, m);
      /* Re-analyze the binder with the body's co_ctx so its unused warning
         sees uses in the body. */
      let (p, p_elab, m) =
        go_pat(~is_synswitch=false, ~co_ctx=e.co_ctx, p, m);
      add(
        ~elab_term=Forall(p_elab, e_elab) |> rewrap,
        ~elab_syn_ty=Atom(Bool) |> Typ.temp,
        ~marks=[],
        ~co_ctx=CoCtx.union([p.typ_co_ctx, CoCtx.mk(ctx, p.ctx, e.co_ctx)]),
        ~probe_targets=
          SubexpProbeTargets.union_all([p.probe_targets, e.probe_targets]),
        m,
      );
    | TypFun(utpat, body, tfname) =>
      /* `utpat` may be a single binder or a `TPat.Tuple([…])`
         representing a multi-binder `typfun a, b -> e`. Extend the
         context with each binder, and rename the expected Poly's
         binders to the user-written names, all at once: renaming one
         at a time would capture when the names are permuted
         (`typfun b, a -> …` against `poly a, b -> …`). */
      let (name_expected_opt, item) =
        MatchedTyp.poly_pair_tolerant(ctx, ana);
      let (binder, m) =
        utpat_to_info_map(
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          utpat,
          m,
        );
      let ctx_called =
        Option.value_map(name_expected_opt, ~default=ctx, ~f=expected =>
          ImplicitQuantification.call_otherwise(ctx, scope, ~expected, utpat)
        );
      let bind_in = ctx =>
        Typ.bind_tpat_abstract(~site=true, ~skip_base=true, ctx, utpat);
      /* A name of the annotation that has no other here is `?`, also in the
         type of the `typfun`, which is read where nothing binds it. */
      let leave =
        phys_equal(ctx_called, ctx)
          ? Fn.id : Typ.unbound_to_unknown(fst(bind_in(ctx)));
      let (ctx_body, utpat) = bind_in(ctx_called);
      let user_binders = TPat.binders_of(utpat);
      let mode_body =
        switch (name_expected_opt) {
        | Some(expected_tpat) =>
          /* Each expected binder by the name the user has for it, and `?` where
             there is none: a hole, a name of a base type (an error), or another
             number of binders, which the abstraction reports if it does not fit.
             The expected name is not in scope in the body, where it could mean
             another binder or an outer type. */
          let expected_binders = TPat.binders_of(expected_tpat);
          let name_of = (user_b): Typ.term =>
            switch (TPat.tyvar_of_utpat(user_b)) {
            | Some(name) when !Ctx.is_base_typ(name) => Var(name)
            | Some(_)
            | None => Unknown(Internal)
            };
          let args =
            List.length(expected_binders) == List.length(user_binders)
              ? List.map(user_binders, ~f=name_of)
              : List.map(expected_binders, ~f=_: Typ.term =>
                  Unknown(Internal)
                );
          Typ.subst_many(
            List.map(args, ~f=Typ.temp),
            expected_binders,
            item,
          );
        | None => item
        };
      /* Only an inserted TypFun passes its chain through to the same
         source expression. A written TypFun starts with an empty chain. */
      let implicit = ImplicitQuantification.is_implicit_tpat(utpat);
      let (body, body_elab, m) =
        go(
          ~ctx=ctx_body,
          ~ana=mode_body,
          /* What stands under an added `typfun` is written at the signature. */
          ~ana_written=ana_written && implicit,
          ~chain=implicit ? chain : ImplicitQuantification.empty_chain,
          body,
          m,
        );
      let (body, m) = leaving_many(~inner=ctx_body, ~ana, body, m);
      add(
        ~elab_term=TypFun(utpat, body_elab, tfname) |> rewrap,
        ~elab_syn_ty=Poly(utpat, leave(body.elab_syn_ty)) |> Typ.temp,
        ~syn_ty=Poly(utpat, leave(body.syn_ty)) |> Typ.temp,
        ~known=Known.result(body.known),
        ~marks=[],
        ~co_ctx=CoCtx.union([binder.co_ctx, body.co_ctx]),
        ~probe_targets=body.probe_targets,
        m,
      );

    | FixF(p, e, env) =>
      let (p', p_elab, m_pat) =
        go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, ~ana, p, m);
      /* The body is checked against ana refined by the outermost types written
         on the binder: a label marked on the binder does not change it. Where a
         written type conflicts with ana, it is marked there, and the body
         need not be marked again for it. */
      let body_ana = refined_by_binder(p'.ctx, m_pat, ana, p_elab);
      let (e', e_elab, m) = go(~ctx=p'.ctx, ~ana=body_ana, e, m);
      let (p'', p_elab, m) =
        go_pat(~is_synswitch=false, ~co_ctx=e'.co_ctx, ~ana, p, m);
      /* A later binder can mention an earlier module. Both the type
         embedded on the fixpoint and the one exported to the enclosing
         expression must be readable outside the binder. */
      let leave = ty => fst(outside_pattern(~inner=p'.ctx, ty));
      let (whole, returned, m) =
        leaving_binder(~inner=p'.ctx, ~pat=p, body_ana, e', m);
      let fixf =
        fixpoint(ctx, ~whole, p_elab, e_elab, returned.elab_syn_ty, env);
      add(
        ~elab_term=fixf |> rewrap,
        ~elab_syn_ty=whole,
        ~syn_ty=leave(p'.syn_ty),
        ~disputed=_ => returned.disputed,
        ~mark_mismatch=false,
        ~marks=[],
        ~co_ctx=
          CoCtx.union([p''.typ_co_ctx, CoCtx.mk(ctx, p''.ctx, e'.co_ctx)]),
        ~probe_targets=
          SubexpProbeTargets.union_all([p''.probe_targets, e'.probe_targets]),
        m,
      );
    | If(e0, e1, e2) =>
      let branch_ids = List.map(~f=Exp.rep_id, [e1, e2]);
      let (cond, cond_elab, m) = go(~ana=Atom(Bool) |> Typ.temp, e0, m);
      let (cons, cons_elab, m) = go(~guide, ~ana, e1, m);
      let (alt, alt_elab, m) = go(~guide, ~ana, e2, m);
      let (es, branches) = outside_of_branches([cons, alt]);
      let e_syn_tys = List.map(es, ~f=(e: Info.exp) => e.elab_syn_ty);
      let (syn_if, cms_if) =
        ConstructorStaticsHelpers.syn_marks_match(
          ~joining=branches.joining,
          ctx,
          e_syn_tys,
          branch_ids,
        );
      let ascribe_branch = ascribe_branch(ctx, ~marks=cms_if, ~met=syn_if);
      add(
        ~elab_term=
          If(
            cond_elab,
            ascribe_branch(cons_elab, cons.elab_syn_ty),
            ascribe_branch(alt_elab, alt.elab_syn_ty),
          )
          |> rewrap,
        ~elab_syn_ty=syn_if,
        ~disputed=
          ModuleHelpers.join_disputes(
            ctx,
            List.map(es, ~f=(e: Info.exp) => e.disputed),
          ),
        ~known=
          Path.common(
            ~branches,
            ctx,
            syn_if,
            List.map(es, ~f=(e: Info.exp) => e.known),
          ),
        ~syn_ty=
          meet_syn_types(
            ~joining=branches.joining,
            ctx,
            ~settled=syn_if,
            List.map(es, ~f=(e: Info.exp) => e.syn_ty),
          ),
        ~marks=cms_if,
        ~co_ctx=CoCtx.union([cond.co_ctx, cons.co_ctx, alt.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([
            cond.probe_targets,
            cons.probe_targets,
            alt.probe_targets,
          ]),
        m,
      );
    | Match(scrut_exp, rules) =>
      let (scrut, scrut_elab, m) = go(~ana=syn, scrut_exp, m);
      let (ps, es) = List.unzip(rules);

      let branch_ids = List.map(~f=Exp.rep_id, es);
      let (p_ctxs, modules) =
        List.map(
          ps,
          ~f=p => {
            let (scope, modules, _) =
              bound_scope(~ana=scrut.elab_syn_ty, p, scrut.known);
            (scope, modules);
          },
        )
        |> List.unzip;
      let (m, es_and_elabs) =
        List.fold_map(
          List.zip_exn(es, p_ctxs),
          ~init=m,
          ~f=(m, (e, ctx)) => {
            let (e, elab, m) = go(~guide, ~ctx, ~ana, e, m);
            (m, (e, elab));
          },
        );
      let (es, es_elabs) = List.unzip(es_and_elabs);

      /* As they are outside of their branches. */
      let es =
        List.map2_exn(es, p_ctxs, ~f=(e, inner) =>
          leave_by(e, leaving(~inner))
        );
      let (es, branches) = outside_of_branches(es);
      let e_syn_tys = List.map(es, ~f=(e: Info.exp) => e.elab_syn_ty);
      let e_co_ctxs = List.map(~f=Info.exp_co_ctx, es);
      let (syn_ty_match, marks_match) =
        ConstructorStaticsHelpers.syn_marks_match(
          ~joining=branches.joining,
          ctx,
          e_syn_tys,
          branch_ids,
        );
      let (m, infos_and_elabs) =
        List.fold_map(
          List.zip_exn(List.zip_exn(ps, modules), e_co_ctxs),
          ~init=m,
          ~f=(m, ((p, modules), co_ctx)) => {
            let (info, p_elab, m) =
              go_pat(
                ~is_synswitch=false,
                ~is_of_value=true,
                ~modules,
                ~co_ctx,
                ~ana=scrut.elab_syn_ty,
                p,
                m,
              );
            (m, (info, p_elab));
          },
        );
      let (p_infos, ps_elabs) = List.unzip(infos_and_elabs);

      let normalized_scrut_ty = Typ.normalize(ctx, scrut.elab_syn_ty);
      let Coverage.CheckMatrix.{ exhaustiveness, redundant_rows } =
        check_coverage(~ctx, normalized_scrut_ty, p_infos);

      let marks_match' =
        switch (exhaustiveness) {
        | Exhaustive => marks_match
        | Inexhaustive(unseen_pattern) => [
            Mark.InexhaustiveMatch(marks_match, unseen_pattern),
          ]
        };
      let add_pattern_redundancy =
          (ps: list(Pat.t), redundant_rows: list(int), m: Map.t): Map.t =>
        List.fold_left(
          ~f=
            (m, row) => {
              let p = List.nth_exn(ps, row);
              switch (Id.Map.find_exn(m, IdTagged.rep_id(p))) {
              | Info.InfoPat(info) =>
                let info = prepend_pat_mark(info, Mark.Redundant);
                add_info(Pat.info_ids(p), InfoPat(info), m);
              | _ => failwith("Invalid sort for pattern.")
              };
            },
          ~init=m,
          redundant_rows,
        );
      let m = add_pattern_redundancy(ps, redundant_rows, m);
      let co_ctx =
        CoCtx.union([
          scrut.co_ctx,
          ...List.map(p_infos, ~f=(p: Info.pat) => p.typ_co_ctx)
             @ List.map2_exn(p_ctxs, e_co_ctxs, ~f=CoCtx.mk(ctx)),
        ]);
      let probe_targets =
        SubexpProbeTargets.union_all(
          [scrut.probe_targets]
          @ List.map(~f=Info.pat_probe_targets, p_infos)
          @ List.map(~f=Info.exp_probe_targets, es),
        );
      let es_elabs =
        List.map2_exn(
          es_elabs,
          e_syn_tys,
          ~f=ascribe_branch(ctx, ~marks=marks_match, ~met=syn_ty_match),
        );
      let elab_term =
        Match(scrut_elab, List.zip_exn(ps_elabs, es_elabs)) |> rewrap;
      add(
        ~elab_term,
        ~elab_syn_ty=syn_ty_match,
        ~disputed=
          ty =>
            ModuleHelpers.join_disputes(
              ctx,
              List.map(es, ~f=(e: Info.exp) => e.disputed),
              ty,
            ),
        ~syn_ty=
          meet_syn_types(
            ~joining=branches.joining,
            ctx,
            ~settled=syn_ty_match,
            List.map(es, ~f=(e: Info.exp) => e.syn_ty),
          ),
        ~known=
          Path.common(
            ~branches,
            ctx,
            syn_ty_match,
            List.map(es, ~f=(e: Info.exp) => e.known),
          ),
        ~marks=marks_match',
        ~co_ctx,
        ~probe_targets,
        m,
      );
    | Module(items) =>
      /* What the signature expects of each member, read on its own, so missing
         items assumed for a hole carry their resolved types rather than leaves
         that the module's own items could rebind. */
      let written = Typ.head_sig(ctx, ana);
      let ana_items =
        Option.map(written, ~f=s => Typ.resolved_items(~ctx, s));
      /* Guide a literal from the enclosing signature, but keep its
         own representations available to later items until the enclosing
         module has been checked. A local annotation takes precedence. */
      let signature =
        Option.first_some(
          written,
          Option.bind(guide, ~f=Typ.head_sig(ctx)),
        );
      let expected =
        Option.value_map(signature, ~default=[], ~f=s =>
          Typ.sig_members(~ctx, s)
        );
      let declarations =
        Option.value_map(signature, ~default=[], ~f=s =>
          Sig.members(Sig.items(s))
        );
      /* Only an undisputed export supplies a sibling. Its name in this
         scope unfolds to the implementation of an abstract type.
         A ModType label is the head binder’s written name, which even
         TyVar.fresh preserves. */
      let open_types = (~paths, ctx, siblings, ty) => {
        let from_sibling = (member: Grammar.member_ref, t: Typ.t): Typ.t => {
          let name =
            switch (member.root) {
            | ValueRoot(x) when paths =>
              Option.map(Ctx.lookup_var(ctx, x), ~f=(v: Ctx.var_entry) =>
                v.name
              )
            | ValueRoot(_) => None
            | TypeRoot(x) => Ctx.lookup_tvar_as_written(ctx, x)
            };
          switch (name) {
          | Some(x)
              when
                Option.equal(
                  Grammar.equal_member_root,
                  Ctx.TyVarMap.find(siblings, x),
                  Some(member.root),
                ) =>
            Typ.with_term(t, Var(x))
          | _ => t
          };
        };
        Typ.needs_owner(ty) ? Typ.map_member_refs(~f=from_sibling, ty) : ty;
      };
      /* Read the declarations again under the local definitions of
         disputed members or with just the disputed parts unknown.
         A submodule can carry a disagreement on one of its members
         through a path, as I.T in the type of a later item. */
      let replacing = (side, changes, s) =>
        Sig.items(s)
        |> List.map(~f=item =>
             switch (Sig.member_of_item(item)) {
             | None => item
             | Some(member) =>
               let root =
                 switch (member) {
                 | Sig.Val(x, _) => Grammar.ValueRoot(x)
                 | TypeAbstract(x, _)
                 | TypeManifest(x, _) => TypeRoot(x)
                 };
               List.Assoc.find(
                 changes,
                 root,
                 ~equal=Grammar.equal_member_root,
               )
               |> Option.value_map(~default=item, ~f=types =>
                    Sig.map_typ(_ => side(types), item)
                  );
             }
           )
        |> ClosedSig.of_items;
      let expected_with = (side, redefined) =>
        switch (redefined, signature) {
        | ([], _)
        | (_, None) => expected
        | ([_, ..._], Some(s)) =>
          Typ.sig_members(~ctx, Closed(replacing(side, redefined, s)))
        };
      let add_item =
          (~ctx, ~marks=[], ~ty, ~co_ctx, ~scope_co_ctx, item: Mod.t, m) =>
        add_info(
          IdTagged.(own_ids(ids(item))),
          InfoMod({
            id: Mod.rep_id(item),
            user_term: item,
            cls: Mod(Mod.cls_of_term(item.term)),
            sort: Mod,
            ctx,
            ancestors: ancestors_inclusive,
            marks,
            ty,
            co_ctx,
            scope_co_ctx,
          }),
          m,
        );
      let with_item = (c: checked_items, item: Mod.t, term: Mod.term) => {
        ...c,
        items: [
          {
            ...item,
            term,
          },
          ...c.items,
        ],
      };
      /* A binding item, bound over the items after it. [p] binds the
         names it exports; [member] forms the exported item of each. Only
         the exported names are expected anything of, and they are used by
         being exported. */
      let (let+) = (next, finish) => Next(next, finish);
      let binding_item =
          (
            ~exported,
            ~ctx,
            ~siblings,
            ~redefined,
            ~member: (~label: string, Ctx.var_entry, Typ.t) => Sig.t,
            ~go_rest,
            ~elaborate,
            item: Mod.t,
            p: Pat.t,
            def: Exp.t,
            m,
          )
          : walk((checked_items, Map.t)) => {
        let user_pat = p;
        let (p, def) = SugaredLet.desugar(p, def);
        /* A pattern's names, with their declared types. Check them
           together where that is a type on the whole pattern. Others
           are checked at the name, as in A(x), where the constructor
           determines the type of the payload. */
        let by_name = lookup =>
          List.filter_map(exported, ~f=((name, label)) =>
            Option.map(lookup(label), ~f=ty => (name, ty))
          );
        let expectation_of = bindings =>
          ModuleHelpers.expected_pat_type(
            ~ctx,
            List.map(bindings, ~f=((name, ty)) => Sig.Val(name, ty)),
            p,
          );
        let ancestors = [Mod.rep_id(item), ...ancestors_inclusive];
        /* Reading a signature alone unfolds manifest T and I.T.
           Use the local spelling if it still denotes that type. A hole
           can make the two consistent without making them equal. */
        let read = (members, label) => {
          open OptUtil.Syntax;
          let* ty = Sig.find_value(members, label);
          let resolved = open_types(~paths=true, ctx, siblings, ty);
          let* () =
            Option.some_if(Option.is_none(Typ.dependency(resolved)), ());
          if (Ctx.TyVarMap.is_empty(siblings)) {
            Some(resolved);
          } else {
            switch (Sig.find_value(declarations, label)) {
            | Some(raw) when !phys_equal(raw, ty) && Typ.needs_owner(raw) =>
              let local = open_types(~paths=true, ctx, siblings, raw);
              Some(
                !Typ.needs_owner(local)
                && Typ.equal_up_to_aliases(ctx, local, resolved)
                  ? local : resolved,
              );
            | Some(_)
            | None => Some(resolved)
            };
          };
        };
        let bindings = by_name(read(expected));
        /* An annotated name of type Int, where the signature has (a=Int), is
           Int in the module. Only from outside it is (a=x), as in
           `let x : Int = 1 in (x : (a=Int))`. Lifting its pattern would take
           a label off that the definition does not have. */
        let lifted = {
          let candidates =
            switch (item.term) {
            | ModLet(_) when Option.is_some(ctx.use_mode) =>
              let annotated = ModuleHelpers.annotated_names(p);
              List.filter(bindings, ~f=((name, ty)) =>
                List.mem(annotated, name, ~equal=String.equal)
                && Option.is_some(
                     LabeledTupleStaticsHelpers.sole_labeled_field(ctx, ty),
                   )
              );
            | _ => []
            };
          let scope =
            lazy(
              binder_info(~ctx, ~ancestors, ~is_synswitch=true, ~ana=syn, p).
                ctx
            );
          List.filter_map(
            candidates,
            ~f=((name, ty)) => {
              open OptUtil.Syntax;
              let ctx = Lazy.force(scope);
              let* own = Ctx.lookup_var(ctx, name);
              let* () =
                Option.some_if(!Typ.is_consistent(ctx, ty, own.typ), ());
              let variable =
                IdTagged.derived(
                  ~salt="lifted-member-" ++ name,
                  Mod.rep_id(item),
                  Var(name): Exp.term,
                );
              let (info, elab, _) =
                go(
                  ~only_type=true,
                  ~ctx,
                  ~ancestors,
                  ~ana=ty,
                  variable,
                  Map.empty,
                );
              Option.some_if(
                Typ.is_consistent(ctx, ty, info.syn_ty),
                (name, (elab, info.syn_ty)),
              );
            },
          );
        };
        let is_lifted = name =>
          List.Assoc.mem(lifted, name, ~equal=String.equal);
        let expectations = bindings =>
          bindings
          |> List.filter(~f=((name, _)) => !is_lifted(name))
          |> List.partition_tf(~f=((_, ty)) => Typ.hides_members(ctx, ty));
        let (guides, declared) = expectations(bindings);
        let guide =
          switch (guides) {
          | [] => None
          | _ => Option.map(expectation_of(guides), ~f=e => e.ty)
          };
        let expectation = expectation_of(declared);
        let reached =
          Option.value_map(expectation, ~default=[], ~f=e => e.names);
        let prefer_signature =
          switch (Pat.strip_wrappers(p).term) {
          | Var(name) =>
            !only_type
            && !Ctx.TyVarMap.is_empty(siblings)
            && Option.exists(
                 Sig.find_value(declarations, Mod.label(item, name)),
                 ~f=Typ.needs_owner,
               )
          | _ => false
          };
        let input = (bindings): binding => {
          prefer_signature,
          p,
          user_pat,
          def,
          expectation:
            phys_equal(bindings, declared)
              ? expectation : expectation_of(bindings),
          guide,
          at_binder:
            List.filter(bindings, ~f=((name, _)) =>
              !List.mem(reached, name, ~equal=String.equal)
            ),
        };
        let read_at = side =>
          expected_with(side, redefined)
          |> read
          |> by_name
          |> expectations
          |> snd;
        let either = lazy(read_at(snd));
        /* RULE. What is disputed changes only what the signature says of it. A member
           of which it says the same without that has the type that it would have if
           nothing was disputed: a trial gives a module at `?` the type that it is
           written with. */
        let is_apart = () =>
          List.equal(
            ((x, ty), (y, other)) =>
              String.equal(x, y) && Typ.fast_equal(ty, other),
            declared,
            Lazy.force(either),
          );
        let (b, m, finish) =
          switch (redefined) {
          | [] => prepare(~ctx, ~ancestors, input(declared), m)
          | _ when is_apart() =>
            prepare(~ctx, ~ancestors, input(declared), m)
          | [_, ..._] =>
            let bind = (~settling, bindings) =>
              let_binding(
                ~pass=None,
                ~ctx,
                ~ancestors,
                ~settling,
                ~signature=expectation,
                input(bindings),
                m,
              );
            /* Each member can have the type given by either reading.
               Two members of one pattern make that choice separately.
               A single member that happens to be a tuple still has to
               fit one reading as a whole. */
            let either = Lazy.force(either);
            let actual = lazy(read_at(fst));
            let id = Mod.rep_id(item);
            let against = bindings => {
              let neither =
                List.filter(declared, ~f=((x, expected)) =>
                  List.Assoc.find(bindings, x, ~equal=String.equal)
                  |> Option.exists(~f=own =>
                       !Typ.is_consistent(ctx, expected, own)
                       && Option.exists(
                            List.Assoc.find(
                              Lazy.force(actual),
                              x,
                              ~equal=String.equal,
                            ),
                            ~f=ty =>
                            !Typ.is_consistent(ctx, ty, own)
                          )
                     )
                );
              let select = ((x, _) as open_) =>
                Option.value_map(
                  List.Assoc.find(neither, x, ~equal=String.equal),
                  ~default=open_,
                  ~f=ty =>
                  (x, ty)
                );
              List.is_empty(neither)
                ? (true, either) : (false, List.map(either, ~f=select));
            };
            let try_ = found => {
              let (b, m) = bind(~settling=Trying(found), either);
              let bindings =
                if (Option.is_none(b.checked_at)
                    && List.is_empty(b.at_binder)) {
                  [];
                } else {
                  let own =
                    binder_info(~ctx, ~ancestors, ~ana=b.own_ty, b.p).ctx;
                  List.filter_map(declared, ~f=((x, _)) =>
                    Ctx.lookup_var(own, x)
                    |> Option.map(~f=(v: Ctx.var_entry) => (x, v.typ))
                  );
                };
              let (fits, selected) = against(bindings);
              found :=
                Id.Map.set(
                  found^,
                  ~key=id,
                  ~data={
                    bindings,
                    fits,
                  },
                );
              /* A member of neither type exports the declared one. */
              let ctx_scope =
                if (fits) {
                  b.ctx_scope;
                } else {
                  switch (expectation_of(selected)) {
                  | Some({ ty, _ }) =>
                    let (scope, _, _) =
                      bound_scope(
                        ~ctx,
                        ~ancestors,
                        ~at_binder=b.at_binder,
                        ~declared=b.declared,
                        ~ana=refined_where_consistent(ctx, b.ty_p, ty),
                        b.p,
                        b.def.known,
                      );
                    scope;
                  | None => b.ctx_scope
                  };
                };
              (
                {
                  ...b,
                  ctx_scope,
                },
                m,
              );
            };
            let settle = found =>
              bind(
                ~settling=Settled(found),
                snd(against(Id.Map.find_exn(found, id).bindings)),
              );
            let (b, m) =
              switch (settling) {
              | Trying(found) => try_(found)
              | Settled(found) when Id.Map.mem(found, id) => settle(found)
              | Settled(_)
              | Unsettled =>
                let found = ref(Id.Map.empty);
                let tried = try_(found);
                only_type || Id.Map.for_all(found^, ~f=t => t.fits)
                  ? tried : settle(found^);
              };
            (
              b,
              m,
              complete(~ctx, ~ancestors, ~user_pat, ~prefer_signature, b),
            );
          };
        let checked =
          (Option.is_some(b.checked_at) ? reached : [])
          @ List.map(b.at_binder, ~f=fst)
          |> List.map(~f=Mod.label(item));
        let entries =
          List.filter_map(exported, ~f=((x, label)) =>
            Option.map(Ctx.lookup_var(b.ctx_scope, x), ~f=entry =>
              (label, entry)
            )
          );
        /* Only the items after this one see a disputed value as unknown.
           Compare the member types before the definition settled on its
           expectation. A tuple's other bindings keep their own types. */
        let (ctx_rest, changes) =
          if (Option.is_some(b.def.disputed)
              || !List.is_empty(b.at_binder)
              || Option.exists(b.checked_at, ~f=ty =>
                   !Typ.is_consistent(ctx, ty, b.own_ty)
                   || !phys_equal(b.own_ty, b.def.syn_ty)
                   && !Typ.is_consistent(ctx, ty, b.def.syn_ty)
                 )) {
            /* Use the same pattern to pick out each component, without
               letting its annotations replace the types being compared. */
            let bare =
              Pat.map_term(~f_pat=(go, p) => go(Pat.unannotated(p)), b.p);
            let at = ana => binder_info(~ctx, ~ancestors, ~ana, bare).ctx;
            let own = at(b.own_ty);
            let value =
              phys_equal(b.own_ty, b.def.syn_ty) ? own : at(b.def.syn_ty);
            let nested =
              Option.map(b.def.disputed, ~f=((actual, later)) =>
                (at(actual), at(later))
              );
            let change = (v: Ctx.var_entry, label) => {
              open OptUtil.Syntax;
              let* () =
                Option.some_if(
                  List.mem(checked, label, ~equal=String.equal),
                  (),
                );
              let* typ = read(expected, label);
              let projected = scope =>
                Option.map(
                  Ctx.lookup_var_named(scope, v.name),
                  ~f=(binding: Ctx.var_entry) =>
                  binding.typ
                );
              let disagrees = scope =>
                Option.exists(projected(scope), ~f=t =>
                  !Typ.is_consistent(ctx, typ, t)
                );
              let parts = {
                let* (actual, later) = nested;
                let* a = projected(actual);
                let* b = projected(later);
                Option.some_if(!Typ.fast_equal(b, v.typ), (a, b));
              };
              /* A constructor payload or a written binder can supply a
                 different type at the binding itself. Compare it before
                 looking at disputes inside its definition. */
              if (!Typ.is_consistent(ctx, typ, v.typ)) {
                Some(
                  ModuleHelpers.supplied(
                    ~at_binding=true,
                    ctx,
                    ~ana=typ,
                    v.typ,
                  )
                  |> Option.value(
                       ~default=(v.typ, Unknown(Internal) |> Typ.temp),
                     ),
                );
              } else {
                switch (parts) {
                | Some(_) => parts
                | None =>
                  Option.some_if(
                    disagrees(own) || disagrees(value),
                    (v.typ, Unknown(Internal) |> Typ.temp),
                  )
                };
              };
            };
            List.fold_right(
              Ctx.added_bindings(b.ctx_scope, ctx).entries,
              ~init=(ctx, []),
              ~f=(entry, (ctx, changes)) =>
              switch (entry) {
              | Ctx.VarEntry(v) =>
                let label = Mod.label(item, TyVar.written(v.name));
                switch (change(v, label)) {
                | None => (Ctx.extend(ctx, entry), changes)
                | Some((actual, typ)) => (
                    Ctx.extend(
                      ctx,
                      VarEntry({
                        ...v,
                        typ,
                        known: Known.nothing,
                      }),
                    ),
                    [
                      (Grammar.ValueRoot(label), (actual, typ)),
                      ...changes,
                    ],
                  )
                };
              | _ => (Ctx.extend(ctx, entry), changes)
              }
            );
          } else {
            (b.ctx_scope, []);
          };
        /* A path through a disputed binding has its local meaning in
           the elaboration. A reference back to the public member would
           give it the signature's meaning again. */
        let undisputed =
          List.filter(entries, ~f=((label, _)) =>
            !
              List.Assoc.mem(
                changes,
                Grammar.ValueRoot(label),
                ~equal=Grammar.equal_member_root,
              )
          );
        let with_these =
          List.fold(
            undisputed,
            ~init=siblings,
            ~f=(siblings, (label, entry: Ctx.var_entry)) =>
            Ctx.TyVarMap.set(
              siblings,
              ~key=entry.name,
              ~data=Grammar.ValueRoot(label),
            )
          );
        let+ (c, m) =
          go_rest(
            ~changes=?Some((b.ctx_scope, changes)),
            ~ctx=ctx_rest,
            ~siblings=with_these,
            m,
          );
        let export_uses =
          exported
          |> List.map(~f=((name, _)) =>
               CoCtx.singleton(
                 name,
                 Exp.rep_id(uexp),
                 Unknown(Internal) |> Typ.temp,
               )
             );
        let (f, m) = finish(CoCtx.union([c.co_ctx, ...export_uses]), m);
        let members =
          List.map(
            entries,
            ~f=((label, entry: Ctx.var_entry)) => {
              /* Check a literal that seals a nested module at the
                 identity the implementation supplied. Then even an
                 earlier sibling can use that same module's value. */
              let ty =
                switch (
                  List.Assoc.find(
                    lifted,
                    TyVar.written(entry.name),
                    ~equal=String.equal,
                  )
                ) {
                | Some((_, ty)) => ty
                | None => entry.typ
                };
              member(
                ~label,
                entry,
                /* A later part of one pattern can use an earlier module
                   of that same pattern, just as a later item can. */
                Typ.signature_member(b.ctx_scope, ty),
              );
            },
          );
        let m =
          add_item(
            ~ctx,
            ~marks=f.marks,
            /* Show the binding's type as written when it is the type
               assigned here. A signature can give a hole more information
               or supply the recovery type after a mismatch. */
            ~ty=
              Some(
                !only_type
                && Typ.equal_up_to_aliases(ctx, b.own_ty, f.p_ana.ty)
                  ? b.own_ty : f.p_ana.ty,
              ),
            ~co_ctx=f.co_ctx,
            ~scope_co_ctx=c.co_ctx,
            item,
            m,
          );
        let c = {
          ...c,
          /* After all the items that use it as it is. */
          items:
            c.items
            @ List.map(lifted, ~f=((name, (elab, _))) =>
                IdTagged.derived(
                  ~salt="lifted-item-" ++ name,
                  Mod.rep_id(item),
                  ModLet(
                    IdTagged.derived(
                      ~salt="lifted-pattern-" ++ name,
                      Mod.rep_id(item),
                      Var(name): Pat.term,
                    ),
                    elab,
                  ): Mod.term,
                )
              ),
          members: members @ c.members,
          checked: checked @ c.checked,
          known: Path.exported(undisputed) @ c.known,
          co_ctx: f.co_ctx,
          probe_targets:
            SubexpProbeTargets.union_all([f.probe_targets, c.probe_targets]),
        };
        (with_item(c, item, elaborate(f)), m);
      };
      let leave_dispute = (~inner, ty) =>
        leaving(~inner).typ(Typ.signature_member(inner, ty));
      let rec go_items =
              (
                ~resolve,
                ~ctx,
                /* The members the items before these export: the name each is
                   bound as, and its label. */
                ~siblings: Ctx.TyVarMap.t(Grammar.member_root),
                /* The earlier members that can change how a later
                   declaration is read. */
                ~redefined: list((Grammar.member_root, (Typ.t, Typ.t)))=[],
                items: list((Mod.t, ModuleHelpers.exported)),
                m,
              )
              : walk((checked_items, Map.t)) =>
        switch (items) {
        | [] =>
          Done((
            {
              items: [],
              members: [],
              inner: ctx,
              siblings,
              checked: [],
              disputes: [],
              known: [],
              co_ctx: CoCtx.empty,
              probe_targets: SubexpProbeTargets.empty,
            },
            m,
          ))
        | [(item, exports), ...rest] =>
          let go_rest = (~changes=?, ~ctx, ~siblings, m, ()) =>
            switch (changes) {
            | None
            | Some((_, [])) =>
              go_items(~resolve, ~ctx, ~siblings, ~redefined, rest, m)
            | Some((inner, changes)) =>
              /* A disputed definition can mention a sibling the public
                 signature leaves out. Read that name while it is in scope. */
              let leave = leave_dispute(~inner);
              let disputes =
                List.map(changes, ~f=((root, (actual, later))) =>
                  (root, (leave(actual), leave(later)))
                );
              let redefined =
                List.fold(
                  disputes,
                  ~init=redefined,
                  ~f=(acc, (root, (actual, _)) as d) =>
                  switch (root) {
                  | Grammar.ValueRoot(_)
                      when Option.is_none(Typ.head_sig(ctx, actual)) => acc
                  | ValueRoot(_)
                  | TypeRoot(_) => [d, ...acc]
                  }
                );
              let+ (c, m) = (
                () => go_items(~resolve, ~ctx, ~siblings, ~redefined, rest, m)
              );
              (
                {
                  ...c,
                  disputes: disputes @ c.disputes,
                },
                m,
              );
            };
          let ancestors = [Mod.rep_id(item), ...ancestors_inclusive];
          let item = Mod.token_as_exp(item);
          switch (item.term) {
          | ModLet(p, def) =>
            binding_item(
              ~elaborate=(f: let_finished) => ModLet(f.p_elab, f.def_elab),
              ~exported=exports.values,
              ~ctx,
              ~siblings,
              ~redefined,
              ~member=
                (~label, entry, ty) => Sig.val_item(~id=entry.id, label, ty),
              ~go_rest,
              item,
              p,
              def,
              m,
            )
          | ModRenamed(labels, p, def) =>
            binding_item(
              ~elaborate=
                (f: let_finished) =>
                  ModRenamed(labels, f.p_elab, f.def_elab),
              ~exported=exports.values,
              ~ctx,
              ~siblings,
              ~redefined,
              ~member=
                (~label, entry, ty) => Sig.val_item(~id=entry.id, label, ty),
              ~go_rest,
              item,
              p,
              def,
              m,
            )
          | ModuleMod(mp, def) =>
            binding_item(
              ~elaborate=(f: let_finished) => ModLet(f.p_elab, f.def_elab),
              ~exported=exports.values,
              ~ctx,
              ~siblings,
              ~redefined,
              ~member=
                (~label, entry, ty) =>
                  Sig.module_item(~id=entry.id, label, ty),
              ~go_rest,
              item,
              MPat.to_pat(mp),
              def,
              m,
            )
          | ModType(tpat, def) =>
            let (d, m) =
              declaration(~resolve, ~ctx, ~ancestors, tpat, def, m);
            switch (d.bound) {
            /* Bound as a `type` alias is. The member is named by its label. */
            | Some(decl) =>
              let label = TyVar.written(decl.written);
              let exported = Option.is_some(exports.type_);
              /* The last declaration of the name is the member the signature
                 sees. */
              let differs_from = expected =>
                if (!exported) {
                  None;
                } else {
                  switch (Sig.lookup(expected, TypeRoot(label))) {
                  | Manifest(ty) =>
                    let ty = open_types(~paths=false, ctx, siblings, ty);
                    if (Option.is_none(Typ.dependency(ty))
                        && !Typ.is_consistent(d.ctx_scope, decl.typ, ty)) {
                      Some((
                        Mark.ModuleTypeMemberMismatch({
                          name: label,
                          expected: ty,
                          actual: decl.typ,
                        }),
                        Some(ty),
                      ));
                    } else {
                      None;
                    };
                  | Abstract(_, _, params) =>
                    let kind = Sig.hidden_kind(params);
                    Option.some_if(
                      !TypKind.consistent(kind, decl.kind),
                      (
                        Mark.HiddenType(MemberKind(label, kind, decl.kind)),
                        None,
                      ),
                    );
                  | Missing => None
                  };
                };
              let differs = differs_from(expected);
              /* Marked on the definition, unless it fits what the signature
                 says of the types that the module defines. */
              let m =
                switch (differs) {
                | Some((mark, _))
                    when
                      List.is_empty(redefined)
                      || Option.is_some(
                           differs_from(expected_with(fst, redefined)),
                         ) =>
                  append_mark_typ(m, def, [mark])
                  |> Option.value(~default=m)
                | None
                | Some(_) => m
                };
              let (changes, ctx_rest) =
                switch (differs) {
                | None => ([], d.ctx_scope)
                | Some((_, None)) => (
                    [(Grammar.TypeRoot(label), (decl.typ, decl.typ))],
                    d.ctx_scope,
                  )
                | Some((_, Some(expected))) =>
                  /* Where a use could mean either definition, leave it
                     unknown. At different kinds the two cannot stand in
                     the same place, so a use still means the local one. */
                  let recovery =
                    ModuleHelpers.disputed_type(
                      ctx,
                      ~declared=expected,
                      decl.typ,
                    );
                  let ctx_rest =
                    if (TypKind.consistent(
                          decl.kind,
                          Kinding.kind_of_typ(ctx, expected),
                        )) {
                      let alias =
                        TypeDecl.bind(~kind=Singleton(recovery), ctx, decl);
                      TypeDecl.bind_constructors(alias, decl);
                    } else {
                      d.ctx_scope;
                    };
                  let change = (
                    Grammar.TypeRoot(label),
                    (decl.typ, recovery),
                  );
                  ([change], ctx_rest);
                };
              let+ (c, m) =
                go_rest(
                  ~changes=(ctx, changes),
                  ~ctx=ctx_rest,
                  /* Like a disputed submodule, a type used by a sibling
                     retains its local meaning when the public declaration
                     is put back. They can even have different kinds. */
                  ~siblings=
                    exported && Option.is_none(differs)
                      ? Ctx.TyVarMap.set(
                          siblings,
                          ~key=decl.name,
                          ~data=Grammar.TypeRoot(label),
                        )
                      : siblings,
                  m,
                );
              let co_ctx = CoCtx.union([d.co_ctx, c.co_ctx]);
              let m =
                add_item(
                  ~ctx,
                  ~ty=Some(decl.typ),
                  ~co_ctx,
                  ~scope_co_ctx=c.co_ctx,
                  item,
                  m,
                );
              /* Retain a closed manifest definition for stepping. Expand
                 aliases now, while their lexical context is available: later
                 value substitution must not capture names in this type. The
                 definition of a parameterized type is a type function, so the
                 item keeps only the type's name of its head. */
              let c =
                with_item(
                  c,
                  item,
                  ModType(
                    TPat.to_written(decl.binder),
                    embedded_typ(decl.at, decl.typ),
                  ),
                );
              (
                {
                  ...c,
                  members:
                    exported
                      ? [
                        Sig.type_item(
                          ~id=TPat.rep_id(decl.binder),
                          label,
                          Typ.signature_member(ctx, decl.equation),
                        ),
                        ...c.members,
                      ]
                      : c.members,
                  co_ctx,
                },
                m,
              );
            | None =>
              let+ (c, m) = go_rest(~ctx, ~siblings, m);
              /* An unnamed type can still be a type member, never a value. */
              let c =
                Mod.is_type_hole(item)
                  ? with_item(
                      c,
                      item,
                      ModType(
                        TPat.to_written(tpat),
                        embedded_typ(
                          ctx,
                          Typ.unbound_to_unknown(ctx, d.def_info.ty),
                        ),
                      ),
                    )
                  : c;
              let co_ctx = CoCtx.union([d.co_ctx, c.co_ctx]);
              let m =
                add_item(
                  ~ctx,
                  ~ty=None,
                  ~co_ctx,
                  ~scope_co_ctx=c.co_ctx,
                  item,
                  m,
                );
              (
                {
                  ...c,
                  co_ctx,
                },
                m,
              );
            };
          | ModExp(e) =>
            /* A bare expression item is its expression: they share ids, the
               expression's info is the item's, and its parent is the
               module. */
            let (e, e_elab, m) =
              go(~pass, ~ctx, ~ancestors=ancestors_inclusive, ~ana=syn, e, m);
            let+ (c, m) = go_rest(~ctx, ~siblings, m);
            let co_ctx = CoCtx.union([e.co_ctx, c.co_ctx]);
            (
              with_item(
                {
                  ...c,
                  co_ctx,
                  probe_targets:
                    SubexpProbeTargets.union_all([
                      e.probe_targets,
                      c.probe_targets,
                    ]),
                },
                item,
                ModExp(e_elab),
              ),
              m,
            );
          | ModVal(x, e) =>
            let (e, e_elab, m) = go(~ctx, ~ancestors, ~ana=syn, e, m);
            /* Its value is in the later items already, so its name there is
               any other binding's of it. Only a path of types, `x.T`, still
               starts at it. */
            let (ctx_rest, name) =
              Typ.bind_local(
                ctx,
                ~name=x,
                ~binder=item,
                ~path_only=true,
                ~typ=e.elab_syn_ty,
              );
            let exported = !List.is_empty(exports.values);
            let+ (c, m) =
              go_rest(
                ~ctx=ctx_rest,
                ~siblings=
                  exported
                    ? Ctx.TyVarMap.set(
                        siblings,
                        ~key=name,
                        ~data=Grammar.ValueRoot(x),
                      )
                    : siblings,
                m,
              );
            let co_ctx =
              CoCtx.union([e.co_ctx, CoCtx.mk(ctx, ctx_rest, c.co_ctx)]);
            let m =
              add_item(
                ~ctx,
                ~ty=Some(e.elab_syn_ty),
                ~co_ctx,
                ~scope_co_ctx=c.co_ctx,
                item,
                m,
              );
            (
              with_item(
                {
                  ...c,
                  members:
                    exported
                      ? [
                        Sig.item_of_member(
                          Val(x, Typ.signature_member(ctx, e.elab_syn_ty)),
                        ),
                        ...c.members,
                      ]
                      : c.members,
                  co_ctx,
                  probe_targets:
                    SubexpProbeTargets.union_all([
                      e.probe_targets,
                      c.probe_targets,
                    ]),
                },
                item,
                ModVal(x, e_elab),
              ),
              m,
            );
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) =>
            let (uses, targets, term, m) =
              switch (item.term) {
              | MultiHole(tms) =>
                let (uses, targets, exps, m) =
                  hole_parts(~ctx, ~ancestors, m, tms);
                (
                  uses,
                  targets,
                  Mod.hole(List.map(exps, ~f=(e): Any.t => Exp(e))),
                  m,
                );
              | _ => ([], [], item.term, m)
              };
            let+ (c, m) = go_rest(~ctx, ~siblings, m);
            let co_ctx = CoCtx.union([CoCtx.hole, c.co_ctx, ...uses]);
            let probe_targets =
              SubexpProbeTargets.union_all([c.probe_targets, ...targets]);
            let m =
              add_item(
                ~ctx,
                ~ty=None,
                ~co_ctx,
                ~scope_co_ctx=c.co_ctx,
                item,
                m,
              );
            (
              with_item(
                {
                  ...c,
                  co_ctx,
                  probe_targets,
                },
                item,
                term,
              ),
              m,
            );
          };
        };
      let check_items = (~forward, ctx, resolve) =>
        run(
          go_items(
            ~resolve=(resolve, forward),
            ~ctx,
            ~siblings=Ctx.TyVarMap.empty,
            ModuleHelpers.exported_names(items),
            m,
          ),
        );
      let (c, m) = TypeDecl.with_module(ctx, items, check_items);
      /* After a step the module itself can stand in place of a
         variable. A sealed type is then erased, not a manifest
         definition of ?. Read the public view left by the seal. */
      let rec sealed = (items: list(Mod.t)) =>
        switch (items) {
        | [{ term: ModType(_, def), _ }, ...rest] =>
          switch (Typ.written_term(def)) {
          | Unknown(Erased(ty)) =>
            switch (Typ.written_term(ty)) {
            | Sig(Closed(s)) => Some(s)
            /* Keep looking until an erased type carries a closed signature. */
            | _ => sealed(rest)
            }
          | _ => sealed(rest)
          }
        | _ => None
        };
      let published = sealed(items);
      let as_sig = items =>
        Sig(Closed(ClosedSig.of_items(items))) |> Typ.temp;
      let leave =
        Typ.leave_scope(
          ~keep=Ctx.TyVarMap.mem(c.siblings),
          ~inner=c.inner,
          ~outer=ctx,
          (),
        );
      let holes = Mod.holes(items);
      let known =
        Known.members(
          (holes.values ? [(Known.any_name, Known.hole)] : []) @ c.known,
        )
        |> leave.known;
      let closed =
        leave.typ(as_sig(c.members))
        |> Path.of_members(ctx, ~siblings=c.siblings, known);
      let (checked, have_items) =
        switch (published) {
        | Some(s) => (c.items, ClosedSig.items(s))
        | None => ModuleNames.checked_exports(~ctx, ~known, closed, c.items)
        };
      let full = items =>
        switch (published) {
        | Some(s) when phys_equal(items, have_items) =>
          Typ.temp(Sig(Closed(s)))
        | _ => as_sig(items)
        };
      let leaves_out = If_written_out(holes);
      /* [syn_items] are the members with what is marked in one, or not known of
         one, as the signature has it. */
      let (syn_items, marks, fits_without_marked) =
        switch (ana_items) {
        | None => (have_items, [], lazy(false))
        | Some(ana_items) =>
          /* Report just the members that no hole can supply. */
          let (assumed, missing) =
            ModuleHelpers.missing_items(~ana_items, have_items)
            |> List.partition_tf(~f=Sig.covers(holes));
          let missing_marks =
            switch (missing) {
            | [] => []
            | _ =>
              let ms = Sig.members(missing);
              [
                Mark.ModuleMissingMembers(
                  Sig.value_names(ms) @ Sig.type_names(ms),
                ),
              ];
            };
          let available = items => {
            let members = Sig.members(items);
            /* Only insert a member type whose representations have
               been supplied. A missing nested module cannot supply one. */
            List.filter(
              members,
              ~f=
                fun
                | Val(_, ty) when Typ.hides_members(ctx, ty) => false
                | Val(_, ty)
                | TypeManifest(_, ty) => Option.is_none(Typ.dependency(ty))
                | TypeAbstract(_) => true,
            );
          };
          let expected =
            switch (written) {
            | Some(s) when Typ.hides_members(ctx, Typ.temp(Sig(s))) =>
              let have = as_sig(have_items);
              let ana = Typ.temp(Sig(s));
              let fit = fit_at(~known, ~leaves_out, ~ctx, ~ana, have);
              switch (
                ModuleHelpers.at_expected(
                  ~keep_definitions=true,
                  ctx,
                  fit,
                  ~ana,
                  have,
                )
                |> Typ.head_sig(ctx)
              ) {
              | Some(s) => available(Typ.resolved_items(~ctx, s))
              | None => available(ana_items)
              };
            | _ => available(ana_items)
            };
          let sealed =
            ModuleHelpers.sealed(
              ~ctx,
              ~expected,
              ~checked=c.checked,
              ~mismatched_types=
                List.filter_map(
                  c.disputes,
                  ~f=
                    fun
                    | (Grammar.TypeRoot(x), _) => Some(x)
                    | (ValueRoot(_), _) => None,
                ),
              have_items @ assumed,
            );
          /* Only a mismatch on the module needs a second check with
             already marked members set aside. */
          let fits_without_marked =
            lazy({
              let with_missing =
                /* The absence of a representation already has its mark.
                   For this check only, it could fit any supplied value. */
                sealed
                @ Sig.realize(
                    ModuleHelpers.missing_items(~ana_items, sealed),
                    ~by=(_, params) =>
                    Some(
                      Typ.type_function(
                        params,
                        Typ.temp(Unknown(Internal)),
                      ),
                    )
                  );
              fits(~known, ~leaves_out, as_sig(with_missing));
            });
          (sealed, missing_marks, fits_without_marked);
        };
      let elab_syn_ty = full(have_items);
      add(
        ~elab_term=Module(checked) |> rewrap,
        ~elab_syn_ty,
        ~syn_ty=
          phys_equal(syn_items, have_items) ? elab_syn_ty : full(syn_items),
        ~disputed=
          ty =>
            switch (c.disputes) {
            | [] => None
            | [_, ..._] =>
              Option.map(
                Typ.head_sig(ctx, ty),
                ~f=s => {
                  let at = side =>
                    Sig(Closed(replacing(side, c.disputes, s))) |> Typ.temp;
                  (at(fst), at(snd));
                },
              )
            },
        ~known,
        ~marks,
        /* What is marked in it, or a hole that may be what it lacks, may be all
           that keeps it from fitting. */
        ~fits_without_marked,
        ~leaves_out,
        ~co_ctx=c.co_ctx,
        ~probe_targets=c.probe_targets,
        m,
      );
    | Filter(_)
    | Seq(_)
    | Let(_)
    | Theorem(_)
    | TyAlias(_)
    | Use(_)
    | ModuleExp(_) =>
      /* These continue with the next item below. */
      assert(false)
    };
  };

  /* The same arguments as go for the body of a definition. Suspend until
     run asks for it, so even the whole reference walks long chains. */
  let rest = (~ctx=ctx, e, m, ()) =>
    ignore_part(ctx, ana, e)
      ? Done((
          ignored_info(~ctx, ~ana, ~ancestors=ancestors_inclusive, e),
          e,
          m,
        ))
      : exp_step(
          ~defining,
          ~pass,
          ~result,
          ~ctx,
          ~ana,
          ~is_in_filter,
          ~only_type,
          ~guide,
          ~settling,
          ~ancestors=ancestors_inclusive,
          ~probe_ids,
          ~scope,
          e,
          m,
        );
  let (let+) = (next, finish) => Next(next, finish);
  let default_case = () =>
    switch (term) {
    | Filter(Filter({ pat: cond, act }), body) =>
      let (cond, cond_elab, m) = go(~ana=syn, cond, m, ~is_in_filter=true);
      let+ (body, body_elab, m) = rest(body, m);
      add(
        ~elab_term=
          Filter(
            Filter({
              act,
              pat: cond_elab,
            }),
            body_elab,
          )
          |> rewrap,
        ~elab_syn_ty=body.elab_syn_ty,
        ~syn_ty=body.syn_ty,
        ~disputed=_ => body.disputed,
        ~known=body.known,
        ~marks=[],
        ~co_ctx=CoCtx.union([cond.co_ctx, body.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([
            cond.probe_targets,
            body.probe_targets,
          ]),
        m,
      );
    | Filter(Residue(i, act), body) =>
      let+ (body, body_elab, m) = rest(body, m);
      add(
        ~elab_term=Filter(Residue(i, act), body_elab) |> rewrap,
        ~elab_syn_ty=body.elab_syn_ty,
        ~syn_ty=body.syn_ty,
        ~disputed=_ => body.disputed,
        ~known=body.known,
        ~marks=[],
        ~co_ctx=CoCtx.union([body.co_ctx]),
        ~probe_targets=body.probe_targets,
        m,
      );
    | Seq(e1, e2) =>
      let (e1, e1_elab, m) = go(~pass, ~ana=syn, e1, m);
      let+ (e2, e2_elab, m) = rest(e2, m);
      add(
        ~elab_term=Seq(e1_elab, e2_elab) |> rewrap,
        ~elab_syn_ty=e2.elab_syn_ty,
        ~syn_ty=e2.syn_ty,
        ~disputed=_ => e2.disputed,
        ~known=e2.known,
        ~marks=[],
        ~co_ctx=CoCtx.union([e1.co_ctx, e2.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([e1.probe_targets, e2.probe_targets]),
        m,
      );
    | Let(p, def, body) =>
      let (binder, def) = SugaredLet.desugar(p, def);
      let (b, m, finish) =
        prepare(
          ~ctx,
          ~ancestors=ancestors_inclusive,
          {
            p: binder,
            prefer_signature: false,
            user_pat: p,
            def,
            expectation: None,
            guide: None,
            at_binder: [],
          },
          m,
        );
      let+ (body, body_elab, m) = rest(~ctx=b.ctx_scope, body, m);
      let (f, m) = finish(body.co_ctx, m);
      let leave = leaving(~inner=b.ctx_scope);
      add(
        ~elab_term=Let(f.p_elab, f.def_elab, body_elab) |> rewrap,
        ~elab_syn_ty=leave.typ(body.elab_syn_ty),
        ~syn_ty=leave.typ(body.syn_ty),
        ~disputed=_ => ModuleHelpers.map_dispute(body.disputed, ~f=leave.typ),
        /* No enclosing rule applies or selects a synthesized result.
           Expanding its identity could build f3(f2(f1(...))) from flat lets. */
        ~known=result ? Known.nothing : leave.known(body.known),
        ~marks=f.marks,
        ~co_ctx=f.co_ctx,
        ~probe_targets=
          SubexpProbeTargets.union_all([f.probe_targets, body.probe_targets]),
        m,
      );
    | Theorem(name, e1, e2) =>
      let (e1', e1_elab, m) = go(~ctx, ~ana=Atom(Bool) |> Typ.temp, e1, m);
      let (name_co_ctx, name_elab, m) =
        hyp_to_info_map(
          ~defining,
          ~only_type,
          ~probe_ids,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          name,
          m,
        );
      let body_ctx =
        switch (Hyp.name(name)) {
        | Some(x) =>
          Ctx.extend_theorem(
            ctx,
            {
              name: x,
              id: Hyp.rep_id(name),
              prop: e1_elab,
            },
          )
        | None => ctx
        };
      let+ (e2, e2_elab, m) = rest(~ctx=body_ctx, e2, m);
      add(
        ~elab_term=Theorem(name_elab, e1_elab, e2_elab) |> rewrap,
        ~elab_syn_ty=e2.elab_syn_ty,
        ~syn_ty=e2.syn_ty,
        ~disputed=_ => e2.disputed,
        ~known=e2.known,
        ~marks=[],
        ~co_ctx=CoCtx.union([name_co_ctx, e1'.co_ctx, e2.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([e1'.probe_targets, e2.probe_targets]),
        m,
      );
    | TyAlias(typat, utyp, body) =>
      let (d, m) =
        declaration(~ctx, ~ancestors=ancestors_inclusive, typat, utyp, m);
      let+ (
        {
          co_ctx,
          probe_targets,
          elab_syn_ty: ty_body,
          syn_ty: syn_ty_body,
          disputed,
          known,
          _,
        }: Info.exp,
        body_elab,
        m,
      ) =
        rest(~ctx=d.ctx_scope, body, m);
      /* Make sure types don't escape their scope. The elaborated body
         mentions no alias: a type is written out where it goes into an
         elaborated term (embedded_typ). */
      let leave = leaving(~inner=d.ctx_scope);
      add(
        ~elab_term=body_elab,
        ~elab_syn_ty=leave.typ(ty_body),
        ~syn_ty=leave.typ(syn_ty_body),
        ~disputed=_ => ModuleHelpers.map_dispute(disputed, ~f=leave.typ),
        ~known=result ? Known.nothing : leave.known(known),
        ~marks=[],
        ~co_ctx=CoCtx.union([d.co_ctx, co_ctx]),
        ~probe_targets,
        m,
      );
    | Use(typ, body) =>
      let (typ, m) =
        utyp_to_info_map(
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          typ,
          m,
        );
      let use_mode: option(Operators.mode) =
        switch (Typ.view(ctx, typ.ty)) {
        | Atom(Nat) => Some(Nat)
        | Atom(Int) => Some(Int)
        | Atom(Float) => Some(Float)
        | Atom(SInt) => Some(SInt)
        | Atom(Bool | String)
        | Unknown(_)
        | DrvQuoteTy(_)
        | Variable(_)
        | List(_)
        | Arrow(_)
        | TypAbs(_)
        | Sum(_)
        | Prod(_)
        | Label(_)
        | Poly(_)
        | TypTuple(_)
        | Sig(_)
        | Hidden(_) => None
        };
      let ctx' =
        switch (use_mode) {
        | Some(mode) => Ctx.set_use_mode(ctx, Some(mode))
        | None => ctx
        };
      let+ (body, body_elab, m) = rest(~ctx=ctx', body, m);
      let co_ctx = CoCtx.union([typ.co_ctx, body.co_ctx]);
      switch (use_mode) {
      | Some(_) =>
        add(
          ~elab_term=body_elab,
          ~elab_syn_ty=body.elab_syn_ty,
          ~syn_ty=body.syn_ty,
          ~disputed=_ => body.disputed,
          ~known=body.known,
          ~marks=[],
          ~co_ctx,
          ~probe_targets=body.probe_targets,
          m,
        )
      | None when Typ.is_unknown(ctx, typ.ty) =>
        add(
          ~elab_term=body_elab,
          ~elab_syn_ty=body.elab_syn_ty,
          ~syn_ty=body.syn_ty,
          ~disputed=_ => body.disputed,
          ~known=body.known,
          ~marks=[],
          ~co_ctx,
          ~probe_targets=body.probe_targets,
          m,
        )
      | None =>
        add(
          ~elab_term=body_elab,
          ~elab_syn_ty=body.elab_syn_ty,
          ~syn_ty=body.syn_ty,
          ~disputed=_ => body.disputed,
          ~known=body.known,
          ~marks=[
            InvalidUseMode({
              bad_typ: typ.user_term,
              inner_typ: body.elab_syn_ty,
            }),
          ],
          ~co_ctx,
          ~probe_targets=body.probe_targets,
          m,
        )
      };
    | ModuleExp(mp, def, body) =>
      /* Expand module M = def in body → let M = def in body. */
      let pat = MPat.to_pat(mp);
      let expanded =
        IdTagged.fast_copy(
          Exp.rep_id(uexp),
          Exp.fresh(Let(pat, def, body)),
        );
      let+ (expanded_info, expanded_elab, m) = (
        () =>
          uexp_to_info_map_core(
            ~defining,
            ~pass,
            ~guide,
            ~result,
            ~settling,
            ~ctx,
            ~ana,
            ~is_in_filter,
            ~only_type,
            ~ancestors=outer_ancestors,
            ~probe_ids,
            ~scope,
            ~chain,
            expanded,
            m,
          )
      );
      /* It has the let's id, so what the program has there is the let's too. */
      let info: Info.exp = {
        ...expanded_info,
        user_term: uexp,
        cls: Exp(ModuleExp),
      };
      (info, expanded_elab, add_info(ids, InfoExp(info), m));
    | _ => Done(immediate())
    };

  /* An expression whose type is not known, cast to ana, which then is the type
     its elaboration synthesizes. The `_` of a partial application stays bare:
     it takes a value that has been cast. Elsewhere a stray `_` has already
     become a hole in [elab] and needs the same cast as `?`.
     The caller skips this check when ana is unknown and asks for no labels.
     Otherwise check the result first because only an unknown result needs
     a cast and [only_if] may walk all of ana. */
  let cast_unknown = (~only_if=() => true, (info: Info.exp, elab, m)) =>
    if (Typ.is_unknown(ctx, info.elab_syn_ty)
        && !Exp.is_deferral(elab)
        && only_if()) {
      let ty = Typ.synswitch_to_internal(ana);
      let (elab, m) =
        in_program(ascribe(ctx, Some(ty), _, info.elab_syn_ty), elab, m);
      let info = {
        ...info,
        elab_syn_ty: ty,
        elab_term: elab,
      };
      (info, elab, Map.replace_exp(Exp.rep_id(uexp), info, m));
    } else {
      (info, elab, m);
    };

  // This is for lifting single values into a singleton labeled tuple when the label is not present

  switch (LabeledTupleStaticsHelpers.sole_labeled_field(ctx, ana)) {
  /* A literal with labels of its own is not lifted, nor a module that is
     written out: ana goes down to it, and any other branch is lifted by
     itself. */
  | Some(_) when LabeledTupleStaticsHelpers.gives_labeled_literal(uexp) =>
    let missing =
      LabeledTupleStaticsHelpers.(
        labeled_literal(uexp)
        |> Option.bind(~f=entries =>
             labels_missing_around(ctx, ana, entries)
             |> Option.map(~f=missing => (entries, missing))
           )
      );
    switch (missing) {
    | Some((entries, ([l, ...inner_labels], inner_ty))) =>
      Done(refused_literal(entries, inner_ty, l, ~inner_labels, m))
    | Some((_, ([], _)))
    | None => default_case()
    };
  | Some((_, l1, ana_ty))
      when LabeledTupleStaticsHelpers.is_constructed_exp(ctx, uexp) =>
    Done(lift_into_singleton(l1, ana_ty, m))
  | Some((ana_entry, l1, ana_ty)) =>
    // We can flatten this by pulling it up on the case match but since OCaml is strict it'll be evaluated.

    /* Only the types of this pass are read: the expression's, and those of its
       branches. */
    let (e, _, m_types) = go(~ana=syn, ~only_type=true, uexp, Map.empty);

    switch (Typ.tuple_type(ctx, e.elab_syn_ty)) {
    | Entries([entry])
        when
          Typ.may_line_up(ana_entry, entry)
          || LabeledTupleStaticsHelpers.mislabels_sole_field(
               ctx,
               ~field=ana_ty,
               entry,
             ) =>
      default_case()
    /* Only the value tells whether it is the one-entry tuple or that entry's
       value, so a cast decides as the program runs
       (Ascriptions.is_value_of_field). */
    | MayBeTuple =>
      after_step(default_case(), cast_unknown(~only_if=() => true))
    /* A branch whose type is not known may be the tuple, though another is
       known to be the entry's value: each is lifted by itself. */
    | Entries(_)
    | NoTuple when has_branch_of_unknown_type(m_types, uexp) => default_case()
    | Entries(_)
    | NoTuple => Done(lift_into_singleton(l1, ana_ty, m))
    };
  /* Avoid opening the type of a module's exports at every enclosing let. */
  | None when Typ.written_unknown(ana) => default_case()
  | None =>
    /* The value does not get the labels of ana as the program runs. If it does
       not have them, or has one where ana says that there is none, the cast
       shows what was asked for. */
    after_step(
      default_case(),
      cast_unknown(~only_if=() =>
        LabeledTupleStaticsHelpers.asks_for_labels(ctx, ana)
      ),
    )
  };
}
and upat_to_info_map =
    /* The qualifier of a constructor pattern is an expression. */
    (
      ~defining=[],
      ~only_type,
      ~is_synswitch,
      ~ctx,
      // the co-ctx of the pattern's scope
      ~co_ctx,
      ~ancestors: Info.ancestors,
      /* The variables the whole pattern binds more than once. Not given for a
         whole pattern, only for a part of one. */
      ~duplicate_bindings: option(list(Var.t))=?,
      ~ana: Typ.t=Unknown(Internal) |> Typ.temp,
      ~under_ascription: bool=false,
      /* Whether ana is only what the value matched is of, which the value took
         from the pattern itself where it could. */
      ~is_of_value: bool=false,
      ~modules=ModuleNames.empty,
      /* At a parameter the call casts the argument to the type the
         pattern gives it. Inside an ascription or a constructor we
         instead match a value of the type given there. */
      ~from_call: bool=false,
      /* At the head of C(p), the type to use for constructor lookup. */
      ~ap_head=Unapplied,
      /* Whether ana says more than is known of the value, by what is written
         beside this pattern. Only a variable takes the value for what ana says,
         so it casts it, whatever stands around it. */
      ~cast_variables: bool=false,
      ~at_binder: list((string, Typ.t))=[],
      /* Whether this is (part of) a function's parameter, whose type may be
         written far from it. A pattern of a `let`, a `case` or a module's item
         stands at its value, which a variable is a name for, whatever name. */
      ~is_param: bool=false,
      /* Whether this pattern stands for the name of a signature's `let` and is
         none. No value is matched with it, so its annotation says nothing of
         it, and an application in it needs no constructor. Its parts are
         checked as those of any pattern. */
      ~not_a_name: bool=false,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      ~warn_unused: bool=true,
      ~list_pass: list_pass=Refine,
      /* For the annotation of a closed signature's item
         (resolved_utyp_to_info_map). */
      ~seen: option(typ_infos)=None,
      upat: Pat.t,
      m: Map.t,
    )
    : (Info.pat, Pat.t, Map.t) => {
  let (term, rewrap) = Pat.unwrap(upat);
  let ancestors_inclusive = [Pat.rep_id(upat)] @ ancestors;
  let duplicate_bindings =
    switch (duplicate_bindings) {
    | Some(names) => names
    | None => Pat.get_duplicate_bindings(upat)
    };
  let add =
      (
        ~user_term: Pat.t=upat,
        ~elab_term: Pat.t=user_term,
        ~ctx=ctx,
        ~co_ctx=co_ctx,
        ~ana=ana,
        /* The type this pattern's rule gives it, built from its
           children's settled types (their ty). */
        ~rule_ty: Typ.t,
        ~syn_ty=rule_ty,
        ~marks: list(Mark.t)=[],
        ~warnings: list(Warning.list_item)=[],
        /* What the types written in this pattern use: of each of its parts. */
        ~typ_co_ctx: CoCtx.t,
        ~probe_targets: SubexpProbeTargets.t=SubexpProbeTargets.empty,
        ~message: option(Message.t)=?,
        ~constraint_: Coverage.Constraint.t,
        ~label_inference: option(Info.label_inference(Info.pat))=None,
        ~inferred_label: option(LabeledTuple.label)=None,
        /* Whether a mismatch with ana is marked on this pattern, as for
           expressions. False where the rule's own marks already say why it
           does not fit; ty settles on ana either way. */
        ~mark_mismatch=true,
        /* How many entries a tuple is written with, for that mark. */
        ~written_size: option(int)=?,
        m: Id.Map.t(Info.t),
      )
      : (Info.pat, Pat.t, Map.t) => {
    /* A mismatch is marked here, beside any other marks, and goes no
       further up: ty settles on ana, and parents build from ty. */
    let met = Typ.meet(ctx, ana, rule_ty);
    let mismatch =
      expectation_mismatch_mark(~written_size?, ~met, ana, rule_ty);
    let marks =
      switch (mismatch) {
      | None => marks
      | Some(_) when !mark_mismatch => marks
      | Some(m) => marks @ [m]
      };
    let message =
      Option.value_or_thunk(message, ~default=() =>
        !List.is_empty(marks)
          ? Message.Pat(Message.Default)
          : {
            let met =
              phys_equal(syn_ty, rule_ty) ? met : Typ.meet(ctx, ana, syn_ty);
            Message.Pat(
              Typ.is_syn_switch(ana)
                ? Message.Default
                : Message.Common(syn_ana_ok_common(~met, ana, syn_ty)),
            );
          }
      );
    let cls = Cls.Pat(Pat.cls_of_term(user_term.term));
    let ty = settled_typ(~met, ana, rule_ty);
    let warning_acc =
      warnings
      @ (
        switch (user_term.term) {
        | Var(name) when warn_unused => Warning.var_is_unused(co_ctx, name)
        | _ => []
        }
      );
    /* A pattern that does not fit what is expected matches as a hole,
       whether the mismatch is marked on it or what explains it is. */
    let ill_fitting = !List.is_empty(marks) || Option.is_some(mismatch);
    let constraint_': Coverage.Constraint.t =
      switch (constraint_, ill_fitting) {
      | (Coverage.Constraint.Hole(_), _) => constraint_
      | (_, true) => Hole(Some(constraint_))
      | (_, false) => constraint_
      };
    let self_id = Pat.rep_id(user_term);
    let probe_targets =
      SubexpProbeTargets.add_self(
        ~is_probed=Id.Map.mem(probe_ids, self_id),
        ~captures=() => Pat.bindings(user_term),
        self_id,
        probe_targets,
      );
    let info: Info.pat = {
      cls,
      syn_ty,
      marks,
      ana,
      ty,
      message,
      warnings: warning_acc,
      ctx,
      co_ctx,
      typ_co_ctx,
      probe_targets,
      ancestors,
      user_term,
      elab_term,
      constraint_: constraint_',
      label_inference,
      inferred_label,
    };
    (info, elab_term, add_info(Pat.info_ids(user_term), InfoPat(info), m));
  };
  let constructor = (~qualified=?, ~typ_co_ctx=CoCtx.empty, ctr, ty, m) => {
    let (syn_ctr, cms_ctr) =
      ConstructorStaticsHelpers.pat_typ(
        ~qualified?,
        ~is_ap_head=directly_applied(ap_head),
        ctx,
        ctr,
        constructor_target(ap_head, ana),
        ty,
      );
    /* The elaboration carries the type synthesized here, so checking it
       again synthesizes the same; a free constructor has none, as in an
       expression. */
    let elab_ty =
      switch (cms_ctr) {
      | [FreeConstructor(_)] => None
      /* any other mark is on a constructor that was found, so it has a
         type */
      | _ => Some(embedded_typ(ctx, syn_ctr) |> Typ.all_ids_temp)
      };
    add(
      ~typ_co_ctx,
      ~elab_term=Constructor(ctr, Some(elab_ty)) |> rewrap,
      ~rule_ty=syn_ctr,
      ~marks=cms_ctr,
      /* A missing argument is what keeps the arrow type from fitting
         ana. */
      ~mark_mismatch=List.is_empty(cms_ctr),
      ~ctx,
      ~constraint_=Coverage.Constraint.Ap(ctr, None),
      m,
    );
  };
  let leaf = add(~typ_co_ctx=CoCtx.empty);
  let ancestors = (); // Deliberately shadowed so there's no risk of using it by mistake
  let _ = ancestors;
  /* A nested pattern starts its own chain. Only transparent wrappers
     and the tail of a cons stay on the same spine. */
  let (refine_lists, tail_pass, nested_pass) =
    switch (list_pass) {
    | Refine
    | RefinedTail => (true, RefinedTail, Refine)
    | PreviewTail => (false, PreviewTail, Unrefined(Map.empty))
    | Unrefined(_) => (false, list_pass, list_pass)
    };
  let go =
      (
        ~only_type=only_type,
        ~is_synswitch=is_synswitch,
        ~ctx=ctx,
        ~co_ctx=co_ctx,
        ~duplicate_bindings=duplicate_bindings,
        ~ana=ana,
        ~under_ascription=false,
        ~is_of_value=is_of_value,
        ~from_call=from_call,
        ~ap_head=Unapplied,
        ~cast_variables=cast_variables,
        ~not_a_name=false,
        ~warn_unused=warn_unused,
        ~list_pass=nested_pass,
        upat: Pat.t,
        m: Map.t,
      ) => {
    upat_to_info_map(
      ~defining,
      ~only_type,
      ~is_synswitch,
      ~ctx,
      ~co_ctx,
      ~ancestors=ancestors_inclusive,
      ~duplicate_bindings,
      ~ana,
      ~under_ascription,
      ~is_of_value,
      ~modules,
      ~from_call,
      ~ap_head,
      ~cast_variables,
      ~at_binder,
      ~is_param,
      ~not_a_name,
      ~probe_ids,
      ~warn_unused,
      ~list_pass,
      upat,
      m: Map.t,
    );
  };
  let unknown = Unknown(is_synswitch ? SynSwitch : Internal) |> Typ.temp;

  /* At each part of a pattern the names of the parts to its left are
     in scope. A use in a type belongs to that earlier binder, and is
     free in the whole pattern only if none of those parts binds it. */
  let in_pattern = (before, here, scope: CoCtx.t, m: Map.t) =>
    if (List.is_empty(scope.uses) || phys_equal(before, here)) {
      (scope, m);
    } else {
      let bound = Ctx.added_bindings(here, before);
      let (free, m) =
        List.fold_right(
          scope.uses, ~init=([], m), ~f=((name, _) as use, (free, m)) =>
          switch (Ctx.lookup_var(bound, name)) {
          | None => ([use, ...free], m)
          | Some({ id, _ }) =>
            /* The binding site records the use. Each singleton lift moves
               its warning to the enclosing pattern, up to the written one. */
            let rec record_use = (info: Info.pat, m) => {
              let co_ctx =
                CoCtx.union([
                  {
                    ...CoCtx.empty,
                    uses: [use],
                  },
                  info.co_ctx,
                ]);
              let warnings =
                List.filter(info.warnings, ~f=(Pat(UnusedVar(x))) =>
                  !String.equal(name, x)
                );
              let m =
                add_info(
                  Pat.info_ids(info.user_term),
                  InfoPat({
                    ...info,
                    co_ctx,
                    warnings,
                  }),
                  m,
                );
              let site = Pat.rep_id(info.user_term);
              switch (Map.parent_ci_of(m, site)) {
              | Some(
                  InfoPat(
                    {
                      label_inference:
                        Some(
                          SingletonLabelInference({ pre_labeled_info, _ }),
                        ),
                      _,
                    } as parent,
                  ),
                )
                  when Id.equal(Pat.rep_id(pre_labeled_info.user_term), site) =>
                record_use(parent, m)
              | _ => m
              };
            };
            let m =
              switch (Id.Map.find(m, id)) {
              | Some(Info.InfoPat(info)) => record_use(info, m)
              | _ => m
              };
            (free, m);
          }
        );
      (
        {
          ...scope,
          uses: free,
        },
        m,
      );
    };
  /* The constraint of a list's element or tail, given its pattern's info and
     elaboration at the type refined by its siblings. The elaboration has the
     labels of that type, but coverage is about the type that is `known`: a label
     that only a sibling says need not be the value's. */
  let constraint_of_elab =
      (~refined, ~known, ~ctx, info: Info.pat, elab, m): Coverage.Constraint.t =>
    switch (info.constraint_) {
    | Hole(_) => info.constraint_
    | _ when Typ.fast_equal(refined, known) => info.constraint_
    /* fits, and may ask for labels */
    | _ =>
      let (info, _, _) =
        go(
          ~only_type=true,
          ~ctx,
          ~ana=known,
          ~list_pass=Unrefined(m),
          elab,
          Map.empty,
        );
      info.constraint_;
    };

  /* A pattern where a tuple of one label is expected is lifted into it, by
     the rule for a value ([lift_into_singleton] in [uexp_to_info_map]). The
     [inner_labels] go between [l] and the pattern, outermost first. The info of
     the entry comes with it. */
  let lift_into_singleton = (~inner_labels=[], l, entry_ty, m) => {
    /* The binding pass and the pass that records uses must give this
       entry the same site, including when a type path names it. */
    let original =
      IdTagged.derived(~salt="singleton-pattern", Pat.rep_id(upat), term);
    /* In a tuple of each inner label */
    let within = (~f, x) => List.fold_right(inner_labels, ~init=x, ~f);
    let singleton = p =>
      Tuple([
        TupleEntry.labeled(
          l,
          within(p, ~f=(l, p) =>
            Tuple([TupleEntry.labeled(l, p)]) |> Pat.fresh
          ),
        ),
      ])
      |> rewrap;
    let singleton_type = entry_ty => {
      let of_label = (l, ty) =>
        Prod([Typ.labeled_entry(l, ty)]) |> Typ.temp;
      of_label(l, within(entry_ty, ~f=of_label));
    };
    let (entry, entry_elab, m) =
      go(~ana=entry_ty, ~duplicate_bindings, original, m);
    /* The cursor is on the pattern as written, whose marks and warnings are
       those of the entry. They are recorded there, below, and not also on
       the synthetic entry. */
    let m =
      add_info(
        Pat.info_ids(original),
        InfoPat({
          ...entry,
          marks: [],
          warnings: [],
        }),
        m,
      );
    let lifted =
      add(
        ~user_term=singleton(original),
        ~elab_term=singleton(entry_elab),
        ~ctx=entry.ctx,
        ~rule_ty=singleton_type(entry.ty),
        ~syn_ty=singleton_type(entry.syn_ty),
        ~marks=entry.marks,
        ~warnings=entry.warnings,
        ~message=entry.message,
        ~typ_co_ctx=entry.typ_co_ctx,
        ~probe_targets=entry.probe_targets,
        ~constraint_=
          Coverage.Constraint.(
            Tuple([within(entry.constraint_, ~f=(_, c) => Tuple([c]))])
          ),
        ~label_inference=
          Info.singleton_label_inferences(
            [l, ...inner_labels],
            ~within=entry.label_inference,
            ~entry=label_inference =>
            {
              ...entry,
              label_inference,
            }
          ),
        m,
      );
    (entry, lifted);
  };

  /* refused_literal for a tuple pattern with labels of its own. Such a rule may
     not match, as any other with an error. */
  let refused_pattern = (entries, inner_ty, l, ~inner_labels, m) => {
    let (entry, (info, elab, m)) =
      lift_into_singleton(~inner_labels, l, inner_ty, m);
    let expected_labels =
      LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana, entries);
    let (is_label_wrong, m) =
      List.fold(entries, ~init=(false, m), ~f=((is_wrong, m), entry) =>
        switch (entry) {
        | Grammar.Labeled(_, label, _) =>
          let marks =
            LabeledTupleStaticsHelpers.check_label(
              ~expected_labels,
              ~is_repeated=false,
              label,
            );
          (
            is_wrong || !List.is_empty(marks),
            set_marks_label(m, label, marks),
          );
        | Unlabeled(_) => (is_wrong, m)
        }
      );
    let info =
      is_label_wrong
        ? {
          ...info,
          constraint_: Coverage.Constraint.Hole(Some(info.constraint_)),
        }
        : prepend_pat_mark(
            info,
            ExpectationMismatch({
              ana,
              syn: entry.syn_ty,
              written_size: Some(List.length(entries)),
              is_undecided: false,
            }),
          );
    (info, elab, add_info(Pat.info_ids(upat), InfoPat(info), m));
  };

  let default_case = () =>
    switch (term) {
    | MultiHole(tms) =>
      let (co_ctxs, tms_elab, m) =
        multi(
          ~defining,
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ~probe_ids,
          m,
          tms,
        );
      /* Only the pattern children are elaborated; the others are written
         syntax, which an elaborated term does not carry. */
      let pats =
        List.filter(
          ~f=(any: Any.t) => Option.is_some(Any.is_pat(any)),
          tms_elab,
        );
      add(
        ~typ_co_ctx=CoCtx.union(co_ctxs),
        ~elab_term=Pat.hole(pats) |> rewrap,
        ~rule_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[IsMulti],
        ~ctx,
        ~constraint_=Coverage.Constraint.Hole(None),
        m,
      );
    /* Outside a definition this header cannot match a value. In a
       signature the enclosing declaration already marks the name. */
    | TypeParams(p, tp) =>
      let (p, p_elab, m) = go(~not_a_name, p, m);
      let (tp, m) =
        utpat_to_info_map(
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          tp,
          m,
        );
      add(
        ~typ_co_ctx=CoCtx.union([p.typ_co_ctx, tp.co_ctx]),
        /* Keep the invalid header intact. A hole containing just the
           head would print as that head, which can bind on its own. */
        ~elab_term=TypeParams(p_elab, tp.user_term) |> rewrap,
        ~probe_targets=p.probe_targets,
        ~rule_ty=Unknown(Internal) |> Typ.temp,
        ~marks=not_a_name ? [] : [IsMulti],
        ~ctx,
        ~constraint_=Coverage.Constraint.Hole(None),
        m,
      );
    | Invalid(token) =>
      leaf(
        ~rule_ty=SynTy.unknown_internal(),
        ~marks=[BadToken(token)],
        ~ctx,
        ~constraint_=Coverage.Constraint.Hole(None),
        m,
      )
    | EmptyHole =>
      leaf(
        ~rule_ty=unknown,
        ~marks=[],
        ~ctx,
        ~constraint_=Coverage.Constraint.Hole(None),
        m,
      )
    | Atom(c) =>
      let c =
        Operators.replace_literal(
          c,
          MatchedTyp.atom(ctx, ana),
          ctx.use_mode,
        ); // Replace literal if necessary due to `use`
      switch (c) {
      | Ok(Nat(nat)) =>
        leaf(
          ~elab_term=Atom(Nat(nat)) |> rewrap,
          ~rule_ty=Atom(Nat) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.BigInt(nat),
          m,
        )
      | Ok(Int(int)) =>
        leaf(
          ~elab_term=Atom(Int(int)) |> rewrap,
          ~rule_ty=Atom(Int) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.BigInt(int),
          m,
        )
      | Ok(SInt(int)) =>
        leaf(
          ~elab_term=Atom(SInt(int)) |> rewrap,
          ~rule_ty=Atom(SInt) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.SInt(int),
          m,
        )
      | Ok(Float(float)) =>
        leaf(
          ~elab_term=Atom(Float(float)) |> rewrap,
          ~rule_ty=Atom(Float) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.Float(float),
          m,
        )
      | Ok(Bool(bool)) =>
        leaf(
          ~elab_term=Atom(Bool(bool)) |> rewrap,
          ~rule_ty=Atom(Bool) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=
            bool ? Coverage.Constraint.true_ : Coverage.Constraint.false_,
          m,
        )
      | Ok(String(string)) =>
        leaf(
          ~elab_term=Atom(String(string)) |> rewrap,
          ~rule_ty=Atom(String) |> Typ.temp,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.String(string),
          m,
        )
      | Error(BadInt(str)) =>
        leaf(
          ~elab_term=Invalid(str) |> rewrap,
          ~rule_ty=Unknown(Internal) |> Typ.temp,
          ~marks=[BadToken(str)],
          ~ctx,
          ~constraint_=Coverage.Constraint.Hole(None),
          m,
        )
      };
    | ListLit(ps) =>
      let list_constraint =
          (cons: list(Coverage.Constraint.t)): Coverage.Constraint.t =>
        List.fold_right(
          ~f=(hd, tl) => Coverage.Constraint.cons(hd, tl),
          ~init=Coverage.Constraint.nil,
          cons,
        );
      let ids = List.map(~f=Pat.rep_id, ps);
      let mode = MatchedTyp.list_tolerant(ctx, ana);
      let analyze_at =
          (~only_type=only_type, ~cast_variables=cast_variables, mode) =>
        fold_patterns_with_modes(
          ~analyze=
            (~ctx, ~ana, p, m) =>
              go(~only_type, ~ctx, ~ana, ~cast_variables, p, m),
          ~ctx,
          ps,
          List.map(ps, ~f=_ => mode),
          m,
        );
      /* First pass: analyze each element with the initial mode, so sibling
         elements can contribute to the refined element type via meet. The
         constraints are its: a label that only a sibling says is not known to
         be the value's. */
      let (_, _, _, _, infos_first, _) as first =
        analyze_at(~only_type=true, mode);
      /* Second pass: re-analyze each element against the refined element
         type so that pattern-variable bindings in sibling positions (e.g.
         `x` in `[false, x]`) pick up the refined type in their context.
         See also: the `Let` case above, which performs a similar re-analysis
         after the def's type is known.
         The first pass is for the types alone, so it can stand in for this one
         only under only_type, if nothing was refined. Otherwise this one always
         runs: work up to the square of the depth of nested list patterns. */
      let refined_mode =
        refine_lists
          ? {
            let tys_first =
              List.map(infos_first, ~f=(info: Info.pat) =>
                fst(outside_part(~ctx, ~only_type, ~inner=info.ctx, info.ty))
              );
            Typ.meet_all(~empty=unknown, ctx, tys_first)
            |> Option.value(~default=mode);
          }
          : mode;
      let refines = !Typ.is_more_precise(ctx, mode, refined_mode);
      let (ctx', tys, cons, m, infos, ps_elabs) =
        if (refines) {
          analyze_at(~cast_variables=true, refined_mode);
        } else if (only_type) {
          first;
        } else {
          analyze_at(mode);
        };
      let constraints =
        !refines
          ? cons
          : List.map2_exn(infos, ps_elabs, ~f=(info, elab) =>
              constraint_of_elab(
                ~refined=refined_mode,
                ~known=mode,
                ~ctx,
                info,
                elab,
                m,
              )
            );
      let (_, used, m) =
        List.fold(
          infos,
          ~init=(ctx, [], m),
          ~f=((ctx_p, used, m), p: Info.pat) => {
            let (free, m) = in_pattern(ctx, ctx_p, p.typ_co_ctx, m);
            (p.ctx, [free, ...used], m);
          },
        );
      let typ_co_ctx = CoCtx.union(List.rev(used));
      let ctx = ctx';
      let probe_targets =
        SubexpProbeTargets.union_all(
          List.map(~f=Info.pat_probe_targets, infos),
        );
      let elem_meet = Typ.meet_all(~empty=unknown, ctx, tys);
      let syn_ty =
        List(
          meet_syn_types(
            ctx,
            ~settled=Option.value(elem_meet, ~default=unknown),
            List.map(~f=(info: Info.pat) => info.syn_ty, infos),
          ),
        )
        |> Typ.temp;
      switch (elem_meet) {
      | None =>
        let syn_no_meet = SynTy.meet_of(List, Unknown(Internal) |> Typ.temp);
        add(
          ~typ_co_ctx,
          ~elab_term=ListLit(ps_elabs) |> rewrap,
          ~rule_ty=syn_no_meet,
          ~syn_ty,
          ~marks=
            should_emit_nomeet_mark(ctx, ana, syn_no_meet)
              ? [NoMeet(List, Typ.add_source(ids, tys))] : [],
          ~ctx,
          ~probe_targets,
          ~constraint_=list_constraint(constraints),
          m,
        );
      | Some(ty) =>
        add(
          ~typ_co_ctx,
          ~elab_term=ListLit(ps_elabs) |> rewrap,
          ~rule_ty=List(ty) |> Typ.temp,
          ~syn_ty,
          ~marks=[],
          ~ctx,
          ~probe_targets,
          ~constraint_=list_constraint(constraints),
          m,
        )
      };
    | Cons(hd, tl) =>
      let inner_ty = MatchedTyp.list_tolerant(ctx, ana);
      let (hd_first, _, m_first) as first =
        go(~only_type=true, ~ctx, ~ana=inner_ty, hd, m);
      /* Like a list literal, take the meet before binding variables.
         The tail synthesizes the meet down the whole chain even with
         refinement off. Read it once at the outermost ::, so a chain
         of variables does not check every suffix again. */
      let refined_in_hd =
        if (!refine_lists) {
          inner_ty;
        } else if (Poly.equal(list_pass, RefinedTail)) {
          hd_first.ty;
        } else {
          let (tail, _, _) =
            go(
              ~only_type=true,
              ~list_pass=PreviewTail,
              ~ctx=hd_first.ctx,
              ~ana=List(hd_first.ty) |> Typ.temp,
              tl,
              m_first,
            );
          /* Move tail's synthesized type into hd_first.ctx so tail bindings
             cannot escape into hd, while head-bound modules remain in scope
             for list alias expansion and conflict checking. */
          let tail_ty =
            fst(
              outside_part(
                ~ctx=hd_first.ctx,
                ~only_type,
                ~inner=tail.ctx,
                tail.syn_ty,
              ),
            );
          fixed_typ(
            hd_first.ctx,
            hd_first.ty,
            MatchedTyp.list_tolerant(hd_first.ctx, tail_ty),
          );
        };
      /* Pass 2 analyzes hd in ctx before hd's own bindings are in scope,
         so resolve or erase paths rooted in hd before refining hd. */
      let refined_hd =
        refine_lists
          ? fst(
              outside_part(
                ~ctx,
                ~only_type,
                ~inner=hd_first.ctx,
                refined_in_hd,
              ),
            )
          : inner_ty;
      let refines_hd = !Typ.is_more_precise(ctx, inner_ty, refined_hd);
      let refined_inner = refines_hd ? refined_hd : inner_ty;
      /* Second pass: re-analyze with the refined element type so that
         pattern-variable bindings (e.g. `x` in `0 :: x` giving `x : [Int]`)
         pick up the refined type in their context. Mirrors the re-analysis
         performed for `Let` patterns once the def's type is known. As in a
         list literal, the first pass can stand in for it only under only_type,
         and both head and tail take `inner_ty` itself if nothing was
         refined. */
      let cast_variables = cast_variables || refines_hd;
      let (hd, hd_elab, m) =
        only_type && !refines_hd
          ? first : go(~ctx, ~ana=refined_inner, ~cast_variables, hd, m);
      let refines_tl = !Typ.is_more_precise(hd.ctx, inner_ty, refined_in_hd);
      let refined_tail =
        List(refines_tl ? refined_in_hd : inner_ty) |> Typ.fresh;
      /* What is matched need not be known to be a list; its rest is one. */
      let is_list = Option.is_some(MatchedTyp.list_strict(ctx, ana));
      let (tl, tl_elab, m) =
        go(
          ~ctx=hd.ctx,
          ~list_pass=tail_pass,
          ~ana=refined_tail,
          ~cast_variables=cast_variables || refines_tl || !is_list,
          tl,
          m,
        );
      let constraint_of =
          (~refines, ~ctx, info: Info.pat, elab, ~refined, ~known) =>
        refines
          ? constraint_of_elab(~refined, ~known, ~ctx, info, elab, m)
          : info.constraint_;
      let (free, m) = in_pattern(ctx, hd.ctx, tl.typ_co_ctx, m);
      let tl_syn =
        fst(outside_part(~ctx=hd.ctx, ~only_type, ~inner=tl.ctx, tl.syn_ty));
      let elem_syn =
        meet_syn_types(
          hd.ctx,
          ~settled=hd.ty,
          [hd.syn_ty, MatchedTyp.list_tolerant(hd.ctx, tl_syn)],
        );
      add(
        ~typ_co_ctx=CoCtx.union([hd.typ_co_ctx, free]),
        ~elab_term=Cons(hd_elab, tl_elab) |> rewrap,
        ~rule_ty=List(hd.ty) |> Typ.temp,
        ~syn_ty=
          List(fst(outside_part(~ctx, ~only_type, ~inner=hd.ctx, elem_syn)))
          |> Typ.temp,
        ~marks=[],
        ~ctx=tl.ctx,
        ~probe_targets=
          SubexpProbeTargets.union_all([hd.probe_targets, tl.probe_targets]),
        ~constraint_=
          Coverage.Constraint.cons(
            constraint_of(
              ~refines=refines_hd,
              ~ctx,
              hd,
              hd_elab,
              ~refined=refined_inner,
              ~known=inner_ty,
            ),
            constraint_of(
              ~refines=refines_tl,
              ~ctx=hd.ctx,
              tl,
              tl_elab,
              ~refined=refined_tail,
              ~known=List(inner_ty) |> Typ.temp,
            ),
          ),
        m,
      );
    | Wild =>
      leaf(
        ~rule_ty=unknown,
        ~marks=[],
        ~ctx,
        ~constraint_=Coverage.Constraint.Truth,
        m,
      )
    | Var(name) =>
      /* NOTE: The self type assigned to pattern variables (Unknown)
         may be SynSwitch, but SynSwitch is never added to the context;
         Unknown(Internal) is used in this case */
      let ctx_typ = fixed_typ(ctx, ana, Unknown(Internal) |> Typ.temp);
      let (ctx_typ, cast_variables, marks) =
        switch (List.Assoc.find(at_binder, name, ~equal=String.equal)) {
        | None => (ctx_typ, cast_variables, [])
        | Some(expected) =>
          let met = Typ.meet(ctx, expected, ctx_typ);
          /* A name that already has an annotation keeps the type
             it gives. On a mismatch leave the actual type on the
             pattern. Only the following items see it as unknown. */
          let ty =
            under_ascription ? ctx_typ : Option.value(met, ~default=ctx_typ);
          let mark = expectation_mismatch_mark(~met, expected, ctx_typ);
          (
            ty,
            cast_variables || !Typ.equal_up_to_aliases(ctx, ty, ctx_typ),
            Option.to_list(mark),
          );
        };
      let (ctx_bound, bound) =
        Typ.bind_local(
          ctx,
          ~name,
          ~binder=upat,
          ~path_only=false,
          ~typ=ctx_typ,
        );
      let ctx_bound = ModuleNames.at_binder(modules, bound, ctx_bound);

      leaf(
        ~elab_term=
          cast_variables && !Typ.written_unknown(ctx_typ)
            ? ascribe_pat(ctx, upat, ctx_typ) : upat,
        ~rule_ty=unknown,
        ~marks=
          List.mem(duplicate_bindings, name, ~equal=String.equal)
            ? [Mark.DuplicateVar(name, unknown), ...marks] : marks,
        ~ctx=ctx_bound,
        ~constraint_=Coverage.Constraint.Truth,
        m,
      );

    | Tuple(ps) =>
      /* Entry types, coverage and matching follow the value's order.
         Scope follows the written pattern, even when labels rearrange it. */
      let taken =
        TupleEntry.take_repeated_labels(ps)
        |> List.mapi(~f=(i, entry) =>
             TupleEntry.map(((label, p)) => (i, label, p), entry)
           );
      let expected_labels =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana, taken);
      let expected_as_written =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana, ps);
      let original_labels = List.map(~f=TupleEntry.known_label_name, taken);
      /* As for expressions */
      let labels_known = !List.exists(ps, ~f=TupleEntry.label_unknown);
      let (inferred_ps, modes, fits_without_unexpected) =
        LabeledTupleStaticsHelpers.match_entries(
          ctx,
          ~expected_labels,
          ana,
          taken,
        );
      let new_labels =
        List.map(inferred_ps, ~f=((inferred, p)) =>
          Option.first_some(TupleEntry.known_label_name(p), inferred)
        );
      /* Both orders are permutations, including unnamed entries
         and those whose labels repeat. */
      let by_index = xs => {
        let ordered = Array.of_list(xs);
        List.iter(xs, ~f=((i, _) as x) => ordered[i] = x);
        Array.to_list(ordered) |> List.map(~f=snd);
      };
      let written =
        List.zip_exn(inferred_ps, modes)
        |> List.mapi(~f=(matched, ((inferred, entry), mode)) => {
             let (i, _, _) = TupleEntry.value(entry);
             (i, (matched, inferred, entry, mode));
           })
        |> by_index;
      let ctx_tuple = ctx;
      let ((ctx, m), checked) =
        List.fold_map(
          written,
          ~init=(ctx, m),
          ~f=((ctx, m), (matched, inferred_label, entry, ana)) => {
            let (_, taken_label, value) = TupleEntry.value(entry);
            let (info, value_elab, m) =
              go(~ctx, ~ana=TupleEntry.value(ana), value, m);
            let (info, m) =
              LabeledTupleStaticsHelpers.apply_inferred_label_pat(
                ~inferred_label,
                info,
                m,
              );
            let entry_label_to_info_map =
              entry_label_to_info_map(
                ~defining,
                ~only_type,
                ~ctx,
                ~ancestors=ancestors_inclusive,
                ~probe_ids,
              );
            let m =
              switch (taken_label) {
              | Some((_, l)) =>
                /* Only a type that the program asks this pattern to have
                   expects other labels. That of the value lacks this one as the
                   pattern did not give it, and a pattern beside this one asks
                   nothing of it. */
                let expected_labels =
                  is_of_value || cast_variables ? None : expected_as_written;
                let (_, _, m) =
                  entry_label_to_info_map(
                    ~expected_labels,
                    ~is_repeated=true,
                    l,
                    m,
                  );
                m;
              | None => m
              };
            let (label_ty, elab, label_co_ctx, m) =
              switch (entry) {
              | Unlabeled(_) =>
                switch (inferred_label) {
                | Some(name) => (
                    Some(Label.temp(Label(name))),
                    labels_known
                      ? TupleEntry.labeled(name, value_elab)
                      : Unlabeled(value_elab),
                    CoCtx.empty,
                    m,
                  )
                | None => (None, Unlabeled(value_elab), CoCtx.empty, m)
                }
              | Labeled(eq, l, _) =>
                let (label_co_ctx, l_elab, m) =
                  entry_label_to_info_map(
                    ~expected_labels,
                    ~is_repeated=false,
                    l,
                    m,
                  );
                let elab: TupleEntry.t(Pat.t) =
                  Labeled(eq, l_elab, value_elab);
                (Some(Label.for_type(l)), elab, label_co_ctx, m);
              };
            let entry_tys: (TupleEntry.t(Typ.t), TupleEntry.t(Typ.t)) =
              switch (label_ty) {
              | Some(l) => (
                  Labeled(IdTagged.IdTag.temp(), l, info.ty),
                  Labeled(IdTagged.IdTag.temp(), l, info.syn_ty),
                )
              | None => (Unlabeled(info.ty), Unlabeled(info.syn_ty))
              };
            /* While it is not known whether the entry's label is the value's,
               it may not match at all, as a hole may not. */
            let may_miss =
              switch (
                TupleEntry.line_up(
                  TupleEntry.term_claim(entry),
                  Typ.value_label_claim(ana),
                )
              ) {
              | Agree(_) => false
              | Differ
              | NotKnownYet(_) => true
              };
            let constraint_ =
              may_miss
                ? Coverage.Constraint.Hole(Some(info.constraint_))
                : info.constraint_;
            let (free, m) =
              in_pattern(
                ctx_tuple,
                ctx,
                CoCtx.union([label_co_ctx, info.typ_co_ctx]),
                m,
              );
            (
              (info.ctx, m),
              (matched, (entry_tys, constraint_, info, elab, free)),
            );
          },
        );
      let (tys, cons, info_pats, ps_elabs, typ_co_ctxs) =
        List.fold_right(
          by_index(checked),
          ~init=([], [], [], [], []),
          ~f=((ty, c, info, p, free), (tys, cons, infos, ps, co_ctxs)) =>
          (
            [ty, ...tys],
            [c, ...cons],
            [info, ...infos],
            [p, ...ps],
            [free, ...co_ctxs],
          )
        );
      add(
        ~typ_co_ctx=CoCtx.union(typ_co_ctxs),
        ~rule_ty=Prod(List.map(~f=fst, tys)) |> Typ.temp,
        ~syn_ty=Prod(List.map(~f=snd, tys)) |> Typ.temp,
        /* The errors on its labels may already say why it does not fit. */
        ~mark_mismatch=
          !fits_without_unexpected
          && !
               LabeledTupleStaticsHelpers.repeats_explain_misfit(
                 ctx,
                 ~ana,
                 ~written=List.length(ps),
                 ~distinct=LabeledTupleStaticsHelpers.count_distinct(ps),
               ),
        ~written_size=List.length(ps),
        ~ctx,
        ~constraint_=Coverage.Constraint.Tuple(cons),
        ~probe_targets=
          SubexpProbeTargets.union_all(
            List.map(~f=Info.pat_probe_targets, info_pats),
          ),
        ~label_inference=
          Some(
            LabeledTupleHelpers.derive_label_inference_info(
              ~matched=
                List.map(
                  inferred_ps,
                  ~f=((_, entry)) => {
                    let (_, _, p) = TupleEntry.value(entry);
                    Pat.rep_id(p);
                  },
                ),
              original_labels,
              new_labels,
            ),
          ),
        ~elab_term=Tuple(ps_elabs) |> rewrap,
        m,
      );
    | LabelLit(name) =>
      leaf(
        ~rule_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[UnexpectedLabelSort(name)],
        ~ctx,
        ~constraint_=Coverage.Constraint.Truth,
        m,
      )
    | Parens(p) =>
      let (p, p_elab, m) =
        go(~ctx, ~ana, ~ap_head, ~not_a_name, ~list_pass, p, m);
      add(
        ~typ_co_ctx=p.typ_co_ctx,
        ~elab_term=Parens(p_elab) |> rewrap,
        ~rule_ty=p.ty,
        ~mark_mismatch=false,
        ~syn_ty=p.syn_ty,
        ~marks=[],
        ~ctx=p.ctx,
        ~probe_targets=p.probe_targets,
        ~constraint_=p.constraint_,
        m,
      );
    | Projector(data, p) =>
      let (p, p_elab, m) =
        go(~ctx, ~ana, ~ap_head, ~not_a_name, ~list_pass, p, m);
      add(
        ~typ_co_ctx=p.typ_co_ctx,
        ~elab_term=Projector(data, p_elab) |> rewrap,
        ~rule_ty=p.ty,
        ~mark_mismatch=false,
        ~syn_ty=p.syn_ty,
        ~marks=[],
        ~ctx=p.ctx,
        ~probe_targets=p.probe_targets,
        ~constraint_=p.constraint_,
        m,
      );
    | Constructor(ctr, ty) => constructor(ctr, ty, m)
    | Qualified(path, label) =>
      let (owner, _, m) =
        uexp_to_info_map(
          ~defining,
          ~only_type,
          ~ctx,
          ~ap_head=BeforeDot,
          ~ancestors=ancestors_inclusive,
          ~probe_ids,
          path,
          m,
        );
      let owner_sig = Typ.head_sig(ctx, owner.elab_syn_ty);
      let (labels, labels_to_apply, selected) =
        switch (owner_sig) {
        | Some(s) =>
          let exported = ConstructorStaticsHelpers.exports(ctx, s);
          let selected =
            Option.map(Label.name(label), ~f=name =>
              (
                name,
                exported.select(
                  ~self=?Path.here(ctx, owner.known),
                  ~before_dot=false,
                  name,
                ),
              )
            );
          (exported.constructors, exported.with_payload, selected);
        | None => ([], [], None)
        };
      let marks =
        switch (selected) {
        | Some((_, Variant(_))) => []
        | Some((_, NeedsPath)) => [Mark.TypWantPath]
        | Some((_, Field(_))) => [Mark.ExpectedConstructor]
        /* A hole in the signature could be the type that has it. */
        | Some((_, Missing))
            when
              Option.exists(owner_sig, ~f=s => Sig.holes(Sig.items(s)).types) =>
          []
        | Some((name, Missing)) => [
            Mark.ModuleMemberNotFound({
              name,
              members: labels,
            }),
          ]
        | None
            when
              Option.is_some(Label.name(label))
              && !Typ.is_unknown(ctx, owner.elab_syn_ty) => [
            Mark.ExpectedConstructor,
          ]
        | None => []
        };
      let (labels_ctx, _, m) =
        label_to_info_map(
          ~defining,
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ~probe_ids,
          ~cls=Exp(ModuleMember),
          ~marks,
          ~dot_labels=Lazy.from_val(labels),
          ~labels_to_apply=Lazy.from_val(labels_to_apply),
          label,
          m,
        );
      let typ_co_ctx = CoCtx.union([owner.co_ctx, labels_ctx]);
      switch (selected) {
      | Some((name, Variant(q))) =>
        constructor(~qualified=q, ~typ_co_ctx, name, None, m)
      | _ =>
        add(
          ~elab_term=EmptyHole |> rewrap,
          ~rule_ty=syn,
          ~typ_co_ctx,
          ~constraint_=Coverage.Constraint.Hole(None),
          m,
        )
      };
    | Ap(fn, arg) =>
      let ctr = Pat.ctr_name(fn);
      let (fn_ana, lookup) =
        switch (ctr) {
        | Some(name) =>
          /* The elaborated head already has its payload type. Looking the
             constructor up again can select a different declaration, e.g.
             the public sum in place of a disputed implementation's. */
          switch (Pat.strip_wrappers(fn).term) {
          | Constructor(_, Some(Some(_))) => (any_fn, any_fn)
          /* The path says which sum and payload. The scrutinee may
             supply arguments, even if its own constructor is disputed. */
          | Qualified(_) => (any_fn, ana)
          | _ => constructor_head(ctx, ana, name)
          }
        | None when not_a_name => (ana, ana)
        | None =>
          let ty = Arrow(syn, ana) |> Typ.temp;
          (ty, ty);
        };
      /* The head binds nothing, so a variable there repeats none and is not
         unused. */
      let (fn', fn_elab, m) =
        go(
          ~ctx,
          ~duplicate_bindings=[],
          ~warn_unused=false,
          ~ana=fn_ana,
          ~ap_head=Direct(lookup),
          ~not_a_name,
          fn,
          m,
        );
      let m = {
        switch (ctr) {
        | Some(_) => m
        | None when not_a_name => m
        | None =>
          let info = prepend_pat_mark(fn', Mark.ExpectedConstructor);
          add_info(Pat.info_ids(fn), InfoPat(info), m);
        };
      };
      let (ty_in, ty_out) = MatchedTyp.arrow_tolerant(ctx, fn'.ty);
      let (_, syn_out) = MatchedTyp.arrow_tolerant(ctx, fn'.syn_ty);
      /* Where ana does not say what the constructor holds, the value matched
         need not hold what is said of it here. */
      let cast_variables =
        cast_variables
        || Option.bind(
             ctr,
             ~f=ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana),
           )
        |> Option.is_none;
      let (arg, arg_elab, m) =
        go(~ctx, ~ana=ty_in, ~cast_variables, ~from_call=false, arg, m);
      /* Parentheses and projectors pass through the head's coverage hole,
         even though the mark belongs only to the constructor inside. */
      let constraint_ =
        switch (ctr, fn'.constraint_) {
        | (Some(ctr), Coverage.Constraint.Ap(_)) =>
          Coverage.Constraint.Ap(ctr, Some(arg.constraint_))
        | (Some(ctr), Hole(_)) =>
          Hole(Some(Ap(ctr, Some(arg.constraint_))))
        | (
            Some(_),
            Truth | BigInt(_) | SInt(_) | Float(_) | String(_) | Tuple(_),
          )
        | (
            None,
            Truth | Hole(_) | BigInt(_) | SInt(_) | Float(_) | String(_) |
            Ap(_) |
            Tuple(_),
          ) =>
          Hole(None)
        };
      add(
        ~typ_co_ctx=CoCtx.union([fn'.typ_co_ctx, arg.typ_co_ctx]),
        ~elab_term=Ap(fn_elab, arg_elab) |> rewrap,
        ~rule_ty=ty_out,
        ~syn_ty=syn_out,
        ~marks=[],
        ~ctx=arg.ctx,
        ~probe_targets=
          SubexpProbeTargets.union_all([
            fn'.probe_targets,
            arg.probe_targets,
          ]),
        ~constraint_,
        m,
      );
    | Asc(p, ann) =>
      let (ann_info, ann_ty, m) =
        utyp_to_ty_and_info_map(
          ~seen?,
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ann,
          m,
        );
      /* An ascription supplies the entire synthesized type in the
         surrounding scope. The binding pass starts a fresh chain below
         it, so a preview continuing there would repeat every suffix. */
      if (Poly.equal(list_pass, PreviewTail)) {
        add(
          ~typ_co_ctx=ann_info.co_ctx,
          ~rule_ty=ann_ty,
          ~marks=[],
          ~ctx,
          ~constraint_=Coverage.Constraint.Truth,
          m,
        );
      } else {
        /* What is below an ascription is checked at the type written there,
           whatever the siblings say. So the pass that made this elaboration
           has found what it covers. */
        let checked =
          switch (list_pass) {
          | Unrefined(made_by) =>
            switch (Map.lookup_pat(Pat.rep_id(p), made_by)) {
            | Some(info) when phys_equal(info.elab_term, p) => Some(info)
            | Some(_)
            | None => None
            }
          | Refine
          | PreviewTail
          | RefinedTail => None
          };
        let (p, p_elab, m) =
          switch (checked) {
          | Some(info) => (info, p, m)
          | None =>
            go(
              ~ctx,
              ~under_ascription=true,
              ~is_of_value=false,
              ~from_call=false,
              /* The value is cast here. */
              ~cast_variables=false,
              ~not_a_name,
              ~ana=not_a_name ? ana : ann_ty,
              p,
              m,
            )
          };
        /* As for an ascribed expression: the mark goes on the part of the
           written type that does not fit what is expected. */
        let misfit = !Typ.is_consistent(ctx, ana, ann_ty);
        let (marked_in_type, m) =
          misfit
            ? MisfitAscription.mark(ctx, ~ann=ann_info.user_term, ~ana, m)
            : (false, m);
        add(
          ~typ_co_ctx=CoCtx.union([ann_info.co_ctx, p.typ_co_ctx]),
          ~elab_term={
            let p = Asc(p_elab, embedded_typ(ctx, ann_ty)) |> rewrap;
            from_call || not_a_name
              ? p : guard_pattern(ctx, ~ana=ann_ty, p, ana);
          },
          ~rule_ty=ann_ty,
          ~marks=[],
          ~mark_mismatch=!marked_in_type,
          ~ctx=p.ctx,
          ~probe_targets=p.probe_targets,
          ~constraint_=p.constraint_,
          m,
        );
      };
    };

  /* Lifting a pattern is a source rule. It has already put the tuple
     around the pattern by the time we check a step. Repeating it can
     change what a variable binds. For example, the member a of
     { let a = (a=1) } still binds the tuple after the ids change. */
  if (under_ascription || Option.is_none(ctx.use_mode)) {
    default_case();
  } else {
    switch (LabeledTupleStaticsHelpers.sole_labeled_field(ctx, ana)) {
    | Some((ana_entry, l1, ana_ty)) =>
      switch (LabeledTupleStaticsHelpers.labeled_pattern(upat)) {
      | Some(entries) =>
        switch (
          LabeledTupleStaticsHelpers.labels_missing_around(ctx, ana, entries)
        ) {
        | Some(([l, ...inner_labels], inner_ty)) =>
          refused_pattern(entries, inner_ty, l, ~inner_labels, m)
        | Some(([], _))
        | None => default_case()
        }
      | None when LabeledTupleStaticsHelpers.is_constructed_pat(upat) =>
        lift_into_singleton(l1, ana_ty, m) |> snd
      | None =>
        // We can flatten this by pulling it up on the case match but since OCaml is strict it'll be evaluated.
        // So for performance reasons we'll just do it here.
        let (e, _, _) = go(~only_type=true, ~ana=syn, ~ctx, upat, Map.empty);

        switch (Typ.tuple_type(ctx, e.ty)) {
        | Entries([entry])
            when
              Typ.may_line_up(ana_entry, entry)
              || LabeledTupleStaticsHelpers.mislabels_sole_field(
                   ctx,
                   ~field=ana_ty,
                   entry,
                 ) =>
          default_case()
        | MayBeTuple =>
          switch (Pat.strip_wrappers(upat).term) {
          /* A parameter that is called as the label takes what the entry holds:
             an argument is lifted into it, too. */
          | Var(name) when is_param && String.equal(name, l1) =>
            lift_into_singleton(l1, ana_ty, m) |> snd
          | _ => default_case()
          }
        | Entries(_)
        | NoTuple => lift_into_singleton(l1, ana_ty, m) |> snd
        };
      }
    | None => default_case()
    };
  };
}
/* Coverage of the values of a type, normalized, by patterns that were analyzed at
   it. A case is missing if one is where each `?` in the type is what the patterns
   say of it (CoverageTyp), at which they are analyzed again for their labels. An
   arm is redundant only if it is so at the type itself: at `?` a value can be of
   another type than the patterns say, and then a later arm runs.

   Where the patterns contradict each other, the example is the first that there is
   at what one of them says. The others match nothing there, and are read as at the
   `?` that is left. */
and check_coverage =
    (~ctx, ty: Typ.t, pats: list(Info.pat)): Coverage.CheckMatrix.t => {
  let elabs = List.map(pats, ~f=(p: Info.pat) => p.elab_term);
  /* What a pattern covers when it is read at [at], given what it did [before].
     Only one with a hole is read again: the hole can be a label that [at] knows.
     Any other covers the same, and gets no hole, which would cover everything. */
  let read_again = (at, p: Info.pat, before) =>
    if (Coverage.Constraint.may_miss(before)) {
      let (p, _, _) =
        upat_to_info_map(
          ~only_type=true,
          ~is_synswitch=false,
          ~ctx,
          ~co_ctx=CoCtx.empty,
          ~ancestors=[],
          ~ana=at,
          ~is_of_value=true,
          p.user_term,
          Map.empty,
        );
      p.constraint_;
    } else {
      before;
    };
  let known = CoverageTyp.of_patterns(ctx, ty, elabs);
  let is_told = !Typ.fast_equal(known, ty);
  let constraints = List.map(pats, ~f=Info.pat_constraint);
  let at_ty = Coverage.check(~ctx, constraints, ty);
  let constraints =
    is_told
      ? List.map2_exn(pats, constraints, ~f=read_again(known)) : constraints;
  let at_known = is_told ? Coverage.check(~ctx, constraints, known) : at_ty;
  let example_at = ((arm_ty, fits)) => {
    let constraints =
      List.map3_exn(pats, constraints, fits, ~f=(p, before, fits) =>
        fits ? read_again(arm_ty, p, before) : before
      );
    switch (
      Coverage.check(~ctx, ~concrete=true, constraints, arm_ty).exhaustiveness
    ) {
    | Exhaustive => None
    | Inexhaustive(_) as missing => Some(missing)
    };
  };
  {
    exhaustiveness:
      switch (at_known.exhaustiveness) {
      | Exhaustive => Exhaustive
      | Inexhaustive(_) as missing =>
        CoverageTyp.at_each_arm(ctx, known, elabs)
        |> Sequence.find_map(~f=example_at)
        |> Option.value(~default=missing)
      },
    redundant_rows: at_ty.redundant_rows,
  };
}
/* Info for a type written where ctx is in scope. Its names are first
   resolved to the bindings they refer to (resolve_written), so the info
   and every type statics takes from it name bindings, not text. */
and utyp_to_info_map =
    (
      ~only_type,
      ~ctx,
      ~expects=TypExpectation.TypeExpected,
      ~seen=?,
      ~ancestors,
      utyp: Typ.t,
      m: Map.t,
    )
    : (Info.typ, Map.t) =>
  resolved_utyp_to_info_map(
    ~seen?,
    ~only_type,
    ~ctx,
    ~expects,
    ~ancestors,
    ImplicitQuantification.resolve_written(ctx, utyp),
    m,
  )
/* utyp_to_info_map, and the type the written type stands for, as a type
   statics checks against (TypeDecl.read): well kinded, its signatures closed
   (Info.typ's [ty]), without the rest of normalization, and each name ctx
   does not bind unknown, so a binding in scope where the type is used cannot
   capture it. The type that elaboration puts in the term is this one too
   (embedded_typ). */
and utyp_to_ty_and_info_map =
    (~seen=?, ~only_type, ~ctx, ~ancestors, utyp: Typ.t, m: Map.t)
    : (Info.typ, Typ.t, Map.t) => {
  let (info, m) =
    utyp_to_info_map(~seen?, ~only_type, ~ctx, ~ancestors, utyp, m);
  /* A fold is how the editor shows the written type, so the type checked
     against, and shown in messages, is the one it hides (#2177) */
  let ty =
    info.ty
    |> Typ.forget_projectors
    |> Kinding.erase_kind_errors(~known=Map.kind_of(m), ctx)
    |> Typ.unbound_to_unknown(ctx);
  (info, ty, m);
}
and mark_own_entries = (m, def, operands) =>
  List.fold(
    operands,
    ~init=m,
    ~f=(m, written) => {
      /* An operand that nobody wrote has no place of its own. */
      let site =
        List.find_map(written @ [def], ~f=t =>
          Map.lookup_typ(Typ.rep_id(t), m)
        );
      switch (site) {
      | Some({ marks: [], user_term, _ }) =>
        append_mark_typ(m, user_term, [TypWantProduct(user_term)])
        |> Option.value(~default=m)
      | Some(_)
      | None => m
      };
    },
  )
/* Info for a type resolve_vars has already resolved: ctx binds each name
   it refers to as resolve_vars resolved it, and its binders, named apart
   there, bind as they are named.

   One type object can be in many places of a type (TypWalk), as in the type of a
   sampled value, and its info is found once. [m] has one entry for it in any case,
   by its ids. What the info says of the type, its kind, its marks and message and
   so on, depends on the type, on what is expected, and on what ctx says of
   the names in it, and is the same at each place where those are. Two fields are
   of the first of the places instead: the ancestors, and the names in ctx that the
   type does not have. Those are for the cursor and the editor, which ask about a
   program, where each place is an object of its own.

   [seen] is given for a type in an item of a closed signature: what was found
   around the signature, in the scope of its items. With a table of its own, each
   signature would go again through all the signatures in it. */
and resolved_utyp_to_info_map =
    (
      ~seen=new_typ_infos(),
      ~only_type,
      ~ctx,
      ~expects,
      ~ancestors,
      utyp: Typ.t,
      m: Map.t,
    ) => {
  let (info, m) =
    record_type(~only_type, ~ctx, ~expects, ~ancestors, ~seen, utyp, m);
  (info, Written.publish(seen.pending, m));
}
and record_type =
    (
      ~only_type,
      ~ctx,
      ~expects=TypExpectation.TypeExpected,
      ~seen: typ_infos,
      ~ancestors,
      utyp: Typ.t,
      m: Map.t,
    )
    : (Info.typ, Map.t) => {
  let find =
    resolved_utyp_to_info_map_once(
      ~only_type,
      ~ctx,
      ~expects,
      ~seen,
      ~ancestors,
      utyp,
    );
  switch (expects) {
  | TypeExpected
  | AnyKindExpected when TypWalk.is_long(seen.infos) =>
    Written.start(seen.pending);
    let table = TypWalk.table_for([utyp], seen.infos);
    let place = TypExpectation.equal(expects, TypeExpected);
    let found = Option.value(ObjectTable.find(table, utyp), ~default=[]);
    switch (List.Assoc.find(found, place, ~equal=Bool.equal)) {
    | Some(info) => (info, m)
    | None =>
      let (info, m) = find(m);
      ObjectTable.set(table, utyp, [(place, info), ...found]);
      (info, m);
    };
  | TypeExpected
  | AnyKindExpected
  | ProductExpected
  | EntryExpected
  | ProjectionExpected
  | ConstructorExpected(_)
  | VariantExpected(_) => find(m)
  };
}
and resolved_utyp_to_info_map_once =
    (
      ~only_type,
      ~ctx,
      ~expects,
      ~seen: typ_infos,
      ~ancestors,
      utyp: Typ.t,
      m: Map.t,
    )
    : (Info.typ, Map.t) => {
  open TypExpectation;
  let pending = seen.pending;
  let add_info = Written.put(pending);
  let publish = Written.publish(pending);
  let known = m => Map.kind_found(Written.lookup_typ(pending, m));
  incr(TypWalk.work);
  /* When called with `AnyKindExpected`, skip the strict-Type check —
     the surrounding context (an alias body) is happy with any kind. */
  let kind_marks_for_expected_type =
      (~expects: TypExpectation.t, actual: TypKind.t): list(Mark.t) => {
    switch (expects) {
    | AnyKindExpected => []
    | TypeExpected
    | ProductExpected
    | EntryExpected
    | ProjectionExpected
    | ConstructorExpected(_)
    | VariantExpected(_) =>
      TypKind.consistent(actual, TypKind.Type)
        ? []
        : [
          Mark.TypKindMismatch({
            expected: TypKind.Type,
            actual,
          }),
        ]
    };
  };
  /* Only a well-kinded type is reduced (Kinding.erase_kind_errors). */
  let judged = (m, ty) =>
    Kinding.erase_kind_errors(~known=known(m), ctx, ty);
  let shape = (m, ty) => product(seen, ctx, judged(m, ty)).head;
  /* The receiver is a value only at a single dot. A type
     member can itself be the receiver of a type projection. */
  let step = Typ.selection(utyp);
  let from_module = Option.is_some(step);
  let path = from_module || TypExpectation.equal(expects, ProjectionExpected);
  let carrier = (m, ty) => product(~path, seen, ctx, judged(m, ty));
  /* Preserve siblings in the displayed signature. Read the members
     on their own only when a projection asks for one. */
  let path_sig = (m, ty) =>
    switch (Typ.written_term(carrier(m, ty).head)) {
    | Sig(s) => Some(s)
    | _ => None
    };
  /* The kind of this type, from those recorded in [m] of its parts. */
  let kind = (m, ty) => Kinding.kind_of_typ(~known=known(m), ctx, ty);
  let ids = Typ.info_ids(utyp);
  let (term, rewrap) = Typ.unwrap_written(utyp);
  let path_is_module =
    Option.equal(Grammar.equal_selection, step, Some(ModuleStep));
  let path_member: TypExpectation.module_member =
    path_is_module ? SubModule : TypeMember;
  /* On the way to R..B..U the enclosing signature can still bind other members
     of B. Only a final selection must stand alone. */
  let hidden_by = (m, ty) =>
    Typ.hidden_by(
      ~through=TypExpectation.equal(expects, EntryExpected),
      ctx,
      judged(m, ty),
    );
  /* What the signature of [ty] has by a name, read through [ty] if that is a path to
     a module. Each dot asks for its own name, and not for all that is there. */
  let member_of = (ty, s) =>
    Typ.sig_member(~ctx, ~self=?Option.some_if(from_module, ty), s);
  let is_submodule = (~or_unknown, member) =>
    switch (Sig.definition(member)) {
    | Some(ty) =>
      switch (Typ.view(ctx, ty)) {
      | Sig(_) => true
      | Unknown(_) => or_unknown
      /* No other type has members. */
      | _ => false
      }
    | None => false
    };
  /* Whether a path through [ty] can go on by [name], and all names it can go on by. */
  let is_offered = (m, ty, s) => {
    let own = Sig.members(Sig.items(s));
    let member = member_of(ty, s);
    let hidden = hidden_by(m, ty);
    name =>
      switch (step) {
      | Some(ModuleStep) =>
        is_submodule(~or_unknown=true, member(ValueRoot(name)))
      | Some(TypeStep) => Sig.has_type(own, name)
      | None =>
        (
          Sig.has_type(own, name)
          || is_submodule(~or_unknown=false, member(ValueRoot(name)))
        )
        && Option.is_none(hidden(name))
      };
  };
  let path_members = (m, ty, s): list(Var.t) => {
    let own = Sig.members(Sig.items(s));
    let types = Sig.type_names(own);
    let values =
      List.filter(Sig.value_names(own), ~f=name => !Sig.has_type(own, name));
    (
      switch (step) {
      | Some(ModuleStep) => Sig.value_names(own)
      | Some(TypeStep) => types
      | None => types @ values
      }
    )
    |> List.filter(~f=is_offered(m, ty, s));
  };
  /* On the closed type the node denotes, so that a signature literal in a
     path is read closed. */
  let status_for_node =
      (
        ~expects=expects,
        ~typ_kind: TypKind.t,
        ~ap_kinds: option((TypKind.t, list(option(TypKind.t))))=?,
        ty: Typ.t,
        m: Map.t,
      )
      : (list(Mark.t), option(Message.ok_typ)) => {
    let ok = (o: Message.ok_typ): (list(Mark.t), option(Message.ok_typ)) => {
      ([], Some(o));
    };
    let err = (m: Mark.t): (list(Mark.t), option(Message.ok_typ)) => {
      ([m], None);
    };
    let ok_of_kind = o =>
      switch (kind_marks_for_expected_type(~expects, typ_kind)) {
      | [] => ok(o)
      | [mark, ..._] => err(mark)
      };
    /* Report an application by its result kind, even if the callee's
       kind is unknown. Deferring a slot can produce an arrow. */
    let by_kind = () =>
      switch (kind_marks_for_expected_type(~expects, typ_kind)) {
      | [] =>
        switch (typ_kind) {
        | Arrow(_) => ok(Message.TypeFunction(utyp, typ_kind))
        | Type
        | Unknown => ok(Message.Type(utyp))
        }
      | [mark, ..._] => err(mark)
      };
    switch (expects, Typ.written_term(ty)) {
    | (_, Unknown(Hole(Invalid(token)))) => err(BadToken(token))
    | (ProjectionExpected, Var(name)) =>
      switch (Ctx.lookup_var_named(ctx, name)) {
      | None => err(TypFreeTypeVariable(TyVar.written(name)))
      | Some({ typ, _ }) =>
        switch (path_sig(m, ty)) {
        | Some(s) =>
          ok(
            Message.ModulePath({
              path: ty,
              signature: Sig(s) |> Typ.temp,
            }),
          )
        | None when Typ.is_unknown(ctx, typ) =>
          ok(
            Message.ModulePath({
              path: ty,
              signature: typ,
            }),
          )
        | None =>
          err(
            TypWantModule({
              name: TyVar.written(name),
              typ,
            }),
          )
        }
      }
    | (_, Unknown(Hole(EmptyHole))) => ok(Message.Type(ty))
    | (_, Unknown(Hole(MultiHole(_tms)))) => err(TypParseFailure)
    | (ProjectionExpected, Unknown(_)) => ok(Message.Type(ty))
    | (ProjectionExpected, ProdProjection(_) | Path(Select(_, TypeStep, _))) =>
      err(
        TypWantModule({
          name: Typ.pretty_print(ty),
          typ: ty,
        }),
      )
    | (
        TypeExpected | AnyKindExpected | ProductExpected | EntryExpected |
        ProjectionExpected,
        ProdProjection(pty, l) | Path(Select(pty, _, l)),
      ) =>
      let projection = Typ.reproject(ty, judged(m, pty), l);
      let circular = sites => {
        let here = List.mem(sites, Typ.rep_id(utyp), ~equal=Id.equal);
        let seen =
          List.exists(sites, ~f=id =>
            Option.is_some(Written.lookup_typ(pending, m, id))
          );
        here && !seen
          ? err(TypEntryDependsOnItself(utyp))
          : ok(Message.TypeUnderdetermined(EntryDependsOnItself(utyp)));
      };
      /* The projected type, or [missing] when the label names nothing: to say what
         there is instead, each member is asked for. */
      let projected = (found: option(Typ.t), missing) =>
        switch (found) {
        | Some(_) when path_is_module =>
          let signature =
            path_sig(m, ty)
            |> Option.value_map(~default=Typ.temp(Unknown(Internal)), ~f=s =>
                 Sig(s) |> Typ.temp
               );
          ok(
            Message.ModulePath({
              path: ty,
              signature,
            }),
          );
        | Some(ty') =>
          let sites = Kinding.circle(ctx, projection);
          /* The definition is read through its owner, so I in
             {type F(a)=[a];type I=F(Int)} is M.F(Int) until reduced. */
          let message =
            Message.WHNormalizedTo({
              unnormalized: ty,
              whnormalized: lazy(Typ.head(ctx, ty')),
            });
          if (!List.is_empty(sites)) {
            circular(sites);
          } else {
            ok_of_kind(message);
          };
        | None => ok(Message.TypeUnderdetermined(missing()))
        };
      switch (path_sig(m, pty), l.term) {
      | (Some(s), Label(l)) =>
        let member = member_of(pty, s);
        switch (step, member(TypeRoot(l))) {
        | (Some(TypeStep), Abstract(_)) => ok_of_kind(Message.Type(ty))
        | (None, _) when Option.is_some(hidden_by(m, pty, l)) =>
          ok(Message.Default)
        | _ =>
          let own = Sig.members(Sig.items(s));
          let definition =
            Sig.root(Typ.signature_selection(step, own, l), l)
            |> member
            |> Sig.definition;
          projected(definition, () =>
            Message.ModuleMemberMissing(
              path_member,
              {
                name: l,
                members: path_members(m, pty, s),
              },
            )
          );
        };
      | (Some(_), _) =>
        ok(Message.TypeUnderdetermined(Message.ProdProjectionBadLabel(l)))
      | (None, _) =>
        let product = carrier(m, pty);
        switch (Typ.written_tuple(product.head), l.term) {
        | (Entries(tys), Label(l)) =>
          let sites = Kinding.circle(ctx, projection);
          switch (Typ.project_type(tys, l), sites) {
          | (None, _) =>
            ok(
              Message.TypeUnderdetermined(
                Message.ProdProjectionMissingLabel(l, product.labels),
              ),
            )
          | (Some(_), []) =>
            let message =
              Message.WHNormalizedTo({
                unnormalized: ty,
                whnormalized: lazy(Typ.head(ctx, projection)),
              });
            ok_of_kind(message);
          | (Some(_), [_, ..._]) => circular(sites)
          };
        | (Entries(_), _) =>
          ok(Message.TypeUnderdetermined(Message.ProdProjectionBadLabel(l)))
        | (MayBeTuple | NoTuple, _) =>
          /* The left names neither a module nor a tuple type: its own node
             says why, or its type is unknown. */
          ok(
            Message.TypeUnderdetermined(
              Message.ProdProjectionUnknownLeft(pty),
            ),
          )
        };
      };
    | (ProjectionExpected, _) =>
      err(
        TypWantModule({
          name: Typ.pretty_print(ty),
          typ: ty,
        }),
      )
    | (
        TypeExpected | AnyKindExpected | ProductExpected | EntryExpected,
        ProdExtension(t1, t2),
      ) =>
      switch (
        Typ.written_tuple(shape(m, t1)),
        Typ.written_tuple(shape(m, t2)),
      ) {
      | (Entries(t1s), Entries(t2s)) =>
        switch (Typ.product_extension(t1s, t2s)) {
        | Some(whnormalized) =>
          ok(
            Message.WHNormalizedTo({
              unnormalized: ty,
              whnormalized: Lazy.from_val(whnormalized),
            }),
          )
        | None =>
          ok(
            Message.TypeUnderdetermined(
              Message.ProdExtensionUnderdetermined([t1, t2]),
            ),
          )
        }
      | (Entries(_), MayBeTuple | NoTuple) =>
        ok(
          Message.TypeUnderdetermined(
            Message.ProdExtensionUnderdetermined([t2]),
          ),
        )
      | (MayBeTuple | NoTuple, Entries(_)) =>
        ok(
          Message.TypeUnderdetermined(
            Message.ProdExtensionUnderdetermined([t1]),
          ),
        )
      | (MayBeTuple | NoTuple, MayBeTuple | NoTuple) =>
        ok(
          Message.TypeUnderdetermined(
            Message.ProdExtensionUnderdetermined([t1, t2]),
          ),
        )
      }
    | (
        TypeExpected | AnyKindExpected | ProductExpected | EntryExpected,
        TypParamAp(fn, _arg),
      ) =>
      /* `T(a, …)` parses as `TypParamAp(T, TypTuple([a, …]))`;
         single-arg `T(a)` arrives as `TypParamAp(T, a)`. We treat
         the latter as a length-1 list against the callee's kind. A
         deferred slot (`_`, None in `slot_kinds`) counts toward the
         arity and makes the application a type function of the
         deferred slots.

         The "result has kind `Type`" check is gated on the
         expectation: in `AnyKindExpected` (alias-body) position the
         result may legitimately have a higher kind (e.g. partial
         application `T(String) :: Type -> Type`, or
         `Result(String, _) :: Type -> Type`), and the alias just
         inherits it. In `TypeExpected` position the result must be
         `Type`. */
      let (fn_kind, slot_kinds) =
        switch (ap_kinds) {
        | Some(kinds) => kinds
        | None => (TypKind.Unknown, [])
        };
      switch (fn_kind) {
      | TypKind.Unknown =>
        /* An unbound callee already has its own mark. */
        by_kind()
      | TypKind.Type => err(Mark.TypParamApplyNonArrowKind(fn_kind))
      | TypKind.Arrow(expected, _) =>
        let n_expected = List.length(expected);
        let n_actual = List.length(slot_kinds);
        if (n_expected != n_actual) {
          err(
            Mark.TypParamApplyArityMismatch({
              callee: fn,
              callee_kind: fn_kind,
              expected: n_expected,
              actual: n_actual,
            }),
          );
        } else if (/* Each supplied argument was already visited under
                      `TypeExpected` (including elements of `TypTuple`), so
                      an ill-kinded argument where `Type` is expected
                      already carries its own `TypKindMismatch`. Only flag
                      on the application itself if a parameter expects a
                      non-`Type` kind. */
                   List.exists2_exn(expected, slot_kinds, ~f=(exp_k, slot) =>
                     !TypKind.equal(exp_k, TypKind.Type)
                     && !Option.for_all(slot, ~f=TypKind.consistent(exp_k))
                   )) {
          let arg_kinds =
            List.map(slot_kinds, ~f=Option.value(~default=TypKind.Type));
          err(
            Mark.TypKindMismatch({
              expected:
                switch (expected) {
                | [k] => k
                | [] => TypKind.Arrow(expected, TypKind.Type)
                | [_, _, ..._] => TypKind.Arrow(expected, TypKind.Type)
                },
              actual:
                switch (arg_kinds) {
                | [k] => k
                | [] => TypKind.Arrow(arg_kinds, TypKind.Type)
                | [_, _, ..._] => TypKind.Arrow(arg_kinds, TypKind.Type)
                },
            }),
          );
        } else {
          by_kind();
        };
      };
    | (VariantExpected(Unique, sum_ty), Var(name))
    | (ConstructorExpected(Unique, sum_ty), Var(name)) =>
      ok(Message.Variant(TyVar.written(name), sum_ty))
    | (VariantExpected(Duplicate, _), Var(name))
    | (ConstructorExpected(Duplicate, _), Var(name)) =>
      err(TypDuplicateConstructor(TyVar.written(name)))
    | (
        TypeExpected | AnyKindExpected | ProductExpected | EntryExpected,
        Var(name),
      ) =>
      switch (Ctx.is_alias(ctx, name)) {
      | false =>
        switch (Ctx.is_abstract(ctx, name)) {
        | false =>
          switch (Ctx.lookup_tvar(ctx, name)) {
          | Some(Called(called)) =>
            err(
              TypVariableCalled({
                name: TyVar.written(name),
                called,
              }),
            )
          | Some(Singleton(_) | Abstract)
          | None => err(TypFreeTypeVariable(TyVar.written(name)))
          }
        | true => ok_of_kind(Message.Type(Var(name) |> Typ.temp))
        }
      | true =>
        ok_of_kind(Message.TypeAlias(name, Typ.folded_head(ctx, ty)))
      }
    | (
        TypeExpected | AnyKindExpected | ProductExpected | EntryExpected,
        Label(_),
      ) =>
      ok(Message.Type(ty))
    | (ConstructorExpected(_), _)
    | (VariantExpected(_), _) => err(TypWantConstructorFoundType(ty))
    | (
        TypeExpected | AnyKindExpected | ProductExpected | EntryExpected,
        TypTuple(_),
      ) =>
      /* `TypTuple` is the multi-arg bundle inside a `TypParamAp` —
         not a stand-alone type. Elements are checked at the
         enclosing `TypParamAp` site. */
      ok(Message.Default)
    /* Where a type is expected, a form with no rule of its own above is judged
       by its kind alone. */
    | (TypeExpected | AnyKindExpected | ProductExpected | EntryExpected, _) =>
      ok_of_kind(
        switch (typ_kind) {
        | Arrow(_) => Message.TypeFunction(ty, typ_kind)
        | Type
        | Unknown => Message.Type(ty)
        },
      )
    };
  };
  /* The status of a type that entries are taken from, given the one it has as
     any type. It is asked what it is, however it is written: `(b=p)..b` is the
     parameter `p`, which has none. An unknown type may have them, if it is a
     hole or has its error where it is written, as `A` has in its definition
     `type A = A..b` (type_decl_to_info_map). */
  let status_with_entries =
      (
        ~expects: TypExpectation.t,
        status: (list(Mark.t), option(Message.ok_typ)),
        ty: Typ.t,
        m,
      )
      : (list(Mark.t), option(Message.ok_typ)) => {
    switch (status) {
    | ([_, ..._], _) => status
    | ([], message) =>
      let found = shape(m, ty);
      switch (Typ.written_tuple(found)) {
      | NoTuple
          when
            TypExpectation.equal(expects, EntryExpected)
            && Typ.written_sig(found) => status
      | NoTuple => ([TypWantProduct(found)], None)
      | Entries(_)
      | MayBeTuple =>
        switch (Typ.written_term(ty)) {
        /* Keep the alias name or say which entry it is. */
        | Var(_) when TypExpectation.equal(expects, EntryExpected) => (
            [],
            message,
          )
        | Path(_)
        | ProdProjection(_)
        | ProdExtension(_) => ([], message)
        /* Whatever else it is, what it is shown as is the type with entries. */
        | _ => ([], Some(Message.Type(found)))
        }
      };
    };
  };
  /* [ty] is [utyp] closed, built from the children's closed types. */
  let add_with_status =
      (
        ~expects=expects,
        ~utyp=utyp,
        ~ids=ids,
        ~co_ctx: CoCtx.t,
        ~ty: Typ.t,
        ~typ_kind=kind(m, ty),
        ~marks: list(Mark.t),
        ~message: option(Message.t),
        m,
      ) => {
    let cls: Cls.t =
      switch (
        expects,
        Typ.cls_of_term(Typ.written_term(utyp)),
        Typ.written_term(ty),
      ) {
      | (
          TypExpectation.VariantExpected(_) |
          TypExpectation.ConstructorExpected(_),
          Var,
          _,
        ) =>
        Cls.Typ(Constructor)
      | (ProjectionExpected, Var, _) => Cls.Typ(ModuleRef)
      | (_, ProdProjection, ProdProjection(pty, _))
          when Typ.written_sig(carrier(m, pty).head) =>
        Cls.Typ(ModuleProjection)
      | (_, cls, _) => Cls.Typ(cls)
      };
    let info: Info.typ = {
      cls,
      ctx,
      co_ctx,
      ancestors,
      marks,
      message,
      expects,
      typ_kind,
      user_term: utyp,
      ty,
    };
    (info, add_info(ids, InfoTyp(info), m));
  };
  let add =
      (
        ~expects=expects,
        ~co_ctx,
        ~ty: Typ.t,
        ~typ_kind=kind(m, ty),
        ~ap_kinds: option((TypKind.t, list(option(TypKind.t))))=?,
        ~definition_marks=[],
        m,
      ) => {
    let (marks, ok_msg) =
      !List.is_empty(definition_marks)
        ? (definition_marks, None)
        : status_for_node(~expects, ~typ_kind, ~ap_kinds?, ty, m)
          |> (
            status =>
              switch (expects) {
              | ProductExpected
              | EntryExpected => status_with_entries(~expects, status, ty, m)
              | _ => status
              }
          );
    add_with_status(
      ~expects,
      ~co_ctx,
      ~ty,
      ~typ_kind,
      ~marks,
      ~message=Option.map(~f=x => Message.TypOk(x), ok_msg),
      m,
    );
  };
  let leaf = add(~co_ctx=CoCtx.empty);
  let ancestors_inclusive = [Typ.rep_id(utyp)] @ ancestors;
  let ancestors = (); // Deliberately shadowed so there's no risk of using it by mistake
  let _ = ancestors;
  let go =
      (
        ~ctx=ctx,
        ~expects=TypExpectation.TypeExpected,
        ~seen=seen,
        t: Typ.t,
        m: Map.t,
      ) =>
    record_type(
      ~only_type,
      ~ctx,
      ~ancestors=ancestors_inclusive,
      ~expects,
      ~seen,
      t,
      m,
    );
  /* The body of a form that binds [utpat], abstract unless [ctx_body] binds it
     otherwise. */
  let under = (~ctx_body=?, ~expects=?, utpat, body, m) =>
    go(
      ~ctx=
        Option.value_or_thunk(ctx_body, ~default=() =>
          Typ.bind_binders(ctx, TPat.binders_of(utpat))
        ),
      ~expects?,
      ~seen=under_type_binder(utpat, seen),
      body,
      m,
    );
  /* The info of a binder shows it as written. */
  let binder_info = (~alias_kind=?, tp, m) =>
    utpat_to_info_map(
      ~pending,
      ~only_type,
      ~alias_kind?,
      ~ctx,
      ~ancestors=ancestors_inclusive,
      TPat.to_written(tp),
      m,
    );
  /* A node that wraps what [inner] is of, as [wrap] does its type, and is otherwise
     it. [inner] was found with what is expected here (expects_inside). */
  let expects_inside =
    switch (expects) {
    | TypeExpected
    | AnyKindExpected
    | ProductExpected
    | EntryExpected
    | ProjectionExpected => expects
    | VariantExpected(_)
    | ConstructorExpected(_) => TypeExpected
    };
  let wrapping = (inner: Info.typ, wrap: Typ.t => Typ.term, m) =>
    switch (expects) {
    | TypeExpected
    | AnyKindExpected
    | ProductExpected =>
      add_with_status(
        ~co_ctx=inner.co_ctx,
        ~ty=wrap(inner.ty) |> rewrap,
        ~marks=inner.marks,
        ~message=inner.message,
        m,
      )
    | EntryExpected
    | ProjectionExpected =>
      /* What is wrong with the left of a path is said once, on what is
         wrapped. A wrapper around a broken type is itself a parse failure. */
      let ty = wrap(inner.ty) |> rewrap;
      add_with_status(
        ~co_ctx=inner.co_ctx,
        ~ty,
        ~marks=
          List.filter(
            inner.marks,
            ~f=
              fun
              | TypParseFailure => true
              | _ => false,
          ),
        ~message=
          switch (inner.marks) {
          | []
          | [TypParseFailure] => inner.message
          | [_, ..._] => Some(Message.TypOk(Message.Type(ty)))
          },
        m,
      );
    | VariantExpected(_)
    | ConstructorExpected(_) =>
      /* Parenthesized or projected forms are not valid constructor
         variants; analyze the inner type as a normal type and let
         `status_for_node` report `TypWantConstructorFoundType` on the
         wrapper. */
      add(~co_ctx=inner.co_ctx, ~ty=wrap(inner.ty) |> rewrap, m)
    };
  /* The forms with much to say have functions of their own, as `wrapping` has: in
     JavaScript the names of every case are in the frame of this function, which
     is on the stack once for each level of a type. */
  /* A path that is no selection. */
  let of_other_path = m => {
    let invalid = (t, m) =>
      add_with_status(
        ~utyp=t,
        ~ids=Typ.info_ids(t),
        ~co_ctx=CoCtx.empty,
        ~ty=Typ.temp(Unknown(Internal)),
        ~typ_kind=Unknown,
        ~marks=[TypWantPath],
        ~message=None,
        m,
      );
    switch (expects, ModuleHelpers.as_expression(ctx, utyp)) {
    | (ProjectionExpected, Ok({ ctx: in_path, exp, no_paths, unstable })) =>
      let (info, _, m) =
        uexp_to_info_map(
          ~only_type,
          ~ctx=in_path,
          ~ancestors=ancestors_inclusive,
          exp,
          m,
        );
      /* A part that is no path has the errors of its own parts, and then,
         where it stands, that it is none. */
      let (m, co_ctxs) =
        List.fold_map(
          no_paths,
          ~init=m,
          ~f=(m, t) => {
            let (info, m) = go(t, m);
            (m, info.co_ctx);
          },
        );
      let wrong = no_paths @ unstable(m);
      let m = List.fold(wrong, ~init=m, ~f=(m, t) => snd(invalid(t, m)));
      let co_ctx = CoCtx.union([info.co_ctx, ...co_ctxs]);
      let ty =
        List.is_empty(wrong)
          ? TypeDecl.close(ctx, utyp) : Typ.temp(Unknown(Internal));
      let signature = info.syn_ty;
      let marks =
        switch (Typ.view(ctx, signature)) {
        | Unknown(_)
        | Sig(_) => info.marks
        | _ when List.is_empty(info.marks) => [
            Mark.TypWantModule({
              name: Typ.pretty_print(ty),
              typ: signature,
            }),
          ]
        | _ => info.marks
        };
      if (List.mem(wrong, utyp, ~equal=phys_equal)) {
        /* The whole of it is a view that hides members. */
        invalid(utyp, m);
      } else {
        add_with_status(
          ~co_ctx,
          ~ty,
          ~marks,
          ~message=
            Some(
              TypOk(
                ModulePath({
                  path: ty,
                  signature,
                }),
              ),
            ),
          m,
        );
      };
    /* A module path alone does not denote a type. */
    | _ => invalid(utyp, m)
    };
  };
  /* An entry, a type or a module of [t]. */
  let of_selection = (t: Typ.t, label: Label.t, m) => {
    /* A single dot fixes the namespace. If there is only a type,
       read it for the diagnostic without silently selecting from it. */
    let (receiver, wrong_dot, t) =
      switch (term) {
      | ProdProjection(_) => (EntryExpected, false, t)
      | _ =>
        switch (Typ.written_term(Typ.strip_wrappers(t))) {
        | Path(_)
        | Unknown(_)
        | TypeMember(_) => (ProjectionExpected, false, t)
        | Var(x) when Option.is_some(Ctx.lookup_var_named(ctx, x)) => (
            ProjectionExpected,
            false,
            t,
          )
        | Var(x) =>
          switch (Ctx.lookup_tvar_as_written(ctx, TyVar.written(x))) {
          | None => (ProjectionExpected, false, t)
          | Some(_) => (TypeExpected, true, Typ.resolve_vars(ctx, t))
          }
        | _ => (TypeExpected, true, t)
        }
      };
    let (t, m) = go(~expects=receiver, t, m);
    /* What the label may name, for completion, whether it names a member of a
       module, and what is wrong with it. */
    let (dot_labels, is_member, marks: list(Mark.t)) =
      if (wrong_dot) {
        (lazy([]), false, []);
      } else {
        switch (path_sig(m, t.ty)) {
        | Some(s) =>
          let members = lazy(path_members(m, t.ty, s));
          /* One of type `?` can be a module, though it is not offered as one. */
          let is_open_member = name =>
            switch (step) {
            | Some(TypeStep) => false
            | Some(ModuleStep)
            | None =>
              member_of(t.ty, s, ValueRoot(name))
              |> Sig.definition
              |> Option.exists(~f=ty => Typ.is_unknown(ctx, ty))
            };
          let may_name = () => {
            let holes = Sig.holes(Sig.items(s));
            switch (step) {
            | Some(TypeStep) => holes.types
            | Some(ModuleStep) => holes.values
            | None => holes.types || holes.values
            };
          };
          let marks =
            switch (label.term) {
            | Label(name)
                when !is_offered(m, t.ty, s, name) && !is_open_member(name) =>
              let hidden = from_module ? None : hidden_by(m, t.ty, name);
              switch (hidden) {
              | Some(dependency) => [
                  Mark.HiddenType(SignatureOnly(dependency)),
                ]
              | None when may_name() => []
              | None => [
                  Mark.ModuleTypeMemberNotFound(
                    path_member,
                    {
                      name,
                      members: Lazy.force(members),
                    },
                  ),
                ]
              };
            | Label(_)
            | ExplicitNonlabel
            | Invalid(_)
            | EmptyHole
            | MultiHole(_) => []
            };
          (members, true, marks);
        | None =>
          let product = carrier(m, t.ty);
          switch (Typ.written_tuple(product.head)) {
          /* The root of an unknown module says what is wrong, if anything. */
          | MayBeTuple
          | NoTuple => (lazy([]), from_module, [])
          | Entries(ts) =>
            let labels = product.labels;
            switch (label.term) {
            | Label(name) when Option.is_none(Typ.project_type(ts, name)) => (
                Lazy.from_val(labels),
                false,
                [InvalidLabel(name, labels)],
              )
            | Label(_)
            | ExplicitNonlabel
            | Invalid(_)
            | EmptyHole
            | MultiHole(_) => (Lazy.from_val(labels), false, [])
            };
          };
        };
      };
    let labels_to_apply =
      switch (expects) {
      | TypeExpected
      | ProductExpected
      | EntryExpected
      | ProjectionExpected when !is_member => carrier(m, t.ty).to_apply
      | TypeExpected
      | ProductExpected
      | EntryExpected
      | ProjectionExpected =>
        lazy(
          List.filter(Lazy.force(dot_labels), ~f=name =>
            switch (
              Kinding.kind_of_typ(
                ctx,
                Typ.reproject(utyp, t.ty, Label.temp(Label(name))),
              )
            ) {
            | Arrow(_) => true
            | Unknown
            | Type => false
            }
          )
        )
      | AnyKindExpected
      | ConstructorExpected(_)
      | VariantExpected(_) => lazy([])
      };
    let marks =
      switch (label.term) {
      /* `_` leaves an entry unlabeled; it names nothing to project */
      | ExplicitNonlabel => [Mark.BadLabel(Label(label))]
      | Label(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => marks
      };
    let (label_co_ctx, _, m) =
      label_to_info_map(
        ~defining=[],
        ~pending,
        ~only_type,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        ~cls=?
          is_member
            ? Some(Cls.Typ(path_is_module ? ModuleRef : ModuleMember)) : None,
        ~marks,
        ~dot_labels,
        ~labels_to_apply,
        label,
        m,
      );
    let co_ctx = CoCtx.union([t.co_ctx, label_co_ctx]);
    if (wrong_dot) {
      add_with_status(
        ~co_ctx,
        ~ty=Unknown(Internal) |> rewrap,
        ~marks=[TypDotOnType(t.ty, label)],
        ~message=None,
        m,
      );
    } else {
      add(~co_ctx, ~ty=Typ.reproject(utyp, t.ty, label), m);
    };
  };
  /* A signature with its items. */
  let of_signature = (s: Grammar.signature(IdTagged.IdTag.t), m) => {
    /* TypeDecl supplies the scope at each line, including forward
       references in type equations. Mark a bad item where it is written. */
    let marks = (closed: TypeDecl.sig_item_closed): list(Mark.t) =>
      switch (closed) {
      | Item(_)
      | BaseType => []
      | Duplicate(member) => [SigDuplicateMember(member)]
      | NotAName => []
      };
    let (scoped, seen, ty) =
      switch (s) {
      | Open(items) =>
        let scopes = TypeDecl.sig_item_scopes(ctx, items);
        (
          List.map(
            ~f=
              (scope: TypeDecl.sig_item_scope) =>
                (
                  scope.ctx,
                  scope.written,
                  marks(scope.closed),
                  scope.member,
                  Some(scope),
                ),
            scopes,
          ),
          None,
          Sig(Closed(TypeDecl.closed_of_scopes(scopes))) |> rewrap,
        );
      | Closed(items) =>
        /* Recheck the original equations, not their expansions. A
           recursive selection expands to a projection of this same
           signature. Both kinds of sibling can be used before their
           declaration in an inferred signature. */
        let items = ClosedSig.items(items);
        let siblings =
          List.fold(items, ~init=Ctx.TyVarMap.empty, ~f=(siblings, item) =>
            switch (Sig.declared_by(item)) {
            | Some((label, name)) =>
              let root: Grammar.member_root =
                Sig.declares_type(item)
                  ? TypeRoot(label) : ValueRoot(label);
              Ctx.TyVarMap.set(siblings, ~key=name, ~data=root);
            | None => siblings
            }
          );
        let as_vars = Typ.of_member_refs(~siblings);
        let items = List.map(items, ~f=Sig.map_typ(as_vars));
        /* Look up a definition inside the signature. A projection
           from outside would hide its use of an abstract sibling. */
        let member = Typ.sig_member(~ctx, s);
        /* A manifest alias can use a later abstract family. Install the
           fixed kinds and value bindings before judging any equations. */
        let ctx = List.fold(items, ~init=ctx, ~f=Typ.bind_sig_item);
        let ctx =
          List.fold(items, ~init=ctx, ~f=(ctx, item: Sig.t) =>
            switch (item.term, Sig.declared_by(item)) {
            | (SigType(tp, Some(_)), Some((label, name))) =>
              switch (member(TypeRoot(label))) {
              | Manifest(def) =>
                let typ = as_vars(def);
                let typ_kind = Kinding.kind_of_typ(ctx, typ);
                Typ.bind_named(ctx, ~name, ~typ_kind, tp, Singleton(typ));
              | Abstract(_)
              | Missing => ctx
              }
            | (SigType(_), _)
            | (
                SigLet(_) | SigModule(_) | SigHole(_) | Invalid(_) | EmptyHole |
                MultiHole(_),
                _,
              ) => ctx
            }
          );
        (
          List.map(items, ~f=item =>
            (ctx, item, [], Sig.member_of_item(item), None)
          ),
          Some(
            under_names(
              List.filter_map(items, ~f=Sig.declared_by) |> List.map(~f=snd),
              seen,
            ),
          ),
          utyp,
        );
      };
    let (m, co_ctxs) =
      List.fold_map(
        scoped,
        ~init=publish(m),
        ~f=(m, (ctx_item, item, marks, member, scope)) => {
          let (co_ctx, _, m) =
            sig_to_info_map(
              ~only_type,
              ~ctx=ctx_item,
              ~ancestors=ancestors_inclusive,
              ~marks,
              ~member,
              ~scope,
              ~seen?,
              item,
              m,
            );
          (m, CoCtx.mk(ctx, ctx_item, co_ctx));
        },
      );
    add(~co_ctx=CoCtx.union(co_ctxs), ~ty, m);
  };
  /* A recursive type, by its binder and its body. */
  let of_recursive = (utpat: TPat.t, tbody: Typ.t, m) => {
    /* The body is read with the binder standing for the whole type, closed, so
       whatever it expands to is closed. */
    let ty = TypeDecl.close(ctx, utyp);
    let closed_body =
      switch (Typ.written_term(ty)) {
      | Rec(_, body) => body
      /* Closing only changes signatures. */
      | _ => assert(false)
      };
    /* The kind of the body, whatever is expected here: the `rec` is marked
       if it is not the kind it should have, and its body is not again. Its
       variable has it too, so it is found before the body is gone through. */
    let typ_kind = kind(m, ty);
    let (inside, checked, definition_marks) =
      switch (TPat.tyvar_of_utpat(utpat)) {
      | Some(name) =>
        let abstract = Typ.bind_apart(~typ_kind, ctx, utpat);
        let (inside, checked, is_contractive) =
          Kinding.recursive_body(abstract, utpat, [], typ_kind, closed_body);
        (
          inside,
          Some((abstract, name, checked)),
          is_contractive ? [] : [Mark.TypOnlyItself(TyVar.written(name))],
        );
      | None => (closed_body, None, [])
      };
    let ctx_body =
      switch (TPat.tyvar_of_utpat(utpat)) {
      | Some(name) =>
        Typ.bind_named(
          ctx,
          ~name,
          ~typ_kind,
          TPat.unwrap_parens(utpat),
          Singleton(Rec(utpat, inside) |> rewrap),
        )
      | None => ctx
      };
    let (binder, m) = binder_info(~alias_kind=typ_kind, utpat, m);
    let (body, m) =
      under(~ctx_body, ~expects=AnyKindExpected, utpat, tbody, m);
    let m =
      switch (checked) {
      | None => m
      | Some((abstract, name, checked)) =>
        switch (TypeDecl.needs_entries_of_itself(abstract, name, checked)) {
        | [] => m
        | operands => mark_own_entries(publish(m), tbody, operands)
        }
      };
    /* The provisional kind binds the name while checking the body.
       Let add judge the resulting type: this rec or one under it
       may have been replaced by ?. */
    add(
      ~co_ctx=CoCtx.union([binder.co_ctx, body.co_ctx]),
      ~ty=
        List.is_empty(definition_marks)
          ? Rec(utpat, body.ty) |> rewrap : Unknown(Internal) |> Typ.temp,
      ~definition_marks,
      m,
    );
  };
  switch (term) {
  /* Whatever the form: only this node's type can be read (see
     any_to_info_map), and closing it at once gives what the walk below
     builds. */
  | _ when only_type =>
    add_with_status(
      ~co_ctx=CoCtx.empty,
      ~ty=TypeDecl.close(ctx, utyp),
      ~marks=[],
      ~message=None,
      m,
    )
  /* The elaboration can hold a type solely for constructor lookup.
     A stranded prefix of the same shape has an operator lexeme. */
  | Unknown(Hole(MultiHole([Typ(_)])))
      when Option.is_none(Grammar.written(utyp).annotation.lexeme) =>
    add_with_status(
      ~co_ctx=CoCtx.empty,
      ~ty=utyp,
      ~marks=[],
      ~message=None,
      m,
    )
  | Unknown(Hole(MultiHole(tms))) =>
    let (co_ctxs, _, m) =
      multi(
        ~defining=[],
        ~only_type,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        publish(m),
        tms,
      );
    add(~co_ctx=CoCtx.union(co_ctxs), ~ty=utyp, m);
  | Unknown(_)
  | DrvQuoteTy(_)
  | Atom(_)
  | Label(_)
  /* Names are resolved in this function's status rules */
  | TypeMember(_) => leaf(~ty=utyp, m)
  | Var(name) =>
    /* Only the root of a path can name a value. */
    let co_ctx =
      switch (expects) {
      | ProjectionExpected =>
        ModuleHelpers.root_co_ctx(ctx, ~id=Typ.rep_id(utyp), name)
      | TypeExpected
      | AnyKindExpected
      | ProductExpected
      | EntryExpected
      | ConstructorExpected(_)
      | VariantExpected(_) => CoCtx.empty
      };
    add(~co_ctx, ~ty=utyp, m);
  | List(t) =>
    let (t, m) = go(t, m);
    add(~co_ctx=t.co_ctx, ~ty=List(t.ty) |> rewrap, m);
  | Parens(t) =>
    let (t, m) = go(~expects=expects_inside, t, m);
    wrapping(t, t => Parens(t), m);
  | Projector(d, t) =>
    let (t, m) = go(~expects=expects_inside, t, m);
    wrapping(t, t => Projector(d, t), m);
  | Arrow(t1, t2) =>
    let (t1, m) = go(t1, m);
    let (t2, m) = go(t2, m);
    add(
      ~co_ctx=CoCtx.union([t1.co_ctx, t2.co_ctx]),
      ~ty=Arrow(t1.ty, t2.ty) |> rewrap,
      m,
    );
  | TypParamAp(t1, t2) =>
    /* The callee `t1` isn't in `TypeExpected` position — its kind
       is constrained by the enclosing `TypParamAp`, not required
       to be `Type`. Recurse with `AnyKindExpected` so `t1` and any
       parenthesized/projected callee inside it don't get spurious
       `TypKindMismatch` marks, then show a "has kind …" summary
       on `t1` when it has no marks. */
    let (fn_info, m) = go(~expects=AnyKindExpected, t1, m);
    let fn_kind = fn_info.typ_kind;
    let m =
      List.is_empty(fn_info.marks)
        ? add_info(
            Typ.info_ids(t1),
            InfoTyp({
              ...fn_info,
              message: Some(Message.TypOk(Message.Kind(fn_kind))),
            }),
            m,
          )
        : m;
    let (arg_info, m) = go(t2, m);
    /* A deferred slot (`_`) is None: it has no kind of its own to
       check, and makes the application a type function. */
    let slot_kinds =
      List.map(TypDeferral.slots(t2), ~f=slot =>
        TypDeferral.is_deferral(slot)
          ? None
          : Some(Option.value(known(m, slot), ~default=TypKind.Unknown))
      );
    /* Even when ill-kinded, the application has the kind its callee and
       arity give it, or an unknown kind: it or its argument carries the
       mark, so `Result(Option, _)(Int)` is not marked again. */
    add(
      ~co_ctx=CoCtx.union([fn_info.co_ctx, arg_info.co_ctx]),
      ~ty=TypParamAp(fn_info.ty, arg_info.ty) |> rewrap,
      ~ap_kinds=(fn_kind, slot_kinds),
      m,
    );
  | TypTuple(ts) =>
    /* `TypTuple` is the multi-arg bundle in a `TypParamAp`; the
       node itself is checked at its parent's site. Recurse so each
       element gets its own kind info. */
    let (ts, m) = map_m(t => go(t), ts, m);
    add(
      ~co_ctx=CoCtx.union(List.map(ts, ~f=(t: Info.typ) => t.co_ctx)),
      ~ty=TypTuple(List.map(~f=(t: Info.typ) => t.ty, ts)) |> rewrap,
      m,
    );
  | Prod(ts) =>
    let has_repeated_label = TupleEntry.has_repeated_label(ts);
    let (m, entries) =
      List.fold_map(
        ts,
        ~init=m,
        ~f=(m, entry: TupleEntry.t(Typ.t)) => {
          let (label_co_ctx, m) =
            switch (entry) {
            | Labeled(_, l, _) =>
              entry_label_to_info_map(
                ~defining=[],
                ~pending,
                ~only_type,
                ~ctx,
                ~ancestors=ancestors_inclusive,
                ~expected_labels=None,
                ~is_repeated=has_repeated_label(entry),
                l,
                m,
              )
              |> (((co_ctx, _, m)) => (co_ctx, m))
            | Unlabeled(_) => (CoCtx.empty, m)
            };
          let (t, m) = go(TupleEntry.value(entry), m);
          (
            m,
            (
              CoCtx.union([label_co_ctx, t.co_ctx]),
              TupleEntry.map(_ => t.ty, entry),
            ),
          );
        },
      );
    let (co_ctxs, entries) = List.unzip(entries);
    add(
      ~co_ctx=CoCtx.union(co_ctxs),
      ~ty=Prod(TupleEntry.close_types_as(ts, entries)) |> rewrap,
      m,
    );
  | Path(Hidden(_) | This | Literal(_) | Call(_) | Instantiate(_) | Narrow(_)) =>
    of_other_path(m)
  | Path(Select(t, _, label))
  | ProdProjection(t, label) => of_selection(t, label, m)
  | ProdExtension(t1, t2) =>
    let (t1, m) = go(~expects=ProductExpected, t1, m);
    let (t2, m) = go(~expects=ProductExpected, t2, m);
    add(
      ~co_ctx=CoCtx.union([t1.co_ctx, t2.co_ctx]),
      ~ty=ProdExtension(t1.ty, t2.ty) |> rewrap,
      m,
    );
  | Deferral =>
    /* It stands for the type argument supplied later, of kind `Type`. */
    add_with_status(
      ~co_ctx=CoCtx.empty,
      ~ty=utyp,
      ~marks=[],
      ~message=Some(Message.TypOk(Message.Kind(TypKind.Type))),
      m,
    )
  | Sum(variants) =>
    let (m, _, closed, co_ctxs) =
      List.fold_left(
        ~f=
          variant_to_info_map(
            ~only_type,
            ~ctx,
            ~ancestors=ancestors_inclusive,
            ~seen,
            /* A constructor's message can be inspected before
               the info for the sum, so it too needs a closed type. */
            ~ty_sum=TypeDecl.close(ctx, utyp),
          ),
        ~init=(m, [], [], []),
        variants,
      );
    add(
      ~co_ctx=CoCtx.union(List.rev(co_ctxs)),
      ~ty=Sum(List.rev(closed)) |> rewrap,
      m,
    );
  | Poly(utpat, tbody) =>
    /* `utpat` may be a single binder (`Var`) or `TPat.Tuple([…])`
       representing `poly a, b, … -> body`. */
    let (binder, m) = binder_info(utpat, m);
    let (body, m) = under(utpat, tbody, m);
    add(
      ~co_ctx=CoCtx.union([binder.co_ctx, body.co_ctx]),
      ~ty=Poly(utpat, body.ty) |> rewrap,
      m,
    );
  | TypAbs(utpat, tbody) =>
    let (binder, m) = binder_info(utpat, m);
    /* The body may itself be a `TypAbs` (curried alias) or a
       partial `TypParamAp` whose result is an arrow kind; the
       outer `TypAbs` already accounts for that extra arrow in
       its own kind, so don't re-flag it here. */
    let (body, m) = under(~expects=AnyKindExpected, utpat, tbody, m);
    add(
      ~co_ctx=CoCtx.union([binder.co_ctx, body.co_ctx]),
      ~ty=TypAbs(utpat, body.ty) |> rewrap,
      m,
    );
  | Rec(utpat, tbody) => of_recursive(utpat, tbody, m)
  | Sig(s) => of_signature(s, m)
  };
}
and utpat_to_info_map =
    (
      ~only_type,
      ~pending: Written.t=ref(None),
      ~at_alias_head=false,
      ~alias_kind: option(TypKind.t)=?,
      ~ctx,
      ~ancestors,
      ~definition_marks: list(Mark.t)=[],
      ~duplicate_binders: list(TyVar.t)=[],
      utpat: TPat.t,
      m: Map.t,
    )
    : (Info.tpat, Map.t) => {
  /* `at_alias_head`: this is the tpat of a `type … = …` declaration,
     the only place the `T(a, b)` form (`TPat.Param`) is allowed.
     `alias_kind`: the alias's kind, as computed by `TyAlias`, or that of a
     `rec`, whose variable names it as an alias does.
     `duplicate_binders`: names bound more than once by the enclosing
     binder list (`poly a, a`) or alias head (`type E(a, a)`); a `Var`
     among them is marked, as duplicate pattern variables are. */
  let ids = IdTagged.(own_ids(ids(utpat)));
  let term = IdTagged.term_of(utpat);
  let rec status_for_node =
          (utpat: TPat.t): (list(Mark.t), option(Message.ok_tpat)) =>
    switch (utpat.term) {
    /* `Parens` is transparent — the cursor inspector entry for a
       parens tile shows the inner node's info (class and message),
       matching the exp/pat/typ convention. */
    | Parens(inner) => status_for_node(inner)
    | Nonrec(inner) when at_alias_head && !TPat.explicit_nonrec(inner) => (
        [],
        Some(Message.Default),
      )
    | Nonrec(_) => ([TPatNotAVar(NotAParameter)], None)
    | EmptyHole => ([], Some(Message.Empty))
    | Var(name) when Ctx.is_base_typ(name) => (
        [TPatShadowsType(TyVar.written(name), BaseTyp)],
        None,
      )
    | Var(name) when List.mem(duplicate_binders, name, ~equal=TyVar.equal) => (
        [
          Mark.DuplicateVar(
            TyVar.written(name),
            Unknown(Internal) |> Typ.temp,
          ),
        ],
        None,
      )
    /* What this pattern binds, whatever the name means outside: the alias
       being defined, or a type parameter. */
    | Var(name) =>
      let name = TyVar.written(name);
      (
        [],
        Some(
          at_alias_head
            ? Message.TypeAlias({
                name,
                kind: Option.value(alias_kind, ~default=TypKind.Type),
              })
            : Message.TypeParameter({
                name,
                kind: Option.value(alias_kind, ~default=TypKind.Type),
              }),
        ),
      );
    | Param(head, _params) when !at_alias_head =>
      let name =
        TPat.head_name_of(head)
        |> Option.map(~f=TyVar.written)
        |> Option.value(~default="?");
      ([Mark.TPatParamNotAtAliasHead(name)], None);
    | Param(head, params) =>
      switch (TPat.head_name_of(head)) {
      /* Marked at the name. */
      | Some(name) when Ctx.is_base_typ(name) => (
          [],
          Some(Message.Default),
        )
      | Some(name) =>
        /* Prefer the caller-supplied kind over `of_param_count`,
           which counts only surface params and would miss any
           `TypAbs` tail in the body. */
        let kind =
          switch (alias_kind) {
          | Some(k) => k
          | None => TypKind.of_param_count(List.length(params))
          };
        (
          [],
          Some(
            Message.TypeAlias({
              name: TyVar.written(name),
              kind,
            }),
          ),
        );
      | None =>
        switch (TPat.unwrap_parens(head).term) {
        /* marked itself */
        | Invalid(_)
        | MultiHole(_) => ([], Some(Message.Default))
        | Var(_)
        | Nonrec(_)
        | Param(_)
        | Tuple(_)
        | Parens(_)
        | EmptyHole => ([TPatNotAVar(Other)], None)
        }
      }
    | Tuple(_) => ([], Some(Message.Default))
    | Invalid(_)
    | MultiHole(_) when !at_alias_head => (
        [TPatNotAVar(NotAParameter)],
        None,
      )
    | Invalid(_) => ([TPatNotAVar(NotCapitalized)], None)
    | MultiHole(_) => ([TPatNotAVar(Other)], None)
    };
  let add = (~co_ctx, m) => {
    let st =
      List.is_empty(definition_marks)
        ? status_for_node(utpat) : (definition_marks, None);
    let info: Info.tpat = {
      cls: Cls.TPat(TPat.cls_of_term(utpat.term)),
      ancestors,
      marks: fst(st),
      message: Option.map(~f=x => Message.TPatOk(x), snd(st)),
      ctx,
      co_ctx,
      user_term: utpat,
    };
    (info, Written.put(pending, ids, InfoTPat(info), m));
  };
  let leaf = add(~co_ctx=CoCtx.empty);
  let ancestors_inclusive = [TPat.rep_id(utpat)] @ ancestors;
  let ancestors = (); // Deliberately shadowed so there's no risk of using it by mistake
  let _ = ancestors;
  switch (term) {
  /* Whatever the form: only this node's info can be read (see
     any_to_info_map). */
  | _ when only_type => leaf(m)
  | MultiHole(tms) =>
    let (co_ctxs, _, m) =
      multi(
        ~defining=[],
        ~only_type,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        Written.publish(pending, m),
        tms,
      );
    add(~co_ctx=CoCtx.union(co_ctxs), m);
  | Invalid(_)
  | EmptyHole
  | Var(_) => leaf(m)
  | Param(head, params) =>
    /* The head is a sibling AST node with its own tile id, and names the
       alias, so it is an alias head too, of the alias's kind. Not a head that
       has parameters itself: `type T(a)(b) = …` binds only `b`, so the inner
       list is marked. Only `abs` writes a curried type function. */
    let head_is_name =
      switch (TPat.unwrap_parens(head).term) {
      | Nonrec(_)
      | Param(_) => false
      | Var(_)
      | Tuple(_)
      | Parens(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => true
      };
    let head_kind =
      switch (alias_kind) {
      | Some(kind) => kind
      | None => TypKind.of_param_count(List.length(params))
      };
    let (head, m) =
      utpat_to_info_map(
        ~pending,
        ~only_type,
        ~at_alias_head=at_alias_head && head_is_name,
        ~alias_kind=head_kind,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        head,
        m,
      );
    let param_ctx =
      List.fold_left(
        ~f=
          (ctx, param) =>
            switch (TPat.tyvar_of_utpat(param)) {
            | Some(name) =>
              Ctx.extend_tvar(
                ctx,
                {
                  name,
                  in_term: name,
                  id: TPat.rep_id(param),
                  written_at: TPat.place_of_name(param),
                  kind: Abstract,
                  typ_kind: TypKind.Type,
                },
              )
            | None => ctx
            },
        ~init=ctx,
        params,
      );
    let duplicate_binders = TPat.duplicate_binders(params);
    let (m, co_ctxs) =
      List.fold_map(
        params,
        ~init=m,
        ~f=(m, param) => {
          let (info, m) =
            utpat_to_info_map(
              ~pending,
              ~only_type,
              ~ctx=param_ctx,
              ~ancestors=ancestors_inclusive,
              ~duplicate_binders,
              param,
              m,
            );
          (m, info.co_ctx);
        },
      );
    add(~co_ctx=CoCtx.union([head.co_ctx, ...co_ctxs]), m);
  | Tuple(tps) =>
    /* `Tuple` is a binder list for `Poly`/`TypFun`/`TypAbs`/`Rec`.
       Each element is a single binder; recurse with each extending
       a local tvar context so siblings see each other as abstract
       type parameters. */
    let elt_ctx =
      List.fold_left(
        ~f=
          (ctx, tp) =>
            switch (TPat.tyvar_of_utpat(tp)) {
            | Some(name) =>
              Ctx.extend_tvar(
                ctx,
                {
                  name,
                  in_term: name,
                  id: TPat.rep_id(tp),
                  written_at: TPat.place_of_name(tp),
                  kind: Abstract,
                  typ_kind: TypKind.Type,
                },
              )
            | None => ctx
            },
        ~init=ctx,
        tps,
      );
    let duplicate_binders = TPat.duplicate_binders(tps);
    let (m, co_ctxs) =
      List.fold_map(
        tps,
        ~init=m,
        ~f=(m, tp) => {
          let (info, m) =
            utpat_to_info_map(
              ~pending,
              ~only_type,
              ~ctx=elt_ctx,
              ~ancestors=ancestors_inclusive,
              ~duplicate_binders,
              tp,
              m,
            );
          (m, info.co_ctx);
        },
      );
    add(~co_ctx=CoCtx.union(co_ctxs), m);
  | Nonrec(inner)
  | Parens(inner) =>
    /* `Parens` is transparent — propagate `at_alias_head` and `alias_kind`
       so e.g. `type (T(a)) = …` recognizes the inner `T(a)` as an alias
       head with the right kind. */
    let (inner, m) =
      utpat_to_info_map(
        ~pending,
        ~only_type,
        ~at_alias_head,
        ~alias_kind?,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        ~duplicate_binders,
        inner,
        m,
      );
    add(~co_ctx=inner.co_ctx, m);
  };
}
and variant_to_info_map =
    (
      ~only_type,
      ~ctx,
      ~ancestors,
      ~seen,
      ~ty_sum,
      (m, ctrs, closed, co_ctxs),
      uty: ConstructorMap.variant(Typ.t),
    ) => {
  open TypExpectation;
  let go = expects =>
    record_type(~only_type, ~ctx, ~ancestors, ~expects, ~seen);
  switch (uty) {
  | BadEntry(uty) =>
    let (info, m) = go(VariantExpected(Unique, ty_sum), uty, m);
    (
      m,
      ctrs,
      [ConstructorMap.BadEntry(info.ty), ...closed],
      [info.co_ctx, ...co_ctxs],
    );
  | Variant(ctr, ann, param) =>
    let m =
      go(
        ConstructorExpected(
          List.mem(ctrs, ctr, ~equal=String.equal) ? Duplicate : Unique,
          ty_sum,
        ),
        Grammar.typ({
          term: Var(TyVar.of_written(ctr)),
          annotation: IdTagged.IdTag.mk_internal(ann.ids),
        }),
        m,
      )
      |> snd;
    let (param, co_ctx, m) =
      switch (param) {
      | Some(param_ty) =>
        let (info, m) = go(TypeExpected, param_ty, m);
        (Some(info.ty), info.co_ctx, m);
      | None => (None, CoCtx.empty, m)
      };
    (
      m,
      [ctr, ...ctrs],
      [ConstructorMap.Variant(ctr, ann, param), ...closed],
      [co_ctx, ...co_ctxs],
    );
  };
}
and rul_to_info_map =
    (
      ~defining,
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      r: Rul.t,
      m: Map.t,
    )
    : (CoCtx.t, Any.t, Map.t) => {
  let part =
    any_to_info_map(~defining, ~only_type, ~ctx, ~ancestors, ~probe_ids);
  /* These are stranded rules. MakeTerm absorbs the others into Match. */
  switch (r.term) {
  | Rules(scrut, []) =>
    /* With no rule delimiters, only the scrutinee has syntax and an id.
       A synthetic multihole here would have no representative. */
    part(Exp(scrut), m)
  | Rules(scrut, rules) =>
    let tms =
      List.concat_map(rules, ~f=((p, e)) =>
        [Grammar.Pat(p), Grammar.Exp(e)]
      );
    part(
      Exp({
        term: MultiHole([Exp(scrut), ...tms]),
        annotation: r.annotation,
      }),
      m,
    );
  | MultiHole(tms) =>
    let (co_ctxs, _, m) =
      multi(~defining, ~only_type, ~ctx, ~ancestors, ~probe_ids, m, tms);
    (CoCtx.union(co_ctxs), Rul(r), m);
  | Invalid(_) => (CoCtx.empty, Rul(r), m)
  };
}
and mod_to_info_map =
    (
      ~defining,
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      m_term: Mod.t,
      m: Map.t,
    )
    : (CoCtx.t, Any.t, Map.t) => {
  /* NOTE: This function is only used for module parts that are not properly positioned in modules.
     Properly positioned module parts are handled in the module cases of exp_to_info_map. */
  let ids = IdTagged.(own_ids(ids(m_term)));
  let cls = Cls.Mod(Mod.cls_of_term(m_term.term));
  let add_mod_info = m =>
    add_info(
      ids,
      InfoMod({
        id: IdTagged.rep_id(m_term),
        user_term: m_term,
        cls,
        sort: Mod,
        ctx,
        ancestors,
        marks: [],
        ty: None,
        co_ctx: CoCtx.empty,
        scope_co_ctx: CoCtx.empty,
      }),
      m,
    );
  let part =
    any_to_info_map(~defining, ~only_type, ~ctx, ~ancestors, ~probe_ids);
  switch (m_term.term) {
  | Invalid(_)
  | EmptyHole => (CoCtx.empty, Mod(m_term), add_mod_info(m))
  | MultiHole(tms) =>
    let (co_ctxs, _, m) =
      multi(~defining, ~only_type, ~ctx, ~ancestors, ~probe_ids, m, tms);
    (CoCtx.union(co_ctxs), Mod(m_term), add_mod_info(m));
  | ModLet(p, e)
  | ModRenamed(_, p, e) =>
    let (co_ctx_e, _, m) = part(Exp(e), m);
    let (co_ctx_p, _, m) = part(Pat(p), m);
    (CoCtx.union([co_ctx_e, co_ctx_p]), Mod(m_term), add_mod_info(m));
  | ModType(tp, t) =>
    let (d, m) =
      type_decl_to_info_map(
        ~only_type,
        ~ctx,
        ~ancestors,
        ~decl=TypeDecl.resolve(ctx, tp, t),
        tp,
        t,
        m,
      );
    (d.co_ctx, Mod(m_term), add_mod_info(m));
  | ModExp(e) =>
    /* Its expression's info is the item's: they share ids. */
    let (co_ctx, _, m) = part(Exp(e), m);
    (co_ctx, Mod(m_term), m);
  | ModuleMod(mp, e) =>
    let (co_ctx_mp, _, m) = part(MPat(mp), m);
    let (co_ctx_e, _, m) = part(Exp(e), m);
    (CoCtx.union([co_ctx_mp, co_ctx_e]), Mod(m_term), add_mod_info(m));
  | ModVal(_, e) =>
    let (co_ctx, _, m) = part(Exp(e), m);
    (co_ctx, Mod(m_term), add_mod_info(m));
  };
}
/* The declaration `type tpat = def` where [ctx] is in scope, in an expression,
   a module or a signature alike: its head and its definition.
   [decl] is what it means there (TypeDecl.resolve). */
and type_decl_to_info_map =
    (
      ~seen=?,
      ~only_type,
      ~ctx,
      ~ancestors,
      ~decl: option(TypeDecl.t),
      tpat: TPat.t,
      def: Typ.t,
      m: Map.t,
    )
    : (type_declared, Map.t) => {
  let head = (~alias_kind, ~definition_marks=?, m) =>
    utpat_to_info_map(
      ~only_type,
      ~at_alias_head=true,
      ~alias_kind,
      ~ctx,
      ~ancestors,
      ~definition_marks?,
      TPat.to_written(tpat),
      m,
    );
  switch (decl) {
  | Some(decl) when !Ctx.is_base_typ(decl.written) =>
    let (head, m) =
      head(
        ~alias_kind=decl.kind,
        ~definition_marks=
          decl.is_contractive
            ? [] : [TypOnlyItself(TyVar.written(decl.name))],
        m,
      );

    /* The definition as resolved, where the alias and any head parameters
       bind themselves, so the info names each binder as [decl.typ] does. */
    let (def_info, m) =
      resolved_utyp_to_info_map(
        ~seen=?
          Option.map(
            seen,
            ~f=
              under_names([
                decl.name,
                ...List.concat_map(decl.params, ~f=TPat.tyvars_of),
              ]),
          ),
        ~only_type,
        ~ctx=TypeDecl.bind_in_def(decl),
        ~ancestors,
        ~expects=TypExpectation.AnyKindExpected,
        decl.def,
        m,
      );
    let ctx_alias = TypeDecl.bind(ctx, decl);
    /* Report an alias that needs its own entries at the definition. */
    let m =
      mark_own_entries(
        m,
        decl.def,
        Lazy.force(decl.needs_entries_of_itself),
      );
    let m =
      decl.circle
        ? append_mark_typ(
            m,
            decl.def,
            [
              TypEntryDependsOnItself(
                Typ.temp(Var(decl.previous ? decl.written : decl.name)),
              ),
            ],
          )
          |> Option.value(~default=m)
        : m;

    (
      {
        bound: Some(decl),
        ctx_scope: TypeDecl.bind_constructors(ctx_alias, decl),
        def_info,
        co_ctx: CoCtx.union([head.co_ctx, def_info.co_ctx]),
      },
      m,
    );
  /* A base type's name is not an alias's: it is marked, and binds nothing. The
     parameters of such a head are still those of the definition. */
  | Some(_)
  | None =>
    let params =
      TPat.alias_head(tpat)
      |> Option.value_map(~default=[], ~f=((_, _, params)) => params);
    let ctx_def =
      List.fold_left(params, ~init=ctx, ~f=(ctx, param) =>
        Typ.bind_tpat_abstract(~site=true, ~skip_base=true, ctx, param) |> fst
      );
    let (def_info, m) =
      utyp_to_info_map(
        ~only_type,
        ~ctx=ctx_def,
        ~ancestors,
        ~expects=TypExpectation.AnyKindExpected,
        def,
        m,
      );
    let (head, m) =
      head(
        ~alias_kind=
          TypKind.arrows(
            List.map(params, ~f=_ => TypKind.Type),
            def_info.typ_kind,
          ),
        m,
      );
    (
      {
        bound: None,
        ctx_scope: ctx,
        def_info,
        co_ctx: CoCtx.union([head.co_ctx, def_info.co_ctx]),
      },
      m,
    );
  };
}
and sig_to_info_map =
    (
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      ~marks: list(Mark.t)=[],
      ~member: option(Sig.member)=None,
      ~scope: option(TypeDecl.sig_item_scope)=None,
      ~seen: option(typ_infos)=?,
      s_term: Sig.t,
      m: Map.t,
    )
    : (CoCtx.t, Any.t, Map.t) => {
  /* ctx is where the item is written: in a signature, the type members
     before it are in scope. [scope] is how the signature read it. */
  let ids = IdTagged.(own_ids(ids(s_term)));
  let cls = Cls.Sig(Sig.cls_of_term(s_term.term));
  let own_marks: list(Mark.t) =
    switch (s_term.term) {
    | Invalid(token) => [BadToken(token)]
    /* A broken operator has its own tile. A wrapper for a single
       stray term is derived, so the error belongs to that term. */
    | MultiHole([_]) when Option.is_none(s_term.annotation.lexeme) => []
    | MultiHole(_) => [IsMulti]
    | EmptyHole
    | SigHole(_)
    | SigLet(_)
    | SigType(_, _)
    | SigModule(_) => []
    };
  let info =
    Info.InfoSig({
      id: IdTagged.rep_id(s_term),
      user_term: s_term,
      cls,
      sort: Sig,
      ctx,
      ancestors,
      marks: own_marks @ marks,
      member,
    });
  let add_sig_info = add_info(ids, info);
  let ancestors = [IdTagged.rep_id(s_term), ...ancestors];
  switch (s_term.term) {
  | Invalid(_) => (CoCtx.empty, Sig(s_term), add_sig_info(m))
  | SigHole(_)
  | EmptyHole => (CoCtx.empty, Sig(s_term), add_sig_info(m))
  | MultiHole(tms) =>
    let (co_ctxs, _, m) =
      multi(~defining=[], ~only_type, ~ctx, ~ancestors, ~probe_ids, m, tms);
    /* Mark what stands beside an item, e.g. `B : T` in `module A B : T`.
       The item keeps its own marks. */
    let mark = (tm: Any.t): Mark.t =>
      switch (tm) {
      | Typ(_) => TypParseFailure
      | TPat(_) => TPatNotAVar(Other)
      | Exp(_)
      | Pat(_)
      | Rul(_)
      | Mod(_)
      | Sig(_)
      | Hyp(_)
      | MPat(_)
      | Label(_)
      | Drv(_)
      | Any () => IsMulti
      };
    let m =
      switch (own_marks, tms) {
      | ([], [tm]) => append_mark_any(m, tm, [mark(tm)])
      | _ => m
      };
    (CoCtx.union(co_ctxs), Sig(s_term), add_sig_info(m));
  | SigLet(p) =>
    let (co_ctx, m) =
      signature_pattern(
        ~seen?,
        ~only_type,
        ~ctx,
        ~ancestors,
        ~probe_ids,
        p,
        m,
      );
    (co_ctx, Sig(s_term), add_sig_info(m));
  | SigType(tp, None) =>
    let (head, m) =
      utpat_to_info_map(
        ~only_type,
        ~ctx,
        ~ancestors,
        ~at_alias_head=!TPat.explicit_nonrec(tp),
        ~alias_kind=Sig.hidden_kind(snd(Typ.head_and_params(tp))),
        TPat.to_written(tp),
        m,
      );
    (head.co_ctx, Sig(s_term), add_sig_info(m));
  | SigType(tp, Some(t)) =>
    let decl =
      switch (scope) {
      | Some(scope) => scope.decl
      | None => TypeDecl.resolve(ctx, tp, t)
      };
    let (d, m) =
      type_decl_to_info_map(
        ~seen?,
        ~only_type,
        ~ctx,
        ~ancestors,
        ~decl,
        tp,
        t,
        m,
      );
    (d.co_ctx, Sig(s_term), add_sig_info(m));
  | SigModule(mp) =>
    let (co_ctx, _, m) =
      mpat_to_info_map(
        ~seen?,
        ~in_signature=true,
        ~only_type,
        ~ctx,
        ~ancestors,
        ~probe_ids,
        mp,
        m,
      );
    (co_ctx, Sig(s_term), add_sig_info(m));
  };
}
/* A signature declares a single name, even when it declares a function.
   Keep the one error at that name, alongside errors in its parts. */
and signature_pattern =
    (~seen=?, ~only_type, ~ctx, ~ancestors, ~probe_ids, p, m) => {
  let name = Pat.unannotated(p);
  let not_a_name = Sig.not_a_name(name);
  let (info, _, m) =
    upat_to_info_map(
      ~seen,
      ~only_type,
      ~is_synswitch=false,
      ~not_a_name,
      /* A signature names a binding without a body to use it. */
      ~warn_unused=false,
      ~co_ctx=CoCtx.empty,
      ~ancestors,
      ~ctx,
      ~probe_ids,
      p,
      m,
    );
  let m = not_a_name ? set_marks_pat(m, name, [ExpectedSignatureName]) : m;
  (info.typ_co_ctx, m);
}
/* A module's name, with its type or without, is checked as the pattern it is
   (MPat.to_pat), and shown as a module's name, with that pattern's marks. */
and mpat_to_info_map =
    (
      ~seen=?,
      ~in_signature=false,
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      mp_term: MPat.t,
      m: Map.t,
    )
    : (CoCtx.t, Any.t, Map.t) => {
  let (co_ctx, m) =
    signature_pattern(
      ~seen?,
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids,
      MPat.to_pat(mp_term),
      m,
    );
  let rec show_as_name = (~ancestors, mp: MPat.t, m) => {
    let m =
      switch (mp.term) {
      | Arguments(inner, _)
      | TypeParams(inner, _)
      | Asc(inner, _) =>
        show_as_name(
          ~ancestors=[IdTagged.rep_id(mp), ...ancestors],
          inner,
          m,
        )
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | Var(_) => m
      };
    add_info(
      IdTagged.(own_ids(ids(mp))),
      InfoMPat({
        in_signature,
        id: IdTagged.rep_id(mp),
        user_term: mp,
        cls: MPat(MPat.cls_of_term(mp.term)),
        sort: MPat,
        ctx,
        ancestors,
        marks:
          Id.Map.find(m, IdTagged.rep_id(mp))
          |> Option.value_map(~default=[], ~f=Info.marks_of),
      }),
      m,
    );
  };
  (co_ctx, MPat(mp_term), show_as_name(~ancestors, mp_term, m));
}
/* The label of a tuple's entry, with the error that only its tuple can see
   (LabeledTupleStaticsHelpers.check_label) */
and entry_label_to_info_map =
    (
      ~defining,
      ~only_type,
      ~pending: Written.t=ref(None),
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      ~expected_labels,
      ~is_repeated,
      l: Label.t,
      m: Map.t,
    )
    : (CoCtx.t, Label.t, Map.t) =>
  label_to_info_map(
    ~defining,
    ~pending,
    ~only_type,
    ~ctx,
    ~ancestors,
    ~probe_ids,
    ~marks=
      LabeledTupleStaticsHelpers.check_label(
        ~expected_labels,
        ~is_repeated,
        l,
      ),
    l,
    m,
  )
/* ~marks are the errors only the label's context can see, like a label
   the analyzed type doesn't have. ~cls is for one that names a member of a
   module. */
and label_to_info_map =
    (
      ~defining,
      ~only_type,
      ~pending: Written.t=ref(None),
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      ~marks as context_marks: list(Mark.t)=[],
      ~dot_labels: lazy_t(list(string))=lazy([]),
      ~labels_to_apply: lazy_t(list(string))=lazy([]),
      ~cls: option(Cls.t)=?,
      l: Label.t,
      m: Map.t,
    )
    : (CoCtx.t, Label.t, Map.t) => {
  let (co_ctx, l_elab, marks, m): (CoCtx.t, Label.t, list(Mark.t), Map.t) =
    switch (l.term) {
    | Label(_)
    | ExplicitNonlabel
    | EmptyHole => (CoCtx.empty, l, [], m)
    | Invalid(token) => (CoCtx.empty, l, [BadToken(token)], m)
    | MultiHole(_) when only_type => (CoCtx.empty, l, [IsMulti], m)
    | MultiHole(tms) =>
      /* A malformed label stays one, around its terms' elaborations. */
      let (co_ctxs, tms_elab, m) =
        multi(
          ~defining,
          ~only_type,
          ~ctx,
          ~ancestors=[Label.rep_id(l), ...ancestors],
          ~probe_ids,
          Written.publish(pending, m),
          tms,
        );
      /* A term where a label belongs, e.g. `x + y` left of `=`, is marked
         on its own tiles */
      let m =
        List.fold(tms, ~init=m, ~f=(m, tm) =>
          append_mark_any(m, tm, [BadLabel(tm)])
        );
      (
        CoCtx.union(co_ctxs),
        {
          ...l,
          term: MultiHole(tms_elab),
        },
        [IsMulti],
        m,
      );
    };
  let info =
    Info.InfoLabel({
      user_term: l,
      cls: Option.value(cls, ~default=Cls.Label(Label.cls_of_term(l.term))),
      ctx,
      ancestors,
      marks: marks @ context_marks,
      dot_labels,
      labels_to_apply,
    });
  switch (l.term) {
  /* The multihole shares the ids of the term it holds, whose info owns
     those tiles and carries the BadLabel */
  | MultiHole(_) => (
      co_ctx,
      l_elab,
      add_missing_info(IdTagged.ids(l), info, m),
    )
  | Label(_)
  | ExplicitNonlabel
  | EmptyHole
  | Invalid(_) => (
      co_ctx,
      l_elab,
      Written.put(pending, IdTagged.ids(l), info, m),
    )
  };
}
and hyp_to_info_map =
    (
      ~defining,
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      h: Hyp.t,
      m: Map.t,
    )
    : (CoCtx.t, Hyp.t, Map.t) => {
  /* A misplaced pattern can carry an annotation. Keep its spelling for
     the editor and its resolved type in the elaboration. */
  let (co_ctx, elab, marks, m): (CoCtx.t, Hyp.t, list(Mark.t), Map.t) =
    switch (h.term) {
    | EmptyHole
    | Var(_) => (CoCtx.empty, h, [], m)
    | Invalid(token) => (CoCtx.empty, h, [BadToken(token)], m)
    | MultiHole(tms) =>
      let (co_ctxs, tms_elab, m) =
        multi(
          ~defining,
          ~only_type,
          ~ctx,
          ~ancestors=[Hyp.rep_id(h), ...ancestors],
          ~probe_ids,
          m,
          tms,
        );
      (
        CoCtx.union(co_ctxs),
        {
          ...h,
          term: MultiHole(tms_elab),
        },
        /* The info below takes the place of the pattern's own, as the two
           share their ids. What is no pattern yet keeps its own error, or is
           a hole. */
        Hyp.is_unfinished(h)
          ? Map.lookup(Hyp.rep_id(h), m)
            |> Option.value_map(~default=[], ~f=Info.marks_of)
          : [ExpectedTheoremName],
        m,
      );
    };
  let info =
    Info.InfoHyp({
      id: Hyp.rep_id(h),
      user_term: h,
      cls: Hyp(Hyp.cls_of_term(h.term)),
      ctx,
      ancestors,
      marks,
    });
  (co_ctx, elab, add_info(IdTagged.ids(h), info, m));
};

/* Only a rule knows that what it goes to is applied, or written at a type. */
let root =
  uexp_to_info_map(
    ~defining=[],
    ~plain_scope=None,
    ~ap_head=Unapplied,
    ~guide=None,
    ~ana_written=false,
    ~settling=Unsettled,
  );

let uexp_to_info_map = root(~pass=None, ~result=false);

/* Outside of a let's passes, every info is wanted. The other arguments say
   where in a rule a pattern stands: outside, it stands on its own. */
[@for_tests]
let upat_to_info_map =
  upat_to_info_map(
    ~defining=[],
    ~only_type=false,
    ~under_ascription=false,
    ~is_of_value=false,
    ~modules=ModuleNames.empty,
    ~from_call=false,
    ~ap_head=Unapplied,
    ~cast_variables=false,
    ~at_binder=[],
    ~is_param=false,
    ~not_a_name=false,
    ~probe_ids=Id.Map.empty,
    ~warn_unused=true,
    ~list_pass=Refine,
    ~seen=None,
  );
[@for_tests]
let utyp_to_info_map = utyp_to_info_map(~seen=?None, ~only_type=false);

let check_program = (~pass, (ana, ctx, e, probe_ids)) => {
  TypHash.start_over();
  /* A type from outside names bindings as a program would. */
  let ana = Typ.resolve_vars(ctx, ana);
  let (_, elab, m) =
    root(
      ~pass,
      ~result=Typ.is_syn(ana),
      ~ana,
      ~ctx,
      ~ancestors=[],
      ~probe_ids,
      e,
      Id.Map.empty,
    );
  let (m, cache) =
    switch (pass) {
    | None => (m, None)
    | Some(pass) =>
      let (m, cache) = DefinitionWalk.finish(~probe_ids, pass, m);
      (m, Some(cache));
    };
  /* Some syntax nodes carry multiple equivalent ids (e.g. shard ids).
     Only the node's own tiles are aliases. A copied binder also
     remembers its source, which has no tile here. */
  let m_ref = ref(m);
  Exp.each_tag(
    ({ ids, _ }) =>
      switch (IdTagged.own_ids(ids)) {
      | []
      | [_] => ()
      | [_, _, ..._] as ids =>
        List.find_map(ids, ~f=Id.Map.find(m_ref^))
        |> Option.iter(~f=info =>
             m_ref := add_missing_info(ids, info, m_ref^)
           )
      },
    e,
  );
  (m_ref^, elab, cache);
};
let mk_uncached = key => {
  let (m, elab, _) = check_program(~pass=None, key);
  (m, elab);
};

type cache = DefinitionWalk.cache;
let incremental = (~ana=syn, ~probe_ids=Id.Map.empty, ~previous, ctx, e) => {
  let pass = DefinitionWalk.start(~previous, ~probe_ids);
  let key = (ana, ctx, e, probe_ids);
  switch (check_program(~pass=Some(pass), key)) {
  | (m, elab, cache) => (m, elab, Option.value_exn(cache))
  | exception DefinitionWalk.Overlap =>
    let (m, elab) = mk_uncached(key);
    (m, elab, DefinitionWalk.empty(probe_ids));
  };
};

/* Polymorphic compare and hash take 0.0 and -0.0 as equal, so a key holding
   a zero float literal (in `ana`, `ctx` or `e`) must also be told apart by
   `FloatLitBits.of_key`, the bits of every float literal: else an
   id-preserving edit 0.0 -> -0.0 (in the program, or in a hole or
   context binding) would hit the cache and return the old elaboration.

   `of_key` walks the whole key, builtins ctx included, so running it on
   every call made each memo hit cost a walk (a caret move re-running
   statics on an unchanged program went from a hash and a compare to a full
   traversal). So there is one cache, keyed on the plain polymorphic key,
   and the walk runs once, on a miss, to record whether the key holds a
   zero literal at all. Only zero presence needs to agree across
   compare-equal keys: equal keys have float literals at the same positions,
   polymorphic compare tells those floats apart unless both are zeros or
   both NaNs, and `FloatUtil.bits` takes every NaN as one. (Only zero
   presence is claimed to agree, not the collected bit lists: compare-equal
   keys can collect different lists when their closure environments are
   shared differently.) So a zero-free key's cached
   result is right for every equal key, and a hit is a single lookup with
   no walk. A key with a zero literal stores the bits it was computed under
   with its result, and each call walks the key and reuses the result only
   if its bits are equal, else recomputes and replaces it. The cache holds
   at most one result per key class, so the total stays within the bounds
   below. */
type float_key =
  | NoSignedZero(Map.t, Exp.t)
  | SignedZero(ref((FloatLitBits.t, Map.t, Exp.t)));

let bits_equal = (a: FloatLitBits.t, b: FloatLitBits.t) =>
  List.equal(Int64.equal, a.bits, b.bits)
  && List.equal(Int.equal, a.envs, b.envs);

/* Set by `by_key` on a miss, only when the key holds a zero literal, so `mk`
   knows its cell is fresh (comparing it with the bits it was just computed
   under would be vacuous). Set after `mk_uncached` returns (which may
   re-enter `mk`), and reset to `false` by `mk` before `by_key` and when it
   consumes the flag. */
let missed = ref(false);

/* Give each tuple component its own hash budget: the default hash exhausts
   its budget on [ana] and [ctx] before reaching [e], putting every program
   under the same context in one bucket.

   An entry holds the info map of a whole program, some megabytes for a large
   one. Each edit revisits all the cells in a code exercise. Sixteen large
   entries fit the four distinct terms in CodeExercise.stitch_term plus
   twelve hidden bugs when each term has one key. Cycling through more
   distinct large keys can evict every entry before its next use. */
let by_key =
  BoundedMemo.by_size(
    ~hash=
      ((ana, ctx, e, probe_ids)) =>
        Stdlib.Hashtbl.(
          hash((hash(ana), hash(ctx), hash(e), hash(probe_ids)))
        ),
    ~small=128,
    ~large=16,
    ~is_large=
      (_, result) => {
        let m =
          switch (result) {
          | NoSignedZero(m, _) => m
          | SignedZero(cell) =>
            let (_, m, _) = cell^;
            m;
          };
        Id.Map.length(m) > 500;
      },
    ((ana, ctx, e, probe_ids)) => {
      let bits = FloatLitBits.of_key(~ana, ~ctx, e);
      let (m, elab) = mk_uncached((ana, ctx, e, probe_ids));
      FloatLitBits.has_signed_zero(bits)
        ? {
          missed := true;
          SignedZero(ref((bits, m, elab)));
        }
        : NoSignedZero(m, elab);
    },
  );

let mk =
    (
      ~ana=Typ.temp(Unknown(SynSwitch)),
      ~probe_ids=Id.Map.empty,
      core: CoreSettings.t,
      ctx,
      exp,
    ) =>
  core.statics
    ? switch (
        {
          missed := false;
          by_key((ana, ctx, exp, probe_ids));
        }
      ) {
      | NoSignedZero(m, elab) => (m, elab)
      | SignedZero(cell) =>
        let (cached_bits, m, elab) = cell^;
        missed^
          /* Just computed under this key's own bits. */
          ? {
            missed := false;
            (m, elab);
          }
          : {
            let bits = FloatLitBits.of_key(~ana, ~ctx, exp);
            if (bits_equal(bits, cached_bits)) {
              (m, elab);
            } else {
              let (m, elab) = mk_uncached((ana, ctx, exp, probe_ids));
              cell := (bits, m, elab);
              (m, elab);
            };
          };
      }
    : (Id.Map.empty, Exp.fresh(Tuple([])));

let whole = (~ana=syn, ~probe_ids=Id.Map.empty, ctx, exp) =>
  mk_uncached((ana, ctx, exp, probe_ids));
