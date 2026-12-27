/* STATICS.re

      This module determines the statics semantics of a program. This
      includes the type information and the elaboration for expressions
      and patterns.

   */

open Util;

/* The infos of the types gone through in one written type: of each object, by
   whether a type is expected (or one of any kind). See
   resolved_utyp_to_info_map. */
type typ_infos = TypWalk.visits(list((bool, Info.typ)));
include StaticsBase;
let add_info = Map.add_info;
let add_missing_info = Map.add_missing_info;

/* What is still bound after resolving a signature's members on their
   own. This value needs either a module path or a definition in scope.
   References bound by signatures inside it belong to those signatures. */
let unowned_member = ty => {
  let hidden = ref(None);
  ignore(
    Typ.map_member_refs(
      ~f=
        (member, t) => {
          switch (member.root) {
          | TypeRoot(name) when Option.is_none(hidden^) =>
            hidden := Some(name)
          | TypeRoot(_)
          | ValueRoot(_) => ()
          };
          t;
        },
      ty,
    ),
  );
  hidden^;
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
  | ProofObject(_)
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
let rec has_branch_of_unknown_type = (ctx: Ctx.t, m: Map.t, e: Exp.t): bool => {
  let is_unknown = (branch: Exp.t) =>
    switch (Map.lookup_exp(Exp.rep_id(branch), m)) {
    | Some({ elab_syn_ty, ctx, _ }) =>
      switch (Typ.tuple_type(MatchedTyp.head(ctx, elab_syn_ty))) {
      | MayBeTuple => true
      | Entries(_)
      | NoTuple => false
      }
    | None => false
    };
  List.exists(LabeledTupleStaticsHelpers.value_positions(e), ~f=branch =>
    is_unknown(branch) || has_branch_of_unknown_type(ctx, m, branch)
  );
};

/* `let p = def`, analyzed before the scope it binds over: see
   [uexp_to_info_map]'s `let_binding`. */
type let_binding = {
  p: Pat.t,
  def: Info.exp,
  def_elab: Exp.t,
  ty_p: Typ.t,
  ctx_scope: Ctx.t,
  /* The scope as it is where the pattern is bound at another type. */
  ctx_scope_at: Typ.t => Ctx.t,
  is_rec: bool,
  /* Whether the definition was checked against what a signature around it
     expects. */
  is_checked: bool,
  /* The type the pattern is ascribed, its open parts the definition's as it is
     written: one with an error has the type expected of it otherwise. */
  own_ty: Typ.t,
};

/* Of the members, by their items, that may be of the module's own type or of
   the signature's where the two define a type differently: whether each is of
   either. What is found on the first pass over a module goes for the modules in
   it too, so that a second pass, for its errors, is the only other one over any
   part, however deep (see binding_item). */
type settling =
  | Unsettled
  | Trying(ref(Id.Map.t(bool)))
  | Settled(Id.Map.t(bool));

/* A binding completed once its scope is analyzed: see `let_finish`. */
type let_finished = {
  p_ana: Info.pat,
  p_elab: Pat.t,
  def_elab: Exp.t,
  marks: list(Mark.t),
  co_ctx: CoCtx.t,
  probe_targets: SubexpProbeTargets.t,
};

/* `type T = def`, analyzed before the scope it binds over: see
   [type_decl_to_info_map]. */
type type_declared = {
  /* The declaration, unless its head names no alias. */
  bound: option(TypeDecl.t),
  ctx_scope: Ctx.t, /* binds the alias and its constructors */
  def_info: Info.typ,
  co_ctx: CoCtx.t,
};

/* The items of a module body checked in order: see [uexp_to_info_map]'s
   `Module` arm. */
type checked_items = {
  items: list(Mod.t),
  members: list(Sig.t), /* exported, each typed outside the module */
  checked: list(Var.t), /* value members checked against the signature on their item */
  /* type members defined otherwise than the signature declares */
  mismatched_types: list(Var.t),
  co_ctx: CoCtx.t,
  probe_targets: SubexpProbeTargets.t,
};

/* The type the function of an application is analyzed at. A constructor
   is analyzed at its entry in the expected sum, so its application
   localizes errors as a constructor's does. A capitalized name that a
   variable binds more recently than any constructor, as a module's name
   is, means that variable (see the Constructor arm), so it is analyzed as
   any function is: how a name is capitalized does not change its errors. */
let fn_ana = (ctx: Ctx.t, ana: Typ.t, fn: Exp.t): Typ.t => {
  let any_fn = Arrow(syn, syn) |> Typ.temp;
  let names_variable = name =>
    switch (Ctx.lookup_value(ctx, name)) {
    | Some(Variable(_)) => true
    | Some(Constructor(_))
    | None => false
    };
  switch (Exp.ctr_name(fn)) {
  | Some(name) when !names_variable(name) =>
    switch (ConstructorStaticsHelpers.ctr_ana_typ(ctx, ana, name)) {
    | Some(ty_ana) =>
      switch (MatchedTyp.arrow(ctx, ty_ana)) {
      | Some((ty1, ty2)) => Arrow(ty1, ty2) |> Typ.temp
      | None => any_fn
      }
    | None
        when
          Option.is_none(Ctx.lookup_ctr(ctx, name))
          && Option.is_some(
               Typ.readonly_definition(
                 ctx,
                 Typ.callee(Typ.weak_head_normalize(ctx, ana)),
               ),
             ) =>
      Arrow(syn, ana) |> Typ.temp
    | None => any_fn
    }
  | Some(_)
  | None => any_fn
  };
};

/* `cast` applied to `d`, of type `t`: the argument of a function, or an element
   of a list. `cast` can put its casts inside a tuple or parentheses, so in
   several places. in_program follows one, so this records them itself. */
let cast_in_program =
    (cast: (Exp.t, Typ.t) => Exp.t, d: Exp.t, t: Typ.t, m: Map.t)
    : (Exp.t, Map.t) => {
  let rec changed = (d: Exp.t): list(Exp.t) =>
    switch (d.term) {
    | Parens(inner)
    | Projector(_, inner) => [d, ...changed(inner)]
    | Tuple(es) => [
        d,
        ...List.concat_map(es, ~f=e => changed(TupleEntry.value(e))),
      ]
    /* ascribe_parts goes into these only: any other term is as it was, or has
       the cast around it. */
    | _ => []
    };
  let casted = cast(d, t);
  (casted, phys_equal(casted, d) ? m : record_program(changed(casted), m));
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
  | Let(p, def, _) => of_binding(p, def)
  | Module(items) =>
    List.concat_map(items, ~f=(item: Mod.t) =>
      switch (item.term) {
      | ModLet(_, p, def)
      | ModRenamed(_, p, def) => of_binding(p, def)
      | ModuleMod(_, mp, def) => of_binding(MPat.to_pat(mp), def)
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
  | Theorem(_)
  | ProofObject(_)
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
  elab_syn_ty: ana,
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
      uexp_to_info_map(~ctx, ~ancestors, ~probe_ids, e, m);
    (co_ctx, Exp(elab), m);
  | Pat(p) =>
    let (info, elab, m) =
      upat_to_info_map(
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
  | Rul(r) => rul_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, r, m)
  | Mod(m_term) =>
    mod_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, m_term, m)
  | Sig(s_term) =>
    sig_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, s_term, m)
  | MPat(mp_term) =>
    mpat_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, mp_term, m)
  | Label(l) =>
    let (co_ctx, l, m) =
      label_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, l, m);
    (co_ctx, Label(l), m);
  | Any () => (CoCtx.empty, Any(), m)
  }
and multi =
    (
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      m,
      tms,
    )
    : (list(CoCtx.t), list(Any.t), Map.t) => {
  let (m, results) =
    List.fold_map(
      tms,
      ~init=m,
      ~f=(m, any) => {
        let (co_ctx, any_elab, m) =
          any_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, any, m);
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
    let info = DrvInfo.derived(drv, ~ancestors, ~sort);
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
        |> Option.map(~f=({ typ, _ }: Ctx.var_entry) =>
             Typ.weak_head_normalize(ctx, typ)
           );
      switch (typ) {
      | Some({ term: DrvQuoteTy(s), _ }) when DrvSort.equal(sort, s) =>
        m |> add(info)
      | Some({ term: Unknown(_), _ }) => m |> add(info)
      | Some(typ) =>
        m
        |> add({
             ...info,
             status: InHole(VarNoJoin(sort, typ)),
           })
      | None =>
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
    (
      ~ctx: Ctx.t,
      ~ana=syn,
      ~is_in_filter=false,
      /* Whether this is what is applied: a constructor there needs no cast
         to its own type (ascribe_constructor). */
      ~is_ap_head=false,
      /* Whether the caller reads nothing but the type this gives UEXP. The
         co_ctx, elaboration and infos may then lack those of the parts that
         are left out (see parts_type_ignores), or come from an earlier pass
         over a definition than the final one (see Let). Leaving this out is
         always right, and only costs time. */
      ~only_type=false,
      /* Whether ana is written at UEXP, as S is in `(UEXP : S)`. Then a module
         may have more members than S (ModuleHelpers.at_written_signature). */
      ~ana_written=false,
      ~result=false,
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
  let scope = ImplicitQuantification.enter(scope, uexp);
  let go =
    uexp_to_info_map_core(
      ~is_in_filter,
      ~ana_written,
      ~result,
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
  | None => go(~ctx, ~ana, ~is_ap_head, uexp, m)
  | Some((wrapped, chain)) =>
    /* An implicit `typfun` (ImplicitQuantification): analyze the wrapper,
       whose body is [uexp]. The user's term stands for the wrapper, so its
       info reports the wrapper's types and the context they are read in; the
       rest (marks, context, its own elaboration) stays the body's. */
    let (info, elab, m) = go(~ctx, ~ana, ~chain, wrapped, m);
    /* A mismatch is the body's, and marked there: the wrapper, which
       nothing shows, keeps none. One that the body does not have is shown on
       it: an item of a module that binds another number of types than its
       signature's line. */
    let m =
      Map.replace_exp(
        Exp.rep_id(wrapped),
        {
          ...info,
          marks: [],
        },
        m,
      );
    switch (Map.lookup_exp(Exp.rep_id(uexp), m)) {
    | Some(inner) =>
      let shown: Info.exp = {
        ...inner,
        typ_ctx: info.typ_ctx,
        ana: info.ana,
        syn_ty: info.syn_ty,
        elab_syn_ty: info.elab_syn_ty,
        marks: inner.marks @ info.marks,
        message: info.message,
      };
      let m = add_info(Exp.info_ids(uexp), InfoExp(shown), m);
      /* What is around this has the wrapper in it, with the names and the
         probes that the wrapper has. */
      (
        {
          ...shown,
          elab_term: elab,
          co_ctx: info.co_ctx,
          probe_targets: info.probe_targets,
        },
        elab,
        m,
      );
    | None => (info, elab, m)
    };
  };
}
and uexp_to_info_map_core =
    (
      ~ctx: Ctx.t,
      ~ana,
      ~ana_written=false,
      ~result=false,
      ~settling,
      ~is_in_filter,
      ~is_ap_head=false,
      ~only_type: bool,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit),
      ~scope,
      ~chain=ImplicitQuantification.empty_chain,
      uexp: Exp.t,
      m: Map.t,
    )
    : (Info.exp, Exp.t, Map.t) => {
  let ids = Exp.info_ids(uexp);
  let (term, rewrap) = Exp.unwrap(uexp);
  let leaves_out_at_ana: leaves_out = ana_written ? At_signature : Nothing;
  /* [ty] without the members that ana does not list, if some are left out and
     it then fits. */
  let without_others =
      (~self=() => None, ~leaves_out: leaves_out, ~ctx, ~ana, ty) =>
    switch (leaves_out) {
    | Nothing => None
    | At_signature =>
      ModuleHelpers.at_written_signature(~self=?self(), ctx, ~ana, ty)
    | If_written_out({ has_hole }) =>
      ModuleHelpers.at_written_signature(~has_hole, ctx, ~ana, ty)
    };
  let add =
      (
        ~user_term=uexp,
        ~elab_term as program_term: Exp.t,
        /* The casts that the rule puts around that, outermost first */
        ~casts: Exp.t => list(Exp.t)=_ => [],
        ~elab_syn_ty: Typ.t,
        ~syn_ty=elab_syn_ty,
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
    let (elab_syn_ty, syn_ty, met) =
      switch (met, leaves_out) {
      | (None, Nothing) =>
        switch (ModuleHelpers.argument_type(ctx, m, user_term, elab_syn_ty)) {
        | Some(named) => (named, named, Typ.meet(ctx, ana, named))
        | None => (elab_syn_ty, syn_ty, met)
        }
      | (Some(_), _)
      | (None, At_signature | If_written_out(_)) => (
          elab_syn_ty,
          syn_ty,
          met,
        )
      };
    let coerced =
      Option.is_none(met)
        ? without_others(
            ~self=() => ModuleHelpers.path_of(ctx, m, user_term),
            ~leaves_out,
            ~ctx,
            ~ana,
            elab_syn_ty,
          )
        : None;
    let casts = casts(program_term);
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
    let found =
      switch (met, leaves_out) {
      | (None, If_written_out({ has_hole })) =>
        ModuleHelpers.narrowed(~has_hole, ctx, ~ana, elab_syn_ty)
      | (None, At_signature | Nothing)
      | (Some(_), _) => elab_syn_ty
      };
    let mismatch =
      expectation_mismatch_mark(~written_size?, ~met, ana, found);
    let marks =
      switch (mismatch) {
      | None => marks
      | Some(_) when !mark_mismatch => marks
      /* Beside any other marks: the node settles on ana either way, so a
         mismatch left out here would be reported nowhere. */
      | Some(error) =>
        let view = ty => {
          open OptUtil.Syntax;
          let* (owner, name, _) = Typ.hidden_path(ctx, ty);
          let* root = Typ.long_path_root(owner);
          let+ entry = Ctx.lookup_var_named(ctx, root);
          (root, name, entry.sealed_from, entry.typ);
        };
        let exposed =
          Util.OptUtil.Syntax.(
            let* wanted = Typ.head_sig(ctx, ana);
            let* actual = Typ.head_sig(ctx, elab_syn_ty);
            let have = Sig.members(Sig.items(actual));
            List.find_map(
              Sig.members(Sig.items(wanted)),
              ~f=
                fun
                | Type(name, Visible(def))
                    when Option.is_some(Sig.patterns(have, name)) => {
                    /* A second view may use the original path. The failure
                       of some other member does not make this an exposure. */
                    let fits =
                      Option.value_map(
                        ModuleHelpers.path_of(ctx, m, user_term),
                        ~default=Typ.is_unknown(Typ.strip_wrappers(def)),
                        ~f=path =>
                        Typ.is_consistent(
                          ctx,
                          def,
                          Typ.project(path, [name]),
                        )
                      );
                    fits ? None : Some(name);
                  }
                | Type(_)
                | Val(_) => None,
            )
          );
        switch (view(ana), view(elab_syn_ty)) {
        | _ when Option.is_some(exposed) => [
            Mark.HiddenType(ExposedReadonly(Option.value_exn(exposed))),
            ...marks,
          ]
        | (Some((x, _, _, _)), Some((y, _, _, _)))
            when
              !TyVar.equal(x, y)
              && String.equal(
                   Typ.pretty_print(ana),
                   Typ.pretty_print(elab_syn_ty),
                 ) => [
            Mark.HiddenType(
              Shadowed(Typ.pretty_print(ana), TyVar.written(x)),
            ),
            ...marks,
          ]
        | (
            Some((_, name, Some(source), a)),
            Some((_, label, Some(other), b)),
          )
            when
              String.equal(name, label)
              && Typ.fast_equal(source, other)
              && !Typ.equal_up_to_aliases(ctx, a, b) => [
            Mark.HiddenType(SeparateViews(name, Typ.pretty_print(source))),
            ...marks,
          ]
        /* All other mismatches use the ordinary type comparison. */
        | _ => marks @ [error]
        };
      };
    let message =
      Option.value_or_thunk(message, ~default=() =>
        Typ.is_syn_switch(ana)
          ? Message.Exp(Default)
          : {
            let met =
              phys_equal(syn_ty, elab_syn_ty)
                ? met : Typ.meet(ctx, ana, syn_ty);
            Message.Exp(Common(syn_ana_ok_common(~met, ana, syn_ty)));
          }
      );
    /* INVARIANT: the type recorded is the one the elaboration has. A rule gives
       both, and builds the type from those of the parts, as they are. Here only
       can the node settle on another, and then the elaboration is cast to it.
       A rule that says more than it built has a value go on under a type it
       knows nothing of. test/statics/Test_Statics_ElabTypes.re checks this.

       The type is the rule's, unless it fails ana (marked here): then ana, so
       the failure goes no further up. A synthetic ana, such as a function
       position's, leaves the rule's type as it is. */
    let settled =
      switch (mismatch, met) {
      | (Some(_), _) when !Typ.is_syn_plus(ana) => Some(ana)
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
      | None =>
        switch (
          at_unknown(ctx, ~ana, with_casts(program_term, casts), elab_syn_ty)
        ) {
        | Some((ty, casted)) => (
            ty,
            add_cast(_ => casted, program_term, casts),
          )
        | None => (elab_syn_ty, casts)
        }
      };
    let elab_term = with_casts(program_term, casts);
    let self_id = Exp.rep_id(user_term);
    let probe_targets =
      SubexpProbeTargets.add_self(
        ~is_probed=Id.Map.mem(probe_ids, self_id),
        ~captures=() => List.map(VarMap.to_list(co_ctx), ~f=fst),
        self_id,
        probe_targets,
      );
    let info: Info.exp = {
      cls,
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
  /* A binding and a module member use the same rule when the path
     that owns a hidden type would be lost. */
  let mark_escape = (~inner, m, target: option(Any.t), (path, root)) => {
    let escape = (term, path, root) =>
      append_mark_any(
        m,
        term,
        [
          HiddenType(Escapes(Typ.pretty_print(path), TyVar.written(root))),
        ],
      );
    switch (target) {
    | Some(Exp(e)) =>
      /* A returned function can close over a call. At its result the
         module may still have a local name, e.g. s for make(o). */
      let rec result = e =>
        switch (ModuleNames.result_of(e)) {
        | { term: Fun(_, body, _, _) | TypFun(_, body, _), _ } =>
          result(body)
        | e => e
        };
      let at = result(e);
      let (path, root) =
        switch (Map.lookup_exp(Exp.rep_id(at), m)) {
        | Some({ ctx, elab_syn_ty: local, _ })
            when Typ.equal_up_to_aliases(ctx, local, path) =>
          switch (Typ.long_path_root(local)) {
          | Some(x) when !Typ.is_bound(inner, x) => (local, x)
          | _ => (path, root)
          }
        | _ => (path, root)
        };
      escape(Exp(at), path, root);
    | Some(term) => escape(term, path, root)
    | None =>
      append_mark_any(
        m,
        Typ(path),
        [
          HiddenType(
            Dependent(Typ.pretty_print(path), TyVar.written(root)),
          ),
        ],
      )
    };
  };
  /* A single exit for the result of a binding. The type walk knows which
     roots end here and which still have names. Mark the expression giving
     the type, once, even if it occurs more than once in the result. */
  let closing = (~inner, ~final=false, ~at: option(Any.t)=?, close, m) => {
    let escaped = ref(None);
    let on_hidden = path =>
      if (!final && Option.is_none(escaped^)) {
        escaped := Some(path);
      };
    let ty = close(on_hidden);
    let m =
      switch (escaped^) {
      | Some(path) => mark_escape(~inner, m, at, path)
      | None => m
      };
    (ty, m, Option.is_some(escaped^));
  };
  let leaving = (~inner, ~final=false, ~body=?, ty, m) =>
    closing(
      ~inner,
      ~final,
      ~at=?Option.map(body, ~f=(e): Any.t => Exp(e)),
      on_hidden => Typ.leave_scope(~on_hidden, ~inner, ~outer=ctx, ty),
      m,
    );
  /* Whether [add] finds that an expression of type [ty] fits ana. */
  let fits = (~leaves_out=leaves_out_at_ana, ty) =>
    Typ.is_consistent(ctx, ana, ty)
    || Option.is_some(without_others(~leaves_out, ~ctx, ~ana, ty));
  let ancestors_inclusive = [Exp.rep_id(uexp)] @ ancestors;
  // Deliberately shadowed so there's no risk of using it by mistake. Nothing
  // reads it, which is the point, so it is exempt from the unused warning.
  [@warning "-26"]
  let ancestors = ();
  let ignored = only_type ? parts_type_ignores(ctx, uexp) : [];
  let result_child = result ? ModuleNames.result_child(uexp) : None;
  let go =
      (
        ~ctx=ctx,
        ~ana=syn,
        ~is_in_filter=is_in_filter,
        ~is_ap_head=false,
        ~only_type=only_type,
        ~ana_written=false,
        ~settling=settling,
        ~ancestors=ancestors_inclusive,
        ~own_tvars=[],
        ~scope=scope,
        ~chain=ImplicitQuantification.empty_chain,
        uexp: Exp.t,
        m: Map.t,
      )
      : (Info.exp, Exp.t, Map.t) =>
    List.exists(ignored, ~f=phys_equal(uexp))
      ? (ignored_info(~ctx, ~ana, ~ancestors, uexp), uexp, m)
      : uexp_to_info_map(
          ~ctx,
          ~ana,
          ~is_in_filter,
          ~is_ap_head,
          ~only_type,
          ~ana_written,
          ~result=Option.exists(result_child, ~f=phys_equal(uexp)),
          ~settling,
          ~ancestors,
          ~probe_ids,
          ~own_tvars,
          ~scope,
          ~chain,
          uexp,
          m,
        );
  let map_m_go = (m, anas, es) => {
    let (pairs, m) =
      map_m2(
        (ana, e, m) =>
          go(~ana, e, m) |> (((e, elab, m)) => ((e, elab), m)),
        anas,
        es,
        m,
      );
    (List.unzip(pairs), m);
  };
  let go_pat =
    upat_to_info_map(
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
        ~ana=?,
        p,
      )
      : (Info.pat, Map.t) => {
    let (info, _, m) =
      upat_to_info_map(
        ~only_type=true,
        ~ctx,
        ~ancestors,
        ~probe_ids,
        ~is_synswitch,
        ~is_param,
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
  /* `let p = def` before the scope it binds over is analyzed. The
     definition is analyzed against the pattern's own type, the parts the
     pattern leaves open taken from [expectation], the signature's on the
     binding when it is a module item. [ctx_scope] binds the pattern
     at [ty_p], the definition's type met with that expectation. */
  let let_binding =
      (
        ~ctx,
        ~ancestors=ancestors_inclusive,
        ~expectation: option(ModuleHelpers.pat_expectation)=None,
        ~settling=settling,
        p: Pat.t,
        def: Exp.t,
        m,
      )
      : (let_binding, Map.t) => {
    let written_def = def;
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
    let around_is_written = ana_written && Option.is_some(ana_pat);
    let go =
      go(
        ~ancestors,
        ~settling,
        ~ana_written=is_ascribed || around_is_written,
      );
    /* `let x : a -> a = …` quantifies the annotation over `a`, and
       `let f = fun (x : a) -> …` the definition. */
    let (p, own_tvars) = ImplicitQuantification.quantify_pat(~ctx, ~def, p);
    let go_def =
      go(
        ~own_tvars,
        ~scope=ImplicitQuantification.(annotate(ctx, written_type(p), def)),
      );
    let binder_info = binder_info(~ctx, ~ancestors);
    /* Some(n) when the definition is function-shaped: n functions for
       the n variables the pattern binds. Only then can it be recursive. */
    let fn_vars =
      switch (Pat.get_num_of_vars(p), Exp.get_num_of_functions(def)) {
      | (Some(num_vars), Some(num_fns))
          when num_vars != 0 && num_vars == num_fns =>
        Some(num_vars)
      | (Some(_), Some(_))
      | (None, _)
      | (_, None) => None
      };
    let fn_shaped = Option.is_some(fn_vars);
    let is_recursive = (syn: Typ.t) =>
      switch (fn_vars) {
      | None => false
      | Some(num_vars) =>
        let norm = MatchedTyp.head(ctx, syn);
        let arrow_like = t => Typ.is_arrow_like(MatchedTyp.head(ctx, t));
        switch (norm |> Typ.term_of) {
        | Prod(syns) when List.length(syns) == num_vars =>
          syns
          |> List.for_all(~f=entry => arrow_like(TupleEntry.value(entry)))
        /* Any other type is that of a single definition, which is
           recursive if it is a function, whatever form its type has. */
        | _ => num_vars == 1 && arrow_like(norm)
        };
      };
    let p_syn = binder_info(~is_synswitch=true, ~ana=syn, p);
    let p_syn_ty = Typ.leave_scope(~inner=p_syn.ctx, ~outer=ctx, p_syn.ty);
    /* A module in one that is written out may itself be ascribed a signature with
       more members than the one around expects of it. It has them in the body
       around it, which leaves them out. */
    let ana_pat =
      Option.filter(ana_pat, ~f=expected =>
        !is_ascribed
        || Typ.is_consistent(ctx, expected, p_syn_ty)
        || Option.is_none(
             ModuleHelpers.at_written_signature(
               ~is_inside=true,
               ctx,
               ~ana=expected,
               p_syn_ty,
             ),
           )
      );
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
         every mention (it leaves out uses in proof_object, in proof_of
         types and in the labels of patterns and types), so names_binders,
         which looks at the definition itself, must find none either.

       So the probe must run in full when it may be the final pass, and for
       its type alone when it may not. may_be_final guesses which. A wrong
       guess costs time only: reuse_probe is what decides. But a full probe
       that is then thrown away doubles the passes at every level of nesting,
       so whatever makes reuse_probe refuse must make may_be_final false.

       The probe starts from an empty info map, so that its map holds
       exactly the infos it added. */
    let names_binders =
      lazy({
        let bound = Pat.bound_vars(p);
        let is_bound = x => List.mem(bound, x, ~equal=String.equal);
        /* Most definitions do not have the names at all, which this one walk
           settles. It also finds the uses free_vars does not count: a
           module's name is written as a constructor, and a derivation quotes
           names (any derivation counts, whatever it quotes). */
        let has_name = ref(false);
        let has_other_use = ref(false);
        let f_exp = (continue, e: Exp.t) => {
          switch (e.term) {
          | Var(x) when is_bound(x) => has_name := true
          | Constructor(x, _) when is_bound(x) => has_other_use := true
          | DrvQuote(_) => has_other_use := true
          /* Every other form has a name in an expression inside, whatever
             forms there are. */
          | _ => ()
          };
          has_other_use^ ? e : continue(e);
        };
        /* A path of types in the definition may start at a binder. */
        let f_typ = (continue, ty: Typ.t) => {
          switch (ty.term) {
          | Var(x) when is_bound(TyVar.written(x)) => has_other_use := true
          /* Every other form has a name in a type or expression inside,
             whatever forms there are. */
          | _ => ()
          };
          has_other_use^ ? ty : continue(ty);
        };
        let f_any = (continue, any: Any.t) => {
          switch (any) {
          | Drv(_) => has_other_use := true
          | Exp(_)
          | Pat(_)
          | TPat(_)
          | Typ(_)
          | Rul(_)
          | Mod(_)
          | Sig(_)
          | MPat(_)
          | Label(_)
          | Any(_) => ()
          };
          continue(any);
        };
        ignore(Exp.map_term(~f_exp, ~f_typ, ~f_any, def));
        has_other_use^
        || has_name^
        && List.exists(Exp.free_vars(def), ~f=is_bound);
      });
    let may_be_final =
      lazy(
        !Typ.has_unknown(p_syn_ty)
        && is_recursive(p_syn_ty)
        || !Lazy.force(names_binders)
      );
    let probe =
      lazy(
        go_def(
          ~ctx=p_syn.ctx,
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
          if (Typ.is_syn_switch(Typ.weak_head_normalize(ctx, def_ana))) {
            switch (Exp.strip_wrappers(def).term) {
            /* The type the probe would find, as the Asc rule gives it. */
            | Asc(_, ty) =>
              let (_, ty, _) =
                utyp_to_ty_and_info_map(
                  ~only_type=true,
                  ~ctx=p_syn.ctx,
                  ~ancestors,
                  ty,
                  Map.empty,
                );
              ty;
            /* The probe is right for every form, and only costs time. */
            | _ =>
              let (def_probe, _, _) = Lazy.force(probe);
              def_probe.elab_syn_ty;
            };
          } else {
            def_ana;
          };
        is_recursive(rec_check_ty);
      };
    /* The probe's analysis as if run in ONTO, the ctx of the final pass:
       every ctx it recorded has its tail p_syn.ctx swapped for ONTO,
       in time proportional to the definition's size. None if the
       final pass could differ, or an info cannot be repaired that way. */
    let reuse_probe = (onto: Ctx.t): option((Info.exp, Exp.t, Map.t)) => {
      open OptUtil.Syntax;
      let* (def_info, def_elab, m_def) =
        fn_shaped && Lazy.force(may_be_final)
          ? Some(Lazy.force(probe)) : None;
      /* Both ctxs are entries consed onto ctx's, so this stops there. */
      let rec same = (es: list(Ctx.entry), es': list(Ctx.entry)) =>
        phys_equal(es, es')
        || (
          switch (es, es') {
          | ([e, ...es], [e', ...es']) =>
            Poly.equal(e, e') && same(es, es')
          | ([], _)
          | (_, []) => false
          }
        );
      let same_binders = lazy(same(onto.entries, p_syn.ctx.entries));
      let mentions_binders =
        CoCtx.has_any(def_info.co_ctx, Pat.bound_vars(p))
        || Lazy.force(names_binders);
      let* () = !mentions_binders || Lazy.force(same_binders) ? Some() : None;
      let retail = Ctx.retail(~from=p_syn.ctx, ~onto);
      let* m =
        Id.Map.fold(
          m_def,
          ~init=Some(m),
          ~f=(~key as id, ~data as info, m) => {
            let* m = m;
            let+ info = Info.map_ctx(retail, info);
            Id.Map.set(m, ~key=id, ~data=info);
          },
        );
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
        let (def_base, def_base_elab, _) = Lazy.force(probe);
        /* A path through a recursive call can refer to the provisional
           binding itself. Read it before giving the name its inferred
           type, or its result would have to project from itself. */
        let probe_ty =
          Typ.leave_scope(~inner=p_syn.ctx, ~outer=ctx, def_base.elab_syn_ty);
        /* Analyze pattern to incorporate def type into ctx */
        let def_ctx = binder_info(~ana=probe_ty, p).ctx;
        switch (
          only_type
            ? Some((def_base, def_base_elab, m)) : reuse_probe(def_ctx)
        ) {
        | Some((def, def_elab, m)) =>
          /* Where the probe is reused, pass 2 would give its type, so
             ana_ty_fn would pick def_ana, and pass 3 would repeat it. */
          (def, def_elab, probe_ty, m)
        | None =>
          let (def_base2, _, _) =
            go_def(~ctx=def_ctx, ~ana=def_ana, ~only_type=true, def, m);
          let ana_ty_fn = ((ty_fn1, ty_fn2), ty_p) => {
            Typ.is_syn_switch(ty_p) && !Typ.equal(ty_fn1, ty_fn2)
              ? ty_fn1 : ty_p;
          };
          let ana =
            switch (
              (probe_ty |> Typ.term_of, def_base2.elab_syn_ty |> Typ.term_of),
              def_ana |> Typ.term_of,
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
              ana_ty_fn((probe_ty, def_base2.elab_syn_ty), def_ana)
            };
          let (def, def_elab, m) = go_def(~ctx=def_ctx, ~ana, def, m);
          (def, def_elab, probe_ty, m);
        };
      };
    let ty_p =
      switch (ana_pat) {
      | None => def_ty
      | Some(expected) =>
        Typ.meet(ctx, expected, def_ty) |> Option.value(~default=expected)
      };
    let ctx_scope_at = ty => {
      let (p_scope, m_scope) = binder_infos(~ctx, ~ancestors, ~ana=ty, p);
      ModuleNames.note(
        ~ctx,
        ~scope=p_scope.ctx,
        ~declared,
        (p, m_scope),
        (written_def, m),
      );
    };
    (
      {
        p,
        def,
        def_elab,
        ty_p,
        ctx_scope: ctx_scope_at(ty_p),
        ctx_scope_at,
        is_rec,
        is_checked: Option.is_some(ana_pat),
        own_ty: Typ.match_synswitch(p_syn_ty, def.syn_ty),
      },
      m,
    );
  };
  /* The binding completed once its scope, of co-context [scope_co_ctx], is
     analyzed: the pattern as bound over it, and the definition as a fixpoint
     where it is recursive. */
  let let_finish =
      (~ctx, ~ancestors=ancestors_inclusive, b: let_binding, ~scope_co_ctx, m)
      : (let_finished, Map.t) => {
    let (p_ana, p_elab, m) =
      upat_to_info_map(
        ~only_type,
        ~ctx,
        ~ancestors,
        ~probe_ids,
        ~is_synswitch=false,
        ~co_ctx=scope_co_ctx,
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
          Coverage.check(
            ~ctx,
            [p_constraint],
            Typ.normalize(p_ana.ctx, p_ana.ty),
          );
        switch (exhaustiveness) {
        | Exhaustive => []
        | Inexhaustive(unseen_pattern) => [
            Mark.InexhaustiveMatch([], unseen_pattern),
          ]
        };
      };
    let scope_co_ctx = CoCtx.mk(ctx, p_ana.ctx, scope_co_ctx);
    let requires_fixf =
      b.is_rec
      && CoCtx.has_any(
           CoCtx.union([b.def.co_ctx, scope_co_ctx, p_ana.typ_co_ctx]),
           Pat.bound_vars(b.p),
         );
    /* A fixpoint binds the pattern in its definition too, so the names
       the definition uses recursively are not free in the let. */
    let co_ctx =
      CoCtx.union([
        requires_fixf ? CoCtx.mk(ctx, p_ana.ctx, b.def.co_ctx) : b.def.co_ctx,
        scope_co_ctx,
        p_ana.typ_co_ctx,
      ]);
    let (def_elab, m) =
      if (!requires_fixf) {
        in_program(Exp.add_name(Pat.get_var(b.p)), b.def_elab, m);
      } else {
        let to_fixpoint = def_elab => {
          let def_elab =
            def_elab
            |> Exp.add_name(Option.map(~f=s => s ++ "+", Pat.get_var(b.p)));
          /* Give the fixpoint the function's surface id (which IS in
           * info_map, so it gets a cache entry), and give the inner Fun a
           * derived id (which isn't in info_map, but that's fine — the
           * FixF's cache entry subsumes it). This makes the function->closure
           * evaluation itself a reusable computation: on a second run with
           * an unrelated edit, reuse_check at the FixF id short-circuits
           * before the FixF unwrap, so no fresh substitution ids are
           * introduced into the cached closure value. */
          let fun_id = Exp.rep_id(def_elab);
          let def_elab = IdTagged.fresh_deterministic(fun_id, def_elab.term);
          /* `fix` types itself from its binder, so the binder says the type of
             each name, and the body is cast to that type: checked again, or
             unrolled by a step, the fixpoint keeps it. */
          let fix_ty = binder_typ(ctx, m, b.ty_p, p_elab);
          let p_fix = cast_param(ctx, p_elab, fix_ty);
          let def_elab =
            ascribe(ctx, Some(fix_ty), def_elab, b.def.elab_syn_ty);
          IdTagged.mk_internal(
            [fun_id],
            FixF(p_fix, def_elab, None): Exp.term,
          );
        };
        /* The fixpoint binds the names that the function uses recursively. A
           probe at this id samples where they are not bound yet. So they go
           from the names of the expression itself too. */
        let without_bound = CoCtx.mk(ctx, p_ana.ctx);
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
        in_program(
          ~probe_targets=p_ana.probe_targets,
          to_fixpoint,
          b.def_elab,
          m,
        );
      };
    (
      {
        p_ana,
        p_elab,
        def_elab,
        marks,
        co_ctx,
        probe_targets:
          SubexpProbeTargets.union_all([
            p_ana.probe_targets,
            b.def.probe_targets,
          ]),
      },
      m,
    );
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
    /* The tuple takes the ids of [e], so [e] in it needs ids of its own. */
    let original = Exp.fresh(Exp.term_of(uexp));
    let (entry, entry_elab, m) = go(~ana=entry_ty, original, m);
    /* The cursor is on [e] as written, whose marks are those of the entry.
       They are recorded on [ids] below, and not also on the synthetic copy. */
    let m =
      Map.replace_exp(
        Exp.rep_id(original),
        {
          ...entry,
          marks: [],
          warnings: [],
        },
        m,
      );
    let entry = {
      ...entry,
      user_term: uexp,
    };
    let value =
      List.fold_right(inner_labels, ~init=entry_elab, ~f=(l, value) =>
        Tuple([TupleEntry.labeled(l, value)]) |> Exp.fresh
      );
    let singleton_type = value_ty =>
      List.fold_right([l, ...inner_labels], ~init=value_ty, ~f=(l, ty) =>
        Prod([Typ.labeled_entry(l, ty)]) |> Typ.temp
      );
    let (info, elab, m) =
      add(
        ~elab_term=Tuple([TupleEntry.labeled(l, value)]) |> rewrap,
        ~elab_syn_ty=singleton_type(entry.elab_syn_ty),
        ~syn_ty=singleton_type(entry.syn_ty),
        ~message=entry.message,
        ~co_ctx=entry.co_ctx,
        ~probe_targets=entry.probe_targets,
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
    /* The cursor is on [e] as written: the info there is that of the innermost
       entry, with the lift that the inspector tells of. */
    let rec innermost = (entry: Info.exp): Info.exp =>
      switch (entry.label_inference) {
      | Some(SingletonLabelInference({ pre_labeled_info, _ })) =>
        innermost(pre_labeled_info)
      | Some(MultiLabelInference(_))
      | None => entry
      };
    let written = {
      ...innermost(entry),
      user_term: uexp,
      label_inference: info.label_inference,
    };
    (info, elab, Map.replace_exp(Exp.rep_id(uexp), written, m));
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

  // HACK: we use the co-context to check for unused variables in surrounding
  // pattern bindings, but we don't want unused variable warnings to appear
  // when there are holes present in the binding scopes. so if we detect a
  // a hole in this expression, we add a "$hole" entry to the co-context
  // that gets bubbled up to the relevant bindings and is checked for in the
  // warning logic.
  let hole_co_ctx =
    CoCtx.singleton(
      "$hole",
      Exp.rep_id(uexp),
      Unknown(Internal) |> Typ.temp,
    );

  // This is the case where we aren't a singleton labeled tuple
  let default_case = () => {
    switch (term) {
    | Closure(env, e) =>
      // TODO: implement closure type checking properly - see how dynamic type assignment does it
      let (e, e_elab, m) = go(~ana, e, m);
      add(
        ~elab_term=Closure(env, e_elab) |> rewrap,
        ~elab_syn_ty=e.elab_syn_ty,
        ~syn_ty=e.syn_ty,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | MultiHole(tms) =>
      /* Elaborate MultiHole as right-associative Seq through all Exp children;
       * non-Exp children still get info-mapped but are dropped from elaboration. */
      let (m, results) =
        List.fold_map(tms, ~init=m, ~f=(m, any: Any.t) =>
          switch (any) {
          | Exp(e) =>
            let (e_info, e_elab, m) = go(~ana=syn, e, m);
            (m, (e_info.co_ctx, Some((e_info.probe_targets, e_elab))));
          | Pat(_)
          | Typ(_)
          | TPat(_)
          | Rul(_)
          | Drv(_)
          | Mod(_)
          | Sig(_)
          | MPat(_)
          | Label(_)
          | Any(_) =>
            let (co_ctx, _any_elab, m) =
              any_to_info_map(
                ~only_type,
                ~ctx,
                ~ancestors=ancestors_inclusive,
                ~probe_ids,
                any,
                m,
              );
            (m, (co_ctx, None));
          }
        );
      let exp_co_ctxs = List.map(results, ~f=fst);
      let (exp_probe_targets, exp_elabs) =
        List.unzip(List.filter_map(results, ~f=snd));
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
      let marks =
        switch (uexp.annotation.lexeme, tms) {
        | (Some("private"), _) => [Mark.HiddenType(MisplacedPrivate)]
        | (Some("readonly"), _) => [Mark.HiddenType(MisplacedReadonly)]
        /* A misplaced prefix is diagnosed on the word below. */
        | (_, [Exp({ term: Var("private" | "readonly"), _ }), Exp(_)]) =>
          []
        | _ => [Mark.IsMulti]
        };
      add(
        ~elab_term,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks,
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
      let misfit = !fits(t_ty);
      let (marked_in_type, m) =
        misfit
          ? MisfitAscription.mark(ctx, ~ann=t.user_term, ~ana, m)
          : (false, m);
      add(
        ~elab_term=Asc(e_elab, embedded_typ(ctx, t_ty)) |> rewrap,
        ~elab_syn_ty=t_ty,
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
        ~co_ctx=hole_co_ctx,
        m,
      )
    | EmptyHole =>
      add(
        ~elab_term=EmptyHole |> rewrap,
        ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
        ~marks=[],
        ~co_ctx=hole_co_ctx,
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
        ~co_ctx=CoCtx.singleton(name, Exp.rep_id(uexp), ana),
        m,
      );
    | ListLit((es, elem_ty)) =>
      let ids = List.map(~f=Exp.rep_id, es);
      let inner_ana_ty = MatchedTyp.list_tolerant(ctx, ana);
      let anas = List.init(List.length(es), ~f=_ => inner_ana_ty);
      let ((es, es_elabs), m) = map_m_go(m, anas, es);
      let syn_tys = List.map(~f=(e: Info.exp) => e.elab_syn_ty, es);
      let meet_ty =
        Typ.meet_all(
          /* A value's list says what its elements were cast to. */
          ~empty=
            settled_elem_typ(ctx, elem_ty)
            |> Option.value(~default=Unknown(Internal) |> Typ.temp),
          ctx,
          syn_tys,
        );
      let meet_ty =
        Option.first_some(meet_ty, carried_elem_typ(ctx, elem_ty, syn_tys));
      /* Checked against `[t]`, a literal is a list of `t` where it is
         written: its elements are cast to `t` and it carries `t`. Elements
         inconsistent with `t` keep their own meet, so the marks stay on
         them. */
      let meet_ty =
        switch (meet_ty) {
        | Some(ty) when !Typ.is_unknown(inner_ana_ty) =>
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
      let list_syn_ty =
        List(
          meet_syn_types(
            ctx,
            ~settled=
              Option.value(meet_ty, ~default=Unknown(Internal) |> Typ.temp),
            List.map(~f=(e: Info.exp) => e.syn_ty, es),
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
      let (hd, hd_elab, m) = go(~ana=head_ana_ty, hd, m);
      /* The head's elab syn type is the element type: it is already settled
         against the element-level ana. Beside the term it is read in ctx, and
         keeps its names; the term holds it expanded (embedded_typ), one object
         for all the cells of a list. A term elaborated before has its element
         type already, as a list literal does. */
      let recorded = carried_elem_typ(ctx, elem_ty, [hd.elab_syn_ty]);
      let elem_ty =
        Option.value_or_thunk(recorded, ~default=() =>
          Typ.all_ids_temp(hd.elab_syn_ty)
        );
      let tail_ana_ty = Typ.match_synswitch(ana, List(elem_ty) |> Typ.temp);
      let (tl, tl_elab, m) = go(~ana=tail_ana_ty, tl, m);
      /* Of the names of the head's type, those that the tail's has too. */
      let inner_elab_syn_ty =
        Option.value_or_thunk(recorded, ~default=() =>
          MatchedTyp.list_tolerant(ctx, tl.elab_syn_ty)
          |> Typ.called_as(ctx, elem_ty)
          |> Typ.all_ids_temp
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
        ~syn_ty=
          List(
            meet_syn_types(
              ctx,
              ~settled=inner_elab_syn_ty,
              [hd.syn_ty, MatchedTyp.list_tolerant(ctx, tl.syn_ty)],
            ),
          )
          |> Typ.temp,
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
      let (e1, e1_elab, m) = go(~ana=inner_ana_ty, e1, m);
      let (e2, e2_elab, m) = go(~ana=inner_ana_ty, e2, m);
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
          ~elab_syn_ty=List(elem_ty) |> Typ.temp,
          ~syn_ty,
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

      let (syn_v, marks_v) =
        /* A newer constructor of this name does not hide the variable: a module
           reads its members by such names, also a module M beside
           type T = + M + B. */
        switch (Ctx.lookup_var(ctx, name)) {
        | Some({ typ, _ }) => (typ, [])
        | None when String.equal(name, "private") => (
            SynTy.unknown_internal(),
            [Mark.HiddenType(MisplacedPrivate)],
          )
        | None when String.equal(name, "readonly") => (
            SynTy.unknown_internal(),
            [Mark.HiddenType(MisplacedReadonly)],
          )
        | None => (SynTy.unknown_internal(), [Mark.Free(name)])
        };
      add(
        ~elab_term=Var(name) |> rewrap,
        ~elab_syn_ty=syn_v,
        ~marks=marks_v,
        ~co_ctx,
        m,
      );
    | DynamicErrorHole(e, err) =>
      let (e, e_elab, m) = go(~ana, e, m);
      add(
        ~elab_term=DynamicErrorHole(e_elab, err) |> rewrap,
        ~elab_syn_ty=e.elab_syn_ty,
        ~syn_ty=e.syn_ty,
        ~marks=e.marks,
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | Parens(e) =>
      let (e, e_elab, m) = go(~ana, ~ana_written, ~is_ap_head, e, m);
      add(
        ~elab_term=Parens(e_elab) |> rewrap,
        ~elab_syn_ty=e.elab_syn_ty,
        ~syn_ty=e.syn_ty,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | Projector(data, e) =>
      let (e, e_elab, m) = go(~ana, ~ana_written, ~is_ap_head, e, m);
      add(
        ~elab_term=Projector(data, e_elab) |> rewrap,
        ~elab_syn_ty=e.elab_syn_ty,
        ~syn_ty=e.syn_ty,
        ~marks=[],
        ~co_ctx=e.co_ctx,
        ~probe_targets=e.probe_targets,
        m,
      );
    | UnOp(op, e) =>
      let op = Operators.replace_un_op(op, ctx.use_mode); // Replace op if necessary due to `use`
      /* A numeric negation takes its kind from ana, else from its operand, so
         `-1.5` is float negation. Only under an ambient mode: use_mode None
         means the term is already elaborated, and its kind decided. */
      let (op, peek) =
        switch (ctx.use_mode, op) {
        | (None, _)
        | (_, Bool(_)) => (op, None)
        | (Some(_), Int(_) | Nat(_) | Float(_) | SInt(_)) =>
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
        /* Whether functions are in them is asked of their types, so nothing is
           expected of them, not even `?`. */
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
            ~marks={
              let hidden = ref(None);
              let found =
                Typ.fun_in(~on_hidden=pair => hidden := Some(pair), ctx, ty);
              switch (hidden^, found) {
              | (Some((path, owner)), _) => [
                  Mark.HiddenType(
                    Compare(
                      Typ.pretty_print(path),
                      Option.value_map(
                        owner,
                        ~default="the signature",
                        ~f=Typ.pretty_print,
                      ),
                    ),
                  ),
                ]
              | (None, Some(found)) => [
                  CompareFun({
                    ty,
                    found,
                  }),
                ]
              | (None, None) => []
              };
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
        switch (Typ.tuple_type(MatchedTyp.head(ctx, t1.elab_syn_ty))) {
        | Entries(_)
        | MayBeTuple => m
        | NoTuple => append_mark_exp(m, e1, [TupleExtensionRequiresTuples])
        };
      let (t2, e2_elab, m) = go(e2, m);
      let m =
        switch (Typ.tuple_type(MatchedTyp.head(ctx, t2.elab_syn_ty))) {
        | Entries(_)
        | MayBeTuple => m
        | NoTuple => append_mark_exp(m, e2, [TupleExtensionRequiresTuples])
        };

      let co_ctx = CoCtx.union([t1.co_ctx, t2.co_ctx]);
      let probe_targets =
        SubexpProbeTargets.union_all([t1.probe_targets, t2.probe_targets]);
      let elab_term = TupleExtension(e1_elab, e2_elab) |> rewrap;
      let unknown = IdTagged.FreshGrammar.Typ.unknown(Internal);
      let elab_unknown = () => {
        let hide = (info: Info.exp, elab) =>
          at_unknown(ctx, ~ana=unknown, elab, info.elab_syn_ty)
          |> Option.value_map(~default=elab, ~f=snd);
        TupleExtension(hide(t1, e1_elab), hide(t2, e2_elab)) |> rewrap;
      };

      switch (
        Typ.tuple_type(MatchedTyp.head(ctx, t1.elab_syn_ty)),
        Typ.tuple_type(MatchedTyp.head(ctx, t2.elab_syn_ty)),
      ) {
      | (Entries(ts1), Entries(ts2)) =>
        let (elab_term, ty) =
          switch (Typ.product_extension(ts1, ts2)) {
          | Some(ty) => (elab_term, ty)
          | None => (elab_unknown(), unknown)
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
      let expected_labels =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana, es);
      let original_labels = List.map(~f=TupleEntry.known_label_name, es);
      /* A label hole could still be filled with a label inferred for another
         entry, which then has it only in its type. */
      let labels_known = !List.exists(es, ~f=TupleEntry.label_unknown);
      let first_labels = LabeledTupleStaticsHelpers.first_labels(es);
      let (inferred_es, ana_tys, fits_without_unexpected) =
        LabeledTupleStaticsHelpers.match_entries(
          ctx,
          ~expected_labels,
          ana,
          es,
        );
      let es = List.map(~f=snd, inferred_es);
      let new_labels =
        List.map(inferred_es, ~f=((inferred, e)) =>
          switch (TupleEntry.known_label_name(e)) {
          | Some(_) as label => label
          | None => inferred
          }
        );
      let duplicate_labels =
        LabeledTuple.get_duplicate_labels(TupleEntry.get_label, es);
      /* Each entry's type in the tuple's elab syn type and in its syn type:
         the same label on its value's elab syn type and syn type. */
      let (entry_infos, es_elab, m) =
        List.fold2_exn(
          ana_tys,
          inferred_es,
          ~init=([], [], m),
          ~f=((infos, elabs, m), ana, (inferred_label, entry)) => {
            let (value_info, value_elab, m) =
              go(~ana=TupleEntry.value(ana), TupleEntry.value(entry), m);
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
                  LabeledTupleStaticsHelpers.type_of_unlabeled(
                    TupleEntry.value(entry),
                  );
                (
                  type_of_unlabeled(value_info.elab_syn_ty),
                  type_of_unlabeled(value_info.syn_ty),
                );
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
                    CoCtx.empty,
                    m,
                  )
                | None => (
                    with_label(None),
                    Unlabeled(value_elab),
                    CoCtx.empty,
                    m,
                  )
                }
              | Labeled(eq, l, _) =>
                let marks =
                  LabeledTupleStaticsHelpers.check_label(
                    ~expected_labels,
                    ~first_labels,
                    l,
                  );
                let (label_co_ctx, l_elab, m) =
                  label_to_info_map(
                    ~only_type,
                    ~ctx,
                    ~ancestors=ancestors_inclusive,
                    ~probe_ids,
                    ~marks,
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
            );
          },
        );
      let (entry_infos, es_elab) = (
        List.rev(entry_infos),
        List.rev(es_elab),
      );
      let value_infos =
        List.map(~f=((value_info, _, _)) => value_info, entry_infos);
      let distinct = Typ.remove_duplicate_labels(~duplicate_labels);
      let elab_tys =
        distinct(
          List.map(~f=((_, (elab_ty, _), _)) => elab_ty, entry_infos),
        );
      let syn_tys =
        distinct(
          List.map(~f=((_, (_, syn_ty), _)) => syn_ty, entry_infos),
        );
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
              Prod(TupleEntry.with_values(es_elab, values) |> distinct)
              |> Typ.temp;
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
        /* The errors on its labels may already say why it does not fit. */
        ~mark_mismatch=
          !fits_without_unexpected
          && !
               LabeledTupleStaticsHelpers.repeats_explain_misfit(
                 ctx,
                 ~ana,
                 ~written=List.length(es),
                 ~distinct=List.length(elab_tys),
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
                  Exp.rep_id(TupleEntry.value(entry))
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
      let (info_e1, e1_elab, m) = go(~ana=syn, e1, m);
      let unknown = Unknown(Internal) |> Typ.temp;
      /* [labels] are the names that could stand on the right. */
      let dot =
          (
            ~cls: Exp.cls,
            ~label_cls=?,
            ~marks=[],
            ~message=?,
            ~label_marks,
            ~labels,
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
            ~only_type,
            ~ctx,
            ~ancestors=ancestors_inclusive,
            ~probe_ids,
            ~cls=?label_cls,
            ~marks=label_marks,
            ~dot_labels=labels,
            l,
            m,
          );
        add(
          ~cls=Cls.Exp(cls),
          ~elab_term=Dot(e1_elab, l_elab) |> rewrap,
          ~elab_syn_ty,
          ~marks,
          ~message?,
          ~co_ctx=CoCtx.union([info_e1.co_ctx, label_co_ctx]),
          ~probe_targets=info_e1.probe_targets,
          m,
        );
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
        let self =
          ModuleHelpers.path_of(ctx, m, info_e1.user_term)
          |> Option.filter(~f=path => Typ.path_has_signature(ctx, path));
        let (labels, find_value) = Typ.value_members(~self?, s);
        let (elab_syn_ty, label_marks, message) =
          switch (l.term) {
          | Label(name) =>
            switch (find_value(name)) {
            | Some(ty) => (ty, [], None)
            | None when ClosedSig.is_private(Sig.closed(s), name) =>
              let owner =
                Option.value_map(
                  self,
                  ~default="this module",
                  ~f=Typ.pretty_print,
                );
              (
                unknown,
                [Mark.HiddenType(PrivateMember(name, owner))],
                None,
              );
            | None when Sig.has_hole_item(Sig.items(s)) => (
                unknown,
                [],
                None,
              )
            | None =>
              let (mark: Mark.t, message: Message.exp) =
                Sig.has_type(Sig.members(Sig.items(s)), name)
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
              (unknown, [mark], Some(Message.Exp(message)));
            }
          | ExplicitNonlabel
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => (unknown, [], None)
          };
        let marks =
          switch (self) {
          | Some(_) => []
          | None =>
            Option.value_map(
              unowned_member(elab_syn_ty), ~default=[], ~f=name =>
              [Mark.HiddenType(Unnamed(name))]
            )
          };
        /* A nameless projection cannot supply a parameter type. */
        let elab_syn_ty = List.is_empty(marks) ? elab_syn_ty : unknown;
        dot(
          ~marks,
          ~cls=ModuleProjection,
          ~label_cls=Cls.Exp(ModuleMember),
          ~message?,
          ~label_marks,
          ~labels,
          elab_syn_ty,
        );
      | None =>
        /* `t.x`: the entry x of a tuple, or the column x of a list of
           tuples, at the type [projected] from the entry's. */
        let project = (ts, ~projected) => {
          let labels =
            List.filter_map(~f=Typ.match_tup_label, ts) |> List.map(~f=fst);
          let (elab_syn_ty, label_marks) =
            switch (l.term) {
            | Label(name) =>
              switch (Typ.project_type(ts, name)) {
              | Some(typ) => (projected(typ), [])
              | None => (unknown, [Mark.LabelNotFound(name, labels)])
              }
            | Invalid(_)
            | EmptyHole
            | MultiHole(_)
            | ExplicitNonlabel => (unknown, [])
            };
          dot(~cls=TupleProjection, ~label_marks, ~labels, elab_syn_ty);
        };
        let not_a_tuple = () =>
          dot(
            ~cls=Dot,
            ~marks=[DotOperatorRequiresTuple],
            ~label_marks=[],
            ~labels=[],
            unknown,
          );
        switch (MatchedTyp.head(ctx, info_e1.elab_syn_ty).term) {
        | Prod(ts) => project(ts, ~projected=Fun.id)
        | List(elem) =>
          switch (MatchedTyp.head(ctx, elem).term) {
          | Prod(ts) => project(ts, ~projected=typ => List(typ) |> Typ.fresh)
          | Unknown(_) =>
            dot(
              ~cls=TupleProjection,
              ~label_marks=[],
              ~labels=[],
              List(unknown) |> Typ.temp,
            )
          | Parens(_)
          | Projector(_)
          | Atom(_)
          | DrvQuoteTy(_)
          | Var(_)
          | List(_)
          | Arrow(_)
          | Sum(_)
          | TypAbs(_)
          | TypParamAp(_)
          | TypTuple(_)
          | Deferral
          | Label(_)
          | Rec(_)
          | Poly(_)
          | ProofOf(_)
          | ProdProjection(_)
          | ProdExtension(_)
          | Path(_)
          | TypeMember(_)
          | Sig(_) => not_a_tuple()
          }
        /* a hole may be filled with a tuple */
        | Unknown(_) =>
          dot(~cls=TupleProjection, ~label_marks=[], ~labels=[], unknown)
        | Parens(_)
        | Projector(_)
        | Atom(_)
        | DrvQuoteTy(_)
        | Var(_)
        | Arrow(_)
        | Sum(_)
        | TypAbs(_)
        | TypParamAp(_)
        | TypTuple(_)
        | Deferral
        | Label(_)
        | Rec(_)
        | Poly(_)
        | ProofOf(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | Path(_)
        | TypeMember(_)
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
            in_program(
              hint_elab =>
                {
                  ...hint_elab,
                  term: EmptyHole,
                },
              hint_elab,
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
    | Filter(Filter({ pat: cond, act }), body) =>
      let (cond, cond_elab, m) = go(~ana=syn, cond, m, ~is_in_filter=true);
      let (body, body_elab, m) = go(~ana, body, m);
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
      let (body, body_elab, m) = go(~ana, body, m);
      add(
        ~elab_term=Filter(Residue(i, act), body_elab) |> rewrap,
        ~elab_syn_ty=body.elab_syn_ty,
        ~syn_ty=body.syn_ty,
        ~marks=[],
        ~co_ctx=CoCtx.union([body.co_ctx]),
        ~probe_targets=body.probe_targets,
        m,
      );
    | Seq(e1, e2) =>
      let (e1, e1_elab, m) = go(~ana=syn, e1, m);
      let (e2, e2_elab, m) = go(~ana, e2, m);
      add(
        ~elab_term=Seq(e1_elab, e2_elab) |> rewrap,
        ~elab_syn_ty=e2.elab_syn_ty,
        ~syn_ty=e2.syn_ty,
        ~marks=[],
        ~co_ctx=CoCtx.union([e1.co_ctx, e2.co_ctx]),
        ~probe_targets=
          SubexpProbeTargets.union_all([e1.probe_targets, e2.probe_targets]),
        m,
      );
    | Constructor(ctr, ty) =>
      let (syn_res, marks_res) =
        ConstructorStaticsHelpers.syn_marks_ctr(ctx, ctr, ana, ty);
      /* Where elaboration has recorded a type, the constructor is known. */
      let stands_for =
        switch (ty) {
        | Some(Some(_)) => None
        | Some(None)
        | None => Ctx.lookup_value(ctx, ctr)
        };
      let blocked =
        switch (stands_for, marks_res) {
        | (None, [FreeConstructor(_)]) =>
          ConstructorStaticsHelpers.pattern_only(ctx, ctr, ana)
        | (Some(Variable({ typ, _ })), _)
            when is_ap_head && Typ.is_module(ctx, typ) =>
          ConstructorStaticsHelpers.pattern_only(ctx, ctr, ana)
        | _ => None
        };
      switch (marks_res, stands_for) {
      | _ when Option.is_some(blocked) =>
        add(
          ~elab_term=Constructor(ctr, Some(None)) |> rewrap,
          ~elab_syn_ty=syn_res,
          ~marks=[Option.value_exn(blocked)],
          ~mark_mismatch=false,
          ~co_ctx=CoCtx.empty,
          m,
        )
      /* A module, whose name is written as a constructor's is */
      | (_, Some(Variable({ typ, _ }))) =>
        let name = ctr;
        let co_ctx = CoCtx.singleton(name, Exp.rep_id(uexp), ana);
        let (info, elab_term, m) =
          add(
            ~elab_term=Var(name) |> rewrap,
            ~elab_syn_ty=typ,
            ~marks=[],
            ~co_ctx,
            m,
          );
        let m =
          add_info(
            ids,
            Info.InfoExp({
              ...info,
              cls: Exp(Var),
            }),
            m,
          );
        (info, elab_term, m);
      | ([FreeConstructor(_)], Some(Constructor(_)) | None) =>
        let elab_term = Constructor(ctr, Some(None)) |> rewrap;
        /* A free constructor's type is a placeholder: being free is what
           keeps it from fitting ana. */
        add(
          ~elab_term,
          ~elab_syn_ty=syn_res,
          ~marks=marks_res,
          ~mark_mismatch=false,
          ~co_ctx=CoCtx.empty,
          m,
        );
      /* Whatever else is marked, the name is a constructor. */
      | (_, Some(Constructor(_)) | None) =>
        let ctor_ty_for_ann = embedded_typ(ctx, syn_res) |> Typ.all_ids_temp;
        /* The annotation the elaborated `Constructor` carries:
           - Polymorphic ctx-schema constructors carry the schema
             *normalized* — a `Poly` whose body exposes the
             underlying `Rec`/`Sum` for every parameterized alias
             reference. Lets re-statics meet constructor
             annotations and ascriptions structurally even after
             `get_sum_constructors`/`unroll` produces
             `TypParamAp(Rec(…), Int)` residues from both sides.
           - Monomorphic constructors use `ctor_ty_for_ann`, which
             exposes their underlying `Sum` (and any hidden arrows
             inside variants) for `DHExp.ty_comparable`.
           - Prior explicit ascriptions (`ty = Some(Some(_))`) are
             preserved as-is. */
        let poly_schema =
          switch (ConstructorStaticsHelpers.lookup_ctr_for_ana(ctx, ctr, ana)) {
          | Some({ typ: { term: Poly(_), _ } as schema, _ }) =>
            Some(embedded_typ(ctx, schema) |> Typ.all_ids_temp)
          /* An alias without parameters: its constructors' types are not
             quantified (Ctx.quantify_params). */
          | Some(_)
          | None => None
          };
        let type_args =
          Option.is_none(ty)
            ? ConstructorStaticsHelpers.instantiation_args_for(ctx, ctr, ana)
            : [];
        let elab_term =
          switch (type_args) {
          | [] =>
            let annotation =
              switch (ty, poly_schema) {
              | (Some(Some(_)), _) => ctor_ty_for_ann
              | (_, Some(schema)) => schema
              | (_, None) => ctor_ty_for_ann
              };
            Constructor(ctr, Some(Some(annotation))) |> rewrap;
          | [_, ..._] =>
            let schema =
              switch (poly_schema) {
              | Some(schema) => schema
              | None => ctor_ty_for_ann
              };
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
                Constructor(ctr, Some(Some(schema))): Exp.term,
              ),
              elab_type_args,
            );
          };
        /* The type the annotation gives it, at the type arguments. add refines it
           by ana, which keeps names written there, `List(Int)`, for messages and
           for the surrounding `Ap` to pass on to nested constructors. */
        let syn_ty =
          ConstructorStaticsHelpers.exp_typ_of_syn(
            ctx,
            ctr,
            ana,
            ty,
            ~syn=syn_res,
          );
        add(
          ~elab_term,
          ~casts=d => is_ap_head ? [] : add_cast(ascribe_constructor, d, []),
          ~elab_syn_ty=syn_ty,
          ~refined_by_ana=true,
          ~marks=marks_res,
          ~co_ctx=CoCtx.empty,
          m,
        );
      };
    | Ap(dir, fn, arg) =>
      switch (Exp.strip_wrappers(fn).term) {
      | LivelitName(s) =>
        // refer to livelit context to find types
        switch (Ctx.lookup_livelit(ctx, s)) {
        | Some({ expansion_t, model_t, expand, _ }) =>
          let (fn, fn_elab, m) = go(~ana=expansion_t, fn, m);
          let (arg, arg_elab, m) = go(~ana=model_t, arg, m);

          // try to expand
          switch (expand(arg.user_term)) {
          | Some(expanded) =>
            let (info, elab, m) =
              add(
                ~elab_term=expanded,
                ~elab_syn_ty=expansion_t,
                ~marks=[],
                ~co_ctx=CoCtx.union([fn.co_ctx, arg.co_ctx]),
                ~probe_targets=
                  SubexpProbeTargets.union_all([
                    fn.probe_targets,
                    arg.probe_targets,
                  ]),
                m,
              );
            (
              info,
              elab,
              IdTagged.ids(expanded)
              |> add_missing_info(_, Info.InfoExp(info), m),
            );
          | None =>
            // if we can't expand, flag as improper model
            add(
              ~elab_term=Ap(dir, fn_elab, arg_elab) |> rewrap,
              ~elab_syn_ty=expansion_t,
              ~marks=[BadLivelitModel(expansion_t)],
              ~co_ctx=CoCtx.union([fn.co_ctx, arg.co_ctx]),
              ~probe_targets=
                SubexpProbeTargets.union_all([
                  fn.probe_targets,
                  arg.probe_targets,
                ]),
              m,
            )
          };

        | None =>
          let (fn, fn_elab, m) =
            go(~ana=Unknown(Internal) |> Typ.temp, fn, m);
          let (arg, arg_elab, m) =
            go(~ana=Unknown(Internal) |> Typ.temp, arg, m);
          add(
            ~elab_term=Ap(dir, fn_elab, arg_elab) |> rewrap,
            ~elab_syn_ty=Unknown(Internal) |> Typ.temp,
            ~marks=[],
            ~co_ctx=CoCtx.union([fn.co_ctx, arg.co_ctx]),
            ~probe_targets=
              SubexpProbeTargets.union_all([
                fn.probe_targets,
                arg.probe_targets,
              ]),
            m,
          );
        }
      | _ =>
        /* If this is a builtin with custom statics */
        let custom_statics = custom_statics_of_head(ctx, fn);

        let (fn, fn_elab, m) =
          go(~ana=fn_ana(ctx, ana, fn), ~is_ap_head=true, fn, m);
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
               let add = add;
             }),
            m,
            arg,
          )
        | None =>
          let (ty_in, ty_out) =
            MatchedTyp.arrow_tolerant(ctx, fn.elab_syn_ty);
          let (arg, arg_elab, m) = go(~ana=ty_in, arg, m);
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
          Id.is_nullary_ap_flag(IdTagged.ids(arg.user_term))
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
                ~marks=[],
                ~co_ctx=co_ap,
                ~probe_targets=probe_targets_ap,
                m,
              );
        };
      }
    | TypAp(fn, utyp) =>
      let typfn_ana = Poly(EmptyHole |> TPat.fresh, syn) |> Typ.temp;
      let (fn, fn_elab, m) = go(~ana=typfn_ana, ~is_ap_head=true, fn, m);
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
      let casts = d => is_ap_head ? [] : own_cast(d);
      let unknown = Unknown(Internal) |> Typ.temp;
      let (option_name, ty_body) =
        MatchedTyp.poly_pair_tolerant(ctx, fn.elab_syn_ty);
      /* `e@<T1, T2>` (a `TypTuple`) instantiates every binder of a
         multi-binder `poly a, b -> …` at once. On an arity mismatch the
         result is unknown, so the body's binders don't leak out. */
      let (casts, elab_syn_ty, marks) =
        switch (Typ.instantiate_poly(option_name, ty_body, arg_ty)) {
        | Ok(result) => (casts, result, [])
        | Error((binders, actual)) =>
          let expected = List.length(binders);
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
      add(
        ~elab_term,
        ~casts,
        ~elab_syn_ty,
        ~marks,
        ~co_ctx=CoCtx.union([fn.co_ctx, arg.co_ctx]),
        ~probe_targets=fn.probe_targets,
        m,
      );
    | DeferredAp(fn, args) =>
      /* If this is a builtin with custom statics */
      let custom_statics = custom_statics_of_head(ctx, fn);

      let (fn, fn_elab, m) = go(~ana=fn_ana(ctx, ana, fn), fn, m);
      let arg_values = List.map(~f=TupleEntry.value, args);
      let (ty_in, ty_out) = MatchedTyp.arrow_tolerant(ctx, fn.elab_syn_ty);
      let expected_labels =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ty_in, args);
      let first_labels = LabeledTupleStaticsHelpers.first_labels(args);
      /* The arguments with their labels elaborated */
      let ((label_co_ctxs, m), args) =
        List.fold_map(args, ~init=([], m), ~f=((co_ctxs, m), arg) =>
          switch (arg) {
          | Grammar.Labeled(eq, l, value) =>
            let marks =
              LabeledTupleStaticsHelpers.check_label(
                ~expected_labels,
                ~first_labels,
                l,
              );
            let (co_ctx, l_elab, m) =
              label_to_info_map(
                ~only_type,
                ~ctx,
                ~ancestors=ancestors_inclusive,
                ~probe_ids,
                ~marks,
                l,
                m,
              );
            (
              ([co_ctx, ...co_ctxs], m),
              Grammar.Labeled(eq, l_elab, value),
            );
          | Unlabeled(_) => ((co_ctxs, m), arg)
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
               let add = add;
             }),
            m,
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
            let (m, args_elabs) =
              List.fold_map(
                List.zip_exn(args_elabs, List.zip_exn(args_infos, ty_ins)),
                ~init=m,
                ~f=(m, (elab, (arg: Info.exp, ty_in))) => {
                  let (elab, m) =
                    Option.is_some(Exp.deferral_number(arg.user_term))
                      ? (elab, m)
                      : cast_in_program(
                          ascribe_argument(ctx, ty_in),
                          elab,
                          arg.elab_syn_ty,
                          m,
                        );
                  (m, elab);
                },
              );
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
                switch (arg, Typ.tuple_type(MatchedTyp.head(ctx, ty_in))) {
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
          ~co_ctx=e.co_ctx,
          ~ana=mode_pat,
          p,
          m,
        );
      let leave = Typ.leave_scope(~inner=p.ctx, ~outer=ctx);
      let (p_ty, m, dependent) = leaving(~inner=p.ctx, p.ty, m);
      let (out, m, _) =
        leaving(
          ~inner=p.ctx,
          ~final=dependent,
          ~body=e.user_term,
          e.elab_syn_ty,
          m,
        );
      let elab_syn_ty_fun = Arrow(p_ty, out) |> Typ.temp;
      /* Once, for the coverage check and the elaboration: it can be large. */
      let param_ty = normalized_typ(ctx, p_ty);
      /* Irrefutable patterns exhaust any type: skip the coverage check. */
      let p_constraint = Info.pat_constraint(p);
      let marks_fun =
        if (Coverage.Constraint.is_irrefutable(p_constraint)) {
          [];
        } else {
          let Coverage.CheckMatrix.{ exhaustiveness, _ } =
            Coverage.check(~ctx, [p_constraint], param_ty);
          switch (exhaustiveness) {
          | Exhaustive => []
          | Inexhaustive(unseen_pattern) => [
              Mark.InexhaustiveMatch([], unseen_pattern),
            ]
          };
        };
      let elab_term =
        Fun(
          cast_param(ctx, p_elab, p_ty),
          e_elab,
          Some(Typ.erase_hidden(ctx, param_ty)),
          n,
        )
        |> rewrap;
      add(
        ~elab_term,
        ~elab_syn_ty=elab_syn_ty_fun,
        ~syn_ty=Arrow(p_ty, leave(e.syn_ty)) |> Typ.temp,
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
      let (body, body_elab, m) =
        go(
          ~ctx=ctx_body,
          ~ana=mode_body,
          /* What stands under an added `typfun` is written at the signature. */
          ~ana_written=
            ana_written && ImplicitQuantification.is_implicit_tpat(utpat),
          ~chain,
          body,
          m,
        );
      add(
        ~elab_term=TypFun(utpat, body_elab, tfname) |> rewrap,
        ~elab_syn_ty=Poly(utpat, leave(body.elab_syn_ty)) |> Typ.temp,
        ~syn_ty=Poly(utpat, leave(body.syn_ty)) |> Typ.temp,
        ~marks=[],
        ~co_ctx=CoCtx.union([binder.co_ctx, body.co_ctx]),
        ~probe_targets=body.probe_targets,
        m,
      );

    | Let(p, def, body) =>
      let (binder, def) = SugaredLet.desugar(p, def);
      let (b, m) = let_binding(~ctx, binder, def, m);
      let (body, body_elab, m) = go(~ctx=b.ctx_scope, ~ana, body, m);
      let (f, m) = let_finish(~ctx, b, ~scope_co_ctx=body.co_ctx, m);
      let m = FunctionSugar.add_binder_infos(m, ~user_pat=p, ~binder);
      let (out, m, _) =
        leaving(
          ~inner=b.ctx_scope,
          ~final=result,
          ~body=body.user_term,
          body.elab_syn_ty,
          m,
        );
      add(
        ~elab_term=Let(f.p_elab, f.def_elab, body_elab) |> rewrap,
        ~elab_syn_ty=out,
        ~syn_ty=Typ.leave_scope(~inner=b.ctx_scope, ~outer=ctx, body.syn_ty),
        ~marks=f.marks,
        ~co_ctx=f.co_ctx,
        ~probe_targets=
          SubexpProbeTargets.union_all([f.probe_targets, body.probe_targets]),
        m,
      );
    | Theorem(p, e1, e2) =>
      let (e1', e1_elab, m) = go(~ctx, ~ana=Atom(Bool) |> Typ.temp, e1, m);
      /* Even a proof name can be the root of a malformed projection.
         Both kinds of binder must close the body's types on exit. */
      let named =
        switch (p.term) {
        | Var(_) => true
        | _ => false
        };
      /* The runtime Boolean check belongs to the elaborated expression.
         Quote the written proposition, even on rechecking. */
      let expected =
        named
          ? ImplicitQuantification.resolve_written(
              ctx,
              Typ.fresh(ProofOf(without_inserted_ascription(e1))),
            )
          : syn;
      let p' = binder_info(~ana=expected, p);
      let (e2, e2_elab, m) = go(~ctx=p'.ctx, ~ana, e2, m);
      let (p, p_elab, m) =
        go_pat(
          ~is_synswitch=false,
          ~warn_unused=false,
          ~co_ctx=e2.co_ctx,
          ~ana=named ? p'.ty : syn,
          p,
          m,
        );
      let (elab_syn_ty, m, _) =
        leaving(
          ~inner=p'.ctx,
          ~final=result,
          ~body=e2.user_term,
          e2.elab_syn_ty,
          m,
        );
      add(
        ~elab_term=Theorem(p_elab, e1_elab, e2_elab) |> rewrap,
        ~elab_syn_ty,
        ~syn_ty=Typ.leave_scope(~inner=p'.ctx, ~outer=ctx, e2.syn_ty),
        ~marks=named ? [] : [BadTheorem(elab_syn_ty)],
        ~co_ctx=
          CoCtx.union([
            p.typ_co_ctx,
            e1'.co_ctx,
            CoCtx.mk(ctx, p.ctx, e2.co_ctx),
          ]),
        ~probe_targets=
          SubexpProbeTargets.union_all([
            p.probe_targets,
            e1'.probe_targets,
            e2.probe_targets,
          ]),
        m,
      );
    | ProofObject(e) =>
      let (info, e_elab, m) = go(~ctx, ~ana=Atom(Bool) |> Typ.temp, e, m);
      add(
        ~elab_term=ProofObject(e_elab) |> rewrap,
        ~elab_syn_ty=
          ImplicitQuantification.resolve_written(
            ctx,
            Typ.temp(ProofOf(without_inserted_ascription(e))),
          ),
        ~marks=[],
        /* Evaluation records the theorem with its variables' values. */
        ~co_ctx=info.co_ctx,
        ~probe_targets=info.probe_targets,
        m,
      );
    | FixF(p, e, env) =>
      let (p', p_elab, m_pat) =
        go_pat(~is_synswitch=false, ~co_ctx=CoCtx.empty, ~ana, p, m);
      /* The body is checked against ana refined by the types written on the
         binder: a label marked on the binder does not change it. Where a
         written type conflicts with ana, it is marked there, and the body
         need not be marked again for it. */
      let body_ana = fix_body_ana(ctx, m_pat, ana, p_elab);
      let (e', e_elab, m) = go(~ctx=p'.ctx, ~ana=body_ana, e, m);
      let (p'', p_elab, m) =
        go_pat(~is_synswitch=false, ~co_ctx=e'.co_ctx, ~ana, p, m);
      /* The elaborated binder keeps the type it is written with, so the
         body is ascribed with what it was checked against, where its type is
         another, and the fix has the binder's syn type. Where that does not
         fit ana, the binder is marked for it, and the fix only settles on
         ana. */
      let body_elab =
        ascribe(p'.ctx, Some(body_ana), e_elab, e'.elab_syn_ty);
      let elab_term = FixF(p_elab, body_elab, env) |> rewrap;
      add(
        ~elab_term,
        ~elab_syn_ty=Typ.leave_scope(~inner=p'.ctx, ~outer=ctx, p'.syn_ty),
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
      let (cons, cons_elab, m) = go(~ana, e1, m);
      let (alt, alt_elab, m) = go(~ana, e2, m);
      let (syn_if, cms_if) =
        ConstructorStaticsHelpers.syn_marks_match(
          ctx,
          [cons.elab_syn_ty, alt.elab_syn_ty],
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
        ~syn_ty=
          meet_syn_types(ctx, ~settled=syn_if, [cons.syn_ty, alt.syn_ty]),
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
      let (ps', ms_ps) =
        List.map(~f=binder_infos(~ana=scrut.elab_syn_ty), ps) |> List.unzip;

      let p_ctxs =
        List.map3_exn(ps, ps', ms_ps, ~f=(p, info, m_p) =>
          ModuleNames.note(
            ~ctx,
            ~scope=Info.pat_ctx(info),
            (p, m_p),
            (scrut_exp, m),
          )
        );
      let (m, es_and_elabs) =
        List.fold_map(
          List.zip_exn(es, p_ctxs),
          ~init=m,
          ~f=(m, (e, ctx)) => {
            let (e, elab, m) = go(~ctx, ~ana, e, m);
            (m, (e, elab));
          },
        );
      let (es, es_elabs) = List.unzip(es_and_elabs);

      let (m, e_syn_tys) =
        List.fold_map(
          List.zip_exn(es, p_ctxs),
          ~init=m,
          ~f=(m, (e: Info.exp, inner)) => {
            let (ty, m, _) =
              leaving(~inner, ~body=e.user_term, e.elab_syn_ty, m);
            (m, ty);
          },
        );
      let e_co_ctxs = List.map(~f=Info.exp_co_ctx, es);
      let (syn_ty_match, marks_match) =
        ConstructorStaticsHelpers.syn_marks_match(ctx, e_syn_tys, branch_ids);
      let (m, infos_and_elabs) =
        List.fold_map(
          List.zip_exn(ps, e_co_ctxs),
          ~init=m,
          ~f=(m, (p, co_ctx)) => {
            let (info, p_elab, m) =
              go_pat(
                ~is_synswitch=false,
                ~co_ctx,
                ~ana=scrut.elab_syn_ty,
                p,
                m,
              );
            (m, (info, p_elab));
          },
        );
      let (p_infos, ps_elabs) = List.unzip(infos_and_elabs);
      let constraints = List.map(p_infos, ~f=Info.pat_constraint);

      let normalized_scrut_ty = Typ.normalize(ctx, scrut.elab_syn_ty);
      let Coverage.CheckMatrix.{ exhaustiveness, redundant_rows } =
        Coverage.check(~ctx, constraints, normalized_scrut_ty);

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
                let info =
                  prepend_pat_mark(info, Mark.Redundant, ~warnings=[], ());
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
          @ List.map(~f=Info.pat_probe_targets, ps')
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
        ~syn_ty=
          meet_syn_types(
            ctx,
            ~settled=syn_ty_match,
            List.map2_exn(es, p_ctxs, ~f=(e: Info.exp, inner) =>
              Typ.leave_scope(~inner, ~outer=ctx, e.syn_ty)
            ),
          ),
        ~marks=marks_match',
        ~co_ctx,
        ~probe_targets,
        m,
      );
    | TyAlias(typat, utyp, body) =>
      let (d, m) =
        type_decl_to_info_map(
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ~decl=TypeDecl.resolve(ctx, typat, utyp),
          typat,
          utyp,
          m,
        );
      let (
        {
          co_ctx,
          probe_targets,
          elab_syn_ty: ty_body,
          syn_ty: syn_ty_body,
          _,
        }: Info.exp,
        body_elab,
        m,
      ) =
        go(~ctx=d.ctx_scope, ~ana, body, m);
      /* Make sure types don't escape their scope. The elaborated body
         mentions no alias: a type is written out where it goes into an
         elaborated term (embedded_typ). */
      let escape = ty =>
        switch (d.bound) {
        | Some(decl) =>
          Typ.leave_scope(~inner=d.ctx_scope, ~outer=ctx, ty)
          |> Typ.subst(decl.typ, decl.binder)
        | None => ty
        };
      add(
        ~elab_term=body_elab,
        ~elab_syn_ty=escape(ty_body),
        ~syn_ty=escape(syn_ty_body),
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
        switch (typ.ty |> Typ.weak_head_normalize(ctx) |> Typ.term_of) {
        | Atom(Nat) => Some(Nat)
        | Atom(Int) => Some(Int)
        | Atom(Float) => Some(Float)
        | Atom(SInt) => Some(SInt)
        | Atom(Bool | String)
        | Unknown(_)
        | DrvQuoteTy(_)
        | Var(_)
        | List(_)
        | Arrow(_)
        | TypAbs(_)
        | TypParamAp(_)
        | TypTuple(_)
        | Deferral
        | Sum(_)
        | Prod(_)
        | Label(_)
        | Parens(_)
        | Projector(_)
        | Rec(_)
        | Poly(_)
        | ProofOf(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | Sig(_)
        | Path(_)
        | TypeMember(_) => None
        };
      let ctx' =
        switch (use_mode) {
        | Some(mode) => Ctx.set_use_mode(ctx, Some(mode))
        | None => ctx
        };
      let (body, body_elab, m) = go(~ctx=ctx', ~ana, body, m);
      let co_ctx = CoCtx.union([typ.co_ctx, body.co_ctx]);
      switch (use_mode) {
      | Some(_) =>
        add(
          ~elab_term=body_elab,
          ~elab_syn_ty=body.elab_syn_ty,
          ~syn_ty=body.syn_ty,
          ~marks=[],
          ~co_ctx,
          ~probe_targets=body.probe_targets,
          m,
        )
      | None
          when Typ.fast_equal(Unknown(Internal) |> Typ.temp, typ.user_term) =>
        add(
          ~elab_term=body_elab,
          ~elab_syn_ty=body.elab_syn_ty,
          ~syn_ty=body.syn_ty,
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
    | Module(items) =>
      let declared_items =
        Typ.head_sig(ctx, ana)
        |> Option.map(~f=s => ClosedSig.items(Sig.closed(s)));
      /* The same, each read on its own, so that the module's own items cannot
         rebind what a missing one, assumed for a hole, mentions. */
      let ana_items =
        Option.map(declared_items, ~f=items =>
          Typ.resolved_items(Closed(ClosedSig.of_items(items)))
        );
      let expected = Option.value_map(ana_items, ~default=[], ~f=Sig.members);
      let hides_types = ModuleHelpers.hides_member(ctx, expected);
      /* Read a hidden member through the definition in the module. Where
         two manifest definitions disagree, [as_] chooses the one to try. */
      let expected_with =
          (~by, ~as_=Fn.id, redefined: list((string, Typ.t))) =>
        if (List.is_empty(redefined) && !hides_types) {
          expected;
        } else {
          Option.value_map(declared_items, ~default=[], ~f=items =>
            Typ.define_hidden(~by, items)
            |> List.map(~f=(item: Sig.t) =>
                 switch (Sig.member_of_item(item)) {
                 | Some(Type(label, _)) =>
                   List.Assoc.find(redefined, label, ~equal=String.equal)
                   |> Option.value_map(~default=item, ~f=ty =>
                        Sig.map_typ(_ => as_(ty), item)
                      )
                 | Some(Val(_))
                 | None => item
                 }
               )
            |> (items => Typ.sig_members(Closed(ClosedSig.of_items(items))))
          );
        };
      let expected_here = (~as_=?, ctx, siblings, redefined) =>
        expected_with(
          ~as_?,
          ~by=
            (label, _) =>
              Option.bind(
                Ctx.lookup_in_term(ctx, TyVar.of_written(label)), ~f=name =>
                Ctx.TyVarMap.mem(siblings, name)
                  ? Ctx.lookup_alias(ctx, name) : None
              ),
          redefined,
        );
      /* Only a type declaration can change the expectations on the
         following bindings. Resolve the values once for each such group. */
      let values_of = members => snd(Sig.index_members(members));
      /* What each item exports: the names it binds, values and a type, that no
         later item rebinds. */
      let exports = ModuleHelpers.exported_names(items);
      let private_names = ref([]);
      let lost_readonly = ref([]);
      let exported_by = (item: Mod.t): ModuleHelpers.exported =>
        Id.Map.find(exports, Mod.rep_id(item))
        |> Option.value(~default=ModuleHelpers.exports_nothing);
      let export = (~siblings, ~at, inner, ty, m) => {
        let rebound = ref(None);
        let (ty, m, escaped) =
          closing(
            ~inner,
            ~at,
            on_hidden =>
              ModuleHelpers.exported_type(
                ~on_local=
                  x =>
                    if (Option.is_none(rebound^)
                        && List.mem(lost_readonly^, x, ~equal=TyVar.equal)) {
                      rebound := Some(x);
                    },
                ~on_hidden,
                ~inner,
                ~outer=ctx,
                ~siblings,
                ty,
              ),
            m,
          );
        switch (escaped, rebound^) {
        | (true, _) => (Typ.temp(Unknown(Internal)), m)
        | (false, None) => (ty, m)
        | (false, Some(x)) =>
          /* A shadowed readonly sum has a local definition for recovery.
             Mark the member that would expose it, once. */
          let target: Any.t =
            switch (at) {
            | Exp(e) => Exp(ModuleNames.result_of(e))
            | term => term
            };
          (
            ty,
            append_mark_any(
              m,
              target,
              [HiddenType(ReboundReadonly(TyVar.written(x)))],
            ),
          );
        };
      };
      let add_item =
          (
            ~ctx,
            ~marks=[],
            ~exported_modules=[],
            ~ty,
            ~co_ctx,
            ~scope_co_ctx,
            item: Mod.t,
            m,
          ) =>
        add_info(
          IdTagged.ids(item),
          InfoMod({
            id: Mod.rep_id(item),
            user_term: item,
            cls: Mod(Mod.cls_of_term(item.term)),
            sort: Mod,
            ctx,
            ancestors: ancestors_inclusive,
            marks,
            ty,
            exported_modules,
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
      let binding_item =
          (
            ~ctx,
            ~siblings,
            ~redefined,
            ~values,
            ~member: (~label: string, Ctx.var_entry, Typ.t) => Sig.t,
            ~go_rest,
            item: Mod.t,
            p: Pat.t,
            def: Exp.t,
            m,
          )
          : (let_finished, checked_items, Map.t) => {
        let user_pat = p;
        let (p, def) = SugaredLet.desugar(p, def);
        /* The names of the members it exports, each with its label. A pattern
           that binds a name twice has its error there. */
        let exported =
          Pat.bound_vars(p)
          |> List.stable_dedup(~compare=String.compare)
          |> List.map(~f=x => (x, Mod.label(item, x)))
          |> List.filter(~f=((_, label)) =>
               List.mem(exported_by(item).values, label, ~equal=String.equal)
             );
        let expectation_of = values =>
          List.filter_map(exported, ~f=((x, label)) =>
            Core.Map.find(values, label)
            /* Dependencies on later declarations are checked at the seal. */
            |> Option.filter(~f=ty =>
                 !hides_types || Option.is_none(unowned_member(ty))
               )
            |> Option.map(~f=ty => Sig.Val(x, ty))
          )
          |> ModuleHelpers.expected_pat_type(~ctx, _, p);
        let ancestors = [Mod.rep_id(item), ...ancestors_inclusive];
        let bind =
            (
              ~settling=settling,
              expectation: option(ModuleHelpers.pat_expectation),
            ) =>
          let_binding(~ctx, ~ancestors, ~settling, ~expectation, p, def, m);
        let expectation = expectation_of(values);
        let (b, m) =
          switch (redefined) {
          | [] => bind(expectation)
          | [_, ..._] =>
            /* Such a type is marked at its definition, and a member may be meant
               to be of either. So it is unknown to the member, which is bound
               at the declared type only if it fits neither. */
            let as_ = as_ =>
              expectation_of(
                values_of(expected_here(~as_, ctx, siblings, redefined)),
              );
            let of_either = as_(_ => Unknown(Internal) |> Typ.temp);
            let id = Mod.rep_id(item);
            let try_ = found => {
              let (b, m) = bind(~settling=Trying(found), of_either);
              let fits =
                Option.for_all(~f=(e: ModuleHelpers.pat_expectation) =>
                  Typ.is_consistent(ctx, e.ty, b.own_ty)
                );
              let is_of_either =
                !b.is_checked || fits(expectation) || fits(as_(Fn.id));
              found := Id.Map.set(found^, ~key=id, ~data=is_of_either);
              /* One of neither is for the others what it was declared as. */
              let ctx_scope =
                switch (expectation) {
                | Some({ ty, _ }) when !is_of_either => b.ctx_scope_at(ty)
                | Some(_)
                | None => b.ctx_scope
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
                Id.Map.find_exn(found, id) ? of_either : expectation,
              );
            switch (settling) {
            | Trying(found) => try_(found)
            | Settled(found) when Id.Map.mem(found, id) => settle(found)
            | Settled(_)
            | Unsettled =>
              let found = ref(Id.Map.empty);
              let tried = try_(found);
              only_type || Id.Map.for_all(found^, ~f=Fn.id)
                ? tried : settle(found^);
            };
          };
        let checked =
          expectation
          |> Option.filter(~f=_ => b.is_checked)
          |> Option.value_map(
               ~default=[], ~f=(e: ModuleHelpers.pat_expectation) =>
               List.map(~f=Mod.label(item), e.names)
             );
        let public_exports =
          switch (item.term) {
          | ModLet(Private, _, _) => []
          /* Only a private let removes a value from the public exports. */
          | _ => exported
          };
        let all_entries =
          List.filter_map(exported, ~f=((x, label)) =>
            Ctx.lookup_var(b.ctx_scope, x)
            |> Option.map(~f=entry => (label, entry))
          );
        let entries = List.is_empty(public_exports) ? [] : all_entries;
        let new_siblings =
          List.map(entries, ~f=((label, entry: Ctx.var_entry)) =>
            (entry.name, Grammar.ValueRoot(label))
          );
        /* A module returned alongside a value of its hidden type gives
           that type a name in the result. Close through the written name
           before following aliases to a call outside the signature. */
        let new_siblings =
          switch (new_siblings, Pat.strip_wrappers(p).term) {
          | ([(_, root)], Var(_)) =>
            switch (ModuleHelpers.path_of(ctx, m, def)) {
            | Some({ term: Var(name), _ }) when Typ.is_module(ctx, b.ty_p) => [
                (name, root),
                ...new_siblings,
              ]
            | Some(_)
            | None => new_siblings
            }
          /* Only a single direct binding can name the definition itself. */
          | _ => new_siblings
          };
        let with_these =
          List.fold(new_siblings, ~init=siblings, ~f=(siblings, (key, data)) =>
            Ctx.TyVarMap.set(siblings, ~key, ~data)
          );
        let (c, m) = go_rest(~ctx=b.ctx_scope, ~siblings=with_these, m);
        let export_uses =
          public_exports
          |> List.map(~f=((name, _)) =>
               CoCtx.singleton(
                 name,
                 Exp.rep_id(uexp),
                 Unknown(Internal) |> Typ.temp,
               )
             );
        let (f, m) =
          let_finish(
            ~ctx,
            ~ancestors,
            b,
            ~scope_co_ctx=CoCtx.union([c.co_ctx, ...export_uses]),
            m,
          );
        let m = FunctionSugar.add_binder_infos(m, ~user_pat, ~binder=p);
        let m =
          switch (item.term) {
          | ModLet(Private, _, _) =>
            List.fold(
              exported,
              ~init=m,
              ~f=(m, (x, label)) => {
                private_names := [label, ...private_names^];
                switch (
                  Sig.find_value(expected, label),
                  Ctx.lookup_var(b.ctx_scope, x),
                ) {
                | (Some(_), Some(entry)) =>
                  switch (Map.lookup(entry.id, m)) {
                  | Some(InfoPat(p)) =>
                    append_mark_any(
                      m,
                      Pat(p.user_term),
                      [HiddenType(PrivateDeclared(label))],
                    )
                  | _ => m
                  }
                | _ => m
                };
              },
            )
          | ModLet(Readonly, _, _)
          | ModuleMod(Readonly, _, _) =>
            append_mark_any(m, Pat(p), [HiddenType(MisplacedReadonly)])
          | ModuleMod(Private, _, _) =>
            append_mark_any(m, Pat(p), [HiddenType(MisplacedPrivate)])
          /* Other binding items take no modifier diagnostic here. */
          | _ => m
          };
        let (m, members) =
          List.fold_map(
            all_entries,
            ~init=m,
            ~f=(m, (label, entry: Ctx.var_entry)) => {
              /* The cast discards private members. Their types need no
                 path outside this module. */
              let (ty, m) =
                List.is_empty(public_exports)
                  ? (Typ.temp(Unknown(Internal)), m)
                  : export(
                      ~siblings,
                      ~at=Exp(def),
                      b.ctx_scope,
                      entry.typ,
                      m,
                    );
              (m, member(~label, entry, ty));
            },
          );

        let m =
          add_item(
            ~ctx,
            ~marks=f.marks,
            ~ty=Some(f.p_ana.ty),
            ~exported_modules=ModuleNames.exported(b.ctx_scope, entries),
            ~co_ctx=f.co_ctx,
            ~scope_co_ctx=c.co_ctx,
            item,
            m,
          );
        (
          f,
          {
            ...c,
            members: members @ c.members,
            checked: checked @ c.checked,
            co_ctx: f.co_ctx,
            probe_targets:
              SubexpProbeTargets.union_all([
                f.probe_targets,
                c.probe_targets,
              ]),
          },
          m,
        );
      };
      let rec go_items =
              (
                ~ctx,
                /* The members the items before these export: the name each is
                   bound as, and its label. */
                ~siblings: Ctx.TyVarMap.t(Grammar.member_root),
                /* The type members so far that the signature defines
                   otherwise, as they are defined. */
                ~redefined: list((string, Typ.t))=[],
                ~expected=expected_here(ctx, siblings, []),
                ~values=values_of(expected),
                items: list(Mod.t),
                m,
              )
              : (checked_items, Map.t) =>
        switch (items) {
        | [] => (
            {
              items: [],
              members: [],
              checked: [],
              mismatched_types: [],
              co_ctx: CoCtx.empty,
              probe_targets: SubexpProbeTargets.empty,
            },
            m,
          )
        | [item, ...rest] =>
          let go_rest = (~ctx, ~siblings, m) =>
            go_items(
              ~ctx,
              ~siblings,
              ~expected,
              ~values,
              ~redefined,
              rest,
              m,
            );
          let ancestors = [Mod.rep_id(item), ...ancestors_inclusive];
          let item = Mod.token_as_exp(item);
          switch (item.term) {
          | ModLet(q, p, def) =>
            let (f, c, m) =
              binding_item(
                ~ctx,
                ~siblings,
                ~redefined,
                ~values,
                ~member=
                  (~label, entry, ty) =>
                    Sig.val_item(~id=entry.id, label, ty),
                ~go_rest,
                item,
                p,
                def,
                m,
              );
            (with_item(c, item, ModLet(q, f.p_elab, f.def_elab)), m);
          | ModRenamed(labels, p, def) =>
            let (f, c, m) =
              binding_item(
                ~ctx,
                ~siblings,
                ~redefined,
                ~values,
                ~member=
                  (~label, entry, ty) =>
                    Sig.val_item(~id=entry.id, label, ty),
                ~go_rest,
                item,
                p,
                def,
                m,
              );
            (
              with_item(c, item, ModRenamed(labels, f.p_elab, f.def_elab)),
              m,
            );
          | ModuleMod(_, mp, def) =>
            let (f, c, m) =
              binding_item(
                ~ctx,
                ~siblings,
                ~redefined,
                ~values,
                ~member=
                  (~label, entry, ty) =>
                    Sig.module_item(~id=entry.id, label, ty),
                ~go_rest,
                item,
                MPat.to_pat(mp),
                def,
                m,
              );
            (with_item(c, item, ModLet(Plain, f.p_elab, f.def_elab)), m);
          | ModType(q, tpat, def) =>
            let (d, m) =
              type_decl_to_info_map(
                ~only_type,
                ~ctx,
                ~ancestors,
                ~decl=TypeDecl.resolve(ctx, tpat, def),
                tpat,
                def,
                m,
              );
            switch (d.bound) {
            /* Bound as a `type` alias is. The member is named by its label. */
            | Some(decl) =>
              let label = TyVar.written(decl.written);
              let exported = Option.is_some(exported_by(item).type_);
              let (readonly, m) =
                switch (q) {
                | Private => (
                    false,
                    append_mark_any(
                      m,
                      TPat(tpat),
                      [HiddenType(MisplacedPrivate)],
                    ),
                  )
                | Readonly when !Sig.is_sum(decl.typ) => (
                    false,
                    append_mark_any(
                      m,
                      Typ(def),
                      [HiddenType(ExpectedSum)],
                    ),
                  )
                | Readonly
                    when
                      exported
                      && Option.exists(ana_items, ~f=xs =>
                           Option.exists(
                             Sig.find_type_def(Sig.members(xs), label), ~f=ty =>
                             !Typ.is_unknown(Typ.strip_wrappers(ty))
                           )
                         ) => (
                    false,
                    append_mark_any(
                      m,
                      TPat(tpat),
                      [HiddenType(ExposedReadonly(label))],
                    ),
                  )
                | Readonly =>
                  if (!exported) {
                    lost_readonly := [decl.name, ...lost_readonly^];
                  };
                  (Option.is_none(ana_items), m);
                | Plain => (false, m)
                };
              /* The last declaration of the name is the member the signature
                 sees. */
              let differs_from = expected =>
                Sig.find_type_def(expected, label)
                |> Option.filter(~f=expected =>
                     exported
                     && !Typ.is_consistent(d.ctx_scope, decl.typ, expected)
                   );
              let differs = differs_from(expected);
              /* Marked on the definition, unless it fits what the signature
                 says of the types that the module defines. */
              let m =
                switch (
                  differs,
                  List.is_empty(redefined)
                    ? differs
                    : differs_from(expected_here(ctx, siblings, redefined)),
                ) {
                | (Some(expected), Some(_)) =>
                  add_info(
                    IdTagged.ids(def),
                    Info.InfoTyp({
                      ...d.def_info,
                      marks: [
                        ModuleTypeMemberMismatch({
                          name: label,
                          expected,
                          actual: decl.typ,
                        }),
                        ...d.def_info.marks,
                      ],
                      message: None,
                    }),
                    m,
                  )
                | (None, _)
                | (_, None) => m
                };
              let (mismatched, redefined) =
                Option.is_some(differs)
                  ? ([label], [(label, decl.typ), ...redefined])
                  : ([], redefined);
              let next_siblings =
                exported
                  ? Ctx.TyVarMap.set(
                      siblings,
                      ~key=decl.name,
                      ~data=Grammar.TypeRoot(label),
                    )
                  : siblings;
              let next =
                exported
                  ? expected_here(d.ctx_scope, next_siblings, []) : expected;
              let (c, m) =
                go_items(
                  ~redefined,
                  ~expected=next,
                  ~values=
                    phys_equal(next, expected) ? values : values_of(next),
                  ~ctx=d.ctx_scope,
                  ~siblings=next_siblings,
                  rest,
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
              let (exported_ty, m) =
                exported
                  ? export(~siblings, ~at=Typ(def), ctx, decl.typ, m)
                  : (decl.typ, m);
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
                    /* Keep the inferred interface on recheck. A written
                       signature supplies its own view at the cast. */
                    readonly ? Readonly : Plain,
                    TPat.to_written(decl.binder),
                    embedded_typ(ctx, decl.typ),
                  ),
                );

              (
                {
                  ...c,
                  members:
                    exported
                      ? [
                        Sig.type_item(
                          ~readonly,
                          ~id=TPat.rep_id(decl.binder),
                          label,
                          exported_ty,
                        ),
                        ...c.members,
                      ]
                      : c.members,
                  mismatched_types: mismatched @ c.mismatched_types,
                  co_ctx,
                },
                m,
              );
            | None =>
              let (c, m) = go_rest(~ctx, ~siblings, m);
              /* One without a name yet may be any member, as a hole item. */
              let c =
                Mod.is_hole_item(item) ? with_item(c, item, EmptyHole) : c;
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
              go(~ctx, ~ancestors=ancestors_inclusive, ~ana=syn, e, m);
            let (c, m) = go_rest(~ctx, ~siblings, m);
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
              Typ.bind_path_root(
                ctx,
                ~name=x,
                ~id=Mod.rep_id(item),
                ~typ=e.elab_syn_ty,
              );
            let exported =
              List.mem(exported_by(item).values, x, ~equal=String.equal);
            let (c, m) =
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
            let (ty, m) =
              exported
                ? export(
                    ~siblings,
                    ~at=Exp(e.user_term),
                    ctx,
                    e.elab_syn_ty,
                    m,
                  )
                : (e.elab_syn_ty, m);
            (
              with_item(
                {
                  ...c,
                  members:
                    !exported
                      ? c.members
                      : [Sig.item_of_member(Val(x, ty)), ...c.members],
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
          | EmptyHole =>
            let (c, m) = go_rest(~ctx, ~siblings, m);
            let m =
              add_item(
                ~ctx,
                ~ty=None,
                ~co_ctx=c.co_ctx,
                ~scope_co_ctx=c.co_ctx,
                item,
                m,
              );
            (with_item(c, item, item.term), m);
          | MultiHole(tms) =>
            /* A hole item binds nothing. As an expression hole, it keeps
               only its expression children, elaborated: the others are
               written syntax, which an elaborated term does not carry. */
            let (co_ctxs, tms_elab, m) =
              multi(~only_type, ~ctx, ~ancestors, ~probe_ids, m, tms);
            let co_ctx = CoCtx.union(co_ctxs);
            let (c, m) = go_rest(~ctx, ~siblings, m);
            let m =
              add_item(
                ~ctx,
                ~ty=None,
                ~co_ctx=CoCtx.union([co_ctx, c.co_ctx]),
                ~scope_co_ctx=c.co_ctx,
                item,
                m,
              );
            let exps =
              List.filter(
                ~f=(any: Any.t) => Option.is_some(Any.is_exp(any)),
                tms_elab,
              );
            (
              with_item(
                {
                  ...c,
                  co_ctx: CoCtx.union([co_ctx, c.co_ctx]),
                },
                item,
                Mod.hole(exps),
              ),
              m,
            );
          };
        };
      let (c, m) = go_items(~ctx, ~siblings=Ctx.TyVarMap.empty, items, m);
      /* A declared private value has a mark on its binder. Avoid a
         second complaint that it is missing. */
      let all_items = c.members;
      let private_values = String.Set.of_list(private_names^);
      let not_private = item =>
        switch (Sig.declared_value(item)) {
        | Some((x, _)) => !Set.mem(private_values, x)
        | None => true
        };
      let have_items =
        List.is_empty(private_names^)
          ? all_items : List.filter(all_items, ~f=not_private);
      let as_sig = items =>
        Sig(
          Closed(ClosedSig.of_items(~private_names=private_names^, items)),
        )
        |> Typ.temp;
      let leaves_out =
        If_written_out({ has_hole: Mod.has_hole_item(items) });
      /* [syn_items] are the members with what is marked in one, or not known of
         one, as the signature has it. */
      let (syn_items, marks, fits_without_marked) =
        switch (ana_items) {
        | None => (have_items, [], false)
        | Some(ana_items) =>
          /* A hole among the items may bind the missing members: assume
             them. */
          let (assumed_items, missing_marks) =
            switch (
              List.filter(
                ModuleHelpers.missing_items(~ana_items, have_items),
                ~f=not_private,
              )
            ) {
            | [] => (have_items, [])
            | missing when Mod.has_hole_item(items) => (
                have_items @ missing,
                [],
              )
            | missing =>
              let ms = Sig.members(missing);
              (
                have_items,
                [
                  Mark.ModuleMissingMembers(
                    Sig.value_names(ms) @ Sig.type_names(ms),
                  ),
                ],
              );
            };
          let sealed =
            ModuleHelpers.sealed(
              ~ctx,
              ~expected={
                let own = Sig.members(assumed_items);
                expected_with(
                  ~by=(name, _) => Sig.find_type_def(own, name),
                  [],
                );
              },
              ~checked=c.checked,
              ~mismatched_types=c.mismatched_types,
              assumed_items,
            );
          /* The module with the missing members as the signature declares
             them. */
          let with_missing =
            /* A missing representation has already been reported. Only
               for this diagnostic check, assume it could fit any value. */
            sealed
            @ Typ.define_hidden(
                ~by=
                  (_, params) =>
                    Some(
                      Typ.type_function(
                        params,
                        Typ.temp(Unknown(Internal)),
                      ),
                    ),
                ModuleHelpers.missing_items(~ana_items, sealed),
              );
          (sealed, missing_marks, fits(~leaves_out, as_sig(with_missing)));
        };
      add(
        ~elab_term=Module(c.items) |> rewrap,
        ~casts=
          elab =>
            phys_equal(have_items, all_items)
              ? []
              : add_cast(
                  ModuleHelpers.leave_out(
                    ctx,
                    ~kept=as_sig(have_items),
                    _,
                    as_sig(all_items),
                  ),
                  elab,
                  [],
                ),
        /* Each member is typed outside the module (see [export]). */
        ~elab_syn_ty=as_sig(have_items),
        ~syn_ty=as_sig(syn_items),
        ~marks,
        /* What is marked in it, or a hole that may be what it lacks, may be all
           that keeps it from fitting. */
        ~mark_mismatch=!fits_without_marked,
        ~leaves_out,
        ~co_ctx=c.co_ctx,
        ~probe_targets=c.probe_targets,
        m,
      );
    | ModuleExp(mp, def, body) =>
      /* Expand module M = def in body → let M = def in body. */
      let pat = MPat.to_pat(mp);
      let expanded =
        IdTagged.fast_copy(
          Exp.rep_id(uexp),
          Exp.fresh(Let(pat, def, body)),
        );
      let (expanded_info, expanded_elab, m) =
        uexp_to_info_map_core(
          ~settling,
          ~ctx,
          ~ana,
          ~is_in_filter,
          ~only_type,
          ~ancestors=ancestors_inclusive,
          ~result,
          ~probe_ids,
          ~scope,
          expanded,
          m,
        );
      /* It has the let's id, so what the program has there is the let's too. */
      let info: Info.exp = {
        ...expanded_info,
        user_term: uexp,
        cls: Exp(ModuleExp),
      };
      (info, expanded_elab, add_info(ids, InfoExp(info), m));
    };
  };

  /* An expression whose type is not known, cast to ana, which then is the type
     its elaboration synthesizes. The `_` of a partial application stays bare:
     it takes a value that has been cast. [only_if] is asked last, as it may go
     through all of ana. */
  let cast_unknown = (~only_if=() => true, (info: Info.exp, elab, m)) =>
    switch (Typ.tuple_type(MatchedTyp.head(ctx, info.elab_syn_ty))) {
    | MayBeTuple when !Exp.is_deferral(uexp) && only_if() =>
      let ty = Typ.synswitch_to_internal(ana);
      let (elab, m) =
        in_program(ascribe(ctx, Some(ty), _, info.elab_syn_ty), elab, m);
      let info = {
        ...info,
        elab_syn_ty: ty,
        elab_term: elab,
      };
      (info, elab, Map.replace_exp(Exp.rep_id(uexp), info, m));
    | MayBeTuple
    | Entries(_)
    | NoTuple => (info, elab, m)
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
      refused_literal(entries, inner_ty, l, ~inner_labels, m)
    | Some((_, ([], _)))
    | None => default_case()
    };
  | Some((_, l1, ana_ty))
      when LabeledTupleStaticsHelpers.is_constructed_exp(ctx, uexp) =>
    lift_into_singleton(l1, ana_ty, m)
  | Some((ana_entry, l1, ana_ty)) =>
    // We can flatten this by pulling it up on the case match but since OCaml is strict it'll be evaluated.

    /* Only the types of this pass are read: the expression's, and those of its
       branches. */
    let (e, _, m_types) = go(~ana=syn, ~only_type=true, uexp, Map.empty);

    switch (Typ.tuple_type(MatchedTyp.head(ctx, e.elab_syn_ty))) {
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
    | MayBeTuple => cast_unknown(default_case())
    /* A branch whose type is not known may be the tuple, though another is
       known to be the entry's value: each is lifted by itself. */
    | Entries(_)
    | NoTuple when has_branch_of_unknown_type(ctx, m_types, uexp) =>
      default_case()
    | Entries(_)
    | NoTuple => lift_into_singleton(l1, ana_ty, m)
    };
  // So for performance reasons we'll just do it here.
  | None =>
    /* The value does not get the labels of ana as the program runs. If it does
       not have them, or has one where ana says that there is none, the cast
       shows what was asked for. */
    cast_unknown(
      ~only_if=() => LabeledTupleStaticsHelpers.asks_for_labels(ctx, ana),
      default_case(),
    )
  };
}
and upat_to_info_map =
    (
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
      /* Whether this pattern is the head of a constructor application
         pattern, i.e. the `C` of `C(p)`, possibly in parens. */
      ~is_ap_head: bool=false,
      /* Whether ana says more than is known of the value, by what is written
         beside this pattern. Only a variable takes the value for what ana says,
         so it casts it, whatever stands around it. */
      ~cast_variables: bool=false,
      /* Whether this is (part of) a function's parameter, whose type may be
         written far from it. A pattern of a `let`, a `case` or a module's item
         stands at its value, which a variable is a name for, whatever name. */
      ~is_param: bool=false,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      ~warn_unused: bool=true,
      ~signature_item=false,
      /* Whether a list's elements are analyzed again at what they all say of
         their type. False for an elaborated pattern (constraint_of_elab), which
         has the labels that gave: at each depth it would double the work. */
      ~refine_lists: bool=true,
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
        ~ancestors=ancestors_inclusive,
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
        /* its own variables, which its elaboration shows */
        ~captures=() => [],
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
  let leaf = add(~typ_co_ctx=CoCtx.empty);
  let ancestors = (); // Deliberately shadowed so there's no risk of using it by mistake
  let _ = ancestors;
  let go =
      (
        ~only_type=only_type,
        ~is_synswitch=is_synswitch,
        ~ctx=ctx,
        ~co_ctx=co_ctx,
        ~duplicate_bindings=duplicate_bindings,
        ~ana=ana,
        ~under_ascription=false,
        ~is_ap_head=false,
        ~cast_variables=cast_variables,
        ~refine_lists=refine_lists,
        upat: Pat.t,
        m: Map.t,
      ) => {
    upat_to_info_map(
      ~only_type,
      ~is_synswitch,
      ~ctx,
      ~co_ctx,
      ~ancestors=ancestors_inclusive,
      ~duplicate_bindings,
      ~ana,
      ~under_ascription,
      ~is_ap_head,
      ~cast_variables,
      ~is_param,
      ~probe_ids,
      ~warn_unused,
      ~refine_lists,
      upat,
      m: Map.t,
    );
  };
  let unknown = Unknown(is_synswitch ? SynSwitch : Internal) |> Typ.temp;

  /* The constraint of a list's element or tail, given its pattern's info and
     elaboration at the type refined by its siblings. The elaboration has the
     labels of that type, but coverage is about the type that is `known`: a label
     that only a sibling says need not be the value's. */
  let constraint_of_elab =
      (~refined, ~known, ~ctx, info: Info.pat, elab): Coverage.Constraint.t =>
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
          ~refine_lists=false,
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
    let original = Pat.fresh(term);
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
    /* The cursor is on the pattern as written, whose marks are those of the
       entry. They are recorded there, below, and not also on the entry. */
    let m =
      add_info(
        Pat.info_ids(original),
        InfoPat({
          ...entry,
          marks: [],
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
              ~first_labels=LabeledTupleStaticsHelpers.no_labels,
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
            }),
            (),
          );
    (info, elab, add_info(Pat.info_ids(upat), InfoPat(info), m));
  };

  let multi_pattern = tms => {
    let (co_ctxs, tms_elab, m) =
      multi(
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
  };

  let default_case = () =>
    switch (term) {
    /* A header inside a pattern has no definition. Check its parameters
       with the ordinary expansion so their annotations see the binders.
       A signature has already marked the whole item as not a name. */
    | Asc(_)
    | Ap(_)
    | TypeParams(_) when FunctionSugar.has_type_parameters(upat) =>
      let (name, body) = FunctionSugar.desugar(upat, Exp.fresh(EmptyHole));
      let (_, _, m) = go(~ana=unknown, name, m);
      let (body, _, m) =
        uexp_to_info_map(
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ~probe_ids,
          body,
          m,
        );
      let m = FunctionSugar.add_binder_infos(m, ~user_pat=upat, ~binder=name);
      add(
        ~typ_co_ctx=body.co_ctx,
        ~elab_term=EmptyHole |> rewrap,
        ~rule_ty=unknown,
        ~marks=signature_item ? [] : [MisplacedParameters],
        ~ctx,
        ~constraint_=Coverage.Constraint.Hole(None),
        m,
      );
    /* A parameter list outside a definition stays a broken pattern. */
    | TypeParams(p, tp) => multi_pattern([Pat(p), TPat(tp)])
    | MultiHole(tms) => multi_pattern(tms)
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
      let (_, tys_first, _, _, _, _) as first =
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
          ? Typ.meet_all(~empty=unknown, ctx, tys_first)
            |> Option.value(~default=mode)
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
              )
            );
      let typ_co_ctx =
        List.fold(infos, ~init=(ctx, []), ~f=((ctx_p, used), p: Info.pat) =>
          (p.ctx, [CoCtx.mk(ctx, ctx_p, p.typ_co_ctx), ...used])
        )
        |> snd
        |> List.rev
        |> CoCtx.union;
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
      /* First pass: determine the head's synthesized type so we can refine
         the element type used to analyze both the head and tail in pass two. */
      let (hd_first, _, _) as first =
        go(~only_type=true, ~ctx, ~ana=inner_ty, hd, m);
      let refined =
        refine_lists
          ? Typ.meet(ctx, inner_ty, hd_first.ty)
            |> Option.value(~default=inner_ty)
          : inner_ty;
      let refines = !Typ.is_more_precise(ctx, inner_ty, refined);
      let refined_inner = refines ? refined : inner_ty;
      /* Second pass: re-analyze with the refined element type so that
         pattern-variable bindings (e.g. `x` in `0 :: x` giving `x : [Int]`)
         pick up the refined type in their context. Mirrors the re-analysis
         performed for `Let` patterns once the def's type is known. As in a
         list literal, the first pass can stand in for it only under only_type,
         and both head and tail take `inner_ty` itself if nothing was
         refined. */
      let cast_variables = cast_variables || refines;
      let (hd, hd_elab, m) =
        only_type && !refines
          ? first : go(~ctx, ~ana=refined_inner, ~cast_variables, hd, m);
      let refined_tail = List(refined_inner) |> Typ.fresh;
      /* What is matched need not be known to be a list; its rest is one. */
      let is_list = Option.is_some(MatchedTyp.list_strict(ctx, ana));
      let (tl, tl_elab, m) =
        go(
          ~ctx=hd.ctx,
          ~ana=refined_tail,
          ~cast_variables=cast_variables || !is_list,
          tl,
          m,
        );
      let constraint_of = (info: Info.pat, elab, ~refined, ~known) =>
        refines
          ? constraint_of_elab(~refined, ~known, ~ctx, info, elab)
          : info.constraint_;
      add(
        ~typ_co_ctx=
          CoCtx.union([hd.typ_co_ctx, CoCtx.mk(ctx, hd.ctx, tl.typ_co_ctx)]),
        ~elab_term=Cons(hd_elab, tl_elab) |> rewrap,
        ~rule_ty=List(hd.ty) |> Typ.temp,
        ~syn_ty=
          List(
            meet_syn_types(
              ctx,
              ~settled=hd.ty,
              [hd.syn_ty, MatchedTyp.list_tolerant(ctx, tl.syn_ty)],
            ),
          )
          |> Typ.temp,
        ~marks=[],
        ~ctx=tl.ctx,
        ~probe_targets=
          SubexpProbeTargets.union_all([hd.probe_targets, tl.probe_targets]),
        ~constraint_=
          Coverage.Constraint.cons(
            constraint_of(
              hd,
              hd_elab,
              ~refined=refined_inner,
              ~known=inner_ty,
            ),
            constraint_of(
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
      let (ctx_bound, _) =
        Typ.bind_var(ctx, ~name, ~id=Pat.rep_id(upat), ~typ=ctx_typ, ());

      leaf(
        ~elab_term=
          cast_variables && !Typ.is_unknown(ctx_typ)
            ? ascribe_pat(ctx, upat, ctx_typ) : upat,
        ~rule_ty=unknown,
        ~marks=
          List.mem(duplicate_bindings, name, ~equal=String.equal)
            ? [Mark.DuplicateVar(name, unknown)] : [],
        ~ctx=ctx_bound,
        ~constraint_=Coverage.Constraint.Truth,
        m,
      );

    | Tuple(ps) =>
      let expected_labels =
        LabeledTupleStaticsHelpers.expected_labels_of_ana(ctx, ana, ps);
      let original_labels = List.map(~f=TupleEntry.known_label_name, ps);
      /* As for expressions */
      let labels_known = !List.exists(ps, ~f=TupleEntry.label_unknown);
      let first_labels = LabeledTupleStaticsHelpers.first_labels(ps);
      let (inferred_ps, modes, fits_without_unexpected) =
        LabeledTupleStaticsHelpers.match_entries(
          ctx,
          ~expected_labels,
          ana,
          ps,
        );
      let new_labels =
        List.map(inferred_ps, ~f=((inferred, p)) =>
          switch (TupleEntry.known_label_name(p)) {
          | Some(_) as label => label
          | None => inferred
          }
        );
      let duplicate_labels =
        LabeledTuple.get_duplicate_labels(
          TupleEntry.get_label,
          List.map(~f=snd, inferred_ps),
        );
      /* Each entry's type in the tuple's type and in its syn type */
      let ctx_tuple = ctx;
      let (ctx, tys, cons, m, info_pats, ps_elabs, typ_co_ctxs) =
        List.fold2_exn(
          inferred_ps,
          modes,
          ~init=(ctx, [], [], m, [], [], []),
          ~f=(
               (ctx, tys, cons, m, info_all, elabs, typ_co_ctxs),
               (inferred_label, entry),
               ana,
             ) => {
            let (info, value_elab, m) =
              go(
                ~ctx,
                ~ana=TupleEntry.value(ana),
                TupleEntry.value(entry),
                m,
              );
            let (info, m) =
              LabeledTupleStaticsHelpers.apply_inferred_label_pat(
                ~inferred_label,
                info,
                m,
              );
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
                let marks =
                  LabeledTupleStaticsHelpers.check_label(
                    ~expected_labels,
                    ~first_labels,
                    l,
                  );
                let (label_co_ctx, l_elab, m) =
                  label_to_info_map(
                    ~only_type,
                    ~ctx,
                    ~ancestors=ancestors_inclusive,
                    ~probe_ids,
                    ~marks,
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
            (
              info.ctx,
              [entry_tys, ...tys],
              [constraint_, ...cons],
              m,
              [info, ...info_all],
              [elab, ...elabs],
              [
                CoCtx.union([label_co_ctx, info.typ_co_ctx])
                |> CoCtx.mk(ctx_tuple, ctx),
                ...typ_co_ctxs,
              ],
            );
          },
        );
      let (tys, cons, info_pats, ps_elabs) = (
        List.rev(tys),
        List.rev(cons),
        List.rev(info_pats),
        List.rev(ps_elabs),
      );
      let distinct = Typ.remove_duplicate_labels(~duplicate_labels);
      let rule_tys = distinct(List.map(~f=fst, tys));
      add(
        ~typ_co_ctx=CoCtx.union(List.rev(typ_co_ctxs)),
        ~rule_ty=Prod(rule_tys) |> Typ.temp,
        ~syn_ty=Prod(distinct(List.map(~f=snd, tys))) |> Typ.temp,
        /* The errors on its labels may already say why it does not fit. */
        ~mark_mismatch=
          !fits_without_unexpected
          && !
               LabeledTupleStaticsHelpers.repeats_explain_misfit(
                 ctx,
                 ~ana,
                 ~written=List.length(ps),
                 ~distinct=List.length(rule_tys),
               ),
        ~written_size=List.length(ps),
        ~ctx,
        /* With a label twice, marked there, the pattern has more entries
           than its type, so what it matches is not known */
        ~constraint_=
          List.is_empty(duplicate_labels)
            ? Coverage.Constraint.Tuple(cons)
            : Hole(Some(Coverage.Constraint.Tuple(cons))),
        ~probe_targets=
          SubexpProbeTargets.union_all(
            List.map(~f=Info.pat_probe_targets, info_pats),
          ),
        ~label_inference=
          Some(
            LabeledTupleHelpers.derive_label_inference_info(
              ~matched=
                List.map(inferred_ps, ~f=((_, entry)) =>
                  Pat.rep_id(TupleEntry.value(entry))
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
      let (p, p_elab, m) = go(~ctx, ~ana, ~is_ap_head, p, m);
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
      let (p, p_elab, m) = go(~ctx, ~ana, ~is_ap_head, p, m);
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
    | Constructor(ctr, ty) =>
      let (syn_ctr, cms_ctr) =
        ConstructorStaticsHelpers.pat_typ(~is_ap_head, ctx, ctr, ana, ty);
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
      leaf(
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
    | Ap(fn, arg) =>
      let ctr = Pat.ctr_name(fn);
      /* As for expressions, a constructor is expected to have its own type
         in ana's sum, or else any arrow: where it does not fit, the
         application is marked, not the constructor. */
      let fn_ana =
        switch (ctr) {
        | Some(name) =>
          switch (
            ConstructorStaticsHelpers.ctr_ana_typ(
              ~pattern=true,
              ctx,
              ana,
              name,
            )
            |> Option.bind(~f=MatchedTyp.arrow(ctx))
          ) {
          | Some((ty_in, ty_out)) => Arrow(ty_in, ty_out) |> Typ.temp
          | None => Arrow(syn, syn) |> Typ.temp
          }
        | None => Arrow(syn, ana) |> Typ.temp
        };
      /* The head binds nothing, so a variable there repeats none. */
      let (fn', fn_elab, m) =
        go(
          ~ctx,
          ~duplicate_bindings=[],
          ~ana=fn_ana,
          ~is_ap_head=true,
          fn,
          m,
        );
      let m = {
        switch (ctr) {
        | Some(_) => m
        | _ =>
          let info = prepend_pat_mark(fn', Mark.ExpectedConstructor, ());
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
             ~f=
               ConstructorStaticsHelpers.ctr_ana_typ(~pattern=true, ctx, ana),
           )
        |> Option.is_none;
      let (arg, arg_elab, m) = go(~ctx, ~ana=ty_in, ~cast_variables, arg, m);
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
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          ann,
          m,
        );
      let (p, p_elab, m) =
        go(
          ~ctx,
          ~under_ascription=true,
          /* The value is cast here. */
          ~cast_variables=false,
          ~ana=ann_ty,
          p,
          m,
        );
      /* As for an ascribed expression: the mark goes on the part of the
         written type that does not fit what is expected. */
      let misfit = !Typ.is_consistent(ctx, ana, ann_ty);
      let (marked_in_type, m) =
        misfit
          ? MisfitAscription.mark(ctx, ~ann=ann_info.user_term, ~ana, m)
          : (false, m);
      add(
        ~typ_co_ctx=CoCtx.union([ann_info.co_ctx, p.typ_co_ctx]),
        ~elab_term=Asc(p_elab, embedded_typ(ctx, ann_ty)) |> rewrap,
        ~rule_ty=ann_ty,
        ~marks=[],
        ~mark_mismatch=!marked_in_type,
        ~ctx=p.ctx,
        ~probe_targets=p.probe_targets,
        ~constraint_=p.constraint_,
        m,
      );
    };

  // This is to allow lifting single values into a singleton labeled tuple when the label is not present
  if (under_ascription) {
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

        switch (Typ.tuple_type(MatchedTyp.head(ctx, e.ty))) {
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
/* Info for a type written where ctx is in scope. Its names are first
   resolved to the bindings they refer to (resolve_written), so the info
   and every type statics takes from it name bindings, not text. */
and utyp_to_info_map =
    (
      ~only_type,
      ~ctx,
      ~expects=TypExpectation.TypeExpected,
      ~ancestors,
      utyp: Typ.t,
      m: Map.t,
    )
    : (Info.typ, Map.t) =>
  resolved_utyp_to_info_map(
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
    (~only_type, ~ctx, ~ancestors, utyp: Typ.t, m: Map.t)
    : (Info.typ, Typ.t, Map.t) => {
  let (info, m) = utyp_to_info_map(~only_type, ~ctx, ~ancestors, utyp, m);
  /* A fold is how the editor shows the written type, so the type checked
     against, and shown in messages, is the one it hides (#2177) */
  let ty =
    info.ty
    |> Typ.forget_projectors
    |> Kinding.erase_kind_errors(~known=Map.kind_of(m), ctx)
    |> Typ.unbound_to_unknown(ctx);
  (info, ty, m);
}
/* Info for a type resolve_vars has already resolved: ctx binds each name
   it refers to as resolve_vars resolved it, and its binders, named apart
   there, bind as they are named.

   One type object can be in many places of a type (TypWalk), as in the type of a
   sampled value, and its info is found once. [m] has one entry for it in any case,
   by its ids. What the info says of the type, its kind, its marks and message and
   its warnings, depends on the type, on what is expected, and on what ctx says of
   the names in it, and is the same at each place where those are. Two fields are
   of the first of the places instead: the ancestors, and the names in ctx that the
   type does not have. Those are for the cursor and the editor, which ask about a
   program, where each place is an object of its own. */
and resolved_utyp_to_info_map =
    (
      ~only_type,
      ~ctx,
      ~expects=TypExpectation.TypeExpected,
      ~seen: typ_infos=TypWalk.visits(),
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
  | AnyKindExpected when TypWalk.is_long(seen) =>
    let table = TypWalk.table_for([utyp], seen);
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
  incr(TypWalk.work);
  /* When called with `AnyKindExpected`, skip the strict-Type check —
     the surrounding context (an alias body) is happy with any kind. */
  let kind_marks_for_expected_type =
      (~expects: TypExpectation.t, actual: TypKind.t): list(Mark.t) => {
    switch (expects) {
    | AnyKindExpected => []
    | TypeExpected
    | ProductExpected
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
    Kinding.erase_kind_errors(~known=Map.kind_of(m), ctx, ty);
  /* What a part of the type as written is, for a message about it. */
  let shape = (m, ty) => MatchedTyp.head(ctx, judged(m, ty));
  let path_sig = (m, ty) => Typ.path_sig(ctx, judged(m, ty));
  /* The kind of [ty], this type closed, from those recorded in [m] of its
     parts. */
  let kind = (m, ty) => Kinding.kind_of_typ(~known=Map.kind_of(m), ctx, ty);
  let ids = Typ.info_ids(utyp);
  let (term, rewrap) = Typ.unwrap(utyp);
  let names_type = name =>
    switch (Ctx.newest_tvar_or_var(ctx, name)) {
    | Some(`TVar(_)) => true
    | Some(`Var(_))
    | None => false
    };
  /* The left of a projection is a module path: one to a module statics
     knows, or one whose root names no type, so is a module or should be. */
  let rec root_names_no_type = (t: Typ.t) =>
    switch (Typ.path_root(t)) {
    | Some({ name, _ }) => !names_type(name)
    | None =>
      switch (Typ.strip_wrappers(t).term) {
      | ProdProjection(t, _) => root_names_no_type(t)
      | TypParamAp(_)
      | Path(_) when Typ.is_value_call(ctx, Typ.strip_wrappers(t)) => true
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | Var(_)
      | List(_)
      | Arrow(_)
      | Sum(_)
      | Prod(_)
      | Deferral
      | Label(_)
      | Parens(_)
      | Projector(_)
      | Rec(_)
      | Poly(_)
      | TypAbs(_)
      | TypParamAp(_)
      | TypTuple(_)
      | ProofOf(_)
      | ProdExtension(_)
      | Sig(_)
      | Path(_)
      | TypeMember(_) => false
      }
    };
  let module_path = (m, t: Typ.t) =>
    Option.is_some(path_sig(m, t)) || root_names_no_type(t);
  /* In the middle of a path (`M.P.T`) a label names a sub-module; at the end
     it names a type member. */
  let path_is_module = TypExpectation.equal(expects, ProductExpected);
  let path_member: TypExpectation.module_member =
    path_is_module ? SubModule : TypeMember;
  let path_members = (items: list(Sig.t)): list(Var.t) =>
    path_is_module
      ? Typ.sig_module_member_names(ctx, items)
      : Sig.type_names(Sig.members(items));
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
    /* [o], unless the type has a kind that is not expected here. */
    let ok_of_kind = o =>
      switch (kind_marks_for_expected_type(~expects, typ_kind)) {
      | [] => ok(o)
      | [mark, ..._] => err(mark)
      };
    /* Where entries are taken from this type, it is asked what it is, however
       it is written: `(b=p).b` is the parameter `p`, which has none. An unknown
       type may have them, or has its error where it is written; but one is also
       unknown as it has no value yet: `P` in `P.b` after `type P(a) = (b=a)`. */
    let has_entries = (message: Typ.t => Message.ok_typ) => {
      let found = shape(m, ty);
      switch (Typ.tuple_type(found)) {
      | Entries(_)
      | MayBeTuple => ok_of_kind(message(found))
      | NoTuple => err(TypWantProduct(found))
      };
    };
    switch (expects, ty.term) {
    | (_, Unknown(Hole(Invalid(token)))) => err(BadToken(token))
    | (
        TypeExpected | AnyKindExpected | ProductExpected,
        ProdProjection(pty, l),
      ) =>
      let whole_path = path_is_module ? path_sig(m, ty) : None;
      /* The projected type, or [missing] when the label names nothing. */
      let projected = (found: option(Typ.t), missing) =>
        switch (found) {
        | Some(ty') =>
          ok_of_kind(
            Message.WHNormalizedTo({
              unnormalized: ty,
              whnormalized: ty',
            }),
          )
        | None => ok(Message.TypeUnderdetermined(missing))
        };
      switch (whole_path, path_sig(m, pty), l.term) {
      | (Some(items), _, _) =>
        /* A module path (`M.P`) used as the left of a further projection. */
        ok(
          Message.ModulePath({
            path: ty,
            signature: Sig(Closed(items)) |> Typ.temp,
          }),
        )
      | (None, Some(items), Label(l)) =>
        /* `M.T`: a type member of a module path or signature alias; in
           the middle of a path (`M.P.T`), a sub-module, which `M.P` is
           not when it names a type member. */
        let items = ClosedSig.items(items);
        projected(
          Option.first_some(
            Sig.find_type_def(Sig.members(items), l),
            Option.some_if(
              Option.is_some(Sig.hidden_params(Sig.members(items), l)),
              ty,
            ),
          ),
          Message.ModuleMemberMissing(
            path_member,
            {
              name: l,
              members: path_members(items),
            },
          ),
        );
      | (None, Some(_), _) =>
        ok(Message.TypeUnderdetermined(Message.ProdProjectionBadLabel(l)))
      | (None, None, _) =>
        switch (Typ.path_prod(ctx, judged(m, pty)), l.term) {
        | (Some(tys), Label(l)) =>
          let entry = Typ.project_type(tys, l);
          let status =
            projected(
              entry,
              Message.ProdProjectionMissingLabel(
                l,
                List.filter_map(
                  ~f=t => Typ.match_tup_label(t) |> Option.map(~f=fst),
                  tys,
                ),
              ),
            );
          /* Of a module's member the label says it (path_members). */
          switch (status) {
          | ([], Some(message)) when path_is_module && Option.is_some(entry) =>
            has_entries(_ => message)
          | _ => status
          };
        | (Some(_), _) =>
          ok(Message.TypeUnderdetermined(Message.ProdProjectionBadLabel(l)))
        | (None, _) =>
          /* The left names neither a module nor a tuple type: its own node
             says why, or its type is unknown. */
          ok(
            Message.TypeUnderdetermined(
              Message.ProdProjectionUnknownLeft(pty),
            ),
          )
        }
      };
    | (
        TypeExpected | AnyKindExpected | ProductExpected,
        ProdExtension(t1, t2),
      ) =>
      switch (Typ.tuple_type(shape(m, t1)), Typ.tuple_type(shape(m, t2))) {
      | (Entries(t1s), Entries(t2s)) =>
        switch (Typ.product_extension(t1s, t2s)) {
        | Some(whnormalized) =>
          ok(
            Message.WHNormalizedTo({
              unnormalized: ty,
              whnormalized,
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
        TypeExpected | AnyKindExpected | ProductExpected,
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
        /* Callee kind unknown (e.g. unbound type var). Don't pile
           a "cannot apply" mark on top of the free-variable mark
           already reported at the callee. */
        ok(Message.Type(ty))
      | TypKind.Type => err(Mark.TypParamApplyNonArrowKind(fn_kind))
      | TypKind.Arrow(expected, _) =>
        /* The callee's result, abstracted over any deferred slots,
           whatever kinds the supplied arguments have (marked there). */
        let applied = typ_kind;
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
        } else if (!TypExpectation.equal(expects, AnyKindExpected)
                   && !TypKind.consistent(applied, TypKind.Type)) {
          err(
            Mark.TypKindMismatch({
              expected: TypKind.Type,
              actual: applied,
            }),
          );
        } else {
          switch (applied) {
          | Arrow(_) => ok(Message.TypeFunction(ty, applied))
          | Type
          | Unknown when TypExpectation.equal(expects, ProductExpected) =>
            /* An applied type alias can supply a signature, just as
               a bare alias can. Check the application kind first. */
            switch (path_sig(m, ty)) {
            | Some(items) =>
              ok(
                Message.ModulePath({
                  path: ty,
                  signature: Sig(Closed(items)) |> Typ.temp,
                }),
              )
            | None => has_entries(found => Message.Type(found))
            }
          | Type
          | Unknown => ok(Message.Type(ty))
          };
        };
      };
    | (_, Unknown(Hole(EmptyHole))) => ok(Message.Type(ty))
    | (_, Unknown(Hole(MultiHole(_tms)))) => err(TypParseFailure)
    | (ProductExpected, _) =>
      /* A root names the newest binding of its name, type or value, as
         Typ.path_root reads it: a value bound after a type alias of the
         same name is the root even when the alias could be projected. */
      let root =
        Typ.path_root(ty)
        |> Option.map(~f=({ name, _ }: Typ.path_root) =>
             (name, Ctx.newest_tvar_or_var(ctx, name))
           );
      switch (path_sig(m, ty), root) {
      | (Some(items), Some((name, Some(`TVar(_))))) =>
        /* A signature alias used as the left of a type projection. */
        ok(Message.TypeAlias(name, Sig(Closed(items)) |> Typ.temp))
      | (Some(items), _) =>
        /* A module used as the left of a type projection. */
        ok(
          Message.ModulePath({
            path: ty,
            signature: Sig(Closed(items)) |> Typ.temp,
          }),
        )
      | (None, Some((name, Some(`Var({ typ, _ }))))) =>
        /* A value variable: a module root only if its type is a
           signature, or unknown (it may be a module). */
        switch (Typ.weak_head_normalize(ctx, typ).term) {
        | Unknown(_) =>
          ok(
            Message.ModulePath({
              path: ty,
              signature: typ,
            }),
          )
        | Atom(_)
        | DrvQuoteTy(_)
        | Var(_)
        | List(_)
        | Arrow(_)
        | Sum(_)
        | Prod(_)
        | Deferral
        | Label(_)
        | Parens(_)
        | Projector(_)
        | Rec(_)
        | Poly(_)
        | TypAbs(_)
        | TypParamAp(_)
        | TypTuple(_)
        | ProofOf(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | Path(_)
        | TypeMember(_)
        | Sig(_) =>
          err(
            TypWantModule({
              name: TyVar.written(name),
              typ,
            }),
          )
        }
      | (None, Some((name, None))) =>
        err(TypFreePathRoot(TyVar.written(name)))
      | (None, Some((_, Some(`TVar(_)))) | None) =>
        has_entries(found =>
          switch (root) {
          | Some((name, _)) => Message.TypeAlias(name, found)
          | None => Message.Type(found)
          }
        )
      };
    | (VariantExpected(Unique, sum_ty), Var(name))
    | (ConstructorExpected(Unique, sum_ty), Var(name)) =>
      ok(Message.Variant(TyVar.written(name), sum_ty))
    | (VariantExpected(Duplicate, _), Var(name))
    | (ConstructorExpected(Duplicate, _), Var(name)) =>
      err(TypDuplicateConstructor(TyVar.written(name)))
    | (TypeExpected | AnyKindExpected, Var(name)) =>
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
        ok_of_kind(
          Message.TypeAlias(name, Typ.weak_head_normalize(ctx, ty)),
        )
      }
    | (TypeExpected | AnyKindExpected, Label(_)) => ok(Message.Type(ty))
    | (ConstructorExpected(_), _)
    | (VariantExpected(_), _) => err(TypWantConstructorFoundType(ty))
    | (TypeExpected | AnyKindExpected, TypTuple(_)) =>
      /* `TypTuple` is the multi-arg bundle inside a `TypParamAp` —
         not a stand-alone type. Elements are checked at the
         enclosing `TypParamAp` site. */
      ok(Message.Default)
    /* Where a type is expected, a form with no rule of its own above is judged
       by its kind alone. */
    | (TypeExpected | AnyKindExpected, _) =>
      ok_of_kind(
        switch (typ_kind) {
        | Arrow(_) => Message.TypeFunction(ty, typ_kind)
        | Type
        | Unknown => Message.Type(ty)
        },
      )
    };
  };
  /* [ty] is [utyp] closed, built from the children's closed types. */
  let add_with_status =
      (
        ~expects=expects,
        ~utyp=utyp,
        ~co_ctx: CoCtx.t,
        ~ty: Typ.t,
        ~typ_kind=kind(m, ty),
        ~marks: list(Mark.t),
        ~message: option(Message.t),
        ~warnings=[],
        m,
      ) => {
    let cls: Cls.t =
      switch (expects, Typ.cls_of_term(utyp.term), ty.term) {
      | (
          TypExpectation.VariantExpected(_) |
          TypExpectation.ConstructorExpected(_),
          Var,
          _,
        ) =>
        Cls.Typ(Constructor)
      /* A path's root that names no type: a module, or a value or name
         that should be one. */
      | (ProductExpected, Var, Var(name)) when !names_type(name) =>
        Cls.Typ(ModuleRef)
      | (_, ProdProjection, ProdProjection(pty, _)) when module_path(m, pty) =>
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
      warnings,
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
        ~warnings=[],
        m,
      ) => {
    let (marks, ok_msg) =
      status_for_node(~expects, ~typ_kind, ~ap_kinds?, ty, m);
    add_with_status(
      ~expects,
      ~co_ctx,
      ~ty,
      ~typ_kind,
      ~marks,
      ~message=Option.map(~f=x => Message.TypOk(x), ok_msg),
      ~warnings,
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
    resolved_utyp_to_info_map(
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
      ~seen=TypWalk.under(TPat.tyvars_of(utpat), seen),
      body,
      m,
    );
  /* The info of a binder shows it as written. */
  let binder_info = (~alias_kind=?, tp, m) =>
    utpat_to_info_map(
      ~only_type,
      ~alias_kind?,
      ~ctx,
      ~ancestors=ancestors_inclusive,
      TPat.to_written(tp),
      m,
    );
  /* A node that wraps [t], as [wrap] does its type, and is otherwise it. */
  let wrapping = (t: Typ.t, wrap: Typ.t => Typ.term, m) =>
    switch (expects) {
    | TypeExpected
    | AnyKindExpected =>
      let (inner, m) = go(~expects, t, m);
      add_with_status(
        ~co_ctx=inner.co_ctx,
        ~ty=wrap(inner.ty) |> rewrap,
        ~marks=inner.marks,
        ~message=inner.message,
        m,
      );
    | ProductExpected =>
      /* What is wrong with the left of a path is said once, on what is
         wrapped. A wrapper around a broken type is itself a parse failure. */
      let (inner, m) = go(~expects, t, m);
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
      let (inner, m) = go(t, m);
      add(~co_ctx=inner.co_ctx, ~ty=wrap(inner.ty) |> rewrap, m);
    };
  let invalid_path = problem =>
    add_with_status(
      ~co_ctx=CoCtx.empty,
      ~ty=Typ.temp(Unknown(Internal)),
      ~marks=[TypInvalidPath(problem)],
      ~message=None,
      m,
    );
  switch (term) {
  /* A literal can only occur as a value argument, which as_expression
     checks. Recover even in a binder's type-only pass, before its RHS
     is checked against the annotation. */
  | Path(Literal(_)) => invalid_path(LiteralType)
  /* For the remaining forms only this node's type can be read (see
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
  | Unknown(Hole(MultiHole(tms))) =>
    let (co_ctxs, _, m) =
      multi(~only_type, ~ctx, ~ancestors=ancestors_inclusive, m, tms);
    add(~co_ctx=CoCtx.union(co_ctxs), ~ty=utyp, m);
  | Unknown(_)
  | DrvQuoteTy(_)
  | Atom(_)
  | Label(_)
  /* Names are resolved in this function's status rules */
  | TypeMember(_) => leaf(~ty=utyp, m)
  | Path(_)
  | TypParamAp(_)
      when
        Typ.is_value_call(
          ~in_path=TypExpectation.equal(expects, ProductExpected),
          ctx,
          utyp,
        ) =>
    switch (expects, ModuleHelpers.as_expression(ctx, utyp)) {
    | (ProductExpected, Ok(e)) =>
      let (info, _, m) =
        uexp_to_info_map(
          ~only_type,
          ~ctx,
          ~ancestors=ancestors_inclusive,
          e,
          m,
        );
      let ty = TypeDecl.close(ctx, utyp);
      let signature = info.syn_ty;
      let marks =
        switch (Typ.weak_head_normalize(ctx, signature).term) {
        | Unknown(_)
        | Sig(_) => info.marks
        /* Keep existing errors. Only a known non-module needs a new one. */
        | _ when List.is_empty(info.marks) => [
            Mark.TypWantModule({
              name: Typ.pretty_print(ty),
              typ: signature,
            }),
          ]
        | _ => info.marks
        };
      add_with_status(
        ~co_ctx=info.co_ctx,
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
    | (_, Error(problem)) => invalid_path(problem)
    /* A value call can only be the left side of a selection. */
    | (_, Ok(_)) => invalid_path(MissingSelection(Typ.pretty_print(utyp)))
    }
  | Path(Narrow(_) | Instantiate(_)) => invalid_path(ComputedArgument)
  | Var(name) =>
    /* Only the root of a path can name a value. */
    let co_ctx =
      switch (expects) {
      | ProductExpected =>
        ModuleHelpers.root_co_ctx(ctx, ~id=Typ.rep_id(utyp), name)
      | TypeExpected
      | AnyKindExpected
      | ConstructorExpected(_)
      | VariantExpected(_) => CoCtx.empty
      };
    add(~co_ctx, ~ty=utyp, m);
  | List(t) =>
    let (t, m) = go(t, m);
    add(~co_ctx=t.co_ctx, ~ty=List(t.ty) |> rewrap, m);
  | Parens(t) => wrapping(t, t => Parens(t), m)
  | Projector(d, t) => wrapping(t, t => Projector(d, t), m)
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
          : Some(
              Option.value(Map.kind_of(m, slot), ~default=TypKind.Unknown),
            )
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
    let first_labels = LabeledTupleStaticsHelpers.first_labels(ts);
    let (m, entries) =
      List.fold_map(
        ts,
        ~init=m,
        ~f=(m, entry: TupleEntry.t(Typ.t)) => {
          let (label_co_ctx, m) =
            switch (entry) {
            | Labeled(_, l, _) =>
              let marks =
                LabeledTupleStaticsHelpers.check_label(
                  ~expected_labels=None,
                  ~first_labels,
                  l,
                );
              label_to_info_map(
                ~only_type,
                ~ctx,
                ~ancestors=ancestors_inclusive,
                ~marks,
                l,
                m,
              )
              |> (((co_ctx, _, m)) => (co_ctx, m));
            | Unlabeled(_) => (CoCtx.empty, m)
            };
          let (t, m) = go(TupleEntry.value(entry), m);
          (
            m,
            (
              CoCtx.union([label_co_ctx, t.co_ctx]),
              TupleEntry.map_type(_ => t.ty, entry),
            ),
          );
        },
      );
    let (co_ctxs, entries) = List.unzip(entries);
    add(~co_ctx=CoCtx.union(co_ctxs), ~ty=Prod(entries) |> rewrap, m);
  | ProdProjection(t, label) =>
    let (t, m) = go(~expects=ProductExpected, t, m);
    /* What the label may name, for completion, whether it names a member of a
       module, and what is wrong with it. */
    let (dot_labels, is_member, marks: list(Mark.t)) =
      switch (path_sig(m, t.ty)) {
      | Some(items) =>
        let items = ClosedSig.items(items);
        let hidden =
          root_names_no_type(t.ty) || path_is_module
            ? []
            : List.filter_map(
                Sig.members(items),
                ~f=
                  fun
                  | Type(x, Hidden(_)) => Some(x)
                  | Val(_)
                  | Type(_, Visible(_)) => None,
              );
        let hidden_by_signature = List.mem(hidden, _, ~equal=String.equal);
        let members =
          List.filter(path_members(items), ~f=Fn.non(hidden_by_signature));
        let marks =
          switch (label.term) {
          | Label(name) when hidden_by_signature(name) => [
              Mark.HiddenType(SignatureOnly(name)),
            ]
          | Label(name)
              when
                !Sig.has_hole_item(items)
                && !List.mem(members, name, ~equal=String.equal) => [
              Mark.ModuleTypeMemberNotFound(
                path_member,
                {
                  name,
                  members,
                },
              ),
            ]
          | Label(_)
          | ExplicitNonlabel
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => []
          };
        (members, true, marks);
      /* A module statics does not know: any member may be named, and the root
         says what is wrong with it, if anything. */
      | None when root_names_no_type(t.ty) => ([], true, [])
      | None =>
        switch (Typ.path_prod(ctx, judged(m, t.ty))) {
        | None => ([], false, [])
        | Some(ts) =>
          let labels =
            List.filter_map(~f=Typ.match_tup_label, ts) |> List.map(~f=fst);
          switch (label.term) {
          | Label(name) when Option.is_none(Typ.project_type(ts, name)) => (
              labels,
              false,
              [InvalidLabel(name, labels)],
            )
          | Label(_)
          | ExplicitNonlabel
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => (labels, false, [])
          };
        }
      };
    let labels_to_apply =
      switch (expects) {
      | TypeExpected
      | ProductExpected =>
        List.filter(dot_labels, ~f=name =>
          switch (
            Kinding.kind_of_typ(
              ctx,
              ProdProjection(t.ty, Label.temp(Label(name))) |> Typ.temp,
            )
          ) {
          | Arrow(_) => true
          | Unknown
          | Type => false
          }
        )
      | AnyKindExpected
      | ConstructorExpected(_)
      | VariantExpected(_) => []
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
    add(
      ~co_ctx=CoCtx.union([t.co_ctx, label_co_ctx]),
      ~ty=ProdProjection(t.ty, label) |> rewrap,
      m,
    );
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
            ~ty_sum=utyp,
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
  | ProofOf(e) =>
    let (e, _, m) =
      uexp_to_info_map(
        ~only_type,
        ~ctx,
        ~ancestors=ancestors_inclusive,
        ~ana=Atom(Bool) |> Typ.temp,
        e,
        m,
      );
    add(~co_ctx=e.co_ctx, ~ty=utyp, m);
  | Rec(utpat, tbody) =>
    /* The body is read with the binder standing for the whole type, closed, so
       whatever it expands to is closed. */
    let ty = TypeDecl.close(ctx, utyp);
    /* The kind of the body, whatever is expected here: the `rec` is marked
       if it is not the kind it should have, and its body is not again. Its
       variable has it too, so it is found before the body is gone through. */
    let typ_kind = kind(m, ty);
    let ctx_body =
      switch (TPat.tyvar_of_utpat(utpat)) {
      | Some(name) =>
        Typ.bind_named(
          ctx,
          ~name,
          ~typ_kind,
          TPat.unwrap_parens(utpat),
          Singleton(ty),
        )
      | None => ctx
      };
    let (binder, m) = binder_info(~alias_kind=typ_kind, utpat, m);
    let (body, m) =
      under(~ctx_body, ~expects=AnyKindExpected, utpat, tbody, m);
    add(
      ~co_ctx=CoCtx.union([binder.co_ctx, body.co_ctx]),
      ~ty,
      ~typ_kind,
      ~warnings=Warning.rec_type(ctx, utpat, ty),
      m,
    );
  | Sig(s) =>
    /* Written items scope sequentially, each read where the earlier ones
       are bound; a closed item refers to an earlier one by where it is. An
       item that binds nothing is marked where it is written. */
    let marks = (closed: TypeDecl.sig_item_closed): list(Mark.t) =>
      switch (closed) {
      | Item(_)
      | BaseType => []
      | Duplicate(member) => [SigDuplicateMember(member)]
      | NotAName => [SigLetNotAName]
      };
    let (scoped, ty) =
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
          Sig(Closed(TypeDecl.closed_of_scopes(scopes))) |> rewrap,
        );
      | Closed(items) => (
          List.map(
            ~f=item => (ctx, item, [], Sig.member_of_item(item), None),
            ClosedSig.items(items),
          ),
          utyp,
        )
      };
    let (m, co_ctxs) =
      List.fold_map(
        scoped,
        ~init=m,
        ~f=(m, (ctx_item, item, marks, member, scope)) => {
          let (co_ctx, _, m) =
            sig_to_info_map(
              ~only_type,
              ~ctx=ctx_item,
              ~ancestors=ancestors_inclusive,
              ~marks,
              ~member,
              ~scope,
              item,
              m,
            );
          (m, CoCtx.mk(ctx, ctx_item, co_ctx));
        },
      );
    add(~co_ctx=CoCtx.union(co_ctxs), ~ty, m);
  };
}
and utpat_to_info_map =
    (
      ~only_type,
      ~at_alias_head=false,
      ~alias_kind: option(TypKind.t)=?,
      ~ctx,
      ~ancestors,
      ~warnings=[],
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
  let ids = IdTagged.ids(utpat);
  let term = IdTagged.term_of(utpat);
  let rec status_for_node =
          (utpat: TPat.t): (list(Mark.t), option(Message.ok_tpat)) =>
    switch (utpat.term) {
    /* `Parens` is transparent — the cursor inspector entry for a
       parens tile shows the inner node's info (class and message),
       matching the exp/pat/typ convention. */
    | Parens(inner) => status_for_node(inner)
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
    let st = status_for_node(utpat);
    let info: Info.tpat = {
      cls: Cls.TPat(TPat.cls_of_term(utpat.term)),
      ancestors,
      marks: fst(st),
      message: Option.map(~f=x => Message.TPatOk(x), snd(st)),
      warnings,
      ctx,
      co_ctx,
      user_term: utpat,
    };
    (info, add_info(ids, InfoTPat(info), m));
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
      multi(~only_type, ~ctx, ~ancestors=ancestors_inclusive, m, tms);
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
  | Parens(inner) =>
    /* `Parens` is transparent — propagate `at_alias_head` and `alias_kind`
       so e.g. `type (T(a)) = …` recognizes the inner `T(a)` as an alias
       head with the right kind. */
    let (inner, m) =
      utpat_to_info_map(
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
    resolved_utyp_to_info_map(~only_type, ~ctx, ~ancestors, ~expects, ~seen);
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
        {
          term: Var(TyVar.of_written(ctr)),
          annotation: IdTagged.IdTag.mk_internal(ann.ids),
        },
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
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      r: Rul.t,
      m: Map.t,
    )
    : (CoCtx.t, Any.t, Map.t) =>
  /* NOTE: This function is only used for rules that are not properly positioned in cases.
     Properly positioned rules would already have been removed in maketerm and became part
     of case expressions, so we don't need to worry about them here. */
  switch (r.term) {
  | Rules(scrut, rules) =>
    /* Treat rules not properly positioned in cases as multiholes.
     * Properly positioned rules would already have been removed
     * in maketerm and became part of case expressions */
    let tms =
      List.concat_map(rules, ~f=((p, e)) =>
        [Grammar.Pat(p), Grammar.Exp(e)]
      );
    any_to_info_map(
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids,
      Exp({
        term: MultiHole([Exp(scrut), ...tms]),
        annotation: r.annotation,
      }),
      m,
    );
  | MultiHole(tms) =>
    let (co_ctxs, _, m) =
      multi(~only_type, ~ctx, ~ancestors, ~probe_ids, m, tms);
    (CoCtx.union(co_ctxs), Rul(r), m);
  | Invalid(_) => (CoCtx.empty, Rul(r), m)
  }
and mod_to_info_map =
    (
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
  let ids = IdTagged.ids(m_term);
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
        exported_modules: [],
        scope_co_ctx: CoCtx.empty,
      }),
      m,
    );
  switch (m_term.term) {
  | Invalid(_)
  | EmptyHole => (CoCtx.empty, Mod(m_term), add_mod_info(m))
  | MultiHole(tms) =>
    let (co_ctxs, _, m) =
      multi(~only_type, ~ctx, ~ancestors, ~probe_ids, m, tms);
    (CoCtx.union(co_ctxs), Mod(m_term), add_mod_info(m));
  | ModLet(_, p, e)
  | ModRenamed(_, p, e) =>
    let (co_ctx_e, _, m) =
      any_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, Exp(e), m);
    let (co_ctx_p, _, m) =
      any_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, Pat(p), m);
    (CoCtx.union([co_ctx_e, co_ctx_p]), Mod(m_term), add_mod_info(m));
  | ModType(_, tp, t) =>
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
    let (co_ctx, _, m) =
      any_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, Exp(e), m);
    (co_ctx, Mod(m_term), m);
  | ModuleMod(_, mp, e) =>
    let (co_ctx_mp, _, m) =
      any_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, MPat(mp), m);
    let (co_ctx_e, _, m) =
      any_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, Exp(e), m);
    (CoCtx.union([co_ctx_mp, co_ctx_e]), Mod(m_term), add_mod_info(m));
  | ModVal(_, e) =>
    let (co_ctx, _, m) =
      any_to_info_map(~only_type, ~ctx, ~ancestors, ~probe_ids, Exp(e), m);
    (co_ctx, Mod(m_term), add_mod_info(m));
  };
}
/* The declaration `type tpat = def` where [ctx] is in scope, in an expression,
   a module or a signature alike: its head, its definition and its warnings.
   [decl] is what it means there (TypeDecl.resolve). */
and type_decl_to_info_map =
    (
      ~only_type,
      ~ctx,
      ~ancestors,
      ~decl: option(TypeDecl.t),
      tpat: TPat.t,
      def: Typ.t,
      m: Map.t,
    )
    : (type_declared, Map.t) => {
  let head = (~alias_kind, ~warnings=[], m) =>
    utpat_to_info_map(
      ~only_type,
      ~at_alias_head=true,
      ~alias_kind,
      ~ctx,
      ~ancestors,
      ~warnings,
      TPat.to_written(tpat),
      m,
    );
  switch (decl) {
  | Some(decl) when !Ctx.is_base_typ(decl.written) =>
    let (head, m) =
      head(
        ~alias_kind=decl.kind,
        ~warnings=Warning.type_binding(ctx, decl.binder, decl.typ),
        m,
      );
    let ctx_alias = TypeDecl.bind(ctx, decl);
    /* Where the definition's info is read. The alias is in scope there, as it
       was where its names were resolved. */
    let ctx_def =
      switch (decl.meaning) {
      | Plain => TypeDecl.bind(~kind=Abstract, ctx, decl)
      | Recursive(_) => ctx_alias
      };
    /* The definition as resolved, where the alias and any head parameters
       bind themselves, so the info names each binder as [decl.typ] does. */
    let (def_info, m) =
      resolved_utyp_to_info_map(
        ~only_type,
        ~ctx=TypeDecl.bind_params(ctx_def, decl.params),
        ~ancestors,
        ~expects=TypExpectation.AnyKindExpected,
        decl.def,
        m,
      );
    let m = {
      /* The definition is where a type that needs its own entries has its error, and
         no use of it: a use cannot tell this from a hole in the definition. */
      List.fold(TypeDecl.needs_entries_of_itself(decl), ~init=m, ~f=(m, ty) =>
        switch (Map.lookup(Typ.rep_id(ty), m)) {
        | Some(info) when List.is_empty(Info.marks_of(info)) =>
          append_mark_typ(m, ty, [TypWantProduct(ty)])
          |> Option.value(~default=m)
        | Some(_)
        | None => m
        }
      );
    };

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
        Typ.bind_tpat_abstract(~site=false, ~skip_base=true, ctx, param)
        |> fst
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
      s_term: Sig.t,
      m: Map.t,
    )
    : (CoCtx.t, Any.t, Map.t) => {
  /* ctx is where the item is written: in a signature, the type members
     before it are in scope. [scope] is how the signature read it. */
  let ids = IdTagged.ids(s_term);
  let cls = Cls.Sig(Sig.cls_of_term(s_term.term));
  let own_marks: list(Mark.t) =
    switch (s_term.term) {
    | SigLet(Private, _)
    | SigType(Private, _, _)
    | SigModule(Private, _) => [HiddenType(PrivateInSignature)]
    | SigLet(Readonly, _)
    | SigType(Readonly, _, None)
    | SigModule(Readonly, _) => [HiddenType(MisplacedReadonly)]
    | Invalid(token) => [BadToken(token)]
    | MultiHole(_) => [IsMulti]
    | EmptyHole
    | SigLet(_)
    | SigType(_, _, _)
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
  | Invalid(_)
  | EmptyHole => (CoCtx.empty, Sig(s_term), add_sig_info(m))
  | MultiHole(tms) =>
    let (co_ctxs, _, m) =
      multi(~only_type, ~ctx, ~ancestors, ~probe_ids, m, tms);
    /* A broken signature item reports its own syntax error. Do not mark
       its children too: an expression like [1] is valid in its own sort. */
    /* A broken item shares the ids of the term it holds. If that is a syntax
       error itself, it says best what is wrong. */
    let is_said =
      Map.lookup(IdTagged.rep_id(s_term), m)
      |> Option.exists(~f=Info.is_syntax_error);
    let m = is_said ? add_missing_info(ids, info, m) : add_sig_info(m);
    (CoCtx.union(co_ctxs), Sig(s_term), m);
  | SigLet(_, p) =>
    let hole_co_ctx =
      CoCtx.singleton(
        "$hole",
        IdTagged.rep_id(s_term),
        Unknown(Internal) |> Typ.temp,
      );
    let (p, _, m) =
      upat_to_info_map(
        ~only_type,
        ~is_synswitch=false,
        ~co_ctx=hole_co_ctx,
        ~signature_item=true,
        ~ancestors,
        ~ctx,
        ~probe_ids,
        p,
        m,
      );
    (p.typ_co_ctx, Sig(s_term), add_sig_info(m));
  | SigType(_, tp, None) =>
    let (head, m) =
      utpat_to_info_map(
        ~only_type,
        ~ctx,
        ~ancestors,
        ~at_alias_head=true,
        ~alias_kind=Sig.hidden_kind(snd(Typ.head_and_params(tp))),
        tp,
        m,
      );
    (head.co_ctx, Sig(s_term), add_sig_info(m));
  | SigType(q, tp, Some(t)) =>
    let decl =
      switch (scope) {
      | Some(scope) => scope.decl
      | None => TypeDecl.resolve(ctx, tp, t)
      };
    let (d, m) =
      type_decl_to_info_map(~only_type, ~ctx, ~ancestors, ~decl, tp, t, m);
    let m =
      switch (q, member) {
      | (Readonly, Some(Type(_, Hidden(_, Some(ty)))))
          when !Sig.is_sum(ty) =>
        append_mark_any(m, Typ(t), [HiddenType(ExpectedSum)])
      | _ => m
      };
    (d.co_ctx, Sig(s_term), add_sig_info(m));
  | SigModule(_, mp) =>
    let (co_ctx, _, m) =
      mpat_to_info_map(
        ~signature_item=true,
        ~only_type,
        ~ctx,
        ~ancestors,
        mp,
        m,
      );
    (co_ctx, Sig(s_term), add_sig_info(m));
  };
}
/* A module's name, with its type or without, is checked as the pattern it is
   (MPat.to_pat), and shown as a module's name, with that pattern's marks. */
and mpat_to_info_map =
    (
      ~signature_item=false,
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      mp_term: MPat.t,
      m: Map.t,
    )
    : (CoCtx.t, Any.t, Map.t) => {
  let (pat, _, m) =
    upat_to_info_map(
      ~signature_item,
      ~only_type,
      ~is_synswitch=false,
      ~co_ctx=
        CoCtx.singleton(
          "$hole",
          IdTagged.rep_id(mp_term),
          Unknown(Internal) |> Typ.temp,
        ),
      ~ancestors,
      ~ctx,
      ~probe_ids,
      MPat.to_pat(mp_term),
      m,
    );
  let rec show_as_name = (~ancestors, mp: MPat.t, m) => {
    let m =
      switch (mp.term) {
      | Asc(inner, _)
      | Arguments(inner, _)
      | TypeParams(inner, _) =>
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
      IdTagged.ids(mp),
      InfoMPat({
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
  (pat.typ_co_ctx, MPat(mp_term), show_as_name(~ancestors, mp_term, m));
}
/* ~marks are the errors only the label's context can see, like a label
   the analyzed type doesn't have. ~cls is for one that names a member of a
   module. */
and label_to_info_map =
    (
      ~only_type,
      ~ctx,
      ~ancestors,
      ~probe_ids: Id.Map.t(unit)=Id.Map.empty,
      ~marks as context_marks: list(Mark.t)=[],
      ~dot_labels: list(string)=[],
      ~labels_to_apply: list(string)=[],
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
          ~only_type,
          ~ctx,
          ~ancestors=[Label.rep_id(l), ...ancestors],
          ~probe_ids,
          m,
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
  | Invalid(_) => (co_ctx, l_elab, add_info(IdTagged.ids(l), info, m))
  };
};

/* Only a rule knows that what it goes to is applied, or written at a type. */
let uexp_to_info_map =
  uexp_to_info_map(
    ~is_ap_head=false,
    ~ana_written=false,
    ~result=true,
    ~settling=Unsettled,
  );

/* Outside of a let's passes, every info is wanted. The other arguments say
   where in a rule a pattern stands: outside, it stands on its own. */
let upat_to_info_map =
  upat_to_info_map(
    ~only_type=false,
    ~under_ascription=false,
    ~is_ap_head=false,
    ~cast_variables=false,
    ~is_param=false,
    ~probe_ids=Id.Map.empty,
    ~warn_unused=true,
    ~signature_item=false,
    ~refine_lists=true,
  );
let utyp_to_info_map = utyp_to_info_map(~only_type=false);
let utpat_to_info_map =
  utpat_to_info_map(
    ~only_type=false,
    ~at_alias_head=false,
    ~alias_kind=?None,
    ~warnings=[],
    ~duplicate_binders=[],
  );

let mk_uncached = ((ana, ctx, e, probe_ids)) => {
  /* A type from outside names bindings as a program would. */
  let ana = Typ.resolve_vars(ctx, ana);
  let (_, elab, m) =
    uexp_to_info_map(~ana, ~ctx, ~ancestors=[], ~probe_ids, e, Id.Map.empty);
  /* Some syntax nodes carry multiple equivalent ids (e.g. shard ids).
     Ensure they all resolve to the same info entry for cursor features. */
  let m_ref = ref(m);
  Exp.each_tag(
    ({ ids, _ }) =>
      switch (ids) {
      | []
      | [_] => ()
      | [_, _, ..._] =>
        List.find_map(ids, ~f=Id.Map.find(m_ref^))
        |> Option.iter(~f=info =>
             m_ref := add_missing_info(ids, info, m_ref^)
           )
      },
    e,
  );
  (m_ref^, elab);
};

/* Polymorphic compare and hash take 0.0 and -0.0 as equal, so a key holding
   a zero float literal (in `ana`, `ctx` or `e`) must also be told apart by
   `FloatLitBits.of_key`, the bits of every float literal: else an
   id-preserving edit 0.0 -> -0.0 (in the program, or in a proof type or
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
   at most one result per key class, so the total stays within the 1,000
   entries bound below. */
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

let by_key =
  Core.Memo.general(
    ~hashable=Core.Hashtbl.Hashable.poly,
    ~cache_size_bound=1000,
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
