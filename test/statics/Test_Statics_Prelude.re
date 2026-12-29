open Alcotest;
open Language;
open Poly;

/* Expectations are written in plain names, and statics names each binding
   by its site, so types are compared as written. */
let typ_equal = (a: Typ.t, b: Typ.t): bool =>
  Typ.fast_equal(
    TyVar_Util.typ_as_written(a),
    TyVar_Util.typ_as_written(b),
  );

let testable_typ = testable(Fmt.using(Typ.show, Fmt.string), typ_equal);
let testable_exp = testable(Fmt.using(Exp.show, Fmt.string), Exp.fast_equal);

/* An expected type is written as source: read it as statics reads a written
   type, its signatures closed. */
let expected_typ = (ty: Typ.t): Typ.t => {
  let ctx = Builtins.ctx_init(Some(Int));
  TypeDecl.close(ctx, Typ.resolve_vars(ctx, ty));
};

[@deriving show({ with_path: false })]
type issue =
  | Marks(list(Mark.t))
  | Warnings(list(Warning.list_item));

let source_equal = (a: Typ.source, b: Typ.source) =>
  Id.equal(a.id, b.id) && typ_equal(a.ty, b.ty);

let equal_partial_ap = (a: Mark.error_partial_ap, b: Mark.error_partial_ap) =>
  switch (a, b) {
  | (NoDeferredArgs, NoDeferredArgs) => true
  | (
      ArityMismatch({ expected: e1, actual: a1 }),
      ArityMismatch({ expected: e2, actual: a2 }),
    ) =>
    e1 == e2 && a1 == a2
  | _ => false
  };

let equal_builtin = (a: Mark.error_builtin, b: Mark.error_builtin) =>
  switch (a, b) {
  | (ToLvsMissingLabelsOnTuple(t1), ToLvsMissingLabelsOnTuple(t2)) =>
    typ_equal(t1, t2)
  | (ProjectLabelsMissingLabels(l1), ProjectLabelsMissingLabels(l2)) =>
    List.equal(String.equal, l1, l2)
  | (MissingLabels(l1), MissingLabels(l2)) =>
    List.equal(String.equal, l1, l2)
  | (PivotLabelIsNotString(t1), PivotLabelIsNotString(t2)) =>
    typ_equal(t1, t2)
  | (ArgumentMustBeTuple, ArgumentMustBeTuple) => true
  | (ArgumentMustBeListOfTuples, ArgumentMustBeListOfTuples) => true
  | (AtLeast2Arguments, AtLeast2Arguments) => true
  | (Exactly2Arguments, Exactly2Arguments) => true
  | _ => false
  };

let rec equal_mark: (Mark.t, Mark.t) => bool = (a, b) =>
  switch (a, b) {
  | (NoMeet(j1, s1), NoMeet(j2, s2)) =>
    j1 == j2 && List.equal(source_equal, s1, s2)
  | (DuplicateLabel(l1, t1), DuplicateLabel(l2, t2)) =>
    String.equal(l1, l2) && typ_equal(t1, t2)
  | (CompareFun({ ty: t1, found: f1 }), CompareFun({ ty: t2, found: f2 })) =>
    typ_equal(t1, t2)
    && typ_equal(f1.ty, f2.ty)
    && List.equal(String.equal, f1.members, f2.members)
  | (DuplicateVar(n1, t1), DuplicateVar(n2, t2)) =>
    String.equal(n1, n2) && typ_equal(t1, t2)
  | (BadToken(s1), BadToken(s2)) => String.equal(s1, s2)
  | (BadLabel(a1), BadLabel(a2)) => Any.fast_equal(a1, a2)
  | (InvalidLabel(l1, ls1), InvalidLabel(l2, ls2)) =>
    String.equal(l1, l2) && List.equal(String.equal, ls1, ls2)
  | (UnexpectedLabelSort(l1), UnexpectedLabelSort(l2)) =>
    String.equal(l1, l2)
  | (IsMulti, IsMulti) => true
  | (FreeConstructor(c1), FreeConstructor(c2)) => Constructor.equal(c1, c2)
  | (
      ExpectationMismatch({ ana: a1, syn: s1, written_size: w1 }),
      ExpectationMismatch({ ana: a2, syn: s2, written_size: w2 }),
    ) =>
    typ_equal(a1, a2)
    && typ_equal(s1, s2)
    && Option.equal(Int.equal, w1, w2)
  | (Free(v1), Free(v2)) => Var.equal(v1, v2)
  | (InexhaustiveMatch(ms1, ex1), InexhaustiveMatch(ms2, ex2)) =>
    List.equal(equal_mark, ms1, ms2) && Any.fast_equal(ex1, ex2)
  | (IsDeferral(p1), IsDeferral(p2)) => p1 == p2
  | (IsBadPartialAp(e1), IsBadPartialAp(e2)) => equal_partial_ap(e1, e2)
  | (BuiltinError(b1), BuiltinError(b2)) => equal_builtin(b1, b2)
  | (
      InvalidUseMode({ bad_typ: b1, inner_typ: i1 }),
      InvalidUseMode({ bad_typ: b2, inner_typ: i2 }),
    ) =>
    typ_equal(b1, b2) && typ_equal(i1, i2)
  | (
      IsLivelitName({ name: n1, exp_t: e1 }),
      IsLivelitName({ name: n2, exp_t: e2 }),
    ) =>
    String.equal(n1, n2) && typ_equal(e1, e2)
  | (BadTrivAp(t1), BadTrivAp(t2)) => typ_equal(t1, t2)
  | (DotOperatorRequiresTuple, DotOperatorRequiresTuple) => true
  | (TupleExtensionRequiresTuples, TupleExtensionRequiresTuples) => true
  | (LabelNotFound(l1, ls1), LabelNotFound(l2, ls2)) =>
    String.equal(l1, l2) && List.equal(String.equal, ls1, ls2)
  | (ProofEscapes(x), ProofEscapes(y)) => String.equal(x, y)
  | (ModuleMissingMembers(ns1), ModuleMissingMembers(ns2)) =>
    List.equal(String.equal, ns1, ns2)
  | (ModuleMemberNotFound(nf1), ModuleMemberNotFound(nf2)) =>
    Mark.equal_member_not_found(nf1, nf2)
  | (ModuleMemberIsType(n1), ModuleMemberIsType(n2)) => String.equal(n1, n2)
  | (SigDuplicateMember(m1), SigDuplicateMember(m2)) => Sig.same_kind(m1, m2)
  | (HiddenType(a), HiddenType(b)) => Mark.equal_hidden_error(a, b)
  | (ModuleTypeMemberNotFound(mm1, nf1), ModuleTypeMemberNotFound(mm2, nf2)) =>
    TypExpectation.equal_module_member(mm1, mm2)
    && Mark.equal_member_not_found(nf1, nf2)
  | (TypDotOnType(t1, l1), TypDotOnType(t2, l2)) =>
    typ_equal(t1, t2)
    && Option.equal(String.equal, Label.name(l1), Label.name(l2))
  | (
      TypWantModule({ name: n1, typ: t1 }),
      TypWantModule({ name: n2, typ: t2 }),
    ) =>
    String.equal(n1, n2) && typ_equal(t1, t2)
  | (
      ModuleTypeMemberMismatch({ name: n1, expected: e1, actual: a1 }),
      ModuleTypeMemberMismatch({ name: n2, expected: e2, actual: a2 }),
    ) =>
    String.equal(n1, n2) && typ_equal(e1, e2) && typ_equal(a1, a2)
  | (BadOperator(s1), BadOperator(s2)) => String.equal(s1, s2)
  | (BadLivelitModel(t1), BadLivelitModel(t2)) => typ_equal(t1, t2)
  | (BadTheorem(t1), BadTheorem(t2)) => typ_equal(t1, t2)
  | (Redundant, Redundant) => true
  | (CtrPatMissingArg(a), CtrPatMissingArg(b)) => Constructor.equal(a, b)
  | (ExpectedConstructor, ExpectedConstructor) => true
  | (ExpectedSignatureName, ExpectedSignatureName) => true
  | (ExpectedStringLiteral, ExpectedStringLiteral) => true
  | (TypFreeTypeVariable(a), TypFreeTypeVariable(b)) => String.equal(a, b)
  | (
      TypVariableCalled({ name: n1, called: c1 }),
      TypVariableCalled({ name: n2, called: c2 }),
    ) =>
    String.equal(n1, n2) && String.equal(c1, c2)
  | (
      TypKindMismatch({ expected: e1, actual: a1 }),
      TypKindMismatch({ expected: e2, actual: a2 }),
    ) =>
    TypKind.equal(e1, e2) && TypKind.equal(a1, a2)
  | (TypParamApplyNonArrowKind(a), TypParamApplyNonArrowKind(b)) =>
    TypKind.equal(a, b)
  | (TypDuplicateConstructor(c1), TypDuplicateConstructor(c2)) =>
    Constructor.equal(c1, c2)
  | (TypWantPath, TypWantPath)
  | (TypWantTypeFoundAp, TypWantTypeFoundAp) => true
  | (TypWantProduct(t1), TypWantProduct(t2)) => typ_equal(t1, t2)
  | (TypEntryDependsOnItself(t1), TypEntryDependsOnItself(t2)) =>
    typ_equal(t1, t2)
  | (TypWantConstructorFoundType(t1), TypWantConstructorFoundType(t2)) =>
    typ_equal(t1, t2)
  | (TypWantConstructorFoundAp, TypWantConstructorFoundAp) => true
  | (TypParseFailure, TypParseFailure) => true
  | (TPatShadowsType(s1, src1), TPatShadowsType(s2, src2)) =>
    String.equal(s1, s2) && src1 == src2
  | (TPatNotAVar(e1), TPatNotAVar(e2)) => e1 == e2
  | (TPatParamNotAtAliasHead(s1), TPatParamNotAtAliasHead(s2)) => s1 == s2
  | (
      TypFunApplyArityMismatch({ expected: e1, actual: a1 }),
      TypFunApplyArityMismatch({ expected: e2, actual: a2 }),
    ) =>
    e1 == e2 && a1 == a2
  | (
      TypParamApplyArityMismatch({
        callee: c1,
        callee_kind: k1,
        expected: e1,
        actual: a1,
      }),
      TypParamApplyArityMismatch({
        callee: c2,
        callee_kind: k2,
        expected: e2,
        actual: a2,
      }),
    ) =>
    typ_equal(c1, c2) && TypKind.equal(k1, k2) && e1 == e2 && a1 == a2
  /* Mismatched constructors. Every constructor is listed on the left (no
     wildcard) so a new Mark.t constructor must be compared above. The right
     side is ignored because each like pair is matched above, and marks of
     different constructors are never equal. */
  | (
      BuiltinError(_) | Free(_) | IsBadPartialAp(_) | InexhaustiveMatch(_) |
      InvalidUseMode(_) |
      BadTrivAp(_) |
      DotOperatorRequiresTuple |
      TupleExtensionRequiresTuples |
      LabelNotFound(_) |
      ProofEscapes(_) |
      ModuleMissingMembers(_) |
      ModuleMemberNotFound(_) |
      ModuleMemberIsType(_) |
      SigDuplicateMember(_) |
      BadOperator(_) |
      BadLivelitModel(_) |
      BadTheorem(_) |
      IsLivelitName(_) |
      ExpectationMismatch(_) |
      ModuleTypeMemberMismatch(_) |
      BadToken(_) |
      BadLabel(_) |
      InvalidLabel(_) |
      UnexpectedLabelSort(_) |
      TPatShadowsType(_) |
      TPatNotAVar(_) |
      TPatParamNotAtAliasHead(_) |
      TypFreeTypeVariable(_) |
      TypVariableCalled(_) |
      TypKindMismatch(_) |
      TypParamApplyNonArrowKind(_) |
      TypParamApplyArityMismatch(_) |
      TypFunApplyArityMismatch(_) |
      TypDuplicateConstructor(_) |
      TypWantPath |
      TypWantTypeFoundAp |
      TypWantProduct(_) |
      HiddenType(_) |
      ModuleTypeMemberNotFound(_) |
      TypDotOnType(_) |
      TypWantModule(_) |
      TypEntryDependsOnItself(_) |
      TypWantConstructorFoundType(_) |
      TypWantConstructorFoundAp |
      TypParseFailure |
      IsDeferral(_) |
      FreeConstructor(_) |
      CtrPatMissingArg(_) |
      CompareFun(_) |
      NoMeet(_) |
      Redundant |
      ExpectedConstructor |
      ExpectedSignatureName |
      ExpectedStringLiteral |
      IsMulti |
      DuplicateLabel(_) |
      DuplicateVar(_),
      _,
    ) =>
    false
  };

let equal_issue = (a: issue, b: issue): bool =>
  switch (a, b) {
  | (Marks(xs), Marks(ys)) => List.equal(equal_mark, xs, ys)
  | (Warnings(xs), Warnings(ys)) =>
    List.equal(Warning.equal_list_item, xs, ys)
  | (Marks(_), Warnings(_))
  | (Warnings(_), Marks(_)) => false
  };

let testable_issue: testable(issue) =
  testable(Fmt.using(show_issue, Fmt.string), equal_issue);

/* Whether a type has a name in it, free or bound. */
let has_names: Typ.t => bool =
  TypWalk.somewhere((ty: Typ.t) =>
    switch (ty.term) {
    | Var(_)
    | TypeMember(_)
    | Poly(_)
    | TypAbs(_)
    | Rec(_)
    | Sig(_)
    | ProofOf(_)
    /* A hole can hold types. */
    | Unknown(_) => true
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | Deferral
    | Parens(_)
    | Projector(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    | Prod(_)
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypParamAp(_)
    | TypTuple(_) => false
    }
  );

/* A path can depend on a maker bound after its argument, or the
   other way around. Check the declaration at the maker's site.
   Only value roots covered by that very path may have departed. */
let declared_hidden = (map: Statics.Map.t, t) =>
  switch (Option.bind(Typ.long_path_root(t), ~f=TyVar.site)) {
  | Some(Binder(id)) =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoPat(p)) => Option.is_some(Typ.hidden_path(p.ctx, t))
    | _ => false
    }
  | _ => false
  };

/* The types statics gives a term that name a type variable its context does
   not bind. Statics resolves every name in a type that enters it to the binding
   it means, and calls one that nothing binds unknown: a name left over is read
   as unknown, so nothing that is checked against it is an error. */
let unresolved_types = (map: Statics.Map.t): list(string) => {
  /* In the proposition of a proof type, a name with an error that nothing binds
     it is left as written. That matches no binder, but resolving it again below
     a binder of its name, as is done here, would. */
  let without_unbound = ty => {
    let f_typ = (continue, ty: Typ.t) =>
      switch (ty.term) {
      | Var(x) =>
        /* Only excuse this occurrence. Another name in the same proof
           might really have been captured. A bound name before a dot can
           also have TypWantProduct, so check the original scope. */
        switch (Statics.Map.lookup_typ(Typ.rep_id(ty), map)) {
        | Some({
            marks: [TypFreeTypeVariable(_) | TypWantProduct(_), ..._],
            ctx,
            _,
          })
            when Option.is_none(Ctx.lookup_tvar(ctx, x)) =>
          Typ.temp(Unknown(Internal))
        | Some(_)
        | None => ty
        }
      /* Other forms can contain names in their parts. */
      | _ => continue(ty)
      };
    Typ.map_term(~f_typ=TypWalk.once(f_typ), ty);
  };
  /* A final result and a diagnosed escape can have a local
     owner's abstract type. Check every such path against the exact
     binder and declaration. The arguments still need checking. */
  let needs_binding = (ty, x) => {
    let checked =
      Typ.map_term(
        ~f_typ=
          TypWalk.once((go, t) =>
            switch (t.term) {
            | Path(Select(owner, TypeStep, _)) when declared_hidden(map, t) =>
              /* Visit the root of each type argument too. It can
                 be a selection with its own departing binder. */
              go(Typ.temp(TypTuple(TypWalk.path_types(owner))))
            | _ => go(t)
            }
          ),
        ty,
      );
    List.mem(Typ.free_vars(checked), x, ~equal=TyVar.equal);
  };
  /* One type is recorded at many terms, so it is asked about once in a ctx. */
  let in_ctx = ObjectTable.create();
  let unresolved = (ctx: Ctx.t, ty) =>
    has_names(ty)
    && ObjectTable.find_or_add(
         ObjectTable.find_or_add(in_ctx, ctx.entries, ObjectTable.create),
         ty,
         () => {
           let free = Typ.free_vars(ty);
           /* The root of a type path is the variable a module is bound to. */
           List.exists(free, ~f=x =>
             Option.is_none(Ctx.lookup_tvar(ctx, x))
             && Option.is_none(Ctx.lookup_var_named(ctx, x))
             && needs_binding(ty, x)
           )
           || !Typ.fast_equal(Typ.resolve_vars(ctx, ty), ty)
           && {
             let checked = without_unbound(ty);
             !Typ.fast_equal(Typ.resolve_vars(ctx, checked), checked);
           };
         },
       );
  Id.Map.fold(
    map,
    ~init=[],
    ~f=(~key as _, ~data as info: Info.t, acc) => {
      let of_types = (ctx, tys) =>
        List.filter(tys, ~f=((_, ty)) => unresolved(ctx, ty))
        |> List.map(~f=((role, ty)) =>
             Cls.show(Info.cls_of(info))
             ++ ", "
             ++ role
             ++ ": "
             ++ Typ.show(ty)
           );
      switch (info) {
      | InfoExp({ ctx, ana, syn_ty, elab_syn_ty, _ }) =>
        of_types(
          ctx,
          [("ana", ana), ("syn_ty", syn_ty), ("elab_syn_ty", elab_syn_ty)],
        )
        @ acc
      | InfoPat({ ctx, ana, syn_ty, ty, _ }) =>
        of_types(ctx, [("ana", ana), ("syn_ty", syn_ty), ("ty", ty)])
        @ acc
      | InfoTyp({
          ctx,
          user_term: { term: Var(x), _ } as ty,
          expects: TypeExpected | AnyKindExpected,
          marks: [],
          _,
        })
          when Option.is_none(Ctx.lookup_tvar(ctx, x)) => [
          "a name with no error: " ++ Typ.show(ty),
          ...acc,
        ]
      | InfoTyp(_)
      | InfoDrv(_)
      | InfoTPat(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoMPat(_)
      | InfoLabel(_)
      | Secondary(_) => acc
      };
    },
  );
};

/* The result of a case identifies the first arm taken, starting at zero. */
let numbered_arms = arms =>
  List.mapi(arms, ~f=(i, p) => Printf.sprintf("| %s => %d", p, i))
  |> String.concat(~sep=" ");

/* Statics without the check for unresolved types, which is worth its time once
   for a program: for laws that draw from the programs of another, and for tests
   of the time that statics takes. */
let statics_unchecked = (term): Statics.Map.t =>
  fst(Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term));

/* Statics gives the same map for a term it is asked about again, whose types
   are then not gone through again. */
let checked: ObjectTable.t(Statics.Map.t, list(string)) =
  ObjectTable.create();

let statics = term => {
  ProgramEntries.check_in_full_run(term);
  let m = statics_unchecked(term);
  switch (ObjectTable.find_or_add(checked, m, () => unresolved_types(m))) {
  | [] => m
  | unresolved =>
    Alcotest.fail(
      "Types that statics did not resolve:
"
      ++ String.concat(~sep="
", unresolved),
    )
  };
};

/* Test-only helpers for inspecting the statics map. Kept here rather than in
   StaticsBase since nothing in production code consumes them. */
type errors_map = Id.Map.t(list(Mark.t));

let errors = (map: Statics.Map.t): list((Id.t, list(Mark.t))) =>
  Id.Map.fold(map, ~init=[], ~f=(~key as id, ~data as info: Info.t, acc) =>
    switch (Info.marks_of(info)) {
    | [] => acc
    | ms => [(id, ms), ...acc]
    }
  );

let collect_errors = (map: Statics.Map.t): errors_map =>
  Id.Map.filter_map(map, ~f=(info: Info.t) =>
    switch (Info.marks_of(info)) {
    | [] => None
    | ms => Some(ms)
    }
  );

/* Visit every expression in `exp`, at any depth. */
let iter_exp = (visit: Exp.t => unit, exp: Exp.t): unit =>
  ignore(
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          visit(e);
          continue(e);
        },
      exp,
    ),
  );

/* The Info of an expression in `map` of the form `matches` picks out. */
let info_where = (map: Statics.Map.t, matches: Exp.term => bool): Info.exp =>
  switch (
    Id.Map.fold(map, ~init=None, ~f=(~key as _, ~data as info: Info.t, found) =>
      switch (info) {
      | InfoExp(info) when matches(info.user_term.term) => Some(info)
      | _ => found
      }
    )
  ) {
  | Some(info) => info
  | None => fail("no expression of the expected form")
  };

let parse_exp = AtOnce.exp;

let parse_typ = (s: string): Typ.t =>
  switch (
    Haz3lcore.Parser.to_segment(s, ~root=Typ)
    |> Option.bind(~f=Haz3lcore.MakeTerm.for_projection)
  ) {
  | Some(Typ(ty)) => ty
  | Some(
      Exp(_) | Pat(_) | TPat(_) | Rul(_) | Drv(_) | Mod(_) | Sig(_) | MPat(_) |
      Label(_) |
      Any(_),
    )
  | None => Alcotest.fail("Failed to parse type: " ++ s)
  };

let annotate_static_errors = (exp: TermBase.exp_t, info_map: Statics.Map.t) => {
  Grammar.map_exp_annotation(
    ({ ids, _ }: IdTagged.IdTag.t) => {
      switch (Statics.Map.lookup(List.hd_exn(ids), info_map)) {
      | Some(info) =>
        switch (Info.marks_of(info), Info.warnings_of(info)) {
        | ([], []) => None
        | (ms, []) => Some(Marks(ms))
        | ([], ws) => Some(Warnings(ws))
        | ([_, ..._], [_, ..._]) =>
          Alcotest.fail(
            "Both marks and warnings on the id: "
            ++ Id.show(List.hd_exn(ids)),
          )
        }
      /* The type of a list as written, which is no part of the program. */
      | None when List.mem(ids, Id.invalid, ~equal=Id.equal) => None
      | None =>
        Alcotest.fail(
          "No info found for the id: " ++ Id.show(List.hd_exn(ids)),
        )
      }
    },
    exp,
  );
};

let annotated_exp: testable(Grammar.exp_t(option(issue))) =
  testable(
    Fmt.using([%derive.show: Grammar.exp_t(option(issue))], Fmt.string),
    Grammar.equal_exp_t(Option.equal(equal_issue)),
  );

let fresh = (exp: Grammar.exp_t(unit)): TermBase.exp_t => {
  Grammar.map_exp_annotation(
    (_annotation): IdTagged.IdTag.t => IdTagged.IdTag.mk_internal([Id.mk()]),
    exp,
  );
};

// Get the type from the statics
let type_of = (~static_map=?, f) => {
  let m = Option.value_or_thunk(static_map, ~default=() => statics(f));
  Statics.Map.ty_of(IdTagged.rep_id(f), m);
};

let syntax_exp: testable(Grammar.exp_t(unit)) =
  testable(
    Fmt.using([%derive.show: Grammar.exp_t(unit)], Fmt.string),
    Grammar.equal_exp_t(((), ()) => true),
  );

/* The statics of [expected_error_tree] put exactly the annotated marks and
   warnings on each node, and give it [expected_type]. With [source], the
   term checked is [source]'s parse, which must equal the tree node for node,
   parentheses included. */
let annotated_tree_test =
    (~source=?, name, expected_type, expected_error_tree) => {
  let syntax = Grammar.map_exp_annotation(_ => (), expected_error_tree);
  let term =
    switch (source) {
    | Some(source) =>
      let term = parse_exp(source);
      Alcotest.check(
        syntax_exp,
        "Parse of " ++ source,
        syntax,
        Grammar.map_exp_annotation(_ => (), term),
      );
      term;
    | None =>
      /* The type of a list is no part of the program: it has no id. */
      let f_exp = (continue, e: TermBase.exp_t) =>
        switch (e.term) {
        | ListLit((es, _)) =>
          continue({
            ...e,
            term: (ListLit((es, Typ.unsettled)): TermBase.exp_term),
          })
        | Cons(hd, tl, _) =>
          continue({
            ...e,
            term: (Cons(hd, tl, Typ.unsettled): TermBase.exp_term),
          })
        | ListConcat(e1, e2, _) =>
          continue({
            ...e,
            term: (ListConcat(e1, e2, Typ.unsettled): TermBase.exp_term),
          })
        /* Any other form makes no list. */
        | _ => continue(e)
        };
      TermBase.Exp.map_term(~f_exp, fresh(syntax));
    };
  let s = statics(term);
  Alcotest.check(
    annotated_exp,
    name,
    expected_error_tree,
    annotate_static_errors(term, s),
  );
  Alcotest.check(
    testable_typ,
    "Expected Type",
    expected_typ(expected_type),
    Option.value_exn(type_of(~static_map=s, term)),
  );
};

let inconsistent_typecheck = (name, source) => {
  test_case(
    name,
    `Quick,
    () => {
      let s = statics(parse_exp(source));

      let errors = List.map(errors(s), ~f=((_, ms)) => Marks(ms));

      Alcotest.check(
        neg(list(testable_issue)),
        "Missing Static Errors",
        [],
        errors,
      );
    },
  );
};

let synthesized_type = (~normalize=false, static_map, exp) =>
  type_of(~static_map, exp)
  |> Option.map(
       ~f=normalize ? Typ.normalize(Builtins.ctx_init(Some(Int))) : Fn.id,
     );

let check_fully_consistent = (~normalize=false, serialized, expected) => {
  let exp = parse_exp(serialized);
  let s = statics(exp);
  let errors = List.map(errors(s), ~f=((_, ms)) => Marks(ms));
  Alcotest.check(list(testable_issue), "Static Errors", [], errors);
  Alcotest.check(
    Alcotest.option(testable_typ),
    serialized,
    Option.map(~f=expected_typ, expected),
    synthesized_type(~normalize, s, exp),
  );
};

let fully_consistent_typecheck =
    (~normalize=false, name, serialized, expected) =>
  test_case(name, `Quick, () =>
    check_fully_consistent(~normalize, serialized, expected)
  );

/* Pins how many nodes report errors, for programs expected to report some. */
let reports_errors = (count: int, name, serialized) =>
  test_case(name, `Quick, () =>
    Alcotest.check(
      Alcotest.int,
      "errors",
      count,
      List.length(errors(statics(parse_exp(serialized)))),
    )
  );

/* Pins the synthesized type while leaving marks unconstrained, for programs
   that are expected to report errors. */
let synthesizes = (~normalize=false, name, serialized, expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let exp = parse_exp(serialized);
      Alcotest.check(
        Alcotest.option(testable_typ),
        serialized,
        Option.map(~f=expected_typ, expected),
        synthesized_type(~normalize, statics(exp), exp),
      );
    },
  );

/* A known bug: skipped. With [~fixed_errors], the number of nodes the
   program reports errors on once the bug is fixed, it fails instead when
   the program reports that many, so the branch that fixes the bug makes it
   an ordinary test. Without it, statics is not run, so a bug that crashes
   statics stays skipped. */
let skip_known_bug =
    (~fixed_errors: option(int)=?, message: string, expression: string) =>
  test_case(
    "Known Bug: " ++ message,
    `Quick,
    () => {
      let uexp = parse_exp(expression);
      switch (fixed_errors) {
      | Some(count) when List.length(errors(statics(uexp))) == count =>
        Alcotest.fail(message ++ " is fixed: make it an ordinary test")
      | Some(_)
      | None => Alcotest.skip()
      };
    },
  );

// FactoryInfoError
module FIError =
  Grammar.Factory({
    type t = option(issue);
    let default_value = () => None;
  });
module FTemp =
  Grammar.Factory({
    type t = IdTagged.IdTag.t;
    let default_value = (): IdTagged.IdTag.t => IdTagged.IdTag.temp();
  });

/* Every marked node, of any kind: a tuple entry's label is its own node. */
let marked = (map: Statics.Map.t): list(Info.t) =>
  Statics.Map.error_ids(map)
  |> List.filter_map(~f=id => Statics.Map.lookup(id, map));

let messages = (map: Statics.Map.t): list(string) =>
  marked(map)
  |> List.map(~f=(info: Info.t) =>
       Haz3lcore.ErrorPrint.string_of_marks(info, Info.marks_of(info))
     )
  |> List.sort(~compare=String.compare);

/* A proposition keeps its written syntax in the program and proof
   type. Its elaboration, with local aliases resolved and signatures
   closed, is the one checked at the statement's source id. */
let checked_statement = (info_map, statement) =>
  switch (Statics.Map.lookup_exp(Exp.rep_id(statement), info_map)) {
  | Some(info) => info.elab_term
  | None => statement
  };

/* A signature is open as written, and statics closes it (TypeDecl.close)
   wherever the type it is part of is well formed: no type statics uses,
   in the info map, its contexts or the elaborated term, is an open
   signature. Where a type is a sort error (a signature in a label's
   place, or where a sum expects a constructor) it is left as written, and
   is only compared as written, never read as a type. A proof type's
   proposition is held as written too, in the type, in a proof object
   and in a theorem. Check its elaboration at the statement's own entry.
   Types held only for messages are outside this law. The generator
   writes signatures, but never in those sort error places, so the
   tests for them place signatures by hand. */
let open_signatures_of = (term: Exp.t): list(string) => {
  let (info_map, elab) =
    Language.Statics.mk(
      Language.CoreSettings.on,
      Language.Builtins.ctx_init(Some(Int)),
      term,
    );
  let found = ref([]);
  let rec check = (where: string, ty: Language.Typ.t) =>
    ignore(
      Language.Typ.map_term(
        ~f_typ=
          (continue, t: Language.Typ.t) =>
            switch (t.term) {
            | Sig(Open(_)) =>
              found := [where, ...found^];
              continue(t);
            | Sum(variants) =>
              List.iter(variants, ~f=variant =>
                switch (variant) {
                | Variant(_, _, Some(ty)) => check(where, ty)
                | Variant(_, _, None)
                | BadEntry(_) => ()
                }
              );
              t;
            | ProofOf(_) => t
            | Sig(Closed(_))
            | Unknown(_)
            | Atom(_)
            | DrvQuoteTy(_)
            | Var(_)
            | List(_)
            | Arrow(_)
            | Prod(_)
            | Deferral
            | Label(_)
            | Parens(_)
            | Projector(_)
            | Rec(_)
            | Poly(_)
            | Path(_)
            | ProdProjection(_)
            | TypeMember(_)
            | TypAbs(_)
            | TypParamAp(_)
            | TypTuple(_)
            | ProdExtension(_) => continue(t)
            },
        /* What stands for a label is no type, whatever it was written as. */
        ~f_label=(_, l) => l,
        ty,
      ),
    );
  let check_ctx = (where, ctx: Language.Ctx.t) =>
    List.iter(ctx.entries, ~f=entry =>
      switch (entry) {
      | VarEntry({ typ, _ })
      | ConstructorEntry({ typ, _ }) => check(where ++ " context", typ)
      | TVarEntry({ kind: Singleton(typ), _ }) =>
        check(where ++ " context", typ)
      | TVarEntry({ kind: Abstract | Called(_), _ })
      | LivelitEntry(_) => ()
      }
    );
  Language.Id.Map.iteri(info_map, ~f=(~key as _, ~data as info) =>
    switch (info) {
    | InfoExp({ ana, elab_syn_ty, syn_ty, ctx, _ }) =>
      List.iter(~f=check("expression"), [ana, elab_syn_ty, syn_ty]);
      check_ctx("expression", ctx);
    | InfoPat({ ana, syn_ty, ty, ctx, _ }) =>
      List.iter(~f=check("pattern"), [ana, syn_ty, ty]);
      check_ctx("pattern", ctx);
    | InfoTyp({ ty, ctx, _ }) =>
      check("type", ty);
      check_ctx("type", ctx);
    | InfoMod({ ty, ctx, _ }) =>
      Option.iter(ty, ~f=check("module item"));
      check_ctx("module item", ctx);
    | InfoSig({ member, ctx, _ }) =>
      switch (member) {
      | Some(Val(_, ty) | TypeManifest(_, ty)) =>
        check("signature member", ty)
      | Some(TypeAbstract(_))
      | None => ()
      };
      check_ctx("signature item", ctx);
    | InfoTPat({ ctx, _ }) => check_ctx("type pattern", ctx)
    | InfoMPat({ ctx, _ }) => check_ctx("module pattern", ctx)
    | Secondary({ ctx, _ }) => check_ctx("secondary", ctx)
    | InfoLabel({ ctx, _ }) => check_ctx("label", ctx)
    | InfoDrv(_) => ()
    }
  );
  /* The same proposition as in ProofOf is copied into the program.
     Its local names must still bind when a step freshens their ids
     (Typ.resolve_vars_in_items). Follow the checked copy for this law,
     just as for any other expression, including nested statements. */
  let checked = checked_statement(info_map);
  ignore(
    Language.Exp.map_term(
      ~f_exp=
        (continue, e: Exp.t) =>
          switch (e.term) {
          | Theorem(p, statement, body) =>
            continue({
              ...e,
              term: Theorem(p, checked(statement), body),
            })
          | ProofObject(statement) =>
            continue({
              ...e,
              term: ProofObject(checked(statement)),
            })
          | _ => continue(e)
          },
      /* check walks the whole type, skipping what the model leaves alone */
      ~f_typ=
        (_, t) => {
          check("elaborated term", t);
          t;
        },
      elab,
    ),
  );
  List.dedup_and_sort(~compare=String.compare, found^);
};

let open_signatures = (source: string): list(string) =>
  open_signatures_of(parse_exp(source));

/* Which arms of the only case in [exp] are marked redundant. */
let marked_arms = (map: Statics.Map.t, exp: Exp.t): list(bool) => {
  let matches = ref([]);
  iter_exp(
    e =>
      switch (Exp.term_of(e)) {
      | Match(_, rules) => matches := [rules, ...matches^]
      /* Only a case has arms. */
      | _ => ()
      },
    exp,
  );
  switch (matches^) {
  | [rules] =>
    List.map(rules, ~f=((p, _)) =>
      switch (Statics.Map.lookup(Pat.rep_id(p), map)) {
      | Some(info) => List.exists(Info.marks_of(info), ~f=Mark.is_redundant)
      | None => Alcotest.fail("no info for " ++ Pat.show(p))
      }
    )
  | [] => Alcotest.fail("no case")
  | [_, _, ..._] => Alcotest.fail("several cases")
  };
};

/* What a view shows, with each tag of a type variable (`a~3f2`) without the
   start of its site's id, which differs by the run: `a~`. */
let text_without_tag_ids = (text: string): string =>
  switch (String.split(text, ~on='~')) {
  | [] => text
  | [first, ...rest] =>
    [first, ...List.map(rest, ~f=String.lstrip(~drop=Char.is_hex_digit))]
    |> String.concat(~sep="~")
  };
