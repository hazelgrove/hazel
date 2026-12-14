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

/* An expected type is written as source: read it as statics reads a written
   type, its signatures closed. */
let expected_typ = (ty: Typ.t): Typ.t => {
  let ctx = Builtins.ctx_init(Some(Int));
  Typ.close(ctx, Typ.resolve_vars(ctx, ty));
};

[@deriving show({with_path: false})]
type issue =
  | Marks(list(Mark.t))
  | Warnings(list(Warning.list_item));

let source_equal = (a: Typ.source, b: Typ.source) =>
  Id.equal(a.id, b.id) && typ_equal(a.ty, b.ty);

let equal_partial_ap = (a: Mark.error_partial_ap, b: Mark.error_partial_ap) =>
  switch (a, b) {
  | (NoDeferredArgs, NoDeferredArgs) => true
  | (
      ArityMismatch({expected: e1, actual: a1}),
      ArityMismatch({expected: e2, actual: a2}),
    ) =>
    e1 == e2 && a1 == a2
  | _ => false
  };

let equal_builtin = (a: Mark.error_builtin, b: Mark.error_builtin) =>
  switch (a, b) {
  | (ToLvsMissingLabelsOnTuple(t1), ToLvsMissingLabelsOnTuple(t2)) =>
    typ_equal(t1, t2)
  | (ProjectLabelsMissingLabels(l1), ProjectLabelsMissingLabels(l2)) =>
    l1 == l2
  | (MissingLabels(l1), MissingLabels(l2)) => l1 == l2
  | (PivotLabelIsNotString(t1), PivotLabelIsNotString(t2)) =>
    typ_equal(t1, t2)
  | (ArgumentMustBeTuple, ArgumentMustBeTuple) => true
  | (ArgumentMustBeListOfTuples, ArgumentMustBeListOfTuples) => true
  | (AtLeast2Arguments, AtLeast2Arguments) => true
  | (Exactly2Arguments, Exactly2Arguments) => true
  | _ => false
  };

let rec equal_mark: (Mark.t, Mark.t) => bool =
  (a, b) =>
    switch (a, b) {
    | (NoMeet(j1, s1), NoMeet(j2, s2)) =>
      j1 == j2 && List.equal(source_equal, s1, s2)
    | (DuplicateLabel(l1, t1), DuplicateLabel(l2, t2)) =>
      String.equal(l1, l2) && typ_equal(t1, t2)
    | (CompareFun({ty: t1, found: f1}), CompareFun({ty: t2, found: f2})) =>
      typ_equal(t1, t2)
      && typ_equal(f1.ty, f2.ty)
      && List.equal(String.equal, f1.members, f2.members)
    | (DuplicateVar(n1, t1), DuplicateVar(n2, t2)) =>
      String.equal(n1, n2) && typ_equal(t1, t2)
    | (BadToken(s1), BadToken(s2)) => String.equal(s1, s2)
    | (BadLabel(a1), BadLabel(a2)) => Any.fast_equal(a1, a2)
    | (InvalidLabel(l1, ls1), InvalidLabel(l2, ls2)) =>
      String.equal(l1, l2) && ls1 == ls2
    | (UnexpectedLabelSort(l1), UnexpectedLabelSort(l2)) =>
      String.equal(l1, l2)
    | (
        TupleLabelError({
          malformed_labels: m1,
          duplicate_labels: d1,
          invalid_labels: i1,
          typ: t1,
        }),
        TupleLabelError({
          malformed_labels: m2,
          duplicate_labels: d2,
          invalid_labels: i2,
          typ: t2,
        }),
      ) =>
      List.equal(Any.fast_equal, m1, m2)
      && d1 == d2
      && i1 == i2
      && typ_equal(t1, t2)
    | (IsMulti, IsMulti) => true
    | (FreeConstructor(c1), FreeConstructor(c2)) => Constructor.equal(c1, c2)
    | (ExplicitNonlabel, ExplicitNonlabel) => true
    | (
        ExpectationMismatch({ana: a1, syn: s1}),
        ExpectationMismatch({ana: a2, syn: s2}),
      ) =>
      typ_equal(a1, a2) && typ_equal(s1, s2)
    | (Free(v1), Free(v2)) => Var.equal(v1, v2)
    | (InexhaustiveMatch(ms1, ex1), InexhaustiveMatch(ms2, ex2)) =>
      List.equal(equal_mark, ms1, ms2) && Any.fast_equal(ex1, ex2)
    | (IsDeferral(p1), IsDeferral(p2)) => p1 == p2
    | (IsBadPartialAp(e1), IsBadPartialAp(e2)) => equal_partial_ap(e1, e2)
    | (BuiltinError(b1), BuiltinError(b2)) => equal_builtin(b1, b2)
    | (
        InvalidUseMode({bad_typ: b1, inner_typ: i1}),
        InvalidUseMode({bad_typ: b2, inner_typ: i2}),
      ) =>
      typ_equal(b1, b2) && typ_equal(i1, i2)
    | (
        IsLivelitName({name: n1, exp_t: e1}),
        IsLivelitName({name: n2, exp_t: e2}),
      ) =>
      String.equal(n1, n2) && typ_equal(e1, e2)
    | (BadTrivAp(t1), BadTrivAp(t2)) => typ_equal(t1, t2)
    | (DotOperatorRequiresTuple, DotOperatorRequiresTuple) => true
    | (TupleExtensionRequiresTuples, TupleExtensionRequiresTuples) => true
    | (LabelNotFound(l1, ls1), LabelNotFound(l2, ls2)) =>
      String.equal(l1, l2) && ls1 == ls2
    | (ModuleMissingMembers(ns1), ModuleMissingMembers(ns2)) =>
      List.equal(String.equal, ns1, ns2)
    | (ModuleMemberNotFound(nf1), ModuleMemberNotFound(nf2)) =>
      Mark.equal_member_not_found(nf1, nf2)
    | (ModuleMemberIsType(n1), ModuleMemberIsType(n2)) =>
      String.equal(n1, n2)
    | (ModuleDefNotModule(t1), ModuleDefNotModule(t2)) => typ_equal(t1, t2)
    | (SigDuplicateMember(m1), SigDuplicateMember(m2)) =>
      Sig.same_kind(m1, m2)
    | (SigLetNotAName, SigLetNotAName) => true
    | (
        ModuleTypeMemberNotFound(mm1, nf1),
        ModuleTypeMemberNotFound(mm2, nf2),
      ) =>
      TypExpectation.equal_module_member(mm1, mm2)
      && Mark.equal_member_not_found(nf1, nf2)
    | (
        TypWantModule({name: n1, typ: t1}),
        TypWantModule({name: n2, typ: t2}),
      ) =>
      String.equal(n1, n2) && typ_equal(t1, t2)
    | (ModuleExtraMembers(ns1), ModuleExtraMembers(ns2)) =>
      List.equal(String.equal, ns1, ns2)
    | (
        ModuleTypeMemberMismatch({name: n1, expected: e1, actual: a1}),
        ModuleTypeMemberMismatch({name: n2, expected: e2, actual: a2}),
      ) =>
      String.equal(n1, n2) && typ_equal(e1, e2) && typ_equal(a1, a2)
    | (BadOperator(s1), BadOperator(s2)) => String.equal(s1, s2)
    | (BadLivelitModel(t1), BadLivelitModel(t2)) => typ_equal(t1, t2)
    | (BadTheorem(t1), BadTheorem(t2)) => typ_equal(t1, t2)
    | (Redundant, Redundant) => true
    | (ExpectedConstructor, ExpectedConstructor) => true
    | (TypFreeTypeVariable(a), TypFreeTypeVariable(b)) => String.equal(a, b)
    | (TypDuplicateConstructor(c1), TypDuplicateConstructor(c2)) =>
      Constructor.equal(c1, c2)
    | (TypDuplicateLabels(ls1, t1), TypDuplicateLabels(ls2, t2)) =>
      ls1 == ls2 && typ_equal(t1, t2)
    | (TypWantTypeFoundAp, TypWantTypeFoundAp) => true
    | (TypWantLabel, TypWantLabel) => true
    | (TypWantProduct(t1), TypWantProduct(t2)) => typ_equal(t1, t2)
    | (TypWantConstructorFoundType(t1), TypWantConstructorFoundType(t2)) =>
      typ_equal(t1, t2)
    | (TypWantConstructorFoundAp, TypWantConstructorFoundAp) => true
    | (TypParseFailure, TypParseFailure) => true
    | (TPatShadowsType(s1, src1), TPatShadowsType(s2, src2)) =>
      String.equal(s1, s2) && src1 == src2
    | (TPatNotAVar(e1), TPatNotAVar(e2)) => e1 == e2
    | _ => false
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

/* ===== CLOSED-SIGNATURE INVARIANT =====
   Statics closes every signature it reads (Typ.close), and every operation
   that reads a member's type raises Sig.OpenSignature on an open one
   (Sig.closed). Nothing in the types enforces that statics never produces
   an open signature (ClosedSig.of_items takes the caller's word), so this
   checks it: every program the statics tests run through [statics] is
   checked for an open signature in the types statics produced and in its
   elaboration. */

let is_open_sig = (ty: Typ.t): bool =>
  switch (Typ.term_of(ty)) {
  | Sig(Open(_)) => true
  | Sig(Closed(_))
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Parens(_)
  | Projector(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_) => false
  };

/* A [~f_typ] for map_term that records whether it met an open signature,
   at any depth: map_term reaches every type in a term, nested ones and
   those inside signature items included. */
let open_sig_spy = () => {
  let found = ref(false);
  let f_typ = (continue, ty: Typ.t) => {
    if (is_open_sig(ty)) {
      found := true;
    };
    continue(ty);
  };
  (found, f_typ);
};

let typ_has_open_sig = (ty: Typ.t): bool => {
  let (found, f_typ) = open_sig_spy();
  ignore(Typ.map_term(~f_typ, ty): Typ.t);
  found^;
};

let exp_has_open_sig = (e: Exp.t): bool => {
  let (found, f_typ) = open_sig_spy();
  ignore(Exp.map_term(~f_typ, e): Exp.t);
  found^;
};

let pat_has_open_sig = (p: Pat.t): bool => {
  let (found, f_typ) = open_sig_spy();
  ignore(Pat.map_term(~f_typ, p): Pat.t);
  found^;
};

let member_has_open_sig = (m: Sig.member): bool =>
  switch (m) {
  | Val(_, ty)
  | TypeManifest(_, ty) => typ_has_open_sig(ty)
  };

/* The fields of the info that hold an open signature. A type pattern's,
   a module pattern's and a secondary's info hold no type; a derivation's
   holds one only inside a mark, which is never read as a type. */
let open_sig_fields = (info: Info.t): list(string) => {
  let fields =
    switch (info) {
    | InfoExp({ana, elab_syn_ty, syn_ty, elab_term, _}) => [
        ("ana", typ_has_open_sig(ana)),
        ("elab_syn_ty", typ_has_open_sig(elab_syn_ty)),
        ("syn_ty", typ_has_open_sig(syn_ty)),
        ("elab_term", exp_has_open_sig(elab_term)),
      ]
    | InfoPat({ana, elab_syn_ty, syn_ty, ty, elab_term, _}) => [
        ("ana", typ_has_open_sig(ana)),
        ("elab_syn_ty", typ_has_open_sig(elab_syn_ty)),
        ("syn_ty", typ_has_open_sig(syn_ty)),
        ("ty", typ_has_open_sig(ty)),
        ("elab_term", pat_has_open_sig(elab_term)),
      ]
    | InfoTyp({ty, _}) => [("ty", typ_has_open_sig(ty))]
    | InfoMod({ty, _}) => [("ty", Option.exists(~f=typ_has_open_sig, ty))]
    | InfoSig({member, _}) => [
        ("member", Option.exists(~f=member_has_open_sig, member)),
      ]
    | InfoDrv(_)
    | InfoTPat(_)
    | InfoMPat(_)
    | Secondary(_) => []
    };
  List.filter_map(~f=((name, open_)) => open_ ? Some(name) : None, fields);
};

/* Where statics produced an open signature: an info field, by its node's
   id, or the elaboration. */
let open_sig_sites = ((map, elab): (Statics.Map.t, Exp.t)): list(string) => {
  let in_infos =
    Id.Map.to_alist(map)
    |> List.concat_map(~f=((id, info)) =>
         open_sig_fields(info)
         |> List.map(~f=field =>
              Cls.show(Info.cls_of(info))
              ++ " "
              ++ Id.show(id)
              ++ "."
              ++ field
            )
       );
  exp_has_open_sig(elab) ? ["elaboration", ...in_infos] : in_infos;
};

let check_no_open_sig = (~what: string, result: (Statics.Map.t, Exp.t)) =>
  switch (open_sig_sites(result)) {
  | [] => ()
  | sites =>
    fail(
      "Statics produced an open signature for "
      ++ what
      ++ " at: "
      ++ String.concat(~sep=", ", sites),
    )
  };

let statics_and_elab = term => {
  let result =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  check_no_open_sig(~what=Exp.show(term), result);
  result;
};

let statics = term => fst(statics_and_elab(term));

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

let parse_exp = (s: string) => {
  switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
  | Some(e) => e
  | None => Alcotest.fail("Failed to parse expression: " ++ s)
  };
};

let annotate_static_errors = (exp: TermBase.exp_t, info_map: Statics.Map.t) => {
  Grammar.map_exp_annotation(
    ({ids, _}: IdTagged.IdTag.t) => {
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
  let m =
    switch (static_map) {
    | Some(s) => s
    | None => statics(f)
    };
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
    | None => fresh(syntax)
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

let inconsistent_typecheck = (name, exp) => {
  test_case(
    name,
    `Quick,
    () => {
      let s = statics(exp);

      let errors =
        List.map(~f=ms => Marks(ms), List.map(~f=snd, errors(s)));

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
  let errors = List.map(~f=ms => Marks(ms), List.map(~f=snd, errors(s)));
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
