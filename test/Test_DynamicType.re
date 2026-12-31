open Language;
open Alcotest;
let dynamic = Typ.fresh(Unknown(Dynamic));
let hole = Typ.fresh(Unknown(Hole(EmptyHole)));
let ctx = Builtins.ctx_init(None);

/* A written answer survives meeting a hole in either order, also under a list. */
let answers = () => {
  let gap = TyVar.of_written("Gap");
  let ctx = Ctx.extend_alias(ctx, gap, Id.mk(), hole);
  let alias = Typ.resolve_vars(ctx, Typ.fresh(Var(gap)));
  let list = ty => Typ.fresh(List(ty));
  let retained = (answer, gap) =>
    List.iter([(gap, answer), (answer, gap)], ~f=((a, b)) =>
      check(
        bool,
        "meet",
        true,
        Option.exists(Typ.meet(ctx, a, b), ~f=Typ.equal(answer)),
      )
    );
  List.iter(
    [Fn.id, list],
    ~f=wrap => {
      let (answer, gap) = (wrap(dynamic), wrap(hole));
      check(bool, "different syntax", false, Typ.equal(answer, gap));
      check(
        bool,
        "same demands",
        true,
        Typ.equal_up_to_aliases(ctx, answer, gap),
      );
      check(
        bool,
        "same demands in either direction",
        true,
        Typ.is_more_precise(ctx, gap, answer)
        && Typ.is_more_precise(ctx, answer, gap),
      );
      check(bool, "complete", false, Typ.has_hole(answer));
      check(bool, "incomplete", true, Typ.has_hole(gap));
      retained(answer, gap);
      retained(answer, wrap(alias));
    },
  );
};

/* Normalization may share applications but must preserve which arguments are holes. */
let normalized = () => {
  let check_payload = (source, applied) =>
    switch (Typ.view(ctx, applied)) {
    | Sum(cs) =>
      let t =
        Option.value_exn(Option.join(ConstructorMap.get_entry("Some", cs)));
      check(bool, Typ.pretty_print(t), true, Typ.equal(source, t));
    | _ => fail("lost Option: " ++ Typ.pretty_print(applied))
    };
  let option = t =>
    Typ.fresh(TypParamAp(Typ.fresh(Var(TyVar.of_written("Option"))), t));
  List.iter(
    [(dynamic, hole), (hole, dynamic)],
    ~f=((a, b)) => {
      let ty = Typ.fresh(Arrow(option(a), option(b)));
      switch (Typ.view(ctx, Typ.normalize(ctx, Typ.resolve_vars(ctx, ty)))) {
      | Arrow(x, y) =>
        check_payload(a, x);
        check_payload(b, y);
      | _ => fail("normalization lost the arrow")
      };
    },
  );
};

/* Programs draw both good and bad uses of a value behind a type hole. */
let programs = {
  open QCheck.Gen;
  let gen = st => {
    let arg = QCheck_Util.gen_program(~stuck=bool(st), st);
    let use =
      oneof_list(["x + 1", "!x", "x + true", "(x : Bool)", "[x]"], st);
    Printf.sprintf("let check = fun (x : ?) -> %s in check((%s))", use, arg);
  };
  QCheck.make(~print=Fn.id, gen);
};

let fill = (~result=false, ~provenance: TermBase.type_provenance=Dynamic, e) =>
  Exp.map_term(e, ~f_typ=(continue, ty) =>
    switch (Typ.written_term(ty)) {
    | Unknown(Internal) when result => Typ.with_term(ty, Unknown(Dynamic))
    | Unknown(Hole(EmptyHole)) => Typ.with_term(ty, Unknown(provenance))
    | _ => continue(ty)
    }
  );

/* The edit must remove a real hole and leave no fillable type in its place. */
let holes_removed = (before, after) => {
  let holes =
    Id.Map.filter(~f=i => Cls.equal(Info.cls_of(i), Typ(EmptyHole)));
  let missing = holes(before);
  !Id.Map.is_empty(missing)
  && Id.Map.is_empty(holes(after))
  && Id.Map.for_alli(missing, ~f=(~key, ~data as _) =>
       Option.exists(Id.Map.find(after, key), ~f=i =>
         Cls.equal(Info.cls_of(i), Typ(DynamicType))
       )
     )
  || QCheck.Test.fail_report("holes_removed");
};

/* Compare every mark at its source id, including the absence of marks. */
let same_marks = (a, b) => {
  let marks =
    Id.Map.filter_map(~f=i => {
      let ms = Info.marks_of(i);
      List.is_empty(ms) ? None : Some(ms);
    });
  Id.Map.equal(
    List.equal(Test_Statics_Prelude.equal_mark),
    marks(a),
    marks(b),
  )
  || QCheck.Test.fail_report("same_marks");
};

/* Compare the returned syntax, including casts and holes in expressions,
   after making the same edit to surviving annotations. Elaboration can
   turn a written type hole into Internal, e.g. the element type of [x]. */
let same_result = (v, w) =>
  Equality.syntactic.exp(fill(~result=true, v), fill(~result=true, w))
  || QCheck.Test.fail_report("same_result");

/* The editor must explain each stop at the same offending operand. */
let failed_cast_site = (info, v, info', w) =>
  switch (
    Test_TypeSafety.classify(info, v),
    Test_TypeSafety.classify(info', w),
  ) {
  | (Value, Value) => true
  | (Indeterminate(a), Indeterminate(b)) when Poly.equal(a, b) => true
  | _ => QCheck.Test.fail_report("failed_cast_site")
  };

/* The editor and Menhir must both read the printed annotation as written. */
let round_trip = ty => {
  let text = QCheck_Util.show_core_typ(ty);
  let editor = Test_Statics_Prelude.parse_typ(text);
  let menhir = Test_ParserAgreement.menhir_term("1 : " ++ text);
  Typ.equal(ty, editor)
  && (
    switch (menhir) {
    | Some({ term: Asc(_, t), _ }) => Typ.equal(t, ty)
    | _ => false
    }
  )
  || QCheck.Test.fail_reportf("round_trip: %s", text);
};

/* The dynamic type is a built-in name in both readers, like Int. */
let built_in = () => {
  let errors = name => {
    let source = "type " ++ name ++ " = Bool in (1 : " ++ name ++ ")";
    let count = e =>
      List.length(
        Statics.Map.error_ids(fst(StandaloneProgram.statics_and_elab(e))),
      );
    (
      count(AtOnce.exp(source)),
      Option.map(Test_ParserAgreement.menhir_term(source), ~f=count),
    );
  };
  let expected = errors("Int");
  check(
    bool,
    "reserved",
    true,
    fst(expected) > 0 && !Option.equal(Int.equal, snd(expected), Some(0)),
  );
  check(
    pair(int, option(int)),
    "same errors",
    expected,
    errors(BaseAtom.dynamic_token),
  );
};

/* A complete program can fail at the demand for a number. */
let failed_cast = () => {
  let (info, e) =
    StandaloneProgram.statics_and_elab(
      AtOnce.exp(
        "let f = fun (x : "
        ++ BaseAtom.dynamic_token
        ++ ") -> x + 1 in f(true)",
      ),
    );
  check(int, "static errors", 0, List.length(Statics.Map.error_ids(info)));
  let result = Test_Evaluator_Prelude.evaluate(e);
  check(
    bool,
    "visible failed cast",
    true,
    switch (Test_TypeSafety.classify(info, result)) {
    | Indeterminate(Failed_cast) => true
    | _ => false
    },
  );
};

/* Keep both spellings at different depths, including in argument position. */
let mixed = {
  QCheck.Gen.(
    QCheck.make(
      ~print=QCheck_Util.show_core_typ,
      map(
        steps =>
          List.fold(
            steps, ~init=Typ.fresh(Arrow(dynamic, hole)), ~f=(t, wrap) =>
            Typ.fresh(wrap ? List(t) : Arrow(dynamic, t))
          ),
        list_size(int_bound(5), bool),
      ),
    )
  );
};

/* A heterogeneous list has a complete element annotation. */
let mixed_list = () => {
  let (info, _) =
    StandaloneProgram.statics_and_elab(
      AtOnce.exp(
        "let mixed : ["
        ++ BaseAtom.dynamic_token
        ++ "] = [1, \"two\"] in mixed",
      ),
    );
  check(int, "static errors", 0, List.length(Statics.Map.error_ids(info)));
};

/* An arbitrary row or component in a library signature is already complete. */
let signatures = () =>
  List.iter(
    [
      "fst",
      "snd",
      "zip",
      "unzip",
      "assoc_opt",
      "partition_map",
      "to_lvs",
      "from_lvs",
      "group_by_label",
      "pivot_table",
      "group_on_key",
    ],
    ~f=name => {
      let ty = Option.value_exn(Ctx.lookup_var(ctx, name)).typ;
      check(bool, name, true, Typ.has_unknown(ty) && !Typ.has_hole(ty));
    },
  );

let tests = (
  "DynamicType",
  [
    test_case("tuple and table signatures", `Quick, signatures),
    test_case("a mixed list", `Quick, mixed_list),
    test_case("a failed cast", `Quick, failed_cast),
    test_case("built-in name", `Quick, built_in),
    test_case("a dynamic type answers a hole", `Quick, answers),
    test_case("normalization retains both spellings", `Quick, normalized),
  ]
  @ QuickAndSlow.law(
      ~quick=3,
      ~count=400,
      "Any keeps the marks and evaluation of a gradual annotation",
      programs,
      text => {
        let a = AtOnce.exp(text);
        let b = fill(a);
        /* The old gradual annotation is now the internal unknown.
           A written ? can instead be solved by the body of check. */
        let (written, _) = StandaloneProgram.statics_and_elab(a);
        /* The argument can itself contain parameters solved by Any.
           Keep that argument identical and vary the checked binder. */
        let baseline: Exp.t =
          switch (a.term) {
          | Let(p, def, body) => {
              ...a,
              term: Let(p, fill(~provenance=Internal, def), fill(body)),
            }
          /* The generator above always binds check. */
          | _ => QCheck.Test.fail_report("missing check definition")
          };
        let before = StandaloneProgram.statics_and_elab(baseline);
        let after = StandaloneProgram.statics_and_elab(b);
        let v = Test_Evaluator_Prelude.evaluate(snd(before));
        let w = Test_Evaluator_Prelude.evaluate(snd(after));
        holes_removed(written, fst(after))
        && same_marks(fst(before), fst(after))
        && same_result(v, w)
        && failed_cast_site(fst(before), v, fst(after), w);
      },
    )
  @ QuickAndSlow.law(
      ~quick=6,
      ~count=50,
      "two readers preserve dynamic types",
      mixed,
      round_trip,
    ),
);
