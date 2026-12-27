open Language;

/* What Programs.rei promises of a program without stuck parts, and the laws
   take for granted: one that is ill typed or does not end would only make them
   compare less. */
let promise_law = {
  let long = QuickAndSlow.aim(~minimum=250, "took more than 20 steps");
  let left_out = QuickAndSlow.aim(~minimum=10, "with a quantifier left out");
  QuickAndSlow.law(
    ~quick=2,
    ~count=500,
    ~aims=[long, left_out],
    "Random programs are well typed and end",
    /* The expression shrinker may turn a type error into an unbound
       name. For a fault in the generator, report its source as drawn. */
    QCheck.make(
      ~print=Fn.id,
      Programs.gen({
        ...Programs.running,
        size: QuickAndSlow.is_quick_run ? 2 : Programs.running.size,
        shadows: true,
      }),
    ),
    src => {
      let exp = Programs.parse(src);
      let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
      if (!List.is_empty(Statics.Map.error_ids(info_map))) {
        QCheck.Test.fail_report(
          String.concat(~sep="\n", Haz3lcore.ErrorPrint.all(info_map)),
        );
      };
      if (Test_ImplicitQuantificationLaws.inserts(elab)) {
        QuickAndSlow.reach(left_out);
      };
      switch (
        Evaluator.evaluate_and_limit(
          ~env=Builtins.env_init,
          ~step_limit=100_000,
          elab,
        )
      ) {
      | LimitedCompleted((_, { step_count, _ })) =>
        if (step_count > 20) {
          QuickAndSlow.reach(long);
        };
        true;
      | StepLimitExceeded => Alcotest.fail("the program does not end")
      };
    },
  );
};

/* N.T is String at the ascription outside the inner module. */
let is_type_of_outer_module = () => {
  let (info_map, _) =
    AtOnce.exp(
      "module N = { type T = String } in ((module N = { type T = Int } in \"s\") : N.T)",
    )
    |> StandaloneProgram.statics_and_elab;
  List.is_empty(Statics.Map.error_ids(info_map));
};

/* Two types with one id would have one entry in the statics. */
let test_edited_ids = () =>
  List.iter(
    [
      (
        "module M = { type T = (Int, [Int]) } in ((1, [2]) : M.T)",
        ProgramEdits.Spell_out(0),
      ),
      ("(1 : (a=[Int]))", ProgramEdits.Type(0, Repeat, Any_type)),
      (
        "type S = + A([Int]) + B in 1",
        ProgramEdits.Type(0, Repeat, Any_type),
      ),
    ],
    ~f=((src, edit)) => {
      let exp = AtOnce.exp(src);
      let edited = ProgramEdits.apply(edit, exp);
      let ids = ref([]);
      let note = (continue, t: Typ.t) => {
        ids := [Typ.rep_id(t), ...ids^];
        continue(t);
      };
      ignore(Exp.map_term(~f_typ=note, edited));
      let what = src ++ ", " ++ ProgramEdits.show(edit);
      Alcotest.(check(bool))(
        what ++ ": is edited",
        true,
        !Exp.fast_equal_with_annotations(exp, edited),
      );
      Alcotest.(check(bool))(
        what ++ ": has an id twice",
        false,
        List.contains_dup(ids^, ~compare=Id.compare),
      );
    },
  );

let tests = (
  "Programs",
  [
    Test_Evaluator_Prelude.regression(
      "the type of a module, expected where another module has its name",
      is_type_of_outer_module,
    ),
    Alcotest.test_case(
      "What an edit writes has ids of its own",
      `Quick,
      test_edited_ids,
    ),
    Alcotest.test_case(
      "An edited partial application reads back as printed",
      `Quick,
      () => {
        let exp = Programs.parse("(fun (x : Int, y : Int) -> x + y)(_, 2)");
        let edited = ProgramEdits.apply(Misplace(15), exp);
        let printed = Programs.show(edited);
        Alcotest.check(
          Alcotest.bool,
          printed,
          true,
          Exp.fast_equal(edited, Programs.parse(printed)),
        );
      },
    ),
    ...promise_law,
  ],
);
