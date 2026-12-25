open Language;

/* What Programs.rei promises of a program without stuck parts, and the laws
   take for granted: one that is ill typed or does not end would only make them
   compare less. Without the types of modules for the fault below, and without
   members that have the name of a label (see Test_Evaluator_Properties). */
let promise_law =
  QuickAndSlow.law(
    ~quick=5,
    ~count=500,
    "Random programs are well typed and end",
    Programs.arb({
      ...Programs.running,
      shadows: true,
      own_label: false,
      module_types: false,
    }),
    exp => {
      let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
      Alcotest.(check(int))(
        "static errors",
        0,
        List.length(Statics.Map.error_ids(info_map)),
      );
      switch (
        Evaluator.evaluate_and_limit(
          ~env=Builtins.env_init,
          ~step_limit=100_000,
          elab,
        )
      ) {
      | LimitedCompleted(_) => true
      | StepLimitExceeded => Alcotest.fail("the program does not end")
      };
    },
  );

/* N.T is String, but the "s" is taken to be of the inner module's T. */
let is_type_of_outer_module = () => {
  let (info_map, _) =
    AtOnce.exp(
      "module N = { type T = String } in ((module N = { type T = Int } in \"s\") : N.T)",
    )
    |> StandaloneProgram.statics_and_elab;
  List.is_empty(Statics.Map.error_ids(info_map));
};

let tests = (
  "Programs",
  [
    Test_Evaluator_Prelude.known_fault(
      "the type of a module, expected where another module has its name",
      is_type_of_outer_module,
    ),
    ...promise_law,
  ],
);
