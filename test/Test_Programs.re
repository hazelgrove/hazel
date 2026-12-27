open Language;

/* What Programs.rei promises of a program without stuck parts, and the laws
   take for granted: one that is ill typed or does not end would only make them
   compare less. Without the types of modules for the fault below, and without
   members that have the name of a label (see Test_Evaluator_Properties). */
let promise_law = {
  let long = QuickAndSlow.aim(~minimum=250, "took more than 20 steps");
  let left_out = QuickAndSlow.aim(~minimum=10, "with a quantifier left out");
  QuickAndSlow.law(
    ~quick=2,
    ~count=500,
    ~aims=[long, left_out],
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

/* N.T is String, but the "s" is taken to be of the inner module's T. Repaired
   by the new modules. */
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

/* Check the set of edits, independent of the order of the walk. */
let edits_reach = (src, edit, expected) => {
  let exp = Programs.parse(src);
  let sorted = List.sort(~compare=String.compare);
  let actual =
    List.init(List.length(expected), ~f=i =>
      Programs.show(ProgramEdits.apply(edit(i), exp))
    );
  Alcotest.(check(list(string)))(
    src,
    sorted(List.map(expected, ~f=s => Programs.show(Programs.parse(s)))),
    sorted(actual),
  );
};

let test_spell_out = () => {
  let first = "module M = { type T = Int } in let x = (1 : ";
  let second = ") in module M = { type T = String } in (x, (\"s\" : ";
  let src = (a, b) => first ++ a ++ second ++ b ++ "))";
  let spell = i => ProgramEdits.Spell_out(i);
  edits_reach(
    src("M.T", "M.T"),
    spell,
    [src("Int", "M.T"), src("M.T", "String")],
  );
  let signed = "module M : { type T = Int } = { type T = Int } in ";
  edits_reach(signed ++ "(1 : M.T)", spell, [signed ++ "(1 : Int)"]);
  let local = "module M = { type U = Int; type T = U } in (1 : M.T)";
  edits_reach(local, spell, [local]);
};

let test_written_types = () => {
  let exp = Programs.parse("([1], 2 :: [], [] @ [])");
  let write = i => ProgramEdits.Type(i, Write("String"), Any_type);
  List.iter([write(0), Label(0, Label("a"))], ~f=edit =>
    Alcotest.(check(bool))(
      ProgramEdits.show(edit),
      true,
      Exp.fast_equal_with_annotations(exp, ProgramEdits.apply(edit, exp)),
    )
  );
  edits_reach(
    "type S = + A(Int) + B in 1",
    write,
    ["type S = String in 1", "type S = + A(String) + B in 1"],
  );
};

let test_fresh_names = () => {
  edits_reach(
    "let x = 1 in let xr = 2 in (x, xr)",
    _ => ProgramEdits.Rename(1, true),
    ["let xrr = 1 in let xr = 2 in (xrr, xr)"],
  );
  edits_reach(
    "let x = 1 in (x=x, xr=2)",
    _ => ProgramEdits.Rename(0, true),
    ["let xrr = 1 in (xrr=xrr, xr=2)"],
  );
  edits_reach(
    "let n1new = 1 in n1new",
    _ => ProgramEdits.Add(0, false),
    ["let n1new = 1 in let n2new = 5 in n1new"],
  );
};

let test_places = () => {
  let x = "let x = 1 in ";
  let y = "let y = 2 in ";
  let body = "(x, y)";
  edits_reach(
    x ++ y ++ body,
    i => ProgramEdits.Add(i, true),
    List.concat_map(["let x = 5 in ", "let y = 5 in "], ~f=z =>
      [x ++ z ++ y ++ body, x ++ y ++ z ++ body]
    ),
  );
  let module_ = "module M : { let a : ";
  let body = " } = { let a = 1 } in let z : ";
  let src = (a, z) =>
    "(test true end; use Int in " ++ module_ ++ a ++ body ++ z ++ " = 2 in z)";
  edits_reach(
    src("Int", "Int"),
    i => ProgramEdits.Type(i, Write("String"), Annotation),
    [
      src("Int", "String"),
      src("String", "Int"),
      "(test true end; use Int in module M : String = { let a = 1 } in let z : Int = 2 in z)",
    ],
  );
};

let test_quoted = () => {
  let src = x =>
    Printf.sprintf(
      "(let %s = of_alfa_typ Num end in of_alfa_typ %s -> %s end)",
      x,
      x,
      x,
    );
  let edited =
    ProgramEdits.apply(Rename(0, true), Programs.parse(src("$t")));
  Alcotest.(check(string))(
    "both type uses",
    Programs.show(AtOnce.exp(src("$tr"))),
    Programs.show(edited),
  );
};

let test_module_name = () => {
  let exp = Programs.parse("module M = { let a = 1 } in M.a");
  let id =
    switch (exp.term) {
    | ModuleExp(p, _, _) => MPat.rep_id(p)
    | _ => Alcotest.fail("expected a module")
    };
  let st = Stdlib.Random.State.make([|42|]);
  let rec reached = n =>
    n > 0
    && (
      List.mem(
        ProgramEdits.probes_of(exp, ProgramEdits.gen_probing(st)).own,
        id,
        ~equal=Id.equal,
      )
      || reached(n - 1)
    );
  Alcotest.(check(bool))("probe on M", true, reached(100));
};

let reaches_shrink = (src, expected) => {
  let found = ref(false);
  let wanted = Programs.show(Programs.parse(expected));
  Programs.shrink(Programs.parse(src), e =>
    if (String.equal(Programs.show(e), wanted)) {
      found := true;
    }
  );
  Alcotest.(check(bool))(src ++ " shrinks to " ++ expected, true, found^);
};

/* Statics that raises where the program has a string */
let test_shrink_raising = () => {
  let is_string = (e: Exp.term) =>
    switch (e) {
    | Atom(String(_)) => true
    /* No other form is a string. */
    | _ => false
    };
  let statics = exp =>
    Programs.has(is_string, exp)
      ? failwith("a string") : StandaloneProgram.statics_and_elab(exp);
  let found = ref([]);
  Programs.shrink_with(~statics, Programs.parse("(1, \"s\")"), e =>
    found := [e, ...found^]
  );
  let without_number = Programs.show(Programs.parse("(\"s\")"));
  Alcotest.(check(bool))(
    "leaves out what does not matter",
    true,
    List.exists(found^, ~f=e =>
      String.equal(Programs.show(e), without_number)
    ),
  );
  Alcotest.(check(bool))(
    "only programs for which it still raises",
    true,
    List.for_all(found^, ~f=Programs.has(is_string)),
  );
};

let tests = (
  "Programs",
  [
    Test_Evaluator_Prelude.known_fault(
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
    Alcotest.test_case(
      "A type spelled out comes from the module in scope",
      `Quick,
      test_spell_out,
    ),
    Alcotest.test_case(
      "Type edits reach only written types",
      `Quick,
      test_written_types,
    ),
    Alcotest.test_case("New names are fresh", `Quick, test_fresh_names),
    Alcotest.test_case(
      "Each name at each place and each annotation",
      `Quick,
      test_places,
    ),
    Alcotest.test_case("Names quoted inside a type", `Quick, test_quoted),
    Alcotest.test_case(
      "A module name gets its own probe",
      `Quick,
      test_module_name,
    ),
    Alcotest.test_case("Leave out a list entry", `Quick, () =>
      reaches_shrink("[1,2,3]", "[1,3]")
    ),
    Alcotest.test_case(
      "A program for which statics raises is made smaller",
      `Quick,
      test_shrink_raising,
    ),
    Alcotest.test_case("A literal for an alias", `Quick, () =>
      reaches_shrink(
        "type T = Int in let x : T = 2 in x + 2",
        "type T = Int in let x : T = 2 in 1 + 2",
      )
    ),
    ...promise_law,
  ],
);
