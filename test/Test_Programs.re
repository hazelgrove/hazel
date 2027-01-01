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

let member_reads = {
  let cases = QuickAndSlow.aim(~minimum=1, "reads by case");
  QuickAndSlow.law(
    ~quick=2,
    ~count=24,
    ~aims=[cases],
    "Reading a generated module member by its label gives that member",
    QCheck.make(~print=Fn.id, Programs.gen_member_read),
    src => {
      let exp = Programs.parse(src);
      if (Programs.has(
            fun
            | Match(_) => true
            | _ => false,
            exp,
          )) {
        QuickAndSlow.reach(cases);
      };
      let (info, elab) = StandaloneProgram.statics_and_elab(exp);
      let result =
        Test_Evaluator_Prelude.(printed_with_ascriptions(evaluate(elab)));
      List.is_empty(Statics.Map.error_ids(info))
      && String.equal(result, "7")
      || QCheck.Test.fail_report("Expected 7, got " ++ result);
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

/* Check the set of edits, independent of the order of the walk. */
let edits_reach = (src, edit, expected) => {
  let exp = Programs.parse(src);
  let sorted = List.sort(~compare=String.compare);
  let n = List.length(expected);
  let at = i => Programs.show(ProgramEdits.apply(edit(i), exp));
  let actual = List.init(n, ~f=at);
  let check = Alcotest.(check(list(string)));
  check(src ++ " repeats", actual, List.init(n, ~f=i => at(i + n)));
  let shown = s => Programs.show(Programs.parse(s));
  check(src, sorted(List.map(expected, ~f=shown)), sorted(actual));
};

let one = (edit, src, expected) => {
  let edited = ProgramEdits.apply(edit, Programs.parse(src));
  Alcotest.(check(string))(
    src,
    Programs.show(AtOnce.exp(expected)),
    Programs.show(edited),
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
  /* The public declaration, even when its spelling differs from the
     implementation, is where the member is bound. */
  let manifest = "type U = Int in module M : { type T = U } = { type T = Int } in ";
  edits_reach(manifest ++ "(1 : M.T)", spell, [manifest ++ "(1 : U)"]);
  let hidden = manifest ++ "type U = String in (1 : M.T)";
  edits_reach(hidden, spell, [hidden]);
  let second_name = manifest ++ "module N = M in ";
  edits_reach(second_name ++ "(1 : N.T)", spell, [second_name ++ "(1 : U)"]);
  let nested = "module M = { module N = { type T = Int } } in ";
  edits_reach(nested ++ "(1 : M.N.T)", spell, [nested ++ "(1 : Int)"]);
  let outer = "type U = Int in module M = { type T = U } in ";
  edits_reach(outer ++ "(1 : M.T)", spell, [outer ++ "(1 : U)"]);
  let shadowed = outer ++ "type U = String in (1 : M.T)";
  edits_reach(shadowed, spell, [shadowed]);
  let local = "module M = { type U = Int; type T = U } in (1 : M.T)";
  edits_reach(local, spell, [local]);
  let modules = ty =>
    "module N = { type U = Int } in module M = { type T = "
    ++ ty
    ++ " } in module N = { type U = String } in (1 : M.T)";
  edits_reach(modules("N.U"), spell, [modules("Int")]);
  let first = "module M = { type T = Int } in theorem t = (1 : ";
  let theorem = ty => first ++ ty ++ ") == 1 in ()";
  edits_reach(theorem("M.T"), spell, [theorem("Int")]);
  let parens = "module M = { type (T) = Int } in ";
  edits_reach(parens ++ "(1 : M.T)", spell, [parens ++ "(1 : Int)"]);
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
  let rename = one(ProgramEdits.Rename(0, true));
  let add = one(ProgramEdits.Add(0, false));
  one(
    Rename(1, true),
    "let x = 1 in let xr = 2 in (x, xr)",
    "let xr' = 1 in let xr = 2 in (xr', xr)",
  );
  rename("let x = 1 in x + xr", "let xr' = 1 in xr' + xr");
  rename("let x = 1 in (x=x, xr=2)", "let xr' = 1 in (xr'=xr', xr=2)");
  add("let n1new = 1 in n1new", "let n1new = 1 in let n1new' = 5 in n1new");
  add("let _ = 1 in n0new", "let _ = 1 in let n0new' = 5 in n0new");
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
  one(Delete(0), "use Float in 1.5", "1.5");
  one(
    Add(0, false),
    "use Float in 1.5",
    "use Float in let n0new = 5 in 1.5",
  );
  let annotation = i => ProgramEdits.Type(i, Write("String"), Annotation);
  edits_reach(
    "^^fold(let x : Int = 1 in x)",
    annotation,
    ["^^fold(let x : String = 1 in x)"],
  );
  let src = (a, z) =>
    Printf.sprintf(
      "(test true end; use Int in module M : %s = { let a = 1 } in let z : %s = 2 in z)",
      a,
      z,
    );
  let signature = "{ let a : Int }";
  edits_reach(
    src(signature, "Int"),
    annotation,
    [
      src(signature, "String"),
      src("{ let a : String }", "Int"),
      src("String", "Int"),
    ],
  );
};

let test_quoted = () => {
  let src = "of_alfa_typ a end";
  Alcotest.(check(bool))(
    src,
    true,
    Exp.fast_equal(AtOnce.exp(src), Programs.parse(src)),
  );
  let quote = (binder, ty) =>
    Printf.sprintf(
      "(let %s = of_alfa_typ Num end in of_alfa_typ %s end)",
      binder,
      ty,
    );
  one(
    Rename(0, true),
    quote("$t", "$t -> $t"),
    quote("$tr", "$tr -> $tr"),
  );
  one(
    Rename(0, false),
    quote("$u", "Num -> $u"),
    quote("$ur", "Num -> $u"),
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
  let rec reached = n => {
    let probes = ProgramEdits.probes_of(exp, ProgramEdits.gen_probing(st));
    List.mem(probes.own, id, ~equal=Id.equal) || n > 1 && reached(n - 1);
  };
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

let quick = (name, test) => Alcotest.test_case(name, `Quick, test);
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
    quick("Spell out a type in scope", test_spell_out),
    quick("Edit only written types", test_written_types),
    quick("New names are fresh", test_fresh_names),
    quick("Each name at each place and each annotation", test_places),
    quick("Names quoted inside a type", test_quoted),
    quick("A module name gets its own probe", test_module_name),
    quick("Leave out a list entry", () => reaches_shrink("[1,2,3]", "[1,3]")),
    quick("A literal for an alias", () => {
      let start = "type T = Int in let x : T = 2 in ";
      reaches_shrink(start ++ "x + 2", start ++ "1 + 2");
    }),
    ...member_reads @ promise_law,
  ],
);
