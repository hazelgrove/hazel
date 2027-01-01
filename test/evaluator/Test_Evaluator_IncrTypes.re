open Language;
open Haz3lcore;

/* Incremental evaluation against evaluation from scratch after each of a few
   edits in a row, with the cache going through all the runs, and with any
   probes in the first run and in the others. */

/* Results compared as they are shown: `_=1` is not `1`, nor is a label hole a
   malformed label, nor `A + B` the type `B + A`, and a function has its name. */
let testable_as_shown =
  Alcotest.testable(
    Fmt.using(
      e => {
        /* The text of a function does not have its name. */
        let names = ref([]);
        let f_exp = (continue, e: Exp.t) => {
          switch (e.term) {
          | Fun(_, _, _, Some(name))
          | TypFun(_, _, Some(name)) => names := [name, ...names^]
          /* No other form has a name that its text does not show. */
          | _ => ()
          };
          continue(e);
        };
        ignore(Exp.map_term(~f_exp, e));
        QCheck_Util.show_core_exp(e)
        ++ " with functions named "
        ++ String.concat(~sep=", ", List.rev(names^));
      },
      Fmt.string,
    ),
    Equality.(
      equality({
        ...semantic_settings,
        ignore_explicit_unlabelling: false,
        ignore_function_names: false,
        sums_as_maps: false,
        ignore_unknown_provenance: false,
      })
    ).
      exp,
  );

/* As the laws compare */
let check_runs =
    (
      ~pinned=None,
      ~on_limit=?,
      ~on_compared=?,
      ~require_comparison,
      ~may_diverge,
      runs,
    ) =>
  Test_Evaluator_Properties.check_incremental_runs(
    ~step_limit=100_000,
    ~same=Alcotest.equal(testable_as_shown),
    ~msg="Incremental eval and fresh eval agree",
    ~require_comparison,
    ~may_diverge,
    ~on_limit?,
    ~on_compared?,
    List.map(runs, ~f=((p, e)) => (p, pinned, e)),
  );

let edit_law =
    (~quick, ~count, ~slow_programs=?, ~require_comparison, programs, name) => {
  let limited = QuickAndSlow.aim("runs stopped at the step limit");
  let compared =
    QuickAndSlow.aim(
      ~minimum=count * 9 / 10,
      "compared at least one edit or replay",
    );
  let changed = QuickAndSlow.aim(~minimum=10, "edited");
  let reused = QuickAndSlow.aim(~minimum=count / 10, "reused a result");
  /* Arbitrary expressions need not elaborate, let alone exercise these. */
  let aim = QuickAndSlow.aim(~minimum=require_comparison ? 1 : 0);
  let left_out = aim("with a quantifier left out");
  let no_rules = aim("with a case without rules");
  let tested = aim("compared a test");
  let hinted = aim("compared one with a hint");
  let repeated = aim("compared one that ran more than once");
  let cases = programs =>
    QCheck.(
      triple(
        programs,
        make(~shrink=Shrink.list, st =>
          List.init(Programs.pick([1, 1, 2, 4], st), ~f=_ =>
            ProgramEdits.gen(st)
          )
        ),
        make(st => {
          let before = ProgramEdits.gen_probing(st);
          let after =
            Programs.percent(60, st) ? before : ProgramEdits.gen_probing(st);
          (before, after);
        }),
      )
    )
    |> QCheck.set_print(((exp, edits, (before, after))) =>
         Printf.sprintf(
           "%s\nwith %s; %s, then %s",
           Programs.show(exp),
           String.concat(
             ~sep=", then ",
             List.map(edits, ~f=ProgramEdits.show),
           ),
           ProgramEdits.show_probing(before),
           ProgramEdits.show_probing(after),
         )
       );
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~slow_cases=?Option.map(slow_programs, ~f=cases),
    ~aims=[
      limited,
      compared,
      changed,
      reused,
      left_out,
      no_rules,
      tested,
      hinted,
      repeated,
    ],
    "Incremental eval agrees with fresh eval after each of a few edits: "
    ++ name,
    cases(programs),
    ((exp, edits, (before, after))) => {
      let edited =
        List.folding_map(
          edits,
          ~init=exp,
          ~f=(exp, edit) => {
            let edited = ProgramEdits.apply(edit, exp);
            (edited, edited);
          },
        );
      let run = (probing, exp) => (
        ProgramEdits.probes_of(exp, probing),
        exp,
      );
      let states = ref([]);
      let on_compared = (before, exp, elab, state) => {
        let edited = !Exp.fast_equal_with_annotations(before, exp);
        states := [(edited, exp, elab, state), ...states^];
      };
      check_runs(
        ~on_limit=() => QuickAndSlow.reach(limited),
        ~on_compared,
        ~require_comparison,
        ~may_diverge=true,
        [run(before, exp), ...List.map(edited, ~f=run(after))],
      );
      let reach_if = (aim, is_reached) =>
        if (List.exists(states^, ~f=is_reached)) {
          QuickAndSlow.reach(aim);
        };
      let has_test =
          (is_one: list(TestMap.instance_report) => bool, (_, _, _, state)) =>
        List.exists(
          TestMap.to_list(EvaluatorState.get_tests(state)),
          ~f=((_, reports)) =>
          is_one(reports)
        );
      reach_if(compared, _ => true);
      reach_if(changed, ((edited, _, _, _)) => edited);
      reach_if(reused, ((edited, _, _, state)) =>
        edited && !Id.Map.is_empty(state.incr_eval.reused)
      );
      reach_if(no_rules, ((_, exp, _, _)) => Programs.has_empty_case(exp));
      reach_if(left_out, ((_, _, elab, _)) =>
        Test_ImplicitQuantificationLaws.inserts(elab)
      );
      reach_if(tested, has_test(_ => true));
      reach_if(
        hinted,
        has_test(
          List.exists(~f=(report: TestMap.instance_report) =>
            Option.is_some(report.hint)
          ),
        ),
      );
      reach_if(repeated, has_test(reports => List.length(reports) > 1));
      true;
    },
  );
};

let test_edits_around_signatures = () =>
  List.iter(
    [
      "let x = 1 in type T = { ? } in fun (a:T) -> a",
      "{ let x = 1; let f = fun (a:{ 0 @@ 2 }) -> a }",
      "{ let x = 1; type T = { ? }; let x = 5; let f = fun (a:T) -> a }",
      "module A = { let v = 1 } in module B = A in { let y = 0; type T = { ? } }",
    ],
    ~f=src => {
      let exp = Test_Evaluator_Prelude.parse_exp(src);
      let edited =
        Test_Evaluator_Incremental.replace_int_lit(~from=1, ~to_=7, exp);
      let probes: Test_Evaluator_Prelude.probes = {
        all: true,
        own: [],
      };
      check_runs(
        ~require_comparison=true,
        ~may_diverge=false,
        [(probes, exp), (probes, edited)],
      );
    },
  );

/* An edit under a module and a fixpoint, with and without probes. */
let test_other_term_at_id = () =>
  List.iter(
    [
      ("module M = { let a = 2 } in M.a", `None),
      ("let y = 2 in module M = { let b = y; let a = 1 } in M.a", `Module),
      (
        "let f = 2 in let f : Int -> Int = fun n -> if n == 0 then 0 else f(n - 1) in f(1)",
        `Fun,
      ),
    ],
    ~f=((src, probed)) => {
      let exp = Test_Evaluator_Prelude.parse_exp(src);
      let own = ref([]);
      let f_exp = (continue, e: Exp.t) => {
        switch (e.term, probed) {
        | (Module(_), `Module)
        | (Fun(_), `Fun) => own := [Exp.rep_id(e), ...own^]
        /* Only the forms above are probed. */
        | _ => ()
        };
        continue(e);
      };
      ignore(Exp.map_term(~f_exp, exp));
      let probes: Test_Evaluator_Prelude.probes = {
        all: false,
        own: own^,
      };
      Test_Evaluator_Properties.check_incremental_against_fresh(
        ~same=Alcotest.equal(testable_as_shown),
        ~msg=src,
        ~require_comparison=true,
        ~probes_before=probes,
        ~probes_after=probes,
        exp,
        Test_Evaluator_Incremental.replace_int_lit(~from=2, ~to_=5, exp),
      );
    },
  );

/* Check both defences independently. An empty case has no rule ids,
   and a temporary term must never have a cache entry. */
let test_case_without_arms = () => {
  let check = Alcotest.check(Alcotest.bool);
  let empty = AtOnce.exp("case v end");
  let invalid = List.mem(IdTagged.ids(empty), Id.invalid, ~equal=Id.equal);
  check(
    "empty case has no temporary id",
    true,
    Programs.has_empty_case(empty) && !invalid,
  );
  let (map, _) = StandaloneProgram.statics_and_elab(Exp.temp(EmptyHole));
  let info = StandaloneProgram.eval_info(map);
  check("temporary node in statics", true, Id.Map.mem(map, Id.invalid));
  check(
    "temporary node excluded from cache",
    false,
    Id.Map.mem(info.statics, Id.invalid),
  );
  let exp =
    AtOnce.exp(
      "let c = s in let (a, b) = t in let z = fun v -> case v end in 7",
    );
  let edited = ProgramEdits.apply(Swap(1), exp);
  Alcotest.(check(bool))(
    "is edited",
    true,
    !Exp.fast_equal_with_annotations(exp, edited),
  );
  Test_Evaluator_Properties.check_incremental_against_fresh(
    ~same=Alcotest.equal(testable_as_shown),
    ~msg="definitions swapped",
    ~require_comparison=true,
    exp,
    edited,
  );
};

/* A probe on a module captures the variables that the module reads from around
   it, not its members. */
let test_module_probe_captures = () => {
  let exp =
    Test_Evaluator_Prelude.parse_exp(
      "let y = 5 in module M = { let a = y; let b = a } in M.b",
    );
  let own = ref([]);
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | Module(_) => own := [Exp.rep_id(e), ...own^]
    /* Only the module is probed. */
    | _ => ()
    };
    continue(e);
  };
  ignore(Exp.map_term(~f_exp, exp));
  let probes: Test_Evaluator_Prelude.probes = {
    all: false,
    own: own^,
  };
  let (info_map, elab) =
    Test_Evaluator_Prelude.statics_with_probes(probes, exp);
  let eval_info =
    Test_Evaluator_Prelude.eval_info_with_probes(probes, exp, info_map);
  let (_, state) =
    Evaluator.evaluate(~eval_info, ~env=Builtins.env_init, elab);
  Alcotest.(check(list(string)))(
    "captured",
    ["y"],
    Id.Map.to_alist(EvaluatorState.get_probes(state))
    |> List.concat_map(~f=((_, samples)) => samples)
    |> List.concat_map(~f=(s: Sample.t) =>
         List.map(s.env, ~f=(e: Sample.Env.entry) => e.binding.name)
       ),
  );
};

/* Exercise each edit both with aliases declared here (`Qa`) and with
   paths to type members (`lib.a`). An edit that writes out the type can
   change which modules the program depends on. */
let edit_programs = (~module_types, ~shadows, name) =>
  edit_law(
    ~quick=1,
    ~count=400,
    ~require_comparison=true,
    Programs.arb({
      ...Programs.running,
      size: QuickAndSlow.is_quick_run ? 2 : Programs.running.size,
      module_types,
      shadows,
      stuck: shadows,
    }),
    name,
  );

/* `exp` with the types that `other` has, a program that is the same otherwise */
let with_types_of = (other: Exp.t, exp: Exp.t): Exp.t => {
  let types = Queue.create();
  let note = (_, t: Typ.t) => {
    Queue.enqueue(types, t);
    t;
  };
  ignore(Exp.map_term(~f_typ=note, other));
  Exp.map_term(~f_typ=(_, _) => Queue.dequeue_exn(types), exp);
};

/* A type that is edited puts another labeled entry around a module, which was
   evaluated already: its probe has one sample. */
let test_probed_module_is_labeled = () => {
  let probes: Test_Evaluator_Prelude.probes = {
    all: true,
    own: [],
  };
  let exp =
    Test_Evaluator_Prelude.parse_exp("{ let a = 7 } : { let a : Int }");
  let other =
    Test_Evaluator_Prelude.parse_exp("{ let a = 7 } : (b={ let a : Int })");
  check_runs(
    ~require_comparison=true,
    ~may_diverge=false,
    [(probes, exp), (probes, with_types_of(other, exp))],
  );
};

/* The body of a `let` evaluates under its environment (`SetEnv`), and a
   function there gets its own closure so its sample knows what `x` is. The edit
   puts the function under a second `let`. */
let test_sampled_function_has_closure = () => {
  let probes: Test_Evaluator_Prelude.probes = {
    all: true,
    own: [],
  };
  let exp =
    Test_Evaluator_Prelude.parse_exp("let x = 1 in ((fun n -> x), 2)");
  /* Around the function */
  let edited =
    Exp.map_term(
      ~f_exp=
        (continue, e: Exp.t) =>
          switch (e.term) {
          | Fun(_) =>
            IdTagged.FreshGrammar.(Exp.let_(Pat.var("y"), Exp.int(5), e))
          /* The program has one function. */
          | _ => continue(e)
          },
      exp,
    );
  check_runs(
    ~require_comparison=true,
    ~may_diverge=false,
    [(probes, exp), (probes, edited)],
  );
  let (info_map, elab) =
    Test_Evaluator_Prelude.statics_with_probes(probes, edited);
  let eval_info =
    Test_Evaluator_Prelude.eval_info_with_probes(probes, edited, info_map);
  let (_, state) =
    Evaluator.evaluate(~eval_info, ~env=Builtins.env_init, elab);
  let samples = Id.Map.data(EvaluatorState.get_probes(state)) |> List.concat;
  let is_bare_function = (s: Sample.t) =>
    switch (s.value.term) {
    | Fun(_) => true
    /* Any other value is no function, or has its closure. */
    | _ => false
    };
  Alcotest.(check(bool))(
    "a function without its closure",
    false,
    List.exists(samples, ~f=is_bare_function),
  );
};

/* The function that is given to the other has ascriptions of its own type, which
   it gets again after an edit of that type (#2254). */
let test_argument_ascriptions = () => {
  let program = (argument): Exp.t =>
    Test_Evaluator_Prelude.parse_exp(
      Printf.sprintf(
        "let f = (fun x -> x) : ((%s -> (Int -> Int)) -> ((Int -> Int) -> (Int -> Int))) in f(f(fun y : (Int -> Int) -> y))(fun v -> 9)",
        argument,
      ),
    );
  let exp = program("(Int -> Int)");
  let probes: Test_Evaluator_Prelude.probes = {
    all: false,
    own: [],
  };
  check_runs(
    ~require_comparison=true,
    ~may_diverge=false,
    [
      (probes, exp),
      (probes, with_types_of(program("(a=(Int -> Int))"), exp)),
    ],
  );
};

/* A fixpoint is evaluated a second time under its id, with its environment. The
   ascription that went into it still counts there: without that the entry of the
   run before, of all of it, was taken for the second part alone. */
let test_ascribed_fixpoint = () => {
  /* Without the parentheses that its text needs */
  let program = t =>
    Test_Evaluator_Prelude.parse_exp(
      Printf.sprintf("(fix \"\" -> ()) : %s", t),
    )
    |> Exp.map_term(~f_exp=(continue, e: Exp.t) =>
         switch (e.term) {
         | Parens(e) => continue(e)
         /* No other form is one. */
         | _ => continue(e)
         }
       );
  let probes: Test_Evaluator_Prelude.probes = {
    all: true,
    own: [],
  };
  let exp = program("String");
  let edited = with_types_of(program("?"), exp);
  check_runs(
    ~require_comparison=true,
    ~may_diverge=false,
    [(probes, exp), (probes, edited)],
  );
};

/* The written value stays put. Its type changes the cast inside the
   inserted tuple or the fixpoint around it. Check results and samples
   after the edit and again after undoing it. */
let test_edit_lift = () => {
  let probes: Test_Evaluator_Prelude.probes = {
    all: true,
    own: [],
  };
  let edit = (program, before, after) => {
    let parse = ty =>
      Test_Evaluator_Prelude.parse_exp(Printf.sprintf(program, ty));
    let exp = parse(before);
    let edited = with_types_of(parse(after), exp);
    check_runs(
      ~require_comparison=true,
      ~may_diverge=false,
      [(probes, exp), (probes, edited), (probes, exp)],
    );
  };
  edit("type T = + C((a=%s)) in C(fun n -> n)", "?", "? -> Int");
  edit("let f : (a=%s) -> Int = ? in f(fun n -> n)", "? -> ?", "? -> Int");
  edit("let f : %s = fun n -> f in f", "(b=?)", "(a=(b=?))");
  edit("let f : %s = typfun t -> f in f", "(b=?)", "(a=(b=?))");
};

/* Even the test itself can be the value of a field. The report
   still belongs to the written test, also through several lifts. */
let test_lifted_sites = () =>
  List.iter(
    [
      "test true end : (a=())",
      "test false end : (a=(b=()))",
      "hint \"h\" test true end : (a=())",
      "let t : (a=()) = test true end in t",
      "(fun x : (a=()) -> x)(test true end)",
      "[test true end] : [(a=())]",
      "let t : (a=(),b=Bool) = (test true end, false) in t",
      "let t : (a=(b=()),c=Int) = (test true end, 2) in t",
    ],
    ~f=src => {
      let exp = Test_Evaluator_Prelude.parse_exp(src);
      let (info, elab) = StandaloneProgram.statics_and_elab(exp);
      let (_, state) = Evaluator.evaluate(~env=Builtins.env_init, elab);
      let ids = Test_Evaluator_Prelude.written_ids(exp);
      let reports = TestMap.to_list(EvaluatorState.get_tests(state));
      Alcotest.check(Alcotest.int, src, 1, List.length(reports));
      List.iter(
        reports,
        ~f=((id, _)) => {
          Alcotest.check(Alcotest.bool, src, true, Id.Set.mem(ids, id));
          switch (Statics.Map.lookup_exp(id, info)) {
          | Some({ user_term: { term: Test(_) | HintedTest(_), _ }, _ }) =>
            ()
          | _ => Alcotest.fail(src)
          };
        },
      );
    },
  );

/* The second run takes the report of the first call from the run before, at the id
   that the test had there. */
let test_labeled_test = () => {
  let exp =
    Test_Evaluator_Prelude.parse_exp(
      "let f = fun x -> (hint \"h\" test x == 1 end : (a=())) in (f(1), f(2))",
    );
  let edited =
    Test_Evaluator_Incremental.replace_int_lit(~from=2, ~to_=3, exp);
  Test_Evaluator_Properties.check_incremental_against_fresh(
    ~same=Alcotest.equal(testable_as_shown),
    ~msg="an argument edited",
    ~require_comparison=true,
    exp,
    edited,
  );
};

/* Reuse the same ids and probes when a binder disappears and comes back. */
let replay_edit = (exp, edits) => {
  let probes: Test_Evaluator_Prelude.probes = {
    all: true,
    own: [],
  };
  check_runs(
    ~require_comparison=true,
    ~may_diverge=false,
    List.map([exp, ...edits], ~f=e => (probes, e)),
  );
};

let erase_and_fill = () =>
  List.iter(
    [
      "let x = 1 in let y = 2 * 3 in x + 10",
      "let x = 2 * 3 in x + 1",
      "(fun x -> x + 1)(2 * 3)",
      "case [1, 2] | x::rest => rest | [] => [] end",
      "case 5 | x => x + 1 | _ => 8 end",
    ],
    ~f=src => {
      let exp = Test_Evaluator_Prelude.parse_exp(src);
      let erased = ProgramEdits.apply(Binder(0, None), exp);
      let filled = ProgramEdits.apply(Binder(0, Some("edited")), erased);
      replay_edit(exp, [erased, filled, erased]);
    },
  );

let check_retyped_calls = exp => {
  let calls = Test_Evaluator_Properties.calls_made(exp);
  Alcotest.(check(int))("the outer and inner calls", 2, List.length(calls));
  List.iter(
    calls,
    ~f=call => {
      let pinned = Some(call);
      let p = Test_Evaluator_Prelude.no_probes;
      let edited =
        Option.value_exn(ProgramEdits.retype_pinned(~index=0, ~pinned, exp));
      check_runs(
        ~pinned,
        ~require_comparison=true,
        ~may_diverge=false,
        [(p, exp), (p, edited)],
      );
    },
  );
};

/* A module has several syntax ids. Pick the order that used to let
   another id overwrite the pin on its inserted signature cast. */
let test_pin_in_module = () => {
  let exp =
    Programs.parse(
      "(fun (m : { let a : Int }) -> m.a)({ let b = 0; let a = (fun x -> x)(1) })",
    )
    |> Exp.map_term(~f_exp=(continue, e: Exp.t) =>
         switch (e.term) {
         | Module(_) =>
           let ids =
             List.sort(IdTagged.ids(e), ~compare=(a, b) =>
               Id.compare(b, a)
             );
           continue({
             ...e,
             annotation: {
               ...e.annotation,
               ids,
             },
           });
         | _ => continue(e)
         }
       );
  check_retyped_calls(exp);
};

let test_pin_in_implicit_typfun = () =>
  Programs.parse("let f : a -> a = fun x -> (fun y -> y)(x) in f@<Int>(1)")
  |> check_retyped_calls;

let tests = (
  "Evaluator.IncrTypes",
  edit_programs(~module_types=false, ~shadows=false, "programs that run")
  @ edit_programs(
      ~module_types=false,
      ~shadows=true,
      "with shadowing and stuck parts",
    )
  @ edit_programs(
      ~module_types=true,
      ~shadows=false,
      "with types of modules",
    )
  @ edit_programs(
      ~module_types=true,
      ~shadows=true,
      "with types of modules, shadowing and stuck parts",
    )
  /* Mostly ill typed, with all forms */
  @ edit_law(
      ~quick=10,
      ~count=2000,
      ~slow_programs=QCheck_Util.arb_exp_full(),
      ~require_comparison=false,
      QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()),
      "any expressions",
    )
  @ [
    Alcotest.test_case(
      "Retyping a pinned call inside a module with an inserted cast",
      `Quick,
      test_pin_in_module,
    ),
    Alcotest.test_case(
      "Retyping a pinned call under an implicit type abstraction",
      `Quick,
      test_pin_in_implicit_typfun,
    ),
    Alcotest.test_case(
      "An edit to a value beside a signature hole",
      `Quick,
      test_edits_around_signatures,
    ),
    Alcotest.test_case("Erase and fill a binder", `Quick, erase_and_fill),
    Alcotest.test_case(
      "A later branch starts matching and the earlier one must wait",
      `Quick,
      () =>
      List.iter(
        [
          "case 5 + 5 | ? => 1 + 1 | 6 => 2 end",
          "let f = fun x -> case x | ? => 1 + 1 | 6 => 2 end in f(10) + f(4)",
          "case (10, 2 * 3) | (?, y) => y + 1 | (6, _) => 2 end",
        ],
        ~f=src => {
          let exp = AtOnce.exp(src);
          let want =
            AtOnce.exp(
              String.substr_replace_first(src, ~pattern="6", ~with_="10"),
            );
          let edited =
            List.init(8, ~f=i => ProgramEdits.apply(Number(i, false), exp))
            |> List.find_exn(~f=Alcotest.equal(testable_as_shown, want));
          replay_edit(exp, [edited, exp]);
        },
      )
    ),
    Alcotest.test_case(
      "Editing the pattern can change which arm matches",
      `Quick,
      () => {
        let exp = AtOnce.exp("case 3 | 3 => 1 | _ => 2 end");
        let want = AtOnce.exp("case 3 | 10 => 1 | _ => 2 end");
        let edited =
          List.init(4, ~f=i => ProgramEdits.apply(Number(i, false), exp))
          |> List.find_exn(~f=Alcotest.equal(testable_as_shown, want));
        let none = Test_Evaluator_Prelude.no_probes;
        check_runs(
          ~require_comparison=true,
          ~may_diverge=false,
          [(none, exp), (none, edited)],
        );
      },
    ),
    Alcotest.test_case(
      "Ids at which the program has another term",
      `Quick,
      test_other_term_at_id,
    ),
    Alcotest.test_case(
      "A case without arms is not the entry of another term",
      `Quick,
      test_case_without_arms,
    ),
    Alcotest.test_case(
      "A probe on a module captures what the module reads",
      `Quick,
      test_module_probe_captures,
    ),
    Alcotest.test_case(
      "An argument has its ascriptions when a type before it gets a label",
      `Quick,
      test_argument_ascriptions,
    ),
    Alcotest.test_case(
      "The samples of a fixpoint when the type around it is edited",
      `Quick,
      test_ascribed_fixpoint,
    ),
    Alcotest.test_case(
      "Editing the type that gives a value a label",
      `Quick,
      test_edit_lift,
    ),
    Alcotest.test_case(
      "The reports of a test that a type gives a label",
      `Quick,
      test_labeled_test,
    ),
    Alcotest.test_case(
      "Tests lifted into fields keep their reports at the written test",
      `Quick,
      test_lifted_sites,
    ),
    Alcotest.test_case(
      "A probed module that gets a label",
      `Quick,
      test_probed_module_is_labeled,
    ),
    Alcotest.test_case(
      "A probed function that is the body of a let is sampled with its closure",
      `Quick,
      test_sampled_function_has_closure,
    ),
  ],
);
