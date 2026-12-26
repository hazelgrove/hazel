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

/* Whether the laws compare the samples at a module that is put into a labeled
   entry, for a type that has the label. Not until #3439 repairs the fault "a
   probed module that gets a label has a sample too many", pinned below: an edit does
   that at about one in 16000 programs. */
let labeled_modules_sampled = false;
let samples_except = (exp: Exp.t, elab: Exp.t): Id.Set.t => {
  let ids_of = (is_one: Exp.t => bool, e: Exp.t): Id.Set.t => {
    let found = ref(Id.Set.empty);
    let f_exp = (continue, e: Exp.t): Exp.t => {
      if (is_one(e)) {
        found := List.fold(IdTagged.ids(e), ~init=found^, ~f=Id.Set.add);
      };
      continue(e);
    };
    ignore(Exp.map_term(~f_exp, e));
    found^;
  };
  let is_module = (e: Exp.t) =>
    switch (e.term) {
    | Module(_) => true
    /* No other form is a module as it is written. */
    | _ => false
    };
  /* A module is elaborated to its definitions, and the entry around it has its
     id. */
  let is_labeled_entry = (e: Exp.t) =>
    switch (e.term) {
    /* The tuple that closes a module of one member, `(a=a)` */
    | Tuple([Labeled(_, _, { term: Var(_), _ })]) => false
    | Tuple([Labeled(_)]) => true
    /* Only the entry of one label is made for a value without it. */
    | _ => false
    };
  labeled_modules_sampled
    ? Id.Set.empty
    : {
      let modules = ids_of(is_module, exp);
      Id.Set.to_list(ids_of(is_labeled_entry, elab))
      |> List.filter(~f=Id.Set.mem(modules))
      |> List.fold(~init=Id.Set.empty, ~f=Id.Set.add);
    };
};

/* Whether a sampled function always has the values that it reads. Not until the
   fault "a probed function that is the body of a let is sampled without its
   closure", pinned below, is repaired. */
let functions_sampled_closed = false;

/* As the laws compare, without the known faults */
let check_runs =
    (
      ~check_entries=?,
      ~on_compared=?,
      ~require_comparison,
      ~may_diverge,
      runs,
    ) =>
  Test_Evaluator_Properties.check_incremental_runs(
    ~step_limit=100_000,
    ~testable=testable_as_shown,
    ~samples_except,
    ~samples_may_lack_closure=!functions_sampled_closed,
    ~msg="Incremental eval and fresh eval agree",
    ~require_comparison,
    ~may_diverge,
    ~check_entries?,
    ~on_compared?,
    runs,
  );

let edit_law =
    (~check_entries=true, ~quick, ~count, ~require_comparison, programs, name) => {
  let changed = QuickAndSlow.aim("edited");
  let reused = QuickAndSlow.aim("reused a result");
  let left_out = QuickAndSlow.aim("with a quantifier left out");
  let no_rules = QuickAndSlow.aim("with a case without rules");
  let tested = QuickAndSlow.aim("compared a test");
  let hinted = QuickAndSlow.aim("compared one with a hint");
  let repeated = QuickAndSlow.aim("compared one that ran more than once");
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~aims=[changed, reused, left_out, no_rules, tested, hinted, repeated],
    "Incremental eval agrees with fresh eval after each of a few edits: "
    ++ name,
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
       ),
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
      if (List.exists(edited, ~f=e =>
            !Exp.fast_equal_with_annotations(e, exp)
          )) {
        QuickAndSlow.reach(changed);
      };
      let states = ref([]);
      check_runs(
        ~check_entries,
        ~on_compared=state => states := [state, ...states^],
        ~require_comparison,
        ~may_diverge=true,
        [run(before, exp), ...List.map(edited, ~f=run(after))],
      );
      let reach_if = (aim, is_reached: EvaluatorState.t => bool) =>
        if (List.exists(states^, ~f=is_reached)) {
          QuickAndSlow.reach(aim);
        };
      let has_test = (is_one: list(TestMap.instance_report) => bool, state) =>
        List.exists(
          TestMap.to_list(EvaluatorState.get_tests(state)),
          ~f=((_, reports)) =>
          is_one(reports)
        );
      reach_if(reused, state => !Id.Map.is_empty(state.incr_eval.reused));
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
      if (Programs.has_empty_case(exp)) {
        QuickAndSlow.reach(no_rules);
      };
      if (Test_ImplicitQuantificationLaws.inserts(
            snd(StandaloneProgram.statics_and_elab(exp)),
          )) {
        QuickAndSlow.reach(left_out);
      };
      true;
    },
  );
};

/* Where the program has another term at an id than what the user wrote there:
   the tuple that closes a module, and a fixpoint. */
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
        ~testable=testable_as_shown,
        ~msg=src,
        ~require_comparison=true,
        ~probes_before=probes,
        ~probes_after=probes,
        exp,
        Test_Evaluator_Incremental.replace_int_lit(~from=2, ~to_=5, exp),
      );
    },
  );

/* What evaluation makes has no id of its own, and is not to be taken for the
   `case`, which had the same one. */
let test_case_without_arms = () => {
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
    ~testable=testable_as_shown,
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

/* Without the fault of Test_Evaluator_ProgramEntries: each run compares the
   entries too. */
let programs: Programs.options = {
  ...Programs.running,
  module_types: false,
};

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

/* The type that is edited puts a labeled entry around the module, which was
   evaluated already: its probe keeps the sample of that and gets another. #3439
   does not put the entry there. See `labeled_modules_sampled`. */
let probed_module_is_labeled = () => {
  let probes: Test_Evaluator_Prelude.probes = {
    all: true,
    own: [],
  };
  let exp = Test_Evaluator_Prelude.parse_exp("{ let a = 7 } : (a=Int)");
  let other = Test_Evaluator_Prelude.parse_exp("{ let a = 7 } : (b=(a=Int))");
  let runs = [(probes, exp), (probes, with_types_of(other, exp))];
  /* What the laws leave out has to be all that differs. */
  check_runs(~require_comparison=true, ~may_diverge=false, runs);
  switch (
    Test_Evaluator_Properties.check_incremental_runs(
      ~testable=testable_as_shown,
      ~msg="known fault",
      ~require_comparison=true,
      runs,
    )
  ) {
  | () => true
  | exception _ => false
  };
};

/* The body of a `let` is evaluated directly under a closure, which gives a
   function there its values, so it gets none of its own. The entry in the cache
   has the closure (`omitted_closure` in the evaluator), but the sample at the
   function was recorded before that, without: it does not say what `x` is. The
   edit puts the function there; from scratch its sample then lacks the closure,
   and the one that is reused has it. */
let sampled_function_has_closure = () => {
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
  let runs = [(probes, exp), (probes, edited)];
  /* What the laws leave out has to be all that differs. */
  check_runs(~require_comparison=true, ~may_diverge=false, runs);
  switch (
    Test_Evaluator_Properties.check_incremental_runs(
      ~testable=testable_as_shown,
      ~msg="known fault",
      ~require_comparison=true,
      runs,
    )
  ) {
  | () => true
  | exception _ => false
  };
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

/* The `typfun` that is left out goes around the `type` if that names `t`, and
   else around the function: the edit moves it past the parentheses, whose probe
   then has another value. */
let test_typfun_moves = () => {
  let program = t =>
    Test_Evaluator_Prelude.parse_exp(
      Printf.sprintf(
        "let f : t -> Int = type S = %s in (fun x -> 1) in f@<Int>",
        t,
      ),
    );
  let probes: Test_Evaluator_Prelude.probes = {
    all: true,
    own: [],
  };
  let exp = program("t");
  let edited = with_types_of(program("Int"), exp);
  check_runs(
    ~require_comparison=true,
    ~may_diverge=false,
    [(probes, exp), (probes, edited), (probes, exp)],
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

/* A test that a type gives a label, with no parentheses around it, is put into the
   tuple, which takes its id: its report is at another one, new at each
   elaboration, where nothing that looks for the test finds it. */
let labeled_test_has_its_id = () => {
  let exp = Test_Evaluator_Prelude.parse_exp("test true end : (a=())");
  let (_, elab) = StandaloneProgram.statics_and_elab(exp);
  let (_, state) = Evaluator.evaluate(~env=Builtins.env_init, elab);
  let ids = Test_Evaluator_Prelude.written_ids(exp);
  List.for_all(
    TestMap.to_list(EvaluatorState.get_tests(state)), ~f=((id, _)) =>
    Id.Set.mem(ids, id)
  );
};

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
    ~testable=testable_as_shown,
    ~msg="an argument edited",
    ~require_comparison=true,
    exp,
    edited,
  );
};

let tests = (
  "Evaluator.IncrTypes",
  edit_law(
    ~quick=1,
    ~count=400,
    ~require_comparison=true,
    Programs.arb(programs),
    "programs that run",
  )
  @ edit_law(
      ~quick=2,
      ~count=400,
      ~require_comparison=true,
      Programs.arb({
        ...programs,
        shadows: true,
        stuck: true,
      }),
      "with shadowing and stuck parts",
    )
  /* An ascription of a module's type reads the module, and one that is written
     out no longer does. Without the entries, for the same fault. */
  @ edit_law(
      ~check_entries=false,
      ~quick=1,
      ~count=400,
      ~require_comparison=true,
      Programs.arb({
        ...programs,
        module_types: true,
      }),
      "with types of modules",
    )
  /* Mostly ill typed, with all forms */
  @ edit_law(
      ~quick=20,
      ~count=2000,
      ~require_comparison=false,
      QCheck_Util.arb_exp(~minimal_idents=true, 30),
      "any expressions",
    )
  @ [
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
      "An edit moves a typfun that is left out past parentheses",
      `Quick,
      test_typfun_moves,
    ),
    Alcotest.test_case(
      "The samples of a fixpoint when the type around it is edited",
      `Quick,
      test_ascribed_fixpoint,
    ),
    Alcotest.test_case(
      "The reports of a test that a type gives a label",
      `Quick,
      test_labeled_test,
    ),
    Test_Evaluator_Prelude.known_fault(
      "a test that a type gives a label is reported at another id",
      labeled_test_has_its_id,
    ),
    Test_Evaluator_Prelude.known_fault(
      "a probed module that gets a label has a sample too many",
      probed_module_is_labeled,
    ),
    Test_Evaluator_Prelude.known_fault(
      "a probed function that is the body of a let is sampled without its closure",
      sampled_function_has_closure,
    ),
  ],
);
