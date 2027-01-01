/* What the stepper and the results show of a program is the program.

   THE PROPERTIES

   reads_back: what a display shows of a program is read, by every reader, as
   the program without what the display hides, and that prints the same again.

   hides_only_what_is_switched_off: a display hides of a program only what its
   switches say.

   Both hold for the program after elaboration, after any number of steps, and
   for its result; for programs with type errors too.

   ReadBack.reads_back describes what a reader can recover from a text.
   We leave out programs over 1,500 nodes or 20,000 steps of evaluation
   and types cut with `…`. The display switch law uses uncut types. */

open Alcotest;
open Haz3lcore;
open Language;
open ReadBack;

type display = ExpToSegment.Settings.t;

/* PROGRAMS */

/* The grammar gives breadth and most of the type errors, the stepper recursive
   type functions and constructors, the evaluator casts and quotations. Labels
   are from programs where the type supplies them and from partial calls. */
let source = (~quick) => {
  open QCheck.Gen;
  let grammar =
    map(
      QCheck_Util.show_core_exp,
      QCheck_Util.arb_exp_full(~fuel=quick ? 1 : 3, ~size=6, ()).gen,
    );
  /* A type argument survives even when casts are hidden. Programs
     normally pairs these types with editor-only quotation syntax. */
  let derivation =
    map(
      sort =>
        "(typfun t -> fun $x : t -> $x)@<" ++ DrvSort.to_string(sort) ++ ">",
      oneof_list(DrvSort.all),
    );
  /* Typing the printed program dominates the cost. Even a single
     recursive definition can expand to a page with casts. */
  let small = [
    (1, derivation),
    (3, Test_Stepper_TypeNames.program(~compact=quick, ~fuel=quick ? 0 : 2)),
    (1, Test_LabelSoundness.builtin_partial_application),
    (4, grammar),
  ];
  let named =
    map(
      ((raw, _)) => Test_LabelSoundness.without_unknowns(raw),
      Test_LabelSoundness.raw_named_by_type,
    );
  let partial =
    map(
      Test_LabelSoundness.without_unknowns,
      Test_LabelSoundness.raw_partial_application,
    );
  /* Programs draws quotation values throughout a program, including
     inside modules. Most draws are in the language that all readers share. */
  let evaluator = st =>
    Programs.gen(
      {
        ...Programs.running,
        quotations: Programs.percent(20, st),
      },
      st,
    );
  oneof_weighted(
    quick
      ? small
      : small
        @ [
          /* Include types shown in a different scope from their original names. */
          (
            2,
            map(
              Test_Statics_Naming.source_of,
              Test_Statics_Naming.gen_program,
            ),
          ),
          (
            2,
            {
              let* unknown = bool;
              let* meeting = Test_Statics_Naming.gen_meeting(~unknown);
              let+ way = oneof_list(meeting.ways);
              Test_Statics_Naming.source_of_way(meeting, way);
            },
          ),
          /* A type by one name for the module and a value by another. */
          (
            2,
            map(
              Test_ModuleDesign.by_names(~at=1, ~value=2),
              Test_ModuleDesign.gen_second_names,
            ),
          ),
          /* Module items survive elaboration, including nested binders.
             Draw the same members as the signature laws. */
          (
            3,
            map2(
              (members, annotated) => {
                let body = Test_ModuleDesign.module_text([], members);
                annotated
                  ? Printf.sprintf(
                      "module M : %s = %s in M",
                      Test_ModuleDesign.signature_text(members),
                      body,
                    )
                  : body;
              },
              Test_ModuleDesign.gen_members,
              bool,
            ),
          ),
          (2, named),
          (3, evaluator),
          (2, Test_LabelSoundness.program),
          (1, partial),
          (1, Test_LabelSoundness.sums_with_hole),
        ],
  );
};

/* What a program may begin with and none of these draws: the stepper's
   filters, proofs, a table, a fixpoint that the program writes itself, a minus
   before a cast (elaboration puts one there for `-true`), and a definition of
   two functions. */
let beginning =
  QCheck.Gen.(
    oneof_weighted([
      (4, return("")),
      (
        6,
        oneof_list([
          "pause $e in ",
          "hide $v + $v in ",
          "debug $e in ",
          "eval $v in ",
          "pause (fun x -> $e) in ",
          "theorem thm = 1 == 1 in ",
          "theorem thm = forall n -> n == n in ",
          "let deferred = undefined in ",
          "let table = [(a=1, b=\"s\"), (a=2, b=\"t\")] in ",
          "let own = fix self -> fun n -> if n < 1 then 0 else self(n - 1) in ",
          "let below = -true in ",
          "let below = fun n -> -(n +. 1.5) in ",
          "let (f, g) = (fun n -> if n < 1 then 0 else g(n - 1), fun n -> f(n)) in let _ = f(1) in ",
        ]),
      ),
    ])
  );

/* When a running program is shown */
type moment =
  | Elaborated
  | Stepped(int)
  | Finished;

/* The program after [n] steps, the first one offered each time, or
   fewer if there are none left. */
let rec after_steps = (n, exp) =>
  n == 0
    ? exp
    : (
      switch (
        EvaluatorStep.get_status(
          ~settings=CoreSettings.on,
          exp,
          Builtins.env_init,
        )
      ) {
      | AvailableSteps([]) => exp
      | AutoStep(step)
      | AvailableSteps([step, ..._]) =>
        switch (EvaluatorStep.take_step(step)) {
        | Some(exp) => after_steps(n - 1, exp)
        | None => exp
        }
      }
    );

/* What is there to show at a moment, if evaluation comes to an end */
let at = (moment, (info, elab)): option(Exp.t) =>
  switch (moment) {
  | Elaborated => Some(elab)
  | Stepped(n) => Some(after_steps(n, elab))
  | Finished =>
    switch (
      Evaluator.evaluate_and_limit(
        ~step_limit=20_000,
        ~env=Builtins.env_init,
        ~eval_info=StandaloneProgram.eval_info(info),
        elab,
      )
    ) {
    | LimitedCompleted((result, _)) => Some(result)
    | StepLimitExceeded => None
    }
  };

/* Bodies grow with each copy that evaluation makes, and the editor reads in
   the square of the length. */
let is_large = (e: Exp.t): bool => {
  let n = ref(0);
  let _ =
    Grammar.map_exp_annotation(
      ann => {
        incr(n);
        ann;
      },
      e,
    );
  n^ > 1500;
};

/* DISPLAYS: every switch of the settings, on and off */
let display = {
  open QCheck.Gen;
  let+ show_ascriptions = bool
  and+ show_fixpoints = bool
  and+ show_implicit_quantifiers = bool
  and+ show_fn_bodies = bool
  and+ show_case_clauses = bool
  and+ show_stepper_filters = bool
  and+ project_tables = bool
  and+ inline = bool;
  ExpToSegment.Settings.of_core(
    ~inline,
    {
      ...CoreSettings.on,
      show_implicit_quantifiers,
      evaluation: {
        ...CoreSettings.Evaluation.init,
        show_ascriptions,
        show_fixpoints,
        show_fn_bodies,
        show_case_clauses,
        show_stepper_filters,
        project_tables,
      },
    },
  );
};

let show_display = (d: display) =>
  String.concat(
    ~sep=", ",
    List.filter_map(
      [
        ("casts", d.show_ascriptions),
        ("fixpoints", !d.hide_fixpoints),
        ("quantifiers", d.show_implicit_quantifiers),
        ("bodies", Poly.equal(d.fold_fn_bodies, `NoFold)),
        ("clauses", !d.fold_case_clauses),
        ("filters", d.show_filters),
        ("tables", d.project_tables),
        ("one line", d.inline),
      ],
      ~f=((name, on)) =>
      on ? Some(name) : None
    ),
  );

/* THE LAWS */

let shown_law = (~quick, ~count, name, moment, ~aims, holds) => {
  let with_error = QuickAndSlow.aim("with a type error");
  let compared = QuickAndSlow.aim(~minimum=count * 9 / 10, "compared");
  let modules = QuickAndSlow.aim(~minimum=1, "with a module");
  let cases = (~quick) =>
    QCheck.make(
      ~print=
        ((src, display, moment)) =>
          Printf.sprintf(
            "%s\nshown %s, with: %s",
            src,
            switch (moment) {
            | Elaborated => "after elaboration"
            | Stepped(n) => "after " ++ Int.to_string(n) ++ " steps"
            | Finished => "as its result"
            },
            show_display(display),
          ),
      QCheck.Gen.(
        triple(map2((++), beginning, source(~quick)), display, moment)
      ),
    );
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~slow_cases=cases(~quick=false),
    ~aims=[compared, modules, with_error, ...aims],
    name,
    cases(~quick=true),
    ((src, display, moment)) => {
      let written = AtOnce.exp(src);
      let (info, elab) = StandaloneProgram.statics_and_elab(written);
      switch (at(moment, (info, elab))) {
      | Some(program) when !is_large(program) =>
        let well_typed = List.is_empty(Test_Statics_Prelude.errors(info));
        QuickAndSlow.reach(compared);
        if (Programs.has_module(written)) {
          QuickAndSlow.reach(modules);
        };
        if (!well_typed) {
          QuickAndSlow.reach(with_error);
        };
        holds(~well_typed, display, program);
      | Some(_)
      | None => QCheck.assume_fail()
      };
    },
  );
};

let reads_back_law = (~quick, ~count, name, moment) => {
  let by_all = QuickAndSlow.aim(~minimum=count * 3 / 4, "read by all three");
  let regrouped =
    QuickAndSlow.aim(
      ~maximum=count / 20,
      "readings excused for a quotation's grouping",
    );
  let types =
    QuickAndSlow.aim(
      ~maximum=count * 3 / 20,
      "readings excused for an ill-typed type",
    );
  shown_law(
    ~quick,
    ~count,
    name,
    moment,
    ~aims=[by_all, regrouped, types],
    (~well_typed, display, program) =>
    reads_back(
      ~on_read_by_all=() => QuickAndSlow.reach(by_all),
      ~on_regrouped_quotation=() => QuickAndSlow.reach(regrouped),
      ~on_type_as_text=() => QuickAndSlow.reach(types),
      ~well_typed,
      display,
      program,
    )
  );
};

let any_moment =
  QCheck.Gen.(
    oneof([
      return(Elaborated),
      map(n => Stepped(n), int_range(1, 30)),
      return(Finished),
    ])
  );

let laws =
  reads_back_law(
    ~quick=8,
    ~count=200,
    "a displayed elaboration reads back",
    QCheck.Gen.return(Elaborated),
  )
  @ reads_back_law(
      ~quick=4,
      ~count=100,
      "a displayed step reads back",
      QCheck.Gen.(map(n => Stepped(n), int_range(1, 30))),
    )
  @ reads_back_law(
      ~quick=4,
      ~count=100,
      "a displayed result reads back",
      QCheck.Gen.return(Finished),
    )
  @ shown_law(
      ~quick=16,
      ~count=400,
      "a display hides only what is switched off",
      any_moment,
      ~aims=[],
      (~well_typed as _, display, program) =>
      hides_only_what_is_switched_off(display, program)
    );

/* EXAMPLES */

let shown_with =
    (~casts=false, ~fixpoints=false, ~quantifiers=false, ()): display =>
  ExpToSegment.Settings.of_core(
    ~inline=false,
    {
      ...CoreSettings.on,
      show_implicit_quantifiers: quantifiers,
      evaluation: {
        ...CoreSettings.Evaluation.init,
        show_fn_bodies: true,
        show_ascriptions: casts,
        show_fixpoints: fixpoints,
      },
    },
  );

let elaborated = text =>
  snd(StandaloneProgram.statics_and_elab(AtOnce.exp(text)));

let result_of = text =>
  Option.value_exn(
    at(Finished, StandaloneProgram.statics_and_elab(AtOnce.exp(text))),
  );

let module_elaboration =
    (~show_ascriptions=true, ~quantifiers=false, name, src) =>
  test_case(
    name,
    `Quick,
    () => {
      let (info, elab) =
        StandaloneProgram.statics_and_elab(AtOnce.exp(src));
      check(
        int,
        "errors",
        0,
        List.length(Test_Statics_Prelude.errors(info)),
      );
      let display = shown_with(~casts=show_ascriptions, ~quantifiers, ());
      ignore(hides_only_what_is_switched_off(display, elab));
      ignore(reads_back(display, elab));
    },
  );

/* A change of binding can leave exactly the syntax the printer expected.
   Check what the reader's names mean, too. */
let check_result = (~use=Fn.id, src) => {
  let checked = text => {
    let (info, elab) = StandaloneProgram.statics_and_elab(AtOnce.exp(text));
    check(list(string), text, [], ErrorPrint.all(info));
    (info, elab);
  };
  let result = Option.value_exn(at(Finished, checked(src)));
  let display = shown_with(~casts=true, ());
  ignore(reads_back(display, result));
  let text = shown_text(display, result);
  let program = use(text);
  let read = checked(program);
  if (!String.equal(text, program)) {
    let run = source =>
      Option.value_exn(at(Finished, source)) |> shown_text(shown_with());
    check(string, program, run(checked(use(src))), run(read));
  };
};

let client = (what, text) => "module Q = (" ++ text ++ ") in " ++ what;
let examples = [
  test_case("An implicit parameter after a module keyword", `Quick, () =>
    check_result(
      ~use=client("Q.F@<Bool>(true)"),
      "let g = fun (x : a) -> x in { module F = g }",
    )
  ),
  test_case("An unfinished module name in an elaborated binding", `Quick, () =>
    List.iter(
      [
        "{ module ^_^ = x; module y = `y`; module ? = ?; module ? = x; let 6 = undefined; _ }",
        "{ module ? = ? }",
        "{ module ^_^ = 1 }",
        "module ? = ? in 0",
      ],
      ~f=src =>
      ignore(reads_back(~well_typed=false, shown_with(), elaborated(src)))
    )
  ),
  test_case(
    "A recursive signature projects a type with two dots",
    `Quick,
    () => {
      List.iter(["Self.T", "Self.Self.T", "Self.Self.Self.T"], ~f=path =>
        check_result(
          "type R = { module Self : R; type T = ["
          ++ path
          ++ "] } in fun (x : R..T) -> x",
        )
      );
      /* Opening a sibling can put the recursive type in the middle of
         a projection. Exercise that path before normalization. */
      module F = IdTagged.FreshGrammar;
      let receiver =
        F.Typ.rec_(
          F.TPat.var("R"),
          F.Typ.sig_([
            Sig.module_item("Self", F.Typ.var("R")),
            F.Sig.sig_type(F.TPat.var("T"), F.Typ.int()),
          ]),
        );
      let ty = Typ.project(receiver, ["Self", "T"]);
      let e =
        F.Exp.fn(
          F.Pat.asc(F.Pat.var("x"), ty),
          F.Exp.var("x"),
          None,
          None,
        );
      let display = shown_with(~casts=true, ());
      ignore(reads_back(display, e));
      let text = shown_text(display, e);
      check(
        bool,
        text,
        true,
        String.is_substring(text, ~substring="..Self..T"),
      );
      check_result(text);
    },
  ),
  test_case("A displayed result keeps the binder of its signature", `Quick, () =>
    check_result(
      ~use=client("Q@<Bool>(true).z"),
      "let f : a -> { let z : a; type a = Int } = fun (x : a) -> { let z = x; type a = Int } in f",
    )
  ),
  test_case("A hidden outer quantifier protects an inner one", `Quick, () =>
    List.iter(
      ["let g", "module G"],
      ~f=binder => {
        let src =
          "let f : a -> Int = fun x -> "
          ++ binder
          ++ " : poly a -> a -> a = fun y -> y in "
          ++ String.suffix(binder, 1)
          ++ "@<Int>(1) in f@<Bool>(true)";
        let e = elaborated(src);
        let display = shown_with();
        let text = shown_text(display, e);
        check(
          bool,
          text,
          true,
          String.is_substring(text, ~substring="typfun a"),
        );
        ignore(hides_only_what_is_switched_off(display, e));
        ignore(reads_back(display, e));
      },
    )
  ),
  test_case(
    "A member keeps its implicit polymorphism behind a type", `Quick, () =>
    List.iter(
      ["let f", "module F"],
      ~f=member => {
        let name = String.suffix(member, 1);
        check_result(
          ~use=client("Q." ++ name ++ "@<Bool>(true)"),
          "let g = fun (x : a) -> x in { type a = Int; " ++ member ++ " = g }",
        );
      },
    )
  ),
  test_case("A function in a probed module keeps its environment", `Quick, () =>
    List.iter(
      [
        "{ let y = 9; let f = fun (n : Int) -> n + y }",
        "let y = 9 in let g = fun (n : Int) -> n + y in { let y = 1; let f = g }",
      ],
      ~f=source => {
        let sample =
          Test_DHExp.eval_probe_sample("^^probe(" ++ source ++ ")");
        let text = ProbeText.format_value(~max_length=500, sample.value);
        ignore(reads_back(shown_with(), sample.value));
        let program =
          Test_MenhirFuzz.make_term_parse(client("Q.f(1)", text))
          |> Option.value_exn;
        let answer =
          StandaloneProgram.statics_and_elab(program)
          |> at(Finished)
          |> Option.value_exn;
        check(string, text, "10", shown_text(shown_with(), answer));
      },
    )
  ),
  test_case("A constructor behind a module or a different sum", `Quick, () =>
    List.iter(
      [
        "let f = fun (x : Int) -> None in { module None = { let x = 1 }; let g = f }",
        "let f = fun (x : Int) -> Some(x) in { module Some = 1; let g = f }",
        "let f = fun (x : Int) -> Some@<Int>(x) in { module Some = 1; let g = f }",
        "type S = + M in let f = fun (x : Int) -> M in { module M = 1; let g = f }",
        "let f = fun (x : Int) -> Some(x) in { type S = + Some(Bool); let g = f }",
      ],
      ~f=source =>
      check_result(~use=client("Q.g(5)"), source)
    )
  ),
  test_case(
    "A constructor behind a module in recursive and parameterized sums",
    `Slow,
    () =>
    List.iter(
      [
        "type R = + M + N(R) in let f = fun (x:Int) -> M in { module M=1; let g=f }",
        "type S(a) = + None + Some([a]) in let f = fun (x:Int) -> Some@<Int>([x]) in {let g=f}",
        "type S(a,b) = + M + N(a,b,S(a,b)) in let f = fun (x:Int) -> N@<Int,Bool>(x,true,M@<Int,Bool>) in { module N=1; let g=f }",
        "type S(a) = + M + N(a) in let f = fun (x:Int) -> N@<Int>(x) in { module N=1; let g=f }",
        "type S(a) = + M + N(a,S(a)) in let f = fun (x:Int) -> N@<Int>(x,M@<Int>) in { module N=1; let g=f }",
      ],
      ~f=source =>
      check_result(~use=client("Q.g(5)"), source)
    )
  ),
  test_case(
    "A result remembers which sum supplied a constructor",
    `Quick,
    () => {
      check_result(
        ~use=client("let v : + None = Q.x in v"),
        "type S = + None in {let x=None}",
      );
      check_result(
        ~use=client("let v : + Some(Bool) + Other = Q.x in v"),
        "type S = + Some(Bool) + Other in {let x=Some(true)}",
      );
      check_result(
        ~use=client("Q.x"),
        "type S(a) = + M + N(a,S(a)) in { let x=N(1,M) }",
      );
    },
  ),
  test_case(
    "A module's fixpoint and parameter read as binders",
    `Quick,
    () => {
      check_result(
        ~use=client("Q(3)"),
        "module F = fun (n : Int) -> if n <= 0 then 0 else F(n - 1) in F",
      );
      check_result(
        ~use=client("Q({type T=Int; let x=3})"),
        "module F(X : {type T = Int; let x : T}) = X.x in F",
      );
      check_result(
        ~use=client("Q(3)"),
        "module F = fun (f : Int) -> if f <= 0 then 0 else F(f - 1) in F",
      );
    },
  ),
  test_case(
    "A quantifier that nobody wrote is left out of a module name's definition, as of a let's",
    `Quick,
    () => {
      /* Without its parameter's type a function needs no quantifier. */
      let display = shown_with(~casts=true, ());
      let shown = source => {
        let text = shown_text(display, result_of(source));
        check(
          bool,
          "has no typfun: " ++ text,
          false,
          String.is_substring(text, ~substring="typfun"),
        );
        text;
      };
      List.iter(
        [
          "{ let id = fun (x : a) -> x }",
          "{ let id = fun (x : a) -> x; let y = 1 }",
          "fun (y : Int) -> (let id = fun (x : a) -> x in id)",
        ],
        ~f=source => {
          let as_module = source =>
            String.substr_replace_all(
              source,
              ~pattern="let id",
              ~with_="module Id",
            )
            |> String.substr_replace_all(~pattern="id", ~with_="Id");
          check(
            string,
            source,
            as_module(shown(source)),
            shown(as_module(source)),
          );
        },
      );
      check_result(
        ~use=client("Q.M@<Int>(3)"),
        "{ module M = fun (x : a) -> x }",
      );
    },
  ),
  test_case(
    "A pending item keeps its label, including a module name",
    `Quick,
    () => {
      let display = shown_with(~casts=true, ());
      List.iter(
        ["x", "M"],
        ~f=x => {
          let open_name = Exp.fresh(Var(x));
          let item = (Token.is_ctr(x) ? "module " : "let ") ++ x ++ " = 1";
          let source =
            AtOnce.exp(
              "{ " ++ item ++ "; let own = " ++ x ++ "; let outer = saved }",
            );
          let source = ReadBack.module_bindings(source);
          /* A raw capitalized occurrence is still a Constructor. Here it
             was resolved to the module of that name before substitution. */
          let source =
            Exp.map_term(
              ~f_exp=
                (go, e) =>
                  switch (e.term) {
                  | Constructor(y, None) when String.equal(y, x) => {
                      ...e,
                      term: Var(x),
                    }
                  | _ => go(e)
                  },
              source,
            );
          let pending =
            Substitution.in_exp(
              Environment.of_list([("saved", open_name)]),
              source,
            );
          let printed = shown_text(display, pending);
          ignore(reads_back(display, pending));
          let bind = Token.is_ctr(x) ? "module " : "let ";
          let test =
            bind
            ++ x
            ++ " = 2 in "
            ++ client("(Q." ++ x ++ ", Q.own, Q.outer)", printed);
          check(
            string,
            printed,
            "(1, 1, 2)",
            shown_text(shown_with(), result_of(test)),
          );
        },
      );
    },
  ),
  test_case("A member can hide a float's builtin name", `Quick, () =>
    List.iter(["infinity", "neg_infinity", "nan"], ~f=name =>
      check_result(
        ~use=client("(Q." ++ name ++ ", string_of_float(Q.y))"),
        "let f = " ++ name ++ " in { let " ++ name ++ " = 1; let y = f }",
      )
    )
  ),
  test_case("A member and an outer builtin each keep their uses", `Quick, () =>
    check_result(
      ~use=client("(Q.string_of_int + 1, Q.g(5))"),
      "let f = fun (x : Int) -> string_of_int(x) in { let string_of_int = 1; let g = f }",
    )
  ),
  test_case(
    "A member's own function may be in a labeled singleton", `Quick, () =>
    check_result(
      ~use=client("Q.string_length.a(\"abc\")"),
      "let f = fun (s : String) -> string_length(s) in { let string_length = (a=f) }",
    )
  ),
  test_case("A member keeps its name next to an outer binder", `Quick, () =>
    List.iter(
      [
        "fun (m : rec T -> F(T)) -> m.x.x",
        "fun (m : {type T; module N : F(T); let h:T -> Int}) -> m.h(m.N.x)",
        "fun (m : poly T -> F(T)) -> m@<Int>.x + 1",
        "fun (m : {type G = abs T -> F(T); let x : G(Int)}) -> m.x.x + 1",
      ],
      ~f=body =>
      check_result(
        "type F = abs a -> { type T = Bool; let x : a } in " ++ body,
      )
    )
  ),
  test_case(
    "An outer module and its namesake both keep their names", `Quick, () =>
    List.iter(
      [
        ("module M : {type T}", "M.T"),
        ...QuickAndSlow.in_full_run([
             ("module M : {type T = Int}", "M.T"),
             ("module M : Int -> {type T}", "M(0).T"),
             ("module M : poly a -> Int -> {type T}", "M@<Bool>(0).T"),
           ]),
      ],
      ~f=((member, t)) =>
      check_result(
        "type F=abs a->{module M:{type T=Bool}; let x:a} in fun (m:{"
        ++ member
        ++ ";module N:F("
        ++ t
        ++ ");let check:"
        ++ t
        ++ "->Int})->m.check(m.N.x)",
      )
    )
  ),
  test_case("A type cannot rename a module in a path", `Quick, () =>
    List.iter(
      [
        "fun (x : { module M : { type T = Int }; module N : { type M = Bool; let v : M.T; let w : M } }) -> x",
        "fun (x : { module F : poly a -> Int -> { type T = a }; module N : { type F = Bool; let v : F@<F>(1).T; let w : F } }) -> x",
        "fun (x : { module M : { type T = Int }; let f : {type T = Int} -> {type T = Int}; module N : { type M = Bool; let v : f(M).T; let w : M } }) -> x",
      ],
      ~f=src =>
      check_result(src)
    )
  ),
  test_case(
    "A misplaced type parameter still has its head and parameters", `Quick, () =>
    List.iter(
      [
        "{ let ?_? @< A((o^o)), ? > = undefined }",
        "let _@<a> = 1 in 2",
        "case 9 | ? @< A((^o^)) > => 1 end",
        "fun f@<a> -> 1",
      ],
      ~f=src =>
      List.iter([elaborated(src), result_of(src)], ~f=program =>
        ignore(reads_back(~well_typed=false, shown_with(), program))
      )
    )
  ),
  test_case("Hole spellings in module and signature items", `Quick, () =>
    List.iter(
      [
        "{??}",
        "{?a}",
        "module M:{??}={?a} in M",
        "{ ?; let x:?a=??; type S={??}; ?a }",
        "{ let x=1; type S={?a} }",
        "{ type S(a)={??}; type T(a)={?} }",
        "{ let x = ?a |> ?? }",
      ],
      ~f=src => {
        let typed = Option.value_exn(Test_MenhirFuzz.make_term_parse(src));
        let checked = StandaloneProgram.statics_and_elab(typed);
        let e = snd(checked);
        let result = Option.value_exn(at(Finished, checked));
        List.iter(
          [false, true],
          ~f=casts => {
            let display = shown_with(~casts, ());
            ignore(reads_back(display, e));
            ignore(reads_back(display, result));
          },
        );
      },
    )
  ),
  test_case(
    "An expression item stays an expression after elaboration",
    `Quick,
    () => {
      let display = shown_with(~casts=true, ());
      List.iter(
        ["{$_$}", "{_}", "{module ? = undefined; $_$; let x = ?}"], ~f=src =>
        ignore(reads_back(~well_typed=false, display, elaborated(src)))
      );
      check(
        string,
        "hole in an expression",
        "{(?)}",
        shown_text(display, elaborated("{_}")),
      );
      check(
        string,
        "hole for a member",
        "{?}",
        shown_text(display, elaborated("{?}")),
      );
    },
  ),
  module_elaboration("a whole signature item hole", "{}:{?}"),
  module_elaboration(
    "a signature hole beside a member",
    "let m:{let x:Int;?}={let x=1} in m",
  ),
  module_elaboration(
    "a cast on an unannotated submodule",
    "module M : { module X } = { module X = {let y=1} } in M",
  ),
  test_case(
    "A module part way through evaluation and its result",
    `Quick,
    () => {
      let src = "{ let x = 1; module Y = { module z = x; type T = Int }; let y = Y.z }";
      let display = shown_with(~casts=true, ());
      List.iter([src, "module M={let x=1} in M.x"], ~f=src =>
        ignore(reads_back(display, after_steps(1, elaborated(src))))
      );
      ignore(reads_back(display, result_of(src)));
    },
  ),
  module_elaboration(
    "An alias for a hidden quantifier in a type argument",
    "let f : b -> b = type X = b in let z : Option(X) = None in fun x -> x in f",
  ),
  module_elaboration(
    "Module binders inside a module",
    "{ let x0 = { module y0 = 1 }; let x1 = { type U = Bool }; module X2 = { module Y0 = true } }",
  ),
  module_elaboration(
    ~show_ascriptions=false,
    "Hiding casts keeps the type of a signature member",
    "{ type T = { let y : Int } }",
  ),
  module_elaboration(
    ~quantifiers=true,
    "A single inferred type argument keeps the parentheses of a labeled tuple",
    "type O(t) = + Got(t) in let x : O((a=Int)) = Got(1) in x",
  ),
  module_elaboration(
    "A constructor applied at a named type",
    "let x : Option(Option(Int)) = Some(Some(1)) in x",
  ),
  test_case(
    "A constructor as an argument with a named result",
    `Quick,
    () => {
      let e = elaborated("option_bind(None, Some)");
      List.iter(
        [true, false],
        ~f=quantifiers => {
          let display = shown_with(~casts=true, ~quantifiers, ());
          ignore(hides_only_what_is_switched_off(display, e));
          ignore(reads_back(display, e));
        },
      );
    },
  ),
  module_elaboration(
    "A module with only a type",
    "module M : { type U = Int } = { type U = Int } in M",
  ),
  module_elaboration(
    "A member hidden inside a nested signature",
    "module M : { type U = Bool; let x : { let y : U; type U = Int } } = { type U = Bool; let x = { let y = true; type U = Int } } in M",
  ),
  module_elaboration(
    "A signature referring to a sibling",
    "module M : { type T = Int; let x : T } = { type T = Int; let x = 1 } in M",
  ),
  test_case("A hidden cast also reserves its type names", `Quick, () =>
    ignore(
      reads_back(
        shown_with(),
        elaborated(
          "let f : poly t0 -> poly t1 -> t0 -> t1 -> t1 = typfun t1 -> fun x -> fun y -> y in f",
        ),
      ),
    )
  ),
  /* `x` is a variable in the definition and a type that nothing declares in the
     body. */
  test_case("A function's unknown argument type is shown", `Quick, () =>
    ignore(
      reads_back(
        ~well_typed=false,
        shown_with(~casts=true, ()),
        elaborated("let f = fun x -> x in 1:x"),
      ),
    )
  ),
  test_case("A type's hole is shown with no space after it", `Quick, () =>
    ignore(
      reads_back(
        shown_with(~casts=true, ()),
        elaborated(
          "fun x -> if x then (if false then Some(true) else None) else x",
        ),
      ),
    )
  ),
  test_case(
    "Hiding consecutive casts keeps the written pattern",
    `Quick,
    () => {
      let ty = Typ.fresh(Atom(Int));
      let cast = p => StaticsBase.ascribe_pat(Ctx.empty, p, ty);
      let written = Pat.fresh(Asc(Pat.fresh(Var("x")), ty));
      let stripped =
        StaticsBase.without_inserted_casts(cast(cast(written)));
      check(
        bool,
        "only the written ascription remains",
        true,
        Pat.equal(written, stripped),
      );
    },
  ),
  test_case(
    "A printed hole separates the delimiters around it",
    `Quick,
    () => {
      let display = shown_with(~casts=true, ());
      let shown = (what, source, expected) => {
        let program = result_of(source);
        check(string, what, expected, shown_text(display, program));
        ignore(reads_back(~well_typed=false, display, program));
      };
      shown("a single item", "{ ? }", "{?}");
      shown(
        "a type item with a missing name",
        "{ type ? = (Float) }",
        "{type ? = Float}",
      );
      ignore(
        reads_back(~well_typed=false, display, result_of("[] @ (x <=. q)")),
      );
    },
  ),
  /* The type belongs to the declaration even with casts hidden. */
  test_case(
    "A signature keeps its field type when casts are hidden", `Quick, () =>
    ignore(
      reads_back(
        shown_with(),
        AtOnce.exp("(typfun t -> 1)@<{ let a : Int }>"),
      ),
    )
  ),
  test_case(
    "A recursive member hides its own fixpoint",
    `Quick,
    () => {
      let e =
        elaborated("{let f = fun n:Int -> if n < 1 then 0 else f(n - 1)}");
      List.iter([false, true], ~f=fixpoints =>
        ignore(
          hides_only_what_is_switched_off(shown_with(~fixpoints, ()), e),
        )
      );
    },
  ),
  module_elaboration(
    ~show_ascriptions=false,
    "A partially ascribed tuple hides the same fixpoint on both prints",
    "let (f, g : Int -> Int) = (fun n -> if n <= 0 then 0 else g(n-1), fun n -> f(n)) in f",
  ),
  /* A step puts the definition into the body, and its binder there differs
     from the fixpoint's in what no print shows. */
  test_case(
    "A definition of two functions hides its fixpoint in a result", `Quick, () =>
    check(
      string,
      "without `fix`",
      "fun n ->\n  if n < 1\n  then 0\n  else (\n    let (f, g) = (fun n -> if n < 1 then 0 else g(n - 1), fun n -> f(n)) in\n    g\n  )(n - 1)",
      shown_text(
        shown_with(),
        result_of(
          "let (f, g) = (fun n -> if n < 1 then 0 else g(n - 1), fun n -> f(n)) in f",
        ),
      ),
    )
  ),
  test_case("A projection from a number keeps its dot apart", `Quick, () =>
    ignore(reads_back(~well_typed=false, shown_with(), AtOnce.exp("(1).b")))
  ),
  test_case(
    "A label named `end` stays quoted inside a test or case", `Quick, () =>
    List.iter(
      [
        "test (`end`=true).`end` end",
        "case 1 | _ => (`end`=true) end",
        "case (`end`=1) | (`end`=x) => x end",
      ],
      ~f=source =>
      List.iter(
        [true, false],
        ~f=inline => {
          let display = {
            ...shown_with(),
            inline,
          };
          ignore(reads_back(display, AtOnce.exp(source)));
          ignore(reads_back(display, elaborated(source)));
        },
      )
    )
  ),
  /* TODO: ExpToSegment.parenthesize does not go into derivation terms. It
     needs a case for each of their forms, with the precedences of Form.re. */
  test_case(
    "Known to fail: a quotation put in another loses its grouping", `Quick, () =>
    check(
      string,
      "shown without the parentheses of (6 + 4) * 2",
      "of_alfa_exp 6 + 4 * 2 end",
      shown_text(
        shown_with(),
        result_of("let $a = of_alfa_exp 6 + 4 end in of_alfa_exp $a * 2 end"),
      ),
    )
  ),
  test_case(
    "Only its grouping is excused in a quotation, not what a `!` takes",
    `Quick,
    () => {
      let is_excused = (shown, read) =>
        Printed.equal.exp(
          ReadBack.quotations_as_text(shown),
          ReadBack.quotations_as_text(AtOnce.exp(read)),
        );
      check(
        bool,
        "another grouping",
        true,
        is_excused(
          result_of(
            "let $a = of_alfa_exp 6 + 4 end in of_alfa_exp $a * 2 end",
          ),
          "of_alfa_exp 6 + 4 * 2 end",
        ),
      );
      check(
        bool,
        "a `!` that takes less",
        false,
        is_excused(
          AtOnce.exp("of_prop A /\\ B ==> Falsity end"),
          "of_prop !A /\\ B end",
        ),
      );
    },
  ),
  test_case(
    "A folded () and a string containing ^^fold(()) are read by all readers",
    `Quick,
    () => {
      check(
        option(bool),
        "^^fold(()) typed key by key reads as a fold",
        Some(true),
        Test_MenhirFuzz.make_term_parse("^^fold(())")
        |> Option.map(~f=(e: Exp.t) =>
             switch (e.term) {
             | Projector(_) => true
             /* Whatever else is read is no fold. */
             | _ => false
             }
           ),
      );
      let display = shown_with();
      let with_fold = {
        ...display,
        fold_case_clauses: true,
      };
      List.iter(
        [(display, "\"^^fold(())\""), (with_fold, "case 1 | _ => () end")],
        ~f=((d, source)) => {
          let all_read = ref(false);
          ignore(
            reads_back(
              ~on_read_by_all=() => all_read := true,
              d,
              AtOnce.exp(source),
            ),
          );
          check(bool, "all three readers read " ++ source, true, all_read^);
        },
      );
      ignore(
        reads_back(
          display,
          AtOnce.exp("(\"^^fold(())\", of_prop Truth end)"),
        ),
      );
      ignore(
        reads_back(
          with_fold,
          AtOnce.exp("(of_prop Truth end, case 1 | _ => () end)"),
        ),
      );
    },
  ),
  test_case(
    "Float infinity in a pattern or under shadowing stays a literal",
    `Quick,
    () =>
    List.iter(
      [
        "case 0. | 1e309 => 1 | _ => 2 end",
        "case 0. | -1e309 => 1 | _ => 2 end",
        "let infinity = 0. in 1e309",
        "(\"^^fold(())\", of_prop Truth end, case 0. | 1e309 => 1 | _ => 2 end)",
      ],
      ~f=source =>
      List.iter(
        [true, false],
        ~f=inline => {
          let display = {
            ...shown_with(),
            inline,
          };
          ignore(reads_back(display, AtOnce.exp(source)));
          ignore(reads_back(display, elaborated(source)));
        },
      )
    )
  ),
];

let tests = [("Shown programs read back", examples @ laws)];
