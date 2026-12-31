open Alcotest;
open Language;
open Test_Evaluator_Prelude;

/* run_act(m) in these programs is the livelit runner's run (as_runner) */
let parse_exp = (s: string): Exp.t =>
  as_runner(Test_Evaluator_Prelude.parse_exp(s));
let parse_and_evaluate = (s: string) => evaluate(elaborate(parse_exp(s)));

/* An action that stops at a hole, and the program evaluated again with the hole
   filled, as the editor evaluates on each edit and a host calls a function again: the store, and the answer, are the
   complete program's. */

/* an array held by a handle, as a host's is handed to the interpreter */
let floats = (xs: list(float)): (int, Exp.t) =>
  BuiltinsAct.adopt(BuiltinsAct.F32, Array.of_list(xs));

let contents = (h: int): string =>
  switch (Stdlib.Hashtbl.find_opt(BuiltinsAct.arrays, h)) {
  | Some((_, xs)) =>
    "["
    ++ String.concat(
         ~sep=",",
         List.map(Array.to_list(xs), ~f=x => Printf.sprintf("%g", x)),
       )
    ++ "]"
  | None => "(no array)"
  };

let rec peel = (e: Exp.t): Exp.t =>
  switch (e.term) {
  | Parens(e)
  | Asc(e, _) => peel(e)
  | _ => e
  };

/* an answer, short: a number, or that a run stopped */
let answer = (r: Exp.t): string =>
  switch (peel(r).term) {
  | Atom(Float(x)) => Printf.sprintf("%g", x)
  | _
      when
        String.is_substring(Exp.show(r), ~substring=BuiltinsAct.run_js_name) => "stopped"
  | _ => Exp.show(r)
  };

/* an object's fields, as the interpreter's table holds them */
let obj_fields = (o: Exp.t): string =>
  switch (peel(o).term) {
  | Constructor(name, _) when String.is_prefix(name, ~prefix="%obj:") =>
    switch (Int.of_string_opt(String.drop_prefix(name, 5))) {
    | Some(h) =>
      switch (Stdlib.Hashtbl.find_opt(BuiltinsAct.objects, h)) {
      | Some(fs) =>
        String.concat(
          ~sep=",",
          List.map(Array.to_list(fs), ~f=((l, v)) =>
            l ++ "=" ++ answer(v)
          ),
        )
      | None => "(no object)"
      }
    | None => "(not a handle)"
    }
  | _ => "(not an object: " ++ Exp.show(o) ++ ")"
  };

/* the function the text is, applied to an argument, as a host's call applies one */
let apply = (text: string, arg: Exp.t): Exp.t => {
  let f = evaluate(elaborate(parse_exp(text)));
  evaluate(Exp.fresh(Ap(Operators.Forward, f, arg)));
};

/* a[0] incremented, then the rest of the action */
let inc_then = (rest: string): string =>
  "fun a -> run_act(bind(get(cell(a, 0)), fun x -> bind(set(cell(a, 0), x +. 1.), fun _ -> "
  ++ rest
  ++ ")))";
let complete =
  inc_then("bind(set(cell(a, 1), 5.), fun _ -> get(cell(a, 0)))");

/* run with a hole, then filled, on the same array: each answer, and the array after each */
let holey_then_filled = (holey: string): string => {
  let (h, a) = floats([0., 0.]);
  let r1 = apply(holey, a);
  let s1 = contents(h);
  let r2 = apply(complete, a);
  Printf.sprintf(
    "holey: %s, %s; filled: %s, %s",
    answer(r1),
    s1,
    answer(r2),
    contents(h),
  );
};

let stopped_test = (name: string, holey: string) =>
  test_case(
    "a run stopped at "
    ++ name
    ++ " leaves the store as it was; filled, the complete program's answer",
    `Quick,
    () => {
      let (h, a) = floats([0., 0.]);
      let r = apply(complete, a);
      check(
        string,
        "the complete program, on [0,0]",
        "1, [1,5]",
        answer(r) ++ ", " ++ contents(h),
      );
      check(
        string,
        "the holey program, then the filled one, on one array",
        "holey: stopped, [0,0]; filled: 1, [1,5]",
        holey_then_filled(holey),
      );
    },
  );

/* every hole filled with x, ids kept, as an edit in the editor keeps them (Test_Evaluator_Incremental.replace_int_lit) */
let fill_holes = (x: float, exp: Exp.t): Exp.t => {
  let f_exp = (continue, e: Exp.t): Exp.t =>
    switch (e.term) {
    | EmptyHole =>
      let term: Exp.term = Atom(Float(x));
      {
        ...e,
        term,
      };
    | _ => continue(e)
    };
  TermBase.Exp.map_term(~f_exp, exp);
};

/* the incremental evaluator: the program with the hole, then with it filled, given the first run's cache. Before
   a fix, the filled program answered 2, the holey run's own answer: what had not changed was reused from the
   first run, the array's handle, the first action (not run again) and the final read */
let test_incremental = () => {
  let src = "let a = floats32(2) in let u = run_act(bind(get(cell(a, 0)), fun x -> set(cell(a, 0), x +. 1.))) in let r = run_act(bind(get(cell(a, 0)), fun x -> bind(set(cell(a, 0), x +. 1.), fun _ -> set(cell(a, 1), ?)))) in peek(a, 0) +. peek(a, 1)";
  let holey = parse_exp(src);
  let filled = fill_holes(5., holey);
  check(
    bool,
    "the fill changed the program",
    false,
    Exp.fast_equal(holey, filled),
  );
  let (r1, _, incr1) = Test_Evaluator_Incremental.eval_incr(holey);
  let (r2, _, _) = Test_Evaluator_Incremental.eval_incr(~prev=incr1, filled);
  let (r3, _, _) = Test_Evaluator_Incremental.eval_incr(filled);
  check(
    string,
    "holey (read in the same run, before the hole), then filled with the holey run's cache, then filled from scratch",
    "holey: 2; filled after it: 7; filled alone: 7",
    Printf.sprintf(
      "holey: %s; filled after it: %s; filled alone: %s",
      answer(r1),
      answer(r2),
      answer(r3),
    ),
  );
};

/* (#2873 review, bug 2) an object under the incremental evaluator: the program edited (5 to 7, ids kept), given the
   first run's cache, answers as it does from scratch. Before the fix, obj's result was cached, so the edited program
   read the first run's object (x = 6) and answered 13 */
let check_incremental_obj = src => {
  let first = parse_exp(src);
  let edited =
    Test_Evaluator_Incremental.replace_int_lit(~from=5, ~to_=7, first);
  let (r1, _, incr1) = Test_Evaluator_Incremental.eval_incr(first);
  let (r2, _, _) = Test_Evaluator_Incremental.eval_incr(~prev=incr1, edited);
  let (r3, _, _) = Test_Evaluator_Incremental.eval_incr(edited);
  check(dhexp_typ, "first run", parse_and_evaluate("6"), r1);
  check(dhexp_typ, "edited, with the cache", parse_and_evaluate("8"), r2);
  check(dhexp_typ, "edited, from scratch", parse_and_evaluate("8"), r3);
};

let test_incremental_obj = () => {
  check_incremental_obj(
    {|let o = obj((x = 1)) in run_act(bind(get(field(o, "x")), fun v -> bind(set(field(o, "x"), v + 5), fun _ -> get(field(o, "x")))))|},
  );
  check_incremental_obj(
    {|let o = obj((x = 1, y = 0)) in run_act(bind(fields(o), fun r -> bind(set(field(o, "x"), r.x + 5), fun _ -> bind(fields(o), fun t -> pure(t.x)))))|},
  );
};

/* (#2873 review, bug 3) the stepper's listing of the next steps writes nothing: get_status on run_act(set(a[0], 5.))
   leaves a as it was. Before the fix, it left a at [5] with no step taken */
let test_stepper_status = () => {
  let (h, a) = floats([0.]);
  let m = apply("fun a -> set(cell(a, 0), 5.)", a);
  let run =
    Exp.fresh(
      Ap(
        Operators.Forward,
        Exp.fresh(BuiltinFun(BuiltinsAct.run_js_name)),
        m,
      ),
    );
  let _ =
    EvaluatorStep.get_status(
      ~settings=CoreSettings.on,
      run,
      Builtins.env_init,
    );
  check(string, "the array after get_status", "[0]", contents(h));
};

/* (#2873 follow-up review, F2) refreshing a step the stepper kept writes
   nothing either: refresh_step lists the steps as get_status does. Before
   the fix, it left a at [5] with no step taken */
let test_stepper_refresh = () => {
  let (h, a) = floats([0.]);
  let m = apply("fun a -> set(cell(a, 0), 5.)", a);
  let run =
    Exp.fresh(
      Ap(
        Operators.Forward,
        Exp.fresh(BuiltinFun(BuiltinsAct.run_js_name)),
        m,
      ),
    );
  let step =
    switch (
      EvaluatorStep.get_status(
        ~settings=CoreSettings.on,
        run,
        Builtins.env_init,
      )
    ) {
    | EvaluatorStep.AutoStep(step)
    | EvaluatorStep.AvailableSteps([step, ..._]) => step
    | AvailableSteps([]) => fail("no step to refresh")
    };
  let _ =
    EvaluatorStep.refresh_step(
      ~settings=CoreSettings.on,
      run,
      Builtins.env_init,
      EvaluatorStep.persist(step),
    );
  check(string, "the array after refresh_step", "[0]", contents(h));
};

/* (#2873 follow-up review, F8) an evaluation cut off at its step limit
   leaves the store as it was: a[0] is written, then the program runs past its
   limit, and evaluate_counting_work_limited, which answers None, leaves a at
   [0]. Before the fix, it left a at [5] */
let test_limited_cut_off = () => {
  let (h, a) = floats([0.]);
  let f =
    evaluate(
      elaborate(
        parse_exp(
          "fun a -> let _ = run_act(set(cell(a, 0), 5.)) in let loop = fun n -> if n == 0 then 0 else loop(n - 1) in loop(100000)",
        ),
      ),
    );
  let run = Exp.fresh(Ap(Operators.Forward, f, a));
  let answer =
    Evaluator.evaluate_counting_work_limited(
      ~step_limit=500,
      ~env=Builtins.env_init,
      run,
    );
  check(bool, "cut off at the limit", true, Option.is_none(answer));
  check(string, "the array after the cut-off run", "[0]", contents(h));
};

let tests = (
  "Evaluator: an action with a hole",
  [
    test_case(
      "stepper handles belong to one cached expression",
      `Quick,
      () => {
        let root = parse_exp("1");
        let other = parse_exp("1");
        let (_, host) = floats([4.]);
        let read = a => answer(apply("fun a -> peek(a, 0)", a));
        let a =
          BuiltinsAct.with_stepper_store(root, () => snd(floats([7.])));
        BuiltinsAct.with_stepper_store(
          root,
          () => {
            check(string, "next click", "7", read(a));
            BuiltinsAct.with_stepper_store(other, () =>
              check(
                bool,
                "new elaboration",
                false,
                String.equal(read(a), "7"),
              )
            );
            check(string, "resume first stepper", "7", read(a));
          },
        );
        check(string, "host intact", "4", read(host));
      },
    ),
    test_case(
      "step previews release only their own array and object handles",
      `Quick,
      () => {
        let (h, _) = floats([4.]);
        let sizes = () => (
          Stdlib.Hashtbl.length(BuiltinsAct.arrays),
          Stdlib.Hashtbl.length(BuiltinsAct.objects),
        );
        let before = sizes();
        BuiltinsAct.dry_run(() => {
          ignore(parse_and_evaluate("ints32(2)"));
          ignore(parse_and_evaluate("obj((x = 0, y = 1))"));
          let (a, b) = before;
          check(pair(int, int), "allocated", (a + 1, b + 1), sizes());
        });
        check(pair(int, int), "after preview", before, sizes());
        check(string, "existing handle", "[4]", contents(h));
      },
    ),
    stopped_test(
      "a hole in a value written",
      inc_then("bind(set(cell(a, 1), ?), fun _ -> get(cell(a, 0)))"),
    ),
    stopped_test(
      "a hole for an index",
      inc_then("bind(set(cell(a, ?), 5.), fun _ -> get(cell(a, 0)))"),
    ),
    stopped_test("a hole for the rest of the action", inc_then("?")),
    /* a field written before the hole is put back, as an array's element is (the hole is the rest of
       the action: a field holds any value, so a hole written into one is stored, and the run goes on) */
    test_case(
      "a run stopped at a hole leaves an object's fields as they were",
      `Quick,
      () => {
        let o = evaluate(elaborate(parse_exp("obj((x = 0., y = 0.))")));
        let r =
          apply(
            "fun o -> run_act(bind(set(field(o, \"x\"), 1.), fun _ -> ?))",
            o,
          );
        check(
          string,
          "stopped, the fields as they were",
          "stopped; x=0,y=0",
          answer(r) ++ "; " ++ obj_fields(o),
        );
      },
    ),
    test_case(
      "incremental: the program filled, after it ran with the hole, answers as the complete program",
      `Quick,
      test_incremental,
    ),
    test_case(
      "incremental: an object, the program edited, answers as from scratch",
      `Quick,
      test_incremental_obj,
    ),
    test_case(
      "the stepper's listing of the next steps writes nothing",
      `Quick,
      test_stepper_status,
    ),
    test_case(
      "an evaluation cut off at its step limit writes nothing",
      `Quick,
      test_limited_cut_off,
    ),
    test_case(
      "the stepper's refresh of a kept step writes nothing",
      `Quick,
      test_stepper_refresh,
    ),
  ],
);
