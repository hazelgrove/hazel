open Alcotest;
open Language;
open Test_Evaluator_Prelude;

let step_status = exp =>
  EvaluatorStep.get_status(~settings=CoreSettings.on, exp, Environment.empty);

let rec steps_until_available = (~limit, exp) =>
  if (limit <= 0) {
    Alcotest.fail("expected available steps before step limit");
  } else {
    switch (step_status(exp)) {
    | AutoStep(step) =>
      switch (EvaluatorStep.take_step(step)) {
      | None => Alcotest.fail("expected auto step")
      | Some(exp') => steps_until_available(~limit=limit - 1, exp')
      }
    | AvailableSteps(steps) => steps
    };
  };

let rec count_available_steps = (~env=Environment.empty, ~limit, exp, count) => {
  let take = (step, count) => {
    if (limit <= 0) {
      Alcotest.fail("step count exceeded limit");
    };
    switch (EvaluatorStep.take_step(step)) {
    | None => Alcotest.fail("could not take a counted step")
    | Some(next) =>
      count_available_steps(~env, ~limit=limit - 1, next, count)
    };
  };
  switch (EvaluatorStep.get_status(~settings=CoreSettings.on, exp, env)) {
  | AutoStep(step) => take(step, count)
  | AvailableSteps([]) => count
  | AvailableSteps([step, ..._]) => take(step, count + 1)
  };
};

let step_redex = (expression, step) =>
  switch (Exp.find_by_id(EvaluatorStep.get_step_id(step), expression)) {
  | Some(redex) => redex
  | None =>
    Alcotest.fail("offered step has no matching expression in the program")
  };

/* Record the actual user-visible redexes, including unexpected step kinds. */
let visible_trace = (~limit, initial) => {
  let rec run = (remaining, exp, visible) =>
    if (remaining <= 0) {
      Alcotest.fail("filtered trace did not finish within the step limit");
    } else {
      let take = (step, visible) =>
        switch (EvaluatorStep.take_step(step)) {
        | None => Alcotest.fail("offered step could not be taken")
        | Some(next) => run(remaining - 1, next, visible)
        };
      switch (step_status(exp)) {
      | AutoStep(step) => take(step, visible)
      | AvailableSteps([]) => (List.rev(visible), exp)
      | AvailableSteps([step, ..._]) =>
        take(
          step,
          [DHExp.strip_ascriptions(step_redex(exp, step)), ...visible],
        )
      };
    };
  run(limit, initial, []);
};

let filter_trace_test = (name, source, expected_steps, expected_result) =>
  test_case(
    name,
    `Quick,
    () => {
      let (steps, result) =
        visible_trace(~limit=500, parse_exp(source) |> elaborate);
      check(
        list(dhexp_typ),
        "visible redexes",
        List.map(~f=parse_exp, expected_steps),
        steps,
      );
      check(dhexp_typ, "final result", parse_exp(expected_result), result);
    },
  );

let filter_matches = (~denv=Environment.empty, pattern, expression) =>
  FilterMatcher.matches_exp(
    ~denv,
    expression,
    ~fenv=Environment.empty,
    pattern,
  );

/* Step to a value as the stepper panel does: every step on offer is saved as
   its term and that term's index among the program's equal terms, and has to
   be found again from those, before the first one is taken. */
let step_to_value = (~step_limit=1000, src: string): Exp.t => {
  let settings = CoreSettings.on;
  let env = Builtins.env_init;
  let reload = (exp, step: EvaluatorStep.step): EvaluatorStep.step => {
    let id = EvaluatorStep.get_step_id(step);
    switch (EvaluatorStep.(refresh_step(~settings, exp, env, persist(step)))) {
    | Some((_, step')) when Id.equal(EvaluatorStep.get_step_id(step'), id) => step'
    | Some(_) => failf("a saved step came back as another one: %s", src)
    | None => failf("a saved step was not found again: %s", src)
    };
  };
  let rec go = (n, exp) => {
    let steps =
      switch (EvaluatorStep.get_status(~settings, exp, env)) {
      | AutoStep(step) => [step]
      | AvailableSteps(steps) => steps
      };
    switch (List.map(~f=reload(exp), steps)) {
    | [] => exp
    | _ when n == 0 => failf("no value within the step limit: %s", src)
    | [step, ..._] =>
      switch (EvaluatorStep.take_step(step)) {
      | Some(exp) => go(n - 1, exp)
      | None => failf("a step on offer could not be taken: %s", src)
      }
    };
  };
  go(step_limit, elaborate(AtOnce.exp(src)));
};

/* A program with an error can get stuck, and then does so at the same term
   both ways. */
let steps_to_value = (~speed_level=`Quick, name, src) =>
  test_case(
    name,
    speed_level,
    () => {
      let exp = AtOnce.exp(src);
      Test_Statics_Prelude.(
        check(
          list(testable_issue),
          "the program has no errors",
          [],
          List.map(errors(statics(exp)), ~f=((_, ms)) => Marks(ms)),
        )
      );
      check(
        testable(
          Fmt.using(QCheck_Util.show_core_exp, Fmt.string),
          Equality.ignoring_ascriptions.exp,
        ),
        "the stepper and the evaluator reach the same value",
        evaluate(elaborate(exp)),
        step_to_value(src),
      );
    },
  );

/* Every form of parameterized type, and a recursive polymorphic map. */
let demo = {|# Parameterized types: one of each new form #

# A type with one parameter, and one that is recursive #
type Box(a) = (a, a) in
type Tree(a) = + Leaf + Node(Tree(a), a, Tree(a)) in

# Two parameters; _ leaves one to be supplied later #
type Result(err, ok) = + Error(err) + Ok(ok) in
type Checked = Result(String, _) in

# abs is a type function; type T(a) = ... is short for it #
type Pred = abs a -> a -> Bool in

# poly is the type of a typfun: insert works for every type a #
let insert : poly a -> ((a, a) -> Bool, a, Tree(a)) -> Tree(a) =
  typfun a -> fun (less, x, t) ->
    case t
    | Leaf => Node(Leaf, x, Leaf)
    | Node(l, y, r) =>
      if less(x, y) then Node(insert@<a>(less, x, l), y, r)
      else Node(l, y, insert@<a>(less, x, r))
    end in

# Two type variables, supplied together: map_tree@<a, b> #
let map_tree : poly a, b -> (a -> b, Tree(a)) -> Tree(b) =
  typfun a, b -> fun (f, t) ->
    case t
    | Leaf => Leaf
    | Node(l, x, r) => Node(map_tree@<a, b>(f, l), f(x), map_tree@<a, b>(f, r))
    end in

# A module can export a parameterized type #
module Stack = {
  type T(a) = + Empty + Push(a, T(a));
  let top : poly a -> T(a) -> Option(a) = typfun a -> fun s ->
    case s | Empty => None | Push(x, _) => Some(x) end
} in

let less = fun (x : Int, y : Int) -> x < y in
let t = insert@<Int>(less, 1, insert@<Int>(less, 3, insert@<Int>(less, 2, Leaf))) in
let positive : Pred(Int) = fun n -> n > 0 in
let checked : Checked(Box(Int)) = if positive(4) then Ok((4, 5)) else Error("no") in
let s : Stack.T(String) = Push("top", Push("bottom", Empty)) in

test Stack.top@<String>(s) == Some@<String>("top") end;
test checked == Ok((4, 5)) end;
map_tree@<Int, String>(string_of_int, t)|};

/* The marks the stepper panel puts on a step: it checks the step's own term,
   where the builtins are in scope. Those in a type show with ascriptions. */
let marks_in_panel = (exp: Exp.t) => {
  let (info_map, _) =
    Statics.mk(
      ~ana=Unknown(SynSwitch) |> Typ.fresh,
      CoreSettings.on,
      Builtins.ctx_init(None),
      exp,
    );
  Test_Statics_Prelude.errors(info_map)
  |> List.map(~f=((_, marks)) => Test_Statics_Prelude.Marks(marks));
};

let id_testable = testable(Fmt.using(Id.show, Fmt.string), Id.equal);

let offered_steps =
    (~env=Environment.empty, exp: Exp.t): list(EvaluatorStep.step) =>
  switch (EvaluatorStep.get_status(~settings=CoreSettings.on, exp, env)) {
  | AutoStep(step) => [step]
  | AvailableSteps(steps) => steps
  };

let module_bind_steps = (x: string, exp: Exp.t) =>
  offered_steps(exp)
  |> List.filter(~f=step =>
       Transition.equal_step_kind(
         EvaluatorStep.get_step_kind(step),
         ModuleBind([x]),
       )
     );

/* The types written in [exp], outermost first, printed */
let written_types = (exp: Exp.t): list(string) => {
  let found = ref([]);
  ignore(
    Exp.map_term(
      ~f_typ=
        (_, ty: Typ.t) => {
          found := [Typ.pretty_print(ty), ...found^];
          ty;
        },
      exp,
    ),
  );
  List.rev(found^);
};

let printed = (exp: Exp.t): string =>
  Haz3lcore.ExpToSegment.exp_to_segment(
    ~ctx=Haz3lcore.ExpToSegment.in_scope_everywhere,
    ~settings=
      Haz3lcore.ExpToSegment.Settings.of_core(
        ~inline=true,
        ~fold_fn_bodies=`NoFold,
        CoreSettings.off,
      ),
    exp,
  )
  |> EditingPrelude.print_seg;

let rec step_to_end = (fuel, exp) =>
  switch (offered_steps(exp)) {
  | [first, ..._] when fuel > 0 =>
    EvaluatorStep.take_step(first)
    |> Option.value_map(~default=exp, ~f=step_to_end(fuel - 1))
  | _ => exp
  };

/* A step saved with `persist` must be found again in the state that offered
   it. */
let check_refreshes_to_itself =
    (~env=Environment.empty, exp: Exp.t, step: EvaluatorStep.step) =>
  check(
    option(id_testable),
    Transition.show_step_kind(EvaluatorStep.get_step_kind(step))
    ++ " refreshes to itself",
    Some(EvaluatorStep.get_step_id(step)),
    EvaluatorStep.refresh_step(
      ~settings=CoreSettings.on,
      exp,
      env,
      EvaluatorStep.persist(step),
    )
    |> Option.map(~f=((_, step)) => EvaluatorStep.get_step_id(step)),
  );

/* Steps `exp` to completion, always taking the first offered step, and calls
   `on_state(exp, steps)` on every state reached (including the final one)
   with the steps offered there. Returns the final state. */
let step_through =
    (
      ~env=Environment.empty,
      ~limit=100,
      ~on_state: (Exp.t, list(EvaluatorStep.step)) => unit,
      exp: Exp.t,
    )
    : Exp.t => {
  let rec go = (fuel, exp) => {
    let steps = offered_steps(~env, exp);
    on_state(exp, steps);
    switch (steps) {
    | [] => exp
    | [step, ..._] =>
      if (fuel == 0) {
        Alcotest.fail("Step limit exceeded");
      };
      switch (EvaluatorStep.take_step(step)) {
      | Some(exp) => go(fuel - 1, exp)
      | None => Alcotest.fail("take_step failed")
      };
    };
  };
  go(limit, exp);
};

let no_marks_when_stepped = (name, src) =>
  test_case(
    name,
    `Quick,
    () => {
      let shown = ref(0);
      let on_state = (exp, _) => {
        shown := shown^ + 1;
        check(
          list(Test_Statics_Prelude.testable_issue),
          Printf.sprintf("step %d: %s", shown^, src),
          [],
          marks_in_panel(exp),
        );
      };
      ignore(step_through(~on_state, elaborate(AtOnce.exp(src))): Exp.t);
      check(bool, "takes steps", true, shown^ > 1);
    },
  );

/* Elaborates `body` under a recursive `fac` whose calls are wrapped in a
   `debug stop(fac($v))` filter, so the filter sits directly around each redex
   (#2331). */
let stop_fac_program = (body: string): Exp.t =>
  elaborate(
    parse_exp(
      {|let fac : Int -> Int =
          fun n -> if n < 2 then 2 else n * fac(n - 1)
        in
        debug stop(fac($v)) in
        |}
      ++ body,
    ),
  );

/* Whether the filter in `src` takes the first step by itself. */
let is_hidden = src =>
  switch (
    EvaluatorStep.get_status(
      ~settings=CoreSettings.on,
      elaborate(parse_exp(src)),
      Environment.empty,
    )
  ) {
  | AutoStep(_) => true
  | AvailableSteps(_) => false
  };

let tests = (
  "Evaluator.Stepper",
  [
    regression("a filter hides the step it spells out", () =>
      is_hidden("debug hide (1 + 2) in 1 + 2")
    ),
    regression("$e and $v in a filter match", () =>
      is_hidden("debug hide ($e) in 1 + 2")
      && is_hidden("debug hide ($v + $v) in 1 + 2")
    ),
    test_case(
      "residue priority follows the defining filter through an early binding",
      `Quick,
      () => {
        let take = (exp, kind) =>
          steps_until_available(~limit=30, exp)
          |> List.find_exn(~f=step =>
               Transition.equal_step_kind(
                 EvaluatorStep.get_step_kind(step),
                 kind,
               )
             )
          |> EvaluatorStep.take_step
          |> Option.value_exn;
        /* A persistent match moves under one or more new filters. Only
           when its defining filter moves too should it beat them. */
        let check_move = (source, expected) => {
          let exp = parse_exp(source) |> elaborate;
          let exp = take(exp, BinOp(Int(Plus)));
          let exp = take(exp, LetBind(["x"]));
          let (shown, result) = visible_trace(~limit=30, exp);
          check(
            list(dhexp_typ),
            source,
            List.map(~f=parse_exp, expected),
            shown,
          );
          check(dhexp_typ, "result", parse_exp("6"), result);
        };
        List.iter(
          ["debug hide($e) in ", "debug hide($e) in debug eval($e) in "],
          ~f=destination => {
            check_move(
              "let x = (debug step(1 + 2 + 3) in 1 + 2 + 3) in "
              ++ destination
              ++ "x + 0",
              ["3 + 3"],
            );
            check_move(
              "debug step(1 + 2 + 3) in let x = 1 + 2 + 3 in "
              ++ destination
              ++ "x + 0",
              [],
            );
          },
        );
      },
    ),
    filter_trace_test(
      "folding the condition keeps hide active",
      "debug ^^fold(hide($e)) in 1+2",
      [],
      "3",
    ),
    filter_trace_test(
      "folding the action keeps hide active",
      "debug ^^fold(hide)($e) in 1+2",
      [],
      "3",
    ),
    filter_trace_test(
      "outer eval resumes when the stepped operand finishes (#3115 F18)",
      "debug eval((5 - 1) + (1 + 2 + 3)) in debug step(1 + 2 + 3) in (5 - 1) + (1 + 2 + 3)",
      ["1 + 2", "3 + 3"],
      "10",
    ),
    filter_trace_test(
      "persistent residue survives the one-shot stop in the paper example",
      "debug eval(1 + 2 + 3 + 4) in debug stop(3 + 3 + 4) in 1 + 2 + 3 + 4",
      ["3 + 3"],
      "10",
    ),
    filter_trace_test(
      "one-shot match still records a matching outer persistent filter",
      "debug eval(1 + 2 + 3) in debug stop(1 + 2 + 3) in 1 + 2 + 3",
      ["1 + 2"],
      "6",
    ),
    filter_trace_test(
      "one-shot hide keeps the outer persistent step action",
      "debug step(1 + 2 + 3) in debug hide(1 + 2 + 3) in 1 + 2 + 3",
      ["3 + 3"],
      "6",
    ),
    filter_trace_test(
      "inner persistent filter overrides an outer one-shot filter",
      "debug stop($e) in debug eval($e) in 1 + 2 + 3",
      [],
      "6",
    ),
    filter_trace_test(
      "filter completion is silent even under an explicit step filter",
      "debug step($e) in debug eval($e) in 7",
      [],
      "7",
    ),
    test_case(
      "lower or equal residue levels preserve the enclosing action and context",
      `Quick,
      () => {
      IdTagged.FreshGrammar.Exp.(
        List.iter(
          ~f=
            index => {
              let scoped = body =>
                filter(
                  ~pat=int(8),
                  ~act=(Eval, All),
                  filter(~pat=int(9), ~act=(Step, All), body),
                );
              let redex = bin_op(Int(Plus), int(1), int(2));
              let expected = scoped(residue(~index=0, ~act=Step, int(3)));
              let expression =
                scoped(
                  residue(
                    ~index=0,
                    ~act=Step,
                    residue(~index, ~act=Eval, redex),
                  ),
                );
              switch (step_status(expression)) {
              | AutoStep(_) =>
                Alcotest.fail(
                  "a lower or tied residue replaced the enclosing action",
                )
              | AvailableSteps([step]) =>
                check(
                  dhexp_typ,
                  "selected redex",
                  redex,
                  step_redex(expression, step),
                );
                check(
                  option(dhexp_typ),
                  "redundant residue is absent after taking the selected step",
                  Some(expected),
                  EvaluatorStep.take_step(step),
                );
              | AvailableSteps(_) =>
                Alcotest.fail("expected one visible addition")
              };
            },
          [1, 0],
        )
      )
    }),
    test_case(
      "a lower residue does not overwrite an action selected at an ancestor",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let redex = bin_op(Int(Plus), int(1), int(2));
        let whole = bin_op(Int(Plus), redex, int(3));
        let expression =
          filter(
            ~pat=redex,
            ~act=(Eval, All),
            filter(
              ~pat=whole,
              ~act=(Step, One),
              bin_op(
                Int(Plus),
                residue(~index=1, ~act=Eval, redex),
                int(3),
              ),
            ),
          );
        switch (step_status(expression)) {
        | AvailableSteps([step]) =>
          check(
            dhexp_typ,
            "higher-level stop remains active",
            redex,
            step_redex(expression, step),
          )
        | AutoStep(_) =>
          Alcotest.fail("lower residue replaced the higher action")
        | AvailableSteps(_) => Alcotest.fail("expected one visible addition")
        };
      },
    ),
    test_case(
      "both operands remain independently selectable",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let left = bin_op(Int(Plus), int(1), int(2));
        let right = bin_op(Int(Plus), int(3), int(4));
        let expression = bin_op(Int(Plus), left, right);
        switch (step_status(expression)) {
        | AvailableSteps(steps) =>
          check(
            Alcotest.int,
            "both candidates are offered",
            2,
            List.length(steps),
          );
          let redexes =
            List.map(~f=step => step_redex(expression, step), steps);
          List.iter(
            ~f=
              expected =>
                check(
                  Alcotest.bool,
                  "operand is offered before its sibling is reduced",
                  true,
                  List.exists(
                    ~f=actual => Alcotest.equal(dhexp_typ, expected, actual),
                    redexes,
                  ),
                ),
            [left, right],
          );
        | AutoStep(_) =>
          Alcotest.fail("unfiltered arithmetic should be visible")
        };
      },
    ),
    test_case(
      "a silent operand is reduced before any visible operand is offered",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let left = bin_op(Int(Plus), int(1), int(2));
        let right = bin_op(Int(Plus), int(3), int(4));
        let expression =
          filter(
            ~pat=right,
            ~act=(Eval, One),
            bin_op(Int(Plus), left, right),
          );
        switch (step_status(expression)) {
        | AutoStep(step) =>
          check(
            dhexp_typ,
            "silent right operand",
            right,
            step_redex(expression, step),
          )
        | AvailableSteps(_) =>
          Alcotest.fail("visible operand offered before silent work")
        };
      },
    ),
    test_case(
      "empty hole ? is not a filter wildcard",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        check(
          Alcotest.bool,
          "? does not match 1 + 2",
          false,
          filter_matches(empty_hole(), bin_op(Int(Plus), int(1), int(2))),
        );
        check(
          Alcotest.bool,
          "? still matches ?",
          true,
          filter_matches(empty_hole(), empty_hole()),
        );
      },
    ),
    test_case(
      "$v matches actual functions and closure values",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let wildcard = Exp.wildcard(AnyValue);
        let function_value = Exp.fn(Pat.var("x"), Exp.var("x"), None, None);
        List.iter(
          ~f=
            expression =>
              check(
                Alcotest.bool,
                "value matches",
                true,
                filter_matches(wildcard, expression),
              ),
          [
            Exp.int(3),
            Exp.bool(true),
            function_value,
            Exp.closure(Environment.empty, function_value),
            Exp.closure(Environment.empty, Exp.int(3)),
          ],
        );
      },
    ),
    test_case(
      "$v rejects variables, holes, and unevaluated expressions",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let wildcard = wildcard(AnyValue);
        List.iter(
          ~f=
            expression =>
              check(
                Alcotest.bool,
                "non-value does not match",
                false,
                filter_matches(wildcard, expression),
              ),
          [var("x"), empty_hole(), bin_op(Int(Plus), int(1), int(2))],
        );
      },
    ),
    test_case(
      "$v does not match function-body variables, even with an outer binding",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let pattern =
          Exp.fn(Pat.var("x"), Exp.wildcard(AnyValue), None, None);
        let expression = Exp.fn(Pat.var("y"), Exp.var("y"), None, None);
        check(
          Alcotest.bool,
          "bound variable rejected",
          false,
          filter_matches(pattern, expression),
        );
        check(
          Alcotest.bool,
          "function binder shadows the runtime environment",
          false,
          filter_matches(
            ~denv=Environment.of_list([("y", Exp.int(3))]),
            pattern,
            expression,
          ),
        );
      },
    ),
    test_case(
      "$v rejects fixpoint-bound variables while FixF remains transparent",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        check(
          Alcotest.bool,
          "fixpoint body variable rejected",
          false,
          filter_matches(
            Exp.fix_f(Pat.var("x"), Exp.wildcard(AnyValue), None),
            Exp.fix_f(Pat.var("y"), Exp.var("y"), None),
          ),
        );
        check(
          Alcotest.bool,
          "structural matching still ignores FixF",
          true,
          filter_matches(
            Exp.int(3),
            Exp.fix_f(Pat.var("loop"), Exp.int(3), None),
          ),
        );
      },
    ),
    test_case(
      "filter matching preserves alpha-equivalence and binder shadowing",
      `Quick,
      () => {
      List.iter(
        ~f=
          ((pattern, expression, expected)) =>
            check(
              Alcotest.bool,
              pattern ++ " against " ++ expression,
              expected,
              filter_matches(parse_exp(pattern), parse_exp(expression)),
            ),
        [
          ("fun x -> x", "fun y -> y", true),
          ("fun x -> fun x -> x", "fun a -> fun b -> b", true),
          ("fun x -> fun y -> x", "fun a -> fun b -> b", false),
        ],
      )
    }),
    test_case(
      "$v accepts fully evaluated partial applications",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let fn =
          Exp.fn(
            Pat.tuple([Pat.var("x"), Pat.var("y")]),
            Exp.var("x"),
            None,
            None,
          );
        let partial =
          Exp.deferred_ap(fn, [Exp.int(3), Exp.deferral(InAp)]);
        check(
          Alcotest.bool,
          "deferred argument is a placeholder, not a hole",
          true,
          filter_matches(Exp.wildcard(AnyValue), partial),
        );
      },
    ),
    test_case(
      "$v rejects unevaluated partial-application arguments",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let fn =
          Exp.fn(
            Pat.tuple([Pat.var("x"), Pat.var("y")]),
            Exp.var("x"),
            None,
            None,
          );
        List.iter(
          ~f=
            argument =>
              check(
                Alcotest.bool,
                "ordinary arguments must already be values",
                false,
                filter_matches(
                  Exp.wildcard(AnyValue),
                  Exp.deferred_ap(fn, [argument, Exp.deferral(InAp)]),
                ),
              ),
          [
            Exp.bin_op(Int(Plus), Exp.int(1), Exp.int(2)),
            Exp.var("x"),
            Exp.empty_hole(),
          ],
        );
      },
    ),
    test_case(
      "$v ignores projectors inside compound values",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let decorated =
          projector(
            {
              kind: Fold,
              model: "",
            },
            int(3),
          );
        List.iter(
          ~f=
            expression =>
              check(
                Alcotest.bool,
                "projector location does not change value matching",
                true,
                filter_matches(wildcard(AnyValue), expression),
              ),
          [decorated, tuple([decorated, bool(true)])],
        );
      },
    ),
    test_case("$v rejects tuples containing variables or holes", `Quick, () => {
      IdTagged.FreshGrammar.Exp.(
        List.iter(
          ~f=
            element =>
              check(
                Alcotest.bool,
                "every tuple component must be a value",
                false,
                filter_matches(
                  wildcard(AnyValue),
                  tuple([int(3), element]),
                ),
              ),
          [var("x"), empty_hole()],
        )
      )
    }),
    test_case(
      "$v distinguishes constructor values from function applications",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let wildcard = Exp.wildcard(AnyValue);
        let fn = Exp.fn(Pat.var("x"), Exp.var("x"), None, None);
        let constructed =
          Exp.ap(
            Forward,
            Exp.constructor("Some", Some(Some(Typ.int()))),
            Exp.int(3),
          );
        check(
          Alcotest.bool,
          "constructor application is a value",
          true,
          filter_matches(wildcard, constructed),
        );
        check(
          Alcotest.bool,
          "a constructor still evaluates its argument",
          false,
          filter_matches(wildcard, parse_exp("Some(1 + 2)")),
        );
        check(
          Alcotest.bool,
          "ordinary function application still needs reduction",
          false,
          filter_matches(wildcard, Exp.ap(Forward, fn, Exp.int(3))),
        );
        check(
          Alcotest.bool,
          "the unapplied function itself is a value",
          true,
          filter_matches(wildcard, fn),
        );
      },
    ),
    test_case(
      "filters use the supplied top-level environment",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let env = Environment.of_list([("x", int(1))]);
        let pattern = bin_op(Int(Plus), var("x"), int(2));
        let body = bin_op(Int(Plus), int(1), int(2));
        let expression = filter(~pat=pattern, ~act=(Eval, One), body);
        switch (
          EvaluatorStep.get_status(~settings=CoreSettings.on, expression, env)
        ) {
        | AutoStep(step) =>
          check(
            dhexp_typ,
            "the environment-resolved filter hides the addition",
            body,
            step_redex(expression, step),
          );
          switch (
            EvaluatorStep.refresh_step(
              ~settings=CoreSettings.on,
              expression,
              env,
              EvaluatorStep.persist(step),
            )
          ) {
          | Some((Eval, _)) => ()
          | None
          | Some((Step, _)) =>
            Alcotest.fail("refreshing the step lost its filter environment")
          };
        | AvailableSteps(_) =>
          Alcotest.fail("the matching hide filter was ignored")
        };
      },
    ),
    test_case(
      "filter patterns retain their defining closure environment",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let outer_env = Environment.of_list([("x", int(1))]);
        let inner_env = Environment.of_list([("x", int(9))]);
        let pat = bin_op(Int(Plus), var("x"), int(2));
        let body = bin_op(Int(Plus), int(1), int(2));
        check(
          Alcotest.bool,
          "matcher resolves pattern in its defining environment",
          true,
          FilterMatcher.matches_exp(
            ~denv=inner_env,
            body,
            ~fenv=outer_env,
            pat,
          ),
        );
        let expression =
          closure(
            outer_env,
            filter(~pat, ~act=(Eval, One), closure(inner_env, body)),
          );
        let normalized = Substitution.in_exp(Environment.empty, expression);
        switch (step_status(normalized)) {
        | AutoStep(step) =>
          check(
            dhexp_typ,
            "substitution preserves the defining binding for the hidden redex",
            body,
            step_redex(normalized, step),
          )
        | AvailableSteps(_) =>
          Alcotest.fail("the defining pattern binding was lost")
        };
        let (steps, result) =
          visible_trace(
            ~limit=30,
            parse_exp("let x = 1 in debug hide (x + 2) in let x = 9 in 1 + 2")
            |> elaborate,
          );
        check(
          Alcotest.bool,
          "inner binding does not prevent outer filter from hiding 1 + 2",
          false,
          List.exists(steps, ~f=DHExp.fast_equal(body)),
        );
        check(dhexp_typ, "final result", parse_exp("3"), result);
      },
    ),
    test_case(
      "inner closures do not rebind an outer filter pattern",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let outer_env = Environment.of_list([("x", int(1))]);
        let inner_env = Environment.of_list([("x", int(9))]);
        let pat = bin_op(Int(Plus), var("x"), int(2));
        let body = bin_op(Int(Plus), int(9), int(2));
        check(
          Alcotest.bool,
          "matcher does not rebind outer pattern in inner environment",
          false,
          FilterMatcher.matches_exp(
            ~denv=inner_env,
            body,
            ~fenv=outer_env,
            pat,
          ),
        );
        let expression =
          closure(
            outer_env,
            filter(~pat, ~act=(Eval, One), closure(inner_env, body)),
          );
        let normalized = Substitution.in_exp(Environment.empty, expression);
        switch (step_status(normalized)) {
        | AvailableSteps(steps) =>
          check(
            list(dhexp_typ),
            "the outer pattern is 1 + 2, so 9 + 2 stays visible",
            [body],
            List.map(~f=step => step_redex(normalized, step), steps),
          )
        | AutoStep(_) =>
          Alcotest.fail("the inner closure rebound the outer filter's x")
        };
        let (steps, result) =
          visible_trace(
            ~limit=30,
            parse_exp("let x = 1 in debug hide (x + 2) in let x = 9 in 9 + 2")
            |> elaborate,
          );
        check(
          Alcotest.bool,
          "inner binding does not cause outer filter to hide 9 + 2",
          true,
          List.exists(steps, ~f=DHExp.fast_equal(body)),
        );
        check(dhexp_typ, "final result", parse_exp("11"), result);
      },
    ),
    test_case(
      "target binders shadow the matching environment against literals",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let denv = Environment.of_list([("y", Exp.int(3))]);
        let pattern = Exp.fn(Pat.var("x"), Exp.int(3), None, None);
        check(
          Alcotest.bool,
          "the bound target variable is not the outer value 3",
          false,
          filter_matches(
            ~denv,
            pattern,
            Exp.fn(Pat.var("y"), Exp.var("y"), None, None),
          ),
        );
        check(
          Alcotest.bool,
          "a free target variable still uses its environment",
          true,
          filter_matches(
            ~denv,
            pattern,
            Exp.fn(Pat.var("z"), Exp.var("y"), None, None),
          ),
        );
      },
    ),
    test_case(
      "pattern binders shadow the matching environment against literals",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let fenv = Environment.of_list([("x", Exp.int(3))]);
        let denv = Environment.of_list([("y", Exp.int(9))]);
        let expression = Exp.fn(Pat.var("y"), Exp.int(3), None, None);
        let bound_pattern = Exp.fn(Pat.var("x"), Exp.var("x"), None, None);
        check(
          Alcotest.bool,
          "the bound pattern variable is not the outer value 3",
          false,
          FilterMatcher.matches_exp(~denv, expression, ~fenv, bound_pattern),
        );
        check(
          Alcotest.bool,
          "a free pattern variable still uses its environment",
          true,
          FilterMatcher.matches_exp(
            ~denv,
            expression,
            ~fenv,
            Exp.fn(Pat.var("z"), Exp.var("x"), None, None),
          ),
        );
        check(
          Alcotest.bool,
          "alpha-equivalent binders ignore differing outer bindings",
          true,
          FilterMatcher.matches_exp(
            ~denv,
            Exp.fn(Pat.var("y"), Exp.var("y"), None, None),
            ~fenv,
            bound_pattern,
          ),
        );
      },
    ),
    test_case(
      "Eval filter auto-steps",
      `Quick,
      () => {
        let exp =
          parse_exp("debug eval($e) in (1 + 2) + (3 + 4)") |> elaborate;
        switch (step_status(exp)) {
        | AutoStep(step) =>
          switch (EvaluatorStep.take_step(step)) {
          | None => Alcotest.fail("expected auto step")
          | Some(exp') =>
            switch (step_status(exp')) {
            | AutoStep(_) => ()
            | AvailableSteps(_) =>
              Alcotest.fail("expected auto step to continue")
            }
          }
        | AvailableSteps(_) => Alcotest.fail("expected AutoStep")
        };
      },
    ),
    test_case(
      "Hide filter only auto-steps once",
      `Quick,
      () => {
        let exp =
          parse_exp("debug hide(1 + 2) in (1 + 2) + (3 + 4)") |> elaborate;
        /* Auto-step through all hidden steps (RemoveParens, filter match, etc.)
           until we get AvailableSteps. The hide filter with (Eval, One) should
           cause stepping to stop after one filter-matched step. */
        let steps = steps_until_available(~limit=20, exp);
        check(bool, "expected visible steps", true, !List.is_empty(steps));
      },
    ),
    test_case(
      "Hide filter does not match non-values",
      `Quick,
      () => {
        let exp = parse_exp("debug hide($v) in 1 + 2") |> elaborate;
        /* $v should not match the non-value expression 1 + 2, so after
           auto-stepping through any hidden steps, we should get visible steps */
        let steps = steps_until_available(~limit=20, exp);
        check(bool, "expected visible steps", true, !List.is_empty(steps));
      },
    ),
    test_case(
      "Stop filter yields visible steps",
      `Quick,
      () => {
        let exp =
          parse_exp("debug stop($v + $v) in (1 + 2) + (3 + 4)") |> elaborate;
        /* stop = (Step, One): after auto-stepping through hidden steps
           (RemoveParens etc.), we should get visible steps */
        let steps = steps_until_available(~limit=20, exp);
        check(bool, "expected visible steps", true, !List.is_empty(steps));
      },
    ),
    test_case(
      "Step filter yields visible steps",
      `Quick,
      () => {
        let exp =
          parse_exp("debug step($v + $v) in (1 + 2) + (3 + 4)") |> elaborate;
        /* step = (Step, All): after auto-stepping through hidden steps,
           we should get visible steps */
        let steps = steps_until_available(~limit=20, exp);
        check(bool, "expected visible steps", true, !List.is_empty(steps));
      },
    ),
    test_case(
      "Unresolved filter wrapper does not corrupt inner filter matching",
      `Quick,
      () => {
        /* An unresolved filter (condition is not a recognized action
           application) is a no-op for stepping. Inserting one between a
           stop filter and its target must not change which steps are
           visible: matching below the Unresolved frame has to keep
           matching against the actual redex, not against the unresolved
           condition expression. */
        let base = "debug eval($e) in debug stop(1 + 2) in (1 + 2) + (3 + 4)";
        let wrapped = "debug eval($e) in debug stop(1 + 2) in debug 42 in (1 + 2) + (3 + 4)";
        let base_steps =
          count_available_steps(~limit=500, parse_exp(base) |> elaborate, 0);
        let wrapped_steps =
          count_available_steps(
            ~limit=500,
            parse_exp(wrapped) |> elaborate,
            0,
          );
        check(
          bool,
          "control program has visible steps",
          true,
          base_steps > 0,
        );
        check(
          int,
          "no-op unresolved filter must not change visible step count",
          base_steps,
          wrapped_steps,
        );
      },
    ),
    test_case(
      "later stop(..) overrides earlier hide(..)",
      `Quick,
      () => {
        let program = {|
debug hide($e) in
let map =
  fun xs, f ->
    case xs
      | [] => []
      | hd :: tl => f(hd) :: map(tl, f)
    end
in
let square = fun x -> x * x in
debug stop(square($v)) in
map([1, 2, 3], square)|};
        let exp = parse_exp(program) |> elaborate;
        let steps = steps_until_available(~limit=200, exp);
        check(bool, "expected visible steps", true, !List.is_empty(steps));
      },
    ),
    test_case(
      "Stop filter map requires multiple steps",
      `Quick,
      () => {
        let program = {|
debug hide($e) in
let map =
  fun xs, f ->
    case xs
      | [] => []
      | hd :: tl => f(hd) :: map(tl, f)
    end
in
let square = fun x -> x * x in
debug stop(square($v)) in
map([1, 2, 3], square)|};
        let exp = parse_exp(program) |> elaborate;
        let steps = count_available_steps(~limit=500, exp, 0);
        check(int, "expected exact 3 steps", 3, steps);
      },
    ),
    test_case(
      "Stop on 1+2 with repeated subterms: persist+refresh roundtrip",
      `Quick,
      () => {
        let program = {|
debug eval($e) in
debug stop(1 + 2) in
1 + 2 + 3 + (1 + 2 + 3 + (1 + 2 + 3))|};
        let exp = parse_exp(program) |> elaborate;
        let rec loop = (n, exp) =>
          if (n <= 0) {
            ();
          } else {
            switch (step_status(exp)) {
            | AutoStep(step) =>
              switch (EvaluatorStep.take_step(step)) {
              | None => ()
              | Some(exp') => loop(n - 1, exp')
              }
            | AvailableSteps(steps) =>
              List.iter(
                ~f=
                  (step: EvaluatorStep.step) => {
                    let persistent = EvaluatorStep.persist(step);
                    switch (
                      EvaluatorStep.refresh_step(
                        ~settings=CoreSettings.on,
                        exp,
                        Environment.empty,
                        persistent,
                      )
                    ) {
                    | Some(_) => ()
                    | None =>
                      Alcotest.fail(
                        "refresh_step returned None after persist",
                      )
                    };
                    ();
                  },
                steps,
              );
              switch (steps) {
              | [] => ()
              | [step, ..._] =>
                switch (EvaluatorStep.take_step(step)) {
                | None => ()
                | Some(exp') => loop(n - 1, exp')
                }
              };
            };
          };
        loop(500, exp);
        check(bool, "no failure", true, true);
      },
    ),
    test_case(
      "Stop filter on fac pauses at each recursive FunAp call (regression)",
      `Quick,
      () => {
        let program = {|
debug hide($e) in
let fac : Int -> Int =
  fun n ->
    if n < 2 then 1 else n * fac(n - 1)
in
debug stop(fac($v)) in
fac(3)|};
        let exp = parse_exp(program) |> elaborate;
        /* CoreSettings.on has show_fixpoints=false, so FixUnwrap steps are
           always hidden. The user-written debug stop(fac($v)) pauses at
           each FunAp call where the argument is a value: fac(3), fac(2),
           and fac(1). */
        let steps = count_available_steps(~limit=500, exp, 0);
        check(int, "expected 3 visible fac calls", 3, steps);
      },
    ),
    test_case(
      "stop respects the variable lookup setting",
      `Quick,
      () => {
        let env = Environment.of_list([("x", parse_exp("3"))]);
        let term =
          IdTagged.FreshGrammar.Exp.(
            filter(~act=(Step, One), ~pat=wildcard(AnyExp), var("x"))
          );
        List.iter(
          [false, true],
          ~f=show_lookup_steps => {
            let settings = {
              ...CoreSettings.on,
              evaluation: {
                ...CoreSettings.on.evaluation,
                show_lookup_steps,
              },
            };
            let visible =
              switch (EvaluatorStep.get_status(~settings, term, env)) {
              | AutoStep(step) => (false, step)
              | AvailableSteps([step]) => (true, step)
              | AvailableSteps(_) => fail("expected exactly one lookup")
              };
            check(
              bool,
              "the step is the lookup",
              true,
              Poly.equal(
                EvaluatorStep.get_step_kind(snd(visible)),
                Transition.VarLookup,
              ),
            );
            check(
              bool,
              "lookup visibility",
              show_lookup_steps,
              fst(visible),
            );
          },
        );
      },
    ),
    test_case(
      "No user filter: settings still hide FixUnwrap (no regression)",
      `Quick,
      () => {
        let program = {|
let fac : Int -> Int =
  fun n ->
    if n < 2 then 1 else n * fac(n - 1)
in
fac(3)|};
        let exp = parse_exp(program) |> elaborate;
        /* With no user filter, CoreSettings.on still silences FixUnwrap and
           other pre-filtered step kinds. Evaluation should reach a final
           value via auto-stepping; the few visible pauses (if any) come from
           non-pre-filtered kinds (e.g. user-visible arithmetic). The key
           guarantee: the fac unrolls do NOT become visible just because we
           reordered the matches/settings check. */
        let steps = count_available_steps(~limit=2000, exp, 0);
        check(
          bool,
          "evaluation terminates without runaway visible steps",
          true,
          steps < 50,
        );
      },
    ),
    test_case(
      "step filter does NOT surface unrenderable Asc steps (regression)",
      `Quick,
      () => {
        /* When `step($v + $v)` matches an arithmetic expression that's
           wrapped in ascriptions, the Asc transitions inside should not
           surface as visible (clickable) steps under default settings
           (show_ascriptions=false). Otherwise the stepper UI shows zero
           green boxes for them — they have no surface piece to draw on.
           The user's `step` filter should still pause at the arithmetic
           itself, but auto-take the surrounding Asc transitions. */
        let program = {|
debug step($v + $v) in
let f : Int -> Int = fun x -> x + x in
f(3)|};
        let exp = parse_exp(program) |> elaborate;
        let steps = steps_until_available(~limit=200, exp);
        let kinds =
          List.map(
            ~f=
              s =>
                Transition.stepper_justification(
                  EvaluatorStep.get_step_kind(s),
                ),
            steps,
          );
        let has_asc =
          List.exists(
            ~f=
              (k: Transition.justification) =>
                String.is_substring(k.label, ~substring="ascription"),
            kinds,
          );
        check(
          bool,
          "no unrenderable Asc step should be exposed as AvailableStep",
          false,
          has_asc,
        );
      },
    ),
    test_case(
      "Stop filter on fac: persist then refresh_step roundtrip",
      `Quick,
      () => {
        let program = {|
debug eval($e) in
let fac : Int -> Int =
  fun n ->
    if n < 2 then 1 else n * fac(n - 1)
in
debug stop(fac($v)) in
fac(3)|};
        let exp = parse_exp(program) |> elaborate;
        let rec loop = (n, exp) =>
          if (n <= 0) {
            ();
          } else {
            switch (step_status(exp)) {
            | AutoStep(step) =>
              switch (EvaluatorStep.take_step(step)) {
              | None => ()
              | Some(exp') => loop(n - 1, exp')
              }
            | AvailableSteps(steps) =>
              List.iter(
                ~f=
                  (step: EvaluatorStep.step) => {
                    let persistent = EvaluatorStep.persist(step);
                    switch (
                      EvaluatorStep.refresh_step(
                        ~settings=CoreSettings.on,
                        exp,
                        Environment.empty,
                        persistent,
                      )
                    ) {
                    | Some(_) => ()
                    | None =>
                      Alcotest.fail(
                        "refresh_step returned None after persist",
                      )
                    };
                    ();
                  },
                steps,
              )
            };
          };
        loop(500, exp);
        check(bool, "no failure", true, true);
      },
    ),
    test_case(
      "Stop filter on fac: persist each step and take manual steps",
      `Quick,
      () => {
        let program = {|
debug eval($e) in
let fac : Int -> Int =
  fun n ->
    if n < 2 then 1 else n * fac(n - 1)
in
debug stop(fac($v)) in
fac(3)|};
        let exp = parse_exp(program) |> elaborate;
        let rec loop = (n, exp) =>
          if (n <= 0) {
            ();
          } else {
            switch (step_status(exp)) {
            | AutoStep(step) =>
              let _ = EvaluatorStep.persist(step);
              switch (EvaluatorStep.take_step(step)) {
              | None => ()
              | Some(exp') => loop(n - 1, exp')
              };
            | AvailableSteps(steps) =>
              List.iter(
                ~f=
                  (step: EvaluatorStep.step) => {
                    let _ = EvaluatorStep.persist(step);
                    ();
                  },
                steps,
              );
              // Simulate user clicking the first available step.
              switch (steps) {
              | [] => ()
              | [step, ..._] =>
                switch (EvaluatorStep.take_step(step)) {
                | None => ()
                | Some(exp') => loop(n - 1, exp')
                }
              };
            };
          };
        loop(500, exp);
        check(bool, "no failure during manual stepping", true, true);
      },
    ),
    test_case(
      "step filter on recursive fac does not expose FixUnwrap or RemoveParens",
      `Quick,
      () => {
        let program = {|
debug hide($e) in
let fac : Int -> Int =
  fun n ->
    case n
    | 0 => 0
    | n => n * fac(n - 1)
    end
in
debug step(fac(3)) in
fac(5)|};
        let exp = parse_exp(program) |> elaborate;
        let rec loop = (remaining, exp) =>
          if (remaining <= 0) {
            Alcotest.fail("trace did not terminate within step limit");
          } else {
            switch (step_status(exp)) {
            | AutoStep(step) =>
              switch (EvaluatorStep.take_step(step)) {
              | None => ()
              | Some(exp') => loop(remaining - 1, exp')
              }
            | AvailableSteps([]) => ()
            | AvailableSteps(steps) =>
              List.iter(
                ~f=
                  step =>
                    check(
                      bool,
                      "step must not be hidden by settings: "
                      ++ Transition.stepper_justification(
                           EvaluatorStep.get_step_kind(step),
                         ).
                           label,
                      false,
                      Transition.should_hide_step_kind(
                        ~settings=CoreSettings.on.evaluation,
                        EvaluatorStep.get_step_kind(step),
                      ),
                    ),
                steps,
              );
              switch (EvaluatorStep.take_step(List.hd_exn(steps))) {
              | None => ()
              | Some(exp') => loop(remaining - 1, exp')
              };
            };
          };
        loop(500, exp);
      },
    ),
    test_case(
      "step filter does not expose RemoveParens on parenthesized redex",
      `Quick,
      () => {
        let exp = parse_exp("debug step($e) in (1 + 2)") |> elaborate;
        let steps = steps_until_available(~limit=20, exp);
        let kinds =
          List.map(
            ~f=
              s =>
                Transition.stepper_justification(
                  EvaluatorStep.get_step_kind(s),
                ),
            steps,
          );
        check(
          bool,
          "no RemoveParens step exposed",
          false,
          List.exists(
            ~f=
              (k: Transition.justification) =>
                String.is_substring(k.label, ~substring="parenthes"),
            kinds,
          ),
        );
      },
    ),
    test_case(
      "$v selector example stops at 3 * 7",
      `Quick,
      () => {
        let program = "debug eval($e) in\ndebug step($v * $v) in\n(1 + 2) * (3 + 4)";
        let exp = parse_exp(program) |> elaborate;
        let rec first_available = (remaining, exp) =>
          if (remaining <= 0) {
            Alcotest.fail("trace did not pause within step limit");
          } else {
            switch (step_status(exp)) {
            | AutoStep(step) =>
              switch (EvaluatorStep.take_step(step)) {
              | None => Alcotest.fail("unexpected stuck auto-step")
              | Some(exp') => first_available(remaining - 1, exp')
              }
            | AvailableSteps(steps) => (exp, steps)
            };
          };
        let (paused_exp, steps) = first_available(50, exp);
        check(int, "one available step at 3 * 7", 1, List.length(steps));
        IdTagged.FreshGrammar.Exp.(
          check(
            dhexp_typ,
            "redex at pause is 3 * 7",
            bin_op(Int(Times), int(3), int(7)),
            step_redex(paused_exp, List.hd_exn(steps)),
          )
        );
      },
    ),
    test_case(
      "auto-stepping selects the leftmost matching skip candidate first",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let left = bin_op(Int(Plus), int(1), int(2));
        let right = bin_op(Int(Plus), int(3), int(4));
        let expression =
          filter(
            ~pat=wildcard(AnyExp),
            ~act=(Eval, One),
            bin_op(Int(Plus), left, right),
          );
        switch (step_status(expression)) {
        | AutoStep(step) =>
          check(
            dhexp_typ,
            "leftmost skip candidate is chosen",
            left,
            step_redex(expression, step),
          )
        | AvailableSteps(_) =>
          Alcotest.fail("expected an AutoStep for eval($e)")
        };
      },
    ),
    test_case(
      "Simple arithmetic",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let result =
          full_small_step_reduction(
            bin_op(Float(Plus), float(1.), float(2.)),
          );

        Alcotest.check(
          step_limited,
          "1. +. 2. = 3.",
          LimitedCompleted((float(3.), EvaluatorState.empty)),
          result,
        );
      },
    ),
    test_case(
      "Simple arithmetic with unboxing",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        open Exp;
        let result =
          full_small_step_reduction(
            ap(
              Forward,
              fn(
                Pat.var("x"),
                bin_op(Int(Plus), var("x"), int(1)),
                None,
                None,
              ),
              int(5),
            ),
          );

        Alcotest.check(
          step_limited,
          "(fun x -> x + 1)(5)",
          LimitedCompleted((int(6), EvaluatorState.empty)),
          result,
        );
      },
    ),
    test_case("Single step ascription of list", `Quick, () => {
      check(
        option(dhexp_typ),
        "let x  =[1,2,3,4] : [Int] in x -> let x = [1 : Int, 2 : Int, 3 : Int, 4 : Int] in x",
        Some(
          parse_exp({|let x = [1 : Int, 2 : Int, 3 : Int, 4 : Int] in x|}),
        ),
        single_step(
          elaborate(parse_exp({|let x  =[1,2,3,4] : [Int] in x|})),
        ),
      )
    }),
    /* Stepping substitutes, where the evaluator closes over an environment:
       a module binding has to reach the items that follow it either way. */
    test_case("Module bindings reach the items that follow", `Quick, () => {
      check(
        step_limited,
        "{ let a = 1; let b = a * 2 } -> { let a = 1; let b = 2 }",
        LimitedCompleted((
          elaborate(parse_exp({|{ let a = 1; let b = 2 }|})),
          EvaluatorState.empty,
        )),
        full_small_step_reduction(
          elaborate(parse_exp({|{ let a = 1; let b = a * 2 }|})),
        ),
      )
    }),
    /* As in the evaluator, where an evaluated member's closure never sees
       the bindings after it. */
    test_case(
      "A module binding does not reach the members before it",
      `Quick,
      () => {
        let source = {|{ let g = fun u -> h; let h = 1; let k = 2 }|};
        check(
          step_limited,
          source ++ " is a value as written",
          LimitedCompleted((
            elaborate(parse_exp(source)),
            EvaluatorState.empty,
          )),
          full_small_step_reduction(elaborate(parse_exp(source))),
        );
      },
    ),
    /* The binding rewrites the whole module, but the step belongs to the item:
       that is what the stepper highlights and what the user clicks. */
    test_case(
      "A module binding step is anchored on its item",
      `Quick,
      () => {
        let exp = elaborate(parse_exp({|{ let a = 1; let b = a * 2 }|}));
        let item_id =
          switch (Exp.term_of(exp)) {
          | Module([item, ..._]) => Mod.rep_id(item)
          | _ => fail("expected a module with items")
          };
        switch (module_bind_steps("a", exp)) {
        | [step, ..._] =>
          check(
            id_testable,
            "the item, not the module",
            item_id,
            EvaluatorStep.get_step_id(step),
          )
        | [] => fail("expected a module binding step")
        };
      },
    ),
    /* The item is rendered as its expression, so the step highlights that;
       the stepper refreshes every id after a step, so the comparison is
       within one state. */
    test_case(
      "Discarding a bare expression item is anchored on the expression",
      `Quick,
      () => {
        let discard_step = exp =>
          offered_steps(exp)
          |> List.find(~f=step =>
               switch (EvaluatorStep.get_step_kind(step)) {
               | ModuleDiscardExp => true
               | _ => false
               }
             );
        let rec to_discard = (fuel, exp) =>
          switch (discard_step(exp), offered_steps(exp)) {
          | (Some(step), _) => Some((exp, step))
          | (None, [first, ..._]) when fuel > 0 =>
            Option.bind(
              EvaluatorStep.take_step(first),
              ~f=to_discard(fuel - 1),
            )
          | (None, _) => None
          };
        switch (
          to_discard(
            10,
            elaborate(parse_exp({|{ let a = 1; a + 1; let b = 2 }|})),
          )
        ) {
        | Some((exp, step)) =>
          let expression_id =
            switch (Exp.term_of(exp)) {
            | Module(items) =>
              List.find_map(
                ~f=
                  (item: Mod.t) =>
                    switch (item.term) {
                    | ModExp(e) => Some(Exp.rep_id(e))
                    | _ => None
                    },
                items,
              )
            | _ => None
            };
          check(
            option(id_testable),
            "the expression item",
            expression_id,
            Some(EvaluatorStep.get_step_id(step)),
          );
        | None => fail("expected a discard step")
        };
      },
    ),
    /* Binding `N` and then `z` before `N`'s body is evaluated substitutes
       the body into `z`, so the same pending item appears twice. The stepper
       selects a step by id, so each copy's step needs its own. */
    test_case(
      "Each copy of a substituted module item has its own step",
      `Quick,
      () => {
        let bind = (x, exp) =>
          switch (module_bind_steps(x, exp)) {
          | [step, ..._] =>
            EvaluatorStep.take_step(step)
            |> Util.OptUtil.get_or_fail("expected the binding to step")
          | [] => fail("expected a binding step for " ++ x)
          };
        let exp =
          elaborate(
            parse_exp({|{ module N = { let x = 1 + 1 }; let z = N.x }|}),
          )
          |> bind("N")
          |> bind("z");
        switch (module_bind_steps("x", exp)) {
        | [s1, s2] =>
          check(
            bool,
            "distinct step ids",
            false,
            Id.equal(
              EvaluatorStep.get_step_id(s1),
              EvaluatorStep.get_step_id(s2),
            ),
          )
        | steps =>
          fail(
            Printf.sprintf(
              "expected two binding steps for x, got %d",
              List.length(steps),
            ),
          )
        };
      },
    ),
    /* Every step's id must be in the rendered program, or it can't be
       clicked. replace_all_ids mirrors the stepper's refresh. */
    test_case(
      "Every module step is anchored on rendered syntax",
      `Quick,
      () => {
        let rec go = (fuel, exp) =>
          switch (offered_steps(exp)) {
          | [] => ()
          | [first, ..._] as steps =>
            let rendered =
              exp
              |> Haz3lcore.ExpToSegment.exp_to_segment(
                   ~ctx=Haz3lcore.ExpToSegment.in_scope_everywhere,
                   ~settings=
                     Haz3lcore.ExpToSegment.Settings.of_core(
                       ~inline=false,
                       CoreSettings.on,
                     ),
                 )
              |> Haz3lcore.Segment.ids;
            List.iter(
              ~f=
                step =>
                  check(
                    bool,
                    Transition.show_step_kind(
                      EvaluatorStep.get_step_kind(step),
                    )
                    ++ " is anchored on rendered syntax",
                    true,
                    List.exists(
                      ~f=Id.equal(EvaluatorStep.get_step_id(step)),
                      rendered,
                    ),
                  ),
              steps,
            );
            if (fuel > 0) {
              EvaluatorStep.take_step(first) |> Option.iter(~f=go(fuel - 1));
            };
          };
        List.iter(
          ~f=
            source =>
              go(20, elaborate(parse_exp(source)) |> Exp.replace_all_ids),
          [
            {|{ (); let x = 1 + 1; let y = x * 2 }|},
            {|{ let x = 1 + 1; (); let y = x * 2 }|},
          ],
        );
      },
    ),
    /* The variable of a `typfun` is named once, by its site, and a copy of the
       function keeps the name: a type of the outer `a` still means it under the
       inner one, before and after a step. */
    no_marks_when_stepped(
      "Stepper: a value of the outer of two types of one name, under the inner",
      "let keep = typfun a -> fun (x : a) -> typfun a -> fun (y : a) -> x in keep@<Int>(1)@<Bool>(true)",
    ),
    /* Types are written out before the program runs, so none is left that
       names a module: a member of a module whose signature has a hole is
       unknown. */
    test_case("A type names no value while a program runs", `Quick, () =>
      List.iter(
        [
          "let f = fun (m : { ? }) -> fun (x : m.T) -> x in (f, f)",
          "let f = fun (m : { ? }) -> fun (x : m.N.T) -> if false then f(m)(x) else x in f",
          "(fun (m : { ? }) -> fun (x : m.T) -> x)({ type T = Int })",
          "(fun (m : ?) -> fun (x : m.T) -> x)(5)",
        ],
        ~f=program =>
        List.iter(
          [
            ("evaluated", parse_and_evaluate(program)),
            (
              "stepped",
              elaborate(parse_exp(program))
              |> Exp.replace_all_ids
              |> step_to_end(10),
            ),
          ],
          ~f=((how, result)) =>
          check(
            list(string),
            program ++ ", " ++ how ++ ": types that name something",
            [],
            List.filter(
              written_types(result),
              ~f=String.is_substring(~substring="m."),
            ),
          )
        )
      )
    ),
    /* Regression: `{ let y = 1; let y = y }` lowers to
       `let y = 1 in let y = y in …`; small-step substitution must not
       capture the inner definition's `y` (found by the confluence
       property test). */
    test_case(
      "Stepper: module item rebinds same name",
      `Quick,
      () => {
        let prog = {|{ let y = 1; let y = y }|};
        let elaborated = elaborate(parse_exp(prog));
        let bigstep =
          Evaluator.evaluate_and_limit(
            ~env=Builtins.env_init,
            ~step_limit=1000,
            elaborated,
          );
        let smallstep =
          full_small_step_reduction(~step_limit=1000, elaborated);
        switch (bigstep, smallstep) {
        | (
            LimitedCompleted((bigstep_exp, _)),
            LimitedCompleted((smallstep_exp, _)),
          ) =>
          check(
            dhexp_typ,
            "small-step result matches big-step result",
            bigstep_exp,
            smallstep_exp,
          )
        /* A step limit on either side leaves no pair of results to compare. */
        | (StepLimitExceeded, _)
        | (_, StepLimitExceeded) =>
          Alcotest.fail("evaluation hit step limit")
        };
      },
    ),
    /* The value put into `w` mentions a `y` that is not the member (#2493/F53).
       Keep the export and name the free variable outside the module. */
    test_case(
      "Stepper: a module item does not capture a value's variable",
      `Quick,
      () => {
        let states = ref([]);
        let result =
          step_through(
            ~on_state=
              (exp, _) => {
                let shown = printed(exp);
                if (!List.mem(states^, shown, ~equal=String.equal)) {
                  states := [shown, ...states^];
                };
              },
            elaborate(
              parse_exp("(fun x -> { let y = 1; let w = x }.w == 1)(y)"),
            ),
          );
        check(string, "the outer y", "y == 1", printed(result));
        check(
          list(string),
          "every state reads as it means",
          [
            "(fun x -> { let y = 1; let w = x }.w == 1)(y)",
            "(let y' = y in { let y = 1; let w = y' }).w == 1",
            "y == 1",
          ],
          List.rev(states^),
        );
      },
    ),
    test_case(
      "Stepper: a renamed member is reached by its label",
      `Quick,
      () => {
        let result = src =>
          printed(
            step_through(
              ~on_state=(_, _) => (),
              elaborate(parse_exp(src)),
            ),
          );
        check(
          string,
          "in a tuple pattern, and under the signature",
          "(1, y, 1 + y)",
          result(
            "(fun x -> let m : { let y : Int; let w : Int; let u : Int } = { let (y, _) = (1, 2); let w = x; let u = y + x } in (m.y, m.w, m.u))(y)",
          ),
        );
        check(
          string,
          "a later member of the same name",
          "(2, y)",
          result(
            "(fun x -> let m = { let y = 1; let w = x; let y = y + 1 } in (m.y, m.w))(y)",
          ),
        );
        check(
          string,
          "a tuple pattern whose second binder has the next name",
          "(1, 2, (1, 2, y))",
          result(
            "(fun x -> let m = { let (y, y') = (1, 2); let u = (y, y', x) } in (m.y, m.y', m.u))(y)",
          ),
        );
      },
    ),
    /* The same program without the module wrapper. */
    test_case(
      "Stepper: nested let rebinds same name (no module)",
      `Quick,
      () => {
        let prog = {|let y = 1 in let y = y in y|};
        let elaborated = elaborate(parse_exp(prog));
        let bigstep =
          Evaluator.evaluate_and_limit(
            ~env=Builtins.env_init,
            ~step_limit=1000,
            elaborated,
          );
        let smallstep =
          full_small_step_reduction(~step_limit=1000, elaborated);
        switch (bigstep, smallstep) {
        | (
            LimitedCompleted((bigstep_exp, _)),
            LimitedCompleted((smallstep_exp, _)),
          ) =>
          check(
            dhexp_typ,
            "small-step result matches big-step result",
            bigstep_exp,
            smallstep_exp,
          )
        /* A step limit on either side leaves no pair of results to compare. */
        | (StepLimitExceeded, _)
        | (_, StepLimitExceeded) =>
          Alcotest.fail("evaluation hit step limit")
        };
      },
    ),
    steps_to_value(
      "Stepper: a polymorphic constructor from its expected type",
      "let e : poly a -> Option(a) = typfun a -> None in e@<Int>",
    ),
    steps_to_value(
      "Stepper: map on Option",
      {|let map : poly a, b -> (a -> b, Option(a)) -> Option(b) =
  typfun a, b -> fun (f, o) ->
    case o
    | None => None
    | Some(x) => Some(f(x))
    end in
map@<Int, String>(string_of_int, Some(3))|},
    ),
    steps_to_value(
      "Stepper: a polymorphic function inside another",
      {|let id : poly a -> a -> a = typfun a -> fun x -> x in
let twice : poly b -> b -> b = typfun b -> fun y -> id@<b>(id@<b>(y)) in
twice@<Int>(3)|},
    ),
    /* What is on offer is found again at each of its many steps. */
    steps_to_value(
      ~speed_level=`Slow,
      "Stepper: a program with each parameterized form",
      demo,
    ),
    steps_to_value(
      "Stepper: an implicit typfun around a module's constructors",
      {|module M = { type Opt(b) = + Non + Som(b); type IntOpt = Opt(Int) } in
type T = M.IntOpt in
let f : (a, T) -> M.Opt(a) = fun (x, t) -> case t | Non => Non | Som(_) => Som(x) end in
(f@<Bool>(true, Som(3)), f@<String>("s", Non))|},
    ),
    steps_to_value(
      "Stepper: a recursive family at an implicit element type",
      {|type Tree(b) = + Leaf + Node(Tree(b), b, Tree(b)) in
let mirror : Tree(a) -> Tree(a) = fun t ->
  case t
  | Leaf => Leaf
  | Node(l, x, r) => Node(mirror@<a>(r), x, mirror@<a>(l))
  end in
mirror@<Int>(Node(Leaf, 1, Node(Leaf, 2, Leaf)))|},
    ),
    steps_to_value(
      "Stepper: a signature's recursive member under an implicit typfun",
      {|let m : { type L(b) = + Nil + Cons(b, L(b)); let two : a -> L(a) } =
  { type L(b) = + Nil + Cons(b, L(b)); let two = fun x -> Cons(x, Cons(x, Nil)) } in
m.two@<Int>(4)|},
    ),
    no_marks_when_stepped(
      "Stepper: a parameterized recursive type is well kinded as printed",
      "type L(a) = + Nil + Cons(a, L(a)) in let l : L(Int) = Cons(5, Nil) in (l, 1 + 2)",
    ),
    /* A recursive function stands inside itself once unrolled, its type
       variable then under a binder of the same name. */
    no_marks_when_stepped(
      "Stepper: a parameter's type in an unrolled polymorphic function",
      "let id_all : poly a -> [a] -> [a] = typfun a -> fun l -> case l | [] => [] | h :: t => h :: id_all@<a>(t) end in id_all@<Int>([3])",
    ),
    no_marks_when_stepped(
      "Stepper: a constructor's type in an unrolled polymorphic function",
      "type L(a) = + Nil + Cons(a, L(a)) in let copy : poly a -> L(a) -> L(a) = typfun a -> fun l -> case l | Nil => Nil | Cons(h, t) => Cons(h, copy@<a>(t)) end in copy@<Int>(Cons(5, Nil))",
    ),
    no_marks_when_stepped(
      "Stepper: an unrolled function of two type variables",
      /* One recursive call suffices. The full suite also checks the
         constructors of a user-defined list at every step. */
      QuickAndSlow.is_quick_run
        ? "let map : poly a, b -> (a -> b, [a]) -> [b] = typfun a, b -> fun (f, l) -> case l | [] => [] | h :: t => f(h) :: map@<a, b>(f, t) end in map@<Int, String>(string_of_int, [5])"
        : "type L(a) = + Nil + Cons(a, L(a)) in let map : poly a, b -> (a -> b, L(a)) -> L(b) = typfun a, b -> fun (f, l) -> case l | Nil => Nil | Cons(h, t) => Cons(f(h), map@<a, b>(f, t)) end in map@<Int, String>(string_of_int, Cons(5, Nil))",
    ),
    /* 2892/F13: as above, and with the type written elsewhere. */
    no_marks_when_stepped(
      "An unrolled polymorphic function, annotated",
      "let f : poly A -> A -> Int -> Int = typfun A -> fun x -> fun n -> if n == 0 then 0 else f@<A>(x)(n - 1) in f@<Bool>(true)(3)",
    ),
    no_marks_when_stepped(
      "An unrolled polymorphic function, its parameter annotated",
      "let f = typfun A -> fun x : A -> fun n : Int -> if n == 0 then 0 else f@<A>(x)(n - 1) in f@<Bool>(true)(3)",
    ),
    no_marks_when_stepped(
      "A list literal's type in an unrolled polymorphic function",
      "let f : poly A -> A -> Int -> [A] = typfun A -> fun x -> fun n -> if n == 0 then [] else [x] @ f@<A>(x)(n - 1) in f@<Bool>(true)(2)",
    ),
    no_marks_when_stepped(
      "A constructor's type in an unrolled polymorphic function",
      "let f : poly A -> A -> Int -> (+ No + Yes(A)) = typfun A -> fun x -> fun n -> if n == 0 then Yes(x) else case f@<A>(x)(n - 1) | Yes(y) => Yes(y) | No => No end in f@<Bool>(true)(2)",
    ),
    no_marks_when_stepped(
      "Mutually recursive functions",
      "let (e, o) = (fun n -> if n == 0 then true else o(n - 1), fun n -> if n == 0 then false else e(n - 1)) in e(3)",
    ),
    no_marks_when_stepped(
      "Mutually recursive functions, annotated",
      "let (e, o) : (Int -> Bool, Int -> Bool) = (fun n -> if n == 0 then true else o(n - 1), fun n -> if n == 0 then false else e(n - 1)) in e(3)",
    ),
    /* 2892/F15: the type written on one function is the one it has. */
    no_marks_when_stepped(
      "Mutually recursive functions, each annotated",
      "let (e : Int -> ?, o : Int -> Bool) = (fun n -> if n == 0 then true else o(n - 1), fun n -> if n == 0 then false else e(n - 1)) in e(3)",
    ),
    /* 2892/F14: the parentheses change nothing. */
    no_marks_when_stepped(
      "A recursive function with its type in parentheses",
      "let (f : Int -> ?) = fun n -> if n == 0 then 0 else f(n - 1) in f(2)",
    ),
    /* Beside an alias of its name, a binder is renamed when the program is
       elaborated; a step then puts it under another so renamed. */
    no_marks_when_stepped(
      "Stepper: a function under a binder renamed as its own was",
      "type a = Int in let k : poly a, b -> a -> b -> a = typfun a, b -> fun x -> fun y -> x in let once : poly b, a -> b -> a -> b = typfun b, a -> fun x -> fun y -> k@<b, a>(x)(y) in once@<Int, Bool>(3)(true)",
    ),
    /* 2892/F16: the same for the type that a list carries. */
    no_marks_when_stepped(
      "Stepper: a list under a binder renamed as its own was",
      "type a = Int in let k : poly a, b -> a -> b -> [a] = typfun a, b -> fun x -> fun y -> [x] in let once : poly b, a -> b -> a -> [b] = typfun b, a -> fun x -> fun y -> k@<b, a>(x)(y) in once@<Int, Bool>(3)(true)",
    ),
    no_marks_when_stepped(
      "Stepper: a cons under a binder renamed as its own was",
      "type a = Int in let k : poly a, b -> a -> b -> [a] = typfun a, b -> fun x -> fun y -> x :: [] in let once : poly b, a -> b -> a -> [b] = typfun b, a -> fun x -> fun y -> k@<b, a>(x)(y) in once@<Int, Bool>(3)(true)",
    ),
    no_marks_when_stepped(
      "Stepper: an append under a binder renamed as its own was",
      "type a = Int in let k : poly a, b -> [a] -> b -> [a] = typfun a, b -> fun x -> fun y -> x @ x in let once : poly b, a -> b -> a -> [b] = typfun b, a -> fun x -> fun y -> k@<b, a>([x])(y) in once@<Int, Bool>(3)(true)",
    ),
    no_marks_when_stepped(
      "Stepper: two binders, each renamed as one around them was",
      "type a = Int in type b = Bool in let k : poly a, b -> (a, b) -> a = typfun a, b -> fun (x, y) -> (x : a) in let swap : poly b, a -> (a, b) -> a = typfun b, a -> fun (x, y) -> k@<a, b>((x, y)) in swap@<Int, Bool>((true, 3))",
    ),
    no_marks_when_stepped(
      "Stepper: a renamed binder of a function that calls itself",
      "type a = Int in let id_all : poly a -> [a] -> [a] = typfun a -> fun l -> case l | [] => [] | h :: t => h :: id_all@<a>(t) end in id_all@<Bool>([true, false])",
    ),
    /* The type stored on a constructor in a pattern is renamed too. */
    no_marks_when_stepped(
      "Stepper: a constructor pattern under a binder renamed as its own was",
      "type a = Int in let or_else : poly a -> (Option(a), a) -> a = typfun a -> fun (o, d) -> case o | Some(x) => x | None => d end in let same : poly a -> a -> a = typfun a -> fun x -> or_else@<a>((Some(x), x)) in same@<Bool>(true)",
    ),
    no_marks_when_stepped(
      "Stepper: a constructor pattern of a renamed function that calls itself",
      "type a = Int in type L(x) = + Nil + Cons(x, L(x)) in let copy : poly a -> L(a) -> L(a) = typfun a -> fun l -> case l | Nil => Nil | Cons(h, t) => Cons(h, copy@<a>(t)) end in copy@<Bool>(Cons(true, Nil))",
    ),
    /* 2254/F207: only the inner binder is renamed. A type of the outer one,
       still called `a`, is not a use of the inner one. */
    no_marks_when_stepped(
      "Stepper: a constructor and its pattern at the outer of two types of one name",
      "let f = typfun a -> fun (x : a) -> typfun a -> fun (y : a) -> case Some(x) | Some(z) => (z, y) | None => (x, y) end in f@<Int>(1)@<Bool>(true)",
    ),
    no_marks_when_stepped(
      "Stepper: a constructor at the outer of two types of one name, annotated",
      "let f : poly a -> a -> (poly b -> b -> Option(a)) = typfun a -> fun x -> typfun a -> fun y -> Some(x) in f@<Int>(1)@<Bool>(true)",
    ),
    no_marks_when_stepped(
      "Stepper: a function of the outer of two types of one name",
      "let f : poly a -> a -> (poly b -> b -> (a -> a)) = typfun a -> fun x -> typfun a -> fun y -> fun z -> z in f@<Int>(1)@<Bool>(true)(2)",
    ),
    /* The annotation's `a` is renamed, so the `a` in it and in the definition is
       the outer one, and none that the `typfun` calls otherwise. */
    no_marks_when_stepped(
      "Stepper: an alias of the outer of two types of one name, annotated",
      "let f : poly b -> b -> Bool = typfun a -> fun x -> (type b = a in (let g : poly a -> a -> Option(b) = typfun a -> fun y -> Some(x) in case g@<Int>(1) | Some(z) => true | None => true end)) in f@<Int>(1)",
    ),
    no_marks_when_stepped(
      "A parameter's type at the outer of two type variables of one name",
      "(typfun A -> fun k : ((A -> Int) -> Int) -> typfun A -> k(fun y -> 0))@<Bool>(fun g -> g(true))@<Int>",
    ),
    no_marks_when_stepped(
      "A list literal's type at the outer of two type variables of one name",
      "(typfun A -> fun x : A -> typfun A -> fun y : A -> ([x], [y]))@<Int>(1)@<Bool>(true)",
    ),
    no_marks_when_stepped(
      "A constructor and its pattern at the outer of two type variables of one name",
      "(typfun A -> fun x : (+ No + Yes(A)) -> typfun A -> fun y : A -> case x | Yes(z) => (Yes(z) : (+ No + Yes(?)), y) | No => (No : (+ No + Yes(?)), y) end)@<Int>(Yes(1))@<Bool>(true)",
    ),
    no_marks_when_stepped(
      "Stepper: a written recursive type function",
      "type T = rec R -> rec S -> abs a -> + Leaf + One(a, R(a)) + Two(a, S(a)) in let x : T(Int) = One(1, Two(2, Leaf)) in case x | One(m, Two(n, Leaf)) => m + n | _ => 0 end",
    ),
    /* #2331: a `stop` filter directly around a redex made
       EvaluatorStep.persist raise "exp_idx: e1 not found in e2", crashing
       the stepper. Every step offered along the way must persist and
       refresh back to itself. */
    test_case(
      "Steps under a stop filter persist and refresh (#2331)", `Quick, () => {
      check(
        dhexp_typ,
        "fac(3) = 12",
        parse_exp("12"),
        step_through(
          ~on_state=
            (exp, steps) =>
              List.iter(steps, ~f=check_refreshes_to_itself(exp)),
          stop_fac_program("fac(3)"),
        ),
      )
    }),
    /* `nth_exp` must invert `exp_idx` for every subexpression, including
       equal-up-to-wrapper occurrences (siblings, and a `stop` filter
       directly around a redex, #2331). Checked on every state along the
       evaluation of a program with a `stop` filter. */
    test_case(
      "nth_exp inverts exp_idx on every subexpression (#2331)",
      `Quick,
      () => {
        let check_all = (e: Exp.t) => {
          let subs = ref([]);
          let _ =
            Exp.map_term(
              ~f_exp=
                (cont, sub) => {
                  subs := [sub, ...subs^];
                  cont(sub);
                },
              e,
            );
          /* One check for all: each is logged, which took most of the time. */
          check(
            list(string),
            "subexpressions that nth_exp (exp_idx sub e) does not return",
            [],
            List.filter(subs^, ~f=sub =>
              switch (ProofHacks.nth_exp(sub, ProofHacks.exp_idx(sub, e), e)) {
              | Some(found) =>
                !Id.equal(Exp.rep_id(found), Exp.rep_id(sub))
              | None => true
              }
            )
            |> List.map(~f=Exp.show),
          );
        };
        let _ =
          step_through(
            ~on_state=(exp, _) => check_all(exp),
            /* Two equal siblings, each with a stop directly around it.
               Every state costs two tree walks per subexpression. */
            QuickAndSlow.is_quick_run
              ? elaborate(
                  parse_exp(
                    "(debug stop($e) in 1 + 2) + (debug stop($e) in 1 + 2)",
                  ),
                )
              : stop_fac_program("fac(3) + fac(3)"),
          );
        ();
      },
    ),
    /* Issue #2790: substituting into a mismatched annotation leaves the
       copied term under an Asc wrapper that equals it up to ascriptions.
       Every offered step must still persist and refresh to itself. */
    test_case(
      "Steps inside a substituted ascription persist",
      `Quick,
      () => {
        let exp = elaborate(parse_exp("let x : Bool = 1 + 1 in x"));
        let exp =
          switch (
            List.find(
              ~f=
                (step: EvaluatorStep.step) =>
                  Poly.equal(
                    EvaluatorStep.get_step_kind(step),
                    LetBind(["x"]),
                  ),
              offered_steps(exp),
            )
            |> Option.bind(~f=EvaluatorStep.take_step)
          ) {
          | Some(exp) => exp
          | None => fail("expected a LetBind(x) step")
          };
        let steps = offered_steps(exp);
        check(bool, "steps are offered", false, List.is_empty(steps));
        List.iter(steps, ~f=check_refreshes_to_itself(exp));
      },
    ),
    /* It casts its argument, which is no step that is shown. A type application is
       one step of [all], those that are not shown among them. */
    test_case("the steps of a constructor called by a name", `Quick, () =>
      List.iter(
        [
          (
            "type T = + C(Int) in let f = C in f(1)",
            false,
            [Transition.LetBind(["f"])],
          ),
          (
            "let x : poly a -> Option(a) = None in x@<Int>",
            true,
            [LetBind(["x"]), TypFunAp(["a"])],
          ),
          (
            "let f : poly a -> a -> Option(a) = Some in f@<Int>(1)",
            false,
            [LetBind(["f"]), TypFunAp(["a"])],
          ),
          (
            "let f : poly a -> a -> Option(a) = Some in f@<Int>",
            true,
            [LetBind(["f"]), TypFunAp(["a"])],
          ),
        ],
        ~f=((src, all, expected)) => {
          let shown = ref([]);
          let on_state = (_, steps) =>
            switch (steps) {
            | [step, ..._] =>
              let kind = EvaluatorStep.get_step_kind(step);
              if (all
                  || !
                       Transition.should_hide_step_kind(
                         ~settings=CoreSettings.on.evaluation,
                         kind,
                       )) {
                shown := [Transition.show_step_kind(kind), ...shown^];
              };
            | [] => ()
            };
          ignore(
            step_through(~on_state, elaborate(AtOnce.exp(src))): Exp.t,
          );
          check(
            list(string),
            src,
            List.map(expected, ~f=Transition.show_step_kind),
            List.rev(shown^),
          );
        },
      )
    ),
    /* The stepper runs the builtins by substituting env_init into the
       program (StepperView.calculate). A builtin's own calls to other
       builtins must go in with it, out of reach of the user's bindings
       (issue 2685). */
    test_case(
      "slice steps to its value under a user's drop",
      `Quick,
      () => {
        let program =
          elaborate(
            parse_exp(
              {|let drop = fun (xs, n) -> xs in slice(1, 2, [10, 20])|},
            ),
          )
          |> Substitution.in_exp(Builtins.env_init)
          |> Exp.replace_all_ids;
        check(
          testable_exp(),
          "final state",
          parse_exp("[20]"),
          step_through(~on_state=(_, _) => (), program),
        );
      },
    ),
    /* exp_idx and nth_exp must stay inverse on nested occurrences: in
       `(1 : Int) : Int`, both ascriptions, the parentheses and the literal
       all equal `1` up to ascriptions, and are indexed in pre-order. */
    test_case(
      "exp_idx and nth_exp round-trip on nested ascriptions",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        let literal = Exp.int(1);
        let inner = Exp.asc(literal, Typ.int());
        let parens = Exp.parens(inner);
        let root = Exp.asc(parens, Typ.int());
        let pre_order = [root, parens, inner, literal];
        let nth_id = i =>
          ProofHacks.nth_exp(literal, i, root)
          |> Option.map(~f=Language.Exp.rep_id);
        List.iteri(
          pre_order,
          ~f=(i, node) => {
            check(int, "exp_idx", i, ProofHacks.exp_idx(node, root));
            check(
              option(id_testable),
              "nth_exp returns the same node",
              Some(Language.Exp.rep_id(node)),
              nth_id(i),
            );
          },
        );
        check(
          option(id_testable),
          "there are no other occurrences",
          None,
          nth_id(List.length(pre_order)),
        );
      },
    ),
    /* 2782/F143: an argument that had yet to run was cast, and the cast went into
       its branches, without end. */
    test_case(
      "Stepping a labeled function called through ? on if/let terminates",
      `Quick,
      () => {
      List.iter(
        [
          "let sub = fun (a=x : Int, b=y : Int) -> x - y in let g : ? = sub in g(if true then (a=10, b=3) else (a=0, b=0))",
          "let sub = fun (a=x : Int, b=y : Int) -> x - y in let g : ? = sub in g(let p = (a=10, b=3) in p)",
          "let sub = fun (a=x : Int, b=y : Int) -> x - y in sub(b=_, a=5)(1)",
          "let sub = fun (a=x : Int, b=y : Int) -> x - y in let g : Int -> Int = sub(_, 3) in g(10)",
        ],
        ~f=src => {
          let expected =
            switch (src) {
            | s when String.is_substring(s, ~substring="a=5") => "4"
            | _ => "7"
            };
          check(
            dhexp_typ,
            src,
            parse_exp(expected),
            step_through(
              ~on_state=(_, _) => (),
              elaborate(parse_exp(src)),
            ),
          );
        },
      )
    }),
    /* AscriptionAp must not auto-step ahead of an unevaluated callee:
       evaluating the callee first preserves nullary-constructor cast failures
       and parameter casts pushed into functions. */
    test_case(
      "Stepping an ascribed unevaluated callee matches whole evaluation",
      `Quick,
      () =>
      List.iter(
        [
          "type T = + N in let id = fun y -> y in ((id(N)) : Int -> Int)(1)",
          "let id = fun y -> y in ((id(fun (a=x : Int) -> x)) : Int -> Int)(1)",
        ],
        ~f=src =>
        check(dhexp_typ, src, parse_and_evaluate(src), step_to_value(src))
      )
    ),
    /* The steps of a `case` are not shown, so they are taken without asking. */
    test_case(
      "A case is matched only once its scrutinee has a value", `Quick, () =>
      List.iter(
        [
          ("case 1 + 1 | x => fun y -> x end", "fun y -> 2"),
          (
            "case [1 + 1] | [x] => fun y -> x | _ => fun y -> 0 end",
            "fun y -> 2",
          ),
          ("case (1 + 1, 2) | (x, z) => fun y -> x end", "fun y -> 2"),
        ],
        ~f=((src, expected)) =>
        check(
          dhexp_typ,
          src,
          parse_exp(expected),
          step_through(~on_state=(_, _) => (), elaborate(parse_exp(src))),
        )
      )
    ),
    test_case(
      "A derivation term reads the variables that it quotes", `Quick, () =>
      List.iter(
        [
          (
            "let $x = of_alfa_exp 2 end in of_alfa_exp $x + 1 end",
            "of_alfa_exp 2 + 1 end",
          ),
          (
            "let $t = of_alfa_typ Num end in of_alfa_exp fun x : $t -> x end",
            "of_alfa_exp fun x:Num -> x end",
          ),
          (
            "let $x = of_alfa_exp 2 end in (fun $y -> of_alfa_exp $x + $y end)(of_alfa_exp $x end)",
            "of_alfa_exp 2 + 2 end",
          ),
          (
            "let $p = of_alfa_pat x end in of_alfa_exp fun $p -> x end",
            "of_alfa_exp fun x -> x end",
          ),
          (
            "let $a = of_alfa_tpat a end in of_alfa_typ rec $a -> Num end",
            "of_alfa_typ rec a -> Num end",
          ),
          /* A term of another sort, a value that is no term, and no value. */
          (
            "let $t = of_alfa_typ Num end in of_alfa_exp $t + 1 end",
            "of_alfa_exp Error: Abbreviation not a drv term + 1 end",
          ),
          (
            "let $x = 3 in of_alfa_exp $x + 1 end",
            "of_alfa_exp Error: Abbreviation not a drv term + 1 end",
          ),
          (
            "of_alfa_exp $x + 1 end",
            "of_alfa_exp Error: Abbreviation not found + 1 end",
          ),
          /* In a term that is malformed, the parts are read too: those of a binder
             as type patterns, as `$a` is. */
          (
            "let $a = of_alfa_tpat a end in of_alfa_typ rec $a is Num end",
            "of_alfa_typ rec a is Num -> ? end",
          ),
          (
            "let $p = of_prop Truth end in of_prop $p $p end",
            "of_prop Truth Truth end",
          ),
          /* The variable that has no definition is what is not found. */
          (
            "let $x = $u in of_alfa_exp $x + 1 end",
            "of_alfa_exp Error: Abbreviation not found + 1 end",
          ),
          /* Also inside a function. An ordinary variable without a definition
             is not named there, as it would look like the derivation's. */
          (
            "let $x = $u in fun z -> of_alfa_exp $x + 1 end",
            "fun z:? -> of_alfa_exp $u + 1 end",
          ),
          (
            "let $x = y in fun z -> of_alfa_exp $x + 1 end",
            "fun z:? -> of_alfa_exp Error: Abbreviation not found + 1 end",
          ),
          (
            "let $x = y in (fun z -> of_alfa_exp fun y -> $x end)",
            "fun z:? -> of_alfa_exp fun y -> Error: Abbreviation not found end",
          ),
          /* The stepper renames the inner `$x`. */
          (
            "let $x = of_alfa_exp 2 end in let $x = y in fun z -> of_alfa_exp $x + 1 end",
            "fun z:? -> of_alfa_exp Error: Abbreviation not found + 1 end",
          ),
          (
            "let $x = y in (fun z -> of_alfa_exp $x + 1 end)(1)",
            "of_alfa_exp Error: Abbreviation not found + 1 end",
          ),
          /* An annotation on the name changes nothing. */
          (
            "let $x : ALFAExp = y in of_alfa_exp $x + 1 end",
            "of_alfa_exp Error: Abbreviation not found + 1 end",
          ),
          (
            "let $x : ALFAExp = $u in of_alfa_exp $x + 1 end",
            "of_alfa_exp Error: Abbreviation not found + 1 end",
          ),
          (
            "let $x : ALFAExp = of_alfa_exp 2 end in of_alfa_exp $x + 1 end",
            "of_alfa_exp 2 + 1 end",
          ),
          (
            "let $x : Int = of_alfa_exp 2 end in of_alfa_exp $x + 1 end",
            "of_alfa_exp Error: Abbreviation not a drv term + 1 end",
          ),
        ],
        ~f=((src, expected)) => {
          let elaborated = elaborate(parse_exp(src));
          let evaluated = evaluate(elaborated);
          /* As text, since no program is written with these errors. */
          check(string, src, expected, Test_Menhir.print_exp(evaluated));
          check(
            dhexp_typ,
            src,
            evaluated,
            step_through(~on_state=(_, _) => (), elaborated),
          );
        },
      )
    ),
    /* Otherwise the unfinished definition is no derivation term, for good. */
    test_case(
      "Steps in a module remain available and only values enter quotations",
      `Quick,
      () => {
        let rec go = (choose, fuel, exp) =>
          switch (fuel > 0 ? single_step(~choose, exp) : None) {
          | Some(exp) => go(choose, fuel - 1, exp)
          | None => exp
          };
        List.iter(
          [
            (
              "let $x = if true then of_alfa_exp 2 end else of_alfa_exp 3 end in of_alfa_exp $x + 1 end",
              "of_alfa_exp 2 + 1 end",
            ),
            (
              "(fun $x -> of_alfa_exp $x + 1 end)(if true then of_alfa_exp 2 end else of_alfa_exp 3 end)",
              "of_alfa_exp 2 + 1 end",
            ),
            (
              "let f = fun $x -> of_alfa_exp $x + 1 end in f(f(of_alfa_exp 2 end))",
              "of_alfa_exp 2 + 1 + 1 end",
            ),
            (
              "case (if true then of_alfa_exp 2 end else of_alfa_exp 3 end) | $x => of_alfa_exp $x + 1 end end",
              "of_alfa_exp 2 + 1 end",
            ),
            (
              "{ let $x = if true then of_alfa_exp 2 end else of_alfa_exp 3 end; let y = of_alfa_exp $x + 1 end }",
              "{ let $x = of_alfa_exp 2 end; let y = of_alfa_exp 2 + 1 end }",
            ),
            (
              "{ let n = 2; let $x = if true then of_alfa_exp 2 end else of_alfa_exp 3 end; module M = { let y = of_alfa_exp $x + 1 end } }.M.y",
              "of_alfa_exp 2 + 1 end",
            ),
            ({|{ let x = 1 + 1; let ? = 0 }|}, {|{ let x = 2; let ? = 0 }|}),
            (
              {|{ let x = 1 + 1; let y = 1 + 1; let ? = 1 }|},
              {|{ let x = 2; let y = 2; let ? = 1 }|},
            ),
            /* What does not quote it can be bound before. */
            ("let $x = of_alfa_exp 2 end in 1 + 1", "2"),
          ],
          ~f=((src, expected)) => {
            let elaborated = elaborate(parse_exp(src));
            check(
              dhexp_typ,
              src,
              parse_exp(expected),
              evaluate(elaborated),
            );
            List.iter([List.hd, List.last], ~f=choose =>
              check(
                dhexp_typ,
                src,
                parse_exp(expected),
                go(choose, 100, elaborated),
              )
            );
          },
        );
      },
    ),
    test_case(
      "A step waits before quoting or discarding an unfinished expression",
      `Quick,
      () => {
        /* With the step of a `case` shown, as a hidden one waits anyway. */
        let settings = {
          ...CoreSettings.on,
          evaluation: {
            ...CoreSettings.on.evaluation,
            show_case_steps: true,
          },
        };
        /* Past the steps that are taken without asking, such as the one that
           removes the parentheses around a function. */
        let rec first_choice = exp =>
          switch (EvaluatorStep.get_status(~settings, exp, Environment.empty)) {
          | AvailableSteps(steps) => steps
          | AutoStep(step) =>
            switch (EvaluatorStep.take_step(step)) {
            | Some(exp) => first_choice(exp)
            | None => fail("take_step failed")
            }
          };
        let offers = (kind, src) =>
          elaborate(parse_exp(src))
          |> first_choice
          |> List.exists(~f=step =>
               String.equal(
                 Transition.show_step_kind(
                   EvaluatorStep.get_step_kind(step),
                 ),
                 Transition.show_step_kind(kind),
               )
             );
        List.iter(
          [
            (Transition.LetBind(["$x"]), "let $x = 1 + 1 in 2", true),
            (ModuleBind(["$x"]), "{ let $x = 1 + 1; let y = 2 }", true),
            (ModuleDiscardExp, "{ 1 + 1; let y = 2 }", false),
            (
              ModuleBind(["$x"]),
              "{ let $x = 1 + 1; let y = of_alfa_exp $x end }",
              false,
            ),
            (
              ModuleBind(["$x"]),
              "{ let $x = 1 + 1; let $x = of_alfa_exp 2 end; let y = of_alfa_exp $x end }",
              true,
            ),
            (LetBind(["$x"]), "let $x = 1 + 1 in of_alfa_exp $x end", false),
            (CaseApply(["$x"]), "case 1 + 1 | $x => 2 end", true),
            (
              CaseApply(["$x"]),
              "case 1 + 1 | $x => of_alfa_exp $x end end",
              false,
            ),
            (
              CaseApply(["$x"]),
              "case [1 + 1] | [] => 2 | [$x] => of_alfa_exp $x end end",
              false,
            ),
            (FunAp(["$x"]), "(fun $x -> 2)(1 + 1)", true),
            (FunAp(["$x"]), "(fun $x -> of_alfa_exp $x end)(1 + 1)", false),
            /* What is quoted here is the inner `$x`. */
            (
              LetBind(["$x"]),
              "let $x = 1 + 1 in let $x = of_alfa_exp 2 end in of_alfa_exp $x end",
              true,
            ),
          ],
          ~f=((kind, src, expected)) =>
          check(bool, src, expected, offers(kind, src))
        );
      },
    ),
    test_case(
      "A name annotated with the type of derivation terms can be quoted",
      `Quick,
      () =>
      List.iter(
        [
          "let $x : ALFAExp = of_alfa_exp 2 end in of_alfa_exp $x + 1 end",
          "(fun $x : ALFAExp -> of_alfa_exp $x + 1 end)(of_alfa_exp 2 end)",
          "type T = ALFAExp in let $x : T = of_alfa_exp 2 end in of_alfa_exp $x + 1 end",
          "let ($x, y) : (ALFAExp, Int) = (of_alfa_exp 2 end, 1) in of_alfa_exp $x + 1 end",
          "let $x : ? = of_alfa_exp 2 end in of_alfa_exp $x + 1 end",
        ],
        ~f=src => {
          let (info_map, elaborated) =
            Statics.mk(
              CoreSettings.on,
              Builtins.ctx_init(Some(Int)),
              parse_exp(src),
            );
          check(
            int,
            src ++ ": static errors",
            0,
            List.length(Statics.Map.error_ids(info_map)),
          );
          let expected = parse_exp("of_alfa_exp 2 + 1 end");
          check(dhexp_typ, src, expected, evaluate(elaborated));
          check(
            dhexp_typ,
            src,
            expected,
            step_through(~on_state=(_, _) => (), elaborated),
          );
        },
      )
    ),
    test_case(
      "a theorem doesn't hide a variable of its name",
      `Quick,
      () => {
        let program = "let t = 5 in theorem t = 1 == 1 in t + 1";
        check(
          step_limited,
          program,
          LimitedCompleted((
            IdTagged.FreshGrammar.Exp.int(6),
            EvaluatorState.empty,
          )),
          full_small_step_reduction(elaborate(parse_exp(program))),
        );
      },
    ),
  ],
);
