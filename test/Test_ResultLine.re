open Alcotest;
open Language;
open Poly;
module M = Web.EvalResult.Model;

/* the results' status line and the ⇓ drawer show the last finished run,
   and keep it while the next one goes */
let settles = () => {
  let settle = M.settle(~last_expression=None, ~targets=Sample.no_targets);
  let v = Exp.fresh(EmptyHole);
  let ok: ProgramResult.t(ProgramResult.inner) =
    ResultOk({
      result: v,
      state: EvaluatorState.empty,
    });
  let fail: ProgramResult.t(ProgramResult.inner) = ResultFail(Timeout);
  let pending: ProgramResult.t(ProgramResult.inner) = ProgramResult.evaluating;
  let probes = Sample.Map.empty;
  let outcome = (s: option(M.settled)) =>
    Option.map(s, ~f=(s: M.settled) => s.outcome);
  check(bool, "before any run", true, settle(None, pending, probes) == None);
  let s = settle(None, ok, probes);
  check(bool, "its value", true, outcome(s) == Some(Ok(v)));
  check(bool, "kept while one runs", true, settle(s, pending, probes) == s);
  let s = settle(s, fail, probes);
  check(
    bool,
    "a failure",
    true,
    outcome(s) == Some(Error(ProgramResult.Timeout)),
  );
  check(bool, "kept while one runs", true, settle(s, pending, probes) == s);
};

/* a load can run the stand-in elaboration statics make while dynamics
   are off; that's no run of the program, so it never settles */
let placeholder = () => {
  let term = Exp.fresh(EmptyHole);
  let elab = (settings: CoreSettings.t) =>
    Haz3lcore.CachedStatics.init_from_term(
      ~settings,
      ~is_dynamic_term=false,
      term,
    ).
      elaborated;
  check(
    bool,
    "dynamics and elaboration off",
    true,
    Haz3lcore.CachedStatics.is_placeholder(
      elab({
        ...CoreSettings.on,
        dynamics: false,
        elaborate: false,
      }),
    ),
  );
  check(
    bool,
    "statics off",
    true,
    Haz3lcore.CachedStatics.is_placeholder(
      elab({
        ...CoreSettings.on,
        statics: false,
      }),
    ),
  );
  check(
    bool,
    "a real elaboration",
    false,
    Haz3lcore.CachedStatics.is_placeholder(elab(CoreSettings.on)),
  );
};

/* A slide saved with the old stepper still opens its program. The
   same saved cell in an exercise keeps the stepper. */
let restored = () => {
  module Cell = Web.CellEditor.Model;
  let cell = Test_ProofDrawers.cell("let x = 2 in x + 1");
  let stepped =
    Web.EvalResult.Update.update(
      ~settings=Web.Settings.Model.init,
      ToggleStepper,
      cell.result,
    );
  let saved =
    Cell.persist({
      ...cell,
      result: stepped.model,
    });
  let restore = on => Test_ProofDrawers.calc(~on, Cell.unpersist(saved));
  let has_stepper = (c: Cell.t) =>
    switch (c.result.display) {
    | Stepper(_) => true
    | Evaluation(_) => false
    };
  let slide = restore(true);
  check(string, "source", Cell.to_string(cell), Cell.to_string(slide));
  check(bool, "slide", false, has_stepper(slide));
  check(bool, "exercise", true, has_stepper(restore(false)));
};

let run = (~on=true, ~pending=false, ce) =>
  Web.CellEditor.Update.calculate(
    ~settings=CoreSettings.on,
    ~drawers=true,
    ~tail_probe=on,
    ~is_edited=true,
    ~statics_mode=Force,
    ~queue_worker=
      pending ? Some(_ => Web.WorkerClient.new_request_id()) : None,
    ~stitch=Fn.id,
    ce,
  );
let stopped = ({ editor, result }: Web.CellEditor.Model.t) =>
  M.stopped(~tail=editor.editor.state.zipper.refractors.tail_target, result)
  != None;

/* `let (a, b) = ? in a` stops before its last line, and `1 + 2` does not:
   not even while it runs for the first time after an edit gave it a new last
   expression, or after its drawer was off. */
let stops = () => {
  let first = run(Test_ProofDrawers.cell("1"));
  let current = Test_ProofDrawers.cell("1 + 2");
  let edit = {
    ...first,
    editor: current.editor,
  };
  check(
    bool,
    "a new last expression",
    false,
    stopped(run(~pending=true, edit)),
  );
  let done_ = run(edit);
  check(bool, "it ran", false, stopped(done_));
  check(
    bool,
    "its drawer back on",
    false,
    stopped(run(~pending=true, run(~on=false, done_))),
  );
  check(
    bool,
    "stopped",
    true,
    stopped(run(Test_ProofDrawers.cell("let (a, b) = ? in a"))),
  );
};

let bar = (~running=false, msg, result: M.t) =>
  List.iter(
    [true, false],
    ~f=tail => {
      let html =
        Web.EvalResult.View.dynamics(~proofs=[], ~tail, result)
        |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn
        |> Virtual_dom_test_helpers.Node_helpers.to_string_html;
      check(
        bool,
        msg ++ " in " ++ html,
        true,
        String.is_substring(html, ~substring=msg),
      );
      check(
        bool,
        "dimmed",
        running,
        String.is_substring(html, ~substring="running"),
      );
    },
  );
/* A value returned by the last expression can itself contain an
   unfinished binding. Only a binding before that expression stops it. */
let last_line = (src, reached, ()) => {
  let check_run = on => {
    let ce = run(~on, Test_ProofDrawers.cell(src));
    let last =
      Option.value_exn(
        Haz3lcore.AutoProbePerform.tail_id(ce.editor.editor.syntax),
      );
    if (on) {
      check(
        bool,
        "last line sampled: " ++ src,
        reached,
        Id.Map.mem(M.dynamics(ce.result), last),
      );
      check(bool, "drawer reports the stop: " ++ src, !reached, stopped(ce));
    };
    bar(reached ? "Ran" : "Stopped early", ce.result);
  };
  List.iter([true, false], ~f=check_run);
};

/* A failing match inside the final expression does not prevent entry to it. */
let reaches_tail = ((body, inside)) => {
  let binding = "let (a,b) = ? in " ++ body;
  last_line(inside ? "(" ++ binding ++ ")" : binding, inside, ());
  true;
};

let tests = (
  "ResultLine",
  [
    test_case(
      "a call on the last line can return a stuck binding",
      `Quick,
      last_line("let f = fun _ -> let (a,b) = ? in a in f(1)", true),
    ),
    test_case(
      "a parenthesized binding is itself the last expression",
      `Quick,
      last_line("(let (a,b) = ? in a)", true),
    ),
    test_case(
      "a stuck binding before a call really stops it",
      `Quick,
      last_line("let f = fun x -> x in let (a,b) = ? in f(1)", false),
    ),
    test_case("ran", `Quick, () =>
      bar("Ran", Test_ProofDrawers.cell("1 + 2").result)
    ),
    test_case("stopped with either switch position", `Quick, () =>
      bar(
        "Stopped early",
        Test_ProofDrawers.cell("let (a, b) = ? in a").result,
      )
    ),
    test_case(
      "failed",
      `Quick,
      () => {
        let error = ProgramResult.UnknownException("worker failed");
        bar(
          "worker failed",
          {
            ...M.init,
            result: OldValue(ResultFail(error)),
            settled:
              M.settle(
                None,
                ResultFail(error),
                ~last_expression=None,
                ~targets=Sample.no_targets,
                Sample.Map.empty,
              ),
          },
        );
      },
    ),
    test_case(
      "pending and retaining the previous outcome",
      `Quick,
      () => {
        bar(~running=true, "Running", M.init);
        let previous = Test_ProofDrawers.cell("let (a, b) = ? in a").result;
        bar(
          ~running=true,
          "Stopped early",
          {
            ...previous,
            result: OldValue(ProgramResult.evaluating),
          },
        );
      },
    ),
    test_case("stopping early", `Quick, stops),
    test_case("restoring a stepper", `Quick, restored),
    test_case("the last finished run", `Quick, settles),
    test_case("the stand-in elaboration", `Quick, placeholder),
  ]
  @ QuickAndSlow.law(
      ~count=24,
      "the status follows entry to the last expression with or without probes",
      QCheck.(pair(Test_RoundtripFuzz.drawer_programs, bool)),
      reaches_tail,
    ),
);
