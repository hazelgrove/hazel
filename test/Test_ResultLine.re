open Alcotest;
open Language;
open Poly;
module M = Web.EvalResult.Model;

/* the results' status line and the ⇓ drawer show the last finished run,
   and keep it while the next one goes */
let settles = () => {
  let settle = M.settle(~targets=Sample.no_targets);
  let v = Exp.fresh(EmptyHole);
  let ok: ProgramResult.t(Exp.t) = ResultOk(v);
  let fail: ProgramResult.t(Exp.t) = ResultFail(Timeout);
  let pending: ProgramResult.t(Exp.t) = ProgramResult.evaluating;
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

/* `let (a, b) = ? in a` stops before its last line, and `1 + 2` does not:
   not even while it runs for the first time after an edit gave it a new last
   expression, or after its drawer was off. */
let stops = () => {
  open Test_UndoDuringRun;
  let stopped = page => {
    let { editor, result }: Web.CellEditor.Model.t = cell(page);
    M.stopped(~tail=editor.editor.state.zipper.refractors.tail_target, result)
    != None;
  };
  let settled = (page, finish) => {
    refresh(page);
    finish();
  };
  let toggle: Web.Page.Update.t = Globals(Set(TailProbe));
  with_page((page, ~run as _, ~finish) => {
    type_(page, "1");
    settled(page, finish);
    type_(page, "+2");
    refresh(page);
    check(bool, "a new last expression", false, stopped(page));
    finish();
    check(bool, "it ran", false, stopped(page));
    act(page, toggle);
    finish();
    act(page, toggle);
    check(bool, "its drawer back on", false, stopped(page));
  });
  with_page((page, ~run as _, ~finish) => {
    type_(page, "let (a, b) = ? in a");
    settled(page, finish);
    check(bool, "stopped", true, stopped(page));
  });
};

let bar = (~running=false, msg, result: M.t) =>
  List.iter(
    [true, false],
    ~f=tail => {
      let html =
        Web.EvalResult.View.dynamics(~tail, result) |> Test_ProjectorView.html;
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
let tests = (
  "ResultLine",
  [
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
  ],
);
