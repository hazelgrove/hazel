open Alcotest;
open Language;
open Poly;
module M = Web.EvalResult.Model;

/* the results' status line and the ⇓ drawer show the last finished run,
   and keep it while the next one goes */
let settles = () => {
  let v = Exp.fresh(EmptyHole);
  let ok: ProgramResult.t(Exp.t) = ResultOk(v);
  let fail: ProgramResult.t(Exp.t) = ResultFail(Timeout);
  let pending: ProgramResult.t(Exp.t) = ProgramResult.evaluating;
  let probes = Sample.Map.empty;
  let failed = (s: option(M.settled)) =>
    Option.map(s, ~f=(s: M.settled) => s.failed);
  check(
    bool,
    "before any run",
    true,
    M.settle(None, pending, probes) == None,
  );
  let s = M.settle(None, ok, probes);
  check(bool, "a run", true, failed(s) == Some(None));
  check(
    bool,
    "its value",
    true,
    Option.bind(s, ~f=(s: M.settled) => s.value) == Some(v),
  );
  check(
    bool,
    "kept while one runs",
    true,
    M.settle(s, pending, probes) == s,
  );
  let s = M.settle(s, fail, probes);
  check(
    bool,
    "a failure",
    true,
    failed(s) == Some(Some(ProgramResult.Timeout)),
  );
  check(
    bool,
    "kept while one runs",
    true,
    M.settle(s, pending, probes) == s,
  );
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

let tests = (
  "ResultLine",
  [
    test_case("restoring a stepper", `Quick, restored),
    test_case("the last finished run", `Quick, settles),
    test_case("the stand-in elaboration", `Quick, placeholder),
  ],
);
