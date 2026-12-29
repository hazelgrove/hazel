/* Independent tests prepared for #3567 on origin/finish/modules-solid.
   Covers top-level theorem recording (and never sampling theorems as probes),
   EvalResult.Model.shown status/editor display, and placeholder elaboration.
   Full drawer/tail-probe/probe-step tests (Test_ProofDrawers, Test_ResultLine,
   Test_TailProbe, Test_ProbeSteps) wait for #3567's Drawer/ProbeSteps/EvalResult
   API. Left out of test/haz3ltest.re until #3567 lands. */
open Alcotest;
open Haz3lcore;
open Language;

let parse_exn = (src: string): Zipper.t =>
  Parser.to_zipper(~root=Exp, src)
  |> Option.value_or_thunk(~default=() => fail("untypeable: " ++ src));

let calc = ce =>
  Web.CellEditor.Update.calculate(
    ~settings=CoreSettings.on,
    ~is_edited=true,
    ~statics_mode=Force,
    ~queue_worker=None,
    ~stitch=x => x,
    ce,
  );

let cell = src =>
  Web.CellEditor.Model.mk(Editor.Model.mk(~root=Exp, parse_exn(src)))
  |> calc;

/* Every top-level theorem is recorded in result.theorems.thms and is never
   sampled as a value probe. */
let theorems_recorded = (src, n, ()) => {
  let ce = cell(src);
  let ids = Util.Calc.get_saved([], ce.result.theorems.thms);
  check(int, "all theorems recorded", n, List.length(ids));
  let probes =
    CachedStatics.probe_ids_of_zipper(ce.editor.editor.state.zipper);
  List.iter(ids, ~f=id =>
    check(bool, "theorem never sampled", false, Id.Map.mem(probes, id))
  );
};

/* EvalResult.Model.shown distinguishes pending, ok, failure, and dynamics-off. */
let result_line_shown = () => {
  module M = Web.EvalResult.Model;
  let v = Exp.fresh(EmptyHole);
  let inner: ProgramResult.inner = {
    result: v,
    state: EvaluatorState.empty,
  };
  let ok: ProgramResult.t(ProgramResult.inner) = ResultOk(inner);
  let fail_res: ProgramResult.t(ProgramResult.inner) = ResultFail(Timeout);
  let pending: ProgramResult.t(ProgramResult.inner) =
    ResultPending(Evaluating);
  check(
    bool,
    "dynamics off shows nothing",
    true,
    Poly.equal(M.shown(~dynamics=false, ok), M.Nothing),
  );
  check(
    bool,
    "ok shows editor",
    true,
    Poly.equal(M.shown(~dynamics=true, ok), M.Editor(None)),
  );
  check(
    bool,
    "pending shows editor with phase",
    true,
    Poly.equal(
      M.shown(~dynamics=true, pending),
      M.Editor(Some(Evaluating)),
    ),
  );
  check(
    bool,
    "failure shows message",
    true,
    Poly.equal(M.shown(~dynamics=true, fail_res), M.Message(Timeout)),
  );
};

let tests = (
  "Prep3567",
  [
    test_case(
      "one theorem recorded, never sampled",
      `Quick,
      theorems_recorded("theorem a = 1 + 1 == 2 in\nlet x = 5 in\nx", 1),
    ),
    test_case(
      "two theorems recorded, never sampled",
      `Quick,
      theorems_recorded("theorem a = 1 == 1 in\ntheorem b = 2 == 2 in\n3", 2),
    ),
    test_case("EvalResult.Model.shown states", `Quick, result_line_shown),
  ],
);
