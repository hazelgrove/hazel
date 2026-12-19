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

let cancelled = () => {
  let calls = ref(0);
  let statics =
    Haz3lcore.CachedStatics.init_from_term(
      ~settings=CoreSettings.on,
      ~is_dynamic_term=false,
      Exp.fresh(EmptyHole),
    );
  let calc = m =>
    Web.EvalResult.Update.calculate(
      ~settings=CoreSettings.on,
      ~is_edited=false,
      ~queue_worker=Some(_ => incr(calls)),
      statics,
      m,
    );
  let pending = calc(M.init) |> calc;
  check(int, "queued once", 1, calls^);
  Web.WorkerClient.cancel();
  ignore(calc(pending) |> calc);
  check(int, "retried once after cancellation", 2, calls^);
};

let failed_run = () => {
  let z =
    Haz3lcore.Parser.to_zipper(~root=Exp, "^^probe(42)") |> Option.value_exn;
  let id = fst(List.hd_exn(z.refractors.manuals));
  let ce =
    Web.CellEditor.Model.mk(Haz3lcore.Editor.Model.mk(~root=Exp, z))
    |> Web.CellEditor.Update.calculate(
         ~settings=CoreSettings.on,
         ~queue_worker=None,
         ~is_edited=true,
         ~statics_mode=Force,
         ~stitch=x =>
         x
       );
  let tail = Some(id);
  check(
    bool,
    "prior sample",
    true,
    M.has_samples(id, M.dynamics(~tail, ce.result)),
  );
  let failed =
    Web.EvalResult.Update.update(
      ~settings=Web.Settings.Model.init,
      UpdateResult(ResultFail(Timeout)),
      ce.result,
    );
  let result =
    Web.EvalResult.Update.calculate(
      ~settings={
        ...CoreSettings.on,
        assist: false,
      },
      ~queue_worker=None,
      ~is_edited=false,
      ce.editor.statics,
      failed.model,
    );
  check(
    bool,
    "obsolete sample removed",
    false,
    M.has_samples(id, M.dynamics(~tail, result)),
  );
  check(
    bool,
    "failure shown",
    true,
    M.stopped(~tail, result) == Some(M.Failed(Timeout)),
  );
};

let tests = (
  "ResultLine",
  [
    test_case("return to cancelled evaluation", `Quick, cancelled),
    test_case("failure replaces stale samples", `Quick, failed_run),
    test_case("the last finished run", `Quick, settles),
    test_case("the stand-in elaboration", `Quick, placeholder),
  ],
);
