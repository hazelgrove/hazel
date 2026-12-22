open Alcotest;
open Language;
module M = Web.EvalResult.Model;

/* a model settles once a run finishes, ok or failed, and stays settled
   while the next one goes: an edit after that is a re-evaluation */
let settles = () => {
  let ok: ProgramResult.t(unit) = ResultOk();
  let fail: ProgramResult.t(unit) = ResultFail(Timeout);
  let pending: ProgramResult.t(unit) = ProgramResult.evaluating;
  check(bool, "before any run", false, M.settle(false, pending));
  check(bool, "a run", true, M.settle(false, ok));
  check(bool, "a failure", true, M.settle(false, fail));
  check(bool, "kept while one runs", true, M.settle(true, pending));
};

let tests = (
  "ResultLine",
  [test_case("a finished run settles", `Quick, settles)],
);
