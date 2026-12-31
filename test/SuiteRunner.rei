/* How haz3ltest runs its suites: run(prepare(suites)). The command line is
   Alcotest's, HAZEL_TEST_SHARD picks a share of the cases and HAZEL_JUNIT_PATH
   names the report. */

/* The cases this process is to run, noting which of them start and fail.
   Abstract, so that [run] is given no suites without this. */
type t;

let prepare: list((string, list(Alcotest.test_case(unit)))) => t;

/* Runs what [prepare] gave, and exits with the run's status. */
let run: t => unit;

/* The monad used by Alcotest, exposed for the stack depth regression test. */
module Steps:
  Alcotest_engine.Monad.S with type t('a) = Language.Trampoline.t('a);
