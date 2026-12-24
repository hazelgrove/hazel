/* How haz3ltest runs its suites: run(prepare(suites)). The command line is
   Alcotest's, HAZEL_TEST_SHARD picks a share of the cases and HAZEL_JUNIT_PATH
   names the report. */

/* The cases this process is to run, noting which of them start and fail. */
let prepare:
  list((string, list(Alcotest.test_case(unit)))) =>
  list((string, list(Alcotest.test_case(unit))));

/* Runs what [prepare] gave, and exits with the run's status. */
let run: list((string, list(Alcotest.test_case(unit)))) => unit;
