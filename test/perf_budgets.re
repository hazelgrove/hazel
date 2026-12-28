/* Runs the performance budgets, for `dune build @test-perf`. Not part of
   haz3ltest, so that everyday test runs do not wait for them
   (docs/performance.md). */

Alcotest.run(
  "Performance budgets",
  [Test_PerfBudgets.tests, Test_WorkerAnswers.tests],
);
