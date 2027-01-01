/* Runs the performance budgets, for `dune build @test-perf`. Not part of
   haz3ltest, so that everyday test runs do not wait for them
   (docs/performance.md). */

switch (Array.to_list(Sys.get_argv())) {
| [_, "--digit", shape, n] => DrawingWork.digit(shape, Int.of_string(n))
| [_, "--decorated", shape, n] =>
  DrawingWork.decorated(shape, Int.of_string(n))
| [_, "--draw", shape, n] =>
  DrawingWork.measure(shape, Int.of_string(n), false)
| [_, "--actions", shape, n] =>
  DrawingWork.measure(shape, Int.of_string(n), true)
| [_, "--keys", shape, n] => MemberWork.measure(shape, Int.of_string(n))
| _ => Alcotest.run("Performance budgets", [Test_PerfBudgets.tests])
};
