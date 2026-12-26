/* haz3ltest with five cases in place of the suite, for test_run_node.js to run
   SuiteRunner many times over. */
SuiteRunner.(
  run(
    prepare([
      (
        "Passes",
        [
          QCheck_alcotest.to_alcotest(
            ~speed_level=`Quick,
            QCheck.Test.make(~name="quick", ~count=1, QCheck.unit, () => true),
          ),
          Alcotest.test_case("slow", `Slow, () => ()),
        ],
      ),
      (
        "Pair",
        QuickAndSlow.law(~quick=1, ~count=2, "both", QCheck.unit, () => true),
      ),
      (
        "Fails",
        [Alcotest.test_case("always", `Quick, () => failwith("fails"))],
      ),
    ]),
  )
);
