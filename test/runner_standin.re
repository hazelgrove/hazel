/* haz3ltest with three cases in place of the suite, for test_run_node.js to run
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
        "Fails",
        [Alcotest.test_case("always", `Quick, () => failwith("fails"))],
      ),
    ]),
  )
);
