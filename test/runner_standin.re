/* haz3ltest with three cases in place of the suite, for test_run_node.js to run
   SuiteRunner many times over. */
SuiteRunner.(
  run(
    prepare([
      (
        "Passes",
        [
          Alcotest.test_case("quick", `Quick, () => ()),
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
