/* Browser stack limits are selected by test/dune. */
Alcotest.run(
  "Small stack",
  [
    Test_SmallStack.tests,
    Test_LongSegments.tests,
    Test_ExpToSegment.long_program,
  ],
);
