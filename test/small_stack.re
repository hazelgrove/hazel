/* Browser stack limits are selected by test/dune.
   Pending #3563: add Test_ExpToSegment.long_program once #3563 lands. */
Alcotest.run(
  "Small stack",
  [Test_SmallStack.tests, Test_LongSegments.tests],
);
