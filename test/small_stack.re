/* Runs Test_SmallStack and Test_LongSegments with the stack of a browser's
   worker (test/dune). Not part of haz3ltest, whose stack is sixteen times
   that. */

Alcotest.run(
  "Small stack",
  [Test_SmallStack.tests, Test_LongSegments.tests],
);
