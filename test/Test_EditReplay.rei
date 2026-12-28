/* A physically separate copy, including every id. */
let copy: 'a => 'a;
/* Send a change to an independent copy and check the complete result. */
let replay:
  (Haz3lcore.Segment.t, Haz3lcore.Segment.t) =>
  (Haz3lcore.Segment.t, Haz3lcore.Segment.t);
let tests: (string, list(Alcotest.test_case(unit)));
