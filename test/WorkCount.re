/* Shared work-counting helpers for tests that assert linear or bounded work
   growth instead of wall-clock or CPU times. */

let counted = (counter: ref(int), f: unit => 'a): ('a, int) => {
  let before = counter^;
  let result = f();
  (result, counter^ - before);
};

let nodes_built = (f: unit => 'a): ('a, int) =>
  counted(Language.IdTagged.built, f);

/* Runs [work] at [n] and [2 * n], checking that the work is live at both and
   grows by at most [growth] (strictly less when [strict] is set). The larger
   input must cost more, or [work] may have run the smaller one twice; without
   [grows] it may cost the same. */
let check_growth =
    (
      ~n: int,
      ~growth: int=5,
      ~strict=false,
      ~grows=true,
      ~what="work",
      work: int => int,
    )
    : unit => {
  let once = work(n);
  let twice = work(2 * n);
  let within = strict ? twice < growth * once : twice <= growth * once;
  Alcotest.check(
    Alcotest.bool,
    Printf.sprintf("%s at %d and %d: %d and %d", what, n, 2 * n, once, twice),
    true,
    once > 0 && twice > (grows ? once : 0) && within,
  );
};
