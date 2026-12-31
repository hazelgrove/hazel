/* Shared work-counting helpers for tests that assert linear or bounded work
   growth instead of wall-clock or CPU times. */

let counted = (counter: ref(int), f: unit => 'a): ('a, int) => {
  let before = counter^;
  let result = f();
  (result, counter^ - before);
};

let nodes_built = (f: unit => 'a): ('a, int) =>
  counted(Language.IdTagged.built, f);

/* Runs [work] at [n] and [2 * n], checking that the work is positive at both
   sizes and grows by at most [growth]. */
let check_growth = (~n: int, ~growth: int=5, ~what, work: int => int): unit => {
  let once = work(n);
  let twice = work(2 * n);
  Alcotest.check(
    Alcotest.bool,
    Printf.sprintf("%s at %d and %d: %d and %d", what, n, 2 * n, once, twice),
    true,
    once > 0 && twice > 0 && twice <= growth * once,
  );
};
