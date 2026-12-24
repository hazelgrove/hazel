open Alcotest;

let tests = (
  "TmpBig",
  [
    test_case("spins", `Quick, () => {
      let start = Stdlib.Sys.time();
      let n = ref(0);
      while (Float.compare(Stdlib.Sys.time() -. start, 13.) < 0) { incr(n); };
      check(bool, "spun", true, n^ > 0);
    }),
  ],
);
