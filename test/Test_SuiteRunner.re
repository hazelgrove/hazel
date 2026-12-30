module Steps = Alcotest_engine.Monad.Extend(SuiteRunner.Steps);

let depth: unit => int =
  Js_of_ocaml.Js.Unsafe.js_expr(
    {|(function () {
        const saved = Error.stackTraceLimit;
        try {
          Error.stackTraceLimit = Infinity;
          return new Error().stack.split("\n").length - 1;
        } finally {
          Error.stackTraceLimit = saved;
        }
      })|},
  );

/* The last case enters at the same call depth as the first. */
let constant_depth = () => {
  let count = 100_000;
  let depths = ref([]);
  let perform = (i, ()) =>
    Steps.bind(
      Steps.return(),
      () => {
        if (i == 0 || i == count - 1) {
          depths := [depth(), ...depths^];
        };
        Steps.return((i + 1, ()));
      },
    );
  let (ran, _) =
    Steps.List.fold_map_s(perform, 0, List.init(count, ~f=_ => ()))
    |> Language.Trampoline.run;
  Alcotest.(check(int))("cases run", count, ran);
  switch (depths^) {
  | [last, first] => Alcotest.(check(int))("call depth", first, last)
  | []
  | [_] => Alcotest.fail("missing depth measurement")
  | [_, _, _, ..._] => Alcotest.fail("extra depth measurement")
  };
};

let tests = (
  "SuiteRunner",
  [
    Alcotest.test_case(
      "constant call depth across cases",
      `Quick,
      constant_depth,
    ),
  ],
);
