module Steps = Alcotest_engine.Monad.Extend(SuiteRunner.Steps);

let stack_depth: Js_of_ocaml.Js.Unsafe.any =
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

let depth = (): int => Js_of_ocaml.Js.Unsafe.fun_call(stack_depth, [||]);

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

let catch_scope = () => {
  let inner = Failure("inner");
  let protected =
    Steps.catch(
      () =>
        Steps.bind(Steps.return(), () =>
          Steps.bind(Steps.return(), () => raise(inner))
        ),
      exn => Steps.return(phys_equal(inner, exn)),
    );
  Alcotest.(check(bool))(
    "caught inside a nested bind",
    true,
    Language.Trampoline.run(protected),
  );
  Alcotest.check_raises("outside the handler", Failure("outer"), () =>
    Language.Trampoline.run(Steps.bind(protected, _ => failwith("outer")))
  );
};

let tests = (
  "SuiteRunner",
  [
    Alcotest.test_case(
      "constant call depth across cases",
      `Quick,
      constant_depth,
    ),
    Alcotest.test_case(
      "catch protects only its own steps",
      `Quick,
      catch_scope,
    ),
  ],
);
