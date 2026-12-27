/* Whether this run leaves out the slow tests. These are the only two ways to ask
   Alcotest for that. */
let is_quick_run =
  Array.exists(Stdlib.Sys.argv, ~f=arg =>
    List.mem(["-q", "--quick-tests"], arg, ~equal=String.equal)
  )
  || (
    switch (Stdlib.Sys.getenv_opt("ALCOTEST_QUICK_TESTS")) {
    | None => false
    | Some(value) =>
      List.mem(
        ["true", "yes", "y", "1"],
        String.lowercase(value),
        ~equal=String.equal,
      )
    }
  );

/* A law that a quick run tries on [quick] random cases and the slow one on
   [count], of [slow_cases] if some cases are too slow for the quick one. A law
   that has something to say of some cases only counts them ([say]): there are to
   be at least [enough] in the slow run, and in the quick one half as many in
   proportion, as few cases differ more. */
let said = ref(0);
let say = () => incr(said);
/* For laws where a draw may have no applicable comparison, count only
   draws that had one. Still run all checks on the other draws and let
   any failure through. The law's [enough] guards against exhaustion. */
let count_applicable = (holds, draw) => {
  let before = said^;
  let ok = holds(draw);
  if (ok) {
    QCheck.assume(said^ > before);
  };
  ok;
};

let law = (~quick, ~count, ~enough=0, ~slow_cases=?, name, cases, holds) => {
  let on = (speed_level, name, n, cases) => {
    let (name, speed, run) =
      QCheck_alcotest.to_alcotest(
        ~speed_level,
        QCheck.Test.make(~name, ~count=n, ~max_gen=n * 10, cases, holds),
      );
    let enough = n == count ? enough : enough * n / count / 2;
    Alcotest.test_case(
      name,
      speed,
      () => {
        said := 0;
        run();
        if (said^ < enough) {
          Alcotest.failf("said something %d times, of %d", said^, enough);
        };
      },
    );
  };
  [
    on(`Quick, name, quick, cases),
    on(
      `Slow,
      name ++ ", more",
      count,
      Option.value(slow_cases, ~default=cases),
    ),
  ];
};
