/* Whether this run leaves out the slow tests, as `make` and CI ask for that. Flags
   in one (`-vq`) are not seen: such a run only takes longer. Nor are tags, which
   can bring slow tests back into a quick run. */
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
/* How many of a law's cases reached what the law is about: a law may well hold
   because nearly none did. */
type aim = {
  what: string,
  mutable reached: int,
};
let aim = what => {
  what,
  reached: 0,
};
let reach = aim => aim.reached = aim.reached + 1;

/* A line for each slow law that was run, latest first, which SuiteRunner prints
   at the end: Alcotest keeps what a test prints to itself. */
let reports: ref(list(string)) = ref([]);

/* A law that a quick run tries on [quick] random cases and the slow one on
   [count], of [slow_cases] if some cases are too slow for the quick one. A law
   that has something to say of some cases only counts them ([say]): there are to
   be at least [enough] in the slow run, and in the quick one half as many in
   proportion, as few cases differ more. */
let said = ref(0);
let say = () => incr(said);
let law =
    (~quick, ~count, ~aims=[], ~enough=0, ~slow_cases=?, name, cases, holds) => {
  let on = (speed_level, name, n, cases) => {
    let tried = ref(0);
    let counted = arg => {
      incr(tried);
      holds(arg);
    };
    let (name, speed, run) =
      QCheck_alcotest.to_alcotest(
        ~speed_level,
        QCheck.Test.make(~name, ~count=n, ~max_gen=n * 10, cases, counted),
      );
    let enough = n == count ? enough : enough * n / count / 2;
    Alcotest.test_case(
      name,
      speed,
      () => {
        said := 0;
        List.iter(aims, ~f=aim => aim.reached = 0);
        tried := 0;
        run();
        if (n == count) {
          reports :=
            [
              String.concat(
                ~sep=", ",
                [
                  Printf.sprintf("Law: %s: %d tried", name, tried^),
                  ...List.map(aims, ~f=({ what, reached }) =>
                       Printf.sprintf("%d %s", reached, what)
                     ),
                ],
              ),
              ...reports^,
            ];
        };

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
