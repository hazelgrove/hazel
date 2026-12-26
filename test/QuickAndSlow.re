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

/* A test in two sizes, made by `test` of [quick] and of [slow]. */
let both = (~quick, ~slow, name, test) => [
  test(`Quick, name, quick),
  test(`Slow, name ++ ", more", slow),
];

/* A law that a quick run tries on [quick] random cases and the slow one on
   [count], of [slow_cases] if some cases are too slow for the quick one. Of the
   cases that a law assumes away it lets nine in ten go by. */
let law = (~quick, ~count, ~slow_cases=?, name, cases, holds) =>
  both(
    ~quick=(quick, cases),
    ~slow=(count, Option.value(slow_cases, ~default=cases)),
    name,
    (speed_level, name, (count, cases)) =>
    QCheck_alcotest.to_alcotest(
      ~speed_level,
      QCheck.Test.make(~name, ~count, ~max_gen=count * 10, cases, holds),
    )
  );
