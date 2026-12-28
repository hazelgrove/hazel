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
  minimum: int,
  mutable reached: int,
};
/* A minimum is for [count] cases. Some counts, such as how often evaluation
   ran out of steps, are only for information. */
let aim = (~minimum=0, what) => {
  what,
  minimum,
  reached: 0,
};
let reach = aim => aim.reached = aim.reached + 1;

/* A line for each slow law that was run, latest first, which SuiteRunner prints
   at the end: Alcotest keeps what a test prints to itself. */
let reports: ref(list(string)) = ref([]);

/* For laws where a draw may have no applicable comparison, count only
   draws that had one. Still run all checks on the other draws and let
   any failure through. The aim's minimum guards against exhaustion. */
let count_applicable = (holds, checked: aim, draw) => {
  let before = checked.reached;
  let ok = holds(checked, draw);
  if (ok) {
    QCheck.assume(checked.reached > before);
  };
  ok;
};
/* HAZEL_LAW_PART=i/n, with 0 <= i < n: a slow law draws every case, but checks
   only each n-th one from the i-th, so n processes check exactly what one would,
   in a fraction of the time. For laws that assume no case away. */
let part =
  switch (SuiteShard.of_env(Stdlib.Sys.getenv_opt("HAZEL_LAW_PART"))) {
  | Ok(part) => part
  | Error(message) => failwith("HAZEL_LAW_PART: " ++ message)
  };

/* A law that a quick run tries on [quick] random cases and the slow one on
   [count], of [slow_cases] if some cases are too slow for the quick one. Of the
   cases that a law assumes away it lets nine in ten go by. The slow one says how
   many it tried, and how many reached each of [aims]. */
let law = (~quick, ~count, ~slow_cases=?, ~aims=[], name, cases, holds) => {
  let on = (speed_level, name, count, cases, holds) =>
    QCheck_alcotest.to_alcotest(
      ~speed_level,
      QCheck.Test.make(~name, ~count, ~max_gen=count * 10, cases, holds),
    );
  let tried = ref(0);
  let drawn = ref(-1);
  let failed = ref(false);
  let counted = case => {
    incr(drawn);
    /* From the first failure on, also the smaller cases that are then tried. */
    if (failed^ || SuiteShard.has(part, drawn^)) {
      incr(tried);
      let before = failed^;
      failed := true;
      let held = holds(case);
      failed := before || !held;
      held;
    } else {
      true;
    };
  };
  let slow_cases = Option.value(slow_cases, ~default=cases);
  let (slow_name, speed, run) =
    on(`Slow, name ++ ", more", count, slow_cases, counted);
  let reported = () => {
    tried := 0;
    drawn := (-1);
    failed := false;
    List.iter(aims, ~f=aim => aim.reached = 0);
    Exn.protect(~f=run, ~finally=() =>
      reports :=
        [
          String.concat(
            ~sep=", ",
            [
              Printf.sprintf("Law: %s: %d tried", name, tried^),
              ...List.map(aims, ~f=({ what, reached, _ }) =>
                   Printf.sprintf("%d %s", reached, what)
                 ),
            ],
          ),
          ...reports^,
        ]
    );
    /* Keep the same proportion in a long run. Check after [run] so a
       counterexample always takes precedence. */
    List.iter(aims, ~f=({ what, reached, minimum }) =>
      if (reached * count < minimum * tried^) {
        Alcotest.failf(
          "%d of %d %s, expected at least %d in %d",
          reached,
          tried^,
          what,
          minimum,
          count,
        );
      }
    );
  };
  [on(`Quick, name, quick, cases, holds), (slow_name, speed, reported)];
};
