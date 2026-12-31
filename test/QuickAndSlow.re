open Ppx_yojson_conv_lib.Yojson_conv.Primitives;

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
/* What only a full run looks at, beside the examples that a quick one has too. */
let in_full_run = (more: list('a)): list('a) => is_quick_run ? [] : more;

/* The ways in which one case is looked at: all of them in a full run, and [quick] of
   them in a quick one, where [key], the text of the case, says which. So the cases
   of a law take turns, and one case takes the same ways each time. */
let share = (~quick, ~key: string, ways: list('a)): list('a) => {
  let n = List.length(ways);
  if (!is_quick_run || n <= quick) {
    ways;
  } else {
    let from = String.hash(key) % n;
    List.filteri(ways, ~f=(i, _) => (i - from + n) % n < quick);
  };
};

/* How many of a law's cases reached what the law is about: a law may well hold
   because nearly none did. */
[@deriving yojson_of]
type aim = {
  what: string,
  minimum: int,
  maximum: option(int),
  mutable reached: int,
};
/* A minimum is for [count] cases, and so is a maximum, which keeps what a law
   excuses from growing unnoticed. Some counts, such as how often evaluation ran
   out of steps, are only for information. */
let aim = (~minimum=0, ~maximum=?, what) => {
  what,
  minimum,
  maximum,
  reached: 0,
};
let reach = aim => aim.reached = aim.reached + 1;

/* Two laws can count the same aim. Each keeps its own totals. */
[@deriving yojson_of]
type totals = {
  title: string,
  name: string,
  case_name: string,
  rerun: string,
  count: int,
  parts: int,
  aims: list(aim),
  mutable ran: int,
  mutable tried: int,
  mutable failed: bool,
};

/* SuiteRunner sets this to the suite and the case number before sharding.
   A counterexample belongs to one case. A missed aim belongs to them all. */
let here = ref(("", 0));
exception Missed_aim(string, string);
/* Short replay for the terminal, full diagnostics for the case log. */
exception Counterexample(string, string);

let start = (~name, ~case_name, ~count, ~parts, ~aims, i) => {
  let (title, index) = here^;
  let first = index - i;
  let command =
    SuiteShard.rerun_command(
      ~getenv=Stdlib.Sys.getenv_opt,
      ~title,
      ~index=first,
    );
  {
    title,
    name,
    case_name,
    rerun:
      parts == 1
        ? command : command ++ "-" ++ Int.to_string(first + parts - 1),
    count,
    parts,
    aims:
      List.map(aims, ~f=a =>
        {
          ...a,
          reached: 0,
        }
      ),
    ran: 0,
    tried: 0,
    failed: false,
  };
};

/* Empty counts as unset, as for HAZEL_JUNIT_PATH and HAZEL_TEST_SHARD. */
let report_file =
  switch (Stdlib.Sys.getenv_opt("HAZEL_LAW_REPORT")) {
  | None
  | Some("") => None
  | Some(path) => Some(path)
  };

let check = ({ count, parts, ran, tried, failed, aims, rerun, _ }) =>
  if (ran == parts && !failed) {
    /* Products of two counts can exceed a js_of_ocaml int. */
    let product = (a, b) => Float.(of_int(a) *. of_int(b));
    let missed = ({ what, reached, _ }, expected, bound) =>
      raise(
        Missed_aim(
          rerun,
          Printf.sprintf(
            "%d of %d %s, expected at %s %d in %d",
            reached,
            tried,
            what,
            expected,
            bound,
            count,
          ),
        ),
      );
    List.iter(
      aims,
      ~f=({ reached, minimum, maximum, _ } as aim) => {
        /* A HAZEL_LAW_PART share owes its fraction of the minimum,
           rounded down. In particular, only the whole law must see a
           once-required kind. Keep full and extended runs exact, as
           in merge_junit.js after summing the shards. */
        let required = product(minimum, tried);
        let below =
          tried < count
            ? Float.(
                of_int(reached) < round_down(required /. of_int(count))
              )
            : Float.(product(reached, count) < required);
        if (below) {
          missed(aim, "least", minimum);
        };
        switch (maximum) {
        | Some(maximum)
            when Float.(product(reached, count) > product(maximum, tried)) =>
          missed(aim, "most", maximum)
        | Some(_)
        | None => ()
        };
      },
    );
  };

let line = ({ name, tried, aims, _ }) =>
  String.concat(
    ~sep=", ",
    [
      Printf.sprintf("Law: %s: %d tried", name, tried),
      ...List.map(aims, ~f=({ what, reached, _ }) =>
           Printf.sprintf("%d %s", reached, what)
         ),
    ],
  );

let print_reports = reports =>
  switch (report_file) {
  | Some(path) =>
    Stdlib.Out_channel.with_open_text(path, out =>
      Yojson.Safe.to_channel(
        out,
        `List(List.map(reports, ~f=yojson_of_totals)),
      )
    )
  | None =>
    if (!List.is_empty(reports)) {
      Stdlib.print_newline();
      List.iter(List.rev(reports), ~f=r => Stdlib.print_endline(line(r)));
    }
  };

/* Each further part gets a stream of its own, independent of the shard or
   what else is run. Part zero uses QCheck_alcotest's usual stream. */
let seed =
  Option.bind(Stdlib.Sys.getenv_opt("QCHECK_SEED"), ~f=Int.of_string_opt)
  |> Option.value(~default=42);

/* Not promised: a law that is [fixed] is held at one seed, a green one, and at
   its own count also in long mode. So nothing it draws gets worse unnoticed, and
   no run turns red by chance. A fresh one: HAZEL_FRESH=1 QCHECK_SEED=<int>. */
let fixed_seed = 42;
let is_fresh =
  switch (Stdlib.Sys.getenv_opt("HAZEL_FRESH")) {
  | Some("1" | "true") => true
  | Some(_)
  | None => false
  };

/* A line for each slow law that was run, latest first, which SuiteRunner prints
   at the end: Alcotest keeps what a test prints to itself. */
let reports: ref(list(totals)) = ref([]);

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
let law =
    (
      ~fixed=false,
      ~quick=0,
      ~count,
      ~parts=?,
      ~slow_cases=?,
      ~aims=[],
      name,
      cases,
      holds,
    ) => {
  let fixed = fixed && !is_fresh;
  let seed = fixed ? fixed_seed : seed;
  /* A state of its own for each case, as they can run in different processes */
  let first = () => fixed ? Some(Stdlib.Random.State.make([|seed|])) : None;
  let long = fixed ? Some(false) : None;
  /* Aim for a few seconds of work. The quick count estimates how many
     draws fit in half a second. Without it, use QCheck's usual 100.
     A law with much larger slow cases can specify its number of parts. */
  let per_part = quick == 0 ? 100 : quick * 5;
  let parts =
    Option.value(parts, ~default=min(48, 1 + (count - 1) / per_part));
  if (parts < 1 || parts > count) {
    invalid_arg("QuickAndSlow.law: each part needs at least one case");
  };
  let total = ref(None);
  let on = (~rand, speed_level, name, count, cases, holds) =>
    QCheck_alcotest.to_alcotest(
      ~rand?,
      ~long?,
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
  let full = quick == 0 ? name : name ++ ", more";
  let reported = (i, slow_name, share, ()) => {
    tried := 0;
    drawn := (-1);
    failed := false;
    List.iter(aims, ~f=aim => aim.reached = 0);
    let sum =
      switch (total^) {
      | Some(r) => r
      | None =>
        let r = start(~name, ~case_name=full, ~count, ~parts, ~aims, i);
        total := Some(r);
        reports := [r, ...reports^];
        r;
      };
    let rand =
      i == 0 ? first() : Some(Stdlib.Random.State.make([|seed, i|]));
    let (_, _, run) =
      on(~rand, `Slow, slow_name, share, slow_cases, counted);
    let passed = ref(false);
    Exn.protect(
      ~f=
        () => {
          run();
          passed := true;
        },
      ~finally=
        () => {
          sum.ran = sum.ran + 1;
          sum.tried = sum.tried + tried^;
          sum.failed = sum.failed || ! passed^;
          List.iter2_exn(sum.aims, aims, ~f=(total, aim) =>
            total.reached = total.reached + aim.reached
          );
        },
    );
    /* In parallel, merge_junit checks the minima over all shards. */
    if (Option.is_none(report_file)) {
      check(sum);
    };
  };
  let part = i => {
    let share = count / parts + (i < count mod parts ? 1 : 0);
    let slow_name =
      parts == 1 ? full : Printf.sprintf("%s (%d/%d)", full, i + 1, parts);
    (slow_name, `Slow, reported(i, slow_name, share));
  };
  let slow = List.init(parts, ~f=part);
  quick == 0
    ? slow : [on(~rand=first(), `Quick, name, quick, cases, holds), ...slow];
};
