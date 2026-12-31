open Core;
open Alcotest;

/* Uneven, with an empty suite and ones smaller than most shard counts. */
let suites =
  List.map(
    [("A", 1), ("B", 23), ("Empty", 0), ("C", 2), ("D", 40)],
    ~f=((title, n)) =>
    (title, List.init(n, ~f=i => title ++ Int.to_string(i)))
  );

let shard = (i, n) =>
  switch (SuiteShard.of_env(Some(Printf.sprintf("%d/%d", i, n)))) {
  | Ok(Some(shard)) => shard
  | Ok(None) => fail("expected a shard, got the full run")
  | Error(message) => fail(message)
  };

let flatten = suites =>
  List.concat_map(suites, ~f=((title, cases)) =>
    List.map(cases, ~f=((i, case)) => (title, i, case))
  );

let all =
  flatten(
    List.map(suites, ~f=((title, cases)) =>
      (title, List.mapi(cases, ~f=(i, case) => (i, case)))
    ),
  );

let shards = n =>
  List.init(n, ~f=i => SuiteShard.select(shard(i, n), suites));

let counts = [2, 3, 4, 8, 16, List.length(all), List.length(all) + 5];

let sorted = List.sort(~compare=Stdlib.compare);

let partition = () =>
  List.iter(counts, ~f=n =>
    check(
      list(triple(string, int, string)),
      Printf.sprintf("%d shards hold every case once", n),
      sorted(all),
      sorted(List.concat_map(shards(n), ~f=flatten)),
    )
  );

let balance = () =>
  List.iter(
    counts,
    ~f=n => {
      let sizes = List.map(shards(n), ~f=s => List.length(flatten(s)));
      let smallest = List.length(all) / n;
      check(
        bool,
        Printf.sprintf("%d shards differ by at most one case", n),
        true,
        List.for_all(sizes, ~f=size =>
          size == smallest || size == smallest + 1
        ),
      );
    },
  );

let no_empty_suites = () =>
  List.iter(counts, ~f=n =>
    check(
      bool,
      Printf.sprintf("%d shards have no empty suite", n),
      false,
      List.exists(List.concat(shards(n)), ~f=((_, cases)) =>
        List.is_empty(cases)
      ),
    )
  );

let is_full_run = value =>
  switch (SuiteShard.of_env(value)) {
  | Ok(None) => true
  | Ok(Some(_))
  | Error(_) => false
  };

let full_run = () =>
  List.iter([None, Some(""), Some("0/1")], ~f=value =>
    check(
      bool,
      Option.value(value, ~default="unset"),
      true,
      is_full_run(value),
    )
  );

let malformed = () =>
  List.iter(
    ["2", "/", "a/2", "0/b", "-1/2", "2/2", "0/0", "0/-1", "0/2/4"], ~f=value =>
    check(
      bool,
      value,
      true,
      Result.is_error(SuiteShard.of_env(Some(value))),
    )
  );

let rerun = () =>
  check(
    string,
    "the title matches literally",
    "HAZEL_TEST_SHARD= ./run_tests test '^Statics\\.Let \\(a\\|b\\)$' 12",
    SuiteShard.rerun_command(
      ~getenv=_ => None,
      ~title="Statics.Let (a|b)",
      ~index=12,
    ),
  );

let rerun_qcheck = () => {
  let env = [
    ("HOME", "/root"),
    ("QCHECK_LONG_FACTOR", "100"),
    ("QCHECK_LONG", "1"),
    ("QCHECK_SEED", "7"),
    ("HAZEL_FRESH", "1"),
  ];
  check(
    string,
    "the variables that are set",
    "HAZEL_TEST_SHARD= "
    ++ "QCHECK_SEED='7' QCHECK_LONG='1' QCHECK_LONG_FACTOR='100' "
    ++ "HAZEL_FRESH='1' "
    ++ "./run_tests test '^A$' 0",
    SuiteShard.rerun_command(
      ~getenv=name => List.Assoc.find(env, name, ~equal=String.equal),
      ~title="A",
      ~index=0,
    ),
  );
};

let more_shards_than_cases = () =>
  check(
    int,
    "shards with no case",
    5,
    List.count(shards(List.length(all) + 5), ~f=List.is_empty),
  );

/* A share may miss a rare case, but still owes each whole hit. */
let minimum = () => {
  let missed = (minimum, tried) => {
    let aim = QuickAndSlow.aim(~minimum, "missing");
    let total =
      QuickAndSlow.start(
        ~name="law",
        ~case_name="law",
        ~count=10,
        ~parts=1,
        ~aims=[aim],
        0,
      );
    total.ran = 1;
    total.tried = tried;
    try(
      {
        QuickAndSlow.check(total);
        false;
      }
    ) {
    | QuickAndSlow.Missed_aim(_) => true
    };
  };
  check(bool, "a share", false, missed(1, 4));
  check(bool, "all draws", true, missed(1, 10));
  check(bool, "one whole hit", true, missed(3, 4));
};

let tests = (
  "SuiteShard",
  [
    test_case("a share owes only whole hits of a minimum", `Quick, minimum),
    test_case("every case is in exactly one shard", `Quick, partition),
    test_case("shards are the same size", `Quick, balance),
    test_case("empty suites are dropped", `Quick, no_empty_suites),
    test_case("unset, empty and 0/1 run everything", `Quick, full_run),
    test_case("malformed shards are rejected", `Quick, malformed),
    test_case("rerun command", `Quick, rerun),
    test_case(
      "rerun command keeps what decides the draws",
      `Quick,
      rerun_qcheck,
    ),
    test_case(
      "more shards than cases leave some empty",
      `Quick,
      more_shards_than_cases,
    ),
  ],
);
