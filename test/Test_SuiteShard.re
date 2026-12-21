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
    "./run_tests test '^Statics\\.Let \\(a\\|b\\)$' 12",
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
  ];
  check(
    string,
    "the QCheck variables that are set",
    "QCHECK_SEED='7' QCHECK_LONG='1' QCHECK_LONG_FACTOR='100' "
    ++ "./run_tests test '^A$' 0",
    SuiteShard.rerun_command(
      ~getenv=name => List.Assoc.find(env, name, ~equal=String.equal),
      ~title="A",
      ~index=0,
    ),
  );
};

let information_only = () => {
  let asks = args =>
    SuiteShard.asks_only_for_information(["haz3ltest", ...args]);
  List.iter(
    [
      ["list"],
      ["tags"],
      ["list", "--color=never"],
      ["tags", "--color", "always"],
      ["list", "--help"],
      ["--help"],
      ["test", "--help=plain"],
    ],
    ~f=args =>
    check(bool, String.concat(~sep=" ", args), true, asks(args))
  );
  List.iter(
    [
      [],
      ["-q"],
      ["-q", "-q"],
      ["--quick-only"],
      ["--bogus"],
      ["test", "list"],
      ["list", "--bogus"],
      ["list", "extra"],
      ["tags", "--color"],
      ["tags", "--color=bogus"],
      ["list", "--", "--help"],
    ],
    ~f=args =>
    check(bool, String.concat(~sep=" ", args), false, asks(args))
  );
};

let more_shards_than_cases = () =>
  check(
    int,
    "shards with no case",
    5,
    List.count(shards(List.length(all) + 5), ~f=List.is_empty),
  );

let running_nothing = () => {
  let may = (sharded, args) =>
    SuiteShard.may_run_no_case(~sharded, ["haz3ltest", ...args]);
  List.iter(
    [[], ["-q"], ["--quick-tests"]],
    ~f=args => {
      check(bool, "a shard of a split run", true, may(true, args));
      check(bool, "the whole suite", false, may(false, args));
    },
  );
  List.iter(
    [["-q", "-q"], ["--bogus"], ["list", "--bogus"], ["test", "x"]],
    ~f=args =>
    check(bool, String.concat(~sep=" ", args), false, may(true, args))
  );
};

let tests = (
  "SuiteShard",
  [
    test_case("every case is in exactly one shard", `Quick, partition),
    test_case("shards are the same size", `Quick, balance),
    test_case("empty suites are dropped", `Quick, no_empty_suites),
    test_case("unset, empty and 0/1 run everything", `Quick, full_run),
    test_case("malformed shards are rejected", `Quick, malformed),
    test_case("rerun command", `Quick, rerun),
    test_case("rerun command keeps QCheck's settings", `Quick, rerun_qcheck),
    test_case("only help and lists run nothing", `Quick, information_only),
    test_case(
      "more shards than cases leave some empty",
      `Quick,
      more_shards_than_cases,
    ),
    test_case("only a shard may run nothing", `Quick, running_nothing),
  ],
);
