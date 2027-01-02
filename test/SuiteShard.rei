/* Splits the test cases between processes, so that run_node.sh can run
   haz3ltest once per core. Every process builds the same list of suites, so
   numbering the cases across all of them needs no coordination. */

/* One of [count] shards. */
type t;

/* Parses HAZEL_TEST_SHARD, "i/N" with 0 <= i < N. Ok(None) means run
   everything: the variable is unset or empty, or N is 1. */
let of_env: option(string) => result(option(t), string);

/* Whether the case of this index is the shard's. With no shard all are. */
let has: (option(t), int) => bool;

/* Shard i keeps the cases whose index over all suites is i modulo N, so a slow
   suite is spread over every shard. Suites left empty are dropped. Each case
   comes with its index in its own full suite: Alcotest numbers what it is
   given, so the numbers a shard prints select other cases in a full run. */
let select:
  (t, list((string, list('case)))) => list((string, list((int, 'case))));

/* The command that runs one case alone, from its suite's title and its index
   before sharding, keeping HAZEL_TEST_LAWS and the QCHECK_* settings so that
   it numbers the same cases and draws the same values. It clears
   HAZEL_TEST_SHARD so an exported value cannot renumber the cases. */
let rerun_command:
  (~getenv: string => option(string), ~title: string, ~index: int) => string;
