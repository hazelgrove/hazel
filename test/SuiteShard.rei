/* Splits the test cases between processes, so that run_node.sh can run
   haz3ltest once per core. Every process builds the same list of suites, so
   numbering the cases across all of them needs no coordination. */

/* One of [count] shards. */
type t;

/* Parses HAZEL_TEST_SHARD, "i/N" with 0 <= i < N. Ok(None) means run
   everything: the variable is unset or empty, or N is 1. */
let of_env: option(string) => result(option(t), string);

/* Shard i keeps the cases whose index over all suites is i modulo N, so a slow
   suite is spread over every shard. Suites left empty are dropped. Each case
   comes with its index in its own full suite: Alcotest numbers what it is
   given, so the numbers a shard prints select other cases in a full run. */
let select:
  (t, list((string, list('case)))) => list((string, list((int, 'case))));

/* Whether the command line asks Alcotest for its help or a list of tests, in a
   form it accepts. Alcotest returns normally from a command line it rejects, so
   those otherwise look the same. */
let asks_only_for_information: list(string) => bool;

/* Whether a process may succeed without running a case: it was asked for
   information, or it is one shard of a split run, which may hold no case or
   none its quick filter runs. merge_junit.js then fails the run if no shard ran
   one. */
let may_run_no_case: (~sharded: bool, list(string)) => bool;

/* The command that runs one case alone, from its suite's title and its index
   in the full suite, setting the QCHECK_* variables [getenv] has so that it
   draws the same values. */
let rerun_command:
  (~getenv: string => option(string), ~title: string, ~index: int) => string;
