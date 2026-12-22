open Alcotest;
open Haz3lcore;
open Language;
open Poly;

/* value pruning marks its elisions, so a value the worker already cut
   down still reads as truncated */

let exp_of = (src: string): Exp.t =>
  MakeTerm.Incr.term_of(CorpusUtil.seg_of(src));

let ints = n =>
  "[" ++ String.concat(~sep=", ", List.init(n, ~f=string_of_int)) ++ "]";

let constructor_value = () => {
  let (pruned, truncated) =
    TermPrune.prune(~budget=20, exp_of("Some(" ++ ints(200) ++ ")"));
  check(bool, "truncated", true, truncated);
  check(bool, "elision marked", true, TermPrune.has_elision(pruned));
  check(
    bool,
    "small enough to pass the display's size check",
    false,
    Web.EvalResult.exceeds_display_budget(pruned),
  );
  check(
    bool,
    "still reads as truncated",
    true,
    Web.EvalResult.value_truncated(pruned),
  );
  switch (pruned.term) {
  | Ap(_, { term: Constructor("Some", _), _ }, _) => ()
  | _ => fail("the outer constructor was lost")
  };
};

let list_tail = () => {
  let (pruned, truncated) = TermPrune.prune(~budget=20, exp_of(ints(200)));
  check(bool, "truncated", true, truncated);
  check(bool, "elision marked", true, TermPrune.has_elision(pruned));
  switch (pruned.term) {
  | ListLit(items) =>
    check(bool, "a head survives", true, List.length(items) > 1)
  | _ => fail("expected a list")
  };
};

let own_holes = () => {
  let e = exp_of("(?, 1, [?])");
  let (pruned, truncated) = TermPrune.prune(~budget=100, e);
  check(bool, "not truncated", false, truncated);
  check(bool, "intact", true, phys_equal(pruned, e));
  check(bool, "no elision", false, TermPrune.has_elision(e));
  check(
    bool,
    "not truncated for display",
    false,
    Web.EvalResult.value_truncated(e),
  );
};

let size = (e: Exp.t): int =>
  Option.value_exn(TermPrune.size_within(Int.max_value, e));

/* at exactly its size a value comes back whole; one node less and
   something is elided, and the flag says so only then */
let at_the_budget = (src: string, ()) => {
  let e = exp_of(src);
  let n = size(e);
  let (pruned, truncated) = TermPrune.prune(~budget=n, e);
  check(bool, "at the budget: not truncated", false, truncated);
  check(bool, "at the budget: intact", true, phys_equal(pruned, e));
  let (pruned, truncated) = TermPrune.prune(~budget=n - 1, e);
  check(bool, "one under: truncated", true, truncated);
  check(
    bool,
    "one under: elision marked",
    true,
    TermPrune.has_elision(pruned),
  );
};

let pairs = n =>
  "["
  ++ String.concat(
       ~sep=", ",
       List.init(n, ~f=i => sprintf("(%d, %d)", i, i)),
     )
  ++ "]";

/* a list of tuples charges each list and tuple node, so its size, not
   its leaf count, is what must fit */
let list_of_tuples = () => {
  let e = exp_of(pairs(50));
  let budget = size(e) - 1;
  let (pruned, truncated) = TermPrune.prune(~budget, e);
  check(bool, "truncated", true, truncated);
  check(bool, "elision marked", true, TermPrune.has_elision(pruned));
  check(bool, "not returned whole", false, phys_equal(pruned, e));
};

let tests = (
  "TermPrune",
  [
    test_case("an over-budget constructor value", `Quick, constructor_value),
    test_case("a long list keeps its head", `Quick, list_tail),
    test_case("a value's own holes are not elisions", `Quick, own_holes),
    test_case(
      "a list at exactly the budget",
      `Quick,
      at_the_budget(ints(30)),
    ),
    test_case(
      "a list of tuples at exactly the budget",
      `Quick,
      at_the_budget(pairs(30)),
    ),
    test_case(
      "a constructor at exactly the budget",
      `Quick,
      at_the_budget("Some((" ++ ints(10) ++ ", " ++ pairs(5) ++ "))"),
    ),
    test_case(
      "a list of tuples just over the budget",
      `Quick,
      list_of_tuples,
    ),
  ],
);
