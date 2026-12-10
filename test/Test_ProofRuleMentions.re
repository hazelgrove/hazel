open Alcotest;

/* `NewProofRule.mentions_any` answers "does this fact mention x free?" for the
 * prover's capture tests (`NewProofCtx.of_theorem_ctx`'s `is_captured`,
 * `ProofCheck`'s generalize). It walks the rule directly rather than
 * running statics on it, which overflows a browser worker's stack on
 * docs/stlc-progress-example.hazel (see `test/run_node.sh` for why the
 * suite doesn't see stack limits).
 *
 * These pin occurrence, shadowing by every binding form the walk
 * special-cases, and the reach into assumptions and into expressions
 * nested under types. */

let parse_exp = (s: string) =>
  switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
  | Some(e) => e
  | None => Alcotest.fail("Failed to parse expression: " ++ s)
  };

let mentions = (name: string, src: string): bool =>
  Language.NewProofRule.mentions_any(
    Language.NewProofRule.exp_to_rule(parse_exp(src)),
    [name],
  );

let check_mentions = (~expected: bool, name, src, ()) =>
  check(
    bool,
    (expected ? "mentions " : "does not mention ") ++ name ++ ": " ++ src,
    expected,
    mentions(name, src),
  );

let tests = [
  (
    "NewProofRule.mentions_any",
    [
      test_case(
        "free occurrence in the conclusion",
        `Quick,
        check_mentions(~expected=true, "x", "x == 1"),
      ),
      test_case(
        "absent name",
        `Quick,
        check_mentions(~expected=false, "y", "x == 1"),
      ),
      test_case(
        "free occurrence in an assumption",
        `Quick,
        check_mentions(~expected=true, "x", "x == 1 ==> 2 == 2"),
      ),
      test_case(
        "the rule's own forall binder is not a mention",
        `Quick,
        check_mentions(~expected=false, "x", "forall x: Int -> x == 1"),
      ),
      test_case(
        "a rule binder shadows only itself",
        `Quick,
        check_mentions(~expected=true, "y", "forall x: Int -> x == y"),
      ),
      test_case(
        "shadowed by an inner fun binder",
        `Quick,
        check_mentions(~expected=false, "x", "(fun x -> x)(1) == 1"),
      ),
      test_case(
        "free under an inner fun binder",
        `Quick,
        check_mentions(~expected=true, "x", "(fun y -> x)(1) == 1"),
      ),
      test_case(
        "shadowed by an inner let binder",
        `Quick,
        check_mentions(~expected=false, "x", "(let x = 1 in x) == 1"),
      ),
      test_case(
        "free in an inner let's body",
        `Quick,
        check_mentions(~expected=true, "x", "(let y = 1 in x) == 1"),
      ),
      test_case(
        "free in an inner let's definition, which its binder doesn't scope over",
        `Quick,
        check_mentions(~expected=true, "x", "(let x = x in x) == 1"),
      ),
      test_case(
        "free in a theorem's body: its name binds no variable",
        `Quick,
        check_mentions(
          ~expected=true,
          "t",
          "(theorem t = true proof ? in t) == 1",
        ),
      ),
      test_case(
        "free in a theorem's statement",
        `Quick,
        check_mentions(
          ~expected=true,
          "t",
          "(theorem t = t proof ? in true) == true",
        ),
      ),
      test_case(
        "shadowed by a case branch's pattern",
        `Quick,
        check_mentions(~expected=false, "x", "(case 1 | x => x end) == 1"),
      ),
      test_case(
        "free in a case scrutinee that a branch shadows",
        `Quick,
        check_mentions(~expected=true, "x", "(case x | x => x end) == 1"),
      ),
      test_case(
        "shadowed by an inner forall",
        `Quick,
        check_mentions(
          ~expected=false,
          "x",
          "(forall x: Int -> x == 1) == true",
        ),
      ),
    ],
  ),
];
