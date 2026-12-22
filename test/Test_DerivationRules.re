/* What each derivation rule accepts and rejects. Judgements are written as a
   student writes them and pass through what the exercise mode does before it
   grades them: parsing, then resolving abbreviations, parentheses and
   context operations. */

open Alcotest;
open Haz3lcore;
open Language;

/* ----------------------- judgements as text ----------------------- */

let jdmt = (code: string): Drv.Exp.t =>
  switch (Parser.to_zipper(~root=Drv(Exp), code)) {
  | None => failf("could not parse %S", code)
  | Some(z) =>
    let term = MakeTerm.from_zip_for_sem(z, ~root=Drv(Exp)).term;
    let resolved =
      ValueChecker.CV.drv_transition(Environment.empty, term) |> Exp.term_of;
    switch (resolved) {
    | DrvQuote(Exp(d), _) when !DrvTerm.Any.contains_hole(Exp(d)) => d
    | _ => failf("%S is not a judgement", code)
    };
  };

/* ----------------------- one step at a time ----------------------- */

let accepts = (rule: Rule.t, (concl, prems)): bool =>
  RuleVerify.verify(RuleSpec.of_spec(rule), (concl, prems)) |> List.is_empty;

let check_step = (expected, rule, concl, prems) =>
  check(
    bool,
    Rule.show(rule)
    ++ ": "
    ++ concl
    ++ " from "
    ++ String.concat(~sep="; ", prems),
    expected,
    accepts(rule, (jdmt(concl), List.map(~f=jdmt, prems))),
  );
let correct = check_step(true);
let wrong = check_step(false);

let test_e_eq_t = () => {
  correct(E_Eq_T, "1 == 1 \\=/ True", ["1 \\=/ 1", "1 \\=/ 1"]);
  wrong(E_Eq_T, "1 == 2 \\=/ True", ["1 \\=/ 1", "2 \\=/ 2"]);
};

let tests = (
  "DerivationRules",
  [test_case("E_Eq_T compares its numbers", `Quick, test_e_eq_t)],
);
