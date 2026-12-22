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

let test_binder_annotations = () => {
  /* The repro of the finding, then the same binder annotated correctly. */
  let let_pair = ann => "[] |- let (x : " ++ ann ++ ", y) = (1, True) in x";
  let prems = [
    "[] |- (1, True) => Num * Bool",
    "[(x : Num), (y : Bool)] |- x => Num",
  ];
  wrong(S_LetPair, let_pair("Bool") ++ " => Num", prems);
  correct(S_LetPair, let_pair("Num") ++ " => Num", prems);

  let prems = ["[] |- 1 : Num", "[x : Num] |- x : Num"];
  wrong(T_Let, "[] |- (let (x : Bool) = 1 in x) : Num", prems);
  correct(T_Let, "[] |- (let (x : Num) = 1 in x) : Num", prems);
  correct(T_Let, "[] |- (let x = 1 in x) : Num", prems);

  let prems = ["[x : Num] |- x : Num"];
  wrong(T_Fun, "[] |- (fun (x : Bool) -> x) : (Num -> Num)", prems);
  correct(T_Fun, "[] |- (fun (x : Num) -> x) : (Num -> Num)", prems);

  /* Evaluation does not look at annotations. */
  correct(
    E_Let,
    "(let (x : Bool) = 1 in x) \\=/ 1",
    ["1 \\=/ 1", "1 \\=/ 1"],
  );
};

let test_let_ann = () => {
  let num = "(let x : Num = 1 in x)";
  wrong(
    T_LetAnn,
    "|- " ++ num ++ " : Bool",
    ["|- 1 : Num", "[x : Bool] |- x : Bool"],
  );
  correct(
    T_LetAnn,
    "|- " ++ num ++ " : Num",
    ["|- 1 : Num", "[x : Num] |- x : Num"],
  );
  wrong(
    S_LetAnn,
    "|- " ++ num ++ " => Bool",
    ["|- 1 <= Num", "[x : Bool] |- x => Bool"],
  );
  correct(
    S_LetAnn,
    "|- " ++ num ++ " => Num",
    ["|- 1 <= Num", "[x : Num] |- x => Num"],
  );
  wrong(
    A_LetAnn,
    "|- " ++ num ++ " <= Bool",
    ["|- 1 <= Num", "[x : Bool] |- x <= Bool"],
  );
  correct(
    A_LetAnn,
    "|- " ++ num ++ " <= Num",
    ["|- 1 <= Num", "[x : Num] |- x <= Num"],
  );
};

let test_fix_ann = () => {
  let concl = "|- (fix (x : Num) -> y) : Num";
  wrong(T_FixAnn, concl, ["[y : Num] |- y : Num"]);
  wrong(T_FixAnn, concl, ["[x : Bool] |- y : Num"]);
  correct(T_FixAnn, concl, ["[x : Num] |- y : Num"]);
};

let test_a_case_gt = () => {
  let prems = branch => [
    "|- s => Num + Bool",
    "matched_sum Num + Bool with Num + Bool",
    "[x : Num] |- p <= " ++ branch,
    "[y : Bool] |- q <= " ++ branch,
  ];
  let concl = "|- case s | L(x) => p | R(y) => q end <= Num";
  wrong(A_Case_GT, concl, prems("Bool"));
  correct(A_Case_GT, concl, prems("Num"));
};

let test_s_if_gt = () => {
  let prems = arrow => [
    "|- b <= Bool",
    "|- p " ++ arrow ++ " Num",
    "|- q " ++ arrow ++ " ?",
  ];
  let concl = "|- (if b then p else q) => Num";
  correct(S_If_GT, concl, prems("=>"));
  wrong(S_If_GT, concl, prems(":"));
};

let test_e_let_pair = () => {
  let step = (result, verdict) =>
    verdict(
      Rule.E_LetPair,
      "(let (x, y) = p in y) \\=/ " ++ result,
      ["p \\=/ (1, fun u -> x)", result ++ " \\=/ " ++ result],
    );
  step("(fun u -> x)", correct);
  step("(fun u -> 1)", wrong);
  /* Neither value changes the other, in either order. */
  correct(
    E_LetPair,
    "(let (x, y) = p in x + y) \\=/ 3",
    ["p \\=/ (y, x)", "y + x \\=/ 3"],
  );
  /* The second binder shadows the first when they have the same name. */
  correct(
    E_LetPair,
    "(let (x, x) = p in x) \\=/ 2",
    ["p \\=/ (1, 2)", "2 \\=/ 2"],
  );
  /* What the student sees. */
  let shown =
    RuleSpec.of_spec(E_LetPair).tests
    |> List.map(~f=test =>
         ExpToSegment.drv_formula_to_pretty(test, Jdmt)
         |> Printer.of_segment(~holes="?", _)
         |> String.filter(~f=c => !Char.equal(c, ' '))
       );
  check(
    list(string),
    "side condition",
    ["e_body'=[v1,v2/x,y]e_body"],
    shown,
  );
};

let test_roll_open_type = () => {
  let t = "(rec a -> (c + rec c -> a))";
  let unrolled = binder => "(c + rec " ++ binder ++ " -> " ++ t ++ ")";
  correct(T_Roll, "|- roll(z) : " ++ t, ["|- z : " ++ unrolled("d")]);
  wrong(T_Roll, "|- roll(z) : " ++ t, ["|- z : " ++ unrolled("c")]);
  correct(T_Unroll, "|- unroll(z) : " ++ unrolled("d"), ["|- z : " ++ t]);
  wrong(T_Unroll, "|- unroll(z) : " ++ unrolled("c"), ["|- z : " ++ t]);
};

let test_contexts = () => {
  /* A hypothesis that is there already, and spacing. */
  correct(Implies_I, "[A] |- A ==> B", ["[A] |- B"]);
  correct(Implies_I, "[ A ] |- ( A ) ==> B", ["[A] |- B"]);
  /* Any order. */
  correct(Implies_I, "[A] |- B ==> A", ["[A, B] |- A"]);
  correct(Implies_I, "[A] |- B ==> A", ["[B, A] |- A"]);
  correct(And_I, "[A, B] |- A /\\ B", ["[B, A] |- A", "[A, B] |- B"]);
  let id = "(fun x -> x) : (Num -> Num)";
  correct(
    T_Fun,
    "[y : Bool] |- " ++ id,
    ["[(y : Bool), (x : Num)] |- x : Num"],
  );
  /* A new x replaces the old one wherever that is. */
  let outer = "[(y : Bool), (x : Bool)] |- ";
  correct(T_Fun, outer ++ id, ["[(y : Bool), (x : Num)] |- x : Num"]);
  wrong(T_Fun, outer ++ id, ["[(y : Bool), (x : Bool)] |- x : Num"]);
  wrong(
    T_Fun,
    outer ++ id,
    ["[(x : Num), (y : Bool), (x : Bool)] |- x : Num"],
  );
  wrong(Implies_I, "[A] |- B ==> A", ["[B] |- A"]);
  wrong(Implies_I, "[A] |- B ==> A", ["[A, B, C] |- A"]);
};

let tests = (
  "DerivationRules",
  [
    test_case("E_Eq_T compares its numbers", `Quick, test_e_eq_t),
    test_case(
      "binder annotations are checked",
      `Quick,
      test_binder_annotations,
    ),
    test_case("LetAnn rules check the context", `Quick, test_let_ann),
    test_case("T_FixAnn checks the context", `Quick, test_fix_ann),
    test_case("A_Case_GT checks the branches", `Quick, test_a_case_gt),
    test_case("S_If_GT synthesizes the branches", `Quick, test_s_if_gt),
    test_case("E_LetPair substitutes at once", `Quick, test_e_let_pair),
    test_case("unrolling an open type", `Quick, test_roll_open_type),
    test_case("contexts are sets of hypotheses", `Quick, test_contexts),
  ],
);
