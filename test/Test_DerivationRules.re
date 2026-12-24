/* What each derivation rule accepts and rejects. Judgements are written as a
   student writes them and pass through what the exercise mode does before it
   grades them: parsing, then resolving abbreviations, parentheses and
   context operations. */

open Alcotest;
open Haz3lcore;
open Language;

/* ----------------------- judgements as text ----------------------- */

/* Text that is no judgement, whatever it is instead, fails the test. */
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

/* A part of a judgement on its own, read out of a judgement around it. Each
   expects the one form it wrote; any other, of whatever constructor, is a
   mistake in the test and fails it. */
let exp_part = (code: string): Drv.Any.t =>
  switch (Drv.Exp.term_of(jdmt("val " ++ code ++ " end"))) {
  | Val(e) => Exp(e)
  | _ => failf("%S is not an expression", code)
  };
let typ_part = (code: string): Drv.Any.t =>
  switch (Drv.Exp.term_of(jdmt("[] |- valid " ++ code ++ " end"))) {
  | Entail(_, { term: Type(t), _ }) => Typ(t)
  | _ => failf("%S is not a type", code)
  };
let pat_part = (code: string): Drv.Any.t =>
  switch (Drv.Exp.term_of(jdmt("val fun " ++ code ++ " -> 0 end"))) {
  | Val({ term: Fun(p, _), _ }) => Pat(p)
  | _ => failf("%S is not a pattern", code)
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

  let prems = [
    "[] |- (1, True) => Num * Bool",
    "matched_prod Num * Bool with Num * Bool",
    "[(x : Num), (y : Bool)] |- x => Num",
  ];
  wrong(S_LetPair_GT, let_pair("Bool") ++ " => Num", prems);
  correct(S_LetPair_GT, let_pair("Num") ++ " => Num", prems);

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

/* The variable rules ask for a variable, even if the context says the type of
   something else. */
let test_var_rules = () =>
  List.iter(
    [(Rule.T_Var, ":"), (S_Var, "=>")],
    ~f=((rule, judge)) => {
      let step = (verdict, e) =>
        verdict(
          rule,
          "[" ++ e ++ " : Num] |- " ++ e ++ " " ++ judge ++ " Num",
          [],
        );
      step(correct, "x");
      step(wrong, "1");
    },
  );

/* A blank binder is not yet right, but can be filled in. */
let test_blank_binders = () => {
  let e = (term: Drv.Exp.term) => Drv.Exp.fresh(term);
  let is_partial = (rule, concl, prems) => {
    let res = RuleVerify.verify(RuleSpec.of_spec(rule), (concl, prems));
    check(
      bool,
      Rule.show(rule) ++ ": not correct",
      false,
      List.is_empty(res),
    );
    check(
      bool,
      Rule.show(rule) ++ ": partly correct",
      true,
      RuleVerify.all_partial_correct(res) |> Option.is_some,
    );
  };

  /* In a type. */
  let num: Drv.Typ.t = Drv.Typ.fresh(Num);
  let blank: Drv.TPat.t = IdTagged.fresh(Hole(EmptyHole): Drv.TPat.term);
  let entails = t => e(Entail(e(Ctx([])), e(Type(t))));
  is_partial(
    TV_Rec,
    entails(Drv.Typ.fresh(Rec(blank, num))),
    [entails(num)],
  );

  /* In one of two copies of the value of a `let`. */
  let fun_ = (x: Drv.Pat.term) => e(Fun(IdTagged.fresh(x), e(Var("y"))));
  let eval = (a, b) => e(Eval(a, b));
  let y = e(Var("y"));
  let let_ =
    e(Let(IdTagged.fresh(Var("x"): Drv.Pat.term), y, fun_(Var("u"))));
  is_partial(
    E_Let,
    eval(let_, fun_(Hole(EmptyHole))),
    [eval(y, y), eval(fun_(Var("u")), fun_(Var("a")))],
  );
};

/* What the student sees of a side condition that extends the context. */
let test_binding_side_condition = () =>
  check(
    list(string),
    "side condition",
    ["gamma'=(x:t_def)::gamma"],
    RuleSpec.of_spec(T_Let).tests
    |> List.map(~f=test =>
         ExpToSegment.drv_formula_to_pretty(test, Jdmt)
         |> Printer.of_segment(~holes="?", _)
         |> String.filter(~f=c => !Char.equal(c, ' '))
       ),
  );

let test_roll_open_type = () => {
  let t = "(rec a -> (c + rec c -> a))";
  let unrolled = binder => "(c + rec " ++ binder ++ " -> " ++ t ++ ")";
  correct(T_Roll, "|- roll(z) : " ++ t, ["|- z : " ++ unrolled("d")]);
  wrong(T_Roll, "|- roll(z) : " ++ t, ["|- z : " ++ unrolled("c")]);
  correct(T_Unroll, "|- unroll(z) : " ++ unrolled("d"), ["|- z : " ++ t]);
  wrong(T_Unroll, "|- unroll(z) : " ++ unrolled("c"), ["|- z : " ++ t]);

  /* Unrolling replaces the variable in every form of type. */
  List.iter(
    [
      (a => "(" ++ a ++ " -> Num)", "(Num -> Num)"),
      (a => "(Num * " ++ a ++ ")", "(Num * Num)"),
    ],
    ~f=((body, unchanged)) => {
      let t = "(rec a -> " ++ body("a") ++ ")";
      let step = (verdict, unrolled) =>
        verdict(
          Rule.T_Unroll,
          "|- unroll(z) : " ++ unrolled,
          ["|- z : " ++ t],
        );
      step(correct, body(t));
      step(wrong, body("a"));
      step(wrong, unchanged);
    },
  );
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

/* A context with a hole is partly correct if some way to fill the hole makes
   it the right one, wherever the hole is. */
let test_contexts_with_holes = () => {
  let v = (x): Drv.Exp.t => Drv.Exp.fresh(Var(x));
  let hole = (): Drv.Exp.t => Drv.Exp.fresh(Hole(EmptyHole));
  let (a, b) = (v("A"), v("B"));
  let is_partial = (expected, msg, conclusion, premise) => {
    let entails = (ctx, p) =>
      Drv.Exp.fresh(Entail(Drv.Exp.fresh(Ctx(ctx)), p));
    let res =
      RuleVerify.verify(
        RuleSpec.of_spec(And_I),
        (
          entails(conclusion, Drv.Exp.fresh(And(a, b))),
          [entails(premise, a), entails(conclusion, b)],
        ),
      );
    check(bool, msg ++ ": not correct", false, List.is_empty(res));
    check(
      bool,
      msg ++ ": partly correct",
      expected,
      RuleVerify.all_partial_correct(res) |> Option.is_some,
    );
  };
  is_partial(true, "[A, B], [?, B]", [a, b], [hole(), b]);
  is_partial(true, "[A, B], [B, ?]", [a, b], [b, hole()]);
  is_partial(true, "[B, ?], [A, B]", [b, hole()], [a, b]);
  is_partial(true, "[A, B], [?, ?]", [a, b], [hole(), hole()]);
  is_partial(true, "a repeated hypothesis: [A], [A, ?]", [a], [a, hole()]);
  is_partial(false, "[A, B], [C, ?]", [a, b], [v("C"), hole()]);
  is_partial(false, "one hole for two: [A, B], [?]", [a, b], [hole()]);
  is_partial(false, "nothing to fill in: [], [?]", [], [hole()]);
  is_partial(false, "no hole: [A, B], [B]", [a, b], [b]);
  /* A repeated hypothesis is one hypothesis. */
  is_partial(true, "[A, A, B], [?, B]", [a, a, b], [hole(), b]);
  is_partial(false, "[A, A, B], [?]", [a, a, b], [hole()]);
  /* Two that must differ cannot both be the same one. */
  let conj = (p, q): Drv.Exp.t => Drv.Exp.fresh(And(p, q));
  let c = v("C");
  is_partial(
    false,
    "[A /\\ ?, B /\\ ?], [? /\\ C]",
    [conj(a, hole()), conj(b, hole())],
    [conj(hole(), c)],
  );
  is_partial(
    true,
    "[A /\\ ?, B /\\ ?], [? /\\ C, ?]",
    [conj(a, hole()), conj(b, hole())],
    [conj(hole(), c), hole()],
  );
  is_partial(
    true,
    "[A /\\ ?, ? /\\ B], [A /\\ B]",
    [conj(a, hole()), conj(hole(), b)],
    [conj(a, b)],
  );
  /* The first choice for A must make way for B. */
  is_partial(
    true,
    "[A /\\ C, B /\\ C], [? /\\ C, A /\\ ?]",
    [conj(a, c), conj(b, c)],
    [conj(hole(), c), conj(a, hole())],
  );
  is_partial(
    true,
    "[A /\\ C, B /\\ C], [A /\\ ?, ? /\\ C]",
    [conj(a, c), conj(b, c)],
    [conj(a, hole()), conj(hole(), c)],
  );
  /* Trying all ways to fill these would take forever. */
  let many = List.init(30, ~f=i => v("P" ++ string_of_int(i)));
  let holes = n => List.init(n, ~f=_ => hole());
  is_partial(false, "30 hypotheses, 29 holes", many, holes(29));
  is_partial(true, "30 hypotheses, 30 holes", many, holes(30));
};

/* The types are checked in a context that can be any part of the step's. */
let test_type_validity_context = () => {
  let check = (rule, concl, last) => {
    let step = (verdict, gamma, delta) =>
      verdict(
        rule,
        gamma ++ " |- " ++ concl,
        [delta ++ " |- valid a end"] @ last(gamma),
      );
    let gamma = "[valid a end, (z : a)]";
    step(correct, gamma, "[valid a end]");
    step(correct, gamma, gamma);
    step(wrong, "[(z : a)]", "[valid a end]");
  };
  let under_x = (e, gamma) => [
    "(x : a) :: " ++ gamma ++ " |- " ++ e ++ " : a",
  ];
  check(T_FunAnn_TV, "(fun (x : a) -> x) : (a -> a)", under_x("x"));
  check(T_FixAnn_TV, "(fix (x : a) -> x) : a", under_x("x"));
  check(T_LetAnn_TV, "(let x : a = z in x) : a", gamma =>
    [gamma ++ " |- z : a"] @ under_x("x", gamma)
  );
};

/* Terms that differ only in the names of bound variables are the same. A
   substitution that has to rename a binder can take any fresh name. */
let test_bound_names = () => {
  let step = (verdict, body, result) =>
    verdict(
      Rule.E_Let,
      "(let x = y in " ++ body ++ ") \\=/ " ++ result,
      ["y \\=/ y", result ++ " \\=/ " ++ result],
    );
  let body = "(fun y -> x + y)";
  step(correct, body, "(fun y' -> y + y')");
  step(correct, body, "(fun z -> y + z)");
  step(wrong, body, "(fun y -> y + y)");
  step(wrong, body, "(fun z -> y + y)");
  step(wrong, body, "(fun z -> z + z)");
  step(wrong, body, "(fun z -> z + y)");

  let body = "(fix y -> x + y)";
  step(correct, body, "(fix z -> y + z)");
  step(wrong, body, "(fix z -> z + y)");

  /* A let binds in its body only. */
  let body = "(let y = y in x + y)";
  step(correct, body, "(let z = y in y + z)");
  step(wrong, body, "(let z = z in y + z)");

  let body = "(let (y, w) = p in x + y * w)";
  step(correct, body, "(let (a, b) = p in y + a * b)");
  step(wrong, body, "(let (a, b) = p in y + b * a)");

  /* Each branch has its own binder. */
  let case = (l, e1, r, e2) =>
    "(case p | L("
    ++ l
    ++ ") => "
    ++ e1
    ++ " | R("
    ++ r
    ++ ") => "
    ++ e2
    ++ " end)";
  let body = case("y", "x + y", "u", "x + u");
  step(correct, body, case("a", "y + a", "b", "y + b"));
  step(wrong, body, case("a", "y + b", "b", "y + b"));

  /* The innermost binder counts, on both sides. */
  let body = "(fun u -> fun u -> x + u)";
  step(correct, body, "(fun a -> fun b -> y + b)");
  step(wrong, body, "(fun a -> fun b -> y + a)");
  let body = "(fun a -> fun b -> x + a)";
  step(wrong, body, "(fun u -> fun u -> y + u)");

  /* An annotation still counts. */
  let body = "(fun (y : Num) -> x + y)";
  step(correct, body, "(fun (z : Num) -> y + z)");
  step(wrong, body, "(fun (z : Bool) -> y + z)");

  /* A binder with an annotation is not one without. */
  let body = "(fun (u : Num) -> x)";
  step(correct, body, "(fun (w : Num) -> y)");
  step(wrong, body, "(fun w -> y)");
  step(wrong, "(fun u -> x)", "(fun (w : Num) -> y)");

  /* Substitution reaches into every form. */
  List.iter(
    [
      a => "(-" ++ a ++ ")",
      a => "(if " ++ a ++ " then 1 else 2)",
      a => "(if True then " ++ a ++ " else " ++ a ++ ")",
      a => a ++ ".fst",
      a => a ++ ".snd",
      a => "roll(" ++ a ++ ")",
      a => "unroll(" ++ a ++ ")",
    ],
    ~f=form => {
      step(correct, form("x"), form("y"));
      step(wrong, form("x"), form("x"));
    },
  );

  /* The same between a premise and the conclusion. */
  let applied = f =>
    check_step(
      _,
      Rule.T_Ap,
      "|- (fun x -> x)(1) : Num",
      ["|- " ++ f ++ " : (Num -> Num)", "|- 1 : Num"],
    );
  applied("(fun z -> z)", true);
  applied("(fun z -> x)", false);

  /* So does `==` between two quoted terms in a program. */
  let quote = (e): Exp.t =>
    Exp.fresh(DrvQuote(DrvGrammar.Exp(jdmt("val " ++ e ++ " end")), Jdmt));
  let equal = (e1, e2) => DHExp.poly_equal(quote(e1), quote(e2));
  check(
    option(bool),
    "bound",
    Some(true),
    equal("fun x -> x", "fun z -> z"),
  );
  check(
    option(bool),
    "free",
    Some(false),
    equal("fun x -> y", "fun z -> z"),
  );

  /* A variable that the context binds keeps its name. */
  let id = "|- (fun x -> x) : (Num -> Num)";
  correct(T_Fun, id, ["[x : Num] |- x : Num"]);
  wrong(T_Fun, id, ["[z : Num] |- z : Num"]);
};

/* ----------------------- every rule ----------------------- */

/* A correct step by a rule. Its metavariables stand for different things, so
   an agreement the rule asks for fails when one side changes. [free] lists
   the parts that a rule does not constrain, by what the rule says and not by
   what the checker does: a part the rule mentions once. [free_numbers] lists
   the same for a part that must be a number, or that in a comparison can be
   any number on the same side of the other one. [looks_up] says that the rule
   only asks for something to be in its context, so there can be more in it. */
type step = {
  concl: string,
  prems: list(string),
  looks_up: bool,
  free: list(Drv.Any.t),
  free_numbers: list(Drv.Any.t),
};

let step = (rule: Rule.t): step => {
  let mk = (~looks_up=false, ~free=[], ~free_numbers=[], concl, prems) => {
    concl,
    prems,
    looks_up,
    free,
    free_numbers: List.map(~f=exp_part, free_numbers),
  };
  /* A context, and the same with x or y in it. */
  let g = "[z : c] |- ";
  let gx = "[(x : Num), (z : c)] |- ";
  let gy = "[(y : Bool), (z : c)] |- ";
  let gxy = "[(x : Num), (y : Bool), (z : c)] |- ";
  let any_ctx = exp_part("[z : c]");
  /* A context of type variables, one of propositions. */
  let d = "[valid a end] |- ";
  let any_delta = exp_part("[valid a end]");
  let h = "[D] |- ";

  let case = (e1, e2) =>
    "(case p | L(x) => " ++ e1 ++ " | R(y) => " ++ e2 ++ " end)";
  let arith = (op, judge, t) =>
    mk(
      g ++ "(p " ++ op ++ " q) " ++ t,
      [g ++ "p " ++ judge ++ " Num", g ++ "q " ++ judge ++ " Num"],
    );
  let eval_op = (~free_numbers=[], op, n1, n2, result) =>
    mk(
      ~free_numbers,
      "(p " ++ op ++ " q) \\=/ " ++ result,
      ["p \\=/ " ++ n1, "q \\=/ " ++ n2],
    );

  switch (rule) {
  | C_Refl => mk("consistent Num ~ Num", [])
  | C_UnkL => mk("consistent ? ~ Num", [], ~free=[typ_part("Num")])
  | C_UnkR => mk("consistent Num ~ ?", [], ~free=[typ_part("Num")])
  | C_Sum =>
    mk(
      "consistent Num + Bool ~ a + b",
      ["consistent Num ~ a", "consistent Bool ~ b"],
    )
  | C_Prod =>
    mk(
      "consistent Num * Bool ~ a * b",
      ["consistent Num ~ a", "consistent Bool ~ b"],
    )
  | C_Arrow =>
    mk(
      "consistent Num -> Bool ~ a -> b",
      ["consistent Num ~ a", "consistent Bool ~ b"],
    )
  | MS_Hole => mk("matched_sum ? with ? + ?", [])
  | MS_Sum => mk("matched_sum Num + Bool with Num + Bool", [])
  | MP_Hole => mk("matched_prod ? with ? * ?", [])
  | MP_Prod => mk("matched_prod Num * Bool with Num * Bool", [])
  | MA_Hole => mk("matched_arrow ? with ? -> ?", [])
  | MA_Arrow => mk("matched_arrow Num -> Bool with Num -> Bool", [])

  | TV_Num => mk(d ++ "valid Num end", [], ~free=[any_delta])
  | TV_Bool => mk(d ++ "valid Bool end", [], ~free=[any_delta])
  | TV_Unit => mk(d ++ "valid Unit end", [], ~free=[any_delta])
  | TV_Arrow =>
    mk(
      d ++ "valid Num -> Bool end",
      [d ++ "valid Num end", d ++ "valid Bool end"],
    )
  | TV_Prod =>
    mk(
      d ++ "valid Num * Bool end",
      [d ++ "valid Num end", d ++ "valid Bool end"],
    )
  | TV_Sum =>
    mk(
      d ++ "valid Num + Bool end",
      [d ++ "valid Num end", d ++ "valid Bool end"],
    )
  | TV_Rec =>
    mk(
      d ++ "valid rec b -> Num end",
      ["[valid a end, valid b end] |- valid Num end"],
    )
  | TV_TVar => mk(d ++ "valid a end", [], ~looks_up=true)

  | A_Subsumption => mk(g ++ "p <= Num", [g ++ "p => Num"])
  | A_Subsumption_GT =>
    mk(g ++ "p <= Num", [g ++ "p => Bool", "consistent Bool ~ Num"])
  | S_Hole => mk(g ++ "_ => ?", [], ~free=[any_ctx])

  | T_True => mk(g ++ "True : Bool", [], ~free=[any_ctx])
  | S_True => mk(g ++ "True => Bool", [], ~free=[any_ctx])
  | T_False => mk(g ++ "False : Bool", [], ~free=[any_ctx])
  | S_False => mk(g ++ "False => Bool", [], ~free=[any_ctx])
  | T_If =>
    mk(
      g ++ "(if b then p else q) : Num",
      [g ++ "b : Bool", g ++ "p : Num", g ++ "q : Num"],
    )
  | S_If =>
    mk(
      g ++ "(if b then p else q) => Num",
      [g ++ "b <= Bool", g ++ "p => Num", g ++ "q => Num"],
    )
  | S_If_GT =>
    mk(
      g ++ "(if b then p else q) => Num",
      [g ++ "b <= Bool", g ++ "p => Num", g ++ "q => ?"],
    )
  | A_If =>
    mk(
      g ++ "(if b then p else q) <= Num",
      [g ++ "b <= Bool", g ++ "p <= Num", g ++ "q <= Num"],
    )

  | T_Num => mk(g ++ "3 : Num", [], ~free=[any_ctx], ~free_numbers=["3"])
  | S_Num => mk(g ++ "3 => Num", [], ~free=[any_ctx], ~free_numbers=["3"])
  | T_Neg => mk(g ++ "(-p) : Num", [g ++ "p : Num"])
  | S_Neg => mk(g ++ "(-p) => Num", [g ++ "p <= Num"])
  | T_Plus => arith("+", ":", ": Num")
  | S_Plus => arith("+", "<=", "=> Num")
  | T_Minus => arith("-", ":", ": Num")
  | S_Minus => arith("-", "<=", "=> Num")
  | T_Times => arith("*", ":", ": Num")
  | S_Times => arith("*", "<=", "=> Num")
  | T_Lt => arith("<", ":", ": Bool")
  | S_Lt => arith("<", "<=", "=> Bool")
  | T_Gt => arith(">", ":", ": Bool")
  | S_Gt => arith(">", "<=", "=> Bool")
  | T_Eq => arith("==", ":", ": Bool")
  | S_Eq => arith("==", "<=", "=> Bool")

  | T_Var => mk("[x : Num] |- x : Num", [], ~looks_up=true)
  | S_Var => mk("[x : Num] |- x => Num", [], ~looks_up=true)
  | T_LetAnn =>
    mk(
      g ++ "(let x : Num = p in q) : Unit",
      [g ++ "p : Num", gx ++ "q : Unit"],
    )
  | T_LetAnn_TV =>
    mk(
      g ++ "(let x : Num = p in q) : Unit",
      ["[] |- valid Num end", g ++ "p : Num", gx ++ "q : Unit"],
    )
  | S_LetAnn =>
    mk(
      g ++ "(let x : Num = p in q) => Unit",
      [g ++ "p <= Num", gx ++ "q => Unit"],
    )
  | A_LetAnn =>
    mk(
      g ++ "(let x : Num = p in q) <= Unit",
      [g ++ "p <= Num", gx ++ "q <= Unit"],
    )
  | T_Let =>
    mk(g ++ "(let x = p in q) : Unit", [g ++ "p : Num", gx ++ "q : Unit"])
  | S_Let =>
    mk(g ++ "(let x = p in q) => Unit", [g ++ "p => Num", gx ++ "q => Unit"])
  | A_Let =>
    mk(g ++ "(let x = p in q) <= Unit", [g ++ "p => Num", gx ++ "q <= Unit"])

  | T_FunAnn =>
    mk(g ++ "(fun (x : Num) -> p) : (Num -> Bool)", [gx ++ "p : Bool"])
  | T_FunAnn_TV =>
    mk(
      g ++ "(fun (x : Num) -> p) : (Num -> Bool)",
      ["[] |- valid Num end", gx ++ "p : Bool"],
    )
  | S_FunAnn =>
    mk(g ++ "(fun (x : Num) -> p) => (Num -> Bool)", [gx ++ "p => Bool"])
  | A_FunAnn =>
    mk(g ++ "(fun (x : Num) -> p) <= (Num -> Bool)", [gx ++ "p <= Bool"])
  | A_FunAnn_GT =>
    mk(
      g ++ "(fun (x : Num) -> p) <= a",
      [
        "matched_arrow a with b -> Bool",
        "consistent Num ~ b",
        gx ++ "p <= Bool",
      ],
    )
  | T_Fun => mk(g ++ "(fun x -> p) : (Num -> Bool)", [gx ++ "p : Bool"])
  | A_Fun => mk(g ++ "(fun x -> p) <= (Num -> Bool)", [gx ++ "p <= Bool"])
  | A_Fun_GT =>
    mk(
      g ++ "(fun x -> p) <= a",
      ["matched_arrow a with Num -> Bool", gx ++ "p <= Bool"],
    )
  | T_Ap =>
    mk(g ++ "p(q) : Bool", [g ++ "p : (Num -> Bool)", g ++ "q : Num"])
  | S_Ap =>
    mk(g ++ "p(q) => Bool", [g ++ "p => (Num -> Bool)", g ++ "q <= Num"])
  | S_Ap_GT =>
    mk(
      g ++ "p(q) => Bool",
      [g ++ "p => a", "matched_arrow a with Num -> Bool", g ++ "q <= Num"],
    )

  | T_Triv => mk(g ++ "() : Unit", [], ~free=[any_ctx])
  | S_Triv => mk(g ++ "() => Unit", [], ~free=[any_ctx])
  | T_Pair =>
    mk(g ++ "(p, q) : (Num * Bool)", [g ++ "p : Num", g ++ "q : Bool"])
  | S_Pair =>
    mk(g ++ "(p, q) => (Num * Bool)", [g ++ "p => Num", g ++ "q => Bool"])
  | A_Pair =>
    mk(g ++ "(p, q) <= (Num * Bool)", [g ++ "p <= Num", g ++ "q <= Bool"])
  | A_Pair_GT =>
    mk(
      g ++ "(p, q) <= a",
      ["matched_prod a with Num * Bool", g ++ "p <= Num", g ++ "q <= Bool"],
    )
  | T_LetPair =>
    mk(
      g ++ "(let (x, y) = p in q) : Unit",
      [g ++ "p : (Num * Bool)", gxy ++ "q : Unit"],
    )
  | S_LetPair =>
    mk(
      g ++ "(let (x, y) = p in q) => Unit",
      [g ++ "p => (Num * Bool)", gxy ++ "q => Unit"],
    )
  | S_LetPair_GT =>
    mk(
      g ++ "(let (x, y) = p in q) => Unit",
      [g ++ "p => a", "matched_prod a with Num * Bool", gxy ++ "q => Unit"],
    )
  | A_LetPair =>
    mk(
      g ++ "(let (x, y) = p in q) <= Unit",
      [g ++ "p => (Num * Bool)", gxy ++ "q <= Unit"],
    )
  | A_LetPair_GT =>
    mk(
      g ++ "(let (x, y) = p in q) <= Unit",
      [g ++ "p => a", "matched_prod a with Num * Bool", gxy ++ "q <= Unit"],
    )
  | T_PrjL =>
    mk(
      g ++ "p.fst : Num",
      [g ++ "p : (Num * Bool)"],
      ~free=[typ_part("Bool")],
    )
  | S_PrjL =>
    mk(
      g ++ "p.fst => Num",
      [g ++ "p => (Num * Bool)"],
      ~free=[typ_part("Bool")],
    )
  | S_PrjL_GT =>
    mk(
      g ++ "p.fst => Num",
      [g ++ "p => a", "matched_prod a with Num * Bool"],
      ~free=[typ_part("Bool")],
    )
  | T_PrjR =>
    mk(
      g ++ "p.snd : Bool",
      [g ++ "p : (Num * Bool)"],
      ~free=[typ_part("Num")],
    )
  | S_PrjR =>
    mk(
      g ++ "p.snd => Bool",
      [g ++ "p => (Num * Bool)"],
      ~free=[typ_part("Num")],
    )
  | S_PrjR_GT =>
    mk(
      g ++ "p.snd => Bool",
      [g ++ "p => a", "matched_prod a with Num * Bool"],
      ~free=[typ_part("Num")],
    )

  | T_InjL =>
    mk(
      g ++ "L(p) : (Num + Bool)",
      [g ++ "p : Num"],
      ~free=[typ_part("Bool")],
    )
  | A_InjL =>
    mk(
      g ++ "L(p) <= (Num + Bool)",
      [g ++ "p <= Num"],
      ~free=[typ_part("Bool")],
    )
  | A_InjL_GT =>
    mk(
      g ++ "L(p) <= a",
      ["matched_sum a with Num + Bool", g ++ "p <= Num"],
      ~free=[typ_part("Bool")],
    )
  | T_InjR =>
    mk(
      g ++ "R(p) : (Num + Bool)",
      [g ++ "p : Bool"],
      ~free=[typ_part("Num")],
    )
  | A_InjR =>
    mk(
      g ++ "R(p) <= (Num + Bool)",
      [g ++ "p <= Bool"],
      ~free=[typ_part("Num")],
    )
  | A_InjR_GT =>
    mk(
      g ++ "R(p) <= a",
      ["matched_sum a with Num + Bool", g ++ "p <= Bool"],
      ~free=[typ_part("Num")],
    )
  | T_Case =>
    mk(
      g ++ case("q", "r") ++ " : Unit",
      [g ++ "p : (Num + Bool)", gx ++ "q : Unit", gy ++ "r : Unit"],
    )
  | S_Case =>
    mk(
      g ++ case("q", "r") ++ " => Unit",
      [g ++ "p => (Num + Bool)", gx ++ "q => Unit", gy ++ "r => Unit"],
    )
  | S_Case_GT =>
    mk(
      g ++ case("q", "r") ++ " => Num",
      [
        g ++ "p => a",
        "matched_sum a with Num + Bool",
        gx ++ "q => Num",
        gy ++ "r => ?",
      ],
    )
  | A_Case =>
    mk(
      g ++ case("q", "r") ++ " <= Unit",
      [g ++ "p => (Num + Bool)", gx ++ "q <= Unit", gy ++ "r <= Unit"],
    )
  | A_Case_GT =>
    mk(
      g ++ case("q", "r") ++ " <= Unit",
      [
        g ++ "p => a",
        "matched_sum a with Num + Bool",
        gx ++ "q <= Unit",
        gy ++ "r <= Unit",
      ],
    )

  | T_Fix => mk(g ++ "(fix x -> p) : Num", [gx ++ "p : Num"])
  | T_FixAnn => mk(g ++ "(fix (x : Num) -> p) : Num", [gx ++ "p : Num"])
  | T_FixAnn_TV =>
    mk(
      g ++ "(fix (x : Num) -> p) : Num",
      ["[] |- valid Num end", gx ++ "p : Num"],
    )
  | T_Roll =>
    mk(
      g ++ "roll(p) : (rec a -> (Num + a))",
      [g ++ "p : (Num + rec a -> (Num + a))"],
    )
  | T_Unroll =>
    mk(
      g ++ "unroll(p) : (Num + rec a -> (Num + a))",
      [g ++ "p : (rec a -> (Num + a))"],
    )

  | V_Num => mk("val 3 end", [], ~free_numbers=["3"])
  | V_True => mk("val True end", [])
  | V_False => mk("val False end", [])
  | V_Fun =>
    mk("val fun x -> p end", [], ~free=[pat_part("x"), exp_part("p")])
  | V_Pair => mk("val (p, q) end", ["val p end", "val q end"])
  | V_Triv => mk("val () end", [])
  | V_InjL => mk("val L(p) end", ["val p end"])
  | V_InjR => mk("val R(p) end", ["val p end"])
  | V_Roll => mk("val roll(p) end", ["val p end"])

  | E_Val => mk("p \\=/ p", ["val p end"])
  | E_If_T =>
    mk(
      "(if b then p else q) \\=/ 1",
      ["b \\=/ True", "p \\=/ 1"],
      ~free=[exp_part("q")],
    )
  | E_If_F =>
    mk(
      "(if b then p else q) \\=/ 1",
      ["b \\=/ False", "q \\=/ 1"],
      ~free=[exp_part("p")],
    )
  | E_Num => mk("3 \\=/ 3", [])
  | E_Neg => mk("(-p) \\=/ (-3)", ["p \\=/ 3"])
  | E_Plus => eval_op("+", "1", "2", "3")
  | E_Minus => eval_op("-", "3", "2", "1")
  | E_Times => eval_op("*", "3", "2", "6")
  | E_Lt_T => eval_op("<", "1", "2", "True", ~free_numbers=["2"])
  | E_Lt_F => eval_op("<", "2", "1", "False", ~free_numbers=["2"])
  | E_Gt_T => eval_op(">", "2", "1", "True", ~free_numbers=["2"])
  | E_Gt_F => eval_op(">", "1", "2", "False", ~free_numbers=["2"])
  | E_Eq_T => eval_op("==", "1", "1", "True")
  | E_Eq_F => eval_op("==", "1", "2", "False", ~free_numbers=["1", "2"])
  | E_Let => mk("(let x = p in x + 2) \\=/ 3", ["p \\=/ 1", "1 + 2 \\=/ 3"])
  | E_Ap =>
    mk("p(q) \\=/ 3", ["p \\=/ fun x -> x + 2", "q \\=/ 1", "1 + 2 \\=/ 3"])
  | E_Pair => mk("(p, q) \\=/ (1, 2)", ["p \\=/ 1", "q \\=/ 2"])
  | E_PrjL => mk("p.fst \\=/ 1", ["p \\=/ (1, 2)"], ~free=[exp_part("2")])
  | E_PrjR => mk("p.snd \\=/ 2", ["p \\=/ (1, 2)"], ~free=[exp_part("1")])
  | E_LetPair =>
    mk("(let (x, y) = p in x + y) \\=/ 3", ["p \\=/ (1, 2)", "1 + 2 \\=/ 3"])
  | E_InjL => mk("L(p) \\=/ L(1)", ["p \\=/ 1"])
  | E_InjR => mk("R(p) \\=/ R(1)", ["p \\=/ 1"])
  | E_Case_L =>
    mk(
      case("x + 2", "r") ++ " \\=/ 3",
      ["p \\=/ L(1)", "1 + 2 \\=/ 3"],
      ~free=[pat_part("y"), exp_part("r")],
    )
  | E_Case_R =>
    mk(
      case("q", "y + 2") ++ " \\=/ 3",
      ["p \\=/ R(1)", "1 + 2 \\=/ 3"],
      ~free=[pat_part("x"), exp_part("q")],
    )
  | E_Fix => mk("(fix x -> x + 2) \\=/ 3", ["(fix x -> x + 2) + 2 \\=/ 3"])
  | E_Roll => mk("roll(p) \\=/ roll(1)", ["p \\=/ 1"])
  | E_Unroll => mk("unroll(p) \\=/ 1", ["p \\=/ roll(1)"])

  | Assumption => mk("[A] |- A", [], ~looks_up=true)
  | And_I => mk(h ++ "A /\\ B", [h ++ "A", h ++ "B"])
  | And_E_L => mk(h ++ "A", [h ++ "A /\\ B"], ~free=[exp_part("B")])
  | And_E_R => mk(h ++ "B", [h ++ "A /\\ B"], ~free=[exp_part("A")])
  | Or_I_L => mk(h ++ "A \\/ B", [h ++ "A"], ~free=[exp_part("B")])
  | Or_I_R => mk(h ++ "A \\/ B", [h ++ "B"], ~free=[exp_part("A")])
  | Or_E => mk(h ++ "C", [h ++ "A \\/ B", "[A, D] |- C", "[B, D] |- C"])
  | Implies_I => mk(h ++ "A ==> B", ["[A, D] |- B"])
  | Implies_E => mk(h ++ "B", [h ++ "A ==> B", h ++ "A"])
  | Truth_I => mk(h ++ "Truth", [], ~free=[exp_part("[D]")])
  | Falsity_E => mk(h ++ "A", [h ++ "Falsity"], ~free=[exp_part("A")])
  };
};

/* ----------------------- changing one part ----------------------- */

/* What to put in place of a part: something of the same sort that differs
   from it, with the same children where that makes sense. No step above
   mentions w. */
let other_exps = (e: Drv.Exp.t): list(Drv.Exp.t) => {
  let w: Drv.Exp.term = Var("w");
  let terms: list(Drv.Exp.term) =
    switch (Drv.Exp.term_of(e)) {
    | NumLit(_) => [NumLit(Util.Bigint.of_int(99)), w]
    | Ctx([]) => [Ctx([Drv.Exp.fresh(w)])]
    | Ctx([_, ..._] as es) => [Ctx([]), Ctx([Drv.Exp.fresh(w), ...es])]
    | HasType(e, t) => [Syn(e, t), Ana(e, t)]
    | Syn(e, t) => [HasType(e, t), Ana(e, t)]
    | Ana(e, t) => [HasType(e, t), Syn(e, t)]
    | And(a, b) => [w, Or(a, b), And(b, a)]
    | Or(a, b) => [w, And(a, b), Or(b, a)]
    | Impl(a, b) => [w, And(a, b), Impl(b, a)]
    | BinOp(op, a, b) =>
      DrvGrammar.[Plus, Minus, Times, Lt, Gt, Eq]
      |> List.filter(~f=op' => !DrvGrammar.equal_op_bin(op, op'))
      |> List.map(~f=(op'): Drv.Exp.term => BinOp(op', a, b))
    | PrjL(e) => [w, PrjR(e)]
    | PrjR(e) => [w, PrjL(e)]
    | InjL(e) => [w, InjR(e)]
    | InjR(e) => [w, InjL(e)]
    /* Every other expression, of any form, differs from a variable that
       occurs nowhere. */
    | _ => [w]
    };
  List.map(~f=Drv.Exp.fresh, terms);
};

let other_typs = (t: Drv.Typ.t): list(Drv.Typ.t) =>
  [Drv.Typ.fresh(Var("w")), Drv.Typ.fresh(TypHole)]
  |> List.filter(~f=t' => !Drv.Typ.eq(t, t', ~skip_hole=false));

/* An annotation is a change only to a typing rule: evaluation ignores it. */
let other_pats = (~annotate: bool, p: Drv.Pat.t): list(Drv.Pat.t) => {
  let w: Drv.Pat.term = Var("w");
  let terms: list(Drv.Pat.term) =
    switch (Drv.Pat.term_of(p)) {
    | Var(_) =>
      let pair: Drv.Pat.term = Pair(p, Drv.Pat.fresh(w));
      annotate ? [w, pair, Cast(p, Drv.Typ.fresh(Var("w")))] : [w, pair];
    | Cast(p, _) => [w, Drv.Pat.term_of(p)]
    | InjL(p) => [w, InjR(p)]
    | InjR(p) => [w, InjL(p)]
    | Pair(p, q) => [w, Pair(q, p)]
    | Hole(_)
    | Quote(_)
    | Parens(_) => [w]
    };
  List.map(~f=Drv.Pat.fresh, terms);
};

let other_tpats = (_: Drv.TPat.t): list(Drv.TPat.t) => [
  Drv.TPat.fresh(Var("w")),
];

/* Every way to change one part of [d], with whether the step is still
   correct: whether the part is in a free one, and what replaces it can stand
   there. No rule has a pair where it shows a variable. */
let changes =
    (~annotate, ~looks_up, ~free, ~free_numbers, d: Drv.Exp.t)
    : list((Drv.Exp.t, bool)) => {
  let found = ref([]);
  let in_free = ref(false);
  /* Visits the parts in order. [put(x)] is [d] with [x] at this part. */
  let rec visit = (put: Drv.Any.t => Drv.Exp.t, part: Drv.Any.t) => {
    let outer = in_free^;
    in_free :=
      outer || List.exists(free, ~f=Drv.Any.eq(part, ~skip_hole=false));
    let others: list(Drv.Any.t) =
      switch (part) {
      | Exp(e) => other_exps(e) |> List.map(~f=(e): Drv.Any.t => Exp(e))
      | Pat(p) =>
        other_pats(~annotate, p) |> List.map(~f=(p): Drv.Any.t => Pat(p))
      | Typ(t) => other_typs(t) |> List.map(~f=(t): Drv.Any.t => Typ(t))
      | TPat(tp) =>
        other_tpats(tp) |> List.map(~f=(tp): Drv.Any.t => TPat(tp))
      };
    let is_free = in_free^;
    let is_free_number =
      List.exists(free_numbers, ~f=Drv.Any.eq(part, ~skip_hole=false));
    let still_correct = (x: Drv.Any.t) =>
      switch (x) {
      | Exp({ term: NumLit(_), _ }) => is_free || is_free_number
      /* What was there, and one more hypothesis. */
      | Exp({ term: Ctx([_, _, ..._]), _ }) => is_free || looks_up
      | Pat({ term: Pair(_), _ }) => false
      | Exp(_)
      | Pat(_)
      | Typ(_)
      | TPat(_) => is_free
      };
    found := List.map(others, ~f=x => (put(x), still_correct(x))) @ found^;
    List.iteri(children(part), ~f=(i, child) =>
      visit(x => put(replace_child(part, i, x)), child)
    );
    in_free := outer;
  }
  /* [f] applied to each child of [part], numbered in order. */
  and map_children = (f: (int, Drv.Any.t) => Drv.Any.t, part) => {
    let n = ref(-1);
    let at_root = ref(true);
    let visit = (wrap, unwrap, continue, x) =>
      if (at_root^) {
        at_root := false;
        continue(x);
      } else {
        incr(n);
        unwrap(f(n^, wrap(x)));
      };
    let bad = () => failwith("a change must keep the sort");
    Drv.Any.map_term(
      ~f_exp=
        visit(
          (e): Drv.Any.t => Exp(e),
          fun
          | Exp(e) => e
          | Pat(_)
          | Typ(_)
          | TPat(_) => bad(),
        ),
      ~f_pat=
        visit(
          (p): Drv.Any.t => Pat(p),
          fun
          | Pat(p) => p
          | Exp(_)
          | Typ(_)
          | TPat(_) => bad(),
        ),
      ~f_typ=
        visit(
          (t): Drv.Any.t => Typ(t),
          fun
          | Typ(t) => t
          | Exp(_)
          | Pat(_)
          | TPat(_) => bad(),
        ),
      ~f_tpat=
        visit(
          (tp): Drv.Any.t => TPat(tp),
          fun
          | TPat(tp) => tp
          | Exp(_)
          | Pat(_)
          | Typ(_) => bad(),
        ),
      part,
    );
  }
  and children = part => {
    let acc = ref([]);
    let _ =
      map_children(
        (_, child) => {
          acc := [child, ...acc^];
          child;
        },
        part,
      );
    List.rev(acc^);
  }
  and replace_child = (part, i, x) =>
    map_children((j, child) => i == j ? x : child, part);
  visit(
    fun
    | Exp(e) => e
    | Pat(_)
    | Typ(_)
    | TPat(_) => failwith("a change must keep the sort"),
    Exp(d),
  );
  found^;
};

let show_jdmt = (d: Drv.Exp.t): string =>
  ExpToSegment.drv_exp_to_pretty(
    ~settings=ExpToSegment.Settings.editable(~inline=true),
    ~sort=Jdmt,
    d,
  )
  |> Printer.of_segment(~holes="?", _);

let test_every_rule = () => {
  let failures =
    List.concat_map(
      Rule.all,
      ~f=rule => {
        let { concl, prems, looks_up, free, free_numbers } = step(rule);
        let (concl, prems) = (jdmt(concl), List.map(~f=jdmt, prems));
        let annotate =
          switch (RuleImage.of_kind(RuleImage.to_image(rule))) {
          | Typing
          | Synthesis
          | Analysis => true
          | TypeConsistency
          | TypeMatched
          | TypeValidity
          | Values
          | Evaluation
          | PropositionalLogic => false
          };
        let changes = changes(~annotate, ~looks_up, ~free, ~free_numbers);
        let changed_steps =
          List.map(changes(concl), ~f=((d, free)) => ((d, prems), free))
          @ List.concat_mapi(prems, ~f=(i, prem) =>
              List.map(changes(prem), ~f=((d, free)) =>
                (
                  (concl, List.mapi(prems, ~f=(j, p) => i == j ? d : p)),
                  free,
                )
              )
            );
        [((concl, prems), true), ...changed_steps]
        |> List.filter_map(~f=(((concl, prems) as s, expected)) =>
             Bool.equal(accepts(rule, s), expected)
               ? None
               : Some(
                   Rule.show(rule)
                   ++ (expected ? " rejects " : " accepts ")
                   ++ show_jdmt(concl)
                   ++ " from "
                   ++ (
                     prems
                     |> List.map(~f=show_jdmt)
                     |> String.concat(~sep="; ")
                   ),
                 )
           );
      },
    );
  check(list(string), "wrong verdicts", [], failures);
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
    test_case("unrolling a type", `Quick, test_roll_open_type),
    test_case("the variable rules take a variable", `Quick, test_var_rules),
    test_case("blank binders are partly correct", `Quick, test_blank_binders),
    test_case(
      "a side condition that binds, as shown",
      `Quick,
      test_binding_side_condition,
    ),
    test_case("names of bound variables", `Quick, test_bound_names),
    test_case("contexts are sets of hypotheses", `Quick, test_contexts),
    test_case(
      "contexts with holes are partly correct",
      `Quick,
      test_contexts_with_holes,
    ),
    test_case(
      "types are checked in a part of the context",
      `Quick,
      test_type_validity_context,
    ),
    test_case("every rule, changing one part", `Quick, test_every_rule),
  ],
);
