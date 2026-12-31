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

let show_jdmt = (d: Drv.Exp.t): string =>
  ExpToSegment.drv_exp_to_pretty(
    ~settings=ExpToSegment.Settings.editable(~inline=true),
    ~sort=Jdmt,
    d,
  )
  |> Printer.of_segment(~holes="?", _);

module Scopes = QCheck_Util.Terms;

let let_step = (body, answer) => {
  let eval = (e, v) => Drv.Exp.fresh(Eval(e, v));
  let y = Drv.Exp.fresh(Var("y"));
  let program = Drv.Exp.fresh(Let(Drv.Pat.fresh(Var("x")), y, body));
  accepts(E_Let, (eval(program, answer), [eval(y, y), eval(answer, answer)]));
};

/* Renaming the binders before substituting y for x or in the answer
   gives the same grade, with full credit exactly when y stays free. */
let renaming_preserves_grade = layers => {
  let body = Scopes.under_scopes(layers, ~leaf="x");
  let original = body(~binder=_ => "y");
  let renamed = body(~binder=i => "a" ++ string_of_int(i));
  let grade = (leaf, expected) => {
    let answer = Scopes.under_scopes(layers, ~binder=i => "b" ++ string_of_int(i), ~leaf);
    Bool.equal(let_step(original, answer), expected)
    && Bool.equal(let_step(renamed, answer), expected);
  };
  grade("y", true) && grade("b0", false);
};

let substitution_law =
  QuickAndSlow.law(
    ~quick=40,
    ~count=500,
    "renaming before or after substitution preserves the grade",
    QCheck.make(~print=layers => show_jdmt(Scopes.under_scopes(layers, ~binder=_ => "y", ~leaf="x")), Scopes.scopes(6)),
    renaming_preserves_grade,
  );

/* Each branch has its own scope. The other branch must also bind a variable. */
let test_case_binders = () => {
  let left = "case L(2) | L(x) => x | R(y) => x end";
  let right = "case R(2) | L(x) => y | R(y) => y end";
  let step = (verdict, rule, inj, l, r, result) =>
    verdict(rule, "case p | L(x) => " ++ l ++ " | R(y) => " ++ r ++ " end \\=/ 2",
      ["p \\=/ " ++ inj ++ "(1)", result ++ " \\=/ 2"]);
  step(correct, E_Case_L, "L", left, "r", "case L(2) | L(x) => x | R(y) => 1 end");
  step(wrong, E_Case_L, "L", left, "r", "case L(2) | L(x) => 1 | R(y) => 1 end");
  step(correct, E_Case_R, "R", "l", right, "case R(2) | L(x) => 1 | R(y) => y end");
  wrong(E_Case_L, "case p | L(x) => x | R((y,w)) => r end \\=/ 1", ["p \\=/ L(1)", "1 \\=/ 1"]);
  wrong(E_Case_R, "case p | L((x,w)) => l | R(y) => y end \\=/ 1", ["p \\=/ R(1)", "1 \\=/ 1"]);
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

let and_step = (context, premise) => {
  let e = Drv.Exp.fresh;
  let (a, b) = (e(Var("A")), e(Var("B")));
  let entails = (ctx, p) => e(Entail(e(Ctx(ctx)), p));
  RuleVerify.verify(
    RuleSpec.of_spec(And_I),
    (entails(context, e(And(a, b))), [entails(premise, a), entails(context, b)]),
  );
};

/* Permuting a premise keeps full credit. Hiding one distinct assumption
   gives partial credit, and deleting it makes the step wrong. */
let context_order = names => {
  let vars = List.map(~f=x => Drv.Exp.fresh(Var(x)));
  let grade = and_step(vars(List.sort(names, ~compare=String.compare)));
  let rest = vars(List.tl_exn(names));
  let partial = grade([Drv.Exp.fresh(Hole(EmptyHole)), ...rest]);
  let missing = grade(rest);
  List.is_empty(grade(vars(names)))
  && !List.is_empty(partial) && Option.is_some(RuleVerify.all_partial_correct(partial))
  && !List.is_empty(missing) && Option.is_none(RuleVerify.all_partial_correct(missing));
};

let context_law =
  QuickAndSlow.law(
    ~quick=20,
    ~count=120,
    "context order preserves grades and a blank differs from a deletion",
    QCheck.make(~print=String.concat(~sep=","),
      st => {
        let n = QCheck.Gen.int_range(2, 8, st);
        QCheck.Gen.shuffle_list(List.init(n, ~f=i => "P" ++ string_of_int(i)), st);
      }),
    context_order,
  );

/* A context with a hole is partly correct if some way to fill the hole makes
   it the right one, wherever the hole is. */
let test_contexts_with_holes = () => {
  let v = (x): Drv.Exp.t => Drv.Exp.fresh(Var(x));
  let hole = (): Drv.Exp.t => Drv.Exp.fresh(Hole(EmptyHole));
  let (a, b) = (v("A"), v("B"));
  let is_partial = (expected, msg, conclusion, premise) => {
    let res = and_step(conclusion, premise);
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

let test_recursive_glb = () => {
  let check_bound = (a, b, result) =>
    correct(S_If_GT, "|- (if c then p else q) => " ++ result,
      ["|- c <= Bool", "|- p => " ++ a, "|- q => " ++ b]);
  let left = "(rec a -> (a + ?))";
  let right = "(rec a -> (a + Num))";
  check_bound(left, right, right);
  check_bound(left, "(rec b -> (b + Num))", right);
  check_bound(left, "(rec b -> (b + a))", "(rec c -> (c + a))");
  wrong(S_If_GT, "|- (if c then p else q) => (rec a -> (a + a))",
    ["|- c <= Bool", "|- p => " ++ left, "|- q => (rec b -> (b + a))"]);
};

let t_fresh = (t: Drv.Typ.term): Drv.Typ.t => Drv.Typ.fresh(t);
let t_num = t_fresh(Num);
let t_hole = t_fresh(TypHole);

let check_glb = (~msg, t1, t2, expected) =>
  check(
    bool,
    msg,
    true,
    Drv.Typ.eq(Drv.Typ.glb(t1, t2), expected, ~skip_hole=false),
  );

let test_glb_parens = () => {
  let parens = t => t_fresh(Parens(t));
  check_glb(~msg="glb((Num), Num) = Num", parens(t_num), t_num, t_num);
  check_glb(~msg="glb(Num, (?)) = Num", t_num, parens(t_hole), t_num);
  check_glb(
    ~msg="glb((?), (Num)) = Num",
    parens(t_hole),
    parens(t_num),
    t_num,
  );
  check_glb(
    ~msg="glb((Num), (Num)) = Num",
    parens(t_num),
    parens(t_num),
    t_num,
  );
  let arrow = t_in => t_fresh(Arrow(t_in, t_num));
  check_glb(
    ~msg="glb((Num) -> Num, (Num) -> Num) = Num -> Num",
    arrow(parens(t_num)),
    arrow(parens(t_num)),
    arrow(t_num),
  );
  check_glb(
    ~msg="glb((Num), (?)) = Num",
    parens(t_num),
    parens(t_hole),
    t_num,
  );
};


let test_binder_annotations = () => {
  /* A pair binding has no separate annotated rule. */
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
  correct(T_LetAnn, "[] |- (let (x : Num) = 1 in x) : Num", prems);
  correct(T_Let, "[] |- (let x = 1 in x) : Num", prems);

  let prems = ["[x : Num] |- x : Num"];
  wrong(T_Fun, "[] |- (fun (x : Bool) -> x) : (Num -> Num)", prems);
  correct(T_FunAnn, "[] |- (fun (x : Num) -> x) : (Num -> Num)", prems);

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

/* An annotation needs its own rule even if the type happens to agree.
   In RecursiveALFA that rule also asks for a validity premise. */
let test_annotated_rules = () => {
  let id = "[] |- (fun (x : b) -> x) : (b -> b)";
  let body = "[x : b] |- x : b";
  wrong(T_Fun, id, [body]);
  wrong(T_FunAnn_TV, id, [body]);
  correct(T_FunAnn_TV, id, ["[] |- valid b end", body]);
  wrong(T_Fix, "[] |- (fix (x : b) -> x) : b", [body]);
  wrong(T_Let, "[] |- (let (x : b) = p in x) : b", ["[] |- p : b", body]);
};

/* The stored documentation examples should still earn full credit. */
let test_documentation = () => {
  module D = Web.DerivationExercise;
  module V = Web.DrvGrading.VerifiedTree;
  let slides = Web.Init.documentation_drv_slides;
  check(bool, "derivation slides loaded", false, List.is_empty(slides));
  List.iter(slides, ~f=((title, spec)) => {
    let editors = D.mapi(spec, (pos, z) => Editor.Model.mk(z, ~root=D.root_of_pos(pos)));
    let results = D.map_stitched(
      (pos, item: D.TermItem.t) => switch (pos) {
      | Prelude | Setup => None
      | Trees(_) => Some(Test_Evaluator_Prelude.(evaluate(elaborate(item.term))))
      },
      D.stitch_term(editors));
    let nodes = V.mk(editors, ~stitched_results=results) |> List.concat_map(~f=Util.Tree.flatten);
    check(bool, title, false, List.is_empty(nodes));
    List.iteri(nodes, ~f=(i, node: V.info) =>
      check(string, title ++ " node " ++ string_of_int(i), V.show_res(Correct), V.show_res(node.res))
    );
  });
};

let tests = (
  "DerivationRules",
  [test_case("case binders", `Quick, test_case_binders),test_case("names of bound variables", `Slow, test_bound_names),test_case("contexts are sets of hypotheses", `Quick, test_contexts),
test_case("contexts with holes are partly correct", `Quick, test_contexts_with_holes),
test_case("unrolling preserves free type variables", `Quick, test_roll_open_type),
test_case("S_If_GT synthesizes both branches", `Quick, test_s_if_gt),
test_case("recursive branch types agree up to bound names", `Quick, test_recursive_glb),
test_case("glb looks through parentheses", `Quick, test_glb_parens),
test_case("check binder annotations", `Quick, test_binder_annotations),
test_case("check annotated let contexts", `Quick, test_let_ann),
test_case("check annotated fix contexts", `Quick, test_fix_ann),
test_case("both branches must analyze at the case type", `Quick, test_a_case_gt),
test_case("substitute a pair simultaneously", `Quick, test_e_let_pair),
test_case("display the extended context", `Quick, test_binding_side_condition),
test_case("require annotated typing rules", `Quick, test_annotated_rules),
test_case("documentation derivations earn full credit", `Slow, test_documentation),
] @ substitution_law @ context_law,
);
