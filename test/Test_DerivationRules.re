open Poly;
open Alcotest;
open Haz3lcore;
open Language;

/* ----------------------- judgements as text ----------------------- */

/* Text that is no judgement, whatever it is instead, fails the test. */
let parse_jdmt = (~holes, code: string): Drv.Exp.t => {
  let term =
    switch (Parser.to_term(~root=Drv(Exp), code)) {
    | Some(term) => term
    | None => failf("could not parse %S", code)
    };
  switch (
    ValueChecker.CV.drv_transition(Environment.empty, term) |> Exp.term_of
  ) {
  | DrvQuote(Exp(d), _)
      when Bool.equal(holes, DrvTerm.Any.contains_hole(Exp(d))) => d
  | _ => failf("%S is not a judgement", code)
  };
};

let jdmt = parse_jdmt(~holes=false);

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

  /* A name chosen to avoid capture must also avoid an inner binder. */
  step(correct, "(fix y -> fun y' -> x + y)", "(fix z -> fun u -> y + z)");
  step(wrong, "(fix y -> fun y' -> x + y)", "(fix z -> fun u -> y + u)");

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
  accepts(
    E_Let,
    (eval(program, answer), [eval(y, y), eval(answer, answer)]),
  );
};

/* Renaming the binders before substituting y for x or in the answer
   gives the same grade, with full credit exactly when y stays free. */
let renaming_preserves_grade = layers => {
  let body = Scopes.under_scopes(layers, ~leaf="x");
  let original = body(~binder=_ => "y");
  let renamed = body(~binder=i => "a" ++ string_of_int(i));
  let grade = (leaf, expected) => {
    let answer =
      Scopes.under_scopes(
        layers,
        ~binder=i => "b" ++ string_of_int(i),
        ~leaf,
      );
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
    QCheck.make(
      ~print=
        layers =>
          show_jdmt(
            Scopes.under_scopes(layers, ~binder=_ => "y", ~leaf="x"),
          ),
      Scopes.scopes(6),
    ),
    renaming_preserves_grade,
  );

/* Each branch has its own scope. The other branch must also bind a variable. */
let test_case_binders = () => {
  let left = "case L(2) | L(x) => x | R(y) => x end";
  let right = "case R(2) | L(x) => y | R(y) => y end";
  let step = (verdict, rule, inj, l, r, result) =>
    verdict(
      rule,
      "case p | L(x) => " ++ l ++ " | R(y) => " ++ r ++ " end \\=/ 2",
      ["p \\=/ " ++ inj ++ "(1)", result ++ " \\=/ 2"],
    );
  step(
    correct,
    E_Case_L,
    "L",
    left,
    "r",
    "case L(2) | L(x) => x | R(y) => 1 end",
  );
  step(
    wrong,
    E_Case_L,
    "L",
    left,
    "r",
    "case L(2) | L(x) => 1 | R(y) => 1 end",
  );
  step(
    correct,
    E_Case_R,
    "R",
    "l",
    right,
    "case R(2) | L(x) => 1 | R(y) => y end",
  );
};

let test_unused_binder = () => {
  wrong(
    E_Case_L,
    "case p | L(x) => x | R((y,w)) => r end \\=/ 1",
    ["p \\=/ L(1)", "1 \\=/ 1"],
  );
  wrong(
    E_Case_R,
    "case p | L((x,w)) => l | R(y) => y end \\=/ 1",
    ["p \\=/ R(1)", "1 \\=/ 1"],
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

let grade = failures =>
  List.is_empty(failures)
    ? `Full
    : Option.is_some(RuleVerify.all_partial_correct(failures))
        ? `Partial : `Wrong;

/* Each branch gets exactly its own assumptions, even when its context
   already contains the binding the rule requires. */
let test_exact_extensions = () => {
  let accepted = ref([]);
  let check_step = (rule, conclusion, fixed, branches) => {
    let conclusion = jdmt(conclusion);
    let fixed = List.map(fixed, ~f=jdmt);
    let step = branches => accepts(rule, (conclusion, fixed @ branches));
    let bodies = List.map(branches, ~f=jdmt);
    check(bool, Rule.show(rule), true, step(bodies));
    List.iteri(
      branches,
      ~f=(i, body) => {
        let extra = rule == Or_E ? "D" : "(z : Bool)";
        let changed = jdmt(extra ++ " :: " ++ body);
        let prems = List.mapi(bodies, ~f=(j, p) => i == j ? changed : p);
        if (step(prems)) {
          accepted := [Rule.show(rule) ++ " in " ++ body, ...accepted^];
        };
      },
    );
  };
  let binding = (rule, pat, def, result, validity) =>
    check_step(
      rule,
      "|- (let " ++ pat ++ " = 1 in x) " ++ result ++ " Num",
      validity @ ["|- 1 " ++ def ++ " Num"],
      ["[x : Num] |- x " ++ result ++ " Num"],
    );
  binding(T_Let, "x", ":", ":", []);
  binding(S_Let, "x", "=>", "=>", []);
  binding(A_Let, "x", "=>", "<=", []);
  binding(T_LetAnn, "x : Num", ":", ":", []);
  binding(T_LetAnn_TV, "x : Num", ":", ":", ["|- valid Num end"]);
  binding(S_LetAnn, "x : Num", "<=", "=>", []);
  binding(A_LetAnn, "x : Num", "<=", "<=", []);
  let pair = (rule, def, result, matched) =>
    check_step(
      rule,
      "|- (let (x, y) = p in x) " ++ result ++ " Num",
      ["|- p " ++ def ++ " Num * Bool", ...matched],
      ["[(x : Num), (y : Bool)] |- x " ++ result ++ " Num"],
    );
  let prod = ["matched_prod Num * Bool with Num * Bool"];
  pair(T_LetPair, ":", ":", []);
  pair(S_LetPair, "=>", "=>", []);
  pair(A_LetPair, "=>", "<=", []);
  pair(S_LetPair_GT, "=>", "=>", prod);
  pair(A_LetPair_GT, "=>", "<=", prod);
  let cases = (rule, scrutinee, result, matched) =>
    check_step(
      rule,
      "|- case s | L(x) => p | R(y) => q end " ++ result ++ " Num",
      ["|- s " ++ scrutinee ++ " Num + Bool", ...matched],
      [
        "[x : Num] |- p " ++ result ++ " Num",
        "[y : Bool] |- q " ++ result ++ " Num",
      ],
    );
  let sum = ["matched_sum Num + Bool with Num + Bool"];
  cases(T_Case, ":", ":", []);
  cases(S_Case, "=>", "=>", []);
  cases(A_Case, "=>", "<=", []);
  cases(S_Case_GT, "=>", "=>", sum);
  cases(A_Case_GT, "=>", "<=", sum);
  check_step(Or_E, "|- C", ["|- A \\/ B"], ["[A] |- C", "[B] |- C"]);
  check(list(string), "extra assumptions accepted", [], accepted^);
};

let test_known_context = () => {
  let check_body = (name, body, expected) => {
    let concl =
      parse_jdmt(~holes=true, "[a : ] |- (let x : Num = 1 in x) : Num");
    let prems = [jdmt("[a : Num] |- 1 : Num"), body];
    let result =
      RuleVerify.verify(RuleSpec.of_spec(T_LetAnn), (concl, prems));
    check(bool, name, true, grade(result) == expected);
  };
  check_body(
    "a cannot become b",
    jdmt("[(b : Num), (x : Num)] |- x : Num"),
    `Wrong,
  );
  check_body(
    "the definition supplies Num",
    jdmt("[(a : Num), (x : Num)] |- x : Num"),
    `Partial,
  );
  check_body(
    "a second blank cannot hide b",
    parse_jdmt(~holes=true, "[(b : Num), (x : )] |- x : Num"),
    `Wrong,
  );
  /* The same issue arises when the repeated variable is a type. */
  let concl = parse_jdmt(~holes=true, "|- (let (x : ) = 1 in x) : Num");
  let prems = [jdmt("|- 1 : Num"), jdmt("[x : Bool] |- x : Num")];
  let result =
    RuleVerify.verify(RuleSpec.of_spec(T_LetAnn), (concl, prems));
  check(
    bool,
    "the definition fixes the annotation",
    true,
    grade(result) == `Wrong,
  );
};

let test_incomplete_extension = () => {
  let concl = jdmt("|- (fun x -> x) : (Num -> Num)");
  let step = body =>
    grade(RuleVerify.verify(RuleSpec.of_spec(T_Fun), (concl, [body])));
  let blank = parse_jdmt(~holes=true);
  check(
    bool,
    "fill x's type",
    true,
    step(blank("[x : ] |- x : Num")) == `Partial,
  );
  check(bool, "filled", true, step(jdmt("[x : Num] |- x : Num")) == `Full);
  check(
    bool,
    "wrong variable",
    true,
    step(blank("[y : ] |- x : Num")) == `Wrong,
  );
};

/* Filling an annotation must still leave exactly the required body context. */
let test_blank_annotation = () => {
  let step = (rule, conclusion, definition, context, expected) => {
    let concl = parse_jdmt(~holes=true, "[] |- " ++ conclusion ++ " => Num");
    let prems = [
      jdmt("[] |- " ++ definition),
      jdmt(context ++ " |- x => Num"),
    ];
    let result = RuleVerify.verify(RuleSpec.of_spec(rule), (concl, prems));
    check(bool, conclusion ++ context, true, grade(result) == expected);
  };
  let pair =
    step(
      S_LetPair,
      "let (x : , y) = (1, True) in x",
      "(1, True) => Num * Bool",
    );
  pair("[(x : Num), (y : Bool)]", `Partial);
  pair("[(z : Num), (y : Bool)]", `Wrong);
  /* The blank can also be on the premise side. */
  let component = (~holes=false, ann, prem, body, expected) => {
    let conclusion =
      parse_jdmt(~holes, "[] |- let (x : " ++ ann ++ ", y) = p in x => Num");
    let definition =
      parse_jdmt(~holes=true, "[] |- p => " ++ prem ++ " * Bool");
    let body = jdmt("[(x : " ++ body ++ "), (y : Bool)] |- x => Num");
    let result =
      RuleVerify.verify(
        RuleSpec.of_spec(S_LetPair),
        (conclusion, [definition, body]),
      );
    check(bool, "pair component", true, grade(result) == expected);
  };
  component("Num", "", "Bool", `Wrong);
  component("Num", "", "Num", `Partial);
  component(
    ~holes=true,
    "(Num -> )",
    "( -> Bool)",
    "(Num -> Bool)",
    `Partial,
  );
  component(~holes=true, "(Num -> )", "( -> Bool)", "(Bool -> Bool)", `Wrong);
  component(~holes=true, "(Num -> )", "( -> Bool)", "(Num -> Num)", `Wrong);
  /* In an annotated rule the two types match the same rule variable. */
  let binding = (body, expected) => {
    let conclusion =
      parse_jdmt(~holes=true, "|- (let (x : (Num -> )) = p in 1) : Num");
    let definition = parse_jdmt(~holes=true, "|- p : ( -> Bool)");
    let premise = jdmt("[x : (" ++ body ++ ")] |- 1 : Num");
    let result =
      RuleVerify.verify(
        RuleSpec.of_spec(T_LetAnn),
        (conclusion, [definition, premise]),
      );
    check(bool, body, true, grade(result) == expected);
  };
  binding("Num -> Bool", `Partial);
  binding("Bool -> Bool", `Wrong);
  binding("Num -> Num", `Wrong);
  let single = step(S_Let, "(let (x : ) = 1 in x)", "1 => Num");
  single("[x : Num]", `Partial);
  single("[y : Num]", `Wrong);
};

/* A missing outer key may name the binder or survive as a different key. */
let test_shadowing = () => {
  let step = (key, body, expected) => {
    let premise = text =>
      parse_jdmt(
        ~holes=String.is_empty(key),
        "[" ++ key ++ " : Bool] |- " ++ text,
      );
    let result =
      RuleVerify.verify(
        RuleSpec.of_spec(T_Let),
        (
          premise("(let x = 1 in x) : Num"),
          [premise("1 : Num"), jdmt(body ++ " |- x : Num")],
        ),
      );
    check(bool, key ++ body, true, grade(result) == expected);
  };
  step("x", "[x : Num]", `Full);
  step("y", "[x : Num]", `Wrong);
  step("", "[x : Num]", `Partial);
  step("", "[(y : Bool), (x : Num)]", `Partial);
  step("", "[(x : Bool), (x : Num)]", `Wrong);
  step("", "[y : Num]", `Wrong);
  /* Adding a proposition with no binding key cannot erase A. */
  let e = Drv.Exp.fresh;
  let concl =
    e(
      Entail(
        e(Ctx([e(Var("A"))])),
        e(Impl(e(Hole(EmptyHole)), e(Var("B")))),
      ),
    );
  let result =
    RuleVerify.verify(
      RuleSpec.of_spec(Implies_I),
      (concl, [jdmt("[C] |- B")]),
    );
  check(bool, "fixed assumption", true, grade(result) == `Wrong);
  check(
    bool,
    "blank antecedent may duplicate A",
    true,
    grade(
      RuleVerify.verify(
        RuleSpec.of_spec(Implies_I),
        (concl, [jdmt("[A] |- B")]),
      ),
    )
    == `Partial,
  );
  check(
    bool,
    "blank antecedent may add C beside A",
    true,
    grade(
      RuleVerify.verify(
        RuleSpec.of_spec(Implies_I),
        (concl, [jdmt("[A, C] |- B")]),
      ),
    )
    == `Partial,
  );
};

let test_missing_binder = () => {
  let binding = (ctx, expected) => {
    let concl = parse_jdmt(~holes=true, "[] |- (let  = 1 in x) : Num");
    let prems = [jdmt("[] |- 1 : Num"), jdmt(ctx ++ " |- x : Num")];
    let result = RuleVerify.verify(RuleSpec.of_spec(T_Let), (concl, prems));
    check(bool, ctx, true, grade(result) == expected);
  };
  binding("[]", `Wrong);
  binding("[x : Bool]", `Wrong);
  binding("[x : Num]", `Partial);
  let pair = (ctx, expected) => {
    let concl = parse_jdmt(~holes=true, "[] |- let (, ) = p in x => Num");
    let prems = [
      jdmt("[] |- p => Num * Bool"),
      jdmt(ctx ++ " |- x => Num"),
    ];
    let result =
      RuleVerify.verify(RuleSpec.of_spec(S_LetPair), (concl, prems));
    check(bool, ctx, true, grade(result) == expected);
  };
  pair("[y : Bool]", `Partial);
  pair("[y : Num]", `Wrong);
  pair("[(x : Num), (y : Bool)]", `Partial);
  let argument = jdmt("|- 1 : Num");
  let step = (concl, prem) =>
    grade(
      RuleVerify.verify(RuleSpec.of_spec(T_Ap), (concl, [prem, argument])),
    );
  let application = (binder, body) =>
    parse_jdmt(
      ~holes=String.is_empty(binder),
      "|- (fun " ++ binder ++ " -> " ++ body ++ ")(1) : Num",
    );
  let premise = (binder, body) =>
    parse_jdmt(
      ~holes=String.is_empty(binder),
      "|- (fun " ++ binder ++ " -> " ++ body ++ ") : (Num -> Num)",
    );
  let id = application("x", "x");
  check(bool, "fill with z", true, step(id, premise("", "z")) == `Partial);
  check(bool, "filled", true, step(id, premise("z", "z")) == `Full);
  check(
    bool,
    "blank in the conclusion",
    true,
    step(application("", "z"), premise("x", "x")) == `Partial,
  );
  let wrong = (msg, body, answer) =>
    check(
      bool,
      msg,
      true,
      step(application("x", body), premise("", answer)) == `Wrong,
    );
  wrong("one name for both uses", "x + x", "z + w");
  wrong("keep z free before the first use", "z + x", "z + z");
  wrong("keep z free after the first use", "x + z", "z + z");
};

/* The only possible binder can be named in either outer occurrence. */
let test_outer_binder = () => {
  let blank = parse_jdmt(~holes=true);
  let result =
    RuleVerify.verify(
      RuleSpec.of_spec(T_Let),
      (
        blank("[y : ] |- (let  = 1 in 1) : Num"),
        [blank("[ : Bool] |- 1 : Num"), blank("[ : Num] |- 1 : Num")],
      ),
    );
  check(
    bool,
    "the blank binder can shadow y",
    true,
    grade(result) == `Partial,
  );
};

/* Assumptions over three variables and three types. None is a blank. */
type assumption = (option(string), option(Drv.Typ.term));
let typings: list(assumption) =
  List.cartesian_product(
    [Some("x"), Some("y"), Some("z")],
    [Some(Num: Drv.Typ.term), Some(Bool), Some(Unit)],
  );
let typing = ((x, t): assumption): Drv.Exp.t => {
  let e = Drv.Exp.fresh;
  let t: Drv.Typ.term = Option.value(t, ~default=Hole(EmptyHole));
  switch (x, t) {
  | (None, Hole(_)) => e(Hole(EmptyHole))
  /* Any known part makes this a typing assumption. */
  | _ =>
    let x: Drv.Exp.term =
      Option.value_map(x, ~default=Hole(EmptyHole): Drv.Exp.term, ~f=x =>
        Var(x)
      );
    e(HasType(e(x), Drv.Typ.fresh(t)));
  };
};

/* Each entry, filled, is in the context, and the entries give all of it. */
let fills_to = (context: list(assumption), entries: list(assumption)) => {
  let fits = ((x, t), (x', t')) =>
    (Option.is_none(x) || x == x') && (Option.is_none(t) || t == t');
  let rec go = (missing, entries) =>
    switch (entries) {
    | [] => List.is_empty(missing)
    | [entry, ...rest] =>
      List.exists(context, ~f=p =>
        fits(entry, p) && go(List.filter(missing, ~f=q => q != p), rest)
      )
    };
  go(context, entries);
};

/* The context with x : Num in place of every other x. */
let extended = context => [
  (Some("x"), Some(Num: Drv.Typ.term)),
  ...List.filter(context, ~f=((x, _)) => x != Some("x")),
];

let let_judgements =
  lazy({
    let judgement = text =>
      switch (jdmt("[] |- " ++ text).term) {
      | Entail(_, p) => p
      /* Only an entailment has a context to replace. */
      | _ => fail("no entailment")
      };
    (
      judgement("(let x = 1 in x) : Num"),
      judgement("1 : Num"),
      judgement("x : Num"),
    );
  });

let max_entries = 3;
let outer_sets =
  List.fold(typings, ~init=[[]], ~f=(contexts, p) =>
    contexts
    @ List.filter_map(contexts, ~f=ctx =>
        List.length(ctx) < max_entries ? Some([p, ...ctx]) : None
      )
  );

let let_grade = (outer, outer', body) => {
  let entails = (context, p) => {
    let e = Drv.Exp.fresh;
    e(Entail(e(Ctx(List.map(context, ~f=typing))), p));
  };
  let (let_, one, x) = Lazy.force(let_judgements);
  let result =
    RuleVerify.verify(
      RuleSpec.of_spec(T_Let),
      (entails(outer, let_), [entails(outer', one), entails(body, x)]),
    );
  grade(result);
};

let test_repeated_outer = () => {
  let step = (outer, outer', body, name, expected) => {
    check(bool, name, true, let_grade(outer, outer', body) == expected);
    check(
      bool,
      name ++ ", swapped",
      true,
      let_grade(outer', outer, body) == expected,
    );
  };
  let num = Some(Num: Drv.Typ.term);
  let boolean = Some(Bool: Drv.Typ.term);
  let x = (Some("x"), num);
  let y = (Some("y"), None);
  let z = (Some("z"), num);
  let both = step([z, y], [(None, boolean), z]);
  both([x, z], "missing y", `Wrong);
  both([x, z, (Some("y"), boolean)], "y must be Bool", `Partial);
  let forced =
    step([(Some("x"), boolean), y], [(None, num), (None, boolean)]);
  forced([x, (Some("y"), boolean)], "x needs the only Bool", `Wrong);
  forced([x, (Some("y"), num)], "y must be Num", `Partial);
  step(
    [(Some("x"), None), y, y],
    [(None, boolean), (None, num), y],
    [x, (Some("y"), Some(Unit))],
    "one hidden assumption cannot supply both Num and Bool",
    `Wrong,
  );
  let blank = (None, None);
  let z_blank = (Some("z"), None);
  step(
    [z, (Some("x"), None), blank],
    [(None, num), z_blank, z_blank],
    [x, z, (Some("y"), num)],
    "a hidden x still needs a place alongside y and z",
    `Wrong,
  );
  /* Partial hypotheses in the body must fit the same outer filling. */
  forced([x, (None, boolean)], "partial body cannot take x's Bool", `Wrong);
  forced([x, (None, num)], "partial body fits the forced Num", `Partial);
  step(
    [(Some("x"), None), (Some("x"), None), blank],
    [(Some("x"), None), (None, num), (Some("y"), Some(Unit))],
    [z_blank, blank, (Some("x"), None)],
    "one outer blank cannot cover both y : Unit and z : _",
    `Wrong,
  );
  step(
    [z_blank, blank],
    [(Some("z"), Some(Unit)), (Some("x"), None)],
    [blank, (Some("x"), None)],
    "outer blank can be shadowed by x while body is partial",
    `Partial,
  );
  step(
    [blank, z_blank, z_blank],
    [(Some("x"), None), blank, (Some("z"), boolean)],
    [(None, boolean), (None, num), z_blank],
    "duplicate partial z entries can fill to one z : Bool",
    `Partial,
  );
  step(
    [z_blank, z_blank],
    [z_blank],
    [x, z_blank],
    "two partial entries can fill to the same assumption as one",
    `Partial,
  );
};

/* A let with blanks in both outer contexts gets partial credit if and only if
   one context fills both and its extension fills the body. */
let one_outer_filling = ((outer, outer', body)) => {
  let possible =
    List.exists(outer_sets, ~f=context =>
      fills_to(context, outer)
      && fills_to(context, outer')
      && fills_to(extended(context), body)
    );
  let_grade(outer, outer', body) == (possible ? `Partial : `Wrong);
};

let outer_law = {
  let contexts = st => {
    open QCheck.Gen;
    let some = st =>
      List.take(shuffle_list(typings, st), int_range(1, max_entries, st));
    let context = some(st);
    let hide = ((x, t)) =>
      oneof_list([(None, None), (None, t), (x, None), (x, t)], st);
    let occurrence = () =>
      switch (shuffle_list(context, st)) {
      | [(x, _), ...rest] =>
        shuffle_list([(x, None), ...List.map(rest, ~f=hide)], st)
      | [] => []
      };
    let base = bool(st) ? context : some(st);
    let body = extended(base);
    let body =
      (bool(st) ? body : List.map(body, ~f=hide)) |> shuffle_list(_, st);
    (occurrence(), occurrence(), body);
  };
  let show = ps =>
    List.map(ps, ~f=((x, t)) =>
      Option.value(x, ~default="_")
      ++ " : "
      ++ Option.value_map(t, ~default="_", ~f=Drv.Typ.show_term)
    )
    |> String.concat(~sep=", ")
    |> (s => "[" ++ s ++ "]");
  QuickAndSlow.law(
    ~quick=30,
    ~count=1500,
    "a body extends one filling of both outer contexts",
    QCheck.make(~print=QCheck.Print.triple(show, show, show), contexts),
    one_outer_filling,
  );
};

let and_step = (context, left, right) => {
  let e = Drv.Exp.fresh;
  let (a, b) = (e(Var("A")), e(Var("B")));
  let entails = (ctx, p) => e(Entail(e(Ctx(ctx)), p));
  RuleVerify.verify(
    RuleSpec.of_spec(And_I),
    (
      entails(context, e(And(a, b))),
      [entails(left, a), entails(right, b)],
    ),
  )
  |> grade;
};

/* The two premises must agree on what fills the blank in the conclusion. */
let common_context = (left, right) => {
  let blank = [Drv.Exp.fresh(Hole(EmptyHole)), ...List.tl_exn(left)];
  and_step(blank, left, right) == `Partial
  && and_step(
       blank,
       left,
       [Drv.Exp.fresh(Var("C")), ...List.tl_exn(left)],
     )
  == `Wrong;
};

/* Permuting either premise keeps full credit. Hiding one distinct assumption
   gives partial credit, and deleting it makes the step wrong. */
let context_order = ((left, right)) => {
  let vars = List.map(~f=x => Drv.Exp.fresh(Var(x)));
  let context = vars(List.sort(left, ~compare=String.compare));
  let (left, right) = (vars(left), vars(right));
  let rest = List.tl_exn(left);
  and_step(context, left, right) == `Full
  && and_step(context, [Drv.Exp.fresh(Hole(EmptyHole)), ...rest], right)
  == `Partial
  && and_step(context, rest, right) == `Wrong
  && common_context(left, right);
};

let context_prefix = st =>
  List.init(QCheck.Gen.int_range(1, 8, st), ~f=i => "P" ++ string_of_int(i));

let context_law =
  QuickAndSlow.law(
    ~quick=20,
    ~count=120,
    "permuted contexts must admit the same filling",
    QCheck.make(
      ~print=
        QCheck.Print.pair(String.concat(~sep=","), String.concat(~sep=",")),
      st => {
        let shuffle = QCheck.Gen.shuffle_list(context_prefix(st));
        (shuffle(st), shuffle(st));
      },
    ),
    context_order,
  );

let incomplete_contexts = st => {
  let prefix = context_prefix(st);
  let draw = () => {
    let extra = QCheck.Gen.oneof_list(["A", "B", "C"], st);
    (extra, QCheck.Gen.shuffle_list(["", extra, ...prefix], st));
  };
  (draw(), draw(), draw());
};

/* With one extra assumption and one blank per context, at most two
   different extras can fit alongside the shared hypotheses. */
let common_filling = (extra, ((a, xs), (b, ys), (c, zs))) => {
  let context =
    List.map(~f=name => {
      let e = Drv.Exp.fresh;
      switch (name) {
      | "" => e(Hole(EmptyHole))
      | "A"
      | "B"
      | "C" => extra(e(Var(name)))
      | _ => e(Var(name))
      };
    });
  let expected = a == b || a == c || b == c ? `Partial : `Wrong;
  and_step(context(xs), context(ys), context(zs)) == expected;
};

let incomplete_law = (name, extra) => {
  let show = ((_, xs)) => String.concat(~sep=",", xs);
  QuickAndSlow.law(
    ~quick=20,
    ~count=100,
    name,
    QCheck.make(
      ~print=QCheck.Print.triple(show, show, show),
      incomplete_contexts,
    ),
    common_filling(extra),
  );
};

/* A context with a hole is partly correct if some way to fill the hole makes
   it the right one, wherever the hole is. */
let test_contexts_with_holes = () => {
  let v = (x): Drv.Exp.t => Drv.Exp.fresh(Var(x));
  let hole = (): Drv.Exp.t => Drv.Exp.fresh(Hole(EmptyHole));
  let (a, b) = (v("A"), v("B"));
  let is_partial = (expected, msg, conclusion, premise) => {
    let result = and_step(conclusion, premise, conclusion);
    check(bool, msg ++ ": not correct", false, result == `Full);
    check(bool, msg ++ ": partly correct", expected, result == `Partial);
  };
  check(
    bool,
    "[B, ?] cannot be both [A, B] and [C, B]",
    true,
    and_step([b, hole()], [a, b], [v("C"), b]) == `Wrong,
  );
  check(
    bool,
    "[?] cannot be both [A] and [B]",
    true,
    and_step([hole()], [a], [b]) == `Wrong,
  );
  let incomplete = p => [p, hole()];
  let shared = p => and_step(incomplete(a), incomplete(b), incomplete(p));
  check(
    bool,
    "three assumptions cannot fit in two places",
    true,
    shared(v("C")) == `Wrong,
  );
  check(bool, "two assumptions fit", true, shared(a) == `Partial);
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
    "[B /\\ C, A /\\ C], [? /\\ C, A /\\ ?]",
    [conj(b, c), conj(a, c)],
    [conj(hole(), c), conj(a, hole())],
  );
  is_partial(
    true,
    "[B /\\ C, A /\\ C], [A /\\ ?, ? /\\ C]",
    [conj(b, c), conj(a, c)],
    [conj(a, hole()), conj(hole(), c)],
  );
  /* Trying all ways to fill these would take forever. */
  let many = List.init(30, ~f=i => v("P" ++ string_of_int(i)));
  let holes = n => List.init(n, ~f=_ => hole());
  is_partial(false, "30 hypotheses, 29 holes", many, holes(29));
  is_partial(true, "30 hypotheses, 30 holes", many, holes(30));
  /* Every unfinished conjunction can supply any required one. */
  let fixed = () => [hole(), ...List.map(many, ~f=p => conj(p, a))];
  let partial = List.init(30, ~f=_ => conj(hole(), hole()));
  check(
    bool,
    "conjunctions can fill the fixed set",
    true,
    and_step(fixed(), fixed(), [hole(), ...partial]) == `Partial,
  );
  /* The final conjunction must use the extra slot in both fixed contexts. */
  check(
    bool,
    "only the last conjunction requires a new slot",
    true,
    and_step(fixed(), fixed(), partial @ [conj(v("Z"), hole())])
    == `Partial,
  );
  /* Reserving space for Z still leaves just one choice for P29. */
  let constrained = conj(List.last_exn(many), hole());
  check(
    bool,
    "keep the only compatible fixed slot available",
    true,
    and_step(
      fixed(),
      fixed(),
      List.tl_exn(partial) @ [constrained, conj(v("Z"), hole())],
    )
    == `Partial,
  );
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
};

let test_unroll_products = () => {
  /* Unrolling also replaces variables under products and arrows. */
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
    correct(
      S_If_GT,
      "|- (if c then p else q) => " ++ result,
      ["|- c <= Bool", "|- p => " ++ a, "|- q => " ++ b],
    );
  let left = "(rec a -> (a + ?))";
  let right = "(rec a -> (a + Num))";
  check_bound(left, right, right);
  check_bound(left, "(rec b -> (b + Num))", right);
  check_bound(left, "(rec b -> (b + a))", "(rec c -> (c + a))");
  wrong(
    S_If_GT,
    "|- (if c then p else q) => (rec a -> (a + a))",
    ["|- c <= Bool", "|- p => " ++ left, "|- q => (rec b -> (b + a))"],
  );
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
};

let test_annotation_rules = () => {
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
  let prems = (left, right) => [
    "|- s => Num + Bool",
    "matched_sum Num + Bool with Num + Bool",
    "[x : Num] |- p <= " ++ left,
    "[y : Bool] |- q <= " ++ right,
  ];
  let result = "Num * Bool";
  let concl = "|- case s | L(x) => p | R(y) => q end <= " ++ result;
  correct(A_Case_GT, concl, prems(result, result));
  wrong(A_Case_GT, concl, prems("Num", result));
  wrong(A_Case_GT, concl, prems(result, "Bool"));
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
  correct(
    E_LetPair,
    "(let (x, y) = p in fun u -> x + y) \\=/ f",
    ["p \\=/ (u, x)", "(fun z -> u + x) \\=/ f"],
  );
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
    RuleSpec.of_spec(T_LetAnn).tests
    |> List.map(~f=test =>
         ExpToSegment.drv_formula_to_pretty(test, Jdmt)
         |> Printer.of_segment(~holes="?", _)
         |> String.filter(~f=c => !Char.equal(c, ' '))
       ),
  );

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
    step(correct, gamma, "[(z : a), valid a end]");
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

/* An annotation needs its own rule even if the type happens to agree.
   In RecursiveALFA that rule also asks for a validity premise. */
let test_annotated_rules = () => {
  let id = "[] |- (fun (x : b) -> x) : (b -> b)";
  let body = "[x : b] |- x : b";
  wrong(T_Fun, id, [body]);
  wrong(T_FunAnn_TV, id, [body]);
  correct(
    T_FunAnn_TV,
    "[] |- (fun (x : Num) -> x) : (Num -> Num)",
    ["[] |- valid Num end", "[x : Num] |- x : Num"],
  );
  wrong(T_Fix, "[] |- (fix (x : b) -> x) : b", [body]);
  wrong(T_Let, "[] |- (let (x : b) = p in x) : b", ["[] |- p : b", body]);
};

/* The stored documentation examples should still earn full credit. */
let test_documentation = () => {
  module D = Web.DerivationExercise;
  module V = Web.DrvGrading.VerifiedTree;
  let slides = Web.Init.documentation_drv_slides;
  check(bool, "derivation slides loaded", false, List.is_empty(slides));
  List.iter(
    slides,
    ~f=((title, spec)) => {
      let editors =
        D.mapi(spec, (pos, z) =>
          Editor.Model.mk(z, ~root=D.root_of_pos(pos))
        );
      let results =
        D.map_stitched(
          (pos, item: D.TermItem.t) =>
            switch (pos) {
            | Prelude
            | Setup => None
            | Trees(_) =>
              Some(Test_Evaluator_Prelude.(evaluate(elaborate(item.term))))
            },
          D.stitch_term(editors),
        );
      let nodes =
        V.mk(editors, ~stitched_results=results)
        |> List.concat_map(~f=Util.Tree.flatten);
      check(bool, title, false, List.is_empty(nodes));
      List.iteri(nodes, ~f=(i, node: V.info) =>
        check(
          string,
          title ++ " node " ++ string_of_int(i),
          V.show_res(Correct),
          V.show_res(node.res),
        )
      );
    },
  );
};

/* The editor usually removes parentheses before verification. Direct
   callers can still supply them around a binder or a variable. */
let test_parentheses = () => {
  let e = Drv.Exp.fresh;
  let x = e(Var("x"));
  let p = Drv.Pat.fresh(Parens(Drv.Pat.fresh(Var("x"))));
  let f = e(Fun(p, x));
  let v = e(True);
  let eval = (a, b) => e(Eval(a, b));
  check(
    bool,
    "shadowing under parentheses",
    true,
    Drv.Exp.eq(Drv.Exp.subst(v, "x", f), f, ~skip_hole=false),
  );
  check(
    bool,
    "E_Let",
    true,
    accepts(
      E_Let,
      (eval(e(Let(p, v, x)), v), [eval(v, v), eval(v, v)]),
    ),
  );
  let has = a => e(HasType(a, Drv.Typ.fresh(Num)));
  let context = e(Ctx([has(x)]));
  check(
    bool,
    "T_Var",
    true,
    accepts(T_Var, (e(Entail(context, has(e(Parens(x))))), [])),
  );
};

let tests = (
  "DerivationRules",
  [
    test_case(
      "a blank annotation still checks the body",
      `Quick,
      test_blank_annotation,
    ),
    test_case("shadowing a missing key", `Quick, test_shadowing),
    test_case("case binders", `Quick, test_case_binders),
    test_case(
      "the unused case arm must bind a variable",
      `Quick,
      test_unused_binder,
    ),
    test_case("names of bound variables", `Slow, test_bound_names),
    test_case("a blank binder can be renamed", `Quick, test_missing_binder),
    test_case(
      "a body extends one filling of its outer context",
      `Quick,
      test_repeated_outer,
    ),
    test_case(
      "a blank binder can shadow an outer name",
      `Quick,
      test_outer_binder,
    ),
    test_case("contexts are sets of hypotheses", `Quick, test_contexts),
    test_case(
      "contexts with holes are partly correct",
      `Quick,
      test_contexts_with_holes,
    ),
    test_case(
      "unrolling preserves free type variables",
      `Quick,
      test_roll_open_type,
    ),
    test_case(
      "unroll inside products and arrows",
      `Slow,
      test_unroll_products,
    ),
    test_case("S_If_GT synthesizes both branches", `Quick, test_s_if_gt),
    test_case(
      "recursive branch types agree up to bound names",
      `Quick,
      test_recursive_glb,
    ),
    test_case("glb looks through parentheses", `Quick, test_glb_parens),
    test_case("check binder annotations", `Quick, test_binder_annotations),
    test_case(
      "annotations in typing and evaluation",
      `Quick,
      test_annotation_rules,
    ),
    test_case("check annotated let contexts", `Quick, test_let_ann),
    test_case("check annotated fix contexts", `Quick, test_fix_ann),
    test_case(
      "both branches must analyze at the case type",
      `Quick,
      test_a_case_gt,
    ),
    test_case("substitute a pair simultaneously", `Quick, test_e_let_pair),
    test_case(
      "display the extended context",
      `Quick,
      test_binding_side_condition,
    ),
    test_case(
      "validity contexts allow reordered subsets",
      `Slow,
      test_type_validity_context,
    ),
    test_case("require annotated typing rules", `Quick, test_annotated_rules),
    test_case(
      "documentation derivations earn full credit",
      `Slow,
      test_documentation,
    ),
    test_case(
      "parenthesized binders and variables",
      `Quick,
      test_parentheses,
    ),
    test_case(
      "known context constrains the body",
      `Quick,
      test_known_context,
    ),
    test_case(
      "a blank in an extended context",
      `Quick,
      test_incomplete_extension,
    ),
    test_case(
      "each body has exactly its extended context",
      `Slow,
      test_exact_extensions,
    ),
  ]
  @ substitution_law
  @ outer_law
  @ context_law
  @ incomplete_law("three incomplete contexts must fit the same names", x =>
      x
    )
  @ incomplete_law(
      "three incomplete contexts must fit the same conjunctions", x =>
      Drv.Exp.fresh(And(x, Drv.Exp.fresh(Hole(EmptyHole))))
    ),
);
