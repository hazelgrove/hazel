/* Every accepted algebra step preserves evaluation at every assignment. */

open Alcotest;
open Language;
open Util;
module StepperBase = Web.StepperBase;

type theorem = {
  ctx: SemanticCtx.t,
  goal: Exp.t,
};

/* Test_TheoremExercise.enter_goal also requires an error-free program.
   Here we need to open even a goal with a misspelled type. */
let theorem_of = (program: string): theorem => {
  let (info, elab) = Test_TheoremExercise.statics(AtOnce.exp(program));
  let (_, state) = Evaluator.evaluate(~env=Builtins.env_init, elab);
  let (_, ctx, goal) =
    Test_TheoremExercise.goal_in((info, state), ~is_goal=(_, _) => true);
  {
    ctx,
    goal:
      goal |> Substitution.in_exp(Builtins.env_init) |> Exp.replace_all_ids,
  };
};

/* What the prover makes of a replacement typed into its editor. */
let typed_in = (ctx: SemanticCtx.t, source: string): Exp.t =>
  Statics.mk(
    CoreSettings.on,
    SemanticCtx.ctx_for_new_term(ctx),
    AtOnce.exp(source),
  )
  |> snd
  |> Substitution.in_exp(SemanticCtx.get_env(ctx));

let sides = (goal: Exp.t): (Exp.t, Exp.t) =>
  switch (Exp.term_of(Exp.strip_wrappers(goal))) {
  | BinOp(Poly(Equals) | Float(Equals), l, r) => (l, r)
  /* Whatever the form, it is not an equation, and the test fails. */
  | _ => failf("not an equation: %s", QCheck_Util.show_core_exp(goal))
  };

/* Whether the left side of the theorem `binders lhs == rhs` may be replaced
   by the right side, as typed in by hand. */
let check_sides =
    (~defs="", ~binders, ~eq="==", lhs, rhs): Web.RewriteChecker.result => {
  let { ctx, goal } =
    theorem_of(
      Printf.sprintf(
        "%s theorem t = %s (%s) %s (%s) in t",
        defs,
        binders,
        lhs,
        eq,
        rhs,
      ),
    );
  Web.RewriteChecker.check_rewrite(
    ~ctx,
    ~goal,
    ~from_=fst(sides(goal)),
    ~to_=typed_in(ctx, rhs),
  );
};

let result_typ =
  testable(
    Fmt.of_to_string(Web.RewriteChecker.show_result),
    Web.RewriteChecker.equal_result,
  );

let ints = "forall a : Int -> forall b : Int -> forall i : Int -> ";

let case = (~defs=?, ~binders=ints, ~eq=?, name, expected, rewrites) =>
  test_case(name, `Quick, () =>
    List.iter(rewrites, ~f=((lhs, rhs)) =>
      check(
        result_typ,
        lhs ++ " to " ++ rhs,
        expected,
        check_sides(~defs?, ~binders, ~eq?, lhs, rhs),
      )
    )
  );

let drop_zero_after_quote = (quotation, expected) => {
  let operand = "(let d = " ++ quotation ++ " end in 1)";
  case(
    ~binders="",
    "adding zero after " ++ quotation ++ " end",
    expected,
    [(operand ++ " + 0", operand)],
  );
};

let calculate = (~exp, ~ctx, step) =>
  StepperBase.Stepper.calculate(
    ~settings=Calc.OldValue(CoreSettings.on),
    ~exp,
    ~ctx,
    ~ana=Calc.OldValue(Typ.fresh(Atom(Bool))),
    step,
  );

let update = (action, step) =>
  StepperBase.Stepper.update(~settings=Web.Settings.Model.init, action, step).
    model;

let result_of = (step: StepperBase.step_model) =>
  switch (step.step_kind) {
  | MissingStep({ open_box: RewritesOpen({ cached_result, _ }), _ }) => cached_result
  /* Every other state means the rewrite box is closed. */
  | _ => fail("expected an open rewrite box")
  };

let selection_changes = () => {
  let { ctx, goal } =
    theorem_of("theorem t = forall n : Int -> n + n == 2 * n in t");
  let (lhs, rhs) = sides(goal);
  let (start, _, _) =
    calculate(
      ~exp=NewValue(goal),
      ~ctx=NewValue(ctx),
      StepperBase.init_step,
    );
  let act = (action, step) => {
    let (step, _, _) =
      calculate(
        ~exp=OldValue(goal),
        ~ctx=OldValue(ctx),
        update(action, step),
      );
    step;
  };
  let select = e =>
    act(EditorAction(Select(Term(Id(Exp.rep_id(e), Left)))));
  let checked =
    start
    |> select(lhs)
    |> act(StepKindAction(MissingStep(ProposeRewrite)))
    |> act(StepKindAction(MissingStep(UpdateResult(Valid))));
  check(
    option(result_typ),
    "same selection",
    Some(Valid),
    result_of(checked),
  );
  check(
    option(result_typ),
    "other side",
    None,
    result_of(select(rhs, checked)),
  );
  let (changed, _, _) =
    calculate(~exp=OldValue(goal), ~ctx=NewValue(ctx), checked);
  check(option(result_typ), "new scope", None, result_of(changed));
};

let algebra = (ctx, at, replacement, next_step): StepperBase.step_model => {
  ...StepperBase.init_step,
  step_kind:
    AlgebriteStep({
      at_idx: 0,
      at_exp: typed_in(ctx, at),
      with_exp: typed_in(ctx, replacement),
      next_exp: Calc.Pending,
    }),
  next_step,
};

let replay = ({ ctx, goal }, step) =>
  calculate(~exp=NewValue(goal), ~ctx=NewValue(ctx), step);

let step_case = (name, program, ~at, ~with_, expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let theorem = theorem_of(program);
      let step = algebra(theorem.ctx, at, with_, None);
      check(
        bool,
        "selection present in " ++ QCheck_Util.show_core_exp(theorem.goal),
        true,
        Option.is_some(
          ProofHacks.nth_exp(typed_in(theorem.ctx, at), 0, theorem.goal),
        ),
      );
      let (_, last, _) = replay(theorem, step);
      let last = Calc.get_value(last);
      switch (expected) {
      | None =>
        check(
          bool,
          "unchanged goal",
          true,
          Exp.fast_equal(theorem.goal, last),
        )
      | Some(text) =>
        check(
          string,
          name,
          text,
          QCheck_Util.show_core_exp(DHExp.strip_ascriptions(last)),
        )
      };
    },
  );

let proof = ctx => {
  let refl: StepperBase.step_model = {
    ...StepperBase.init_step,
    step_kind:
      Test_StepperBase.StepKindHelpers.mk_axiom_step(
        typed_in(ctx, "2 * n == 2 * n"),
      ),
  };
  algebra(
    ctx,
    "n + n + 0",
    "n + n",
    Some(algebra(ctx, "n + n", "2 * n", Some(refl))),
  );
};

let recovery = () => {
  let theorem = typ =>
    theorem_of(
      "theorem t = forall n : " ++ typ ++ " -> n + n + 0 == 2 * n in t",
    );
  let good = theorem("Int");
  let broken = theorem("In");
  let proven = ((step, _, verdict)) => {
    check(
      option(bool),
      "complete proof",
      Some(true),
      Calc.get_value(verdict),
    );
    step;
  };
  let incomplete = ((step, last, verdict)) => {
    check(option(bool), "incomplete", None, Calc.get_value(verdict));
    check(
      bool,
      "unchanged goal",
      true,
      Exp.fast_equal(good.goal, Calc.get_value(last)),
    );
    step;
  };
  let done_ = proof(good.ctx) |> replay(good) |> proven;
  let paused =
    done_
    |> calculate(~exp=OldValue(good.goal), ~ctx=NewValue(broken.ctx))
    |> incomplete;
  let still =
    paused
    |> calculate(~exp=OldValue(good.goal), ~ctx=OldValue(broken.ctx))
    |> incomplete;
  ignore(still |> replay(good) |> proven);
  let saved = StepperBase.Stepper.persist(paused);
  let opened =
    StepperBase.Stepper.unpersist(saved) |> replay(broken) |> incomplete;
  ignore(opened |> replay(good) |> proven);
  check(
    bool,
    "remove discards tail",
    true,
    Option.is_none(update(RemoveStep, opened).next_step),
  );
};

let defs = "let f = fun x : Int -> 10 / x in let loop : Int -> Int = fun x -> loop(x) in ";

/* Arithmetic for the property tests, with operands that fail for some values
   of the variables (division, `f`) and one that never has a value (`loop`). */
module Arith = {
  type arith =
    | Var(string)
    | Lit(int)
    | Neg(arith)
    | Add(arith, arith)
    | Sub(arith, arith)
    | Mul(arith, arith)
    | Square(arith)
    | Div(arith, arith)
    | F(arith)
    | Loop(arith);

  let vars = ["a", "b", "i"];

  let rec show =
    fun
    | Var(x) => x
    | Lit(n) => string_of_int(n)
    | Neg(e) => "(-" ++ show(e) ++ ")"
    | Add(l, r) => binary(l, "+", r)
    | Sub(l, r) => binary(l, "-", r)
    | Mul(l, r) => binary(l, "*", r)
    | Square(e) => "(" ++ show(e) ++ " ** 2)"
    | Div(l, r) => binary(l, "/", r)
    | F(e) => "f(" ++ show(e) ++ ")"
    | Loop(e) => "loop(" ++ show(e) ++ ")"
  and binary = (l, op, r) => "(" ++ show(l) ++ op ++ show(r) ++ ")";

  open QCheck.Gen;

  let leaf =
    oneof([
      map(x => Var(x), oneof_list(vars)),
      map(n => Lit(n), int_range(0, 3)),
    ]);

  let rec gen = (~nat, size) =>
    if (size <= 1) {
      leaf;
    } else {
      let sub = gen(~nat, size / 2);
      let signed =
        nat
          ? []
          : [
            (1, map(e => Neg(e), sub)),
            (2, map2((l, r) => Sub(l, r), sub, sub)),
          ];
      oneof_weighted(
        signed
        @ [
          (3, map2((l, r) => Add(l, r), sub, sub)),
          (3, map2((l, r) => Mul(l, r), sub, sub)),
          (1, map(e => Square(e), sub)),
          (2, map2((l, r) => Div(l, r), sub, sub)),
          (1, map(e => F(e), sub)),
          (1, map(e => Loop(e), leaf)),
        ],
      );
    };

  /* The laws of a commutative ring that keep every operand, so that they
     hold also where an operand has no value. */
  let sound = (e: arith): list(arith) =>
    [
      Add(e, Lit(0)),
      Mul(Lit(1), e),
      Neg(Neg(e)),
      Add(e, Mul(Lit(0), Var("a"))),
    ]
    @ (
      switch (e) {
      | Add(l, r) => [Add(r, l), Sub(l, Neg(r)), Sub(r, Neg(l))]
      | Sub(l, r) => [Add(l, Neg(r)), Neg(Sub(r, l))]
      | Mul(Add(x, y), r) => [
          Mul(r, Add(x, y)),
          Add(Mul(x, r), Mul(y, r)),
        ]
      | Mul(l, r) => [Mul(r, l), Neg(Mul(Neg(l), r))]
      | Square(Add(x, y)) => [
          Add(Square(x), Add(Mul(Lit(2), Mul(x, y)), Square(y))),
        ]
      | Square(x) => [Mul(x, x)]
      | Neg(Add(x, y)) => [Sub(Neg(x), y)]
      | Neg(x) => [Mul(x, Neg(Lit(1))), Sub(Lit(0), x)]
      | Var(_)
      | Lit(_)
      | Div(_)
      | F(_)
      | Loop(_) => []
      }
    );

  /* Tempting rewrites can round, lose an operand or change the answer. */
  let tempting = (e: arith): list(arith) =>
    [
      Add(e, Sub(F(e), F(e))),
      Add(e, Mul(Lit(0), Div(Lit(1), e))),
      Div(e, Lit(1)),
    ]
    @ (
      switch (e) {
      | Mul(Div(x, y), z) => [Div(Mul(x, z), y), x]
      | Mul(Var("i"), Var("i")) => [Neg(Lit(1))]
      | Mul(l, _) => [Mul(l, Lit(0)), Lit(0)]
      | Div(Mul(x, _), _) => [x]
      | Div(l, r) => [Mul(Div(l, r), Div(r, r)), Lit(1), Div(r, l)]
      | F(Add(x, y)) => [Add(F(x), F(y))]
      | Sub(_) => [Lit(0)]
      | F(x)
      | Loop(x)
      | Neg(x) => [x]
      | Square(_) => [Neg(Lit(1)), Lit(0)]
      | Add(l, _) => [l]
      | Var(_)
      | Lit(_) => []
      }
    );

  /* `e` with laws applied at random places. The arguments of an opaque
     operand are left alone, as it is equal only to itself. */
  let rec rewrite = (~laws, e: arith): QCheck.Gen.t(arith) => {
    let go = rewrite(~laws);
    let* e =
      switch (e) {
      | Neg(x) => map(x => Neg(x), go(x))
      | Square(x) => map(x => Square(x), go(x))
      | Add(l, r) => map2((l, r) => Add(l, r), go(l), go(r))
      | Sub(l, r) => map2((l, r) => Sub(l, r), go(l), go(r))
      | Mul(l, r) => map2((l, r) => Mul(l, r), go(l), go(r))
      | Var(_)
      | Lit(_)
      | Div(_)
      | F(_)
      | Loop(_) => return(e)
      };
    switch (laws(e)) {
    | [] => return(e)
    | rewritten =>
      oneof_weighted([(2, return(e)), (1, oneof_list(rewritten))])
    };
  };

  /* Random trees rarely repeat the same divisor or multiply by zero. */
  let candidate = e => {
    let x = Var("a");
    let y = Var("b");
    oneof_weighted([
      (
        5,
        map(r => (e, r), rewrite(~laws=p => sound(p) @ tempting(p), e)),
      ),
      (2, map(r => (e, r), rewrite(~laws=sound, e))),
      (1, return((Mul(Div(x, y), y), x))),
      (1, return((x, Add(x, Mul(Lit(0), Div(Lit(1), y)))))),
      (1, return((Mul(Var("i"), Var("i")), Neg(Lit(1))))),
    ]);
  };

  let pairs = (~nat, make_pair) =>
    QCheck.make(
      ~print=((l, r)) => show(l) ++ " to " ++ show(r),
      {
        let* size = int_range(2, 12);
        let* e = gen(~nat, size);
        make_pair(e);
      },
    );
};

/* The context of theorems about three variables of the given type, with the
   operands of Arith defined. Made once, as making it evaluates a program. */
let arith_ctx = (typ: string): Lazy.t(SemanticCtx.t) =>
  lazy({
    let program =
      "use Int in "
      ++ defs
      ++ "theorem t = "
      ++ (
        List.map(Arith.vars, ~f=x => "forall " ++ x ++ " : Int -> ")
        |> String.concat
      )
      ++ "a == a in t";
    theorem_of(
      String.substr_replace_all(program, ~pattern="Int", ~with_=typ),
    ).
      ctx;
  });

/* Whether `lhs` may be replaced by `rhs`, and the two sides. */
let check_arith = (ctx, (lhs, rhs)) => {
  let ctx = Lazy.force(ctx);
  let (from_, to_) = (
    typed_in(ctx, Arith.show(lhs)),
    typed_in(ctx, Arith.show(rhs)),
  );
  let goal = Exp.fresh(BinOp(Poly(Equals), from_, to_));
  let is_accepted =
    switch (Web.RewriteChecker.check_rewrite(~ctx, ~goal, ~from_, ~to_)) {
    | Valid => true
    | Refused(_) => false
    };
  (is_accepted, from_, to_);
};

[@deriving show({ with_path: false })]
type outcome =
  | Number(Atom.t)
  | Stuck
  | StepLimit;

let equal_outcome = (l, r) =>
  switch (l, r) {
  | (Number(x), Number(y)) => Atom.equal(x, y)
  | (Stuck, Stuck)
  | (StepLimit, StepLimit) => true
  | (Number(_) | Stuck | StepLimit, _) => false
  };

/* The evaluator used by hazel run. A loop reaching the limit is distinct
   from a completed expression with no number (for example, 1 / 0). */
let outcome = (env, e) =>
  switch (Evaluator.evaluate_and_limit(~env, ~step_limit=1000, e)) {
  | StepLimitExceeded => StepLimit
  | LimitedCompleted((result, _)) =>
    switch (Exp.term_of(Exp.strip_wrappers(result))) {
    | Atom(a) => Number(a)
    /* A numeric result in any other form is stuck. */
    | _ => Stuck
    }
  };

let assignments = {
  open QCheck.Gen;
  let number =
    oneof_weighted([
      (4, int_range(-3, 3)),
      (1, oneof_list([Int.min_value, Int.max_value, 46341])),
      (1, int),
    ]);
  QCheck.make(
    ~print=QCheck.Print.(list(list(int))),
    list_size(
      return(9),
      list_size(return(List.length(Arith.vars)), number),
    ),
  );
};

let environments = (atom, samples) =>
  [
    [3, 2, 0],
    [(-3), 0, (-1)],
    [Int.max_value, (-2), Int.min_value],
    ...samples,
  ]
  |> List.map(~f=ns =>
       Environment.add_bindings(
         Builtins.env_init,
         List.map2_exn(Arith.vars, ns, ~f=(x, n) =>
           (x, Exp.fresh(Atom(atom(n))))
         ),
       )
     );

/* An accepted rewrite has the same numeric result, or fails alike, for
   every assignment to its free variables. */
let accepted_is_equal = (accepted, results) =>
  !accepted
  || !List.is_empty(results)
  && List.for_all(results, ~f=((a, b)) => {
       equal_outcome(a, b)
       || QCheck.Test.fail_reportf(
            "accepted_is_equal: %s vs %s",
            show_outcome(a),
            show_outcome(b),
          )
     });

let produces_number = results =>
  List.exists(
    results,
    ~f=
      fun
      | (Number(_), _) => true
      | (Stuck | StepLimit, _) => false,
  );

let soundness = (mode, atom: int => Atom.t) => {
  let ctx = arith_ctx(mode);
  let accepted = QuickAndSlow.aim(~minimum=30, "accepted");
  let changed = QuickAndSlow.aim(~minimum=5, "accepted changes");
  let numeric = QuickAndSlow.aim(~minimum=10, "produced numbers");
  let refused = QuickAndSlow.aim(~minimum=30, "refused");
  QuickAndSlow.law(
    ~quick=6,
    ~count=150,
    ~parts=2,
    ~aims=[accepted, changed, refused, numeric],
    mode ++ " algebra preserves evaluation",
    QCheck.pair(
      Arith.pairs(~nat=String.equal(mode, "Nat"), Arith.candidate),
      assignments,
    ),
    ((pair, samples)) => {
      let (ok, l, r) = check_arith(ctx, pair);
      QuickAndSlow.reach(ok ? accepted : refused);
      if (ok && !Exp.fast_equal(l, r)) {
        QuickAndSlow.reach(changed);
      };
      let results =
        ok
          ? List.map(environments(atom, samples), ~f=env =>
              (outcome(env, l), outcome(env, r))
            )
          : [];
      if (produces_number(results)) {
        QuickAndSlow.reach(numeric);
      };
      accepted_is_equal(ok, results);
    },
  );
};

/* Rearranging a polynomial without dropping a partial operand is accepted. */
let rearranged_is_accepted = (ctx, pair) => {
  let (accepted, _, _) = check_arith(ctx, pair);
  accepted;
};

let rearrangements =
  QuickAndSlow.law(
    ~quick=5,
    ~parts=3,
    ~count=150,
    "Int algebra accepts rearranged polynomials",
    Arith.pairs(~nat=false, e =>
      QCheck.Gen.map(r => (e, r), Arith.rewrite(~laws=Arith.sound, e))
    ),
    rearranged_is_accepted(arith_ctx("Int")),
  );

let laws =
  rearrangements
  @ soundness("Int", n => Int(Bigint.of_int(n)))
  @ soundness("SInt", n => SInt(n))
  @ soundness("Nat", n => Nat(Bigint.abs(Bigint.of_int(n))));

let tests = (
  "AlgebraCheck",
  [
    test_case(
      "a verdict belongs to its selection and scope",
      `Quick,
      selection_changes,
    ),
    step_case(
      "an algebra step replaces one side by the other",
      "theorem t = forall n : Int -> n + n == 2 * n in t",
      ~at="n + n",
      ~with_="2 * n",
      Some("2 * n == 2 * n"),
    ),
    step_case(
      "an algebra step that does not hold is not taken",
      "theorem half = forall n : Int -> n / 2 * 2 == n in half",
      ~at="n / 2 * 2",
      ~with_="n",
      None,
    ),
    /* The parameter can be bound to `1 / 0`, which evaluation goes past. */
    step_case(
      "a function's parameter need not stand for a value",
      "theorem t = forall n : Int -> (fun x : Int -> 0 * x)(1 / n) == 0 in t",
      ~at="0 * x",
      ~with_="0",
      None,
    ),
    test_case(
      "a function parameter hides a goal variable",
      `Quick,
      () => {
        let { ctx, _ } =
          theorem_of("theorem t = forall x : Int -> x == x in t");
        /* Substitution normally renames the inner x. Supply a goal with
           both names still present to test the binder lookup itself. */
        let (_, goal) =
          Statics.mk(
            CoreSettings.on,
            SemanticCtx.get_ctx(ctx),
            AtOnce.exp("(fun x : Int -> 0 * x)(1 / x) == 0"),
          );
        let from_ =
          ProofHacks.nth_exp(typed_in(ctx, "0 * x"), 0, goal)
          |> Option.value_exn;
        check(
          result_typ,
          "the local x can fail",
          Refused(NotEqual),
          Web.RewriteChecker.check_rewrite(
            ~ctx,
            ~goal,
            ~from_,
            ~to_=typed_in(ctx, "0"),
          ),
        );
      },
    ),
    step_case(
      "algebra under a function",
      "theorem t = (fun x : Int -> x + x)(1) == 2 in t",
      ~at="x + x",
      ~with_="2 * x",
      Some("(fun x:Int -> 2 * x)(1) == 2"),
    ),
    test_case(
      "a refused step and its tail recover after a type edit",
      `Quick,
      recovery,
    ),
    step_case(
      "a saved step cannot reassociate floats",
      "theorem t = forall x : Float -> forall y : Float -> forall z : Float -> (x +. y) +. z ==. x +. (y +. z) in t",
      ~at="(x +. y) +. z",
      ~with_="x +. (y +. z)",
      None,
    ),
    case(
      "Int division is not exact",
      Refused(NotEqual),
      [("a / 2 * 2", "a"), ("a / a", "1")],
    ),
    case(
      "division is opaque, also where it is exact",
      Refused(NotEqual),
      [("a * 2 / 2", "a")],
    ),
    case(
      "i and e are variables like any other",
      Refused(NotEqual),
      ~binders="forall i : Int -> forall e : Int -> ",
      [("i * i", "-1"), ("i ** 2", "0 - 1"), ("e", "2")],
    ),
    case(
      "polynomials",
      Valid,
      [
        ("(a + b) ** 2", "a * a + 2 * a * b + b ** 2"),
        ("(a - b) * (a + b)", "a ** 2 - b ** 2"),
        ("a - a", "0"),
        ("0 * a", "0"),
        ("a ** 0", "1"),
        ("-(a - b)", "b - a"),
        ("a ** (1 + 1)", "a * a"),
        ("2 ** 100 * a", "a * 1267650600228229401496703205376"),
      ],
    ),
    case(
      "wrong polynomials",
      Refused(NotEqual),
      [("a + a", "3 * a"), ("a * b", "a + b"), ("a ** 2", "a")],
    ),
    case(
      "an opaque operand is equal to itself",
      Valid,
      ~defs="let f = fun x : Int -> 10 / x in let p = (1, a=2) in",
      [
        ("f(a) + f(a)", "2 * f(a)"),
        ("a / b + 1", "1 + a / b"),
        ("(if a == 0 then 1 else 2) * 3", "3 * (if a == 0 then 1 else 2)"),
        ("p.a + a", "a + p.a"),
        ("a ** b * a", "a * a ** b"),
      ],
    ),
    case(
      "an opaque operand is not equal to another",
      Refused(NotEqual),
      ~defs="let f = fun x : Int -> 10 / x in",
      [("f(a)", "f(b)"), ("a / b", "b / a"), ("a ** b", "b ** a")],
    ),
    case(
      "an operand that may have no value does not go away or appear",
      Refused(NotEqual),
      ~defs,
      [
        ("f(a) - f(a)", "0"),
        ("0 * (1 / a)", "0"),
        ("0", "0 * loop(a)"),
        ("a ** b * 0", "0"),
        ("a", "a + 0 * f(b)"),
      ],
    ),
    case(
      "a power that always fails",
      Refused(NotEqual),
      [("a ** (-1) * a", "1")],
    ),
    case(
      "a variable of unknown type may not be a number",
      Refused(UnknownType),
      ~binders="forall x -> ",
      [("x + 0", "x"), ("x - x", "0")],
    ),
    test_case(
      "an operand whose type clashes with its operator is refused", `Quick, () =>
      List.iter(
        ["Float", "String", "Bool", "(Int -> Int)", "Nat"],
        ~f=typ => {
          let binders = Printf.sprintf("forall x : %s -> ", typ);
          List.iter(
            [
              ("x - x", "0"),
              ("x + 0", "x"),
              ("(x : Int) - (x : Int)", "0"),
            ],
            ~f=((lhs, rhs)) =>
            check(
              bool,
              typ ++ ": " ++ lhs ++ " to " ++ rhs,
              false,
              Web.RewriteChecker.equal_result(
                Valid,
                check_sides(~binders, lhs, rhs),
              ),
            )
          );
        },
      )
    ),
    case(
      "two holes may be filled differently",
      Refused(HasHole),
      ~defs="let f = fun x : Int -> 10 / x in",
      [
        ("a + 0", "?"),
        ("a + f(?)", "f(?) + a"),
        ("f((a : ?)) + 1", "1 + f((a : ?))"),
      ],
    ),
    drop_zero_after_quote("of_jdmt ?", Refused(HasHole)),
    drop_zero_after_quote(
      "of_jdmt matched_arrow ? with 1",
      Refused(HasHole),
    ),
    drop_zero_after_quote("of_alfa_exp _", Refused(HasHole)),
    drop_zero_after_quote("of_alfa_typ Num", Valid),
    case(
      "Float arithmetic rounds",
      Refused(Float),
      ~binders="forall x : Float -> ",
      ~eq="==.",
      [("x", "x"), ("x +. 0.0", "x")],
    ),
    case(
      "a module member defined as Int",
      Valid,
      ~defs="module M = { type T = Int } in",
      ~binders="forall n : M.T -> ",
      [("n + n", "2 * n")],
    ),
    case(
      "Nat polynomials",
      Valid,
      ~defs="use Nat in",
      ~binders="forall a : Nat -> forall b : Nat -> ",
      [("(a + b) ** 2", "a * a + 2 * a * b + b ** 2"), ("0 * a", "0")],
    ),
    case(
      "Nat division is not exact",
      Refused(NotEqual),
      ~defs="use Nat in",
      ~binders="forall a : Nat -> ",
      [("a / 2 * 2", "a"), ("monus(a, 1) + 1", "a")],
    ),
    case(
      "a definition stands for its value",
      Valid,
      ~defs="let n = 3 in",
      [("n + n", "6"), ("a * 3", "n * a")],
    ),
    case(
      "a definition that fails has no value",
      Refused(NotEqual),
      ~defs="let bad : Int = 1 / 0 in",
      [("0 * bad", "0")],
    ),
    case(
      "a polynomial too large to multiply out is refused",
      Refused(TooLarge),
      [("(a + b + i + 1) ** 900", "(1 + a + b + i) ** 900")],
    ),
  ]
  @ laws,
);
