/* Built-in axioms available to every proof, applied through the ordinary
 * axiom step with no dedicated checker logic.
 *
 * Soundness means consistency: no term is provably equal to two
 * different values, so `true == false` is never provable. Proofs may do
 * more than evaluation: an equation may be proved of a term that
 * wouldn't evaluate to a value (one that errors or diverges), so whether
 * a law agrees with evaluation of an undefined term (left-to-right
 * short-circuiting `&&`, say) is not the test.
 *
 * Each axiom holds for every value of its variables' types. A variable
 * matched to a term that errors is harmless for such a law: read the
 * term as some fixed value, and nothing gives it another. The danger is
 * a term that unfolds into an equation no value satisfies, like a
 * recursive `p()` that steps to `!p()`, and a law that fails at some
 * value of its type, like a division law at a zero divisor. A rule's
 * variables range over standard values, so a step that matches one to
 * a term needs the term standard (`ProofCheck.Gate`): a looping call
 * leaves `!!p()` to prove, and `a / b` needs `b != 0`. To test an axiom,
 * try to derive `true == false`, with a self-negating call like `p`
 * above.
 *
 * Keep the name list in sync with `Statics.initial_theorems`. */

let var = (x: string): Exp.t => Var(x) |> Exp.fresh;
let tt: Exp.t = Atom(Bool(true)) |> Exp.fresh;
let ff: Exp.t = Atom(Bool(false)) |> Exp.fresh;
let band = (a: Exp.t, b: Exp.t): Exp.t =>
  BinOp(Bool(And), a, b) |> Exp.fresh;
let bor = (a: Exp.t, b: Exp.t): Exp.t => BinOp(Bool(Or), a, b) |> Exp.fresh;
let (&&&) = band;
let (|||) = bor;
let (==>>) = (a: Exp.t, b: Exp.t): Exp.t =>
  BinOp(Bool(Implies), a, b) |> Exp.fresh;
let neg = (a: Exp.t): Exp.t => UnOp(Bool(Not), a) |> Exp.fresh;
let eq = (a: Exp.t, b: Exp.t): Exp.t =>
  BinOp(Poly(Equals), a, b) |> Exp.fresh;
let nil: Exp.t = ListLit([]) |> Exp.fresh;
let cons = (x: Exp.t, xs: Exp.t): Exp.t => Cons(x, xs) |> Exp.fresh;
let app = (xs: Exp.t, ys: Exp.t): Exp.t => ListConcat(xs, ys) |> Exp.fresh;
let forall = (x: string, body: Exp.t): Exp.t =>
  Forall(Var(x) |> Pat.fresh, body) |> Exp.fresh;

/* The innermost binder is last in `xs`. */
let foralls = (xs: list(string), body: Exp.t): Exp.t =>
  List.fold_right(~f=forall, xs, ~init=body);

/* Closure-lemma builders. They use the operators user code parses to,
 * so the lemmas match user goals and the conditions DomainConditions
 * builds: `*`/`+`/`**`/`>`/`<`/`>=` parse to the Int class and `!=` to
 * Poly(NotEquals). There are no SInt or Nat versions of the lemmas. */
let mul = (a: Exp.t, b: Exp.t): Exp.t =>
  BinOp(Int(Times), a, b) |> Exp.fresh;
let add = (a: Exp.t, b: Exp.t): Exp.t =>
  BinOp(Int(Plus), a, b) |> Exp.fresh;
let pow = (a: Exp.t, b: Exp.t): Exp.t =>
  BinOp(Int(Power), a, b) |> Exp.fresh;
let neq0 = (a: Exp.t): Exp.t =>
  DomainConditions.neq_zero(DomainConditions.int_zero(), a);
let gt0 = (a: Exp.t): Exp.t =>
  BinOp(Int(GreaterThan), a, DomainConditions.int_zero()) |> Exp.fresh;
let lt0 = (a: Exp.t): Exp.t =>
  BinOp(Int(LessThan), a, DomainConditions.int_zero()) |> Exp.fresh;
let geq0 = DomainConditions.geq_zero_int;

let a = var("a");
let b = var("b");
let c = var("c");

let int = (n: int): Exp.t => Atom(Int(Bigint.of_int(n))) |> Exp.fresh;
let nat = (n: int): Exp.t => Atom(Nat(Bigint.of_int(n))) |> Exp.fresh;
let nat_add = (a: Exp.t, b: Exp.t): Exp.t =>
  BinOp(Nat(Plus), a, b) |> Exp.fresh;
let monus = (a: Exp.t, b: Exp.t): Exp.t =>
  Ap(Forward, var("monus"), Tuple([a, b]) |> Exp.fresh) |> Exp.fresh;
let forall_nat = (x: string, body: Exp.t): Exp.t =>
  Forall(
    Asc(Var(x) |> Pat.fresh, Atom(Nat) |> Typ.fresh) |> Pat.fresh,
    body,
  )
  |> Exp.fresh;

/* Standardness of partial primitives.
 *
 * A partial primitive applied to standard arguments of its type is
 * standard exactly when its domain condition holds: `!!(a / b) == (b !=
 * 0)`. The standardness routine (`Standardness`) uses these entries where
 * it meets the primitive, and a proof can cite them by name. Each is
 * (name, typed binders, the application, the condition). A primitive
 * whose condition can't be written as a Bool, such as `int_of_string`,
 * has none, and is never shown standard. */
let standard_primitives:
  list((string, list((string, Typ.t)), Exp.t, Exp.t)) = {
  let ty = (cls: Atom.cls) => Typ.temp(Atom(cls));
  let call = (f: string, arg: Exp.t) =>
    Exp.fresh(Ap(Forward, var(f), arg));
  let pair = Exp.fresh(Tuple([a, b]));
  let x = var("x");
  let is_finite = x => call("is_finite", x);
  [
    (
      "div_standard",
      [("a", ty(Int)), ("b", ty(Int))],
      Exp.fresh(BinOp(Int(Divide), a, b)),
      DomainConditions.neq_zero(DomainConditions.int_zero(), b),
    ),
    (
      "sint_div_standard",
      [("a", ty(SInt)), ("b", ty(SInt))],
      Exp.fresh(BinOp(SInt(Divide), a, b)),
      DomainConditions.neq_zero(DomainConditions.sint_zero(), b),
    ),
    (
      "nat_div_standard",
      [("a", ty(Nat)), ("b", ty(Nat))],
      Exp.fresh(BinOp(Nat(Divide), a, b)),
      DomainConditions.neq_zero(DomainConditions.nat_zero(), b),
    ),
    (
      "pow_standard",
      [("a", ty(Int)), ("b", ty(Int))],
      Exp.fresh(BinOp(Int(Power), a, b)),
      DomainConditions.geq_zero_int(b),
    ),
    (
      "sint_pow_standard",
      [("a", ty(SInt)), ("b", ty(SInt))],
      Exp.fresh(BinOp(SInt(Power), a, b)),
      Exp.fresh(
        BinOp(SInt(GreaterThanOrEqual), b, DomainConditions.sint_zero()),
      ),
    ),
    (
      "int_mod_standard",
      [("a", ty(Int)), ("b", ty(Int))],
      call("int_mod", pair),
      DomainConditions.neq_zero(DomainConditions.int_zero(), b),
    ),
    (
      "sint_mod_standard",
      [("a", ty(SInt)), ("b", ty(SInt))],
      call("sint_mod", pair),
      DomainConditions.neq_zero(DomainConditions.sint_zero(), b),
    ),
    (
      "nat_mod_standard",
      [("a", ty(Nat)), ("b", ty(Nat))],
      call("nat_mod", pair),
      DomainConditions.neq_zero(DomainConditions.nat_zero(), b),
    ),
    (
      "float_mod_standard",
      [("a", ty(Float)), ("b", ty(Float))],
      call("float_mod", pair),
      Exp.fresh(BinOp(Float(NotEquals), b, Exp.fresh(Atom(Float(0.0))))),
    ),
    (
      "int_of_float_standard",
      [("x", ty(Float))],
      call("int_of_float", x),
      is_finite(x),
    ),
    (
      "sint_of_float_standard",
      [("x", ty(Float))],
      call("sint_of_float", x),
      is_finite(x),
    ),
  ];
};

/* The laws of Int's order that chains and focuses use (`Laws`), stated
 * for `<=` and `<`: read backwards, each says the same of `>=` and `>`.
 *
 * Each holds even with every non-standard term read as one more value,
 * related by `<=` only to itself and by `<` to nothing, under which
 * `+`, `-` and negation of it give it again. So, like `refl`, they need
 * nothing of the terms they are instantiated with (`hold_at_every_term`).
 * Totality, `a <= b || b <= a`, fails there, and is not among them. */
let order_laws: list((string, Exp.t)) = {
  let le = (a, b) => BinOp(Int(LessThanOrEqual), a, b) |> Exp.fresh;
  let lt = (a, b) => BinOp(Int(LessThan), a, b) |> Exp.fresh;
  let sub = (a, b) => BinOp(Int(Minus), a, b) |> Exp.fresh;
  let negate = a => UnOp(Int(Minus), a) |> Exp.fresh;
  let law = (name, binders, premise, conclusion) => (
    name,
    foralls(binders, premise ==>> conclusion),
  );
  [
    law("le_of_eq", ["a", "b"], eq(a, b), le(a, b)),
    law("le_of_lt", ["a", "b"], lt(a, b), le(a, b)),
    law("le_trans", ["a", "b", "c"], le(a, b), le(b, c) ==>> le(a, c)),
    law("le_lt_trans", ["a", "b", "c"], le(a, b), lt(b, c) ==>> lt(a, c)),
    law("lt_le_trans", ["a", "b", "c"], lt(a, b), le(b, c) ==>> lt(a, c)),
    law("lt_trans", ["a", "b", "c"], lt(a, b), lt(b, c) ==>> lt(a, c)),
    law(
      "add_mono_l",
      ["a", "b", "c"],
      le(a, b),
      le(add(a, c), add(b, c)),
    ),
    law(
      "add_mono_r",
      ["a", "b", "c"],
      le(a, b),
      le(add(c, a), add(c, b)),
    ),
    law(
      "sub_mono_l",
      ["a", "b", "c"],
      le(a, b),
      le(sub(a, c), sub(b, c)),
    ),
    law(
      "sub_anti_r",
      ["a", "b", "c"],
      le(a, b),
      le(sub(c, b), sub(c, a)),
    ),
    law("neg_anti", ["a", "b"], le(a, b), le(negate(b), negate(a))),
  ];
};

/* The laws by which a step on an operand of `&&`, `||`, `==>` or `!`
 * steps the whole (`Laws`). `!` and the left of `==>` turn the step
 * around. Each holds even with every non-standard term read as one more
 * value, which the connectives give back and which implies only itself,
 * so they too need nothing of their instantiation. */
let connective_laws: list((string, Exp.t)) = {
  let law = (name, premise, conclusion) => (
    name,
    foralls(["a", "b", "c"], premise ==>> conclusion),
  );
  [
    law("and_mono_l", a ==>> b, a &&& c ==>> (b &&& c)),
    law("and_mono_r", a ==>> b, c &&& a ==>> (c &&& b)),
    law("or_mono_l", a ==>> b, a ||| c ==>> (b ||| c)),
    law("or_mono_r", a ==>> b, c ||| a ==>> (c ||| b)),
    law("impl_anti_l", a ==>> b, b ==>> c ==>> (a ==>> c)),
    law("impl_mono_r", a ==>> b, c ==>> a ==>> (c ==>> b)),
    law("not_anti", a ==>> b, neg(b) ==>> neg(a)),
  ];
};

/* The builtin rules that hold at every term, a term without a value
 * included, so citing one needs nothing of its instantiation. No
 * `true == false` follows from them: every other rule still needs its
 * instantiation standard, and a fact borrowed from beside a focus is
 * guarded by `!!`. */
let hold_at_every_term = [
  "refl",
  "impl_def",
  "and_comm",
  "or_comm",
  "and_assoc",
  "or_assoc",
  "demorgan_and",
  "demorgan_or",
  "and_true",
  "and_false",
  "or_true",
  "or_false",
  "not_not",
  "impl_true",
  "true_impl",
  "false_impl",
  ...List.map(~f=fst, order_laws @ connective_laws),
];

let axioms: list((string, Exp.t)) = [
  /* Reflexivity of equality. */
  ("refl", forall("x", eq(eq(var("x"), var("x")), tt))),
  /* Closes a goal `!!e`. Its instantiation has to be standard, as any
   * rule's does, so it holds exactly where the routine, a fact or closed
   * evaluation shows `!!e`, and leaves `!!e` to prove otherwise. */
  ("standard", forall("x", Exp.fresh(Standard(var("x"))))),
  /* Definition of implication. */
  ("impl_def", foralls(["a", "b"], eq(a ==>> b, neg(a) ||| b))),
  /* Commutativity and associativity of `&&` and `||`. */
  ("and_comm", foralls(["a", "b"], eq(a &&& b, b &&& a))),
  ("or_comm", foralls(["a", "b"], eq(a ||| b, b ||| a))),
  /* `band` and `bor` spell out the grouping that `&&&` and `|||` would
   * leave to OCaml's associativity. */
  (
    "and_assoc",
    foralls(
      ["a", "b", "c"],
      eq(band(band(a, b), c), band(a, band(b, c))),
    ),
  ),
  (
    "or_assoc",
    foralls(["a", "b", "c"], eq(bor(bor(a, b), c), bor(a, bor(b, c)))),
  ),
  /* De Morgan. */
  (
    "demorgan_and",
    foralls(["a", "b"], eq(neg(a &&& b), neg(a) ||| neg(b))),
  ),
  (
    "demorgan_or",
    foralls(["a", "b"], eq(neg(a ||| b), neg(a) &&& neg(b))),
  ),
  /* Units and annihilators. */
  ("and_true", forall("a", eq(a &&& tt, a))),
  ("and_false", forall("a", eq(a &&& ff, ff))),
  ("or_true", forall("a", eq(a ||| tt, tt))),
  ("or_false", forall("a", eq(a ||| ff, a))),
  /* Double negation. */
  ("not_not", forall("a", eq(neg(neg(a)), a))),
  /* Implication units. */
  ("impl_true", forall("a", eq(a ==>> tt, tt))),
  ("true_impl", forall("a", eq(tt ==>> a, a))),
  ("false_impl", forall("a", eq(ff ==>> a, tt))),
  /* The defining equations of `@`. */
  ("nil_app", forall("m", eq(app(nil, var("m")), var("m")))),
  (
    "cons_app",
    foralls(
      ["x", "xs", "m"],
      eq(
        app(cons(var("x"), var("xs")), var("m")),
        cons(var("x"), app(var("xs"), var("m"))),
      ),
    ),
  ),
  /* --- Closure lemmas ---------------------------------------------------
   *
   * Conditional rewrite rules with boolean conclusions. A cited rule
   * concluding `P` reads as `P == true` (`ProofRule.BoolReading`),
   * so rewriting `P` to `true` incurs the antecedents as obligations,
   * which are discharged like any other (applying `nonzero_mul` incurs
   * `a != 0` and `b != 0`).
   *
   * Soundness: a guard proven true has defined operands, so the
   * conclusion's arithmetic is defined and the (in)equality holds over
   * exact bigint arithmetic (`*`/`+` are total; `**` errors only on a
   * negative exponent, which `b >= 0` excludes; a > 0 and b >= 0 give
   * a ** b >= 1 > 0). With a guard undefined or false the obligation
   * can't be discharged, so the rule can't be applied.
   *
   * `b >= 0 ==> a ** b >= 0` is false for negative bases
   * ((-2) ** 3 == -8), hence the positive-base `pow_pos`. */
  (
    "nonzero_mul",
    foralls(["a", "b"], neq0(a) ==>> (neq0(b) ==>> neq0(mul(a, b)))),
  ),
  ("nonzero_of_pos", forall("a", gt0(a) ==>> neq0(a))),
  ("nonzero_of_neg", forall("a", lt0(a) ==>> neq0(a))),
  (
    "pos_mul",
    foralls(["a", "b"], gt0(a) ==>> (gt0(b) ==>> gt0(mul(a, b)))),
  ),
  (
    "pos_add",
    foralls(["a", "b"], gt0(a) ==>> (gt0(b) ==>> gt0(add(a, b)))),
  ),
  (
    "pow_pos",
    foralls(["a", "b"], gt0(a) ==>> (geq0(b) ==>> gt0(pow(a, b)))),
  ),
  /* Written `1 + b`, the form `length` unfolds to. `algebra` can't
   * see this, since it reads a power with a variable exponent as an
   * unknown. */
  (
    "pow_succ",
    foralls(
      ["a", "b"],
      geq0(b) ==>> eq(pow(a, add(int(1), b)), mul(a, pow(a, b))),
    ),
  ),
  /* --- Nat -------------------------------------------------------------
   *
   * Two facts about Nat as rewrites to cite; `algebra` checks them too.
   * The binders range over Nats, so both sides are defined. They are
   * stated with Nat operators, so they don't match Int goals, where the
   * first is false. */
  (
    "nat_succ_ne_zero",
    forall_nat("m", eq(eq(nat_add(var("m"), nat(1)), nat(0)), ff)),
  ),
  (
    "nat_add_sub",
    forall_nat(
      "a",
      forall_nat("k", eq(monus(nat_add(a, var("k")), var("k")), a)),
    ),
  ),
];

/* `standard_primitives` as citable rules: `!!(a / b) == (b != 0)` for
 * every `a` and `b` of its binders' types. */
let standardness_axioms: list((string, Exp.t)) =
  List.map(
    ~f=
      ((name, binders, application, condition)) =>
        (
          name,
          List.fold_right(
            ~f=
              ((x, t), body) =>
                Forall(Asc(Var(x) |> Pat.fresh, t) |> Pat.fresh, body)
                |> Exp.fresh,
            binders,
            ~init=eq(Exp.fresh(Standard(application)), condition),
          ),
        ),
    standard_primitives,
  );

let v: ProofCtx.t =
  List.fold_left(
    ~f=(ctx, (name, exp)) => ProofCtx.add_exp(name, exp, ctx),
    ~init=[],
    axioms @ order_laws @ connective_laws @ standardness_axioms,
  );
