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
 * value of its type, like a division law at a zero divisor. Nothing
 * guards either. To test an axiom, try to derive `true == false`, with
 * a self-negating call like `p` above.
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

let a = var("a");
let b = var("b");
let c = var("c");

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

let axioms: list((string, Exp.t)) = [
  /* Reflexivity of equality. */
  ("refl", forall("x", eq(eq(var("x"), var("x")), tt))),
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
  /* --- Nat -------------------------------------------------------------
   *
   * What `algebra` can't check about Nat. It reasons over Int, where
   * `m + 1 == 0` has a solution, and `monus` truncates, so it isn't a
   * polynomial. The binders range over Nats, so both sides are defined.
   * They are stated with Nat operators, so they don't match Int goals,
   * where the first is false. */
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

let v: NewProofCtx.t =
  List.fold_left(
    ~f=(ctx, (name, exp)) => NewProofCtx.add_exp(name, exp, ctx),
    ~init=[],
    axioms,
  );
