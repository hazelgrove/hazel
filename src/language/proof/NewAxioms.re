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
 * guards either yet. To test an axiom, try to derive `true == false`, with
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
let forall = (x: string, body: Exp.t): Exp.t =>
  Forall(Var(x) |> Pat.fresh, body) |> Exp.fresh;

/* The innermost binder is last in `xs`. */
let foralls = (xs: list(string), body: Exp.t): Exp.t =>
  List.fold_right(~f=forall, xs, ~init=body);

let a = var("a");
let b = var("b");
let c = var("c");

let axioms: list((string, Exp.t)) = [
  /* Reflexivity of equality. */
  ("refl", forall("x", eq(eq(var("x"), var("x")), tt))),
  /* Definition of implication. Kleene: ==> is *defined* as !a || b. */
  ("impl_def", foralls(["a", "b"], eq(a ==>> b, neg(a) ||| b))),
  /* Commutativity / associativity: Kleene ∧/∨ are symmetric. */
  ("and_comm", foralls(["a", "b"], eq(a &&& b, b &&& a))),
  ("or_comm", foralls(["a", "b"], eq(a ||| b, b ||| a))),
  /* The custom infix ops inherit OCaml associativity (`&&&` is
   * right-assoc, `|||` left-assoc), so the associativity laws use the
   * prefix constructors to make the grouping explicit. */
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
  /* De Morgan: valid in strong Kleene (¬U = U on both sides). */
  (
    "demorgan_and",
    foralls(["a", "b"], eq(neg(a &&& b), neg(a) ||| neg(b))),
  ),
  (
    "demorgan_or",
    foralls(["a", "b"], eq(neg(a ||| b), neg(a) &&& neg(b))),
  ),
  /* Units / annihilators. U ∧ T = U, U ∧ F = F, U ∨ T = T, U ∨ F = U. */
  ("and_true", forall("a", eq(a &&& tt, a))),
  ("and_false", forall("a", eq(a &&& ff, ff))),
  ("or_true", forall("a", eq(a ||| tt, tt))),
  ("or_false", forall("a", eq(a ||| ff, a))),
  /* Double negation: ¬¬U = U. */
  ("not_not", forall("a", eq(neg(neg(a)), a))),
  /* Implication units. (U ==> T) = ¬U ∨ T = T; (T ==> a) = F ∨ a = a;
   * (F ==> a) = T ∨ a = T (even for a = U). */
  ("impl_true", forall("a", eq(a ==>> tt, tt))),
  ("true_impl", forall("a", eq(tt ==>> a, a))),
  ("false_impl", forall("a", eq(ff ==>> a, tt))),
];

let v: NewProofCtx.t =
  List.fold_left(
    ~f=(ctx, (name, exp)) => NewProofCtx.add_exp(name, exp, ctx),
    ~init=[],
    axioms,
  );
