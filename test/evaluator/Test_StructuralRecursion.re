open Alcotest;
open Test_ProofMap.Harness;

/* Structural-recursion detection.
 *
 * StructuralRecursion.re recognizes fixpoints whose every recursive
 * call passes, in one fixed argument position, a strict subterm of
 * that position's parameter. The standardness routine judges such a
 * fixpoint applied to a standard argument standard, so a rule cited at
 * the call needs nothing of it. Any other recursion leaves `!!e` to
 * prove. Each test cites `refl_lemma` at the call. */

let expect_standard = (src: string): unit => {
  let (pm, proof, obs) = obligations_named("t", refl_lemma ++ src);
  Alcotest.check(
    Alcotest.list(Alcotest.string),
    "no obligations",
    [],
    List.map(~f=show_obligation, obs),
  );
  check_proven("Proven", pm, proof);
};

let expect_unknown = (call: string, src: string): unit => {
  let (_, _, obs) = obligations_named("t", refl_lemma ++ src);
  Alcotest.check(
    Alcotest.list(Alcotest.string),
    "the call's standardness is left to prove",
    ["!! " ++ call],
    standardness_goals(obs),
  );
};

/* --- A Term-ADT decision procedure ------------------------------------ */

/* `size` recurses on constructor payloads, the classic metatheory
 * shape. */
let test_term_adt_size_passes = () =>
  expect_standard(
    {|type Term = +Var(Int)+Lam(Term)+Ap(Term, Term) in let size = fun e -> case e | Var(n) => 1 | Lam(b) => 1 + size(b) | Ap(e1, e2) => 1 + size(e1) + size(e2) end in theorem t = forall x: Term -> size(x) == size(x) proof at size(x) == size(x) do rewrite same end end in t|},
  );

/* The same procedure written with surface `fix` (recursive `let`s
 * elaborate to the same FixF; both spellings must be standard). */
let test_explicit_fix_passes = () =>
  expect_standard(
    {|type Term = +Var(Int)+Lam(Term)+Ap(Term, Term) in let size = fix f -> fun e -> case e | Var(n) => 1 | Lam(b) => 1 + f(b) | Ap(e1, e2) => 1 + f(e1) + f(e2) end in theorem t = forall x: Term -> size(x) == size(x) proof at size(x) == size(x) do rewrite same end end in t|},
  );

/* --- List recursion (the Ex_ReverseReverse shapes) ---------------------- */

/* `snoc` recurses on the tail through `h :: t`; `rev` calls `snoc`
 * (a nested, itself-structural fix after substitution) around its own
 * structural call. The routine reads `snoc`'s result type, which `rev`'s
 * needs, off the parameters' annotations. */
let test_snoc_rev_pass = () =>
  expect_standard(
    {|let snoc = fun (xs: [Int]) -> fun (y: Int) -> case xs | [] => [y] | h :: t => h :: snoc(t)(y) end in let rev = fun (l: [Int]) -> case l | [] => [] | h :: t => snoc(rev(t))(h) end in theorem t = forall x: [Int] -> rev(x) == rev(x) proof at rev(x) == rev(x) do rewrite same end end in t|},
  );

/* --- Depth: strict subterms through nested pattern layers -------------- */

/* `Ap(Lam(b), a)` binds `b` two constructor layers down; tracking is
 * transitive, so `h(b)` passes. */
let test_nested_pattern_depth_passes = () =>
  expect_standard(
    {|type Term = +Var(Int)+Lam(Term)+Ap(Term, Term) in let h = fun e -> case e | Ap(Lam(b), a) => h(b) | Ap(e1, e2) => 0 | Lam(b) => 0 | Var(n) => 0 end in theorem t = forall x: Term -> h(x) == h(x) proof at h(x) == h(x) do rewrite same end end in t|},
  );

/* Casing on an already-strict variable: bindings stay strict
 * (subterm-of-subterm), one case at a time. */
let test_two_step_case_passes = () =>
  expect_standard(
    {|type Term = +Var(Int)+Lam(Term)+Ap(Term, Term) in let h = fun e -> case e | Ap(l, a) => case l | Lam(b) => h(b) | Var(n) => 0 | Ap(e1, e2) => h(e1) end | Lam(b) => 0 | Var(n) => 0 end in theorem t = forall x: Term -> h(x) == h(x) proof at h(x) == h(x) do rewrite same end end in t|},
  );

/* --- Nat addition patterns -------------------------------------------- */

/* `m` in the Nat pattern `m + 1` is one below the argument. */
let test_nat_predecessor_passes = () =>
  expect_standard(
    {|let double = fun (n : Nat) -> case n | 0 => n | m + 1 => double(m) end in theorem t = forall x: Nat -> double(x) == double(x) proof at double(x) == double(x) do rewrite same end end in t|},
  );

/* Every Int is `m + 1` for some Int `m`, so this never stops. */
let test_int_predecessor_unknown = () =>
  expect_unknown(
    "f(1)",
    {|let f = fun (n : Int) -> case n | m + 1 => f(m) end in theorem t = f(1) == f(1) proof at f(1) == f(1) do rewrite same end end in t|},
  );

/* `m + 0` is the argument itself. */
let test_nat_plus_zero_unknown = () =>
  expect_unknown(
    "f(x)",
    {|let f = fun (n : Nat) -> case n | m + 0 => f(m) end in theorem t = forall x: Nat -> f(x) == f(x) proof at f(x) == f(x) do rewrite same end end in t|},
  );

/* `m + 2` is two below the argument, so `m + 1` is below it too. */
let test_nat_two_below_passes = () =>
  expect_standard(
    {|use Nat in let fib = fun n -> case n | 0 => 0 | 1 => 1 | m + 2 => fib(m + 1) + fib(m) end in theorem t = forall x: Nat -> fib(x) == fib(x) proof at fib(x) == fib(x) do rewrite same end end in t|},
  );

/* `m + 1` under the pattern `m + 1` is the argument itself. */
let test_nat_same_sum_unknown = () =>
  expect_unknown(
    "f(x)",
    {|use Nat in let f = fun n -> case n | 0 => 0 | m + 1 => f(m + 1) end in theorem t = forall x: Nat -> f(x) == f(x) proof at f(x) == f(x) do rewrite same end end in t|},
  );

/* --- Non-structural recursion is left to prove ---------------------- */

/* `n - 1` with no lower bound: on an Int, `n != 0` isn't one. */
let test_arithmetic_recursion_unknown = () =>
  expect_unknown(
    "f(1)",
    {|let f = fun n -> if n == 0 then 0 else f(n - 1) in theorem t = f(1) == f(1) proof at f(1) == f(1) do rewrite same end end in t|},
  );

/* `f(e)` passes the parameter itself, which is not strict. */
let test_self_argument_unknown = () =>
  expect_unknown(
    "f(1)",
    {|let f = fun e -> f(e) in theorem t = f(1) == f(1) proof at f(1) == f(1) do rewrite same end end in t|},
  );

/* A reconstructed argument (`Ap(e1, e1)` builds a new term of the
 * same size) is not a subterm. */
let test_reconstructed_argument_unknown = () =>
  expect_unknown(
    "f(Var(1))",
    {|type Term = +Var(Int)+Lam(Term)+Ap(Term, Term) in let f = fun e -> case e | Var(n) => 0 | Lam(b) => f(b) | Ap(e1, e2) => f(Ap(e1, e1)) end in theorem t = f(Var(1)) == f(Var(1)) proof at f(Var(1)) == f(Var(1)) do rewrite same end end in t|},
  );

/* Each call decreases somewhere, but not in one fixed position. */
let test_inconsistent_positions_unknown = () =>
  expect_unknown(
    "g([1])([2])",
    {|let g = fun a -> fun b -> case a | [] => 0 | h :: t => case b | [] => g(t)(b) | j :: u => g(a)(u) end end in theorem t = g([1])([2]) == g([1])([2]) proof at g([1])([2]) == g([1])([2]) do rewrite same end end in t|},
  );

/* Shadowing kills the strict-subterm status: `t` is rebound before
 * the call. */
let test_shadowed_subterm_unknown = () =>
  expect_unknown(
    "s([1])",
    {|let s = fun l -> case l | [] => 0 | h :: t => let t = [] in s(t) end in theorem t = s([1]) == s([1]) proof at s([1]) == s([1]) do rewrite same end end in t|},
  );

/* --- Recursion on a number, guarded ----------------------------------- */

/* `name` defined as `f`, cited at `call`. */
let recursion = (~nat=false, f: string, call: string): string =>
  (nat ? "use Nat in " : "")
  ++ "let f = "
  ++ f
  ++ " in theorem t = "
  ++ call
  ++ " == "
  ++ call
  ++ " proof at "
  ++ call
  ++ " == "
  ++ call
  ++ " do rewrite same end end in t";

let guarded_standard = [
  (
    "on an Int above a bound",
    false,
    "fun n -> if n <= 0 then 1 else n * f(n - 1)",
  ),
  (
    "with the literal first",
    false,
    "fun n -> if 0 >= n then 1 else n * f(n - 1)",
  ),
  ("through `!`", false, "fun n -> if !(n > 0) then 1 else n * f(n - 1)"),
  (
    "under `&&` where it holds",
    false,
    "fun n -> if n > 0 && n < 100 then f(n - 2) else 0",
  ),
  (
    "under `||` where it fails",
    false,
    "fun n -> if n <= 0 || n > 100 then 0 else f(n - 1)",
  ),
  (
    "on a Nat past 0",
    true,
    "fun n -> if n == 0 then 1 else n * f(monus(n, 1))",
  ),
  (
    "on a Nat past a case's literal",
    true,
    "fun n -> case n | 0 => 1 | m => m * f(monus(m, 1)) end",
  ),
];

let guarded_unknown = [
  ("going up", false, "fun n -> if n <= 0 then 1 else f(n + 1)"),
  ("by 0", false, "fun n -> if n <= 0 then 1 else f(n - 0)"),
  (
    "guarded on another variable",
    false,
    "fun n -> fun m -> if m <= 0 then 0 else f(n - 1)(m)",
  ),
  (
    "rebound after the guard",
    false,
    "fun n -> if n <= 0 then 0 else let n = n + 5 in f(n - 1)",
  ),
  (
    "in the branch the guard doesn't cover",
    false,
    "fun n -> if n <= 0 then f(n - 1) else 0",
  ),
  ("halving", false, "fun n -> if n <= 0 then 0 else f(n / 2)"),
  ("through a helper", false, "fun n -> if n <= 0 then 0 else f(dec(n))"),
  ("on a Nat with no guard", true, "fun n -> f(monus(n, 1))"),
];

let guarded_tests =
  List.map(
    ~f=
      ((what, nat, f)) =>
        test_case("standard: " ++ what, `Quick, () =>
          expect_standard(recursion(~nat, f, "f(3)"))
        ),
    guarded_standard,
  )
  @ List.map(
      ~f=
        ((what, nat, f)) =>
          test_case("left to prove: " ++ what, `Quick, () =>
            expect_unknown(
              String.is_substring(f, ~substring="fun m") ? "f(3)(1)" : "f(3)",
              (nat ? "" : "let dec = fun (x : Int) -> x - 1 in ")
              ++ recursion(
                   ~nat,
                   f,
                   String.is_substring(f, ~substring="fun m")
                     ? "f(3)(1)" : "f(3)",
                 ),
            )
          ),
      guarded_unknown,
    );

let tests = (
  "Evaluator.StructuralRecursion",
  [
    test_case("Term-ADT size is standard", `Quick, test_term_adt_size_passes),
    test_case(
      "the explicit fix spelling is standard",
      `Quick,
      test_explicit_fix_passes,
    ),
    test_case(
      "snoc/rev list recursion is standard",
      `Quick,
      test_snoc_rev_pass,
    ),
    test_case(
      "a strict subterm through nested pattern layers is standard",
      `Quick,
      test_nested_pattern_depth_passes,
    ),
    test_case(
      "casing on an already-strict variable stays strict",
      `Quick,
      test_two_step_case_passes,
    ),
    test_case(
      "Nat recursion through m + 1 passes",
      `Quick,
      test_nat_predecessor_passes,
    ),
    test_case(
      "Int recursion through m + 1 is left to prove",
      `Quick,
      test_int_predecessor_unknown,
    ),
    test_case(
      "Nat recursion through m + 0 is left to prove",
      `Quick,
      test_nat_plus_zero_unknown,
    ),
    test_case(
      "Nat recursion to m + 1 under m + 2 passes",
      `Quick,
      test_nat_two_below_passes,
    ),
    test_case(
      "Nat recursion to m + 1 under m + 1 is left to prove",
      `Quick,
      test_nat_same_sum_unknown,
    ),
    test_case(
      "arithmetic recursion is left to prove",
      `Quick,
      test_arithmetic_recursion_unknown,
    ),
    test_case(
      "passing the parameter itself is left to prove",
      `Quick,
      test_self_argument_unknown,
    ),
    test_case(
      "passing a re-constructed term is left to prove",
      `Quick,
      test_reconstructed_argument_unknown,
    ),
    test_case(
      "inconsistent decreasing positions are left to prove",
      `Quick,
      test_inconsistent_positions_unknown,
    ),
    test_case(
      "rebinding the subterm variable defeats the call",
      `Quick,
      test_shadowed_subterm_unknown,
    ),
  ]
  @ guarded_tests,
);
