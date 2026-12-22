open Alcotest;
open Language;

/* When statics compares two applied recursive families. */

let errors = (program: string): list(string) =>
  Test_Evaluator_Prelude.parse_exp(program)
  |> StandaloneProgram.statics_and_elab
  |> fst
  |> Haz3lcore.ErrorPrint.all;

let accepted = (name, program) =>
  test_case(name, `Quick, () =>
    check(list(string), "no static errors", [], errors(program))
  );

let tests = (
  "Statics.FamilyMeet",
  [
    /* 2254/F201: one family, its head written in two ways. */
    accepted(
      "a payload named by an alias",
      "type I(a) = a in type P(a) = + L + N(a, P([a])) in type Q(a) = + L + N(I(a), Q([a])) in let x : P(Int) = L in let y : Q(Int) = x in 1",
    ),
    accepted(
      "a recursive call named by an alias, its argument doubling",
      "type Id(a) = a in type N(a) = + Nil + Cons(a, N((a, a))) in type O(a) = + Nil + Cons(a, Id(O((a, a)))) in let x : N(Int) = Nil in let y : O(Int) = x in y",
    ),
    accepted(
      "a deferred slot, against the normalized type of a module",
      "module M = { type T(d, V) = + E + F(T(V, _)((d, V))); let f : T(Int, Bool) -> Int = fun s -> 1 } in let x : M.T(Int, Bool) = E in M.f(x)",
    ),
    accepted(
      "a deferred slot, in the type of a list",
      "type T(d, U) = + C + R(T(U, _)([d])) in let w : T(Int, Int) = C in let v = (if true then C else w) in case v :: [] | x :: _ => x | _ => w end",
    ),
  ],
);
