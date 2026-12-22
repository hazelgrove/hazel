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

let rejected = (name, program) =>
  test_case(name, `Quick, () =>
    check(bool, "a static error", false, List.is_empty(errors(program)))
  );

/* A value of [N] used at [O], each a list that calls itself at the
   argument given. */
let two_lists = (~aliases="", n, o, ty) =>
  Printf.sprintf(
    "%stype N(a) = + Nil + Cons(a, %s) in type O(a) = + Nil + Cons(a, %s) in let x : N(Int) = Nil in let y : O(%s) = x in y",
    aliases,
    n,
    o,
    ty,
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
    /* 2254/F202: two families that differ, whose comparison no repeated
       pair ends. Without a bound on the work these do not finish. */
    rejected(
      "arguments that double, with nothing else to tell the two apart",
      "type P(a) = + L + N(P((a, a))) in type Q(a) = + L + N(Q((a, Int))) in let f = fun (x : Q(Int)) -> 1 in let x : P(Int) = L in f(x)",
    ),
    rejected(
      "arguments that double",
      two_lists("N((a, a))", "O((a, Int))", "Bool"),
    ),
    rejected(
      "one family written in two ways, at two arguments",
      two_lists(
        ~aliases="type Id(a) = a in ",
        "N((a, a))",
        "Id(O((a, a)))",
        "Bool",
      ),
    ),
    /* The same lists, but no step of the comparison finds it out: the bound
       ends it, on the side that rejects. */
    rejected(
      "one family, its recursive call written out once in the other",
      two_lists(
        "N((a, a))",
        "+ Nil + Cons((a, a), O(((a, a), (a, a))))",
        "Int",
      ),
    ),
    rejected(
      "arguments that triple",
      two_lists("N((a, a, a))", "O((a, a, Int))", "Bool"),
    ),
    rejected(
      "arguments that grow tenfold",
      two_lists(
        "N((a, a, a, a, a, a, a, a, a, a))",
        "O((a, a, a, a, a, a, a, a, a, Int))",
        "Int",
      ),
    ),
    rejected(
      "recursive calls that branch",
      two_lists("(N([a]), N((a, Int)))", "(O([a]), O((a, Bool)))", "Int"),
    ),
    rejected(
      "a perfect tree and one with a constructor more",
      "type P(a) = + Leaf(a) + Node(P((a, a))) in type Q(a) = + Leaf(a) + Node(Q((a, a))) + Extra in let x : P(Int) = Leaf(1) in let f : Q(Int) -> Int = fun _ -> 1 in f(x)",
    ),
    test_case(
      "constructors are compared before any payload",
      `Quick,
      () => {
        let sum = (names): ConstructorMap.t(int) =>
          List.map(names, ~f=((name, payload)) =>
            ConstructorMap.Variant(
              name,
              ConstructorMap.empty_variant_ann,
              payload,
            )
          );
        let meet = (a, b) =>
          ConstructorMap.meet(
            Int.equal,
            (_, _) => fail("met a payload"),
            sum(a),
            sum(b),
          )
          |> Option.is_some;
        check(
          bool,
          "one more",
          false,
          meet([("A", Some(1))], [("A", Some(1)), ("B", None)]),
        );
        check(
          bool,
          "a payload on one side",
          false,
          meet(
            [("A", Some(1)), ("B", None)],
            [("A", Some(1)), ("B", Some(2))],
          ),
        );
      },
    ),
  ],
);
