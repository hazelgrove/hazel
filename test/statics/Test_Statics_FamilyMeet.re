open Alcotest;
open Language;

/* When statics compares two applied recursive families. */

let errors = (program: string): list(string) =>
  AtOnce.exp(program)
  |> StandaloneProgram.statics_and_elab
  |> fst
  |> Haz3lcore.ErrorPrint.all;

let accepted = (name, program) =>
  test_case(name, `Quick, () =>
    check(list(string), "no static errors", [], errors(program))
  );

let rejected = (~speed=`Quick, name, program) =>
  test_case(name, speed, () =>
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

/* Two chains of [depth] families, each a list that holds the one before it
   twice, equal but for the entries of the first. */
let two_chains = (~depth: int): (Ctx.t, Typ.t, Typ.t) => {
  let family = (name, entry, i) => {
    let entries =
      i == 0
        ? entry : Printf.sprintf("%s%d(a), %s%d(a)", name, i - 1, name, i - 1);
    Printf.sprintf(
      "type %s%d(a) = + Nil + Cons(%s, %s%d(a)) in ",
      name,
      i,
      entries,
      name,
      i,
    );
  };
  let chain = (name, entry) =>
    String.concat(List.init(depth, ~f=family(name, entry)));
  let ctx =
    Test_Evaluator_Prelude.parse_exp(
      chain("A", "Int") ++ chain("B", "?") ++ "1",
    )
    |> StandaloneProgram.statics_and_elab
    |> fst
    |> Id.Map.data
    |> List.find_map(~f=info =>
         switch (info) {
         | Info.InfoExp({ user_term: { term: Atom(_), _ }, ctx, _ }) =>
           Some(ctx)
         /* Only the program's body has every type in scope. */
         | _ => None
         }
       );
  let last = name =>
    IdTagged.FreshGrammar.Typ.typ_param_ap(
      Var(TyVar.of_written(name ++ Int.to_string(depth - 1))) |> Typ.fresh,
      Atom(Int) |> Typ.fresh,
    );
  (Option.value_exn(ctx), last("A"), last("B"));
};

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
    /* No argument matters, so there is nothing to tell the two apart. */
    accepted(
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
      ~speed=`Slow,
      "arguments that grow tenfold",
      two_lists(
        "N((a, a, a, a, a, a, a, a, a, a))",
        "O((a, a, a, a, a, a, a, a, a, Int))",
        "Int",
      ),
    ),
    rejected(
      ~speed=`Slow,
      "recursive calls that branch",
      two_lists("(N([a]), N((a, Int)))", "(O([a]), O((a, Bool)))", "Int"),
    ),
    rejected(
      "a perfect tree and one with a constructor more",
      "type P(a) = + Leaf(a) + Node(P((a, a))) in type Q(a) = + Leaf(a) + Node(Q((a, a))) + Extra in let x : P(Int) = Leaf(1) in let f : Q(Int) -> Int = fun _ -> 1 in f(x)",
    ),
    /* 2254/F214. The nodes built, not the time: each pair of families in the
       chains is told apart once, by the normal forms of their heads, however
       many times the comparison comes to it. */
    test_case(
      "two chains of families, their heads compared once a pair",
      `Quick,
      () => {
        let (ctx, a, b) = two_chains(~depth=7);
        let before = IdTagged.built^;
        check(bool, "they meet", true, Typ.is_consistent(ctx, a, b));
        let built = IdTagged.built^ - before;
        /* 4065 when this was written. */
        check(
          bool,
          Printf.sprintf("%d nodes built", built),
          true,
          built < 6000,
        );
      },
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
            ~size=Fn.id,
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
