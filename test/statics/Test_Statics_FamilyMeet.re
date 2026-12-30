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

let stopped = (name, program) =>
  test_case(name, `Quick, () =>
    check(
      bool,
      "the comparison is stopped, and says so",
      true,
      List.exists(
        errors(program),
        ~f=String.is_substring(~substring="Hazel stopped comparing them"),
      ),
    )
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

/* Two chains of families. Each holds two copies of the preceding
   one, so comparing them by unfolding can take exponential work. */
let two_chains = (~depth: int, left, right): (Ctx.t, Typ.t, Typ.t) => {
  let chain = (letter, family) => {
    let name = i => letter ++ Int.to_string(i);
    List.init(
      depth,
      ~f=i => {
        let entry = (leaf, arg) =>
          if (i == 0) {
            leaf;
          } else {
            let prev = name(i - 1) ++ "(" ++ arg ++ ")";
            prev ++ ", " ++ prev;
          };
        "type " ++ name(i) ++ "(a) = " ++ family(name(i), entry) ++ " in ";
      },
    )
    |> String.concat;
  };
  let last = name => name ++ Int.to_string(depth - 1) ++ "(Int)";
  Test_Statics_TypeEquality.pair_of(
    chain("A", left)
    ++ chain("B", right)
    ++ "let x : ("
    ++ last("A")
    ++ ", "
    ++ last("B")
    ++ ") = ? in 1",
  );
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
    /* At arbitrary a the two definitions meet again after two steps. */
    /* Two definitions whose parameter grows, equal at every argument. */
    stopped(
      "one family, its recursive call written out once in the other",
      two_lists(
        "N((a, a))",
        "+ Nil + Cons((a, a), O(((a, a), (a, a))))",
        "Int",
      ),
    ),
    rejected(
      "a step written out with the wrong second argument",
      two_lists(
        "N((a, a))",
        "+ Nil + Cons((a, a), O(((a, a), (a, Int))))",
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
        let family = (leaf, name, entry) =>
          "+ Nil + Cons(" ++ entry(leaf, "a") ++ ", " ++ name ++ "(a))";
        let (ctx, a, b) = two_chains(~depth=7, family("Int"), family("?"));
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
      "definitions in a chain, each unrolled an extra step",
      `Quick,
      () => {
        let layer = (entry, next) =>
          "+ Z + C(" ++ entry ++ ") + D(" ++ next ++ ")";
        let one = (name, entry) => layer(entry("a", "a"), name ++ "([a])");
        let twice = (leaf, name, entry) =>
          layer(
            entry("a", "a"),
            layer(entry(leaf, "[a]"), name ++ "([[a]])"),
          );
        let compare = (~depth, leaf, expected: Compare.answer) => {
          let (ctx, a, b) = two_chains(~depth, one, twice(leaf));
          let before = TypWalk.work^;
          let answer = Typ.compare(ctx, a, b);
          let work = TypWalk.work^ - before;
          check(bool, leaf, true, Poly.equal(answer, expected));
          check(
            bool,
            Printf.sprintf("%d steps", work),
            true,
            work < 100_000,
          );
        };
        /* As the parameter grows, equal ones are not told, nor is what they
           differ in where it is further away than the limit. */
        compare(~depth=13, "[a]", Stopped);
        compare(~depth=13, "a", Stopped);
        compare(~depth=2, "a", No);
      },
    ),
    test_case(
      "one unrolling says less about a payload",
      `Quick,
      () => {
        let compare = (~stopped=false, src) => {
          let (ctx, a, b) = Test_Statics_TypeEquality.pair_of(src);
          let consistent: Compare.answer = stopped ? Stopped : Yes;
          let is = (a, b) => Poly.equal(Typ.compare(ctx, a, b), consistent);
          check(bool, "meet", true, is(a, b));
          check(bool, "swapped", true, is(b, a));
          check(bool, "more", !stopped, Typ.is_more_precise(ctx, a, b));
          check(bool, "less", false, Typ.is_more_precise(ctx, b, a));
        };
        compare(
          ~stopped=true,
          "type F(a) = + Z + C(a) + D(F([a])) in type G(a) = + Z + C(a) + D(+ Z + C(?) + D(G([[a]]))) in let x : (F(Int), G(Int)) = ? in 0",
        );
        compare(
          ~stopped=true,
          "type F(a) = (x=(a, F([a])..x), b=a) in type G(a) = (y=(a, (?, G([[a]])..y)), u=Bool) in let x : (F(Int)..x, G(Int)..y) = ? in 0",
        );
      },
    ),
    rejected(
      "a hole in one step does not hide a different argument two steps later",
      two_lists("N([a])", "+ Nil + Cons(?, O([a]))", "Int"),
    ),
    test_case(
      "a binder inside a repeated argument can change its name",
      `Quick,
      () => {
        let (ctx, left, right) =
          Test_Statics_TypeEquality.pair_of(
            "type A = (A, ?) in type B(a) = (B(B(Int)), a) in let x : (A, B(Int)) = ? in 0",
          );
        let forms = t => [t, Typ.normalize(ctx, t)];
        List.iter(forms(left), ~f=a =>
          List.iter(
            forms(right),
            ~f=b => {
              check(bool, "meet", true, Typ.is_consistent(ctx, a, b));
              check(bool, "swapped", true, Typ.is_consistent(ctx, b, a));
              check(
                bool,
                "B refines A",
                true,
                Typ.is_more_precise(ctx, b, a),
              );
              check(
                bool,
                "a hole in A",
                false,
                Typ.equal_up_to_aliases(ctx, a, b),
              );
            },
          )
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
