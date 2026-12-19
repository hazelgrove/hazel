let nested = (levels, leaf) => {
  let names = List.init(levels, ~f=i => Int.to_string(i + 1));
  let defs =
    List.map(names, ~f=i =>
      Printf.sprintf("type R%s(a) = + Z%s + S%s(a, R%s(a)) in ", i, i, i, i)
    )
    |> String.concat;
  let ty =
    List.fold_right(names, ~init=leaf, ~f=(i, t) =>
      "R" ++ i ++ "(" ++ t ++ ")"
    );
  defs ++ "let x : " ++ ty ++ " = Z1 in x == x";
};

/* None means CompareFun in statics and an indeterminate equality at runtime. */
let cases = {
  let l = "type L(a) = + Nil + Cons(a, L(a)) in ";
  let c = "type C = abs a -> abs b -> + Nil + Cons(a, b, C(a)(b)) in ";
  [
    ("empty list", l ++ "let x : L(Int) = Nil in x == x", Some(true)),
    ("equal lists", l ++ "Cons(1, Nil) == Cons(1, Nil)", Some(true)),
    ("different lists", l ++ "Cons(1, Nil) == Cons(2, Nil)", Some(false)),
    ("12 nested families", nested(12, "Int"), Some(true)),
    ("12 nested families with a function", nested(12, "Int -> Int"), None),
    (
      "a function under two applications of the same family",
      l ++ "let x : L(L(Int -> Int)) = Nil in x == x",
      None,
    ),
    (
      "a recursive call swaps a function into the payload",
      "type R(a, b) = + Z + S(a, R(b, a)) in let x : R(Int, Int -> Int) = Z in x == x",
      None,
    ),
    (
      "list of functions",
      l ++ "let x : L(Int -> Int) = Cons(fun n -> n, Nil) in x == x",
      None,
    ),
    (
      "recursive argument gains a function",
      "type R(a) = + Leaf(a) + Node(R(a -> a)) in let x : R(Int) = Leaf(1) in x == x",
      None,
    ),
    (
      "recursive argument grows",
      "type G(a) = + Leaf(a) + Node(G([a])) in let x : G(Int) = Leaf(1) in x == x",
      Some(true),
    ),
    (
      "curried family",
      c ++ "let x : C(Int)(Bool) = Nil in x == x",
      Some(true),
    ),
    (
      "curried function argument",
      c ++ "let x : C(Int)(Int -> Int) = Nil in x == x",
      None,
    ),
    (
      "phantom function argument",
      "type RP(a) = + A + B(RP(a)) in let x : RP(Int -> Int) = A in x == x",
      Some(true),
    ),
    /* A family partially applied with a deferred slot, `L2(Int, _)`, is
       applied later; the function check sees through the deferral. */
    (
      "deferred slot of a family",
      "type L2(a, b) = + Nil + Cons(a, b, L2(a, b)) in type LI = L2(Int, _) in let x : LI(Bool) = Nil in x == x",
      Some(true),
    ),
    (
      "deferred slot filled with a function",
      "type L2(a, b) = + Nil + Cons(a, b, L2(a, b)) in type LI = L2(Int, _) in let x : LI(Int -> Int) = Nil in x == x",
      None,
    ),
    (
      "function supplied beside a deferred slot",
      "type L2(a, b) = + Nil + Cons(a, b, L2(a, b)) in type LF = L2(Int -> Int, _) in let x : LF(Bool) = Nil in x == x",
      None,
    ),
    (
      "deferred slot of a family applied inline",
      "type L2(a, b) = + Nil + Cons(a, b, L2(a, b)) in let x : L2(_, Bool)(Int) = Cons(1, true, Nil) in x == x",
      Some(true),
    ),
  ];
};
