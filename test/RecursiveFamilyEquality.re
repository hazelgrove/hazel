/* None means CompareFun in statics and an indeterminate equality at runtime. */
let cases = {
  let l = "type L(a) = + Nil + Cons(a, L(a)) in ";
  let c = "type C = abs a -> abs b -> + Nil + Cons(a, b, C(a)(b)) in ";
  [
    ("empty list", l ++ "let x : L(Int) = Nil in x == x", Some(true)),
    ("equal lists", l ++ "Cons(1, Nil) == Cons(1, Nil)", Some(true)),
    ("different lists", l ++ "Cons(1, Nil) == Cons(2, Nil)", Some(false)),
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
  ];
};
