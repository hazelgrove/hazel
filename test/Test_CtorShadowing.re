open Alcotest;
open Haz3lcore;
open Language;

/* A capitalized name parses as a constructor; when a MODULE (a variable
   binding) of that name is bound more recently than a constructor of the
   same name, the module must win at its use sites — the most recent
   binding, whichever kind. Before this rule, `module Text = … in Text.f`
   typed `Text` as the constructor whenever any constructor `Text` was in
   scope (found by modular-editors' corpus against an HTML builtin). */
let error_count = (code: string): int =>
  switch (Parser.to_zipper(~root=Exp, code)) {
  | None => fail("parse failed: " ++ code)
  | Some(z) =>
    let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
    let (info_map, _) =
      Statics.mk(
        CoreSettings.on,
        Builtins.ctx_init(Some(Operators.default_mode)),
        term,
      );
    List.length(Statics.Map.error_ids(info_map));
  };

let tests = (
  "Constructor shadowing",
  [
    test_case("module shadows a same-named constructor", `Quick, () =>
      check(
        int,
        "no static errors",
        0,
        error_count(
          "type T = + Text + Other in\nmodule Text = {\n  let f = fun n -> \"x\"\n} in\nText.f(0) == \"x\"",
        ),
      )
    ),
    test_case("constructor still resolves without a module", `Quick, () =>
      check(
        int,
        "no static errors",
        0,
        error_count(
          "type T = + Text + Other in\nlet t : T = Text in\nt == Text",
        ),
      )
    ),
    test_case("module without a colliding constructor", `Quick, () =>
      check(
        int,
        "no static errors",
        0,
        error_count(
          "module Foo = {\n  let f = fun n -> \"x\"\n} in\nFoo.f(0) == \"x\"",
        ),
      )
    ),
  ],
);

/* The constructors of a recursive sum are brought into scope by its alias
   whether or not the body is parenthesized (#1931). */
let rec_sum_tests = (
  "Recursive sum constructors",
  [
    test_case("constructors of a parenthesized recursive sum", `Quick, () =>
      check(
        int,
        "no static errors",
        0,
        error_count(
          "type L = rec A -> (+ Nil + Cons(Int, A)) in\nlet l : L = Cons(1, Nil) in\nl",
        ),
      )
    ),
    test_case("constructors of an unparenthesized recursive sum", `Quick, () =>
      check(
        int,
        "no static errors",
        0,
        error_count(
          "type L = rec A -> + Nil + Cons(Int, A) in\nlet l : L = Cons(1, Nil) in\nl",
        ),
      )
    ),
    test_case("recursive sum whose body is an alias of a sum", `Quick, () =>
      check(
        int,
        "no static errors",
        0,
        error_count(
          "type S = + Nil + Cons(Int, Int) in\ntype L = rec A -> S in\nlet l : L = Cons(1, 2) in\nl",
        ),
      )
    ),
    test_case(
      "recursive sum whose body is another recursive alias", `Quick, () =>
      check(
        int,
        "no static errors",
        0,
        error_count(
          "type M = rec B -> + Nil + Cons(Int, B) in\ntype L = rec A -> M in\nlet l : L = Cons(1, Nil) in\nl",
        ),
      )
    ),
  ],
);
