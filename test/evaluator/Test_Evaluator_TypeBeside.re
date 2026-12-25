/* A constructor of a parameterized type takes its type arguments from what
   stands beside it, where nothing else says them: `x == S((1, true))` where
   x : O((a=Int, b=Bool)). So a program gives the same with a type that has a
   parameter as with one that has none, which says of what type S's argument is
   where it is defined.

   Each program is run with both. In it, `$` is the type, and x is S((1, true))
   of it. */
open Alcotest;
open Language;
open Test_Statics_Prelude;

let with_parameter = "type O(t) = + N + S(t) in type P(t) = + M + R(t) in ";
let without = "type O = + N + S((a=Int, b=Bool)) in type P = + M + R(O) in ";

let written = (~parameter: bool, src: string): string => {
  let program = "let x : $ = S((1, true)) in " ++ src;
  let replace = (pattern, with_, s) =>
    String.substr_replace_all(s, ~pattern, ~with_);
  let ty = "O((a=Int, b=Bool))";
  parameter
    ? with_parameter
      ++ (program |> replace("P($)", "P(" ++ ty ++ ")") |> replace("$", ty))
    : without ++ (program |> replace("P($)", "P") |> replace("$", "O"));
};

let shown = (d: Exp.t): string =>
  Haz3lcore.(
    Printer.of_segment(
      ExpToSegment.exp_to_segment(
        ~settings={
          ...ExpToSegment.Settings.of_core(~inline=true, CoreSettings.on),
          show_ascriptions: true,
        },
        d,
      ),
    )
  );

/* How many marks a program has, and what it gives */
let outcome = (src: string): (int, string) => {
  let (map, elab) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      parse_exp(src),
    );
  let result = fst(Evaluator.evaluate(~env=Builtins.env_init, elab));
  (List.length(errors(map)), shown(result));
};

let gives = (~marks=0, name, programs) =>
  test_case(name, `Quick, () =>
    List.iter(
      programs,
      ~f=((src, result)) => {
        let outcome_of = parameter => outcome(written(~parameter, src));
        let expected = (marks, result);
        let both = pair(int, string);
        check(
          both,
          src ++ ", without a parameter",
          expected,
          outcome_of(false),
        );
        check(both, src ++ ", with one", expected, outcome_of(true));
      },
    )
  );

let labeled = "S(a=1, b=true)";
let two = "[S(a=1, b=true), S(a=1, b=true)]";

let tests = (
  "Evaluator.TypeBeside",
  [
    gives(
      "The sides of ==",
      [
        ("x == S((1, true))", "true"),
        ("S((1, true)) == x", "true"),
        ("x != S((1, true))", "false"),
        ("x == S((2, true))", "false"),
        ("x == S((b=true, a=1))", "true"),
        ("x == N", "false"),
        ("[x] == [S((1, true))]", "true"),
        ("[S((1, true))] == [x]", "true"),
        ("(x, 1) == (S((1, true)), 1)", "true"),
        ("(x, S((1, true))) == (S((1, true)), x)", "true"),
        ("[[S((1, true))], [x, N]] == [[x], [S((1, true)), N]]", "true"),
        ("x == S((1, x == S((1, true))))", "true"),
      ],
    ),
    gives(
      "The elements of a list",
      [
        ("[x, S((1, true))]", two),
        ("[S((1, true)), x]", two),
        ("[S((1, true)), N, x]", "[S(a=1, b=true), N, S(a=1, b=true)]"),
        ("let l : [?] = [x, S((1, true))] in l", two),
        ("case [x, S((1, true))] | [_, S(r)] => r.a | _ => 0 end", "1"),
      ],
    ),
    gives(
      "The branches of if and case",
      [
        ("if false then x else S((1, true))", labeled),
        ("if true then S((1, true)) else x", labeled),
        ("case 1 | 0 => x | _ => S((1, true)) end", labeled),
        ("case 0 | 0 => S((1, true)) | _ => x end", labeled),
        ("if false then N else if false then x else S((1, true))", labeled),
        ("x == (if true then S((1, true)) else N)", "true"),
        ("x == (case 1 | 1 => S((1, true)) | _ => N end)", "true"),
      ],
    ),
    gives(
      ":: and @",
      [
        ("S((1, true)) :: [x]", two),
        ("x :: [S((1, true))]", two),
        ("let l : [?] = x :: S((1, true)) :: [] in l", two),
        ("let l : [?] = S((1, true)) :: x :: [] in l", two),
        ("[S((1, true))] :: [[x]]", "[[S(a=1, b=true)], [S(a=1, b=true)]]"),
        ("[x] @ [S((1, true))]", two),
        ("[S((1, true))] @ [x]", two),
        ("S((1, true)) :: ([] @ [x])", two),
        (
          "S((1, true)) :: S((1, true)) :: x :: []",
          "[S(a=1, b=true), S(a=1, b=true), S(a=1, b=true)]",
        ),
        (
          "[S((1, true)) :: S((1, true)) :: x :: [], [S((1, true))]]",
          "[[S(a=1, b=true), S(a=1, b=true), S(a=1, b=true)], [S(a=1, b=true)]]",
        ),
      ],
    ),
    gives(
      "What stands farther out, of another type, does not hide what is beside",
      [
        (
          "let l : [?] = [[x, S((1, true))], [1]] in l",
          "[" ++ two ++ ", [1]]",
        ),
        (
          "let l : [?] = [[x, S((1, true))], [1], [N]] in l",
          "[" ++ two ++ ", [1], [N]]",
        ),
        (
          "let l : [?] = [1, (if false then x else S((1, true)))] in l",
          "[1, " ++ labeled ++ "]",
        ),
        (
          "let l : [?] = [(x, 1), (S((1, true)), \"a\")] in l",
          "[(" ++ labeled ++ ", 1), (" ++ labeled ++ ", \"a\")]",
        ),
        (
          "let l : [?] = [(x, 1), (S((1, true)), \"a\"), (S((1, true)), true)] in l",
          "[("
          ++ labeled
          ++ ", 1), ("
          ++ labeled
          ++ ", \"a\"), ("
          ++ labeled
          ++ ", true)]",
        ),
        (
          "let l : [?] = [([x, S((1, true))], 1), (N, 1, 2)] in l",
          "[(" ++ two ++ ", 1), (N, 1, 2)]",
        ),
        (
          "let u : ? = N in [u :: [x, S((1, true))], [N]]",
          "[[N, S(a=1, b=true), S(a=1, b=true)], [N]]",
        ),
        (
          "let l : [?] = x :: S((1, true)) :: [1] in case l | _ :: y :: _ => y | _ => N end",
          labeled,
        ),
        (
          "let l : [?] = [[S((1, true)) :: x :: []], [[1]]] in l",
          "[[" ++ two ++ "], [[1]]]",
        ),
        (
          "let l : [?] = [[[x, S((1, true))], [1]], [[x, S((1, true))], [1]]] in l",
          "[[" ++ two ++ ", [1]], [" ++ two ++ ", [1]]]",
        ),
      ],
    ),
    gives(
      ~marks=1,
      "Nor where the branches farther out are marked",
      [
        (
          "let l : [?] = [1, (if true then (if false then x else S((1, true))) else 2)] in l",
          "[1, " ++ labeled ++ ":Int]",
        ),
      ],
    ),
    gives(
      "In a tuple whose label is left out",
      [
        (
          "let w : (c=$) = (c=x) in let l : [(c=?)] = [w, S((1, true))] in l",
          "^^table([(c=" ++ labeled ++ "), (c=" ++ labeled ++ ")])",
        ),
        (
          "let w : (c=$) = (c=x) in let y : (c=?) = if false then w else S((1, true)) in y",
          "(c=" ++ labeled ++ ")",
        ),
      ],
    ),
    gives(
      "Arguments of functions and of partial applications",
      [
        (
          "let f : ($, $) -> Bool = fun (y, z) -> y == z in "
          ++ "f(S((1, true)), S((1, true)))",
          "true",
        ),
        (
          "let f : ($, $) -> Bool = fun (y, z) -> y == z in "
          ++ "f(_, S((1, true)))(x)",
          "true",
        ),
        (
          "let f : ($, $) -> Bool = fun (y, z) -> y == z in "
          ++ "f(x, _)(S((1, true)))",
          "true",
        ),
        ("S((1, true)) |> (fun (y : $) -> y == S((1, true)))", "true"),
      ],
    ),
    gives(
      "In a function that is told its argument's type",
      [
        (
          "let f : $ -> Bool = fun y -> y == x in "
          ++ "case f :: [fun z -> z == S((1, true))] | _ :: g :: _ => g(x) | _ => false end",
          "true",
        ),
      ],
    ),
    gives(
      ~marks=1,
      "An error in such a function",
      [
        (
          "let f : $ -> Bool = fun _ -> true in let _ = f :: [fun z -> z == S(\"hi\")] in 0",
          "0",
        ),
      ],
    ),
    /* With a type W that has a parameter too, and one that has none */
    test_case("In a constructor's argument that is told its type", `Quick, () =>
      List.iter(
        [
          (
            "$ -> Bool",
            "let h : & = K(fun y -> y == x) in "
            ++ "case [h, K(fun z -> z == S((1, true)))] | [_, K(g)] => g(x) | _ => false end",
            "true",
          ),
          /* 1 and 2 are Ints where nothing is expected of them. */
          (
            "[(Float, ?)]",
            "let r = 2.5 in let y : & = K([]) in "
            ++ "case [y, K([(1, x), (r, x), (2, S((1, true)))])] | [_, K([_, _, (_, s)])] => s | _ => N end",
            labeled,
          ),
        ],
        ~f=((argument, src, result)) =>
        List.iter(
          [true, false],
          ~f=parameter => {
            let (def, ty) =
              parameter
                ? ("type W(t) = + K(t) in ", "W(" ++ argument ++ ")")
                : ("type W = + K(" ++ argument ++ ") in ", "W");
            let ty_of_x = parameter ? "O((a=Int, b=Bool))" : "O";
            let src =
              written(~parameter, src)
              |> String.substr_replace_first(
                   ~pattern="let x",
                   ~with_=def ++ "let x",
                 )
              |> String.substr_replace_all(~pattern="&", ~with_=ty)
              |> String.substr_replace_all(~pattern="$", ~with_=ty_of_x);
            check(pair(int, string), src, (0, result), outcome(src));
          },
        )
      )
    ),
    gives(
      "Patterns",
      [
        ("case x | S((p, _)) => p | N => 0 end", "1"),
        ("case x | S((b=q, a=p)) => p | N => 0 end", "1"),
        ("case S((1, true)) | y : $ => y end", labeled),
        ("case (S((1, true)), 2) | (y : $, _) => y end", labeled),
        (
          "case [S((2, true)), S((1, true))] | [S((_, _)), (y : $)] => y | _ => N end",
          labeled,
        ),
        (
          "case [S((2, true)), S((1, true))] | S((_, _)) :: (l : [$]) => l | _ => [] end",
          "[S(a=1, b=true)]",
        ),
      ],
    ),
    gives(
      ~marks=1,
      "The definition of a let whose pattern may not match",
      [
        (
          "let S((_, _)) :: (l : [$]) = [S((2, true)), S((1, true))] in l",
          "[S(a=1, b=true)]",
        ),
      ],
    ),
    gives(
      "A constructor in a constructor",
      [
        ("let y : P($) = R(S((1, true))) in y == R(S((1, true)))", "true"),
        (
          "let y : P($) = R(x) in [y, R(S((1, true)))]",
          "[R(S(a=1, b=true)), R(S(a=1, b=true))]",
        ),
      ],
    ),
    gives(
      "A function that gives one, and the constructor itself",
      [
        (
          "let f : Int -> $ = fun _ -> x in "
          ++ "(if false then f else fun k -> S((k, true)))(1)",
          labeled,
        ),
        (
          "let f : (a=Int, b=Bool) -> $ = fun _ -> x in "
          ++ "(if false then f else S)((1, true))",
          labeled,
        ),
        (
          "let f : (a=Int, b=Bool) -> $ = fun _ -> x in "
          ++ "(if false then f else S(_, _))((1, true))",
          labeled,
        ),
        (
          "let f : poly a -> a -> $ = typfun a -> fun _ -> x in "
          ++ "(if false then f else typfun b -> fun _ -> S((1, true)))@<Int>(0)",
          labeled,
        ),
      ],
    ),
    gives(
      "At the end of a let, a type and a sequence",
      [
        ("x == (let y = 1 in S((y, true)))", "true"),
        ("x == (type Q = Int in let y : Q = 1 in S((y, true)))", "true"),
        ("x == (test true end; S((1, true)))", "true"),
      ],
    ),
    gives(
      ~marks=1,
      "An argument that does not fit is marked",
      [("[x, S(3)] == []", "false")],
    ),
    /* What stands beside says nothing to anything but such a constructor: 1 is
       an Int here with both, and no Float. */
    /* A mark on a list is on both its ids. */
    gives(
      ~marks=2,
      "An error stays where it is",
      [
        ("let f : (Int, Bool) -> $ = fun _ -> x in let _ = [f, S] in 0", "0"),
        ("let r = 2.5 in let _ = [(x, r), (S((1, true)), 1)] in 0", "0"),
        (
          "let r : (c=Int, d=Int) = (1, 2) in let _ = [(x, r), (S((1, true)), (1, 2))] in 0",
          "0",
        ),
      ],
    ),
    /* Outside of the if, S is of a type without a parameter. */
    test_case(
      "A constructor of a type declared inside, with a name used outside",
      `Quick,
      () =>
      check(
        pair(int, string),
        "S is of the inner type",
        (0, two),
        outcome(
          "type Z = + S(Int) in if true then "
          ++ "(type O(t) = + N + S(t) in let x : O((a=Int, b=Bool)) = S((1, true)) in "
          ++ "[x, S((1, true))]) else []",
        ),
      )
    ),
    gives(
      ~marks=2,
      "A function beside a value is an error of the list",
      [
        ("let _ = [x, S] in 0", "0"),
        ("let _ = [x, S(_, _)] in 0", "0"),
        ("let f : Int -> $ = fun _ -> x in let _ = [f, N] in 0", "0"),
        (
          "let f : Int -> $ = fun _ -> x in let _ = [f, S((1, true))] in 0",
          "0",
        ),
        (
          "let f : (Int, Bool) -> Int -> $ = fun _ -> fun _ -> x in let _ = [f, S] in 0",
          "0",
        ),
      ],
    ),
    test_case("An entry is not beside one with another label", `Quick, () =>
      check(
        pair(int, string),
        "the mark of ==",
        (1, "(a=S(1), b=S(true)) == (a=S(1), c=S(1))"),
        outcome(
          "type O(t) = + N + S(t) in let x : O(Int) = S(1) in "
          ++ "let y : O(Bool) = S(true) in (a=x, b=y) == (a=S(1), c=S(1))",
        ),
      )
    ),
    test_case("A constructor of a name that another type has too", `Quick, () =>
      List.iter(
        [
          (
            "type O(t) = + N + S(t) in type A = + S(Int) in "
            ++ "let x : O((a=Int, b=Bool)) = S((1, true)) in "
            ++ "let y : O(?) = if false then x else S((1, true)) in y",
            labeled,
          ),
          (
            "module M = { type O(t) = + N + S(t) } in type A = + S(Int) in "
            ++ "let x : M.O((a=Int, b=Bool)) = S((1, true)) in "
            ++ "x == (type T = M.O in S((1, true)))",
            "true",
          ),
        ],
        ~f=((src, result)) =>
        check(pair(int, string), src, (0, result), outcome(src))
      )
    ),
    /* Another type with a constructor of that name */
    test_case("A constructor of another type takes nothing", `Quick, () =>
      check(
        pair(int, string),
        "S is of the inner type",
        (1, "S(1) == S(1)"),
        outcome(
          "type O(t) = + N + S(t) in let x : O(Int) = S(1) in "
          ++ "type O(t) = + S(t) in x == S(1)",
        ),
      )
    ),
    /* The type of an argument is not looked at, so where only that says it, the
       program waits. */
    test_case("Where no type is written, == waits", `Quick, () =>
      List.iter(
        [
          "S((1, true)) == S((a=1, b=true))",
          "let z = S((1, true)) in x == z",
        ],
        ~f=src => {
          let waits = ((marks, result)) =>
            marks == 0 && String.is_substring(result, ~substring="==");
          check(
            bool,
            src,
            true,
            waits(outcome(written(~parameter=true, src))),
          );
        },
      )
    ),
  ],
);
