open Haz3lcore;
open Alcotest;
open OutlineHarness;
let expect = (~root=Sort.Exp, s, want) => {
  let program = seg(~root, s);
  let rows = Outline.build(~root, Outline.create(), program);
  check(string, s, want, show(rows));
  check_jumps(program, EntryPath.update(EntryPath.empty, rows), rows);
};

let recovered_rule = () => {
  let program =
    Test_Editing.perform(
      Test_Editing.parse_with_caret("case 0 | _ => 0 end¦"),
      [
        Destruct(Local(Left, ByToken)),
        Move(Start),
        Destruct(Local(Right, ByToken)),
      ],
    )
    |> MakeTerm.semantic_source;
  let rows = Outline.build(Outline.create(), program);
  check(string, "one result", "result", show(rows));
  check_jumps(program, EntryPath.update(EntryPath.empty, rows), rows);
};
let tests = (
  "Outline",
  [
    test_case("signature members belong to the type", `Quick, () =>
      expect(
        "type S = { let a : Int; type T = Int } in module M : S = { let a = 1; type T = Int } in module N = M in 0",
        "S, M [a, T], N, result",
      )
    ),
    test_case(
      "bare rule after removing case and end",
      `Quick,
      recovered_rule,
    ),
    test_case("bindings without their parameters or labels", `Quick, () =>
      expect(
        "let Some(x) = Some(1) in let (label = a, b) = (label = 2, 3) in let _ = x in b",
        "x, (a, b), _, result",
      )
    ),
    test_case("functions have their local definitions", `Quick, () =>
      expect(
        "let f = fun x -> let y = x in y in let g(x) = let z = x in z in g(f(1))",
        "f [y], g [z], result",
      )
    ),
    test_case("directives and named tests", `Quick, () =>
      expect(
        "use Nat in 0; hint \"equal\" test 1 == 1 end; 2",
        "use Nat, statement, equal, result",
      )
    ),
    test_case("missing projection label", `Quick, () =>
      expect("x.test true end", "result [true]")
    ),
    test_case("ascription and nested bodies", `Quick, () =>
      expect(
        "module M : { let x : Int } = { let x = 1; module N = {let a=0}; test true end } in M.x",
        "M [x, N [a], true], result",
      )
    ),
    test_case("local binding in a member", `Quick, () =>
      expect(~root=Mod, "let x = let a = 1 in a; let y = x", "x [a], y")
    ),
    test_case("function and value", `Quick, () =>
      expect("let f(x) = x in let y = f(1) in y", "f, y, result")
    ),
    test_case("missing in", `Quick, () =>
      expect("let x = 1\nlet y = 2 in y", "x, y, result")
    ),
    test_case("unfinished brace", `Quick, () =>
      expect("module M = {\n  let x = 1\n  let y = 2", "M [x, y]")
    ),
    test_case("test as operand", `Quick, () =>
      expect("test true end + 1; 2", "statement [true], result")
    ),
  ],
);
