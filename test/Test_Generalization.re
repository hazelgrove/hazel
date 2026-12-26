open Alcotest;
open Test_Statics_Prelude;

module Written = Test_ImplicitQuantificationLaws;

let check_program = (~poly, src, expected) => {
  let (map, elaborated) = Test_Inference.checked(AtOnce.exp(src));
  check(list(string), src, [], messages(map));
  check(
    Test_Evaluator_Prelude.testable_exp(~ignore_constructor_types=true, ()),
    src,
    Written.result(snd(Test_Inference.checked(AtOnce.exp(expected)))),
    Written.result(elaborated),
  );
  check(bool, src, poly, Written.inserts(elaborated));
};

let functions = [
  (true, "let f(x) = if true then x else f(x) in f(2)", "2"),
  (true, "let id = fun x -> x in (id(1),id(true))", "(1,true)"),
  (true, "let id(x) = x in (id(1),id(true))", "(1,true)"),
  (true, "let id(x) = x in id@<Int>(2)", "2"),
  (true, "let f(x) = (x,x) in f(1)", "(1,1)"),
  (true, "let f(x) = fun y -> x in f(1)(true)", "1"),
  (true, "let f(x) = let y = x in y in f(1)", "1"),
  (false, "let f(x) = x + 1 in if true then 0 else f(false)", "0"),
  (false, "let f(x) = (x + 1, x && true) in 0", "0"),
  (false, "let f(x) = x(x) in 0", "0"),
  (false, "let f(x) = x.a in f((a=2,b=3))", "2"),
  (false, "let f(x : ?) = x in (f(1),f(true))", "(1,true)"),
];

let tests = (
  "Generalization",
  List.map(functions, ~f=((poly, src, expected)) =>
    test_case(src, `Quick, () => check_program(~poly, src, expected))
  ),
);
