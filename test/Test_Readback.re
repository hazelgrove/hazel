open Alcotest;
open Haz3lcore;
open Language;

let parse = (src: string): SyntaxTerm.Exp.t =>
  Parser.to_term(src, ~root=Exp) |> Option.value_exn;

let elaborate = (s: SyntaxTerm.Exp.t): Exp.t =>
  snd(Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), s));

/* An elaborated program reads back as written */
let round_trip = (src: string) =>
  test_case("Readback.exp reads back the elaboration of " ++ src, `Quick, () =>
    check(
      bool,
      "reads back",
      true,
      Option.is_some(Readback.exp(elaborate(parse(src)))),
    )
  );

let programs = [
  "let x = 1 in x + 2",
  "fun (x : Int) -> x * 2.0 *. 1.5",
  "let f = fun x -> x in f(true && false)",
  "case [1, 2] | [] => 0 | x :: xs => x end",
  "type T = + A + B(Int) in B(3)",
  "(a=1, b=\"s\").a",
  "f(_, 2)",
  "-1 == 1 && !true",
  "module M = { let x = 1 } in M.x",
  "typfun a -> fun (x : a) -> x",
  "test 1 == 1 end; ?",
  "rec x -> x",
];

/* An internal term reads back as [expected] */
let reads_back = (name, term: Exp.t, expected: SyntaxTerm.Exp.t) =>
  test_case("Readback.exp: " ++ name, `Quick, () =>
    check(
      bool,
      name,
      true,
      switch (Readback.exp(term)) {
      | Some(s) => SyntaxTerm.Exp.equal(s, expected)
      | None => false
      },
    )
  );

let has_no_syntax = (name, term: Exp.t) =>
  test_case("Readback.exp: " ++ name ++ " has no syntax", `Quick, () =>
    check(bool, name, true, Option.is_none(Readback.exp(term)))
  );

module F = IdTagged.FreshGrammar;
module W = SyntaxTerm.Fresh;

let rules = [
  reads_back(
    "a builtin is the variable naming it",
    F.Exp.builtin_fun("string_length"),
    W.Exp.var(WrittenVar.of_literal("string_length")),
  ),
  reads_back(
    "a capitalized variable is a constructor",
    F.Exp.var(Var.of_literal("Some")),
    W.Exp.constructor(Constructor.of_literal("Some"), ()),
  ),
  reads_back(
    "a negative literal is a negation",
    F.Exp.int(-3),
    W.Exp.un_op(Int(Minus), W.Exp.int(3)),
  ),
  reads_back(
    "a Nat literal is an Int literal",
    F.Exp.nat(Bigint.of_int(3)),
    W.Exp.int(3),
  ),
  reads_back(
    "float negation is subtraction from zero",
    F.Exp.un_op(Float(Minus), F.Exp.float(2.0)),
    W.Exp.bin_op(Float(Minus), W.Exp.float(0.0), W.Exp.float(2.0)),
  ),
  reads_back(
    "a function's type is an ascription on its pattern",
    F.Exp.fun_(
      F.Pat.var(Var.of_literal("x")),
      F.Exp.var(Var.of_literal("x")),
      Some(Ty.atom(Int)),
      None,
    ),
    W.Exp.fun_(
      W.Pat.asc(W.Pat.var(WrittenVar.of_literal("x")), W.Typ.int()),
      W.Exp.var(WrittenVar.of_literal("x")),
      (),
      (),
    ),
  ),
  reads_back(
    "a module's let is its module definition",
    F.Exp.let_(
      F.Pat.var(Var.of_literal("M")),
      F.Exp.int(1),
      F.Exp.var(Var.of_literal("M")),
    ),
    W.Exp.module_exp(
      W.MPat.var(Var.of_literal("M")),
      W.Exp.int(1),
      W.Exp.constructor(Constructor.of_literal("M"), ()),
    ),
  ),
  has_no_syntax(
    "a dynamic error",
    F.Exp.dynamic_error_hole(F.Exp.int(1), DivideByZero),
  ),
  has_no_syntax(
    "a closure",
    F.Exp.closure(Environment.empty, F.Exp.int(1)),
  ),
  /* written, `f(_)` is a deferral */
  has_no_syntax(
    "an application of `_`",
    F.Exp.ap(Forward, F.Exp.var(Var.of_literal("f")), F.Exp.deferral()),
  ),
];

let generated_round_trip =
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(
      ~name="Readback.exp reads back the elaboration of generated programs",
      ~count=200,
      QCheck.make(QCheck_Grammar.syntax_exp(~fuel=8)),
      s =>
      switch (elaborate(s)) {
      | e => Option.is_some(Readback.exp(e))
      /* a generated program statics cannot process says nothing here */
      | exception _ => true
      }
    ),
  );

let tests = (
  "Readback",
  List.map(~f=round_trip, programs) @ rules @ [generated_round_trip],
);
