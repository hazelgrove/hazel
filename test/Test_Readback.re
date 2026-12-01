open Alcotest;
open Haz3lcore;
open Language;

let parse = (src: string): Exp.t =>
  Parser.to_term(src, ~root=Exp)
  |> Option.map(~f=Language.SyntaxTerm.Exp.inject)
  |> Option.value_exn;

let inject = Grammar.Inject.convert_exp_t(Fn.id);

/* What MakeTerm builds is written syntax: it reads back, and injecting the
   result gives the same term, ids and all. */
let round_trip = (src: string) =>
  test_case(
    "Readback.exp inverts Inject on " ++ src,
    `Quick,
    () => {
      let e = parse(src);
      check(
        bool,
        "reads back and injects to itself",
        true,
        switch (Readback.exp(e)) {
        | Some(s) => Grammar.equal_exp_t(IdTagged.IdTag.equal, inject(s), e)
        | None => false
        },
      );
    },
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

/* A Unified term reads back as [expected]'s syntax */
let reads_back = (name, term: Exp.t, expected: Exp.t) =>
  test_case("Readback.exp: " ++ name, `Quick, () =>
    check(
      bool,
      name,
      true,
      switch (Readback.exp(term)) {
      | Some(s) => Equality.syntactic.exp(inject(s), expected)
      | None => false
      },
    )
  );

let has_no_syntax = (name, term: Exp.t) =>
  test_case("Readback.exp: " ++ name ++ " has no syntax", `Quick, () =>
    check(bool, name, true, Option.is_none(Readback.exp(term)))
  );

module F = IdTagged.FreshGrammar;

let rules = [
  reads_back(
    "a builtin is the variable naming it",
    F.Exp.builtin_fun("string_length"),
    F.Exp.var(Var.of_literal("string_length")),
  ),
  reads_back(
    "a capitalized variable is a constructor",
    F.Exp.var(Var.of_literal("Some")),
    F.Exp.constructor(Constructor.of_literal("Some"), None),
  ),
  reads_back(
    "a negative literal is a negation",
    F.Exp.int(-3),
    F.Exp.un_op(Int(Minus), F.Exp.int(3)),
  ),
  reads_back(
    "a Nat literal is an Int literal",
    F.Exp.nat(Bigint.of_int(3)),
    F.Exp.int(3),
  ),
  reads_back(
    "float negation is subtraction from zero",
    F.Exp.un_op(Float(Minus), F.Exp.float(2.0)),
    F.Exp.bin_op(Float(Minus), F.Exp.float(0.0), F.Exp.float(2.0)),
  ),
  reads_back(
    "a function's type is an ascription on its pattern",
    F.Exp.fun_(
      F.Pat.var(Var.of_literal("x")),
      F.Exp.var(Var.of_literal("x")),
      Some(F.Typ.int()),
      None,
    ),
    F.Exp.fun_(
      F.Pat.asc(F.Pat.var(Var.of_literal("x")), F.Typ.int()),
      F.Exp.var(Var.of_literal("x")),
      None,
      None,
    ),
  ),
  reads_back(
    "a module's let is its module definition",
    F.Exp.let_(
      F.Pat.var(Var.of_literal("M")),
      F.Exp.int(1),
      F.Exp.var(Var.of_literal("M")),
    ),
    F.Exp.module_exp(
      F.MPat.var(Var.of_literal("M")),
      F.Exp.int(1),
      F.Exp.constructor(Constructor.of_literal("M"), None),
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
];

/* Typ is one type for every stage until it is split into the written and
   the computed type, so a generated written type can hold the unknowns
   statics makes, which read back as holes. */
let unknowns_as_holes =
  MapTerm.Exp.map_term(~f_typ=(continue, t: Typ.t) => {
    let t: Typ.t = continue(t);
    switch (t.term) {
    | Unknown(SynSwitch | Internal) => {
        ...t,
        term: Unknown(Hole(EmptyHole)),
      }
    | _ => t
    };
  });

let generated_round_trip =
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(
      ~name="Readback.exp inverts Inject on generated written terms",
      ~count=200,
      QCheck.make(QCheck_Grammar.syntax_exp(~fuel=8)),
      s => {
        let e = inject(s);
        switch (Readback.exp(e)) {
        | Some(s) =>
          Grammar.equal_exp_t(
            IdTagged.IdTag.equal,
            inject(s),
            unknowns_as_holes(e),
          )
        | None => false
        };
      },
    ),
  );

let tests = (
  "Readback",
  List.map(~f=round_trip, programs) @ rules @ [generated_round_trip],
);
