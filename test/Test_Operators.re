open Alcotest;
open Language;

let with_max = (max, f) => {
  let old = SInt.max_value();
  SInt.set_max_value(max);
  Exn.protect(~f, ~finally=() => SInt.set_max_value(old));
};

/* The same ids under two engines exercise the statics cache as well as
   the expected-type and use-mode paths through literal elaboration. */
let in_range =
  QuickAndSlow.law(
    ~quick=16,
    ~count=400,
    "SInt literals and conversions respect the evaluator range",
    QCheck.pair(
      QCheck.make(
        ~print=Bigint.to_string,
        MenhirParser.AST.gen_integer_boundary,
      ),
      QCheck_Util.arb_exp(~minimal_idents=true, 8),
    ),
    ((n, body)) => {
      module F = IdTagged.FreshGrammar;
      let input =
        F.Exp.let_(
          F.Pat.big_int(n),
          F.Exp.asc(F.Exp.big_int(n), F.Typ.sint()),
          body,
        );
      let ctx = Builtins.ctx_init(Some(SInt));
      let fits = max =>
        with_max(
          max,
          () => {
            let (_, elab) = Statics.mk(CoreSettings.on, ctx, input);
            let visit = i =>
              if (i > max || i < - max - 1) {
                QCheck.Test.fail_reportf(
                  "SInt %d outside [%d,%d]",
                  i,
                  - max - 1,
                  max,
                );
              };
            let f_exp = (continue, e: Exp.t) => {
              switch (e.term) {
              | Atom(SInt(i)) => visit(i)
              /* Only SInt atoms depend on the selected bounds. */
              | _ => ()
              };
              continue(e);
            };
            let f_pat = (continue, p: Pat.t) => {
              switch (p.term) {
              | Atom(SInt(i)) => visit(i)
              /* Only SInt atoms depend on the selected bounds. */
              | _ => ()
              };
              continue(p);
            };
            ignore(Exp.map_term(~f_exp, ~f_pat, elab));
            /* The same number should be representable regardless of
               how we wrote it. Exercise both ends, including min_sint. */
            let conversion = (n, name, arg) => {
              let term = F.Exp.ap(Forward, F.Exp.var(name), arg);
              let (_, expr) = Statics.mk(CoreSettings.on, ctx, term);
              let (value, _) =
                Evaluator.evaluate(~env=Builtins.env_for_evaluator(), expr);
              let top = Bigint.of_int(max);
              let fits = Bigint.(n <= top && n >= zero - top - one);
              switch (value.term) {
              | Atom(SInt(i)) when fits && Bigint.equal(n, Bigint.of_int(i)) =>
                ()
              | Ap(_, { term: BuiltinFun(_), _ }, _) when !fits => ()
              /* All other results disagree with the mathematical bounds. */
              | _ =>
                QCheck.Test.fail_reportf(
                  "%s with max_sint=%d gave %s",
                  Exp.show(term),
                  max,
                  Exp.show(value),
                )
              };
            };
            List.iter(
              [n, Bigint.(zero - n - one)],
              ~f=i => {
                let digits = Bigint.to_string(i);
                conversion(
                  i,
                  "sint_of_float",
                  F.Exp.float(Float.of_string(digits ++ ".75")),
                );
                conversion(i, "sint_of_string", F.Exp.string(digits));
              },
            );
            let hex =
              Printf.sprintf("0x%Lx", Int64.of_string(Bigint.to_string(n)));
            conversion(n, "sint_of_string", F.Exp.string(hex));
            true;
          },
        );
      fits(Int.max_value) && fits(Int.max_value lsr 1);
    },
  );

let limits =
  test_case(
    "Changing evaluator refreshes literals, limits and local arithmetic",
    `Quick,
    () => {
      let narrow = Int.max_value lsr 1;
      let e = IdTagged.FreshGrammar.Exp.int(narrow + 1);
      let ctx = Builtins.ctx_init(Some(SInt));
      let elaborate = () => Statics.mk(CoreSettings.on, ctx, e);
      with_max(
        narrow,
        () => {
          let (m, elab) = elaborate();
          check(
            bool,
            "literal marked",
            true,
            !List.is_empty(Statics.Map.error_ids(m)),
          );
          switch (elab.term) {
          | Invalid(_) => ()
          /* Only an invalid term records the failed elaboration. */
          | _ => fail("out-of-range literal went through")
          };
          let program =
            Test_Evaluator_Prelude.parse_exp(
              "use SInt in (max_sint + 1, min_sint - 1)",
            );
          let (_, expr) = Statics.mk(CoreSettings.on, ctx, program);
          let (value, _) =
            Evaluator.evaluate(~env=Builtins.env_for_evaluator(), expr);
          check(
            Test_Evaluator_Prelude.testable_exp(),
            "local evaluation wraps at worker bounds",
            IdTagged.FreshGrammar.Exp.(
              tuple([sint(- narrow - 1), sint(narrow)])
            ),
            value,
          );
        },
      );
      let (m, elab) = elaborate();
      check(
        bool,
        "mark removed",
        true,
        List.is_empty(Statics.Map.error_ids(m)),
      );
      switch (elab.term) {
      | Atom(SInt(i)) => check(int, "literal after fallback", narrow + 1, i)
      /* After fallback the literal must be an SInt again. */
      | _ => fail("valid literal stayed invalid after fallback")
      };
    },
  );

/* An exponent that a JS int holds and a Wasm one does not */
let exponent_between =
  test_case("An exponent between the ints of the two engines", `Quick, () =>
    List.iter(
      [(2, None), (0, Some(0)), (1, Some(1)), ((-1), Some(1))],
      ~f=((base, expected)) => {
        module F = IdTagged.FreshGrammar;
        let power =
          F.Exp.(
            bin_op(
              Int(Power),
              int(base),
              big_int(Bigint.of_string("1073741824")),
            )
          );
        check(
          option(string),
          Int.to_string(base) ++ " ** 1073741824",
          Option.map(expected, ~f=Int.to_string),
          switch (
            Evaluator.evaluate(~env=Builtins.env_for_evaluator(), power)
          ) {
          | ({ term: Atom(Int(n)), _ }, _) => Some(Bigint.to_string(n))
          /* No number is the answer: the power is stuck, which it says. */
          | _ => None
          | exception e => fail(Exn.to_string(e))
          },
        );
      },
    )
  );

let tests = (
  "Operators",
  in_range
  @ [
    limits,
    exponent_between,
    test_case(
      "numeric_bin_op: numeric classes lift op_bin_num",
      `Quick,
      () => {
        check(
          bool,
          "Int(Plus)",
          true,
          Poly.equal(
            Operators.numeric_bin_op(Atom.Int, Plus),
            Some(Operators.Int(Plus)),
          ),
        );
        check(
          bool,
          "SInt(Times)",
          true,
          Poly.equal(
            Operators.numeric_bin_op(Atom.SInt, Times),
            Some(Operators.SInt(Times)),
          ),
        );
        check(
          bool,
          "Nat(Minus)",
          true,
          Poly.equal(
            Operators.numeric_bin_op(Atom.Nat, Minus),
            Some(Operators.Nat(Minus)),
          ),
        );
        check(
          bool,
          "Float(Plus) wraps via op_bin_float_of_num",
          true,
          Poly.equal(
            Operators.numeric_bin_op(Atom.Float, Plus),
            Some(Operators.Float(Plus)),
          ),
        );
      },
    ),
    test_case(
      "numeric_bin_op: non-numeric classes return None",
      `Quick,
      () => {
        check(
          bool,
          "Bool",
          true,
          Option.is_none(Operators.numeric_bin_op(Atom.Bool, Plus)),
        );
        check(
          bool,
          "String",
          true,
          Option.is_none(Operators.numeric_bin_op(Atom.String, Plus)),
        );
      },
    ),
  ],
);
