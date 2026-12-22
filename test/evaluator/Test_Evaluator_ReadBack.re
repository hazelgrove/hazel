/* Terms that elaboration and the stepper make print as text that reads
   back as the term (as ReadBack.as_printed writes it). Evaluated puts
   values in a typed program and takes a few steps; statics, substitution
   and the stepper make the input, the printer and the reader decide. */

open Alcotest;
open Haz3lcore;
open Language;
open ReadBack;

/* Values put in for a typed program's free variables and holes, as
   evaluation would, and a few steps taken from there. */
module Evaluated = {
  let values = [
    "1",
    {|"s"|},
    "true",
    "[1, 2]",
    "(1, 2)",
    "fun z -> z",
    "(a=1)",
  ];

  /* The elaboration of `typed` with a `value()` in each hole and for each
     free name, and its first steps. */
  let terms_with = (value: unit => Exp.t, typed: Exp.t): list(Exp.t) => {
    let (_, elab) =
      QCheck_Util.skip_alias_loop(() =>
        Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), typed)
      );
    let filled =
      Exp.map_term(
        ~f_exp=
          (continue, e) =>
            switch (e.term) {
            | EmptyHole => value()
            /* Only an empty hole stands for a value not written yet;
               any other form keeps its shape and has its parts filled. */
            | _ => continue(e)
            },
        /* Evaluation doesn't reach the holes in patterns, types and type
           patterns. */
        ~f_pat=(_, p) => p,
        ~f_typ=(_, t) => t,
        ~f_tpat=(_, tp) => tp,
        elab,
      )
      |> Substitution.in_exp(
           Environment.of_list(
             List.map(["x", "y", "zz", "w"], ~f=x => (x, value())),
           ),
         );
    let step = (e: Exp.t) =>
      switch (
        EvaluatorStep.get_status(
          ~settings=CoreSettings.on,
          e,
          Environment.empty,
        )
      ) {
      | AutoStep(step) => EvaluatorStep.take_step(step)
      | AvailableSteps([step, ..._]) => EvaluatorStep.take_step(step)
      | AvailableSteps([]) => None
      };
    let rec go = (k, e, acc) =>
      k == 0
        ? acc
        : (
          switch (step(e)) {
          | Some(e') => go(k - 1, e', [e', ...acc])
          | None => acc
          }
        );
    go(3, filled, [filled]);
  };

  let read_value = (text: string): Exp.t =>
    Option.value_exn(Parser.to_term(text, ~root=Exp));

  /* For a property: the values are drawn by `seed`. */
  let terms = (seed: int, typed: Exp.t): list(Exp.t) => {
    let st = Stdlib.Random.State.make([|seed|]);
    terms_with(
      () =>
        read_value(
          List.nth_exn(
            values,
            Stdlib.Random.State.int(st, List.length(values)),
          ),
        ),
      typed,
    );
  };

  /* For a fixed input: each value in turn, in every hole and for every
     free name, so the test doesn't lean on what a seed happens to draw. */
  let terms_for_each_value = (typed: Exp.t): list(Exp.t) =>
    List.concat_map(values, ~f=text =>
      terms_with(() => read_value(text), typed)
    );
};

let arb_evaluated_invalid_forms =
  QCheck.Test.make(
    ~name="ReadBack: evaluated invalid input prints stably and reads back",
    ~count=100,
    QCheck.pair(QCheck_Util.arb_exp_full(~size=20, ()), QCheck.small_nat),
    ((exp, seed)) =>
    switch (Typed.read(Typed.text(seed, exp))) {
    | None =>
      QCheck.Test.fail_reportf(
        "Typed text doesn't read: %s",
        Typed.text(seed, exp),
      )
    | Some(typed) =>
      List.for_all(
        Evaluated.terms(seed, typed),
        ~f=
          print_reads_back(
            ~from_incomplete=is_incomplete(typed),
            ~as_written=ReadBack.as_printed,
          ),
      )
    }
  );

let tests = (
  "Evaluator: read back",
  [
    /* A one-tuple without its `_=` (elaboration takes it off a pattern's
       field, a cast off an expression's) prints with it. */
    test_case("An elaborated one-tuple reads back", `Quick, () =>
      List.iter(
        [
          "forall (_=w _) -> ?",
          "let (_=x) = (_=1) in x",
          "let f : (_=Int) -> (_=Int) = fun (_=x) -> (_=x) in f",
        ],
        ~f=text =>
        List.iter(
          Evaluated.terms_for_each_value(
            Option.value_exn(Typed.read(text)),
          ),
          ~f=term =>
          check(
            bool,
            defensive_print(term),
            true,
            print_reads_back(~as_written=ReadBack.as_printed, term),
          )
        )
      )
    ),
    /* Statics makes a literal or an operator a Nat's or an SInt's by the
       type it is used at, and both print as an Int's. */
    test_case(
      "A literal or an operator of another kind reads back", `Quick, () =>
      List.iter(
        [
          "use SInt in 1",
          "debug use SInt in 1 in 2",
          "use SInt in -1",
          "use Nat in (fun 1 -> 2, [1], -1)",
          "fun (x: Nat) -> (x + 1, x - 1 < 2, -x)",
          "use SInt in fun x -> x * 2 + 1",
        ],
        ~f=text =>
        List.iter(
          Evaluated.terms_for_each_value(
            Option.value_exn(Typed.read(text)),
          ),
          ~f=term =>
          check(
            bool,
            defensive_print(term),
            true,
            print_reads_back(~as_written=ReadBack.as_printed, term),
          )
        )
      )
    ),
    /* A cast on a tuple goes to its fields, and from a labeled field to
       what it holds: no step shows a cast on the field itself, which has
       no text (`(_=(a=()):(a=T))`). A negated literal is written without
       a space, as it is read. */
    test_case(
      "A cast on a labeled field, a negated literal",
      `Quick,
      () => {
        List.iter(
          [
            "():(a=Void)",
            "x:(a=(^w^))",
            "- 1129.5",
            "0 - 5",
            "- 5 + - x - -3",
          ],
          ~f=text =>
          List.iter(
            Evaluated.terms_for_each_value(
              Option.value_exn(Typed.read(text)),
            ),
            ~f=term => {
              check(
                bool,
                defensive_print(term),
                true,
                print_reads_back(~as_written=ReadBack.as_printed, term),
              );
              check(
                bool,
                "no step is a one-tuple of a field under a cast",
                false,
                String.is_substring(
                  defensive_print(term),
                  ~substring="(_=(a=",
                ),
              );
            },
          )
        );
        check(
          option(string),
          "reprint",
          Some("-5 + - x"),
          reprint("- 5 + - x"),
        );
        /* The negation of a literal that is itself negative keeps its
           space: `--5` is one unknown operator before a `5`. */
        let negated = (n: int): Exp.t =>
          Exp.fresh(
            UnOp(Int(Minus), Exp.fresh(Atom(Int(Bigint.of_int(n))))),
          );
        check(
          string,
          "a negative literal negated",
          "- (-5)",
          defensive_print(negated(-5)),
        );
        let negative = Exp.fresh(Atom(Int(Bigint.of_int(-5))));
        check(
          string,
          "a negative literal applied",
          "(-5)(x)",
          defensive_print(
            Exp.fresh(Ap(Forward, negative, Exp.fresh(Var("x")))),
          ),
        );
        check(
          string,
          "a negative literal as an operand",
          "x + -5",
          defensive_print(
            Exp.fresh(BinOp(Int(Plus), Exp.fresh(Var("x")), negative)),
          ),
        );
        check(
          string,
          "a literal negated",
          "-5",
          defensive_print(negated(5)),
        );
        /* in a pattern too, and for a float's negative zero */
        List.iter(["fun -5 -> 1", "case 1 | -5 => 1 | _ => 2 end"], ~f=text =>
          List.iter(
            Evaluated.terms_for_each_value(
              Option.value_exn(Typed.read(text)),
            ),
            ~f=term =>
            check(
              bool,
              defensive_print(term),
              true,
              print_reads_back(~as_written=ReadBack.as_printed, term),
            )
          )
        );
        check(
          string,
          "negative zero negated",
          "- (-0.0)",
          defensive_print(
            Exp.fresh(
              UnOp(Int(Minus), Exp.fresh(Atom(Float(Float.neg(0.0))))),
            ),
          ),
        );
        check(
          bool,
          "- -5 reads back",
          true,
          print_reads_back(~as_written=ReadBack.as_printed, negated(-5)),
        );
      },
    ),
    /* A field marked `_=` cast to an entry whose label is a hole keeps its
       `_=` and casts its value: stripping it would leave the value under
       the entry, which prints as a type that reads back as another. */
    test_case("A `_=` field at an entry with a hole for a label", `Quick, () =>
      List.iter(
        Evaluated.terms_for_each_value(
          Option.value_exn(Typed.read("(_ = x)\n: ( \"s\"a =\n(^w^))")),
        ),
        ~f=term =>
        check(
          bool,
          defensive_print(term),
          true,
          print_reads_back(~as_written=ReadBack.as_printed, term),
        )
      )
    ),
    /* A `_=` one-tuple at a labeled one-field type elaborates to that field
       holding the bare `_=` field, whose print reads back as the field
       holding a one-tuple.
       TODO: make the two agree, then expect the print to read back. */
    test_case(
      "A label filled in around a `_=` field reads back as a one-tuple",
      `Quick,
      () => {
        let elaborated =
          List.hd_exn(
            List.rev(
              Evaluated.terms_for_each_value(
                Option.value_exn(Typed.read("(_=1) : (a=Int)")),
              ),
            ),
          );
        let printed = defensive_print(elaborated);
        check(string, "printed", "(a=(_=1)):(a=Int)", printed);
        check(
          bool,
          "the carve-out sees it",
          true,
          has_filled_label(elaborated),
        );
        check(
          bool,
          "reads back as the same term",
          false,
          Equality.printed.exp(
            holes_as_text(ReadBack.as_printed(elaborated)),
            holes_as_text(Option.value_exn(Typed.read(printed))),
          ),
        );
      },
    ),
    test_case("A step inside a hole keeps its operator", `Quick, () =>
      List.iter(
        Evaluated.terms_for_each_value(
          Option.value_exn(Typed.read("((0 w (? >=. zz _))(use _ in y))")),
        ),
        ~f=term => {
          let text = defensive_print(term);
          check(
            bool,
            text,
            true,
            String.is_substring(text, ~substring=" w"),
          );
        },
      )
    ),
    test_case(
      "An elaborated module binding reads back",
      `Quick,
      () => {
        List.iter(
          [
            "module Z = `a` in ()",
            "module Z = (x=1) in Z.x",
            "module M : (x=Int) = (x=1) in M.x",
            "module M : { let x : Int } = { let x = 1 } in M.x",
          ],
          ~f=text =>
          List.iter(
            Evaluated.terms_for_each_value(
              Option.value_exn(Typed.read(text)),
            ),
            ~f=term =>
            check(
              bool,
              defensive_print(term),
              true,
              print_reads_back(~as_written=ReadBack.as_printed, term),
            )
          )
        );
        /* the binding is still a module's, with the type it is ascribed,
           and an ordinary variable's is still a `let` */
        let first = text =>
          defensive_print(
            List.hd_exn(
              List.rev(
                Evaluated.terms_for_each_value(
                  Option.value_exn(Typed.read(text)),
                ),
              ),
            ),
          );
        check(
          string,
          "an ascribed module binding",
          "module M:(x=Int) = (x=1) in M.x",
          first("module M : (x=Int) = (x=1) in M.x"),
        );
        check(
          string,
          "an ascribed variable's binding",
          "let m:(x=Int) = (x=1) in m.x",
          first("let m : (x=Int) = (x=1) in m.x"),
        );
      },
    ),
    test_case("An elaborated constructor pattern reads back", `Quick, () =>
      List.iter(["case () | A => () end", "forall B -> 1"], ~f=text =>
        List.iter(
          Evaluated.terms_for_each_value(
            Option.value_exn(Typed.read(text)),
          ),
          ~f=term =>
          check(
            bool,
            defensive_print(term),
            true,
            print_reads_back(~as_written=ReadBack.as_printed, term),
          )
        )
      )
    ),
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Slow,
      arb_evaluated_invalid_forms,
    ),
  ],
);
