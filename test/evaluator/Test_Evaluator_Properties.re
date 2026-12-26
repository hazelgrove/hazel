open Language;
open Test_Evaluator_Prelude;
open Alcotest;
open Poly;

let qcheck_evaluator_does_not_crash_test =
  QCheck.Test.make(
    ~name="Evaluator does not crash",
    ~count=10000,
    QCheck_Util.arb_exp(~minimal_idents=true, 50),
    exp => {
    switch (
      {
        let (_, elab) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        elab;
      }
    ) {
    | exp =>
      switch (
        Evaluator.evaluate_and_limit(
          ~env=Builtins.env_init,
          ~step_limit=10000,
          exp,
        )
      ) {
      | LimitedCompleted(_)
      | StepLimitExceeded => true
      | exception e =>
        switch (e) {
        | Failure(msg)
            when
              List.exists(
                ~f=(==)(msg),
                ["type application in dynamics", "Type meet of ap"] // "type application in dynamics" https://github.com/hazelgrove/hazel/issues/1625
              ) =>
          print_endline("Skipping failure: " ++ msg);
          true;
        | _ => raise(e)
        }
      }
    | exception e =>
      print_endline(
        "Skipping statics/elaborate failure: " ++ Exn.to_string(e),
      );
      true;
    }
  });

let testable_core_exp =
  testable(
    Fmt.using(QCheck_Util.show_core_exp, Fmt.string),
    Equality.semantic.exp,
  );

/* Check that the evaluator and the stepper are consistent on `uexp`. The step
   limit and known issues that raise are skipped — or, with
   `require_comparison`, failed, so a fixed counterexample that stops reaching
   the comparison says so instead of passing. */
let check_evaluator_stepper_consistent =
    (
      ~step_limit: int,
      ~testable: testable(Exp.t),
      ~msg: string,
      ~require_comparison: bool,
      uexp: Exp.t,
    )
    : unit =>
  switch (
    {
      let (_, elab) =
        Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), uexp);
      elab;
    }
  ) {
  | elaborated_exp =>
    switch (
      Evaluator.evaluate_and_limit(
        ~env=Builtins.env_init,
        ~step_limit,
        elaborated_exp,
      ),
      full_small_step_reduction(~step_limit, elaborated_exp),
    ) {
    | (LimitedCompleted((bigstep_exp, _)), LimitedCompleted(smallstep_exp)) =>
      check(testable, msg, fst(smallstep_exp), bigstep_exp)
    | (_, StepLimitExceeded)
    | (StepLimitExceeded, _) =>
      if (require_comparison) {
        failf(
          "reduction did not terminate within %d steps, so nothing was compared; re-minimize the counterexample",
          step_limit,
        );
      }
    | exception e =>
      if (require_comparison) {
        failf(
          "evaluation raised %s, so nothing was compared; re-minimize the counterexample",
          Exn.to_string(e),
        );
      } else {
        print_endline("Skipping evaluation failure: " ++ Exn.to_string(e));
      }
    }
  | exception e =>
    if (require_comparison) {
      failf(
        "statics/elaborate raised %s, so nothing was compared; re-minimize the counterexample",
        Exn.to_string(e),
      );
    } else {
      print_endline(
        "Skipping statics/elaborate failure: " ++ Exn.to_string(e),
      );
    }
  };

/* Disabled: fails on any seed that draws a duplicate binder — known bug
   https://github.com/hazelgrove/hazel/issues/2128 (dup #2372). The test below
   pins that counterexample and goes red once it is fixed. */
let qcheck_stepper_confluence_disabled =
  test_case(
    "Evaluator and stepper are consistent (disabled, #2128)", `Quick, () => {
    [@warning "-21"]
    {
      Alcotest.skip();
      ignore(
        QCheck_alcotest.to_alcotest(
          QCheck.Test.make(
            ~name="Evaluator and stepper are consistent",
            ~count=1000,
            QCheck_Util.arb_exp(~minimal_idents=true, 10),
            uexp => {
              check_evaluator_stepper_consistent(
                ~step_limit=100,
                ~testable=testable_core_exp,
                ~msg="Small step reduction and big step reduction are equal",
                ~require_comparison=false,
                uexp,
              );
              true;
            },
          ),
        ),
      );
    }
  });

/* A program with a recursive function, or two mutually recursive ones, whose
   bodies read outer variables and rebind them, also around a recursive call.
   Random programs of the whole grammar rarely contain a recursive function
   that ends. These always do: the counter `n` is never rebound. */
let gen_recursive_program: QCheck.Gen.t(Exp.t) = {
  open QCheck.Gen;
  open IdTagged.FreshGrammar;
  let binder = map(Pat.var, oneof_list(["a", "b"]));
  let rec int = (~calls: list(string), depth: int): QCheck.Gen.t(Exp.t) => {
    let atoms = [
      map(Exp.int, int_range(0, 9)),
      map(Exp.var, oneof_list(["a", "b"])),
    ];
    let leaf =
      switch (calls) {
      | [] => oneof(atoms)
      | [_, ..._] =>
        let call = f =>
          Exp.(
            ap(Forward, var(f), bin_op(Int(Minus), var("n"), int(1)))
          );
        oneof([map(call, oneof_list(calls)), ...atoms]);
      };
    if (depth == 0) {
      leaf;
    } else {
      let part = int(~calls, depth - 1);
      oneof([
        leaf,
        map2(Exp.bin_op(Int(Plus)), part, part),
        map3(Exp.let_, binder, part, part),
      ]);
    };
  };
  let fn = calls =>
    map2(
      (base, step) =>
        Exp.(
          fn(
            Pat.var("n"),
            if_(bin_op(Poly(Equals), var("n"), int(0)), base, step),
            None,
            None,
          )
        ),
      int(~calls=[], 1),
      int(~calls, 2),
    );
  let single = map(f => (Pat.var("f"), f), fn(["f"]));
  let mutual = {
    let fn = fn(["f", "g"]);
    map2(
      (f, g) => (Pat.(tuple([var("f"), var("g")])), Exp.tuple([f, g])),
      fn,
      fn,
    );
  };
  map2(
    ((names, functions), n) =>
      Exp.(
        let_(
          Pat.var("a"),
          int(1),
          let_(
            Pat.var("b"),
            int(2),
            let_(names, functions, ap(Forward, var("f"), int(n))),
          ),
        )
      ),
    oneof([single, mutual]),
    int_range(1, 2),
  );
};

/* The evaluator closes a fixpoint over an environment, the stepper substitutes:
   they agree only if a recursive call sees the names of the definition. */
let qcheck_recursion_evaluator_stepper_test =
  QCheck.Test.make(
    ~name="Evaluator and stepper agree on recursive programs",
    ~count=50,
    QCheck.make(~print=QCheck_Util.show_core_exp, gen_recursive_program),
    program => {
      check_evaluator_stepper_consistent(
        ~step_limit=5000,
        ~testable=testable_core_exp,
        ~msg="Small step reduction and big step reduction are equal",
        ~require_comparison=true,
        program,
      );
      true;
    },
  );

/* Results compared up to alpha-equivalence and leftover ascriptions. The two
   forms agree on neither: a let ascribes the value once more than an
   ascription does (`():T:T` against `():T`), and substituting its binder can
   rename binders inside the value. */
let testable_ignoring_ascriptions =
  testable(
    Fmt.using(QCheck_Util.show_core_exp, Fmt.string),
    Equality.ignoring_ascriptions.exp,
  );

/* The result with every cast in it run as far as it goes. A branch of an if
   that is never decided is not evaluated, so one form may have a cast there
   that the other has already run. One that goes into the body of a let, a rule
   or a sequence is left there, so what a cast gave is gone through again. */
let with_casts_run = (result: Evaluator.limited_result) => {
  let rec run = d =>
    Exp.map_term(
      ~f_exp=
        (continue, d) => {
          let d = continue(d);
          let d' = Ascriptions.transition_multiple(d);
          phys_equal(d', d) ? d : run(d');
        },
      d,
    );
  switch (result) {
  | LimitedCompleted((d, state)) =>
    Evaluator.LimitedCompleted((run(d), state))
  | StepLimitExceeded => StepLimitExceeded
  };
};

type pattern_equivalence = {
  ascription: Exp.t,
  let_form: Exp.t,
  ascription_result: Evaluator.limited_result,
  let_result: Evaluator.limited_result,
};

/* Evaluate `e : T` and `let x : T = e in x`, for an x not free in e. A let
   whose definition is function-shaped (e.g. `(fun ...). (...)`) at an
   arrow-like or unknown type is recursive, so binding a name e mentions would
   turn e's free reference into a self-reference: the let form then loops where
   the ascription stops on the free variable (#3339). */
let evaluate_pattern_equivalence = (e: Exp.t, typ: Typ.t): pattern_equivalence => {
  let x = Var.free_name("x", Exp.free_vars(e));
  let (ascription, let_form) =
    IdTagged.FreshGrammar.(
      Exp.asc(e, typ),
      Exp.let_(Pat.asc(Pat.var(x), typ), e, Exp.var(x)),
    );
  // The let-bound form only needs a constant number of extra steps over
  // the ascription, so the second evaluation gets the first's limit plus
  // a fixed allowance. Anything the first completes within the limit must
  // then complete here too, so overhead that grew with the value or type
  // size would show up as a failure. The small limit avoids retaining up
  // to a million steps of intermediates per case (which pushed the run
  // toward node's heap limit; #2397).
  let step_limit = 10000;
  let let_overhead_steps = 100;
  let evaluate = (~step_limit, elab) =>
    Evaluator.evaluate_and_limit(~env=Builtins.env_init, ~step_limit, elab);
  let elaborated_ascription = elaborate(ascription);
  let let_result =
    evaluate(
      ~step_limit=step_limit + let_overhead_steps,
      elaborate(let_form),
    );
  let ascription_result =
    switch (evaluate(~step_limit, elaborated_ascription), let_result) {
    // The let form may finish using the allowance the ascription never
    // got. The ascription needs at most a constant number of steps more
    // than the let form (its casts can stack where the let's merge), so
    // give it the let form's budget plus the same allowance and compare
    // rather than skip: if it still runs out, the two diverge.
    | (StepLimitExceeded, LimitedCompleted(_)) =>
      evaluate(
        ~step_limit=step_limit + 2 * let_overhead_steps,
        elaborated_ascription,
      )
    | (StepLimitExceeded as result, StepLimitExceeded)
    | (LimitedCompleted(_) as result, LimitedCompleted(_) | StepLimitExceeded) => result
    };
  {
    ascription,
    let_form,
    ascription_result: with_casts_run(ascription_result),
    let_result: with_casts_run(let_result),
  };
};

/* Check that `e : T` and `let x : T = e in x` agree. Nothing is caught here:
   a mismatch, or an exception from either form, fails the caller. When both
   forms run out of steps there is nothing to compare, which
   `require_comparison` makes a failure too. */
let check_pattern_equivalence =
    (~require_comparison: bool, e: Exp.t, typ: Typ.t): unit => {
  let { ascription, let_form, ascription_result, let_result } =
    evaluate_pattern_equivalence(e, typ);
  let inputs =
    Printf.sprintf(
      "`%s` and `%s`",
      QCheck_Util.show_core_exp(ascription),
      QCheck_Util.show_core_exp(let_form),
    );
  switch (ascription_result, let_result) {
  | (
      LimitedCompleted((ascription_value, _)),
      LimitedCompleted((let_value, _)),
    ) =>
    check(
      testable_ignoring_ascriptions,
      inputs ++ " evaluate to the same result",
      ascription_value,
      let_value,
    )
  | (StepLimitExceeded, StepLimitExceeded) =>
    if (require_comparison) {
      failf("%s both exceeded the step limit: nothing was compared", inputs);
    }
  | (LimitedCompleted(_), StepLimitExceeded) =>
    failf(
      "%s: the let form exceeded the step limit the ascription completed within",
      inputs,
    )
  | (StepLimitExceeded, LimitedCompleted(_)) =>
    failf(
      "%s: the ascription exceeded the step limit the let form completed within",
      inputs,
    )
  };
};

/* Whether `let x : typ = e` quantifies `typ` over its free lowercase names, as
   the ascription `e : typ` does not. */
let is_quantified_by_let = (typ: Typ.t): bool =>
  switch (
    ImplicitQuantification.bound_here(
      ~ctx=Ctx.empty,
      ~def=None,
      Pat.fresh(Asc(Pat.fresh(Var("x")), typ)),
    )
  ) {
  | Annotation(_) => true
  | Nothing
  | Definition(_) => false
  };

let qcheck_pattern_equivalence_test =
  QCheck.Test.make(
    ~name="Pattern equivalence",
    ~count=1000,
    QCheck.pair(
      QCheck_Util.arb_exp(~minimal_idents=true, 40),
      QCheck_Util.arb_typ(~minimal_idents=true, 10),
    ),
    ((e, typ)) => {
      if (!is_quantified_by_let(typ)) {
        check_pattern_equivalence(~require_comparison=false, e, typ);
      };
      true;
    },
  );

/* #3339: the definition is function-shaped and mentions `x`, so a let binding
   `x` itself would capture it and loop. */
let pattern_equivalence_free_variable_test =
  test_case(
    "Pattern equivalence: the let does not capture the definition's free variable",
    `Quick,
    () =>
    check_pattern_equivalence(
      ~require_comparison=true,
      parse_exp("(fun () -> ()). (eval() in x)"),
      IdTagged.FreshGrammar.Typ.(arrow(prod([]), prod([]))),
    )
  );

/* A let's definition and an ascription's body are lifted alike into a tuple
   type of one labeled entry, or, where it is a recursive type, are not. */
let pattern_equivalence_singleton_label_test =
  test_case(
    "Pattern equivalence at a singleton labeled tuple type",
    `Quick,
    () => {
      open IdTagged.FreshGrammar;
      let field = Typ.labeled("i", Typ.int());
      let labeled = Typ.prod_entries([field]);
      List.iter(
        [
          ("1", labeled),
          ("1", Typ.prod_entries([field, field])),
          ("1", Typ.rec_(TPat.var("t"), labeled)),
          ("(1 : ?)", labeled),
          ("((i=1) : ?)", labeled),
          ("y", labeled),
          ("?", labeled),
        ],
        ~f=((e, typ)) =>
        check_pattern_equivalence(
          ~require_comparison=true,
          parse_exp(e),
          typ,
        )
      );
    },
  );

/* 2782/F114: the let put a definition without parentheses in the order of its
   type before statics did, which then took the other of two entries with one
   label for the one that is not a repeat. */
let pattern_equivalence_repeated_label_test =
  test_case("Pattern equivalence with a label twice", `Quick, () =>
    IdTagged.FreshGrammar.(
      check_pattern_equivalence(
        ~require_comparison=true,
        parse_exp("(), y=[], y=[1], ()"),
        Typ.prod_entries([
          Unlabeled(Typ.prod([])),
          Unlabeled(Typ.prod([])),
          Unlabeled(Typ.prod([])),
          Typ.labeled("y", Typ.prod([])),
        ]),
      )
    )
  );

/* #3405: at a projection that has no field, recursive or not, both forms give
   the fix's body in the tuple that the fix's binder says it is. The let used to
   leave it out, with the cast around it. */
let pattern_equivalence_projection_test =
  test_case(
    "Pattern equivalence at a projection without a known field", `Quick, () => {
    IdTagged.FreshGrammar.(
      List.iter(
        [
          Label.empty_hole(),
          Label.invalid("()"),
          Label.explicit_non_label(),
          Label.label("x"),
        ],
        ~f=label => {
          let projection = Typ.prod_projection(Typ.prod([]), label);
          List.iter(
            [projection, Typ.rec_(TPat.var("x"), projection)], ~f=typ =>
            check_pattern_equivalence(
              ~require_comparison=true,
              parse_exp("fix (x=_) -> []"),
              typ,
            )
          );
        },
      )
    )
  });

/* An ill-kinded annotation that names no type function is `?`, as one written
   `?` is. The let took it for no annotation, and analyzed the rest of the list
   at the type of its head: with a hole there, both forms give the fix's body in
   the tuple that its binder says it is. */
let pattern_equivalence_ill_kinded_test =
  test_case("Pattern equivalence at an ill-kinded annotation", `Quick, () =>
    List.iter(["(+ A)(())", "Int(Int)", "?"], ~f=typ =>
      check_pattern_equivalence(
        ~require_comparison=true,
        parse_exp("? :: (fix (x=()) -> ())"),
        Test_Statics_Prelude.parse_typ(typ),
      )
    )
  );

/* The ascription leaves two casts in the branch, which is never decided, and the
   let one, which went into the body before it. A `typfun` that does not name its
   binders shows whether they were run: it has those of the type from then on. */
let pattern_equivalence_undecided_test =
  test_case(
    "Pattern equivalence with casts under a let that is never run", `Quick, () =>
    List.iter(
      [
        "let _ = ? in typfun ? -> ?",
        "?; typfun ? -> ?",
        "case ? | _ => typfun ? -> ? end",
      ],
      ~f=body =>
      check_pattern_equivalence(
        ~require_comparison=true,
        parse_exp("if [] then " ++ body ++ " else []"),
        Test_Statics_Prelude.parse_typ("poly (?, ?) -> ()"),
      )
    )
  );

/* A type to write in a program, and two values of it. */
type aliased = {
  /* The aliases that `typ` and later ones of these use, each with what it
     stands for. */
  aliases: list((string, string)),
  /* As it is written where each alias has this before its name. */
  typ: string => string,
  value: string,
  other: string,
};

/* `path` keeps the names of the aliases and constructors apart. */
let rec gen_aliased = (~path: string, depth: int): QCheck.Gen.t(aliased) => {
  open QCheck.Gen;
  let part = i => gen_aliased(~path=path ++ Int.to_string(i), depth - 1);
  let int =
    map(
      n =>
        {
          aliases: [],
          typ: _ => "Int",
          value: Int.to_string(n),
          other: Int.to_string(n + 1),
        },
      int_range(0, 9),
    );
  let string =
    return({
      aliases: [],
      typ: _ => "String",
      value: {|"a"|},
      other: {|"b"|},
    });
  if (depth == 0) {
    oneof([int, string]);
  } else {
    let named = t => {
      ...t,
      aliases: t.aliases @ [("T" ++ path, t.typ(""))],
      typ: before => before ++ "T" ++ path,
    };
    let list =
      map(
        t =>
          {
            ...t,
            typ: before => "[" ++ t.typ(before) ++ "]",
            value: "[" ++ t.value ++ ", " ++ t.other ++ "]",
            other: "[" ++ t.other ++ "]",
          },
        part(0),
      );
    let pair =
      map2(
        (t, u) =>
          {
            aliases: t.aliases @ u.aliases,
            typ: before =>
              "(" ++ t.typ(before) ++ ", " ++ u.typ(before) ++ ")",
            value: "(" ++ t.value ++ ", " ++ u.value ++ ")",
            other: "(" ++ t.other ++ ", " ++ u.other ++ ")",
          },
        part(0),
        part(1),
      );
    /* Always named, since that is what puts its constructors in scope. */
    let sum =
      map(
        t =>
          named({
            ...t,
            typ: before =>
              "A" ++ path ++ " + B" ++ path ++ "(" ++ t.typ(before) ++ ")",
            value: "B" ++ path ++ "(" ++ t.value ++ ")",
            other: "A" ++ path,
          }),
        part(0),
      );
    oneof([sum, map(named, part(0)), map(named, list), pair]);
  };
};

/* The two values, as the branches of an `if`: one of unknown type, and one
   known by the aliases, which are declared one after another or in a module.
   Those of a module bring no constructors into scope, so there the first is
   given its type before that is forgotten. */
let cast_to_alias = (~in_module, { aliases, typ, value, other }) => {
  let types =
    List.map(aliases, ~f=((t, def)) => "type " ++ t ++ " = " ++ def);
  let (declared, typ, value) =
    if (in_module) {
      let typ = typ("M.");
      (
        "module M = { " ++ String.concat(~sep="; ", types) ++ " } in\n",
        typ,
        "(" ++ value ++ " : " ++ typ ++ ")",
      );
    } else {
      (
        String.concat(List.map(types, ~f=t => t ++ " in\n")),
        typ(""),
        value,
      );
    };
  declared
  ++ "let known : "
  ++ typ
  ++ " = "
  ++ other
  ++ " in\nlet unknown : ? = "
  ++ value
  ++ " in\nif true then unknown else known";
};

/* A branch of unknown type is cast to the type the branches meet at, which
   the program may know by an alias. The cast must do what it does under the
   type the alias stands for, which for a value of that type is nothing: the
   evaluator has no context to look an alias up in, so one left in a cast
   leaves the value stuck behind it. */
let qcheck_cast_to_alias_test =
  QCheck.Test.make(
    ~name="A branch cast to a type alias gives the branch's value",
    ~count=120,
    QCheck.make(
      ~print=((in_module, t)) => cast_to_alias(~in_module, t),
      QCheck.Gen.(pair(bool, gen_aliased(~path="", 3))),
    ),
    ((in_module, t)) => {
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        t.value,
        cast_to_alias(~in_module, t),
      );
      true;
    },
  );

/* A step makes a type no less precise. A program that takes none passes. */
[@warning "-52"]
let qcheck_preservation_test =
  QCheck.Test.make(
    ~name="Preservation of types",
    ~count=10000,
    QCheck_Util.arb_exp(~minimal_idents=true, 10),
    uexp => {
      switch (types_over_a_step(uexp)) {
      | Some(types) =>
        check_preserved(~program=QCheck_Util.show_core_exp(uexp), types)
      | None => ()
      /* https://github.com/hazelgrove/hazel/issues/1673 */
      | exception (Invalid_argument("List.fold_left2")) => ()
      /* some programs make the stepper recurse without end */
      | exception Stack_overflow => ()
      };
      true;
    },
  );

/* The literals and the unary and binary operators in a term, in order. */
let kinds_decided = (exp: Exp.t): list(string) => {
  let found = ref([]);
  let note = decided => found := [decided, ...found^];
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (e.term) {
          | Atom(atom) => note(Atom.show(atom))
          | UnOp(op, _) => note(Operators.show_op_un(op))
          | BinOp(op, _, _) => note(Operators.show_op_bin(op))
          /* nothing else has a kind of number */
          | _ => ()
          };
          continue(e);
        },
      ~f_pat=
        (continue, p) => {
          switch (p.term) {
          | Atom(atom) => note(Atom.show(atom))
          /* as in an expression */
          | _ => ()
          };
          continue(p);
        },
      /* a type quotes the program's own expressions, in a `proof_of` */
      ~f_typ=(_, ty) => ty,
      exp,
    );
  List.rev(found^);
};

/* What kind of number a literal or an operator is of, is decided once, when
   the program is elaborated. Checking the elaboration again, or what steps
   make of it, decides nothing. In each random program the variables stand for
   `number`, and Float is written for Int, so a step puts literals where
   another type is expected of them. */
let numbers_are_decided_once_test =
    (~speed_level, ~count, ~number, ~steps, name, bodies) =>
  QCheck_alcotest.to_alcotest(
    ~speed_level,
    QCheck.Test.make(
      ~name,
      ~count,
      bodies,
      body => {
        let body =
          Exp.map_term(
            ~f_exp=
              (continue, e) =>
                switch (e.term) {
                | Var(_) => IdTagged.FreshGrammar.Exp.var("n")
                /* any other expression is kept */
                | _ => continue(e)
                },
            ~f_typ=
              (continue, ty) =>
                switch (ty.term) {
                | Atom(Int) => IdTagged.FreshGrammar.Typ.float()
                /* any other type is kept */
                | _ => continue(ty)
                },
            body,
          );
        let program =
          IdTagged.FreshGrammar.(
            Exp.let_(Pat.var("n"), parse_exp(number), body)
          );
        let rec keeps_kinds = (~steps, term: Exp.t) => {
          let (_, again) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(None), term);
          check(
            list(string),
            "kinds in " ++ QCheck_Util.show_core_exp(term),
            kinds_decided(term),
            kinds_decided(again),
          );
          if (steps > 0) {
            Option.iter(
              single_step(term),
              ~f=keeps_kinds(~steps=steps - 1),
            );
          };
        };
        keeps_kinds(~steps, elaborate(program));
        true;
      },
    ),
  );

/* The first draw of the deeper programs takes more than a second. */
let numbers_are_decided_once_tests = [
  numbers_are_decided_once_test(
    ~speed_level=`Quick,
    ~count=100,
    ~number="1",
    ~steps=1,
    "Checking a term again changes no literal and no operator",
    QCheck_Util.arb_exp_full(~fuel=2, ()),
  ),
  numbers_are_decided_once_test(
    ~speed_level=`Slow,
    ~count=500,
    ~number="1",
    ~steps=1,
    "Checking a term again changes no literal and no operator, in deeper programs",
    QCheck_Util.arb_exp_full(),
  ),
  /* Of a number of unknown type, a cast says the kind, and steps move it. */
  numbers_are_decided_once_test(
    ~speed_level=`Slow,
    ~count=500,
    ~number="1.5 : ?",
    ~steps=12,
    "Checking a term again after each step changes no literal and no operator",
    QCheck_Util.arb_exp_full(),
  ),
];

/* Incremental evaluator correctness:
 *
 *   for all expressions E and edits δ,
 *     eval_incr(δ(E), prev = eval(E))  ==  eval(δ(E))
 *
 * i.e. evaluating the edited expression against the previous run's cache
 * must land on the same value as evaluating it from scratch. Both sides
 * use the SAME elaboration of the edited expression, so any disagreement
 * points squarely at the reuse / dirty-propagation logic rather than at
 * semantics.
 *
 * The edit we apply is a single-literal mutation (flip an Atom(Int n) to
 * Atom(Int n')) with all surrounding ids preserved — this mirrors the
 * Zipper's behaviour on a text edit, where only the touched tokens get
 * new ids. That in-place mutation is what makes the test hit the
 * reuse_check path at all; if we regenerated the tree from source the
 * id spaces would be disjoint and nothing would match prev.
 *
 * Known skips (the property still passes): expressions with no int literal
 * to edit (nothing to test), anything that hits the step limit, and anything
 * that raises from statics/evaluation (filtered the same way as the
 * other evaluator QCheck tests in this file). */

/* Collect every (id, value) pair for Atom(Int _) leaves in the tree.
 * We key on the Atom's own rep_id so the later substitute pass can
 * find and mutate exactly one leaf without touching any sibling ids. */
let collect_int_lits = (exp: Exp.t): list((Id.t, Bigint.t)) => {
  let acc = ref([]);
  let f_exp = (continue, e: Exp.t): Exp.t => {
    switch (e.term) {
    | Atom(Int(n)) => acc := [(Exp.rep_id(e), n), ...acc^]
    | _ => ()
    };
    continue(e);
  };
  let _ = TermBase.Exp.map_term(~f_exp, exp);
  acc^;
};

/* Replace the Atom(Int _) payload at the given id with `to_`, preserving
 * the id on the edited node (and on every other node). */
let replace_int_lit_by_id = (~target: Id.t, ~to_: Bigint.t, exp: Exp.t): Exp.t => {
  let f_exp = (continue, e: Exp.t): Exp.t =>
    if (Id.equal(Exp.rep_id(e), target)) {
      switch (e.term) {
      | Atom(Int(_)) => {
          ...e,
          term: Atom(Int(to_)),
        }
      | _ => continue(e)
      };
    } else {
      continue(e);
    };
  TermBase.Exp.map_term(~f_exp, exp);
};

/* Same wrapper the incremental tests use — statics plus elaboration in
 * one call, so both sides of the equation see identical elab terms. */
let statics_and_elab = (exp: Exp.t): (Statics.Map.t, Exp.t) =>
  Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);

let eval_limited =
    (~prev=IncrEval.empty, ~eval_info, ~step_limit, elab: Exp.t) =>
  Evaluator.evaluate_and_limit(
    ~step_limit,
    ~prev,
    ~eval_info,
    ~env=Builtins.env_init,
    elab,
  );

let no_comparison = (~require_comparison: bool, reason: string): unit =>
  if (require_comparison) {
    failf(
      "%s, so nothing was compared; re-minimize the counterexample",
      reason,
    );
  };

/* Keep source ids and the order of sites and of every execution at each
   site. In `let (x=_) = test () end in 0` the test id is generated. */
let test_reports = (ids, exp) => {
  let site =
    testable(Id.pp, (a, b) => Id.equal(a, b) || both_unwritten(ids, a, b));
  let instance =
    testable(TestMap.pp_instance_report, (a, b) =>
      a.status == b.status
      && a.hint == b.hint
      && Alcotest.equal(exp, a.exp, b.exp)
    );
  list(pair(site, list(instance)));
};

/* Runs the programs in turn, each with the cache of the run before it, and
   checks that each after the first gives what it gives from scratch, its test
   reports and probe samples included. Skips and `require_comparison` as above. */
let check_incremental_runs =
    (
      ~step_limit: int=10000,
      ~compared: option(ref(int))=?,
      ~testable: testable(Exp.t),
      ~msg: string,
      ~require_comparison: bool,
      /* The programs are random. If the first takes more steps than the limit,
         there is nothing to compare, and the law draws another. An edit may
         make a program that does not end: then neither way may come to a
         result, and the programs after it are not run. */
      ~may_diverge=false,
      runs: list((probes, Exp.t)),
    )
    : unit => {
  let no_comparison = no_comparison(~require_comparison);
  /* Only swallow known-benign static/dynamic failures so real
   * incremental-eval disagreements surface as clean failures. */
  let try_eval = (~prev=?, eval_info, elab) =>
    try(Some(eval_limited(~prev?, ~eval_info, ~step_limit, elab))) {
    | Failure(msg)
        when
          List.exists(
            ~f=(==)(msg),
            ["type application in dynamics", "Type meet of ap"],
          ) =>
      None
    };
  /* Not around the check of the entries, whose failure is one. */
  let try_statics = (probes, exp) =>
    switch (statics_with_probes(~check_entries=false, probes, exp)) {
    | exception _ => None
    | (info_map, elab) =>
      ProgramEntries.check_in_full_run(exp);
      Some((eval_info_with_probes(probes, exp, info_map), elab));
    };
  /* `prev` is the cache of the run before, if there was one. */
  let rec go = (~prev, runs) =>
    switch (runs) {
    | [] => ()
    | [(probes, exp), ...rest] =>
      switch (try_statics(probes, exp), prev) {
      | (None, _) => no_comparison("the program did not pass statics")
      | (Some((eval_info, elab)), None) =>
        switch (try_eval(eval_info, elab)) {
        | Some(StepLimitExceeded) when may_diverge => QCheck.assume_fail()
        | None
        | Some(StepLimitExceeded) =>
          no_comparison("the unedited program did not evaluate to a result")
        | Some(LimitedCompleted((_, state))) =>
          go(~prev=Some(state.incr_eval), rest)
        }
      | (Some((eval_info, elab)), Some(prev)) =>
        switch (try_eval(eval_info, elab), try_eval(~prev, eval_info, elab)) {
        | (
            Some(LimitedCompleted((e_fresh, state_fresh))),
            Some(LimitedCompleted((e_incr, state_incr))),
          ) =>
          Option.iter(compared, ~f=incr);
          let ids = ids_in(exp);
          check(
            test_reports(ids, testable),
            msg ++ " (test reports)",
            TestMap.to_list(state_fresh.tests),
            TestMap.to_list(state_incr.tests),
          );
          check(testable, msg, e_fresh, e_incr);
          check_same_samples(
            msg,
            ids,
            EvaluatorState.get_probes(state_fresh),
            EvaluatorState.get_probes(state_incr),
          );
          go(~prev=Some(state_incr.incr_eval), rest);
        | (Some(StepLimitExceeded), Some(StepLimitExceeded))
            when may_diverge =>
          ()
        | (None | Some(StepLimitExceeded), _)
        | (_, None | Some(StepLimitExceeded)) =>
          no_comparison(
            "the edited program did not evaluate to a result both ways",
          )
        }
      }
    };
  go(~prev=None, runs);
};

/* The same for one edit of `exp` */
let check_incremental_against_fresh =
    (
      ~step_limit=?,
      ~compared=?,
      ~testable,
      ~msg,
      ~require_comparison,
      ~probes_before=no_probes,
      ~probes_after=no_probes,
      exp: Exp.t,
      edited: Exp.t,
    )
    : unit =>
  check_incremental_runs(
    ~step_limit?,
    ~compared?,
    ~testable,
    ~msg,
    ~require_comparison,
    [(probes_before, exp), (probes_after, edited)],
  );

/* The same for an edit of one of the int literals of `exp`, bumped by one:
   `literal_index`, taken modulo how many there are. */
let check_incremental_against_fresh_after_edit =
    (
      ~step_limit: option(int)=?,
      ~compared: option(ref(int))=?,
      ~literal_index: int,
      ~testable: testable(Exp.t),
      ~msg: string,
      ~require_comparison: bool,
      exp: Exp.t,
    )
    : unit =>
  switch (collect_int_lits(exp)) {
  | [] =>
    no_comparison(
      ~require_comparison,
      "the program has no int literal to edit",
    )
  | lits =>
    let (target_id, old_value) =
      List.nth_exn(lits, literal_index mod List.length(lits));
    /* +1 keeps the type fixed, so the edit typechecks the same as the
     * original while still changing the value at `target_id`. */
    let new_value = Bigint.(old_value + of_int(1));
    check_incremental_against_fresh(
      ~step_limit?,
      ~compared?,
      ~testable,
      ~msg,
      ~require_comparison,
      exp,
      replace_int_lit_by_id(~target=target_id, ~to_=new_value, exp),
    );
  };

/* Stuck results are compared too (formerly disabled, then restricted to
   values, for #2457): a stuck result keeps its residual environment, which
   incremental reuse must reproduce. */
let qcheck_incremental_matches_fresh_after_edit =
  QCheck.Test.make(
    ~name="Incremental eval agrees with fresh eval after a literal edit",
    ~count=2000,
    QCheck.pair(
      QCheck.nat_small,
      QCheck_Util.arb_exp(~minimal_idents=true, 30),
    ),
    ((seed, exp)) => {
      check_incremental_against_fresh_after_edit(
        ~literal_index=seed,
        ~testable=testable_core_exp,
        ~msg="Incremental eval and fresh eval agree",
        ~require_comparison=false,
        exp,
      );
      true;
    },
  );

/* Recursive lets, which random programs rarely contain, and which is where
   incremental reuse needs the most care: a recursive definition's own name
   is bound by its fixpoint, while every other name it reads must still be
   tracked (an outer variable, an outer binding it shadows, a module's
   recursive member). Each template's literals take distinctive values so
   that each edit lands on the literal meant; every comparison must happen. */
let recursive_templates = [
  (
    "a recursive function",
    "let f = fun n -> if n == 0 then {a} else f(n - 1) + {b} in f({c})",
  ),
  (
    "an outer variable read inside the recursion",
    "let k = {a} in let go = fun i -> if i == 0 then k else go(i - 1) in go({c}) + {b}",
  ),
  (
    "an outer variable read in the base case",
    "let outer = {a} in let go = fun i -> if i == 0 then outer + {b} else go(i - 1) in go({c})",
  ),
  (
    "a recursive name shadowing an outer binding",
    "let go = {a} in let go = fun i -> if i == 0 then {b} else go(i - 1) in go({c})",
  ),
  (
    "a recursive helper inside a recursive function",
    "let f = fun n -> let g = fun m -> if m == 0 then {a} else g(m - 1) + 1 in if n == 0 then g({b}) else f(n - 1) in f({c})",
  ),
  (
    "a module's recursive member",
    "module M = { let sum = fun n -> if n == 0 then {a} else n + sum(n - 1); let k = {b} } in M.sum({c}) + M.k",
  ),
];

let fill = (template: string, a: int, b: int, c: int): string =>
  List.fold_left(
    [("{a}", a), ("{b}", b), ("{c}", c)],
    ~init=template,
    ~f=(s, (hole, v)) =>
    Str.global_replace(Str.regexp_string(hole), string_of_int(v), s)
  );

let incremental_recursive_lets_tests =
  List.map(recursive_templates, ~f=((name, template)) =>
    test_case(
      "Incremental eval agrees with fresh eval after a literal edit: " ++ name,
      `Quick,
      () =>
      List.iter(
        [(17, 23, 3), (17, 5, 4), (41, 23, 4), (41, 5, 3)],
        ~f=((a, b, c)) => {
          let exp = parse_exp(fill(template, a, b, c));
          let lits = collect_int_lits(exp);
          List.iter([a, b, c], ~f=v =>
            switch (
              List.findi(lits, ~f=(_, (_, n)) =>
                Bigint.equal(n, Bigint.of_int(v))
              )
            ) {
            | Some((literal_index, _)) =>
              check_incremental_against_fresh_after_edit(
                ~literal_index,
                ~testable=testable_core_exp,
                ~msg=
                  Printf.sprintf(
                    "%s, editing %d: incremental and fresh agree",
                    fill(template, a, b, c),
                    v,
                  ),
                ~require_comparison=true,
                exp,
              )
            | None =>
              failf("no literal %d in %s", v, fill(template, a, b, c))
            }
          );
        },
      )
    )
  );

/* #2457: the edit is to `4`, and the program gets stuck on `let true = A`.
   The residual keeps `x`'s binding, which reuse must not lose. */
let incremental_literal_edit_stuck_result_test =
  test_case(
    "Incremental eval agrees with fresh eval on a stuck result after a literal edit",
    `Quick,
    () =>
    check_incremental_against_fresh_after_edit(
      ~literal_index=0,
      ~testable=testable_core_exp,
      ~msg="Incremental eval and fresh eval agree",
      ~require_comparison=true,
      parse_exp("let x = () in let _ = 4 in let true = A in x"),
    )
  );

/* The two results are the same, but a comparison of literals that takes NaN
   as unequal to itself, as IEEE equality does, reports a disagreement. */
let incremental_literal_edit_nan_test =
  test_case(
    "Incremental eval agrees with fresh eval beside a NaN after a literal edit",
    `Quick,
    () =>
    check_incremental_against_fresh_after_edit(
      ~literal_index=0,
      ~testable=testable_core_exp,
      ~msg="Incremental eval and fresh eval agree",
      ~require_comparison=true,
      parse_exp("(0, nan)"),
    )
  );

let rec finish_yielding = (~remaining_slices: int, evaluation) => {
  if (remaining_slices <= 0) {
    fail("Yielding evaluation did not complete");
  };
  switch (Evaluator.run_yielding_slice(~step_budget=1, evaluation)) {
  | EvaluationCompleted(value) => value
  | EvaluationYielded(evaluation) =>
    finish_yielding(~remaining_slices=remaining_slices - 1, evaluation)
  };
};

let rec finish_yielding_with_stream =
        (~remaining_slices: int, ~stream, evaluation) => {
  if (remaining_slices <= 0) {
    fail("Yielding evaluation did not complete");
  };
  switch (Evaluator.run_yielding_slice(~step_budget=1, evaluation)) {
  | EvaluationCompleted(value) =>
    let stream =
      IncrEval.add_stream(
        Evaluator.drain_streaming_outbox(evaluation).completed,
        stream,
      );
    (value, stream);
  | EvaluationYielded(evaluation) =>
    let stream =
      IncrEval.add_stream(
        Evaluator.drain_streaming_outbox(evaluation).completed,
        stream,
      );
    finish_yielding_with_stream(
      ~remaining_slices=remaining_slices - 1,
      ~stream,
      evaluation,
    );
  };
};

let yielding_evaluation_test =
  test_case(
    "Yielding evaluation resumes to the synchronous result",
    `Quick,
    () => {
      let (_, exp) =
        Statics.mk(
          CoreSettings.on,
          Builtins.ctx_init(Some(Int)),
          parse_exp("let x = 1 in let y = 2 in x + y"),
        );
      let (sync_exp, _) = Evaluator.evaluate(~env=Builtins.env_init, exp);
      let evaluation =
        Evaluator.start_yielding_evaluation(~env=Builtins.env_init, exp);
      let evaluation =
        switch (Evaluator.run_yielding_slice(~step_budget=1, evaluation)) {
        | EvaluationYielded(evaluation) => evaluation
        | EvaluationCompleted(_) =>
          fail("Expected yielding evaluation to yield with a one-step budget")
        };
      let (yielded_exp, _) =
        finish_yielding(~remaining_slices=1000, evaluation);
      check(dhexp_typ, "yielding evaluation result", sync_exp, yielded_exp);
    },
  );

let yielding_streaming_outbox_test =
  test_case(
    "Yielding evaluation streams completed incremental entries",
    `Quick,
    () => {
      let (info_map, exp) =
        Statics.mk(
          CoreSettings.on,
          Builtins.ctx_init(Some(Int)),
          parse_exp("let x = 1 in let y = x + 2 in y"),
        );
      let eval_info =
        EvalInfo.of_info_map(
          ~targets=Id.Map.empty,
          ~probe_all=false,
          ~pinned=None,
          info_map,
        );
      let evaluation =
        Evaluator.start_yielding_evaluation(
          ~eval_info,
          ~env=Builtins.env_init,
          exp,
        );
      let ((_, final_state), stream) =
        finish_yielding_with_stream(
          ~remaining_slices=1000,
          ~stream=IncrEval.empty,
          evaluation,
        );
      check(
        int,
        "streamed entry count matches final entries",
        Id.Map.length(final_state.incr_eval.entries),
        Id.Map.length(stream.entries),
      );
      check(
        bool,
        "every streamed id appears in final entries",
        true,
        Id.Map.for_alli(stream.entries, ~f=(~key as id, ~data as _) =>
          Id.Map.mem(final_state.incr_eval.entries, id)
        ),
      );
    },
  );

let rec yield_until_current = (~remaining_slices: int, evaluation) => {
  if (remaining_slices <= 0) {
    fail("Yielding evaluation did not produce a current outbox state");
  };
  switch (Evaluator.run_yielding_slice(~step_budget=1, evaluation)) {
  | EvaluationCompleted(_) =>
    fail("Expected yielding evaluation to yield before completion")
  | EvaluationYielded(evaluation) =>
    let outbox = Evaluator.drain_streaming_outbox(evaluation);
    switch (outbox.current) {
    | Some(_) => outbox
    | None =>
      yield_until_current(~remaining_slices=remaining_slices - 1, evaluation)
    };
  };
};

let yielding_streaming_current_state_test =
  test_case(
    "Yielding evaluation streams current partial state",
    `Quick,
    () => {
      let (info_map, exp) =
        Statics.mk(
          CoreSettings.on,
          Builtins.ctx_init(Some(Int)),
          parse_exp("let x = 1 + 2 in let y = x + 3 in y"),
        );
      let eval_info =
        EvalInfo.of_info_map(
          ~targets=Id.Map.empty,
          ~probe_all=false,
          ~pinned=None,
          info_map,
        );
      let evaluation =
        Evaluator.start_yielding_evaluation(
          ~eval_info,
          ~env=Builtins.env_init,
          exp,
        );
      let outbox = yield_until_current(~remaining_slices=1000, evaluation);
      switch (outbox.current) {
      | Some({ state, _ }) =>
        let collected = StreamCollector.collect_stream_state(outbox, exp);
        check(
          bool,
          "current state has dynamic work",
          true,
          state.step_count > 0,
        );
        check(
          bool,
          "collector includes current state",
          true,
          collected.step_count >= state.step_count,
        );
        check(
          bool,
          "current state does not recursively carry incr_eval",
          true,
          Id.Map.is_empty(state.incr_eval.entries),
        );
      | None => fail("Expected current outbox state")
      };
    },
  );

/* Regression: with probes off, stepped terms share Id.invalid (Exp.temp).
 * If outbox.current is keyed by that id, StreamCollector matches it against
 * its own walk temps and truncates — streamed test counts can go backwards
 * mid-run (e.g. 2 -> 1). current must stay keyed by a real program id. */
let rec check_streaming_tests_monotonic =
        (
          ~remaining_slices: int,
          ~prev_test_count: int,
          ~accumulated: IncrEval.outbox(EvaluatorState.t),
          ~eval_info,
          ~exp,
          evaluation,
        ) =>
  if (remaining_slices <= 0) {
    fail("Yielding evaluation did not complete");
  } else {
    switch (Evaluator.run_yielding_slice(~step_budget=1, evaluation)) {
    | EvaluationCompleted(_) =>
      let accumulated =
        IncrEval.merge_outbox(
          Evaluator.drain_streaming_outbox(evaluation),
          accumulated,
        );
      let collected = StreamCollector.collect_stream_state(accumulated, exp);
      List.length(TestMap.to_list(collected.tests));
    | EvaluationYielded(evaluation) =>
      let update = Evaluator.drain_streaming_outbox(evaluation);
      switch (update.current) {
      | Some({ id, _ }) =>
        check(
          bool,
          "current is never keyed by Id.invalid",
          false,
          Id.equal(id, Id.invalid),
        );
        check(
          bool,
          "current is keyed by a program id",
          true,
          Option.is_some(EvalInfo.find_opt(id, eval_info)),
        );
      | None => ()
      };
      let accumulated = IncrEval.merge_outbox(update, accumulated);
      let collected = StreamCollector.collect_stream_state(accumulated, exp);
      let test_count = List.length(TestMap.to_list(collected.tests));
      check(
        bool,
        "streamed test count is monotonic",
        true,
        test_count >= prev_test_count,
      );
      check_streaming_tests_monotonic(
        ~remaining_slices=remaining_slices - 1,
        ~prev_test_count=test_count,
        ~accumulated,
        ~eval_info,
        ~exp,
        evaluation,
      );
    };
  };

let yielding_streaming_current_id_invalid_race_test =
  test_case(
    "Stream collector current is not keyed by Id.invalid (probes off)",
    `Quick,
    () => {
      let (info_map, exp) =
        Statics.mk(
          CoreSettings.on,
          Builtins.ctx_init(Some(Int)),
          parse_exp(
            "test 1 == 1 end; test 2 == 2 end; test 3 == 3 end; test 4 == 4 end",
          ),
        );
      let eval_info =
        EvalInfo.of_info_map(
          ~targets=Id.Map.empty,
          ~probe_all=false,
          ~pinned=None,
          info_map,
        );
      let evaluation =
        Evaluator.start_yielding_evaluation(
          ~eval_info,
          ~env=Builtins.env_init,
          exp,
        );
      let final_count =
        check_streaming_tests_monotonic(
          ~remaining_slices=5000,
          ~prev_test_count=0,
          ~accumulated=IncrEval.empty_outbox,
          ~eval_info,
          ~exp,
          evaluation,
        );
      check(int, "all tests eventually stream", 4, final_count);
    },
  );

let tests = (
  "Evaluator.Properties",
  [
    yielding_evaluation_test,
    yielding_streaming_outbox_test,
    yielding_streaming_current_state_test,
    yielding_streaming_current_id_invalid_race_test,
    QCheck_alcotest.to_alcotest(qcheck_evaluator_does_not_crash_test),
    qcheck_stepper_confluence_disabled,
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Quick,
      qcheck_recursion_evaluator_stepper_test,
    ),
    QCheck_alcotest.to_alcotest(qcheck_pattern_equivalence_test),
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Quick,
      qcheck_cast_to_alias_test,
    ),
    pattern_equivalence_free_variable_test,
    pattern_equivalence_ill_kinded_test,
    pattern_equivalence_projection_test,
    pattern_equivalence_undecided_test,
    pattern_equivalence_repeated_label_test,
    pattern_equivalence_singleton_label_test,
    QCheck_alcotest.to_alcotest(qcheck_incremental_matches_fresh_after_edit),
    incremental_literal_edit_stuck_result_test,
    incremental_literal_edit_nan_test,
    /* It does not hold yet: `[(), []] .x` and `(_=?, ())` break it. */
    test_case("Preservation of types (disabled)", `Quick, () => {
      [@warning "-21"]
      {
        Alcotest.skip();
        ignore(QCheck_alcotest.to_alcotest(qcheck_preservation_test));
      }
    }),
  ]
  @ numbers_are_decided_once_tests
  @ incremental_recursive_lets_tests,
);
