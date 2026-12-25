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

let qcheck_pattern_equivalence_test =
  QCheck.Test.make(
    ~name="Pattern equivalence",
    ~count=1000,
    QCheck.pair(
      QCheck_Util.arb_exp(~minimal_idents=true, 40),
      QCheck_Util.arb_typ(~minimal_idents=true, 10),
    ),
    ((e, typ)) => {
      check_pattern_equivalence(~require_comparison=false, e, typ);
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

// Taking a step should result in a consistent type that is more precise than the original type
[@warning "-52"]
let qcheck_preservation_test =
  QCheck.Test.make(
    ~name="Preservation of types",
    ~count=10000,
    QCheck_Util.arb_exp(~minimal_idents=true, 10),
    uexp => {
    switch (
      switch (
        {
          let (statics, elab) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), uexp);
          let ty = elaborated_type(statics, uexp);
          let stepped = single_step(elab);
          (stepped, ty);
        }
      ) {
      | (Some(next), orig_ty) =>
        switch (
          {
            let (statics, _) =
              Statics.mk(
                CoreSettings.on,
                Builtins.ctx_init(Some(Int)),
                next,
              );
            Statics.Map.ty_of(next.annotation.ids |> List.hd_exn, statics);
          }
        ) {
        | Some(ty) =>
          Typ.is_more_precise(Ctx.empty, ty, orig_ty)
            ? true
            : Alcotest.fail(
                "Preservation failed: original type "
                ++ Typ.show(orig_ty)
                ++ " is not more precise than stepped type "
                ++ Typ.show(ty),
              )
        | _ =>
          Alcotest.fail("No type information found for stepped expression")
        }
      | (None, _) => true // If we can't take a step, we don't have to check preservation
      }
    ) {
    | ret => ret
    | exception (Invalid_argument("List.fold_left2")) // https://github.com/hazelgrove/hazel/issues/1673
    | exception Stack_overflow => true // Known issue with some expressions that cause infinite recursion in the stepper
    }
  });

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

/* Check that incremental eval and fresh eval agree on `exp` with one of its int
   literals bumped by one — `literal_index`, taken modulo how many there are.
   Skips and `require_comparison` as above. */
let check_incremental_against_fresh_after_edit =
    (
      ~step_limit: int=10000,
      ~compared: option(ref(int))=?,
      ~literal_index: int,
      ~testable: testable(Exp.t),
      ~msg: string,
      ~require_comparison: bool,
      exp: Exp.t,
    )
    : unit => {
  let no_comparison = reason =>
    if (require_comparison) {
      failf(
        "%s, so nothing was compared; re-minimize the counterexample",
        reason,
      );
    };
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
  let try_statics = exp =>
    try(Some(statics_and_elab(exp))) {
    | _ => None
    };
  switch (collect_int_lits(exp)) {
  | [] => no_comparison("the program has no int literal to edit")
  | lits =>
    let (target_id, old_value) =
      List.nth_exn(lits, literal_index mod List.length(lits));
    /* +1 keeps the type fixed, so the edit typechecks the same as the
     * original while still changing the value at `target_id`. */
    let new_value = Bigint.(old_value + of_int(1));
    let edited =
      replace_int_lit_by_id(~target=target_id, ~to_=new_value, exp);
    switch (try_statics(exp), try_statics(edited)) {
    | (Some((info_map_orig, elab_orig)), Some((info_map_edit, elab_edit))) =>
      let info_slice_orig =
        EvalInfo.of_info_map(
          ~probe_all=CoreSettings.on.probe_all,
          ~targets=Id.Map.empty,
          ~pinned=None,
          info_map_orig,
        );
      let info_slice_edit =
        EvalInfo.of_info_map(
          ~probe_all=CoreSettings.on.probe_all,
          ~targets=Id.Map.empty,
          ~pinned=None,
          info_map_edit,
        );
      /* Baseline run (no prev) of the original — its incr_eval becomes
       * the cache handed to the incremental run of the edited exp. */
      switch (try_eval(info_slice_orig, elab_orig)) {
      | None
      | Some(StepLimitExceeded) =>
        no_comparison("the unedited program did not evaluate to a result")
      | Some(LimitedCompleted((_, state_before))) =>
        /* Edited evaluated two ways: incrementally (reusing the baseline's
         * cache) and from scratch (empty prev). These must agree. */
        let fresh = try_eval(info_slice_edit, elab_edit);
        let incr_eval_result =
          try_eval(~prev=state_before.incr_eval, info_slice_edit, elab_edit);
        switch (fresh, incr_eval_result) {
        | (
            Some(LimitedCompleted((e_fresh, _))),
            Some(LimitedCompleted((e_incr, _))),
          ) =>
          Option.iter(compared, ~f=incr);
          check(testable, msg, e_fresh, e_incr);
        | _ =>
          no_comparison(
            "the edited program did not evaluate to a result both ways",
          )
        };
      };
    | _ => no_comparison("the program did not pass statics")
    };
  };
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

/* Runs in a row, each with the cache of the run before it, against runs from
   scratch: the samples are the same, the run's word for the pinned call
   included (Sample.mk_pinned). Before each run one thing changes. The pin stays
   over an edit, also over one that takes its call away. */
type pin_step =
  | Pin(int)
  | Unpin
  | Bump_literal(int)
  /* One of the pinned calls typed anew, which is another one. Not where all is
     probed: a result kept from before has its samples in the call as it was. */
  | Retype_call(int);

/* with calls inside definitions, which a cached definition can hide */
let pin_templates =
  recursive_templates
  @ [
    (
      "a call beneath another",
      "let h = fun z -> z * {a} in let f = fun x -> h(x) + {b} in let r = f({c}) in let s = h({b}) in r + s",
    ),
    (
      "a call in a library function's",
      "let k = {b} in let d = fun x -> x * {a} in let r = map([1, {c}], fun n -> 1 + d(n)) in (k, r)",
    ),
    (
      "a call that is made or not",
      "let k = {a} in let f = fun x -> x + {b} in let r = if k == 2 then f({c}) else 0 in let s = f(1) in r + s",
    ),
  ];

let retype = (id: Id.t, exp: Exp.t): Exp.t => {
  let f_exp = (continue, e: Exp.t): Exp.t =>
    continue(Id.equal(Exp.rep_id(e), id) ? Exp.fresh(e.term) : e);
  TermBase.Exp.map_term(~f_exp, exp);
};

/* Every expression that the user wrote; elaboration makes others, with ids that
   are new each time, as for the tuple that closes a module. */
let targets_of = (exp: Exp.t): Sample.targets => {
  let targets = ref(Sample.no_targets);
  let f_exp = (continue, e: Exp.t): Exp.t => {
    targets :=
      Id.Map.set(
        targets^,
        ~key=Exp.rep_id(e),
        ~data=Sample.empty_capture_spec,
      );
    continue(e);
  };
  ignore(TermBase.Exp.map_term(~f_exp, exp));
  targets^;
};

let check_runs_with_pins =
    (~probe_all: bool, exp: Exp.t, steps: list(pin_step)): unit => {
  let run = (~prev=?, ~probe_all, ~pinned, exp, (info_map, elab)) => {
    let targets = probe_all ? targets_of(exp) : Sample.no_targets;
    let eval_info =
      EvalInfo.of_info_map(~probe_all, ~targets, ~pinned, info_map);
    switch (eval_limited(~prev?, ~eval_info, ~step_limit=10000, elab)) {
    | LimitedCompleted((_, state)) => Some(state)
    | StepLimitExceeded => None
    };
  };
  let calls_of = (exp, program) =>
    run(~probe_all=true, ~pinned=None, exp, program)
    |> Option.value_map(~default=[], ~f=state =>
         Id.Map.data(EvaluatorState.get_probes(state))
         |> List.concat
         |> List.filter_map(~f=Sample.call_of)
         |> List.map(~f=CallStack.ids_of_stack)
       );
  let samples = state =>
    EvaluatorState.get_probes(state)
    |> Id.Map.to_alist
    |> List.map(~f=((id, samples)) =>
         (
           Id.show(id),
           List.map(samples, ~f=(s: Sample.t) =>
             Printf.sprintf(
               "%s %s in %s",
               Sample.show_origin(s.origin),
               QCheck_Util.show_core_exp(s.value),
               List.map(CallStack.ids_of_stack(s.call_stack), ~f=Id.show)
               |> String.concat(~sep=" "),
             )
           ),
         )
       );
  let nth = (l, n) => List.nth(l, n mod max(1, List.length(l)));
  let rec go = (~prev=?, ~pinned, exp, steps) =>
    switch (steps) {
    | [] => ()
    | [step, ...steps] =>
      let (exp, pinned) =
        switch (step) {
        | Pin(n) => (exp, nth(calls_of(exp, statics_and_elab(exp)), n))
        | Unpin => (exp, None)
        | Bump_literal(n) =>
          let (target, value) =
            Option.value_exn(nth(collect_int_lits(exp), n));
          let to_ = Bigint.(value + of_int(1));
          (replace_int_lit_by_id(~target, ~to_, exp), pinned);
        | Retype_call(n) =>
          let call = nth(Option.value(pinned, ~default=[]), n);
          (
            Option.fold(call, ~init=exp, ~f=(exp, id) => retype(id, exp)),
            pinned,
          );
        };
      let program = statics_and_elab(exp);
      switch (
        run(~probe_all, ~pinned, exp, program),
        run(~prev?, ~probe_all, ~pinned, exp, program),
      ) {
      | (Some(fresh), Some(incremental)) =>
        check(
          list(pair(string, list(string))),
          "the samples of a run from scratch",
          samples(fresh),
          samples(incremental),
        );
        go(~prev=incremental.incr_eval, ~pinned, exp, steps);
      /* an edit can make a recursion endless */
      | (None, _)
      | (_, None) => ()
      };
    };
  go(~pinned=None, exp, steps);
};

let incremental_matches_fresh_under_a_pin = {
  open QCheck.Gen;
  let index = int_range(0, 999);
  let pin = map(n => Pin(n), index);
  let step = (~probe_all) =>
    oneof([
      pin,
      return(Unpin),
      map(n => Bump_literal(n), index),
      map(n => probe_all ? Bump_literal(n) : Retype_call(n), index),
    ]);
  let literal = int_range(1, 3);
  let program =
    map(
      (((_, template), (a, b, c))) => fill(template, a, b, c),
      pair(oneof_list(pin_templates), triple(literal, literal, literal)),
    );
  let show_step =
    fun
    | Pin(n) => Printf.sprintf("pin call %d", n)
    | Unpin => "unpin"
    | Bump_literal(n) => Printf.sprintf("bump literal %d", n)
    | Retype_call(n) => Printf.sprintf("type pinned call %d anew", n);
  QuickAndSlow.law(
    ~quick=8,
    ~count=500,
    "Incremental eval has the samples of fresh eval, whatever is pinned",
    QCheck.make(
      ~print=
        ((src, probe_all, steps)) =>
          Printf.sprintf(
            "%s\n%s: %s",
            src,
            probe_all ? "all probed" : "no probes",
            String.concat(~sep="; ", List.map(steps, ~f=show_step)),
          ),
      ~shrink=QCheck.Shrink.(triple(nil, nil, list)),
      bind(bool, probe_all =>
        triple(
          program,
          return(probe_all),
          map(
            ((first, rest)) => [Unpin, first, ...rest],
            pair(pin, list_size(int_range(1, 4), step(~probe_all))),
          ),
        )
      ),
    ),
    ((src, probe_all, steps)) => {
      check_runs_with_pins(~probe_all, parse_exp(src), steps);
      true;
    },
  );
};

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
      parse_exp("{ let x = (); let _ = 4; let true = A }"),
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
          ~probe_all=CoreSettings.on.probe_all,
          ~targets=Id.Map.empty,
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
          ~probe_all=CoreSettings.on.probe_all,
          ~targets=Id.Map.empty,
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
      TestMap.count(collected.tests);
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
      let test_count = TestMap.count(collected.tests);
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
          ~probe_all=false,
          ~targets=Id.Map.empty,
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
    /* Preservation does not currently hold: stepping can produce a type that
       is not more precise than the original. */
    test_case("Preservation of types (disabled)", `Quick, () => {
      [@warning "-21"]
      {
        Alcotest.skip();
        ignore(QCheck_alcotest.to_alcotest(qcheck_preservation_test));
      }
    }),
  ]
  @ incremental_recursive_lets_tests
  @ incremental_matches_fresh_under_a_pin,
);
