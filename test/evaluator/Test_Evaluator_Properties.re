open Language;
open Test_Evaluator_Prelude;
open Alcotest;
open Poly;

/* For properties over generated terms: results compared with what each
   `proof_of` quotes erased (see QCheck_Util.erase_proof_props). */
let testable_core_exp_up_to_proofs =
  testable(Fmt.using(QCheck_Util.show_core_exp, Fmt.string), (a, b) =>
    Equality.semantic.exp(
      QCheck_Util.erase_proof_props_in_exp(a),
      QCheck_Util.erase_proof_props_in_exp(b),
    )
  );

let qcheck_evaluator_does_not_crash_test =
  QCheck.Test.make(
    ~name="Evaluator does not crash",
    ~count=1000,
    QCheck_Util.arb_exp_full(),
    exp => {
      /* Statics has a property of its own; here only its known failure is
         let by, so that a crash in evaluation, or a new one in statics, is
         one. */
      let elab = QCheck_Util.skip_alias_loop(() => elaborate(exp));
      switch (
        Evaluator.evaluate_and_limit(
          ~env=Builtins.env_init,
          ~step_limit=10000,
          elab,
        )
      ) {
      | LimitedCompleted(_)
      | StepLimitExceeded => true
      };
    },
  );

let qcheck_stepper_confluence =
  QCheck.Test.make(
    ~name="Evaluator and stepper are consistent",
    ~count=1000,
    QCheck_Util.arb_exp_full(),
    uexp => {
      check_evaluator_stepper_consistent(
        ~step_limit=100,
        ~testable=testable_core_exp_up_to_proofs,
        ~msg="Small step reduction and big step reduction are equal",
        ~require_comparison=false,
        uexp,
      );
      true;
    },
  );

/* The property skips a program whose reduction doesn't finish within its
   steps, so it means something only while most programs are compared. Of
   this fixed sample of what it generates, all but a few are. */
let stepper_consistency_sample = 300;
let stepper_consistency_min_compared = 285;
let stepper_consistency_compares_most =
  test_case(
    "Evaluator and stepper: most generated programs are compared",
    `Quick,
    () => {
      let terms =
        QCheck.Gen.generate(
          ~n=stepper_consistency_sample,
          ~rand=Stdlib.Random.State.make([|42|]),
          QCheck_Util.arb_exp_full().gen,
        );
      let compared =
        List.count(terms, ~f=uexp =>
          switch (elaborate(uexp)) {
          | exception e when QCheck_Util.is_alias_loop(e) => false
          | elaborated =>
            switch (
              evaluator_stepper_consistency(
                ~step_limit=100,
                ~testable=testable_core_exp_up_to_proofs,
                ~msg="Small step reduction and big step reduction are equal",
                elaborated,
              )
            ) {
            | Compared => true
            | NotFinished => false
            }
          }
        );
      check(
        bool,
        Printf.sprintf(
          "at least %d of %d programs compared (got %d)",
          stepper_consistency_min_compared,
          stepper_consistency_sample,
          compared,
        ),
        true,
        compared >= stepper_consistency_min_compared,
      );
    },
  );

/* Floors for three more properties that skip what they can't judge, each
   over a fixed sample of what the property generates. Most pairs count for
   pattern equivalence. The floors for the incremental property (few
   generated programs hold an `Int` literal to edit) and the gradual
   guarantee (many list programs bind nothing to annotate) are low: they only
   say that the generated half hasn't gone to nothing, and the templates
   beside them (recursive lets, labeled singletons) do the rest. */
let judged_sample = 1000;
let judged_terms = (arb: QCheck.arbitrary('a)): list('a) =>
  QCheck.Gen.generate(
    ~n=judged_sample,
    ~rand=Stdlib.Random.State.make([|42|]),
    arb.gen,
  );
let at_least = (name: string, floor: int, judged: int) =>
  check(
    bool,
    Printf.sprintf(
      "%s: at least %d of %d (got %d)",
      name,
      floor,
      judged_sample,
      judged,
    ),
    true,
    judged >= floor,
  );

/* `e : T` and `let x : T = e in x` evaluate to the same thing. The binder is a
   name the generator never produces (it only makes single letters), or it
   would capture a free `x` in `e`: a definition that mentions its own binder
   elaborates to a fixpoint. Only statics' alias loop skips the case. */
let pattern_equivalence_binder = "pe_bound";

/* Values compared up to leftover casts: `() : (rec o^o -> `y`)` and
   `() : `y`` are the same value under the same type, spelled differently. */
let pattern_equivalence_testable =
  testable(
    Fmt.using(QCheck_Util.show_core_exp, Fmt.string),
    Equality.(
      equality({
        ...syntactic_settings,
        ignore_parens: true,
        ignore_function_names: true,
        ignore_function_types: true,
        ignore_unknown_provenance: true,
        ignore_explicit_unlabelling: true,
        ignore_ascriptions: true,
        ignore_list_types: true,
      })
    ).
      exp,
  );

/* Carved out of pattern equivalence: a one-tuple type `(_=T)`. On a `let`'s
   pattern it lifts the pattern into a labeled one-field value's label, and
   as an ascription on the value it doesn't, so the two forms give different
   values (pinned by pattern_equivalence_unlabeled_one_tuple_pin, which goes
   red when they agree). */
let has_unlabeled_one_tuple = (ty: Typ.t): bool => {
  let found = ref(false);
  let _ =
    Typ.map_term(
      ~f_typ=
        (continue, t: Typ.t) => {
          switch (t.term) {
          | Prod([{term: TupLabel({term: ExplicitNonlabel, _}, _), _}]) =>
            found := true
          /* Looks for one shape: no other type is a one-tuple. */
          | _ => ()
          };
          continue(t);
        },
      ty,
    );
  found^;
};

/* How two programs that should evaluate alike compare. Two finished
   results are compared whether or not they are values, up to leftover
   ascriptions (pattern_equivalence_testable): a stuck result keeps its
   casts wherever evaluation stopped, which differs between the two forms
   (`o^o : (x=?)` against `(x=o^o)`) without either being wrong. */
type equivalence =
  | Same
  | BothOverLimit
  | Different(Exp.t, Exp.t)
  | OneStuck
  | OneOverLimit;

let evaluate_alike = (first: Exp.t, second: Exp.t): equivalence => {
  let run = (e: Exp.t) =>
    Evaluator.evaluate_and_limit(
      ~env=Builtins.env_init,
      ~step_limit=10000,
      elaborate(e),
    );
  switch (run(first), run(second)) {
  | (LimitedCompleted((first, _)), LimitedCompleted((second, _))) =>
    if (ValueChecker.is_value(first) != ValueChecker.is_value(second)) {
      OneStuck;
    } else if (Alcotest.equal(pattern_equivalence_testable, first, second)) {
      Same;
    } else {
      Different(first, second);
    }
  | (StepLimitExceeded, StepLimitExceeded) => BothOverLimit
  | (LimitedCompleted(_), StepLimitExceeded)
  | (StepLimitExceeded, LimitedCompleted(_)) => OneOverLimit
  };
};

/* `e : T` against `let x : T = e in x`. */
let pattern_equivalence_forms_alike = (uexp: Exp.t, typ: Typ.t): equivalence => {
  IdTagged.FreshGrammar.(
    Exp.(
      evaluate_alike(
        asc(uexp, typ),
        let_(
          Pat.asc(Pat.var(pattern_equivalence_binder), typ),
          uexp,
          var(pattern_equivalence_binder),
        ),
      )
    )
  );
};

let pattern_equivalence_arb =
  QCheck.pair(QCheck_Util.arb_exp_full(), QCheck_Util.arb_typ_full());

let pattern_equivalence_compares_some =
  test_case(
    "Pattern equivalence: some generated programs are compared", `Quick, () =>
    at_least(
      "pairs whose two forms both finish and are compared",
      850,
      List.count(judged_terms(pattern_equivalence_arb), ~f=((uexp, typ)) =>
        !has_unlabeled_one_tuple(typ)
        && (
          switch (pattern_equivalence_forms_alike(uexp, typ)) {
          | Same => true
          | BothOverLimit
          | Different(_)
          | OneStuck
          | OneOverLimit => false
          | exception e when QCheck_Util.is_alias_loop(e) => false
          }
        )
      ),
    )
  );

let qcheck_pattern_equivalence_test =
  QCheck.Test.make(
    ~name="Pattern equivalence",
    ~count=1000,
    pattern_equivalence_arb,
    ((uexp, typ)) => {
      QCheck.assume(!has_unlabeled_one_tuple(typ));
      switch (
        QCheck_Util.skip_alias_loop(() =>
          pattern_equivalence_forms_alike(uexp, typ)
        )
      ) {
      | Same
      | BothOverLimit => true
      | Different(first, second) =>
        Alcotest.check(
          pattern_equivalence_testable,
          "Evaluated expressions are equal",
          first,
          second,
        );
        true;
      | OneStuck =>
        QCheck.Test.fail_report(
          "One evaluation finished as a value, the other stuck",
        )
      | OneOverLimit =>
        QCheck.Test.fail_report(
          "One of the evaluations exceeded the step limit",
        )
      };
    },
  );

/* The same comparison over every pairing of these values and types: the
   ones where the rules for a one-field tuple decide the outcome (which
   label a field takes, whether a lone value is lifted into one). The two
   forms agree on all but the cells listed, which are the carve-out's
   (has_unlabeled_one_tuple): a labeled field at a `_=` one-tuple type
   whose field type is unknown. A change to those rules shows here as the
   cells it moves. */
let pattern_equivalence_grid =
  test_case(
    "Pattern equivalence over one-field tuples",
    `Quick,
    () => {
      let values = ["1", "(_=1)", "(a=1)", "(b=1)", "(_=1, 2)", "(a=1, _=2)"];
      let types = [
        "Int",
        "?",
        "(_=Int)",
        "(a=Int)",
        "(_=?)",
        "(a=?)",
        "(_=Int, Int)",
        "(a=Int, Int)",
        "(a=Int, b=Int)",
      ];
      let differing =
        List.concat_map(values, ~f=value =>
          List.filter_map(
            types,
            ~f=typ => {
              let ascribed = Printf.sprintf("%s : %s", value, typ);
              switch (
                evaluate_alike(
                  parse_exp(ascribed),
                  parse_exp(
                    Printf.sprintf("let p : %s = %s in p", typ, value),
                  ),
                )
              ) {
              | Same
              | BothOverLimit => None
              | Different(_) => Some(ascribed ++ ": different values")
              | OneStuck => Some(ascribed ++ ": one is stuck")
              | OneOverLimit => Some(ascribed ++ ": one doesn't finish")
              };
            },
          )
        );
      check(
        list(string),
        "the cells where the two forms differ",
        [
          "(a=1) : (_=?): different values",
          "(b=1) : (_=?): different values",
        ],
        differing,
      );
    },
  );

// Taking a step should result in a consistent type that is more precise than the original type
let qcheck_preservation_test =
  QCheck.Test.make(
    ~name="Preservation of types",
    ~count=1000,
    QCheck_Util.arb_exp_full(),
    uexp => {
    switch (
      {
        let (elab, ty) =
          QCheck_Util.skip_alias_loop(() => {
            let (statics, elab) =
              Statics.mk(
                CoreSettings.on,
                Builtins.ctx_init(Some(Int)),
                uexp,
              );
            (elab, elaborated_type(statics, uexp));
          });
        let stepped = single_step(elab);
        (stepped, ty);
      }
    ) {
    | (Some(next), orig_ty) =>
      /* `next` is already elaborated: re-check with no ambient
         mode, as CachedStatics does, or `Operators.replace_*` turns
         a Float negation back into an Int one. */
      switch (
        QCheck_Util.skip_alias_loop(() => {
          let (statics, _) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(None), next);
          Statics.Map.ty_of(next.annotation.ids |> List.hd_exn, statics);
        })
      ) {
      | Some(ty) =>
        Typ.is_more_precise(
          Ctx.empty,
          QCheck_Util.erase_proof_props(ty),
          QCheck_Util.erase_proof_props(orig_ty),
        )
          ? true
          : Alcotest.fail(
              "Preservation failed: original type "
              ++ Typ.show(orig_ty)
              ++ " is not more precise than stepped type "
              ++ Typ.show(ty),
            )
      | _ => Alcotest.fail("No type information found for stepped expression")
      }
    | (None, _) => true // If we can't take a step, we don't have to check preservation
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
 * to edit (nothing to test), a program that hits the step limit evaluated
 * from scratch, and statics' alias loop (QCheck_Util.is_alias_loop). */

let incremental_arb =
  QCheck.pair(QCheck.small_nat, QCheck_Util.arb_exp_full());

let incremental_compares_some =
  test_case(
    "Incremental eval: some generated programs are compared",
    `Quick,
    () => {
      let compared = ref(0);
      List.iter(judged_terms(incremental_arb), ~f=((seed, exp)) =>
        Test_Evaluator_Incremental.check_incremental_against_fresh_after_edit(
          ~literal_index=seed,
          ~compared,
          ~testable=testable_core_exp,
          ~msg="Incremental eval and fresh eval agree",
          ~require_comparison=false,
          exp,
        )
      );
      at_least("programs with an edited literal compared", 60, compared^);
    },
  );

let qcheck_incremental_matches_fresh_after_edit =
  QCheck.Test.make(
    ~name="Incremental eval agrees with fresh eval after a literal edit",
    ~count=2000,
    incremental_arb,
    ((seed, exp)) => {
      Test_Evaluator_Incremental.check_incremental_against_fresh_after_edit(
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
          let lits = Test_Evaluator_Incremental.collect_int_lits(exp);
          List.iter([a, b, c], ~f=v =>
            switch (
              List.findi(lits, ~f=(_, (_, n)) =>
                Bigint.equal(n, Bigint.of_int(v))
              )
            ) {
            | Some((literal_index, _)) =>
              Test_Evaluator_Incremental.check_incremental_against_fresh_after_edit(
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

/* The gradual guarantee: annotating some of a well-typed program's
   bindings with `?` doesn't change the value it evaluates to. A `?` hides a
   type that statics would have acted on, such as lifting a value into a
   one-field labeled type, so evaluation has to act on it instead. A program
   that doesn't finish as a value is not judged. */
let with_unknown_annotations = (seed: int, e: Exp.t): Exp.t => {
  let st = Stdlib.Random.State.make([|seed|]);
  let loosen = (p: Pat.t): Pat.t =>
    Stdlib.Random.State.bool(st)
      ? Pat.fresh(Asc(p, Typ.fresh(Unknown(Hole(EmptyHole))))) : p;
  Exp.map_term(
    ~f_exp=
      (continue, e) => {
        let e = continue(e);
        switch (e.term) {
        | Let(p, def, body) => {
            ...e,
            term: Let(loosen(p), def, body),
          }
        | Fun(p, body, ty, name) => {
            ...e,
            term: Fun(loosen(p), body, ty, name),
          }
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | DynamicErrorHole(_)
        | Deferral(_)
        | Undefined
        | Atom(_)
        | DrvQuote(_)
        | ListLit(_)
        | Constructor(_)
        | TypFun(_)
        | Tuple(_)
        | Label(_)
        | ExplicitNonlabel
        | TupLabel(_)
        | Dot(_)
        | LivelitName(_)
        | Var(_)
        | Theorem(_)
        | ProofObject(_)
        | Forall(_)
        | FixF(_)
        | TyAlias(_)
        | Use(_)
        | Ap(_)
        | TypAp(_)
        | DeferredAp(_)
        | If(_)
        | Seq(_)
        | Test(_)
        | HintedTest(_)
        | Filter(_)
        | Closure(_)
        | Parens(_)
        | Projector(_)
        | Cons(_)
        | ListConcat(_)
        | UnOp(_)
        | BinOp(_)
        | BuiltinFun(_)
        | Match(_)
        | TupleExtension(_)
        | Asc(_)
        | Module(_)
        | ModuleExp(_) => e
        };
      },
    e,
  );
};

/* What became of a program put to the gradual guarantee. Only a program
   with no static error that finishes as a value is judged, and the
   judgment says something only if a binding did get its `?`. */
type gradual_case =
  | IllTyped
  | NotAValue
  | Unchanged
  | Compared;

let gradual_guarantee_case = ((uexp: Exp.t, seed: int)): gradual_case => {
  let loosened = with_unknown_annotations(seed, uexp);
  let well_typed = e =>
    switch (Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), e)) {
    | (info_map, _) => List.is_empty(Statics.Map.error_ids(info_map))
    | exception e when QCheck_Util.is_alias_loop(e) => false
    };
  let run = (~step_limit, e) =>
    Evaluator.evaluate_and_limit(
      ~env=Builtins.env_init,
      ~step_limit,
      elaborate(e),
    );
  if (!(well_typed(uexp) && well_typed(loosened))) {
    IllTyped;
  } else {
    switch (run(~step_limit=10000, uexp)) {
    | LimitedCompleted((value, _)) when ValueChecker.is_value(value) =>
      /* the annotated program has its casts to do as well: ten times the
         room, so that only one that really doesn't finish fails */
      switch (run(~step_limit=100000, loosened)) {
      | LimitedCompleted((loosened_value, _)) =>
        Alcotest.check(
          pattern_equivalence_testable,
          "Annotated with ?, the program evaluates to the same value",
          value,
          loosened_value,
        );
        Exp.fast_equal(uexp, loosened) ? Unchanged : Compared;
      | StepLimitExceeded =>
        QCheck.Test.fail_report("Annotated with ?, the program didn't finish")
      }
    | LimitedCompleted(_)
    | StepLimitExceeded => NotAValue
    };
  };
};

/* The programs the guarantee is put to are made to have no static error
   and to finish as a value (the full generator makes one with a binding
   to annotate about once in a thousand, so it isn't used here): one that
   doesn't is a broken generator, not a case to skip. */
let gradual_guarantee_holds = (src: string, seed: int): bool =>
  switch (gradual_guarantee_case((parse_exp(src), seed))) {
  | Compared
  | Unchanged => true
  | IllTyped => QCheck.Test.fail_reportf("%s has a static error", src)
  | NotAValue => QCheck.Test.fail_reportf("%s doesn't finish as a value", src)
  };

/* Generated programs rarely give a one-field labeled type a value to lift,
   which is where a `?` hides the type statics lifts by. These do: a value
   of each kind meets `(a=…)` as an annotation, a pattern or a cast, and
   the program uses the field (calling it, if it is a function), since a
   record stuck inside a closure only shows when it is used. */
let qcheck_gradual_guarantee_labeled_singletons = {
  let values = [
    ("1", "Int", Fn.id),
    ({|"s"|}, "String", Fn.id),
    ("true", "Bool", Fn.id),
    ("[1]", "[Int]", Fn.id),
    ("(1, 2)", "(Int, Int)", Fn.id),
    ("(b=1)", "(b=Int)", Fn.id),
    ("(a=1)", "Int", Fn.id),
    ("fun z -> z + 1", "Int -> Int", f => f ++ "(1)"),
  ];
  let forms = [
    ((v, t, use)) =>
      "let v = " ++ v ++ " in let r : (a=" ++ t ++ ") = v in " ++ use("r.a"),
    ((v, t, use)) =>
      "let v = "
      ++ v
      ++ " in let r : (a="
      ++ t
      ++ ") = v in case r | (a=g) => "
      ++ use("g")
      ++ " end",
    ((v, _, use)) => "let v = " ++ v ++ " in let (a=x) = v in " ++ use("x"),
    ((v, t, use)) =>
      "let v = " ++ v ++ " in " ++ use("(v : (a=" ++ t ++ ")).a"),
    ((v, _, use)) =>
      "let f = fun y -> let (a=x) = y in " ++ use("x") ++ " in f(" ++ v ++ ")",
    /* the last rule is for `(b=1)`: a rule passes a record under another
       label on */
    ((v, _, use)) =>
      "let f = fun y -> case y | (a=x) => "
      ++ use("x")
      ++ " | _ => 0 end in f("
      ++ v
      ++ ")",
  ];
  QCheck.Test.make(
    ~name="Annotating bindings with ? keeps the value: labeled singletons",
    ~count=500,
    QCheck.make(
      ~print=
        ((src, seed)) => src ++ " (seed " ++ Int.to_string(seed) ++ ")",
      QCheck.Gen.(
        map3(
          (form, value, seed) => (form(value), seed),
          oneofl(forms),
          oneofl(values),
          small_nat,
        )
      ),
    ),
    ((src, seed)) =>
    gradual_guarantee_holds(src, seed)
  );
};

/* Pattern equivalence differs on this, so it is carved out
   (has_unlabeled_one_tuple). `a` is a type variable nothing binds. As the
   type of a `let`'s pattern, the one-tuple type `(_=a)` lets the pattern be
   lifted into the value's label, so `p` is bound to the field's value; as
   an ascription on the value it is not, and the value is left as it is.
   TODO: decide which of the two a one-tuple type should do at a labeled
   one-field value. */
let pattern_equivalence_unlabeled_one_tuple_pin =
  test_case(
    "A `_=` one-tuple type on a pattern lifts into the value's label",
    `Quick,
    () => {
      let result = (src: string) =>
        switch (
          Evaluator.evaluate_and_limit(
            ~env=Builtins.env_init,
            ~step_limit=10000,
            elaborate(parse_exp(src)),
          )
        ) {
        | LimitedCompleted((value, _)) => Some(value)
        | StepLimitExceeded => None
        };
      /* The ascription leaves the value as it is; the pattern binds the
         field's value, under the pattern's type. */
      check(
        option(string),
        "(x=A) : (_=a)",
        Some("(x=A)"),
        Option.map(result("(x=A) : (_=a)"), ~f=QCheck_Util.show_core_exp),
      );
      check(
        option(string),
        "let p : (_=a) = (x=A) in p",
        Some("A:(_=(a))"),
        Option.map(
          result("let p : (_=a) = (x=A) in p"),
          ~f=QCheck_Util.show_core_exp,
        ),
      );
    },
  );

/* Why `proof_object` and `proof_of` aren't generated, and why properties
   that compare types erase what a `proof_of` quotes
   (QCheck_Util.erase_proof_props): the type `proof_of y end` escapes the
   binder of `y`, and the step that substitutes `y` changes it to
   `proof_of 1 end`, which is compared by expression equality.
   TODO(#2753): flip once proofs are separated from expressions. */
let preservation_proof_of_pin =
  test_case(
    "A step changes what a proof's type quotes",
    `Quick,
    () => {
      let uexp = parse_exp("let y = 1 in proof_object y end");
      let (statics, elab) =
        Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), uexp);
      let orig_ty = elaborated_type(statics, uexp);
      switch (single_step(elab)) {
      | None => fail("expected a step")
      | Some(next) =>
        let (statics', _) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(None), next);
        switch (Statics.Map.ty_of(Exp.rep_id(next), statics')) {
        | None => fail("no type for the stepped term")
        | Some(ty) =>
          check(
            bool,
            "the stepped type is at least as precise",
            false,
            Typ.is_more_precise(Ctx.empty, ty, orig_ty),
          )
        };
      };
    },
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
      | Some({state, _}) =>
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
      | Some({id, _}) =>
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

/* A list keeps its type through every step, even once it has no elements
   left to show it. The generator writes programs that build lists and take
   them apart: literals, casts, cons, concatenation, matching a cons and
   keeping the tail, projecting a field from a list of records, and `range`. */
module ListTypes = {
  let gen_digit = QCheck.Gen.map(string_of_int, QCheck.Gen.int_bound(9));

  let rec gen_ints = (depth: int): QCheck.Gen.t(string) => {
    let leaf =
      QCheck.Gen.oneof([
        QCheck.Gen.return("[]"),
        QCheck.Gen.return("([] : [Int])"),
        QCheck.Gen.map(n => "[" ++ n ++ "]", gen_digit),
        QCheck.Gen.map2(
          (a, b) => "[" ++ a ++ ", " ++ b ++ "]",
          gen_digit,
          gen_digit,
        ),
        QCheck.Gen.map2(
          (a, b) => "range(" ++ a ++ ", " ++ b ++ ")",
          gen_digit,
          gen_digit,
        ),
      ]);
    if (depth <= 0) {
      leaf;
    } else {
      let sub = gen_ints(depth - 1);
      QCheck.Gen.frequency([
        (2, leaf),
        (
          1,
          QCheck.Gen.map2(
            (n, l) => "(" ++ n ++ " :: " ++ l ++ ")",
            gen_digit,
            sub,
          ),
        ),
        (
          1,
          QCheck.Gen.map2((a, b) => "(" ++ a ++ " @ " ++ b ++ ")", sub, sub),
        ),
        (1, QCheck.Gen.map(l => "(" ++ l ++ " : [Int])", sub)),
        (
          2,
          QCheck.Gen.map(
            l => "(case " ++ l ++ " | x :: xs => xs | [] => [] end)",
            sub,
          ),
        ),
        (
          1,
          QCheck.Gen.map(
            l =>
              "(let tl : [Int] -> [Int] = fun l -> case l | _ :: rest => rest | [] => [] end in tl("
              ++ l
              ++ "))",
            sub,
          ),
        ),
        (1, QCheck.Gen.map(l => "(" ++ l ++ ").a", gen_records(depth - 1))),
      ]);
    };
  }
  and gen_records = (depth: int): QCheck.Gen.t(string) => {
    let record =
      QCheck.Gen.map2(
        (a, b) => "(a=" ++ a ++ ", b=" ++ b ++ ")",
        gen_digit,
        gen_digit,
      );
    let leaf =
      QCheck.Gen.oneof([
        QCheck.Gen.return("([] : [(a=Int, b=Int)])"),
        QCheck.Gen.map(r => "[" ++ r ++ "]", record),
      ]);
    if (depth <= 0) {
      leaf;
    } else {
      let sub = gen_records(depth - 1);
      QCheck.Gen.frequency([
        (2, leaf),
        (
          1,
          QCheck.Gen.map2((a, b) => "(" ++ a ++ " @ " ++ b ++ ")", sub, sub),
        ),
        (
          1,
          QCheck.Gen.map(
            l => "(case " ++ l ++ " | x :: xs => xs | [] => [] end)",
            sub,
          ),
        ),
      ]);
    };
  };

  /* Each step's type is at least as precise as the program's. */
  let unpreserved = (src: string): option(string) => {
    let uexp = parse_exp(src);
    let (statics, elab) =
      Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), uexp);
    /* The generator makes well-typed programs that finish. */
    if (!List.is_empty(Statics.Map.error_ids(statics))) {
      Some("the generated program has a static error: " ++ src);
    } else {
      let orig_ty = elaborated_type(statics, uexp);
      let rec go = (steps, e) =>
        if (steps > 200) {
          Some("the generated program takes more than 200 steps: " ++ src);
        } else {
          switch (single_step(e)) {
          | None => None
          | Some(next) =>
            let (statics', _) =
              Statics.mk(CoreSettings.on, Builtins.ctx_init(None), next);
            switch (Statics.Map.ty_of(Exp.rep_id(next), statics')) {
            | Some(ty) when Typ.is_more_precise(Ctx.empty, ty, orig_ty) =>
              go(steps + 1, next)
            | ty =>
              Some(
                Printf.sprintf(
                  "step %d: %s : %s, from %s",
                  steps + 1,
                  QCheck_Util.show_core_exp(next),
                  Option.value_map(
                    ~default="none",
                    ~f=QCheck_Util.show_core_typ,
                    ty,
                  ),
                  QCheck_Util.show_core_typ(orig_ty),
                ),
              )
            };
          };
        };
      go(0, elab);
    };
  };

  let property =
    QCheck.Test.make(
      ~name="A list keeps its type through every step",
      ~count=500,
      QCheck.make(~print=s => s, gen_ints(3)),
      src =>
      switch (unpreserved(src)) {
      | None => true
      | Some(msg) => QCheck.Test.fail_report(msg)
      }
    );

  /* The same programs put to the gradual guarantee: they are well typed,
     finish, and bind a function under a type (`let tl : [Int] -> [Int] =
     fun l -> …`), so a `?` on a binder has casts on lists to hide. */
  let arb_with_seed =
    QCheck.pair(QCheck.make(~print=s => s, gen_ints(3)), QCheck.small_nat);

  let gradual_guarantee =
    QCheck.Test.make(
      ~name="Annotating bindings with ? keeps the value: list programs",
      ~count=500,
      arb_with_seed,
      ((src, seed)) =>
      gradual_guarantee_holds(src, seed)
    );

  let gradual_guarantee_compares_some =
    test_case(
      "Annotating bindings with ?: some list programs get an annotation",
      `Quick,
      () =>
      at_least(
        "programs compared with a binding annotated",
        120,
        List.count(judged_terms(arb_with_seed), ~f=((src, seed)) =>
          switch (gradual_guarantee_case((parse_exp(src), seed))) {
          | Compared => true
          | IllTyped
          | NotAValue
          | Unchanged => false
          }
        ),
      )
    );
};

let tests = (
  "Evaluator.Properties",
  [
    yielding_evaluation_test,
    yielding_streaming_outbox_test,
    yielding_streaming_current_state_test,
    yielding_streaming_current_id_invalid_race_test,
    QCheck_alcotest.to_alcotest(qcheck_evaluator_does_not_crash_test),
    QCheck_alcotest.to_alcotest(qcheck_stepper_confluence),
    stepper_consistency_compares_most,
    QCheck_alcotest.to_alcotest(qcheck_pattern_equivalence_test),
    QCheck_alcotest.to_alcotest(ListTypes.gradual_guarantee),
    ListTypes.gradual_guarantee_compares_some,
    QCheck_alcotest.to_alcotest(qcheck_gradual_guarantee_labeled_singletons),
    QCheck_alcotest.to_alcotest(qcheck_incremental_matches_fresh_after_edit),
    QCheck_alcotest.to_alcotest(qcheck_preservation_test),
    QCheck_alcotest.to_alcotest(ListTypes.property),
    pattern_equivalence_unlabeled_one_tuple_pin,
    pattern_equivalence_grid,
    pattern_equivalence_compares_some,
    incremental_compares_some,
    preservation_proof_of_pin,
  ]
  @ incremental_recursive_lets_tests,
);
