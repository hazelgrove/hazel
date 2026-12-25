open Alcotest;
open Language;

module UG = Grammar.UnitGrammar;

/* Expectations are written in plain names, and statics names each type
   binding by its site, so results are compared as written. */
let testable_exp =
    (~ignore_constructor_types=false, ~ignore_dynamic_errors=false, ()) => {
  let equal =
    Equality.(
      equality({
        ...syntactic_settings,
        type_alpha: true,
        ignore_parens: true,
        ignore_function_names: true,
        ignore_function_types: true,
        ignore_unknown_provenance: true,
        ignore_explicit_unlabelling: true,
        ignore_dynamic_errors,
        ignore_constructor_types,
        ignore_list_types: true,
      })
    ).
      exp;
  testable(Fmt.using(Exp.show, Fmt.string), (a, b) =>
    equal(TyVar_Util.exp_as_written(a), TyVar_Util.exp_as_written(b))
  );
};
let evaluate = unevaluated => {
  let (result, _) = Evaluator.evaluate(~env=Builtins.env_init, unevaluated);
  result;
};
let dhexp_typ = testable_exp();

let evaluation_test =
    (
      ~ignore_constructor_types=?,
      ~ignore_dynamic_errors=?,
      msg,
      expected,
      unevaluated,
    ) =>
  check(
    testable_exp(~ignore_constructor_types?, ~ignore_dynamic_errors?, ()),
    msg,
    expected,
    evaluate(unevaluated),
  );

let parse_exp = (s: string) => {
  switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
  | Some(e) => e
  | None => Alcotest.fail("Failed to parse expression: " ++ s)
  };
};

/* Build probe capture targets from a zipper's refractors: the union of the
 * manual and ephemeral probe ids, each paired with the refs visible at that
 * probe (refs_in for expressions, bound_in for patterns). */
let targets_of_zipper =
    (z: Haz3lcore.Zipper.t, info_map: Statics.Map.t): Sample.targets => {
  /* Extract probe IDs directly from zipper's refractors.
   * Map values to unit since we only need the IDs as keys. */
  let probe_ids =
    Id.Map.merge_skewed(
      Id.Map.map(Id.Map.of_list(z.refractors.manuals), ~f=_ => ()),
      Id.Map.map(z.refractors.multis.ephemerals, ~f=_ => ()),
      ~combine=(~key as _, _, _) =>
      ()
    );
  /* Build targets from probe_ids, computing refs for each */
  Id.Map.fold(
    probe_ids,
    ~init=Id.Map.empty,
    ~f=(~key as id, ~data as (), acc) => {
      let refs =
        switch (Statics.Map.lookup_exp(id, info_map)) {
        | Some(_) => Statics.Map.refs_in(info_map, id)
        | None =>
          switch (Statics.Map.lookup_pat(id, info_map)) {
          | Some(_) => Statics.Map.bound_in(info_map, id)
          | None => []
          }
        };
      let spec: Sample.capture_spec = { refs: refs };
      Id.Map.set(acc, ~key=id, ~data=spec);
    },
  );
};

/* Parse code with probes (^^probe syntax), elaborate it, and build targets */
let parse_with_probes =
    (s: string): (Exp.t, Exp.t, Statics.Map.t, Sample.targets) => {
  switch (Haz3lcore.Parser.to_zipper(~root=Exp, s)) {
  | None => Alcotest.fail("Failed to parse expression: " ++ s)
  | Some(z) =>
    let make_term_result = Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp);
    let term = make_term_result.term;
    /* Build statics map for refs lookup and evaluation */
    let (info_map, elaborated) =
      Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
    let targets = targets_of_zipper(z, info_map);
    (term, elaborated, info_map, targets);
  };
};

let elaborate = u => {
  let (_, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), u);
  elab;
};

let elaborated_type = (info_map: Statics.Map.t, exp: Exp.t): Typ.t =>
  switch (Statics.Map.lookup_exp(Exp.rep_id(exp), info_map)) {
  | Some({ ana, elab_syn_ty, ctx, _ }) =>
    Typ.match_synswitch(ana, elab_syn_ty)
    |> Typ.normalize(ctx)
    |> Typ.all_ids_temp
  | None =>
    Alcotest.fail(
      "Preservation check failed: No type information found for expression",
    )
  };

(exp, probes) => (
  {
    term: exp,
    annotation: probes,
  }:
    Grammar.pat_t(list(Grammar.exp_t(unit)))
);
let parse_and_evaluate = (s: string) => evaluate(elaborate(parse_exp(s)));

let parse_and_evaluate_test =
    (
      ~msg: option(string)=?,
      ~ignore_constructor_types=?,
      ~ignore_dynamic_errors=?,
      expected: string,
      actual: string,
    ) =>
  evaluation_test(
    ~ignore_constructor_types?,
    ~ignore_dynamic_errors?,
    Option.value(~default=expected ++ " == " ++ actual, msg),
    parse_exp(expected),
    elaborate(parse_exp(actual)),
  );

let equal_limited_result =
    (lr1: Evaluator.limited_result, lr2: Evaluator.limited_result) =>
  switch (lr1, lr2) {
  | (LimitedCompleted((exp1, _)), LimitedCompleted((exp2, _))) =>
    Exp.equal(exp1, exp2)
  | (StepLimitExceeded, StepLimitExceeded) => true
  | _ => false
  };

let step_limited =
  testable(
    Fmt.using(Evaluator.show_limited_result, Fmt.string),
    equal_limited_result,
  );
let single_step = (exp: Exp.t) => {
  let step =
    EvaluatorStep.get_status(
      ~settings=CoreSettings.on,
      exp,
      Environment.empty,
    );
  switch (step) {
  | AutoStep(step) => EvaluatorStep.take_step(step)
  | AvailableSteps([step, ..._]) => EvaluatorStep.take_step(step)
  | AvailableSteps([]) => None
  };
};

/* Preservation as the property checks it: one step, the stepped term
   re-checked with no ambient mode, its type at least as precise. */
let one_step_preserves = (src: string) => {
  let uexp = parse_exp(src);
  let (statics, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), uexp);
  let orig_ty = elaborated_type(statics, uexp);
  switch (single_step(elab)) {
  | None => fail(src ++ ": expected a step")
  | Some(next) =>
    let (statics', _) =
      Statics.mk(CoreSettings.on, Builtins.ctx_init(None), next);
    switch (Statics.Map.ty_of(Exp.rep_id(next), statics')) {
    | None => fail(src ++ ": no type for the stepped term")
    | Some(ty) =>
      check(
        bool,
        src
        ++ ": "
        ++ QCheck_Util.show_core_typ(ty)
        ++ " (after a step) is at least as precise as "
        ++ QCheck_Util.show_core_typ(orig_ty),
        true,
        Typ.is_more_precise(Ctx.empty, ty, orig_ty),
      )
    };
  };
};

let full_small_step_reduction =
    (~step_limit=1000, exp: TermBase.exp_t): Evaluator.limited_result => {
  let rec go = (~steps_counter=0, exp: TermBase.exp_t): option(Exp.t) =>
    if (steps_counter > step_limit) {
      None;
    } else {
      switch (single_step(exp)) {
      | Some(new_exp) => go(~steps_counter=steps_counter + 1, new_exp)
      | None => Some(exp)
      };
    };

  switch (go(~steps_counter=0, exp)) {
  | None => StepLimitExceeded
  | Some(new_exp) => LimitedCompleted((new_exp, EvaluatorState.empty))
  };
};

let full_preservation_test = (uexp: TermBase.exp_t): unit => {
  let (statics, elaborated) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), uexp);
  let ty = elaborated_type(statics, uexp);

  let (evaluated, _) =
    Evaluator.evaluate(~env=Builtins.env_init, elaborated);
  let (new_statics, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), evaluated);

  let new_ty =
    switch (
      Statics.Map.ty_of(evaluated.annotation.ids |> List.hd_exn, new_statics)
    ) {
    | Some(ty) => ty
    | None =>
      Alcotest.fail(
        "Preservation check failed: No type information found for evaluated expression",
      )
    };

  if (Typ.is_consistent(Ctx.empty, new_ty, ty)) {
    ();
  } else {
    Alcotest.fail(
      "Preservation check failed: "
      ++ Typ.show(ty)
      ++ " !~ "
      ++ Typ.show(new_ty),
    );
  };
};

/* Printed with function bodies and ascriptions shown. */
let printed_with_ascriptions = (exp: Language.Exp.t): string =>
  Haz3lcore.ExpToSegment.(
    exp_to_segment(
      ~settings={
        ...
          Settings.of_core(
            ~inline=true,
            ~fold_fn_bodies=`NoFold,
            Language.CoreSettings.off,
          ),
        show_ascriptions: true,
      },
      exp,
    )
  )
  |> EditingPrelude.print_seg;
let testable_core_exp =
  testable(
    Fmt.using(QCheck_Util.show_core_exp, Fmt.string),
    Equality.semantic.exp,
  );

/* Check that the evaluator and the stepper are consistent on `uexp`. A
   reduction that doesn't finish within the limit is skipped — or, with
   `require_comparison`, failed, so a test on a fixed term that stops reaching
   the comparison says so instead of passing. Anything either raises is a
   failure, statics' known one aside.

   `step_limit` counts the stepper's steps. The evaluator counts trampoline
   operations, of which a step takes a hundred or so (`(fun x -> x + 1)(1)`
   is about 95): at the stepper's own limit it gave up on a quarter of
   generated programs, the ones that compute the most. */
type consistency =
  | Compared
  | NotFinished;

let evaluator_stepper_consistency =
    (
      ~step_limit: int,
      ~testable: testable(Exp.t),
      ~msg: string,
      elaborated_exp: Exp.t,
    )
    : consistency => {
  let evaluator_limit = 1000 * step_limit;
  switch (
    Evaluator.evaluate_and_limit(
      ~env=Builtins.env_init,
      ~step_limit=evaluator_limit,
      elaborated_exp,
    ),
    full_small_step_reduction(~step_limit, elaborated_exp),
  ) {
  | (LimitedCompleted((bigstep_exp, _)), LimitedCompleted(smallstep_exp)) =>
    check(testable, msg, fst(smallstep_exp), bigstep_exp);
    Compared;
  /* The stepper finished within its steps, and the evaluator didn't within
     ten times the operations they come to. */
  | (StepLimitExceeded, LimitedCompleted(_)) =>
    failf(
      "the stepper finished within %d steps and the evaluator did not finish within %d operations",
      step_limit,
      evaluator_limit,
    )
  | (_, StepLimitExceeded) => NotFinished
  };
};

let check_evaluator_stepper_consistent =
    (
      ~step_limit: int,
      ~testable: testable(Exp.t),
      ~msg: string,
      ~require_comparison: bool,
      uexp: Exp.t,
    )
    : unit => {
  let elaborated_exp = elaborate(uexp);
  switch (
    evaluator_stepper_consistency(
      ~step_limit,
      ~testable,
      ~msg,
      elaborated_exp,
    )
  ) {
  | Compared => ()
  | NotFinished =>
    if (require_comparison) {
      failf(
        "reduction did not terminate within %d steps, so nothing was compared; re-minimize the counterexample",
        step_limit,
      );
    }
  };
};

let stepper_agrees = (~testable=testable_core_exp, src: string) =>
  check_evaluator_stepper_consistent(
    ~step_limit=1000,
    ~testable,
    ~msg=src ++ ": small step and big step agree",
    ~require_comparison=true,
    parse_exp(src),
  );

let evaluates_to_type = (src: string, expected: Typ.term) => {
  let result = parse_and_evaluate(src);
  let (statics, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(None), result);
  check(
    option(
      testable(
        Fmt.using(QCheck_Util.show_core_typ, Fmt.string),
        Typ.fast_equal,
      ),
    ),
    src ++ ": the value's type",
    Some(Typ.fresh(expected)),
    Statics.Map.ty_of(Exp.rep_id(result), statics),
  );
};
