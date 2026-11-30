/* The comparisons the evaluator properties make, for the properties and for
   the fixed counterexamples they found, which live with the feature they
   test: evaluator against stepper, incremental against fresh evaluation,
   one step keeping the type, and a value keeping its type. */

open Language;
open Test_Evaluator_Prelude;
open Alcotest;

let testable_core_exp =
  testable(
    Fmt.using(QCheck_Util.show_core_exp, Fmt.string),
    Equality.semantic.exp,
  );

/* For properties over generated terms: results compared with what each
   `proof_of` quotes erased (see QCheck_Util.erase_proof_props). */
let testable_core_exp_up_to_proofs =
  testable(Fmt.using(QCheck_Util.show_core_exp, Fmt.string), (a, b) =>
    Equality.semantic.exp(
      QCheck_Util.erase_proof_props_in_exp(a),
      QCheck_Util.erase_proof_props_in_exp(b),
    )
  );

/* Check that the evaluator and the stepper are consistent on `uexp`. A
   reduction that doesn't finish within the limit is skipped — or, with
   `require_comparison`, failed, so a fixed counterexample that stops reaching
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
  let elaborated_exp =
    require_comparison
      ? elaborate(uexp) : QCheck_Util.skip_alias_loop(() => elaborate(uexp));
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
  /* Only statics' known failure is let by, so that anything else either
     raises is a failure. */
  let eval = (~prev=?, eval_info, elab) =>
    eval_limited(~prev?, ~eval_info, ~step_limit, elab);
  let try_statics = exp =>
    try(Some(statics_and_elab(exp))) {
    | e when QCheck_Util.is_alias_loop(e) => None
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
          info_map_orig,
        );
      let info_slice_edit =
        EvalInfo.of_info_map(
          ~probe_all=CoreSettings.on.probe_all,
          ~targets=Id.Map.empty,
          info_map_edit,
        );
      /* Baseline run (no prev) of the original — its incr_eval becomes
       * the cache handed to the incremental run of the edited exp. */
      switch (eval(info_slice_orig, elab_orig)) {
      | StepLimitExceeded =>
        no_comparison("the unedited program did not evaluate to a result")
      | LimitedCompleted((_, state_before)) =>
        /* Edited evaluated two ways: incrementally (reusing the baseline's
         * cache) and from scratch (empty prev). These must agree. */
        let fresh = eval(info_slice_edit, elab_edit);
        let incr_eval_result =
          eval(~prev=state_before.incr_eval, info_slice_edit, elab_edit);
        switch (fresh, incr_eval_result) {
        | (LimitedCompleted((e_fresh, _)), LimitedCompleted((e_incr, _))) =>
          Option.iter(compared, ~f=incr);
          check(testable, msg, e_fresh, e_incr);
        /* Reusing a cache is no more work than evaluating from scratch. */
        | (LimitedCompleted(_), StepLimitExceeded) =>
          Alcotest.fail(
            msg
            ++ ": evaluated from scratch within the step limit, and not incrementally",
          )
        | (StepLimitExceeded, _) =>
          no_comparison(
            "the edited program did not evaluate to a result from scratch",
          )
        };
      };
    | _ => no_comparison("the program did not pass statics")
    };
  };
};

/* Small-step and big-step must agree. Takes a thunk so counterexamples with
   no surface syntax can be built as terms. */
let check_confluence = (~name, mk_uexp) =>
  test_case(
    name,
    `Quick,
    () => {
      let elab = elaborate(mk_uexp());
      switch (
        Evaluator.evaluate_and_limit(
          ~env=Builtins.env_init,
          ~step_limit=1000,
          elab,
        ),
        full_small_step_reduction(~step_limit=1000, elab),
      ) {
      | (LimitedCompleted((big, _)), LimitedCompleted((small, _))) =>
        check(testable_core_exp, "small step and big step agree", small, big)
      | _ =>
        fail("Expected both evaluators to complete within the step limit")
      };
    },
  );

let confluence_regression_test = (~name, src) =>
  check_confluence(~name, () => parse_exp(src));

/* Asserts only that evaluation does not raise. */
let check_evaluates = (~name, mk_uexp) =>
  test_case(
    name,
    `Quick,
    () => {
      let _ =
        Evaluator.evaluate_and_limit(
          ~env=Builtins.env_init,
          ~step_limit=10000,
          elaborate(mk_uexp()),
        );
      ();
    },
  );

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
    switch (Statics.Map.ty_of(next.annotation.ids |> List.hd_exn, statics')) {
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

/* The value `src` evaluates to re-checks at a type at least as precise as
   the program's. */
let keeps_its_type = (src: string) => {
  let uexp = parse_exp(src);
  let (statics, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), uexp);
  let ty = elaborated_type(statics, uexp);
  let result = evaluate(elab);
  let (statics', _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(None), result);
  check(
    bool,
    src ++ ": the value keeps the program's type",
    true,
    switch (Statics.Map.ty_of(Exp.rep_id(result), statics')) {
    | Some(ty') => Typ.is_more_precise(Ctx.empty, ty', ty)
    | None => false
    },
  );
};

let incremental_agrees = (~testable=testable_core_exp, ~literal_index, src) =>
  check_incremental_against_fresh_after_edit(
    ~literal_index,
    ~testable,
    ~msg=src ++ ": incremental and fresh agree",
    ~require_comparison=true,
    parse_exp(src),
  );
