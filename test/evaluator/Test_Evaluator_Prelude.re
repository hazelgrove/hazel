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
      ~error=?,
      ~ignore_constructor_types=?,
      ~ignore_dynamic_errors=?,
      msg,
      expected,
      unevaluated,
    ) =>
  check(
    testable_exp(~ignore_constructor_types?, ~ignore_dynamic_errors?, ()),
    msg,
    switch (error) {
    | None => expected
    | Some(reason) =>
      IdTagged.FreshGrammar.Exp.dynamic_error_hole(expected, reason)
    },
    evaluate(unevaluated),
  );

let parse_exp = AtOnce.exp;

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
      let spec: Sample.capture_spec = {
        refs,
        full: false,
      };
      Id.Map.set(acc, ~key=id, ~data=spec);
    },
  );
};

/* What is probed in a run: every expression and pattern, or none but those
   with a probe of their own */
type probes = {
  all: bool,
  own: list(Id.t),
};
let no_probes = {
  all: false,
  own: [],
};

let probe_ids = (probes: probes): Id.Map.t(unit) =>
  Id.Map.of_list(List.map(probes.own, ~f=id => (id, ())));

/* Statics and elaboration of a term with these probes */
let statics_with_probes =
    (~check_entries=true, probes: probes, term: Exp.t)
    : (Statics.Map.t, Exp.t) => {
  if (check_entries) {
    ProgramEntries.check_in_full_run(term);
  };
  Statics.mk(
    ~probe_ids=probe_ids(probes),
    CoreSettings.on,
    Builtins.ctx_init(Some(Int)),
    term,
  );
};

/* The eval info of `term` with these probes, as the editor makes it, from
   statics_with_probes */
let eval_info_with_probes =
    (probes: probes, term: Exp.t, info_map: Statics.Map.t): EvalInfo.t => {
  let targets =
    Haz3lcore.CachedStatics.compute_targets(
      ~probe_all=probes.all,
      ~term,
      ~info_map,
      ~probe_ids=probe_ids(probes),
    );
  EvalInfo.of_info_map(~probe_all=probes.all, ~targets, info_map);
};

/* The ids of the expressions and patterns in `term`. Inserted terms
   have ids of their own, which may differ between runs. */
let written_ids = (term: Exp.t): Id.Set.t => {
  let ids = ref(Id.Set.empty);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          ids := List.fold(IdTagged.ids(e), ~init=ids^, ~f=Id.Set.add);
          continue(e);
        },
      ~f_pat=
        (continue, p) => {
          ids := List.fold(IdTagged.ids(p), ~init=ids^, ~f=Id.Set.add);
          continue(p);
        },
      ~f_mpat=
        (continue, p) => {
          ids := List.fold(IdTagged.ids(p), ~init=ids^, ~f=Id.Set.add);
          continue(p);
        },
      term,
    );
  ids^;
};

/* The bodies of the closures and fixpoints in `e`, without the environments */
let rec shown = (e: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_exp=
      (continue, e: Exp.t) =>
        switch (e.term) {
        | Closure(_, body) => shown(body)
        | FixF(p, body, Some(_)) =>
          continue({
            ...e,
            term: FixF(p, body, None),
          })
        /* Whatever other forms there are, only these two
           carry an environment. */
        | _ => continue(e)
        },
    e,
  );

/* Whether two values are the same, and the names whose values in functions have
   differed so far, which `shown` leaves out */
type value_comparison = {
  equal: (Exp.t, Exp.t) => bool,
  held: ref(String.Set.t),
};
let value_comparison =
    (
      ~ignore_unknown_provenance=Equality.semantic_settings.
                                   ignore_unknown_provenance,
      (),
    )
    : value_comparison => {
  /* What each name in `resolved` stands for: an environment and a name in it */
  let read = Stdlib.Hashtbl.create(256);
  /* `e` without environments, where each name that a function reads from one says
     from which: that of the closest closure around it. Substitution knows which
     names are free, and gets for each its new name. */
  let resolved = (e: Exp.t): Exp.t => {
    let names_in = (env, body: Exp.t): Environment.t(Exp.t) =>
      switch (env) {
      | Environment.Empty => env
      | E({ id, _ })
      | Fact({ id, _ }) =>
        Exp.free_vars(body)
        |> List.filter(~f=x => Option.is_some(Environment.lookup(env, x)))
        |> List.map(~f=x => {
             let name = x ++ "@" ++ Id.to_string(id);
             Stdlib.Hashtbl.replace(read, name, (env, x));
             (x, Exp.fresh(Var(name)));
           })
        |> Environment.of_list
      };
    Exp.map_term(
      ~f_exp=
        (continue, e: Exp.t) =>
          switch (e.term) {
          | Closure(env, body) =>
            continue({
              ...e,
              term: Closure(names_in(env, body), body),
            })
          | FixF(p, body, Some(env)) =>
            continue({
              ...e,
              term: FixF(p, body, Some(names_in(env, e))),
            })
          /* The names that a derivation quotes, as variables beside it: only
             those are compared by what they stand for. */
          | DrvQuote(drv, sort) =>
            let names = DrvTermBase.Any.quoted_names(drv);
            let unnamed =
              DrvTermBase.Any.map_quoted(_ => DrvTermBase.Name("$"), drv);
            IdTagged.FreshGrammar.Exp.(
              tuple([
                {
                  ...e,
                  term: DrvQuote(unnamed, sort),
                },
                ...List.map(names, ~f=x => var(x)),
              ])
            );
          /* As in `shown` */
          | _ => continue(e)
          },
      e,
    )
    |> Substitution.in_exp(Environment.empty);
  };
  /* Only what a function reads is compared, not all that is in scope, and a name
     in two environments once: closures in an environment have their own, and
     the time would be exponential in the depth of closures in closures. */
  let compared = Stdlib.Hashtbl.create(256);
  /* The names with different values in functions, which `shown` leaves out */
  let held = ref(String.Set.empty);
  let rec equal_exp = (e1: Exp.t, e2: Exp.t): bool =>
    phys_equal(e1, e2)
    || Equality.(
         equality({
           ...semantic_settings,
           ignore_unknown_provenance,
           free_var_handler: Some((_, x, e2) => equal_free(x, e2)),
         })
       ).
         exp(
         resolved(e1),
         resolved(e2),
       )
  /* Two names that are free in the values as they are resolved */
  and equal_free = (name1: string, e2: Exp.t) =>
    switch (e2.term) {
    | Var(name2) =>
      String.equal(name1, name2)
      || (
        switch (
          Stdlib.Hashtbl.find_opt(read, name1),
          Stdlib.Hashtbl.find_opt(read, name2),
        ) {
        | (Some((env1, x1)), Some((env2, x2))) =>
          String.equal(x1, x2)
          && equal_in((name1, env1), (name2, env2), x1)
        /* One of them has no value. */
        | (Some((_, x)), None)
        | (None, Some((_, x))) =>
          held := Set.add(held^, x);
          false;
        | (None, None) => false
        }
      )
    /* Only a name is the same as one that is free. */
    | _ => false
    }
  and equal_in = ((name1, env1), (name2, env2), x) =>
    switch (Stdlib.Hashtbl.find_opt(compared, (name1, name2))) {
    | Some(same) => same
    | None =>
      let same =
        Option.equal(
          equal_exp,
          Environment.lookup(env1, x),
          Environment.lookup(env2, x),
        );
      Stdlib.Hashtbl.replace(compared, (name1, name2), same);
      if (!same) {
        held := Set.add(held^, x);
      };
      same;
    };
  {
    equal: equal_exp,
    held,
  };
};

/* Checks that two runs of the program have the same samples: at each probe, the
   same values from the same calls and definitions with the same bindings,
   in the same order.
   Not the times and the numbers of steps, which tell runs apart. Nor the id
   of a call, definition or binding outside the program's `written_ids`. */
let check_same_samples =
    (
      msg: string,
      ids: Id.Set.t,
      expected: Sample.Map.t,
      received: Sample.Map.t,
    )
    : unit => {
  let same_site = (a, b) =>
    Id.equal(a, b) || !Id.Set.mem(ids, a) && !Id.Set.mem(ids, b);
  /* A probe links to the definition even when the call itself stayed put. */
  let equal_call = (c1: CallStack.frame, c2: CallStack.frame) =>
    same_site(c1.id, c2.id)
    && Option.equal(same_site, c1.fn_def_id, c2.fn_def_id);
  let { equal: equal_exp, held } = value_comparison();
  let equal_value = (v1: CallStack.elided_value, v2: CallStack.elided_value) =>
    switch (v1, v2) {
    | (Opaque, Opaque) => true
    | (Val(e1), Val(e2)) => equal_exp(e1, e2)
    | (Opaque, Val(_))
    | (Val(_), Opaque) => false
    };
  let equal_binding = (b1: Binding.t, b2: Binding.t) =>
    Binding.equal(b1, b2)
    || String.equal(b1.name, b2.name)
    && !Id.Set.mem(ids, b1.id)
    && !Id.Set.mem(ids, b2.id);
  let equal_entry = (e1: Sample.Env.entry, e2: Sample.Env.entry) =>
    equal_binding(e1.binding, e2.binding) && equal_value(e1.value, e2.value);
  /* What of two samples is not the same */
  let differences = (s1: Sample.t, s2: Sample.t): list(string) =>
    List.filter_map(
      [
        ("call and definition", Option.equal(equal_call, s1.frame, s2.frame)),
        ("call stack", List.equal(equal_call, s1.call_stack, s2.call_stack)),
        ("value", equal_exp(s1.value, s2.value)),
        ("argument", Option.equal(equal_value, s1.args, s2.args)),
        ("bindings", List.equal(equal_entry, s1.env, s2.env)),
      ],
      ~f=((part, same)) =>
      same ? None : Some(part)
    );
  let show = samples =>
    List.map(samples, ~f=(s: Sample.t) =>
      QCheck_Util.show_core_exp(shown(s.value))
    )
    |> String.concat(~sep="; ");
  let samples_at = (map: Sample.Map.t, id) =>
    Option.value(Id.Map.find(map, id), ~default=[]);
  List.iter(
    Id.Map.keys(
      Id.Map.merge_skewed(expected, received, ~combine=(~key as _, a, _) =>
        a
      ),
    ),
    ~f=id => {
      let expected = samples_at(expected, id);
      let received = samples_at(received, id);
      let different =
        switch (List.map2(expected, received, ~f=differences)) {
        | Ok(differences) => List.concat(differences)
        | Unequal_lengths => ["number of samples"]
        };
      if (!List.is_empty(different)) {
        Alcotest.failf(
          "%s: at a probe the %s is not the same\nexpected: %s\nreceived: %s\ndifferent in functions: %s",
          msg,
          String.concat(~sep=", ", different),
          show(expected),
          show(received),
          String.concat(~sep=", ", Set.to_list(held^)),
        );
      };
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

let get_probes_map = (code: string): Id.Map.t(list(Sample.t)) => {
  let (_term, elaborated, _info_map, targets) = parse_with_probes(code);
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=EvalInfo.of_targets(targets),
      ~env=Builtins.env_init,
      elaborated,
    );
  EvaluatorState.get_probes(state);
};

let get_all_samples = (code: string): list(Sample.t) =>
  get_probes_map(code) |> Id.Map.to_alist |> List.concat_map(~f=snd);

let elaborate = u => {
  ProgramEntries.check_in_full_run(u);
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
      ~error=?,
      ~msg: option(string)=?,
      ~ignore_constructor_types=?,
      ~ignore_dynamic_errors=?,
      expected: string,
      actual: string,
    ) =>
  evaluation_test(
    ~error?,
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

/* A program that goes wrong for a reason that is known. It is what a random law
   leaves out, so when it is repaired the law can have it too. */
let known_fault = (name: string, is_repaired: unit => bool) =>
  test_case("Known fault: " ++ name, `Quick, () =>
    if (is_repaired()) {
      fail("repaired: test the right result here, and let the laws draw it");
    }
  );

let regression = (name, holds) =>
  test_case(name, `Quick, () => check(bool, name, true, holds()));

let step_limited =
  testable(
    Fmt.using(Evaluator.show_limited_result, Fmt.string),
    equal_limited_result,
  );
/* A reproducible path through the steps offered by the editor.
   Count how often it takes an alternative to the first step. */
let choose_step = (seed, others) => {
  let state = Stdlib.Random.State.make([|seed|]);
  steps =>
    if (List.is_empty(steps)) {
      None;
    } else {
      let n = Stdlib.Random.State.int(state, List.length(steps));
      if (n > 0) {
        incr(others);
      };
      List.nth(steps, n);
    };
};

/* `choose` takes one of the steps that are offered. */
let single_step = (~choose=List.hd, exp: Exp.t) => {
  let step =
    EvaluatorStep.get_status(
      ~settings=CoreSettings.on,
      exp,
      Environment.empty,
    );
  switch (step) {
  | AutoStep(step) => EvaluatorStep.take_step(step)
  | AvailableSteps(steps) =>
    Option.bind(choose(steps), ~f=EvaluatorStep.take_step)
  };
};

/* The type of a program and, when it takes a step, the type of what the step
   makes of it. That is checked with no use mode: it is elaborated already, and
   the kinds of its numbers are decided. */
let types_over_a_step = (uexp: Exp.t): option((Typ.t, Typ.t)) => {
  let (statics, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), uexp);
  let before = elaborated_type(statics, uexp);
  single_step(elab)
  |> Option.map(~f=next => {
       let (statics, _) =
         Statics.mk(CoreSettings.on, Builtins.ctx_init(None), next);
       switch (Statics.Map.ty_of(Exp.rep_id(next), statics)) {
       | Some(after) => (before, after)
       | None =>
         fail("no type for the stepped " ++ QCheck_Util.show_core_exp(next))
       };
     });
};

/* A step makes a type no less precise. */
let check_preserved = (~program: string, (before, after): (Typ.t, Typ.t)) =>
  check(
    bool,
    program
    ++ ": "
    ++ QCheck_Util.show_core_typ(after)
    ++ " (after a step) is at least as precise as "
    ++ QCheck_Util.show_core_typ(before),
    true,
    Typ.is_more_precise(Ctx.empty, after, before),
  );

let one_step_preserves = (program: string) =>
  switch (types_over_a_step(parse_exp(program))) {
  | None => fail(program ++ ": expected a step")
  | Some(types) => check_preserved(~program, types)
  };

/* Whether `exp` has more than `limit` expressions in it, going no further. */
let is_larger_than = (limit: int, exp: Exp.t): bool => {
  let found = ref(0);
  let f_exp = (continue, e) => {
    incr(found);
    found^ > limit ? e : continue(e);
  };
  ignore(Exp.map_term(~f_exp, exp));
  found^ > limit;
};

/* A term larger than `max_size` counts as too many steps: one that doubles
   with every few of them fills the memory long before their limit. */
let full_small_step_reduction =
    (~step_limit=1000, ~max_size=?, ~choose=?, exp: TermBase.exp_t)
    : Evaluator.limited_result => {
  let is_too_large = exp =>
    Option.exists(max_size, ~f=is_larger_than(_, exp));
  let rec go = (~steps_counter=0, exp: TermBase.exp_t): option(Exp.t) =>
    if (steps_counter > step_limit || is_too_large(exp)) {
      None;
    } else {
      switch (single_step(~choose?, exp)) {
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
let printed_in = (ctx, exp: Language.Exp.t): string =>
  Haz3lcore.ExpToSegment.(
    exp_to_segment(
      ~ctx,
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
let printed_with_ascriptions =
  printed_in(Haz3lcore.ExpToSegment.in_scope_everywhere);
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

/* Load a registered slide with its probes and run its assertions. */
let slide_tests_pass = (~check_slide=(_, _) => (), name: string) =>
  test_case(
    name ++ " slide passes all its tests",
    `Quick,
    () => {
      let slide =
        List.Assoc.find_exn(
          Docslides.Slides.all_slides,
          name,
          ~equal=String.equal,
        );
      let z =
        Haz3lcore.PersistentZipper.from_backup_text(
          slide.backup_text,
          ~root=Exp,
        );
      let statics =
        Haz3lcore.CachedStatics.init(
          ~settings=CoreSettings.on,
          ~is_dynamic_term=false,
          ~root=Exp,
          ~stitch=Fn.id,
          z,
        );
      let (_, state) =
        Evaluator.evaluate(
          ~eval_info=EvalInfo.of_targets(statics.targets),
          ~env=Builtins.env_init,
          statics.elaborated,
        );
      check_slide(slide.backup_text, EvaluatorState.get_probes(state));
      let results = TestResults.mk_results(EvaluatorState.get_tests(state));
      check(bool, "has tests", true, results.total > 0);
      check(
        int,
        TestResults.test_summary_str(results),
        results.total,
        results.passing,
      );
    },
  );
