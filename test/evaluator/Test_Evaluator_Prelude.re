open Alcotest;
open Language;

module UG = Grammar.UnitGrammar;

let testable_exp =
    (~ignore_constructor_types=false, ~ignore_dynamic_errors=false, ()) =>
  testable(
    Fmt.using(Exp.show, Fmt.string),
    Equality.(
      equality({
        ...syntactic_settings,
        ignore_parens: true,
        ignore_function_names: true,
        ignore_function_types: true,
        ignore_unknown_provenance: true,
        ignore_explicit_unlabelling: true,
        ignore_dynamic_errors,
        ignore_constructor_types,
      })
    ).
      exp,
  );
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
      ~settings={
        ...CoreSettings.on,
        probe_all: probes.all,
      },
      ~term,
      ~info_map,
      ~probe_ids=probe_ids(probes),
    );
  EvalInfo.of_info_map(~probe_all=probes.all, ~targets, info_map);
};

/* The ids that `term` has, of its expressions and patterns. Elaboration gives a
   new one, at each run, to what it puts into the tuple of one labeled entry, and
   a reused result has the one of the run before. */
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
let value_comparison = (): value_comparison => {
  /* What each name in `resolved` stands for: an environment and a name in it */
  let read = Stdlib.Hashtbl.create(256);
  /* `e` without environments, where each name that a function reads from one says
     from which: that of the closest closure around it. So a function directly
     under a closure is the same with one of its own and without, if both have
     the same values (`omitted_closure` in the evaluator leaves it out there).
     Substitution knows which names are free, and gets for each its new name. */
  let resolved = (e: Exp.t): Exp.t => {
    let names_in = (env, body: Exp.t): Environment.t(Exp.t) =>
      switch (env) {
      | Environment.Empty => env
      | E({ id, _ }) =>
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

/* Checks that two runs of `term` have the same samples: at each probe, the
   same values from the same calls with the same bindings, in the same order.
   Not the times and the numbers of steps, which tell runs apart. Nor the id
   of a call or of a binding that `term` does not have, see `written_ids`. None
   are compared at the ids `except`. With `may_lack_closure`, one of two values
   may be without the closure that is around all of the other: what it reads is
   then not compared. */
let check_same_samples =
    (
      ~except: Id.Set.t=Id.Set.empty,
      ~may_lack_closure=false,
      msg: string,
      term: Exp.t,
      expected: Sample.Map.t,
      received: Sample.Map.t,
    )
    : unit => {
  let ids = written_ids(term);
  let equal_call = (c1: CallStack.frame, c2: CallStack.frame) =>
    CallStack.equal_frame(c1, c2)
    || !Id.Set.mem(ids, c1.id)
    && !Id.Set.mem(ids, c2.id);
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
  let equal_sampled = (e1: Exp.t, e2: Exp.t) =>
    equal_exp(e1, e2)
    || may_lack_closure
    && (
      switch (e1.term, e2.term) {
      | (Closure(_), Closure(_)) => false
      | (Closure(_, body), _) => equal_exp(body, e2)
      | (_, Closure(_, body)) => equal_exp(e1, body)
      /* Neither has one. */
      | _ => false
      }
    );
  /* What of two samples is not the same */
  let differences = (s1: Sample.t, s2: Sample.t): list(string) =>
    List.filter_map(
      [
        ("calls", List.equal(equal_call, s1.call_stack, s2.call_stack)),
        ("value", equal_sampled(s1.value, s2.value)),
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
      if (!List.is_empty(different) && !Id.Set.mem(except, id)) {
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

/* A program that goes wrong for a reason that is known. It is what a random law
   leaves out, so when it is repaired the law can have it too. */
let known_fault = (name: string, is_repaired: unit => bool) =>
  test_case("Known fault: " ++ name, `Quick, () =>
    if (is_repaired()) {
      fail("repaired: test the right result here, and let the laws draw it");
    }
  );

let step_limited =
  testable(
    Fmt.using(Evaluator.show_limited_result, Fmt.string),
    equal_limited_result,
  );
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

let full_small_step_reduction =
    (~step_limit=1000, ~choose=?, exp: TermBase.exp_t)
    : Evaluator.limited_result => {
  let rec go = (~steps_counter=0, exp: TermBase.exp_t): option(Exp.t) =>
    if (steps_counter > step_limit) {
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
