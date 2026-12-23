open Util;

/* Proof checker (big-step).
 *
 * Walks a proof term, threading an "incoming" goal through each sub-form
 * and producing an "outgoing" goal (if the proof propagates through).
 * The walk also builds a ProofMap keyed by each proof sub-term id,
 * recording the (incoming, outgoing) pair seen at that node, the
 * `ProofMark.t` errors of the step and the obligations it incurs.
 *
 * A step that fails records its mark but passes the incoming goal
 * through, so later steps are still checked against the last good goal.
 * Because that can carry `true` past a broken step, proven status also
 * requires a mark-free proof subtree
 * (`ProofMap.status_of_proof`).
 *
 * This module doesn't depend on the dynamics (`Transition`,
 * `Evaluator`): when the checker needs to take an evaluation step, it
 * calls the injected `step_fn`, which the evaluator supplies when it
 * invokes the checker.
 */

type step_result = {
  auto_incoming: list((string, Exp.t)),
  auto_outgoing: list((Exp.t, string)),
  outgoing: Exp.t,
};

/* Where a `step_fn` takes its step: at the first redex in evaluation
 * order, or only at the root of the expression it is given. */
type redex_at =
  | Anywhere
  | Root;

type step_fn =
  (~env: Environment.t(Exp.t), ~at: redex_at, Exp.t) => option(step_result);

let record =
    (
      ~ctx: SemanticCtx.t,
      ~marks: list(ProofMark.t)=[],
      ~auto_incoming: list((string, Exp.t))=[],
      ~auto_outgoing: list((Exp.t, string))=[],
      ~obligations: list(Obligation.t)=[],
      id: Id.t,
      incoming: option(Exp.t),
      outgoing: option(Exp.t),
      m: ProofMap.t,
    )
    : ProofMap.t =>
  ProofMap.add(
    id,
    {
      incoming,
      auto_incoming,
      auto_outgoing,
      outgoing,
      marks,
      obligations,
      ctx,
    },
    m,
  );

let is_true = ProofMap.is_bool(true);

/* Discharging an obligation's goal: by lookup of a fact in scope, then by
 * closed evaluation, and by nothing else, so a user can always see why
 * an obligation was discharged. */
module Discharge = {
  /* The only normalization in the discharge relation: `P == true` and
   * `true == P` normalize to `P`, recursively, so a fact and a goal
   * that differ only in that way match. */
  let rec strip_eq_true = (e: Exp.t): Exp.t =>
    switch (ProofSyntax.equation(e)) {
    | Some((a, b)) when is_true(Some(b)) => strip_eq_true(a)
    | Some((a, b)) when is_true(Some(a)) => strip_eq_true(b)
    | Some(_)
    | None => e
    };

  /* The fact among `among` (by default the facts in scope,
   * `SemanticCtx.facts`) equal to `goal`, up to `strip_eq_true`: as
   * written, or else once the definitions they name are unfolded where
   * they differ. With `proven`, a theorem not proven is passed over: it
   * can be reverted, but discharges nothing. */
  let lookup =
      (~proven=false, ~among=?, ctx: SemanticCtx.t, goal: Exp.t)
      : option((Var.t, Id.t, Exp.t)) => {
    let among =
      Option.value_or_thunk(among, ~default=() => SemanticCtx.facts(ctx));
    let goal_nf = strip_eq_true(goal);
    let find = same =>
      List.find(among, ~f=((_name, id, fact)) =>
        switch (proven, SemanticCtx.verdict(ctx, id)) {
        | (true, Some(Unfinished)) => false
        | (true, Some(Proven) | None)
        | (false, _) =>
          same(fact, goal) || same(strip_eq_true(fact), goal_nf)
        }
      );
    switch (find(Exp.fast_equal)) {
    | Some(_) as found => found
    | None => find(MatchExp.equal_modulo(~defs=SemanticCtx.get_env(ctx)))
    };
  };

  let has_subterm = (matches: Exp.t => bool, e: Exp.t): bool => {
    let found = ref(false);
    let _: Exp.t =
      Exp.map_term(
        ~f_exp=
          (continue, e) =>
            if (matches(e)) {
              found := true;
              e;
            } else {
              continue(e);
            },
        e,
      );
    found^;
  };

  /* Runs `step` to a fixpoint. The fuel bound is generous, since
   * `step_fn` has no termination signal.
   *
   * It stops at the first term holding a dynamic error (`1 / 0`). Each
   * `step` starts afresh, so it would redo the failed operation inside
   * the error hole and wrap a new hole around it: the term grows on every
   * step and never gets anywhere. Stopping only leaves a goal pending,
   * since a term with an error in it isn't `true`. */
  let evaluate = (~step: step_fn, ~env, e: Exp.t): Exp.t => {
    let is_error = (e: Exp.t) =>
      switch (Exp.term_of(e)) {
      | DynamicErrorHole(_) => true
      | _ => false
      };
    let rec go = (fuel, e) =>
      switch (fuel <= 0 ? None : step(~env, ~at=Anywhere, e)) {
      | Some({outgoing, _}) when has_subterm(is_error, outgoing) => outgoing
      | Some({outgoing, _}) => go(fuel - 1, outgoing)
      | None => e
      };
    go(1000, e);
  };

  /* How `goal` is discharged: by lookup, or else by closed evaluation to
   * `true`. Only a goal whose free variables are all definitions
   * (`2 != 0`, `f(2) > 0`) is evaluated, and not one that calls a
   * recursive function: only explicit steps (`step`) run those. Both are
   * judged on a copy with the definitions substituted. */
  let find = (~step: step_fn, ~ctx: SemanticCtx.t, goal: Exp.t) => {
    let substituted =
      lazy(Substitution.in_exp(SemanticCtx.get_env(ctx), goal));
    let is_closed = () =>
      List.is_empty(Exp.free_vars(Lazy.force(substituted)));
    /* With its definitions substituted, every recursive function a goal
     * can call (written in the goal, in a user's closure or in a builtin)
     * is a `FixF` node in it. */
    let has_fixpoint = () =>
      has_subterm(
        e =>
          switch (Exp.term_of(e)) {
          | FixF(_) => true
          | _ => false
          },
        Lazy.force(substituted),
      );
    switch (lookup(~proven=true, ctx, goal)) {
    | Some((_, fact_id, _)) => Obligation.Remote(fact_id)
    | None when is_closed() && !has_fixpoint() =>
      is_true(Some(evaluate(~step, ~env=SemanticCtx.get_env(ctx), goal)))
        ? Obligation.Evaluated : Obligation.Pending
    | None => Obligation.Pending
    };
  };

  /* The obligation to prove `goal`, incurred at step `origin` and
   * discharged if it can be. */
  let obligation =
      (
        ~step: step_fn,
        ~ctx: SemanticCtx.t,
        ~origin: Id.t,
        ~kind: Obligation.kind,
        goal: Exp.t,
      )
      : Obligation.t =>
    Obligation.{
      origin,
      kind,
      bindings: SemanticCtx.get_ctx(ctx).entries,
      goal,
      discharge: find(~step, ~ctx, goal),
    };
};

/* The statement of the fact a step cites by `name`, if a fact has that
 * name. A captured theorem is refused, with the variables it mentions
 * that the program has rebound since. */
let cited_name =
    (~ctx: SemanticCtx.t, name: Var.t): result(option(Exp.t), ProofMark.t) =>
  switch (SemanticCtx.lookup_fact(ctx, name)) {
  | Some(Ok(prop)) => Ok(Some(prop))
  | Some(Error(rebound)) =>
    Error(
      ProofMark.CitesCaptured({
        theorem: name,
        rebound,
      }),
    )
  | None => Ok(None)
  };

/* The fact a `revert` or `alias` step cites, found in scope: a hypothesis
 * or theorem by name, looked up in the theorem namespace so that
 * `revert h` names the same thing `rewrite h` does, or else the
 * proposition as spelled out. A spelled-out proposition that only a
 * captured theorem states gets that theorem's mark, which says why it
 * can't be used. */
let cited_fact = (~ctx: SemanticCtx.t, e: Exp.t): result(Exp.t, ProofMark.t) => {
  open Result.Syntax;
  let* named =
    switch (ProofSyntax.exp_to_name(e)) {
    | Some(name) => cited_name(~ctx, name)
    | None => Ok(None)
    };
  let fact = Option.value(named, ~default=e);
  switch (Discharge.lookup(ctx, fact)) {
  | Some(_) => Ok(fact)
  | None =>
    switch (
      Discharge.lookup(~among=SemanticCtx.captured_facts(ctx), ctx, fact)
    ) {
    | Some((theorem, id, _)) =>
      Error(
        ProofMark.CitesCaptured({
          theorem,
          rebound: SemanticCtx.rebound(ctx, id),
        }),
      )
    | None => Error(ProofMark.UnknownFactReverted)
    }
  };
};

/* A form whose argument is still a hole, as the stepper writes
 * `revert ? =>`, is unfinished rather than wrong: like a hole step, it
 * passes the goal through unmarked. */
let is_hole = (e: Exp.t): bool =>
  switch (Exp.term_of(e)) {
  | EmptyHole => true
  | _ => false
  };

/* Where a step needs a term to be standard: an instantiation of a
 * cited rule's binder, since quantifiers range over standard values, and
 * a split's computed scrutinee, so that its case equation is an
 * equation between values. The standardness routine reduces `!!e` to
 * the conditions it holds under, `b != 0` for `a / b`, which the step
 * incurs as Definedness obligations. Where it can't, `!!e` itself is
 * the obligation. Eval steps need nothing: they preserve denotation. */
module Gate = {
  /* The conditions under which every one of `es` is standard, and the
   * `!!e` goals left for those the routine can't judge. */
  let standard =
      (~ctx: SemanticCtx.t, es: list(Exp.t)): (list(Exp.t), list(Exp.t)) => {
    let verdicts =
      List.map(
        ~f=
          e =>
            switch (
              Standardness.check(
                ~ctx=SemanticCtx.get_ctx(ctx),
                ~env=SemanticCtx.get_env(ctx),
                ~is_standard=SemanticCtx.is_standard(ctx),
                e,
              )
            ) {
            | Standard(conditions) => (conditions, [])
            | Unknown(_) => (
                [],
                [Exp.replace_all_ids(Exp.fresh(Standard(e)))],
              )
            },
        es,
      );
    (
      DomainConditions.dedup(List.concat_map(~f=fst, verdicts)),
      DomainConditions.dedup(List.concat_map(~f=snd, verdicts)),
    );
  };

  /* A fact in scope `forall x̄ -> !!p` of which `!!e` is an instance: the
   * fact's id and the instance's terms. A binder with a type takes only a
   * term the routine types alike. A theorem whose proof isn't finished
   * discharges nothing, as for lookup. */
  let instance =
      (~ctx: SemanticCtx.t, e: Exp.t): option((Id.t, list(Exp.t))) => {
    let env = SemanticCtx.get_env(ctx);
    let tyctx = SemanticCtx.get_ctx(ctx);
    let routine =
      Standardness.in_context(
        ~ctx=tyctx,
        ~env,
        ~is_standard=SemanticCtx.is_standard(ctx),
      );
    let fits = ((typ, term): (Typ.t, Exp.t)) =>
      switch (Typ.term_of(Typ.normalize(tyctx, typ))) {
      | Unknown(_) => true
      | _ =>
        Option.exists(routine.type_of(term), ~f=t =>
          Typ.fast_equal(Typ.normalize(tyctx, typ), t)
        )
      };
    let goal = Exp.fresh(Standard(e));
    SemanticCtx.facts(ctx)
    |> List.find_map(~f=((_, id, fact)) => {
         let rule = ProofRule.BoolReading.apply(ProofRule.exp_to_rule(fact));
         switch (SemanticCtx.verdict(ctx, id), rule) {
         | (Some(Unfinished), _) => None
         | (
             Some(Proven) | None,
             {bindings: [_, ..._], assumptions: [], conclusion: BoolFact(p)},
           ) =>
           switch (Exp.term_of(ProofSyntax.unwrap(p))) {
           | Standard(_) =>
             switch (
               snd(
                 ProofRule.Rewrite.matches(
                   ~statics=ProofStatics.empty,
                   ~env,
                   rule,
                   goal,
                 ),
               )
             ) {
             | Some((_, mctx)) when !ProofRule.Rewrite.has_unassigned(mctx) =>
               let assigned =
                 List.filter_map(
                   ~f=
                     ((_, (typ, term))) =>
                       Option.map(term, ~f=term => (typ, term)),
                   mctx,
                 );
               List.for_all(~f=fits, assigned)
                 ? Some((id, List.map(~f=snd, assigned))) : None;
             | _ => None
             }
           | _ => None
           }
         | _ => None
         };
       });
  };

  /* After lookup and closed evaluation, a `!!e` goal can be discharged
   * by one application of a quantified fact (`instance`). Its terms then
   * have to be standard themselves, by the routine, lookup or closed
   * evaluation, but by no further application. */
  let obligations =
      (
        ~step: step_fn,
        ~ctx: SemanticCtx.t,
        ~origin: Id.t,
        (conditions, goals): (list(Exp.t), list(Exp.t)),
      )
      : list(Obligation.t) => {
    let obligation = Discharge.obligation(~step, ~ctx, ~origin);
    let definedness = List.map(~f=obligation(~kind=Definedness));
    let standardness = goal => {
      let ob = obligation(~kind=Standardness, goal);
      switch (ob.discharge, Exp.term_of(goal)) {
      | (Pending, Standard(e)) =>
        switch (instance(~ctx, e)) {
        | Some((fact, terms)) =>
          let (conditions, goals) = standard(~ctx, terms);
          [
            {
              ...ob,
              discharge: Remote(fact),
            },
          ]
          @ definedness(conditions)
          @ List.map(~f=obligation(~kind=Standardness), goals);
        | None => [ob]
        }
      | (Pending, _)
      | (Remote(_) | Evaluated, _) => [ob]
      };
    };
    definedness(conditions) @ List.concat_map(~f=standardness, goals);
  };

  /* A scrutinee still to fill in is unfinished, and needs nothing yet. */
  let scrutinee =
      (~step: step_fn, ~ctx: SemanticCtx.t, ~origin: Id.t, scrut: Exp.t)
      : list(Obligation.t) =>
    is_hole(scrut)
      ? [] : obligations(~step, ~ctx, ~origin, standard(~ctx, [scrut]));
};

// Binders

/* `ctx` without the facts that mention any of `names`, for a scope in
 * which those names are rebound: the facts are about the old binding.
 * Unlike `ProofCtx`'s capture check, this also hides them from
 * `Discharge.lookup`. */
let forget_facts_mentioning =
    (names: list(Var.t), ctx: SemanticCtx.t): SemanticCtx.t =>
  SemanticCtx.map_ctx(Ctx.forget_facts(Exp.occurs_free_any(names)), ctx);

/* `ctx` extended with the variables `p` binds, at type `ty`. Every proof
 * binder goes through here. Names in goals and facts are resolved by
 * scope, so a fact that mentions a rebound name is about what the name
 * meant outside, and is dropped. That covers a binder that shadows a
 * definition (`forall len ->`) as well as one that shadows an earlier
 * binder. */
let bind = (ctx: SemanticCtx.t, p: Pat.t, ty: Typ.t): SemanticCtx.t =>
  SemanticCtx.add_from_pattern(
    forget_facts_mentioning(p |> Pat.bindings |> Binding.variable_names, ctx),
    p,
    ty,
  );

/* Peel the outermost binder from a "for all pat, P" goal, for the
 * `Forall` proof form: the binder, its type and the body. */
let peel_binder = (goal: Exp.t): option((Pat.t, Typ.t, Exp.t)) =>
  switch (ProofSyntax.shape(goal)) {
  | Fun(p, body, t, _) =>
    let t = OptUtil.get(() => Typ.fresh(Unknown(Internal)), t);
    Some((p, t, body));
  | Forall(p, body) => Some((p, Typ.fresh(Unknown(Internal)), body))
  | _ => None
  };

/* The variable, its type and the body of `exists x -> P` or
 * `exists (x : T) -> P`. */
let rec peel_exists = (prop: Exp.t): option((Var.t, Typ.t, Exp.t)) => {
  let rec typ = (p: Pat.t) =>
    switch (Pat.term_of(p)) {
    | Parens(inner) => typ(inner)
    | Asc(_, t) => t
    | _ => Typ.fresh(Unknown(Internal))
    };
  switch (prop |> Exp.term_of) {
  | Parens(inner) => peel_exists(inner)
  | Exists(p, body) =>
    ProofSyntax.pat_to_name(p) |> Option.map(~f=x => (x, typ(p), body))
  | _ => None
  };
};

/* Introduce a theorem statement's outer binders: extend the semantic ctx
 * with each binder's variables, and return the remaining core goal,
 * which keeps any `==>` antecedents (those are introduced with
 * `assume`). Used by the evaluator and the stepper to seed the proof
 * goal. */
let rec peel_stmt_binders =
        (ctx: SemanticCtx.t, goal: Exp.t): (SemanticCtx.t, Exp.t) =>
  switch (ProofSyntax.forall(goal)) {
  | Some((p, body)) =>
    let ctx = bind(ctx, p, Typ.fresh(Unknown(Internal)));
    peel_stmt_binders(ctx, body);
  | None =>
    switch (ProofSyntax.typfun(goal)) {
    | Some((utpat, body)) =>
      let ctx =
        switch (TPat.tyvar_of_utpat(utpat)) {
        | Some(name) when !Ctx.is_base_typ(name) =>
          SemanticCtx.map_ctx(
            ctx => {
              let (ctx, _, _) = Typ.bind_tvar(ctx, ~name, utpat, Abstract);
              ctx;
            },
            ctx,
          )
        | Some(_)
        | None => ctx
        };
      peel_stmt_binders(ctx, body);
    | None => (ctx, goal)
    }
  };

// Rewrite steps

/* A rewrite step's effect, for a step that only rewrites. */
let rewritten = (outgoing: Exp.t): step_result => {
  auto_incoming: [],
  auto_outgoing: [],
  outgoing,
};

/* `rewrite <rule> end`: rewrite the goal with a rule in scope. */
module Axiom = {
  /* The rewritten goal, with the rule's assumptions instantiated by the
   * match (the conditions the step incurs as obligations) and the
   * metavariable instantiations the match bound (for `Gate.standard`).
   *
   * Every binder of the rule must be assigned, by the match or by a
   * `with <var> = <exp>` clause (`~instantiation`), or the step is
   * refused (`UnderdeterminedInstantiation`). The `with` binding is
   * seeded into the match context before matching and returned with the
   * matched ones, so the same gates apply to it. */
  let apply =
      (
        ~statics: ProofStatics.t,
        ~ctx: SemanticCtx.t,
        ~direction: Direction.t,
        ~equality: string,
        ~instantiation: option((Var.t, Exp.t))=None,
        goal: Exp.t,
      )
      : result((Exp.t, list(Exp.t), list((Var.t, Exp.t))), ProofMark.t) => {
    open Result.Syntax;
    let env = SemanticCtx.get_env(ctx);
    let proof_ctx =
      ProofCtx.of_theorem_ctx(
        ~builtins=Axioms.v,
        ~captured=ctx.captured,
        SemanticCtx.get_ctx(ctx),
      );
    let* rule =
      ProofCtx.lookup_rule(equality, proof_ctx)
      |> Result.of_option(~error=ProofMark.UnknownEquality(equality));
    /* A cited rule with a boolean conclusion `P` reads as `P == true`.
     * `~statics` settles conclusions whose shape doesn't (a plain
     * variable, a Bool-typed application). */
    let hoisted =
      ProofRule.hoisted(rule)
      |> Option.map(~f=ProofRule.BoolReading.apply(~statics=Some(statics)));
    let rule = ProofRule.BoolReading.apply(~statics=Some(statics), rule);
    /* The `with` binding, seeded for one reading of the rule: `None`
     * without one, `Some(None)` when that reading has no such binder. */
    let seed = (rule: ProofRule.t) =>
      Option.map(instantiation, ~f=((var, inst)) =>
        ProofRule.Rewrite.seed(
          var,
          inst,
          ProofRule.Rewrite.empty_bindings(rule.bindings),
        )
      );
    let* () =
      switch (instantiation, seed(Option.value(hoisted, ~default=rule))) {
      | (Some((var, _)), Some(None)) =>
        Error(
          ProofMark.UnknownInstantiationVar({
            equality,
            var,
          }),
        )
      | (Some(_), Some(Some(_)))
      | (None, _)
      | (Some(_), None) => Ok()
      };
    /* An explicit citation names the direction, so the boolean reading's
     * `true |-> P` direction is offered here although rule discovery
     * suppresses it. */
    let rewrite = (rule: ProofRule.t) => {
      let matches = (~bindings=?, ()) =>
        ProofRule.Rewrite.matches(
          ~statics,
          ~env,
          ~bindings?,
          ~reverse=true,
          rule,
          goal,
        );
      let pick = ((l, r)) =>
        switch (direction) {
        | Direction.Left => l
        | Direction.Right => r
        };
      switch (seed(rule)) {
      | None => pick(matches())
      | Some(Some(bindings)) => pick(matches(~bindings, ()))
      | Some(None) => None
      };
    };
    /* A goal the rule doesn't rewrite, or rewrites leaving a binder
     * unassigned (a bare-variable side matches anything), may still be an
     * instance of the statement or its conclusion, which a forward
     * citation proves. */
    let ordinary =
      switch (rewrite(rule), hoisted) {
      | (Some(m), _) => Some((rule, m))
      | (None, Some(hoisted)) =>
        rewrite(hoisted) |> Option.map(~f=m => (hoisted, m))
      | (None, None) => None
      };
    let determined =
      switch (ordinary) {
      | Some((_, (_, mctx))) => !ProofRule.Rewrite.has_unassigned(mctx)
      | None => false
      };
    let matched =
      switch (determined, direction) {
      | (false, Direction.Right) =>
        ProofRule.as_facts(rule)
        |> List.find_map(~f=fact =>
             rewrite(fact) |> Option.map(~f=m => (fact, m))
           )
        |> Option.first_some(_, ordinary)
      | (true, _)
      | (false, Direction.Left) => ordinary
      };
    switch (matched) {
    | None =>
      Error(
        RuleDoesNotApply({
          equality,
          direction,
        }),
      )
    | Some((_, (_, mctx))) when ProofRule.Rewrite.has_unassigned(mctx) =>
      Error(UnderdeterminedInstantiation({equality: equality}))
    | Some((rule, (w, mctx))) =>
      let conditions =
        List.map(~f=MatchExp.substitute_exp(mctx), rule.assumptions);
      let instantiations =
        List.filter_map(
          ~f=((n, (_, assigned))) => Option.map(~f=e => (n, e), assigned),
          mctx,
        );
      Ok((Exp.replace_all_ids(w), conditions, instantiations));
    };
  };

  /* The step as written: the rule's instantiated assumptions, and what
   * its instantiations need to be standard, are its obligations. */
  let check =
      (
        ~step: step_fn,
        ~statics: ProofStatics.t,
        ~ctx: SemanticCtx.t,
        ~origin: Id.t,
        ~direction: Direction.t,
        ~equality: Exp.t,
        ~instantiation: option((Exp.t, Exp.t)),
        goal: Exp.t,
      )
      : result((step_result, list(Obligation.t)), ProofMark.t) => {
    open Result.Syntax;
    let* equality =
      ProofSyntax.exp_to_name(equality)
      |> Result.of_option(~error=ProofMark.MalformedEqualityName);
    let* _ = cited_name(~ctx, equality);
    /* A non-variable `with <var>` slot is reported like an unknown binder
     * name. */
    let* instantiation =
      switch (instantiation) {
      | None => Ok(None)
      | Some((var, inst)) =>
        switch (ProofSyntax.exp_to_name(var)) {
        | Some(var) => Ok(Some((var, inst)))
        | None =>
          Error(
            ProofMark.UnknownInstantiationVar({
              equality,
              var: "?",
            }),
          )
        }
      };
    let* (out, conditions, instantiations) =
      apply(~statics, ~ctx, ~direction, ~equality, ~instantiation, goal);
    let cited = Ctx.lookup_theorem(SemanticCtx.get_ctx(ctx), equality);
    let holds_at_every_term =
      switch (cited) {
      | Some({prop: Some(_), _}) => false
      | Some({prop: None, _})
      | None =>
        List.mem(Axioms.hold_at_every_term, equality, ~equal=String.equal)
      };
    let (domain_conditions, standardness) =
      holds_at_every_term
        ? ([], []) : Gate.standard(~ctx, List.map(~f=snd, instantiations));
    /* A condition that is both a premise and a domain condition is shown
     * once, as the premise the rule states. */
    let premises = DomainConditions.dedup(conditions);
    let domain_conditions =
      List.filter(
        ~f=c => !List.exists(~f=Exp.fast_equal(c), premises),
        domain_conditions,
      );
    let citation =
      switch (cited) {
      | Some({id, prop: Some(statement), _})
          when Poly.equal(SemanticCtx.verdict(ctx, id), Some(Unfinished)) => [
          Discharge.obligation(
            ~step,
            ~ctx,
            ~origin,
            ~kind=Citation,
            statement,
          ),
        ]
      | Some(_)
      | None => []
      };
    Ok((
      rewritten(out),
      List.map(
        ~f=Discharge.obligation(~step, ~ctx, ~origin, ~kind=Premise),
        premises,
      )
      @ Gate.obligations(
          ~step,
          ~ctx,
          ~origin,
          (domain_conditions, standardness),
        )
      @ citation,
    ));
  };
};

/* `algebra <replacement> end`: replace the goal with an expression Z3
 * finds equal to it. Both sides' domain conditions are the step's
 * obligations, and Z3 judges the step where they hold: `x / x` rewrites
 * to `1` under the obligation `x != 0`.
 *
 * Z3 reads a side built from:
 *   - Int, Nat, Bool and String literals, and variables known to be of
 *     one of those types;
 *   - Int +, −, ×, /, unary − and ** with a literal exponent ≥ 0, and Nat
 *     +, ×, / and ** likewise;
 *   - the comparisons of Int and of Nat, and == and != between two of the
 *     same type;
 *   - &&, ||, ==>, ! and `if`;
 *   - string ++;
 *   - the builtins `abs`, `monus`, `int_mod`, `nat_mod`, `fst`, `snd`, the
 *     conversions among Int, Nat and Bool, and the operators under their
 *     function names (`int_plus`).
 * Every such expression has a value wherever its domain conditions hold,
 * so Z3's answer is about values. A definition whose value Z3 reads, such
 * as a literal, counts as that value.
 *
 * Any other subterm, a call `sum(m + 1)` say, is an unknown if the
 * standardness routine gives it one of those types; the same term is the
 * same unknown. The equation then holds for every value of the unknowns,
 * which is enough only where each unknown is a value: the step incurs
 * `!!t` for each unknown `t`, as an instantiation does. Without that,
 * `h : loop(0) == loop(0) + 1`, which `step` and `refl` give for
 * `loop = fun x -> loop(x) + 1`, would let `0 == loop(0) - loop(0)` and
 * `loop(0) - (loop(0) + 1) == -1` prove `0 == -1`.
 *
 * Left out: Float, because Z3's arithmetic isn't IEEE arithmetic (a
 * Float-typed rewrite is refused), SInt, whose overflow depends on the
 * machine, and `string_length`, which counts graphemes where Z3 counts
 * characters.
 *
 * Z3 either proves the step or it doesn't: a step it doesn't prove is
 * refused, whether it is false, takes more than Z3's work limit or is
 * outside what Z3 reads. There is no disproof: Z3 finding values at
 * which the sides differ refuses the step the same way. The step fails
 * rather than leaving its equation as an obligation. */
module Algebra = {
  type verdict =
    | Equal
    | Unverified;

  /* How Z3 reads a Hazel value. A Nat is a Z3 Int that is never negative. */
  type sort =
    | ZInt
    | ZNat
    | ZBool
    | ZString;

  /* A literal exponent is written out as a product, up to this size. */
  let max_exponent = 64;

  /* What Z3 may spend on one step, in its own units of work. A limit on
   * work and not on time gives a step the same verdict on every machine. */
  let work_limit = 1000000;

  /* Hazel operations that SMT-LIB has no name for. Int division rounds
   * toward zero. `div` rounds so that the remainder is never negative,
   * which is the same thing when the dividend isn't negative. `int_mod`
   * gives that never-negative remainder, so it is `mod`. */
  let quotient = "(define-fun quotient ((a Int) (b Int)) Int (ite (>= a 0) (div a b) (- (div (- a) b))))";
  let monus = "(define-fun monus ((a Int) (b Int)) Int (ite (<= a b) 0 (- a b)))";
  let equal = (a: string, b: string): string => "(= " ++ a ++ " " ++ b ++ ")";
  let nonzero = (a: string): string => "(not " ++ equal(a, "0") ++ ")";

  /* Printable ASCII only: Z3 reads `\u{...}` inside a literal as an
   * escape, and prints other characters that way. */
  let string_literal = (s: string): option(string) => {
    let printable = c => Char.to_int(c) >= 32 && Char.to_int(c) < 127;
    let escaped =
      String.concat_map(
        s,
        ~f=
          fun
          | '"' => "\"\""
          | '\\' => "\\u{5c}"
          | c => String.of_char(c),
      );
    String.for_all(s, ~f=printable) ? Some("\"" ++ escaped ++ "\"") : None;
  };

  let declaration = ((x, sort): (string, sort)): string => {
    let declare = sort => "(declare-const " ++ x ++ " " ++ sort ++ ")";
    switch (sort) {
    | ZInt => declare("Int")
    | ZNat => declare("Int") ++ "(assert (>= " ++ x ++ " 0))"
    | ZBool => declare("Bool")
    | ZString => declare("String")
    };
  };

  /* The verdict, and the unknowns the equation was verified for. */
  let verify =
      (~statics: ProofStatics.t, ~ctx: SemanticCtx.t, goal, replacement)
      : (verdict, list(Exp.t)) => {
    let sort_of_typ = (ty: Typ.t): option(sort) =>
      switch (Typ.term_of(ty)) {
      | Atom(Int) => Some(ZInt)
      | Atom(Nat) => Some(ZNat)
      | Atom(Bool) => Some(ZBool)
      | Atom(String) => Some(ZString)
      | _ => None
      };
    /* By the statics at this occurrence, or else by the checker's binder
     * for it: the statics type a proof's `forall x =>` binder `Unknown`,
     * where the checker binds it at the goal's type. */
    let sort_of_var = (x: Exp.t, name: Var.t): option(sort) => {
      let ty = statics.typ(Exp.rep_id(x));
      switch (Option.map(~f=Typ.term_of, ty)) {
      | Some(Unknown(_))
      | None =>
        Ctx.lookup_var(SemanticCtx.get_ctx(ctx), name)
        |> Option.bind(~f=(entry: Ctx.var_entry) =>
             sort_of_typ(Typ.normalize(Ctx.empty, entry.typ))
           )
      | Some(_) => Option.bind(ty, ~f=sort_of_typ)
      };
    };
    /* Each variable's name in the script: a Hazel name needn't be an
     * SMT-LIB symbol. */
    let symbols: ref(list((Var.t, (string, sort)))) = ref([]);
    let symbol = (name: Var.t, sort: sort): option(string) =>
      switch (List.Assoc.find(symbols^, name, ~equal=String.equal)) {
      | Some((symbol, sort')) =>
        Poly.equal(sort, sort') ? Some(symbol) : None
      | None =>
        let symbol = "x" ++ string_of_int(List.length(symbols^));
        symbols := [(name, (symbol, sort)), ...symbols^];
        Some(symbol);
      };
    let env = SemanticCtx.get_env(ctx);
    let routine =
      Standardness.in_context(
        ~ctx=SemanticCtx.get_ctx(ctx), ~env, ~is_standard=_ =>
        false
      );
    let unknowns: ref(list((Exp.t, (string, sort)))) = ref([]);
    /* Up to casts, as a focus finds a term. */
    let unknown = (e: Exp.t): option((sort, string)) =>
      switch (
        ListUtil.assoc_opt_by(Equality.ignoring_ascriptions.exp, e, unknowns^)
      ) {
      | Some((name, sort)) => Some((sort, name))
      | None =>
        open OptUtil.Syntax;
        let+ sort = Option.bind(routine.type_of(e), ~f=sort_of_typ);
        let name = "hzu" ++ string_of_int(List.length(unknowns^));
        unknowns := [(e, (name, sort)), ...unknowns^];
        (sort, name);
      };
    let definitions = ref([]);
    let define = (definition: string): unit =>
      if (!List.mem(definitions^, definition, ~equal=String.equal)) {
        definitions := [definition, ...definitions^];
      };
    /* The conditions under which the operations translated so far have
     * values. */
    let needed = ref([]);
    let need = (condition: string): unit =>
      needed := [condition, ...needed^];
    let rec term = (e: Exp.t): option((sort, string)) => {
      open OptUtil.Syntax;
      /* Every operator's operands have to be of its own type: a Nat
       * variable under an Int `+` is ill-typed and doesn't evaluate. */
      let operand = (sort: sort, e: Exp.t): option(string) => {
        let* (sort', e) = term(e);
        Poly.equal(sort, sort') ? Some(e) : None;
      };
      let apply = (~result: sort, op: string, sort: sort, operands) => {
        let+ operands =
          operands |> List.map(~f=operand(sort)) |> OptUtil.sequence;
        (
          result,
          "(" ++ op ++ " " ++ String.concat(~sep=" ", operands) ++ ")",
        );
      };
      let power = (sort: sort, a: Exp.t, exponent: Exp.t) => {
        let* n =
          switch (sort, Exp.term_of(ProofSyntax.unwrap(exponent))) {
          | (ZInt, Atom(Int(n)))
          | (ZNat, Atom(Nat(n))) => Bigint.to_int(n)
          | _ => None
          };
        let+ a = n >= 0 && n <= max_exponent ? operand(sort, a) : None;
        let product =
          switch (n) {
          | 0 => "1"
          | 1 => a
          | _ =>
            "(* " ++ String.concat(~sep=" ", List.init(n, ~f=_ => a)) ++ ")"
          };
        (sort, product);
      };
      let numeric = (sort: sort, op: Operators.op_bin_num, a: Exp.t, b: Exp.t) =>
        switch (op, sort) {
        | (Plus, _) => apply(~result=sort, "+", sort, [a, b])
        | (Times, _) => apply(~result=sort, "*", sort, [a, b])
        | (Minus, ZInt) => apply(~result=sort, "-", sort, [a, b])
        /* Nat has no subtraction operator: `monus` is a builtin. */
        | (Minus, _) => None
        | (Power, _) => power(sort, a, b)
        | (Divide, _) =>
          let* a = operand(sort, a);
          let+ b = operand(sort, b);
          need(nonzero(b));
          switch (sort) {
          | ZInt =>
            define(quotient);
            (sort, "(quotient " ++ a ++ " " ++ b ++ ")");
          | _ => (sort, "(div " ++ a ++ " " ++ b ++ ")")
          };
        | (LessThan, _) => apply(~result=ZBool, "<", sort, [a, b])
        | (LessThanOrEqual, _) => apply(~result=ZBool, "<=", sort, [a, b])
        | (GreaterThan, _) => apply(~result=ZBool, ">", sort, [a, b])
        | (GreaterThanOrEqual, _) =>
          apply(~result=ZBool, ">=", sort, [a, b])
        };
      let binary = (op: Operators.op_bin, a: Exp.t, b: Exp.t) =>
        switch (op) {
        | Int(op) => numeric(ZInt, op, a, b)
        | Nat(op) => numeric(ZNat, op, a, b)
        /* `&&`, `||` and `==>` skip their right operand when the left one
         * decides them, which changes a value only where the right
         * operand has none. */
        | Bool(And) => apply(~result=ZBool, "and", ZBool, [a, b])
        | Bool(Or) => apply(~result=ZBool, "or", ZBool, [a, b])
        | Bool(Implies) => apply(~result=ZBool, "=>", ZBool, [a, b])
        | String(Concat) =>
          apply(~result=ZString, "str.++", ZString, [a, b])
        | Poly(op) =>
          let* (sort, a) = term(a);
          let+ b = operand(sort, b);
          let equal = equal(a, b);
          (
            ZBool,
            switch (op) {
            | Equals => equal
            | NotEquals => "(not " ++ equal ++ ")"
            },
          );
        | SInt(_)
        | Float(_) => None
        };
      let convert = (~from: sort, ~to_: sort, a: Exp.t, f: string => string) =>
        operand(from, a) |> Option.map(~f=a => (to_, f(a)));
      /* A builtin, or a name that still names one. */
      let builtin_named = (f: Exp.t): option(string) =>
        switch (Exp.term_of(f)) {
        | BuiltinFun(name) => Some(name)
        | Var(x) =>
          switch (Environment.lookup(env, x)) {
          | Some({term: BuiltinFun(name), _}) when String.equal(x, name) =>
            Some(name)
          | Some(_) => None
          | None =>
            Environment.lookup(Builtins.env_init, x) |> Option.map(~f=_ => x)
          }
        | _ => None
        };
      let builtin = (name: string, arguments: list(Exp.t)) =>
        switch (name, arguments) {
        | ("abs", [a]) => apply(~result=ZInt, "abs", ZInt, [a])
        | ("monus", [_, _]) =>
          define(monus);
          apply(~result=ZNat, "monus", ZNat, arguments);
        | ("int_mod", [a, b]) =>
          let* a = operand(ZInt, a);
          let+ b = operand(ZInt, b);
          need(nonzero(b));
          (ZInt, "(mod " ++ a ++ " " ++ b ++ ")");
        | ("nat_mod", [a, b]) =>
          let* a = operand(ZNat, a);
          let+ b = operand(ZNat, b);
          need(nonzero(b));
          (ZNat, "(mod " ++ a ++ " " ++ b ++ ")");
        | ("int_of_nat", [a]) => convert(~from=ZNat, ~to_=ZInt, a, Fn.id)
        | ("nat_of_int", [a]) =>
          let+ a = operand(ZInt, a);
          need("(>= " ++ a ++ " 0)");
          (ZNat, a);
        | ("int_of_bool", [a]) =>
          convert(~from=ZBool, ~to_=ZInt, a, a => "(ite " ++ a ++ " 1 0)")
        | ("nat_of_bool", [a]) =>
          convert(~from=ZBool, ~to_=ZNat, a, a => "(ite " ++ a ++ " 1 0)")
        | ("bool_of_int", [a]) =>
          convert(~from=ZInt, ~to_=ZBool, a, nonzero)
        | ("bool_of_nat", [a]) =>
          convert(~from=ZNat, ~to_=ZBool, a, nonzero)
        /* The other component is evaluated too, so it has to be in the
         * fragment as well. */
        | ("fst", [a, b]) =>
          let* a = term(a);
          let+ _ = term(b);
          a;
        | ("snd", [a, b]) =>
          let* _ = term(a);
          term(b);
        | (_, [a, b]) =>
          let* op =
            List.find(Operators.all_of_op_bin, ~f=op =>
              String.equal(Operators.op_name(op), name)
            );
          binary(op, a, b);
        | _ => None
        };
      let translated =
        switch (Exp.term_of(e)) {
        | Atom(Int(n)) =>
          Some((
            ZInt,
            Bigint.(n >= zero)
              ? Bigint.to_string(n)
              : "(- " ++ Bigint.to_string(Bigint.neg(n)) ++ ")",
          ))
        | Atom(Nat(n)) => Some((ZNat, Bigint.to_string(n)))
        | Atom(Bool(b)) => Some((ZBool, Bool.to_string(b)))
        | Atom(String(s)) =>
          string_literal(s) |> Option.map(~f=s => (ZString, s))
        | Var(x) when Definitions.is_definition(env, x) =>
          Option.bind(Definitions.unfold(env, x), ~f=term)
        | Var(x) =>
          let* sort = sort_of_var(e, x);
          let+ symbol = symbol(x, sort);
          (sort, symbol);
        | Parens(e)
        | Projector(_, e)
        | Asc(e, _) => term(e)
        | UnOp(Int(Minus), e) => apply(~result=ZInt, "-", ZInt, [e])
        | UnOp(Bool(Not), e) => apply(~result=ZBool, "not", ZBool, [e])
        | BinOp(op, a, b) => binary(op, a, b)
        | If(c, a, b) =>
          let* c = operand(ZBool, c);
          let* (sort, a) = term(a);
          let+ b = operand(sort, b);
          (sort, "(ite " ++ c ++ " " ++ a ++ " " ++ b ++ ")");
        | Ap(_, f, argument) =>
          switch (
            builtin_named(ProofSyntax.unwrap(f)),
            Exp.term_of(ProofSyntax.unwrap(argument)),
          ) {
          | (Some(name), Tuple(arguments)) => builtin(name, arguments)
          | (Some(name), _) => builtin(name, [argument])
          | (None, _) => None
          }
        | _ => None
        };
      switch (translated) {
      | Some(_) => translated
      | None => unknown(e)
      };
    };
    switch (OptUtil.zip(term(goal), term(replacement))) {
    | Some(((sort, l), (sort', r))) when Poly.equal(sort, sort') =>
      /* Z3 assumes the domain conditions that the step incurs as
       * obligations, and nothing else. An operation whose condition isn't
       * among them (`int_divide(a, b)`, which the domain scan doesn't
       * cover) can't be judged. */
      let assumed =
        DomainConditions.scan(goal)
        @ DomainConditions.scan(replacement)
        |> List.filter_map(~f=condition =>
             switch (term(condition)) {
             | Some((ZBool, condition)) => Some(condition)
             | Some(_)
             | None => None
             }
           );
      let variables =
        List.rev_map(symbols^, ~f=snd) @ List.rev_map(unknowns^, ~f=snd);
      let preamble =
        String.concat(List.rev(definitions^))
        ++ String.concat(List.map(variables, ~f=declaration))
        ++ String.concat(
             List.map(assumed, ~f=condition => "(assert " ++ condition ++ ")"),
           );
      /* Z3's simplifier settles an identity between polynomials much
       * faster than its solver does. */
      let is_identity = () =>
        switch (sort) {
        | ZInt
        | ZNat =>
          Z3.eval^(
            preamble ++ "(simplify (- " ++ l ++ " " ++ r ++ ") :som true)",
          )
          |> Option.exists(~f=difference =>
               String.equal(String.strip(difference), "0")
             )
        | ZBool
        | ZString => false
        };
      /* `unsat`: no values make the sides differ. `sat` (they differ
       * somewhere), `unknown` (the work limit ran out) and no answer
       * alike leave the step unproved. */
      let solve = () => {
        let answer =
          Z3.eval^(
            "(set-option :rlimit "
            ++ string_of_int(work_limit)
            ++ ")"
            ++ preamble
            ++ "(assert (not "
            ++ equal(l, r)
            ++ "))(check-sat)",
          );
        switch (Option.map(~f=String.strip, answer)) {
        | Some("unsat") => Equal
        | Some(_)
        | None => Unverified
        };
      };
      let verdict =
        if (!List.for_all(needed^, ~f=List.mem(assumed, ~equal=String.equal))) {
          Unverified;
        } else if (is_identity()) {
          Equal;
        } else {
          solve();
        };
      switch (verdict) {
      | Equal => (Equal, List.rev_map(unknowns^, ~f=fst))
      | Unverified => (Unverified, [])
      };
    | Some(_)
    | None => (Unverified, [])
    };
  };

  let check =
      (
        ~step: step_fn,
        ~statics: ProofStatics.t,
        ~ctx: SemanticCtx.t,
        ~origin: Id.t,
        ~replacement: Exp.t,
        goal: Exp.t,
      )
      : result((step_result, list(Obligation.t)), ProofMark.t) => {
    /* The statics first, with a syntactic fallback (a float literal or
     * float arithmetic at the head) for expressions the statics didn't
     * reach. */
    let is_float = (e: Exp.t): bool => {
      let rec float_head = (e: Exp.t): bool =>
        switch (e |> Exp.term_of) {
        | Parens(e1)
        | Projector(_, e1) => float_head(e1)
        | Atom(Float(_)) => true
        | UnOp(Float(_), _) => true
        | BinOp(Float(Plus | Minus | Times | Power | Divide), _, _) => true
        | _ => false
        };
      switch (statics.typ(Exp.rep_id(e))) {
      | Some(ty) =>
        switch (Typ.term_of(ty)) {
        | Atom(Float) => true
        | Unknown(_) => float_head(e)
        | _ => false
        }
      | None => float_head(e)
      };
    };
    /* The sides' domain conditions, and what the unknowns need to be
     * standard. */
    let conditions = unknowns => {
      let (standard, goals) = Gate.standard(~ctx, unknowns);
      Gate.obligations(
        ~step,
        ~ctx,
        ~origin,
        (
          DomainConditions.dedup(
            DomainConditions.scan(goal)
            @ DomainConditions.scan(replacement)
            @ standard,
          ),
          goals,
        ),
      );
    };
    let rewritten = rewritten(Exp.replace_all_ids(replacement));
    let unevaluated =
      switch (SemanticCtx.unevaluated_in(ctx, goal)) {
      | Some(_) as found => found
      | None => SemanticCtx.unevaluated_in(ctx, replacement)
      };
    if (is_float(goal) || is_float(replacement)) {
      Error(ProofMark.FloatAlgebrite);
    } else if (Option.is_some(unevaluated)) {
      Error(
        ProofMark.AlgebraUnevaluated({
          var: Option.value(unevaluated, ~default=""),
        }),
      );
    } else {
      switch (verify(~statics, ~ctx, goal, replacement)) {
      | (Equal, unknowns) => Ok((rewritten, conditions(unknowns)))
      | (Unverified, _) => Error(ProofMark.AlgebraUnverified)
      };
    };
  };
};

/* Full β: a redex contracts whatever its argument is, a diverging or
 * unfinished one included, since there is no function extensionality to
 * make that unsound. The redexes, at the root of the goal:
 *   - a lambda, or a named function, recursive or not, applied to
 *     anything. A recursive definition is unrolled once, and the goal
 *     names it again afterwards (`Definitions.fold`), so `len(x :: t)`
 *     steps to `1 + len(t)` whatever `t` is;
 *   - a `let` binding one variable;
 *   - a `case` whose scrutinee shows enough structure for an arm to be
 *     chosen: `x :: app(xs, ys)` matches `y :: t` with `t` bound to
 *     `app(xs, ys)` unevaluated, but nothing is chosen when an earlier
 *     arm's pattern needs to see inside an unfinished part.
 * A contracted call whose body is such a `case` on its parameter
 * chooses the arm in the same step, as evaluation does. The parameter
 * must be a variable: a destructuring one needs its argument's shape.
 * One contraction per step, never a normal form: `loop(0)` unfolds
 * forever. */
module Beta = {
  /* The arm of `case scrut | rules` chosen, with its variables bound. */
  let choose = (scrut: Exp.t, rules: list((Pat.t, Exp.t))): option(Exp.t) => {
    let rec go =
      fun
      | [] => None
      | [(p, branch), ...rest] =>
        switch (PatternMatch.matches(Id.Map.empty, p, scrut).matches) {
        | Matches(bindings) =>
          Some(
            Substitution.in_exp(Environment.of_bindings(bindings), branch),
          )
        | DoesNotMatch => go(rest)
        | IndetMatch => None
        };
    go(rules);
  };

  /* A function value as a parameter and a body: a lambda, or a
   * fixpoint unrolled once. Not through a closure: its body's names mean
   * what its environment says, not what the goal's scope does. */
  let rec lambda = (f: Exp.t): option((Pat.t, Exp.t)) =>
    switch (Exp.term_of(Exp.strip_wrappers(~ascriptions=true, f))) {
    | Fun(p, body, _, _) => Some((p, body))
    | FixF(p, inner, _) =>
      switch (ProofSyntax.pat_to_name(p)) {
      | Some(self) =>
        lambda(
          Substitution.in_exp(Environment.of_bindings([(self, f)]), inner),
        )
      | None => None
      }
    | _ => None
    };

  /* `body` with what `arg` gives the pattern `p`'s variables, without
   * capturing a variable of `arg`. */
  let substitute = (p: Pat.t, arg: Exp.t, body: Exp.t): option(Exp.t) =>
    ProofSyntax.pattern_bindings(p, arg)
    |> Option.map(~f=bindings =>
         Substitution.in_exp(Environment.of_bindings(bindings), body)
       );

  /* A body that is a `case` on what was just substituted chooses its
   * arm now, when it can, and so does a `case` that arm is. */
  let rec and_choose = (e: Exp.t): Exp.t =>
    switch (Exp.term_of(ProofSyntax.unwrap(e))) {
    | Match(scrut, rules) =>
      choose(scrut, rules) |> Option.value_map(~default=e, ~f=and_choose)
    | _ => e
    };

  /* Constructors are injective and distinct: `C(a) == C(b)` is
   * `a == b`, and `C(a) == D(b)` is `false`. */
  let constructor_equation = (lhs: Exp.t, rhs: Exp.t): option(Exp.t) => {
    open OptUtil.Syntax;
    let* (c, a) = ProofSyntax.constructor_ap(lhs);
    let+ (d, b) = ProofSyntax.constructor_ap(rhs);
    String.equal(c, d)
      ? Exp.fresh(BinOp(Poly(Equals), a, b))
      : Exp.fresh(Atom(Bool(false)));
  };

  /* The root of `e` contracted, if it is a redex. */
  let redex = (~env: Environment.t(Exp.t), e: Exp.t): option(Exp.t) => {
    open OptUtil.Syntax;
    let+ contracted =
      switch (Exp.term_of(ProofSyntax.unwrap(e))) {
      | Ap(Forward, f, arg) =>
        let* head =
          switch (ProofSyntax.exp_to_name(f)) {
          | Some(name) => Definitions.unfold(env, name)
          | None => Some(f)
          };
        let* (p, body) = lambda(head);
        let+ body = substitute(p, arg, body);
        and_choose(body);
      | Let(p, def, body) =>
        switch (Exp.term_of(ProofSyntax.unwrap(def))) {
        | FixF(_) => None
        | _ => substitute(p, def, body)
        }
      | Match(scrut, rules) => choose(scrut, rules)
      | BinOp(Poly(Equals), lhs, rhs) => constructor_equation(lhs, rhs)
      | Ap(Reverse, _, _)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | DynamicErrorHole(_)
      | Deferral(_)
      | Wildcard(_)
      | Undefined
      | Atom(_)
      | DrvQuote(_)
      | ListLit(_)
      | Constructor(_)
      | Fun(_)
      | TypFun(_)
      | Tuple(_)
      | Label(_)
      | ExplicitNonlabel
      | TupLabel(_)
      | Dot(_)
      | LivelitName(_)
      | Var(_)
      | Theorem(_)
      | Exists(_)
      | Forall(_)
      | FixF(_)
      | TyAlias(_)
      | Use(_)
      | TypAp(_)
      | DeferredAp(_)
      | If(_)
      | Seq(_)
      | Test(_)
      | HintedTest(_)
      | Filter(_)
      | Closure(_)
      | Cons(_)
      | ListConcat(_)
      | UnOp(_)
      | BinOp(_)
      | BuiltinFun(_)
      | TupleExtension(_)
      | Parens(_)
      | Projector(_)
      | Asc(_)
      | Standard(_)
      | Explore(_)
      | Module(_)
      | ModuleExp(_) => None
      };
    Exp.replace_all_ids(contracted);
  };
};

/* `step`: one evaluation step at the root of the goal, or, where
 * evaluation takes none, the redex there contracted (`Beta`). Evaluation
 * contracts a lambda or `let` itself whatever the argument, as a variable
 * pattern matches anything, but not a named function whose argument isn't
 * a value yet. The evaluator inlines the definitions it looks up, and the
 * goals it leaves name them again (`Definitions.fold`). */
module Eval = {
  let check =
      (~step: step_fn, ~env: Environment.t(Exp.t), goal: Exp.t)
      : result((step_result, list(Obligation.t)), ProofMark.t) => {
    let fold = Definitions.fold(env);
    switch (step(~env, ~at=Root, goal)) {
    | Some({auto_incoming, auto_outgoing, outgoing}) =>
      Ok((
        {
          auto_incoming:
            List.map(~f=((j, e)) => (j, fold(e)), auto_incoming),
          auto_outgoing:
            List.map(~f=((e, j)) => (fold(e), j), auto_outgoing),
          outgoing: fold(outgoing),
        },
        [],
      ))
    | None =>
      switch (Beta.redex(~env, goal)) {
      | Some(contracted) => Ok((rewritten(fold(contracted)), []))
      | None => Error(ProofMark.NothingToStep)
      }
    };
  };

  /* `evaluate`: steps anywhere in the goal until none applies, as many as
   * `Discharge.evaluate` allows. */
  let run =
      (~step: step_fn, ~env: Environment.t(Exp.t), goal: Exp.t)
      : result((step_result, list(Obligation.t)), ProofMark.t) => {
    let evaluated = Discharge.evaluate(~step, ~env, goal);
    Exp.fast_equal(evaluated, goal)
      ? Error(ProofMark.NothingToStep)
      : Ok((rewritten(Definitions.fold(env, evaluated)), []));
  };
};

// The walk

/* A rewrite, a step or `algebra` rewrites the goal at its root. With no
 * goal there is nothing to rewrite; a step that doesn't apply is marked
 * and passes the goal through. */
let check_rewrite =
    (
      ~ctx: SemanticCtx.t,
      ~id: Id.t,
      incoming: option(Exp.t),
      apply:
        Exp.t => result((step_result, list(Obligation.t)), ProofMark.t),
    )
    : (option(Exp.t), ProofMap.t) =>
  switch (incoming) {
  | None => (
      None,
      record(
        ~ctx,
        ~marks=[ProofMark.MissingIncoming],
        id,
        None,
        None,
        ProofMap.empty,
      ),
    )
  | Some(goal) =>
    switch (apply(goal)) {
    | Ok(({auto_incoming, auto_outgoing, outgoing}, obligations)) =>
      let outgoing = Some(outgoing);
      (
        outgoing,
        record(
          ~ctx,
          ~auto_incoming,
          ~auto_outgoing,
          ~obligations,
          id,
          incoming,
          outgoing,
          ProofMap.empty,
        ),
      );
    | Error(mark) => (
        incoming,
        record(~ctx, ~marks=[mark], id, incoming, incoming, ProofMap.empty),
      )
    }
  };

/* The facts a focus's body gets from the connectives around the
 * selected occurrence (`Occurrence.context`): rewriting `B` in `A && B`,
 * the proof may use `A`.
 *
 * Unconditionally that would prove `true == false`. With `p` defined so
 * that `step` proves `p() == !p()`, assuming `p()` rewrites `false` to
 * `!true`, `!p()`, `p()` and `true`, so `(p() && false) == (p() && true)`;
 * `and_false` and `and_true`, which hold at any term, make that
 * `false == p()`. The other connectives fall the same way (`false &&
 * p()` against `true && p()` needs only `step`). So the fact is guarded:
 * `!!A ==> A`. Citing it incurs `!!A` as a premise, and a rewrite that
 * never cites it is plain congruence. When the routine finds `A`
 * standard outright the guard is dropped and the fact is `A` itself.
 *
 * This is sound: nothing in the body proves `!!A` that the enclosing
 * scope couldn't, and with `!!A` the rewrite holds at every value `A`
 * can take (`false && B` and `false && B'` are both `false`). A side that
 * isn't standard leaves the fact inert, since no step splits on `!!e`.
 *
 * An `if`'s condition needs no guard: a branch is rewritten with the
 * same condition on both sides, so the two sides take the same branch,
 * and no rule settles an `if` whose condition isn't a value.
 *
 * A side that is itself a conjunction (a disjunction, for a negated one)
 * gives a fact per part, so a system `e1 && e2 && e3` gives the other
 * two equations however it is bracketed, as `and_assoc` makes the
 * bracketings equal. A part that mentions a variable bound between its
 * connective and the occurrence is about another variable of that name
 * and is dropped. */
module Given = {
  let facts =
      (~ctx: SemanticCtx.t, context: list(Occurrence.context)): list(Exp.t) => {
    let (_, sides) =
      List.fold_right(
        ~f=
          (entry: Occurrence.context, (bound_below, sides)) =>
            switch (entry) {
            | Binder(p, _) => (Pat.bound_vars(p) @ bound_below, sides)
            | Side(side) => (bound_below, [(side, bound_below), ...sides])
            },
        context,
        ~init=([], []),
      );
    let rec parts = (~negated, e: Exp.t): list(Exp.t) =>
      switch (Exp.term_of(e)) {
      | Parens(inner) => parts(~negated, inner)
      | BinOp(Bool(And), a, b) when !negated =>
        parts(~negated, a) @ parts(~negated, b)
      | BinOp(Bool(Or), a, b) when negated =>
        parts(~negated, a) @ parts(~negated, b)
      | _ => [e]
      };
    let negate = (e: Exp.t): Exp.t =>
      switch (Exp.term_of(ProofSyntax.unwrap(e))) {
      | UnOp(Bool(Not), inner) => inner
      | _ => Exp.fresh(UnOp(Bool(Not), e))
      };
    let standard_outright = e =>
      switch (Gate.standard(~ctx, [e])) {
      | ([], []) => true
      | _ => false
      };
    List.concat_map(
      ~f=
        ((side: Occurrence.side, bound_below)) =>
          parts(~negated=side.negated, side.source)
          |> List.filter(~f=part => !Exp.occurs_free_any(bound_below, part))
          |> List.map(~f=part => {
               let fact = side.negated ? negate(part) : part;
               /* The part keeps its ids, so the statics still type it
                * and `BoolReading` can read `p(0)` as a Bool. */
               side.guarded && !standard_outright(part)
                 ? Exp.fresh(
                     BinOp(Bool(Implies), Exp.fresh(Standard(part)), fact),
                   )
                 : fact;
             }),
      sides,
    );
  };

  let name = GivenName.name;
};

/* What each case of a split gets besides its pattern's bindings: for
 * `cases`, the case equation `scrut == pat` as `case_eq`; for
 * `induction`, the inductive hypotheses, with the facts that mention the
 * scrutinee out of scope. */
type case_facts =
  | CaseEquation
  | InductiveHypotheses;

/* Threads `incoming` through the proof tree, returning the outgoing goal
 * (if the proof propagates) and a proof map with an entry at every proof
 * sub-term id. */
let rec check =
        (
          ~step: step_fn,
          ~statics: ProofStatics.t,
          ~ctx: SemanticCtx.t,
          incoming: option(Exp.t),
          proof: Proof.t,
        )
        : (option(Exp.t), ProofMap.t) => {
  let id = Proof.rep_id(proof);
  switch (proof.term) {
  /* A hole is an unfinished proof, not an error: it passes the goal
   * through unmarked, so later steps keep working. */
  | EmptyHole => (
      incoming,
      record(~ctx, id, incoming, incoming, ProofMap.empty),
    )
  /* Unparseable proof text, or a multi-hole, whose children aren't proof
   * terms. */
  | Invalid(_)
  | MultiHole(_) => (
      incoming,
      record(
        ~ctx,
        ~marks=[ProofMark.MalformedProofTerm],
        id,
        incoming,
        incoming,
        ProofMap.empty,
      ),
    )
  | Seq(p1, p2) =>
    let (out1, m1) = check(~step, ~statics, ~ctx, incoming, p1);
    let (out2, m2) = check(~step, ~statics, ~ctx, out1, p2);
    (out2, record(~ctx, id, incoming, out2, ProofMap.union(m1, m2)));
  /* The parens node records the inner step's outgoing too, so the UI can
   * key off either id. */
  | Parens(p) =>
    let (out, m) = check(~step, ~statics, ~ctx, incoming, p);
    (out, record(~ctx, id, incoming, out, m));
  | AxiomStep({direction, equality, instantiation}) =>
    check_rewrite(
      ~ctx,
      ~id,
      incoming,
      Axiom.check(
        ~step,
        ~statics,
        ~ctx,
        ~origin=id,
        ~direction,
        ~equality,
        ~instantiation,
      ),
    )
  | AlgebriteStep(replacement) =>
    check_rewrite(
      ~ctx,
      ~id,
      incoming,
      Algebra.check(~step, ~statics, ~ctx, ~origin=id, ~replacement),
    )
  | EvalStep =>
    check_rewrite(
      ~ctx,
      ~id,
      incoming,
      Eval.check(~step, ~env=SemanticCtx.get_env(ctx)),
    )
  | Evaluate =>
    check_rewrite(
      ~ctx,
      ~id,
      incoming,
      Eval.run(~step, ~env=SemanticCtx.get_env(ctx)),
    )
  | Focus({index, selector, body}) =>
    check_focus(
      ~step,
      ~statics,
      ~ctx,
      ~id,
      incoming,
      index |> Option.map(~f=Annotated.term_of) |> Option.value(~default=0),
      selector,
      body,
    )
  | Forall(pat, body) =>
    check_forall(~step, ~statics, ~ctx, ~id, incoming, pat, body)
  | Assume(e, name, body) =>
    check_assume(~step, ~statics, ~ctx, ~id, incoming, e, name, body)
  /* Nothing is assumed, and the goal passes through. */
  | Have(e, _, sub, body) when is_hole(e) =>
    let (_, m_sub) = check(~step, ~statics, ~ctx, Some(e), sub);
    let (_, m_body) = check(~step, ~statics, ~ctx, incoming, body);
    (
      incoming,
      record(~ctx, id, incoming, incoming, ProofMap.union(m_sub, m_body)),
    );
  | Have(e, name, sub, body) =>
    check_have(~step, ~statics, ~ctx, ~id, incoming, e, name, sub, body)
  | Generalize(e, body) =>
    check_generalize(~step, ~statics, ~ctx, ~id, incoming, e, body)
  | Witness(v, body) =>
    check_witness(~step, ~statics, ~ctx, ~id, incoming, v, body)
  | Obtain(x, h, e, body) =>
    check_obtain(~step, ~statics, ~ctx, ~id, incoming, x, h, e, body)
  | Revert(e, instantiation, body) =>
    check_revert(~step, ~statics, ~ctx, ~id, incoming, e, instantiation, body)
  | Alias(x, e, body) =>
    check_alias(~step, ~statics, ~ctx, ~id, incoming, x, e, body)
  | Cases(scrut, cases) =>
    check_split(
      ~step,
      ~statics,
      ~ctx,
      ~id,
      incoming,
      scrut,
      CaseEquation,
      cases,
    )
  | Induction(scrut, cases) =>
    check_split(
      ~step,
      ~statics,
      ~ctx,
      ~id,
      incoming,
      scrut,
      InductiveHypotheses,
      cases,
    )
  };
}

/* A form that can't act on the goal: mark it, pass the goal through, and
 * check the body against the unchanged goal so later steps stay
 * meaningful. */
and pass_through =
    (~step, ~statics, ~ctx, ~id, ~marks, incoming, body)
    : (option(Exp.t), ProofMap.t) => {
  let (_, m) = check(~step, ~statics, ~ctx, incoming, body);
  (incoming, record(~ctx, ~marks, id, incoming, incoming, m));
}

/* A form whose body proves a goal of its own instead of the incoming one
 * (a peeled binder's body, a re-quantified or reverted goal). The body's partial result is about that goal, so the
 * form discharges the incoming goal only when the body reaches `true`;
 * otherwise the incoming goal passes through. */
and check_subgoal =
    (
      ~step,
      ~statics,
      ~ctx,
      ~body_ctx=ctx,
      ~id,
      ~marks=[],
      ~obligations=[],
      incoming,
      subgoal: option(Exp.t),
      body,
    )
    : (option(Exp.t), ProofMap.t) => {
  let (out_body, m) = check(~step, ~statics, ~ctx=body_ctx, subgoal, body);
  let outgoing = is_true(out_body) ? out_body : incoming;
  (outgoing, record(~ctx, ~marks, ~obligations, id, incoming, outgoing, m));
}

/* `at <selector> index <n> do <body> end`: the body is a chain of its
 * own whose incoming goal is the selected occurrence, and the focus's
 * outgoing is the goal with that occurrence replaced by the body's
 * outgoing. Every step of the body relates its goals by `==`, so by
 * congruence the replaced goal equals the incoming one. The body's
 * outgoing keeps its ids in the result; its ids are the occurrence's own
 * or fresh, since every rewrite step freshens what it writes.
 *
 * The occurrence may sit under binders of the goal (a `fun`, a
 * `forall`, a `let` body, a case arm). In the body each variable they
 * bind is fresh and arbitrary: it is bound to itself in the env and the
 * facts that mention its name are dropped, since they are about an
 * outer variable of that name. Rewriting under a binder is then sound
 * when the body's steps hold for everything the variable can stand for
 * there:
 *   - a `forall`'s variable ranges over standard values, so it is
 *     standard;
 *   - a `fun`'s or `fix`'s isn't, whatever its type. β contracts a
 *     lambda at any argument, so the parameter may stand for a term that
 *     isn't standard, and it is marked unevaluated. Otherwise
 *     `(fun x -> x - x)(loop(0))` would rewrite to `0` under the lambda
 *     and, by β, `loop(0) - loop(0) == 0`;
 *   - a `let`'s and a case arm's are standard when the routine judges
 *     what they destructure standard with no conditions.
 * A step that needs an unevaluated variable standard (a split, an
 * instantiation) leaves a `!!` condition, and `algebra` refuses it.
 * Steps that hold at any term (`refl`, `step`, β) stay free. So two
 * functions are shown equal only by steps that hold at every term; there
 * is no pointwise proof.
 *
 * A selector can also name a run of operands of an associative operator
 * (`b + c` in `a + b + c`). The body starts from the run, grouped as the
 * selector is, and the chain is put back together as the parser groups
 * it. Regrouping these operators keeps the operands in order, so it
 * changes neither the value nor which error comes first.
 *
 * The occurrence may also sit in one operand of `&&`, `||`, `==>` or an
 * `if`; the body then gets the other operand as the fact `given`
 * (`Given`).
 *
 * A selector with no such occurrence is marked, the goal passes through,
 * and the body is checked with no goal. */
and check_focus =
    (~step, ~statics, ~ctx, ~id, incoming, index, selector, body)
    : (option(Exp.t), ProofMap.t) => {
  let env = SemanticCtx.get_env(ctx);
  let target =
    Option.bind(incoming, ~f=goal =>
      Occurrence.nth_env_target(~statics, ~env, selector, index, goal)
      |> Option.map(~f=target => (goal, target))
    );
  switch (incoming, target) {
  | (None, _) =>
    check_subgoal(
      ~step,
      ~statics,
      ~ctx,
      ~id,
      ~marks=[ProofMark.MissingIncoming],
      None,
      None,
      body,
    )
  | (Some(_), None) =>
    let (_, m) = check(~step, ~statics, ~ctx, None, body);
    (
      incoming,
      record(
        ~ctx,
        ~marks=[
          ProofMark.PatternNotFound({
            selector,
            index,
          }),
        ],
        id,
        incoming,
        incoming,
        m,
      ),
    );
  | (Some(_), Some((goal, target))) =>
    let unknown = Typ.fresh(Unknown(Internal));
    let typ_of = (e: Exp.t) =>
      statics.typ(Exp.rep_id(e)) |> Option.value(~default=unknown);
    let standard_outright = (ctx, e) =>
      switch (Gate.standard(~ctx, [e])) {
      | ([], []) => true
      | _ => false
      };
    let open_binder = (ctx, (p, source): (Pat.t, Occurrence.binder_source)) => {
      let (ty, standard) =
        switch (source) {
        | Quantified => (unknown, true)
        | Parameter => (unknown, false)
        | Destructures(e) => (typ_of(e), standard_outright(ctx, e))
        };
      let ctx = bind(ctx, p, ty);
      standard ? ctx : SemanticCtx.mark_unevaluated(Pat.bound_vars(p), ctx);
    };
    let context =
      Occurrence.context(Exp.rep_id(Occurrence.node(target)), goal);
    let body_ctx =
      List.fold_left(
        ~f=
          (ctx, entry: Occurrence.context) =>
            switch (entry) {
            | Binder(p, source) => open_binder(ctx, (p, source))
            | Side(_) => ctx
            },
        ~init=ctx,
        context,
      );
    let givens = Given.facts(~ctx=body_ctx, context);
    let body_ctx =
      List.foldi(
        ~f=
          (i, ctx, statement) =>
            SemanticCtx.add_hypothesis(
              ctx,
              Given.name(~count=List.length(givens), i),
              statement,
            )
            |> fst,
        ~init=body_ctx,
        givens,
      );
    let (out_body, m) =
      check(
        ~step,
        ~statics,
        ~ctx=body_ctx,
        Some(Occurrence.exp(target)),
        body,
      );
    let outgoing =
      switch (out_body) {
      | Some(out) => Some(Occurrence.replace(target, goal, out))
      | None => incoming
      };
    (outgoing, record(~ctx, id, incoming, outgoing, m));
  };
}

/* The binder comes from the incoming goal. A different name written in
 * the proof renames it, unless the goal already uses that name. */
and check_forall = (~step, ~statics, ~ctx, ~id, incoming, pat, body) => {
  /* `forall (x : T !! h) =>` also gives the body the fact `h : !!x`.
   * Quantifiers range over standard values, so it holds. */
  let (pat, fact) =
    switch (Pat.standard_fact(pat)) {
    | Some((p, h)) => (p, ProofSyntax.pat_to_name(h))
    | None => (pat, None)
    };
  switch (Option.map(~f=peel_binder, incoming)) {
  | None =>
    check_subgoal(
      ~step,
      ~statics,
      ~ctx,
      ~id,
      ~marks=[ProofMark.MissingIncoming],
      None,
      None,
      body,
    )
  | Some(Some((p, t, inner))) =>
    let open_body = (p, inner) => {
      let body_ctx = bind(ctx, p, t);
      let body_ctx =
        switch (fact) {
        | Some(h) =>
          fst(SemanticCtx.add_hypothesis(body_ctx, h, Exp.standard_fact(p)))
        | None => body_ctx
        };
      check_subgoal(
        ~step,
        ~statics,
        ~ctx,
        ~body_ctx,
        ~id,
        incoming,
        Some(inner),
        body,
      );
    };
    switch (ProofSyntax.pat_to_name(p), ProofSyntax.pat_to_name(pat)) {
    | (Some(from), Some(to_)) when !String.equal(from, to_) =>
      if (Exp.occurs_free_any([to_], inner)) {
        check_subgoal(
          ~step,
          ~statics,
          ~ctx,
          ~id,
          ~marks=[ProofMark.BinderCaptures({var: to_})],
          incoming,
          incoming,
          body,
        );
      } else {
        let renamed =
          Pat.map_term(
            ~f_pat=
              (continue, q: Pat.t) =>
                switch (Pat.term_of(q)) {
                | Var(x) when String.equal(x, from) => {
                    ...q,
                    term: Var(to_),
                  }
                | _ => continue(q)
                },
            p,
          );
        /* `to_` maps to itself so that substitution renames an inner
         * binder that would capture it. */
        let inner =
          Substitution.in_exp(
            Environment.of_bindings([
              (to_, Exp.fresh(Var(to_))),
              (from, Exp.fresh(Var(to_))),
            ]),
            inner,
          );
        open_body(renamed, inner);
      }
    | _ => open_body(p, inner)
    };
  /* No binder to peel: mark it, but let the body keep working on the goal
   * as is. */
  | Some(None) =>
    check_subgoal(
      ~step,
      ~statics,
      ~ctx,
      ~id,
      ~marks=[ProofMark.ExpectedForallGoal],
      incoming,
      incoming,
      body,
    )
  };
}

/* Implication intro: with goal `A ==> B` where `e` is A (modulo the
 * definitions in scope), hypothesize `e` and prove B. On any other goal
 * the step is refused and the body keeps the goal; `have` introduces a
 * fact on any goal. A hole for `e` assumes nothing yet, so the goal
 * passes through unmarked, as for `have`. */
and check_assume = (~step, ~statics, ~ctx, ~id, incoming, e, name, body) => {
  let implication =
    switch (Option.bind(incoming, ~f=ProofSyntax.implication)) {
    | Some((a, _)) as implication
        when
          Exp.fast_equal(a, e)
          || MatchExp.equal_modulo(~defs=SemanticCtx.get_env(ctx), a, e) => implication
    | Some(_)
    | None => None
    };
  switch (implication) {
  | Some((a, b)) =>
    /* The hypothesis shadows any enclosing one of the same name. A hole
     * in the name slot binds nothing. */
    let body_ctx =
      switch (Hyp.name(name)) {
      | Some(h) => SemanticCtx.add_hypothesis(ctx, h, e) |> fst
      | None => ctx
      };
    let (_, m) = check(~step, ~statics, ~ctx=body_ctx, Some(b), body);
    /* Assuming the goal's antecedent proves the implication once the
     * body proves its consequent, so the block steps to `true` as a split
     * does, and an unfinished body is caught as an open case is
     * (`ProofMap.cases_closed`). Its body's result would not equal the
     * implication: in a focus it would replace it. */
    let outgoing = Some(Exp.temp(Atom(Bool(true))));
    /* `==>` is a Bool, and only a standard antecedent makes assuming it
     * sound: unrestricted, `L = fix x -> x ==> false` would prove
     * `L ==> false`, which is `L` itself, and then `false` (Curry's
     * paradox). The step needs `a` standard, as an obligation the proof
     * can leave for later. */
    let obligations =
      Gate.obligations(~step, ~ctx, ~origin=id, Gate.standard(~ctx, [a]));
    (outgoing, record(~ctx, ~obligations, id, incoming, outgoing, m));
  | None =>
    let marks =
      is_hole(e)
        ? [] : [ProofMark.ExpectedImplicationGoal({assumption: e})];
    check_subgoal(
      ~step,
      ~statics,
      ~ctx,
      ~id,
      ~marks,
      incoming,
      incoming,
      body,
    );
  };
}

/* `have <name> = <exp> proof <subproof> => <body>`, the cut rule. With incoming
 * goal `G` it incurs two obligations, both recorded on the have's own
 * node, as a two-condition axiom would:
 *
 *   1. prove `<exp>` in the enclosing scope (if the subproof could cite
 *      the have's own hypothesis, `have h = P proof <cite h> => ...`
 *      would prove anything);
 *   2. prove `G` in the scope extended with `<exp>`, named <name>.
 *
 * Obligation 1 is dropped when the subproof reaches `true` with a clean
 * subtree, obligation 2 when the body does. An open premise is a Pending
 * obligation, not a broken step, so the form has no marks.
 *
 * Obligation 1 can also be discharged like any other, so an
 * already-known `<exp>` needs no subproof. Obligation 2 can't: its scope
 * contains the new hypothesis, and lookup would discharge it
 * whenever `G` equals `<exp>`, trivially.
 *
 * The hypothesis is installed whether or not the subproof is finished,
 * so obligations incurred by steps inside the body can discharge against
 * it by lookup.
 *
 * The outgoing is the body's, so obligation 2 is Pending exactly when
 * the have's own outgoing is not a clean `true`, i.e. when
 * `full_status_of_proof` already reads Incomplete; a pending second
 * premise never reads as ProvenModulo. The one shape this misreports is
 * `Seq(Have(...), tail)` with the goal closed in the tail, which is
 * outside the have's scope anyway and which the stepper never writes. */
and check_have = (~step, ~statics, ~ctx, ~id, incoming, e, name, sub, body) => {
  let proves = (out, m, p) =>
    is_true(out)
    && ProofMap.proof_is_clean(m, p)
    && ProofMap.cases_closed(m, p);
  let (out_sub, m_sub) = check(~step, ~statics, ~ctx, Some(e), sub);
  let sub_obligations =
    proves(out_sub, m_sub, sub)
      ? []
      : [Discharge.obligation(~step, ~ctx, ~origin=id, ~kind=Premise, e)];
  /* As for `assume`: the fact shadows any enclosing one of the same name,
   * and a hole in the name slot binds nothing. */
  let body_ctx =
    switch (Hyp.name(name)) {
    | Some(h) => SemanticCtx.add_hypothesis(ctx, h, e) |> fst
    | None => ctx
    };
  let (out_body, m_body) =
    check(~step, ~statics, ~ctx=body_ctx, incoming, body);
  /* In the extended scope, so the panel's local context for this row
   * shows the `have` hypothesis. */
  let body_obligations =
    switch (incoming) {
    | Some(goal) when !proves(out_body, m_body, body) => [
        Obligation.{
          origin: id,
          kind: Premise,
          bindings: SemanticCtx.get_ctx(body_ctx).entries,
          goal,
          discharge: Pending,
        },
      ]
    | Some(_)
    | None => []
    };
  (
    out_body,
    record(
      ~ctx,
      ~obligations=sub_obligations @ body_obligations,
      id,
      incoming,
      out_body,
      ProofMap.union(m_sub, m_body),
    ),
  );
}

/* Re-quantify an already-peeled binder x: with incoming goal G, the
 * body's incoming goal is `forall x -> G`. Soundness: `forall x -> G`
 * denoting true entails G at the ambient x.
 *
 * Capture: inside the body, every fact whose statement mentions x
 * (assume-hypotheses, case_eq, IHs) is about the
 * old x, so those entries are removed from the body's scope. One filter
 * over the theorem namespace covers both `Discharge.lookup` and rule
 * lookup (`ProofCtx.of_theorem_ctx`). The test is free occurrence, so a
 * lemma `forall x -> ...` that binds its own x stays available. */
and check_generalize = (~step, ~statics, ~ctx, ~id, incoming, e, body) => {
  /* Every variable in scope, the proof's binders included, is in the env. */
  let in_scope =
    ProofSyntax.exp_to_name(e)
    |> OptUtil.filter(x =>
         Option.is_some(Environment.lookup(SemanticCtx.get_env(ctx), x))
       );
  switch (incoming, in_scope) {
  | (None, _) =>
    pass_through(
      ~step,
      ~statics,
      ~ctx,
      ~id,
      ~marks=[ProofMark.MissingIncoming],
      None,
      body,
    )
  | (Some(_), None) when is_hole(e) =>
    pass_through(~step, ~statics, ~ctx, ~id, ~marks=[], incoming, body)
  /* The argument isn't a bare in-scope variable. */
  | (Some(_), None) =>
    pass_through(
      ~step,
      ~statics,
      ~ctx,
      ~id,
      ~marks=[ProofMark.MalformedGeneralize],
      incoming,
      body,
    )
  | (Some(goal), Some(x)) =>
    /* The binder keeps x's type, so the body's re-peel binds x as it was
     * bound, and an `algebra` step can still verify arithmetic on it. */
    let binder =
      switch (Ctx.lookup_var(SemanticCtx.get_ctx(ctx), x)) {
      | Some({typ: {term: Unknown(_), _}, _})
      | None => Pat.fresh(Var(x))
      | Some({typ, _}) => Pat.fresh(Asc(Pat.fresh(Var(x)), typ))
      };
    let subgoal = Exp.fresh(Forall(binder, goal));
    /* x's own binder entry stays: it is inert once no fact mentions it
     * (its env binding is the identity `x ↦ Var(x)`), and the body's
     * re-peel of the new binder rebinds it anyway. */
    let body_ctx = forget_facts_mentioning([x], ctx);
    check_subgoal(
      ~step,
      ~statics,
      ~ctx,
      ~body_ctx,
      ~id,
      incoming,
      Some(subgoal),
      body,
    );
  };
}

/* Existential intro: with goal `exists x -> P`, the body proves `P[v/x]`.
 * Quantifiers range over standard values, so the step needs `v`
 * standard. A witness that doesn't work leaves the body unprovable; it
 * says nothing about the goal. */
and check_witness = (~step, ~statics, ~ctx, ~id, incoming, v, body) =>
  switch (incoming, Option.bind(incoming, ~f=peel_exists)) {
  | (None, _) =>
    pass_through(
      ~step,
      ~statics,
      ~ctx,
      ~id,
      ~marks=[ProofMark.MissingIncoming],
      None,
      body,
    )
  | (Some(_), _) when is_hole(v) =>
    pass_through(~step, ~statics, ~ctx, ~id, ~marks=[], incoming, body)
  | (Some(_), None) =>
    pass_through(
      ~step,
      ~statics,
      ~ctx,
      ~id,
      ~marks=[ProofMark.ExpectedExistsGoal],
      incoming,
      body,
    )
  | (Some(_), Some((x, _, inner))) =>
    let obligations =
      Gate.obligations(~step, ~ctx, ~origin=id, Gate.standard(~ctx, [v]));
    let instance =
      Substitution.in_exp(Environment.of_bindings([(x, v)]), inner);
    check_subgoal(
      ~step,
      ~statics,
      ~ctx,
      ~id,
      ~obligations,
      incoming,
      Some(instance),
      body,
    );
  }

/* Existential elim: with the fact `exists y -> P` in scope, the body
 * proves the same goal for a fresh `x`, given `P[x/y]` as the fact <h>.
 * `x` stands for a value the fact says exists, so it is standard. It
 * must not occur in the goal or the fact, and the body's result reaches the goal
 * only as `true`, so nothing about `x` leaks out. The fact is found as
 * `revert` finds it. */
and check_obtain = (~step, ~statics, ~ctx, ~id, incoming, x, h, e, body) => {
  let fail = mark =>
    pass_through(~step, ~statics, ~ctx, ~id, ~marks=[mark], incoming, body);
  switch (
    incoming,
    cited_fact(~ctx, e),
    ProofSyntax.pat_to_name(x),
    Hyp.name(h),
  ) {
  | (None, _, _, _) => fail(ProofMark.MissingIncoming)
  | (Some(_), _, None, _)
  | (Some(_), _, _, None) =>
    pass_through(~step, ~statics, ~ctx, ~id, ~marks=[], incoming, body)
  | (Some(_), Error(_), _, _) when is_hole(e) =>
    pass_through(~step, ~statics, ~ctx, ~id, ~marks=[], incoming, body)
  | (Some(_), Error(mark), _, _) => fail(mark)
  | (Some(goal), Ok(fact), Some(x), Some(h)) =>
    switch (peel_exists(fact)) {
    | None => fail(ProofMark.ExpectedExistsFact)
    | Some(_)
        when
          Exp.occurs_free_any([x], goal) || Exp.occurs_free_any([x], fact) =>
      fail(ProofMark.BinderCaptures({var: x}))
    | Some((y, ty, inner)) =>
      let instance =
        Substitution.in_exp(
          Environment.of_bindings([
            (x, Exp.fresh(Var(x))),
            (y, Exp.fresh(Var(x))),
          ]),
          inner,
        );
      let body_ctx = bind(ctx, Pat.fresh(Var(x)), ty);
      let body_ctx = SemanticCtx.add_hypothesis(body_ctx, h, instance) |> fst;
      check_subgoal(
        ~step,
        ~statics,
        ~ctx,
        ~body_ctx,
        ~id,
        incoming,
        incoming,
        body,
      );
    }
  };
}

/* Move an in-scope fact back into the goal, the inverse of assume's
 * implication intro. With incoming goal `G` and an in-scope fact `F`
 * matching the cited argument, the body's incoming goal is `F ==> G`.
 *
 * No obligation: `F` holds in this scope, so under the Kleene reading
 * `F ==> G` denotes exactly what `G` denotes. The step only moves a fact
 * from the context into the goal, where eval and rewrite steps can
 * compute with it.
 *
 * The fact stays in scope and citable (by lookup and, through the
 * boolean reading, as a rewrite rule). That is what makes the ex falso
 * idiom work: revert the contradictory fact, rewrite it with other facts
 * (e.g. a `case_eq`) until the antecedent evaluates to `false`, and
 * `false ==> G` evaluates to `true`.
 *
 * With `with x = v`, the antecedent is the fact instantiated at `v`,
 * and the step needs `v` standard, as an axiom step needs its
 * instantiations: `forall x -> F(x)` holds in this scope, so `F(v)` does
 * for a standard `v`, so `F(v) ==> G` denotes what `G` denotes.
 *
 * The fact is found by `cited_fact`, so the cited expression must name
 * it as it stands. A failure marks the step and passes the goal
 * through. */
and check_revert =
    (~step, ~statics, ~ctx, ~id, incoming, e, instantiation, body) => {
  open Result.Syntax;
  let instantiate = (fact, (var, inst)) => {
    let* x =
      ProofSyntax.exp_to_name(var)
      |> Result.of_option(
           ~error=ProofMark.RevertFactNotQuantified({var: "?"}),
         );
    let+ instantiated =
      ProofRule.instantiate_binder(x, inst, fact)
      |> Result.of_option(~error=ProofMark.RevertFactNotQuantified({var: x}));
    (
      instantiated,
      Gate.obligations(
        ~step,
        ~ctx,
        ~origin=id,
        Gate.standard(~ctx, [inst]),
      ),
    );
  };
  let fail = mark =>
    pass_through(~step, ~statics, ~ctx, ~id, ~marks=[mark], incoming, body);
  switch (incoming, cited_fact(~ctx, e)) {
  | (None, _) => fail(ProofMark.MissingIncoming)
  | (Some(_), Error(_)) when is_hole(e) =>
    pass_through(~step, ~statics, ~ctx, ~id, ~marks=[], incoming, body)
  | (Some(_), Error(mark)) => fail(mark)
  | (Some(goal), Ok(fact)) =>
    let antecedent =
      switch (instantiation) {
      | None => Ok((fact, []))
      | Some(instantiation) => instantiate(fact, instantiation)
      };
    switch (antecedent) {
    | Error(mark) => fail(mark)
    | Ok((antecedent, obligations)) =>
      /* An `ih_` fact is a copy of the goal, ids included, and a focus
       * replaces its target by id. */
      let antecedent = Exp.replace_all_ids(antecedent);
      check_subgoal(
        ~step,
        ~statics,
        ~ctx,
        ~id,
        ~obligations,
        incoming,
        Some(Exp.fresh(BinOp(Bool(Implies), antecedent, goal))),
        body,
      );
    };
  };
}

/* `alias <name> = <fact> => <body>` names a fact after the fact.
 * Auto-installed facts have fixed names and shadow, so a nested split
 * hides the enclosing one's `case_eq`; this resolves `<fact>` as `revert`
 * does and installs the same proposition again under `<name>` for the
 * body's scope.
 *
 * Nothing new is assumed, so there is no obligation, and the outgoing is
 * the body's. An unresolvable fact gets the mark `revert` would give it,
 * and the body is checked against the unchanged goal. A hole in the name
 * slot names nothing, so the step is then a no-op rather than a broken
 * one. */
and check_alias = (~step, ~statics, ~ctx, ~id, incoming, x, e, body) => {
  switch (cited_fact(~ctx, e), Hyp.name(x)) {
  | (Error(mark), _) =>
    pass_through(~step, ~statics, ~ctx, ~id, ~marks=[mark], incoming, body)
  | (Ok(fact), name) =>
    let body_ctx =
      switch (name) {
      | Some(h) => SemanticCtx.add_hypothesis(ctx, h, fact) |> fst
      | None => ctx
      };
    let (out_body, m) =
      check(~step, ~statics, ~ctx=body_ctx, incoming, body);
    (out_body, record(~ctx, id, incoming, out_body, m));
  };
}

/* A split on `scrut` in the incoming goal: `cases` or `induction`.
 *
 * Each case's body is checked against the goal with `scrut` replaced by
 * the case's pattern, in a scope extended with the pattern's bindings
 * and the split's `case_facts`. If the cases are exhaustive, the split's
 * outgoing is `true`; an unfinished case keeps the proof incomplete. The
 * split node itself is marked for empty cases, non-exhaustive cases and
 * an untyped scrutinee; per-case failures are marked on the cases.
 *
 * `induction` on a computed `scrut` is induction on a fresh variable
 * standing for it: replacing `scrut` throughout the goal is the same
 * substitution, and with no case equation and no fact about `scrut` in
 * scope, nothing ties a case's pattern back to `scrut`'s actual value.
 * Either way `scrut` has to be standard (`Gate.scrutinee`), as a
 * quantified variable is.
 *
 * Exhaustiveness here is stricter than the edit-time check in the
 * statics: a column whose type is `Unknown` is refused rather than
 * treated as vacuously covered (`Coverage.check(~strict_unknown)`),
 * because certifying a proof is not the same as marking an error. */
and check_split =
    (
      ~step,
      ~statics,
      ~ctx,
      ~id,
      incoming,
      scrut: Exp.t,
      case_facts: case_facts,
      cases: list((Pat.t, Proof.t)),
    )
    : (option(Exp.t), ProofMap.t) => {
  let tyctx = SemanticCtx.get_ctx(ctx);
  let gate_obligations = Gate.scrutinee(~step, ~ctx, ~origin=id, scrut);
  let scrut_id = Exp.rep_id(scrut);
  /* The statics record the scrutinee's type when elaborating the
   * theorem. When they leave the type unknown, it is read off the
   * checker's ctx, which may bind the variable at a known type.
   * Only a variable or an ascription is read, never the cases, so an
   * untyped `forall b -> | true | false` stays refused. Unknown means
   * unknown at the head: `[?]` still gives coverage a list shape. */
  let scrut_ty = {
    let head_unknown = ty =>
      switch (Typ.term_of(ty)) {
      | Unknown(_) => true
      | _ => false
      };
    let rec ctx_ty = (e: Exp.t): option(Typ.t) =>
      switch (Exp.term_of(e)) {
      | Parens(inner) => ctx_ty(inner)
      | Asc(inner, t) =>
        switch (Typ.term_of(t)) {
        | Unknown(_) => ctx_ty(inner)
        | _ => Some(statics.typ(Exp.rep_id(e)) |> Option.value(~default=t))
        }
      | Var(x) =>
        Ctx.lookup_var(tyctx, x)
        |> Option.map(~f=(entry: Ctx.var_entry) => entry.typ)
      | _ => None
      };
    let statics_ty =
      statics.typ(scrut_id)
      |> Option.value(~default=Typ.fresh(Unknown(Internal)));
    switch (ctx_ty(scrut)) {
    | Some(ty) when head_unknown(statics_ty) && !head_unknown(ty) => ty
    | _ => statics_ty
    };
  };
  let scrut_co_ctx =
    statics.co_ctx(scrut_id) |> Option.value(~default=CoCtx.empty);
  let induction_ctx =
    SemanticCtx.map_ctx(
      _ => Ctx.forget_facts(Induction.mentions(scrut), tyctx),
      ctx,
    );
  /* The goal and scope of the case for `pat`. A pattern with a wildcard
   * has no expression to put in the scrutinee's place, so its case proves
   * the goal for the scrutinee as it is, with no case equation and no
   * inductive hypotheses: proving it for an arbitrary value is stronger,
   * so it covers whatever the other cases don't. */
  let case = (pat: Pat.t) => {
    let wild = Pat.has_wild(pat);
    let added_vars = pat |> Pat.bindings |> Binding.variable_names;
    let replace_scrut = (by: Pat.t, goal: Exp.t) =>
      Induction.replace(
        statics,
        scrut,
        scrut_co_ctx,
        Exp.of_pat(by),
        by |> Pat.bindings |> CoCtx.of_bindings,
        added_vars,
        goal,
      );
    let case_ctx =
      switch (case_facts) {
      /* The case equation, absent when the pattern's variables capture
       * the scrutinee or it has a wildcard. */
      | CaseEquation =>
        let case_ctx = bind(ctx, pat, scrut_ty);
        wild || CoCtx.has_any(scrut_co_ctx, added_vars)
          ? case_ctx
          : SemanticCtx.add_hypothesis(
              case_ctx,
              "case_eq",
              Exp.fresh(BinOp(Poly(Equals), scrut, Exp.of_pat(pat))),
            )
            |> fst;
      | InductiveHypotheses =>
        let goal = incoming |> Option.value(~default=Exp.fresh(EmptyHole));
        let ihs =
          (wild ? [] : Induction.hypotheses(statics, scrut_ty, pat))
          |> List.filter_map(~f=h =>
               replace_scrut(h, goal)
               |> Option.map(~f=ih => (Induction.hypothesis_name(h), ih))
             );
        List.fold_left(
          ~f=
            (ctx, (name, ih)) =>
              SemanticCtx.add_hypothesis(ctx, name, ih) |> fst,
          ~init=bind(induction_ctx, pat, scrut_ty),
          ihs,
        );
      };
    /* `replace_scrut` gives no goal when a pattern variable would capture
     * a use in the goal away from the scrutinee. */
    let case_goal =
      wild ? incoming : Option.bind(incoming, ~f=replace_scrut(pat));
    let captured =
      switch (incoming, case_goal) {
      | (Some(goal), None) =>
        let free_in = (e, x) => Exp.occurs_free_any([x], e);
        Some(
          List.find(
            ~f=x => free_in(goal, x) && !free_in(scrut, x),
            added_vars,
          )
          |> Option.value(~default="?"),
        );
      | (Some(_), Some(_))
      | (None, _) => None
      };
    (case_goal, case_ctx, captured);
  };
  let pats = List.map(~f=fst, cases);
  let checked =
    List.map(
      ~f=
        ((pat, body)) => {
          let (case_goal, case_ctx, captured) = case(pat);
          (check(~step, ~statics, ~ctx=case_ctx, case_goal, body), captured);
        },
      cases,
    );
  /* One mark per name, so each refused arm can say why. */
  let captures =
    List.filter_map(~f=snd, checked)
    |> ListUtil.dedup
    |> List.map(~f=var => ProofMark.BinderCaptures({var: var}));
  /* Strict mode also catches nested `Unknown`s, e.g. an ADT whose
   * payload type is a hole. */
  let constraints =
    List.filter_map(
      ~f=pat => statics.pat_constraint(Pat.rep_id(pat)),
      pats,
    );
  let is_exhaustive =
    Poly.equal(
      Coverage.check(~strict_unknown=true, constraints, scrut_ty).
        exhaustiveness,
      Exhaustive,
    );
  let marks =
    captures
    @ (
      switch (is_exhaustive, Typ.term_of(scrut_ty)) {
      | (true, _) => []
      /* Covers a missing type too, which falls back to
       * `Unknown(Internal)` above. */
      | (false, Unknown(_)) => [ProofMark.InductionScrutineeUntyped]
      | (false, _) => [ProofMark.InductionNotExhaustive]
      }
    );
  /* The step's conclusion is the goal itself, so it steps to `true`
   * whether or not its cases are finished; an open case keeps the
   * proof incomplete (`ProofMap.status_of_proof`). A split with no
   * cases is exhaustive only on a type with no values, where the
   * goal holds vacuously. */
  let outgoing =
    is_exhaustive ? Some(Exp.temp(Atom(Bool(true)))) : incoming;
  let m =
    List.fold_left(
      ~f=(acc, ((_, m), _)) => ProofMap.union(acc, m),
      ~init=ProofMap.empty,
      checked,
    );
  (
    outgoing,
    record(
      ~ctx,
      ~marks,
      ~obligations=gate_obligations,
      id,
      incoming,
      outgoing,
      m,
    ),
  );
};
