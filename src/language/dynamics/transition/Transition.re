open Util;
open PatternMatch;

/* Transition.re

   ##########################################
   #   How to add / edit transition rules   #
   ##########################################

   This module defines the evaluation semantics of Hazel in terms of small step
   evaluation. These small steps are wrapped up into a big step in Evaluator.re.

   I'll use the Seq case as an example:

    | Seq(d1, d2) =>
        let. _ = otherwise(d1 => Seq(d1, d2))
        and. _ = req_final(req(env), 0, d1);
        Step({expr: d2, state, kind: Seq, final: false});


    Each step semantics starts with a `let. () = otherwise(...)` that defines how
    to wrap the expression back up if the step couldn't be evaluated.

    This is followed by a series of `and. d1' = req_final(req(env), <i>, <d1>)`
    which indicate that in order to evaluate the step, <d1> must be final. Note that
    if successful, d1' will be the fully-evaluated version of d1. The sub-expressions
    are all enumerated by the <i> field, so i=0 indicates that it is the first
    sub-expression, i=1 the second etc.

    If there are any sub-expressions that are not requirements, and therefore not
    guaranteed to be run, you should add a `let.wrap_closure () = env` to ensure that
    the closure isn't lost if the expression is indet.

    Finally, we have the Step construct that defines the actual step. Note "Step"s
    should be used if and only if they change the expression. If they do not change
    the expression, use `Constructor` or `Indet`.

    The step defines firstly, a `() => ...` function giving the result of the step,
    secondly a `kind`, that describes the step (which will be used in the stepper)

    Lastly, the `value` field allows for some speeding up of the evaluator. If you
    are unsure, it is always safe to put `is_value: false`.

    `is_value: true` guarantees:
      - if all requirements are values, then the output will be a value
      - if some requirements are indet, then the output will be indet

    A value is either a literal, or a function with a closure, or a type function.
    (functions without closures immediately inside them do not count as values).


    ############################
    #   How Transition works   #
    ############################

    The following are technical details that for most purposes can be ignored.

    ## Motivation

    Most of the complication in Transition.re comes from combining small-step and
    big-step evaluation. This is annoying because they have different requirements:
      - big-step needs to be fast
          - big-step cannot re-traverse expressions (used to just be for perf,
            but also now prevents double-probes)
          - big-step is not a sequence of small-steps - big-step should never
            re-wrap substeps in their expression context
      - small-step is nondeterministic, and needs to be able to happen in any subexpression

    ## High-Level Idea

    At each point in evaluation we need to
      - check what class of expression we're looking at
      - evaluate all subexpressions
      - make a call whether to take a step or not take a step
          - If we take a step, we might get a new form that needs to take more steps
            so we go back to the top
          - If we don't need to take a step, subexpressions might have taken a step,
            so we can't just stop, we need to rewrap the result of subexpression evaluation

     Because each expression could either take a step or not, this means we always need
     two continuations making it feel like a monadic double-bind which idk if that's something
     that exists. For example, we could consider the type of the plus_case to be:

        list_concat_case: ((result(exp), result(exp)), (exp, exp) -> result(exp), (exp, exp) -> result(exp) )

    which is almost a monadic bind, but not quite.

    The fallback expression wrapper is fed in using `otherwise`, and because this fallback
    expression wrapper needs to be passed through the whole applicative, and at each step needs
    to be filled with the values of d1' and d2' , the types in the applicative become a little
    horrendous. requirements('a, 'b), 'a represents the type of the arguments for the step, normal
    monad style. 'b  represents the type of f2, after it has had all the arguments passed in so far.

    let. which is called last, is expecting 'b  to be a DHExp.t, as in it's expecting f2 to have
    been fully applied by this point, and (and.) is expecting to be able to apply an argument and
    turn f2 from 'c => 'b  into 'b.
   */

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type step_kind =
  | InvalidStep
  | VarLookup
  | Seq
  | LetBind(string)
  | TheoremBind
  | RecordTheorem
  | WrapClosure
  | FixUnwrap
  | FixClosure
  | UpdateTest
  | TypFunAp
  | FunAp
  | DeferredAp
  | AscriptionAp
  | BuiltinWrap
  | BuiltinAp(string)
  | UnOp(Operators.op_un)
  | BinOp(Operators.op_bin)
  | MarkIncomparable
  | Dot
  | Conditional(bool)
  | Projection
  | TupleExtension
  | ListCons
  | ListConcat
  | CaseApply
  | CompleteClosure
  | CompleteFilter
  | Ascription
  | RemoveTypeAlias
  | RemoveUse
  | RemoveParens
  | RemoveExplicitNonlabel
  | ModuleBind(string)
  | ModuleDiscardExp;

/* Whether a step interprets the user's program (Proper) or performs
   implementation bookkeeping that the surface semantics treats as
   invisible (Administrative). Administrative steps with `may_delegate`
   can rebuild a redex under its own id (rewrap here; fast_copy in
   Ascriptions), re-evaluating user syntax as a CONTINUATION of its
   enclosing observation span rather than a fresh event (at most one
   open span per (id, call-stack) key — see
   Evaluator.eval_3_record_probe_sample).

   Distinct from should_hide_step_kind below: that is a display
   preference (e.g. Conditional is hideable but Proper); provenance is
   semantics. Kind granularity: a kind can cover several rules, so
   may_delegate marks kinds ANY of whose rules can produce same-id
   re-evaluation. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type provenance =
  | Proper
  | Administrative({may_delegate: bool});

let provenance_of_kind: step_kind => provenance =
  fun
  | InvalidStep
  | VarLookup
  | Seq
  | LetBind(_)
  | TheoremBind
  | ModuleBind(_)
  | ModuleDiscardExp
  | UpdateTest
  | TypFunAp
  | FunAp
  | DeferredAp
  | BuiltinAp(_)
  | UnOp(_)
  | BinOp(_)
  | Dot
  | Conditional(_)
  | Projection
  | TupleExtension
  | ListCons
  | ListConcat
  | CaseApply
  | FixUnwrap
  | RemoveTypeAlias
  | RemoveUse => Proper
  | WrapClosure
  | FixClosure
  | CompleteClosure
  | CompleteFilter
  | BuiltinWrap
  | MarkIncomparable
  | RecordTheorem
  | RemoveParens
  | RemoveExplicitNonlabel => Administrative({ may_delegate: false })
  | Ascription
  | AscriptionAp => Administrative({ may_delegate: true });

/* Whether what a step goes on with is evaluated in its place: as it stands
   in the program, in the environment that the binders above it make. The
   incremental cache works only there (see IncrEval.reuse_check): an entry
   is kept under a program id and checked against the program, so it must
   not depend on anything else.

   The body of a function depends on the argument. The body of a type
   function depends on the type argument, which is substituted into it, and
   on the environment its closure carries, which is not the one at the
   application. The same goes for a value already computed, when a step
   builds an expression around it that evaluates it once more: its closures
   are the program's functions, but their environments come from wherever
   it was computed. An application through an ascribed function, or of an
   ascribed constructor to a type, a projection from a list of labeled tuples
   and the lookup of a fixpoint do that. For the steps that end in a value the
   answer is not used. */
let stays_in_place: step_kind => bool =
  fun
  | FunAp
  | DeferredAp
  | BuiltinAp(_)
  | TypFunAp
  | AscriptionAp
  | Dot
  | VarLookup => false
  | InvalidStep
  | Seq
  | LetBind(_)
  | TheoremBind
  | RecordTheorem
  | WrapClosure
  | FixUnwrap
  | FixClosure
  | UpdateTest
  | BuiltinWrap
  | UnOp(_)
  | BinOp(_)
  | MarkIncomparable
  | Conditional(_)
  | Projection
  | TupleExtension
  | ListCons
  | ListConcat
  | CaseApply
  | CompleteClosure
  | CompleteFilter
  | Ascription
  | RemoveTypeAlias
  | RemoveUse
  | RemoveParens
  | RemoveExplicitNonlabel
  | ModuleBind(_)
  | ModuleDiscardExp => true;

/* The type of the ascription that a step of `d` pushes into the expression
   under it. What the step goes on with has that expression's id, but not
   only its content (see Ascriptions). */
let pushed_ascription = (kind: step_kind, d: DHExp.t): option(Typ.t) =>
  switch (kind, DHExp.term_of(d)) {
  | (Ascription, Asc(_, t)) => Some(t)
  /* This is about one rule of the transitions, the one for an ascription.
     Any other pair, of a new kind or form too, is not that rule. */
  | _ => None
  };

type rule =
  | Step({
      expr: DHExp.t,
      side_effects: list(EvaluatorState.effect),
      kind: step_kind,
      is_value: bool,
      /* The id the stepper anchors this step on, when it isn't the redex's:
         a module item's binding rewrites the whole module. */
      at: option(Id.t),
    })
  /* A module's item is done, in `Environment mode: [rest] is the module of the
     items after it, still to be evaluated, and [items] go in front of what that
     becomes (DHExp.with_items_in_front). No later step goes through them again,
     so a module runs in time linear in its members. */
  | ModuleStep({
      items: list(Mod.t),
      rest: DHExp.t,
      side_effects: list(EvaluatorState.effect),
      kind: step_kind,
    })
  | Constructor
  | Indet
  | Value;

let (let-unboxed) = (unboxed: Unboxing.unboxed('a), f) =>
  switch (unboxed) {
  | IndetMatch
  | DoesNotMatch => Indet
  | Matches(n) => f(n)
  };

let (let-unbox) = ((request, v), f) => {
  let-unboxed result = Unboxing.unbox(request, v);
  f(result);
};

module type EV_MODE = {
  type result;
  type inner_result;
  type requirement('a);
  type requirements('a, 'b);

  let req_final:
    (DHExp.t => inner_result, EvalCtx.t => EvalCtx.t, DHExp.t) =>
    requirement(DHExp.t);
  let req_all_final:
    (
      DHExp.t => inner_result,
      (EvalCtx.t, (list(DHExp.t), list(DHExp.t))) => EvalCtx.t,
      list(DHExp.t)
    ) =>
    requirement(list(DHExp.t));

  let (let.): (requirements('a, DHExp.t), 'a => rule) => result;
  let (and.):
    (requirements('a, 'c => 'b), requirement('c)) =>
    requirements(('a, 'c), 'b);
  let otherwise: (Environment.t(Exp.t), 'a) => requirements(unit, 'a);
};

/* Whether an item that does not run has an expression in it: a hole item what
   was written there, and a type item a `proof_of`. */
let holds_expression: Mod.t => bool = (item: Mod.t) =>
  switch (item.term) {
  | MultiHole(_) => true
  | ModType(_, ty) => Typ.has_proof(ty)
  | Invalid(_)
  | EmptyHole
  | ModLet(_)
  | ModRenamed(_)
  | ModuleMod(_)
  | ModExp(_)
  | ModVal(_) => false
  };

/* The environment in which a closed fixpoint's body runs: the same at every
   recursive call. Kept for the FixF node, as each lookup of the fixpoint's
   name gives that node a new id. */
let unwrapped_envs: PhysMemo.t(Exp.term, Environment.t(Exp.t)) =
  PhysMemo.create();

module Transition = (EV: EV_MODE) => {
  open EV;
  open DHExp;
  open IdTagged.FreshGrammar.Exp;

  /* req_all_final over the values of a tuple's (or deferred application's)
     entries, giving the context builder each entry with its label */
  let req_all_final_entries =
      (
        req,
        wrap_ctx:
          (
            TupleEntry.t(EvalCtx.t),
            (list(TupleEntry.t(DHExp.t)), list(TupleEntry.t(DHExp.t)))
          ) =>
          EvalCtx.t,
        entries: list(TupleEntry.t(DHExp.t)),
      ) =>
    req_all_final(
      req,
      (ctx, (rev_left, right)) => {
        /* rev_left holds the entries left of the hole, nearest first */
        let n_left = List.length(rev_left);
        let left = List.filteri(~f=(i, _) => i < n_left, entries);
        let hole_and_right = List.filteri(~f=(i, _) => i >= n_left, entries);
        switch (hole_and_right) {
        | [hole, ...right_entries] =>
          wrap_ctx(
            TupleEntry.map(_ => ctx, hole),
            (
              List.rev(TupleEntry.with_values(left, List.rev(rev_left))),
              TupleEntry.with_values(right_entries, right),
            ),
          )
        | [] => ctx
        };
      },
      List.map(~f=TupleEntry.value, entries),
    );

  /* Extract function name from a function expression (including closures).
     Used to record the name in the call stack for better debugging. */
  let rec get_fn_name_from_expr = (d: DHExp.t): option(string) =>
    switch (d.term) {
    | Closure(_, e) => get_fn_name_from_expr(e)
    | Fun(_, _, _, name) => name
    | TypFun(_, _, name) => name
    | DeferredAp(d3, _) => get_fn_name_from_expr(d3)
    | BuiltinFun(name) => Some(name)
    | _ => Exp.get_fn_name(d)
    };

  /* The id of what a called function is defined as, for jumping there from the
     closure cursor bar, also when the app_id comes from built-in code, which is
     not in the program. Nor is an implicit `typfun`: what it is around is, under
     the casts that statics and evaluation (Ascriptions) put on that. */
  let rec get_fn_def_id_from_expr = (d: DHExp.t): option(Id.t) => {
    let rec without_casts = (d: DHExp.t): DHExp.t =>
      switch (d.term) {
      | Asc(d, _) => without_casts(d)
      /* Only an ascription is a cast. */
      | _ => d
      };
    let rec written = (d: DHExp.t): DHExp.t =>
      switch (ImplicitQuantification.split_implicit_typfun(d)) {
      | Some(body) => written(without_casts(body))
      | None => d
      };
    switch (d.term) {
    | Fun(_)
    | TypFun(_) => Some(DHExp.rep_id(written(d)))
    | Closure(_, e)
    | FixF(_, e, _)
    | Parens(e)
    | DeferredAp(e, _) => get_fn_def_id_from_expr(e)
    /* Nothing else is a function that is written somewhere. */
    | BuiltinFun(_)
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
    | Tuple(_)
    | LabelLit(_)
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | Let(_)
    | Theorem(_)
    | ProofObject(_)
    | Forall(_)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Filter(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | Match(_)
    | TupleExtension(_)
    | Asc(_)
    | Projector(_)
    | Module(_)
    | ModuleExp(_) => None
    };
  };

  /* Transition for derivation terms is much narrower than for Hazel
     expressions: it is limited to (1) resolving variable references and
     (2) context [cons]/[concat] operations. Everything else is left as-is. */

  let drv_transition = (env, d: t): t => {
    let rec go_exp = exp => {
      let (term, rewrap) = Drv.Exp.unwrap(exp);
      let term: Drv.Exp.term =
        switch (term) {
        | Hole(s) => Hole(s)
        | Var(x) => Var(x)
        | Quote(_) => Hole(AbbrNotFound)
        | Parens(e) => Drv.Exp.term_of(go_exp(e))
        | Val(e) => Val(go_exp(e))
        | Eval(e1, e2) => Eval(go_exp(e1), go_exp(e2))
        | Entail(ctx, p) => Entail(go_exp(ctx), go_exp(p))
        | Consistent(t1, t2) => Consistent(go_typ(t1), go_typ(t2))
        | MatchedArrow(t1, t2) => MatchedArrow(go_typ(t1), go_typ(t2))
        | MatchedProd(t1, t2) => MatchedProd(go_typ(t1), go_typ(t2))
        | MatchedSum(t1, t2) => MatchedSum(go_typ(t1), go_typ(t2))
        | Ctx(es) => Ctx(List.map(~f=go_exp, es))
        | Cons(p, ctx) =>
          switch (Drv.Exp.term_of(go_exp(ctx))) {
          | Ctx(es) => Ctx(Drv.Exp.cons_ctx(es, go_exp(p)))
          | _ => Cons(p, ctx)
          }
        | Concat(e1, e2) =>
          switch (
            Drv.Exp.term_of(go_exp(e1)),
            Drv.Exp.term_of(go_exp(e2)),
          ) {
          | (Ctx(es1), Ctx(es2)) =>
            Ctx(List.fold_left(~f=Drv.Exp.cons_ctx, ~init=es2, es1))
          | _ => Concat(go_exp(e1), go_exp(e2))
          }
        | Type(t) => Type(go_typ(t))
        | HasType(e, t) => HasType(go_exp(e), go_typ(t))
        | Syn(e, t) => Syn(go_exp(e), go_typ(t))
        | Ana(e, t) => Ana(go_exp(e), go_typ(t))
        | And(p1, p2) => And(go_exp(p1), go_exp(p2))
        | Or(p1, p2) => Or(go_exp(p1), go_exp(p2))
        | Impl(p1, p2) => Impl(go_exp(p1), go_exp(p2))
        | Truth => Truth
        | Falsity => Falsity
        | NumLit(n) => NumLit(n)
        | Neg(e) => Neg(go_exp(e))
        | BinOp(op, e1, e2) => BinOp(op, go_exp(e1), go_exp(e2))
        | True => True
        | False => False
        | If(e1, e2, e3) => If(go_exp(e1), go_exp(e2), go_exp(e3))
        | Let(x, e1, e2) => Let(go_pat(x), go_exp(e1), go_exp(e2))
        | Fix(x, e) => Fix(go_pat(x), go_exp(e))
        | Fun(x, e) => Fun(go_pat(x), go_exp(e))
        | Ap(e1, e2) => Ap(go_exp(e1), go_exp(e2))
        | Tuple(es) => Tuple(List.map(~f=go_exp, es))
        | Pair(e1, e2) => Pair(go_exp(e1), go_exp(e2))
        | Triv => Triv
        | PrjL(e) => PrjL(go_exp(e))
        | PrjR(e) => PrjR(go_exp(e))
        | InjL(e) => InjL(go_exp(e))
        | InjR(e) => InjR(go_exp(e))
        | Case(e, x, e1, y, e2) =>
          Case(go_exp(e), go_pat(x), go_exp(e1), go_pat(y), go_exp(e2))
        | Roll(e) => Roll(go_exp(e))
        | Unroll(e) => Unroll(go_exp(e))
        | ExpHole => ExpHole
        };
      term |> rewrap;
    }
    and go_typ = typ => {
      let (term, rewrap) = Drv.Typ.unwrap(typ);
      let term: Drv.Typ.term =
        switch (term) {
        | Hole(s) => Hole(s)
        | Quote(_) => Hole(AbbrNotFound)
        | Num => Num
        | Bool => Bool
        | Arrow(t1, t2) => Arrow(go_typ(t1), go_typ(t2))
        | Prod(t1, t2) => Prod(go_typ(t1), go_typ(t2))
        | Unit => Unit
        | Sum(t1, t2) => Sum(go_typ(t1), go_typ(t2))
        | Var(x) => Var(x)
        | Rec(x, t) => Rec(x, go_typ(t))
        | Parens(t) => Drv.Typ.term_of(go_typ(t))
        | TypHole => TypHole
        };
      term |> rewrap;
    }
    and go_pat = pat => {
      let (term, rewrap) = Drv.Pat.unwrap(pat);
      let term: Drv.Pat.term =
        switch (term) {
        | Hole(s) => Hole(s)
        | Quote(_) => Hole(AbbrNotFound)
        | Var(x) => Var(x)
        | Cast(p, t) => Cast(go_pat(p), go_typ(t))
        | InjL(p) => InjL(go_pat(p))
        | InjR(p) => InjR(go_pat(p))
        | Pair(p1, p2) => Pair(go_pat(p1), go_pat(p2))
        | Parens(p) => Drv.Pat.term_of(go_pat(p))
        };
      term |> rewrap;
    }
    and go_tpat = tpat => {
      let (term, rewrap) = Drv.TPat.unwrap(tpat);
      let term: Drv.TPat.term =
        switch (term) {
        | Hole(s) => Hole(s)
        | Quote(_) => Hole(AbbrNotFound)
        | Var(x) => Var(x)
        };
      term |> rewrap;
    };
    let (term, rewrap) = IdTagged.unwrap(d);
    let term: term =
      switch (term) {
      | DrvQuote(drv, s) =>
        /* As the stepper does when it comes to the definition. What is still
           quoted after it has no definition. */
        switch (Substitution.in_drv(env, drv)) {
        | Exp(e) => DrvQuote(Exp(go_exp(e)), s)
        | Typ(t) => DrvQuote(Typ(go_typ(t)), s)
        | Pat(p) => DrvQuote(Pat(go_pat(p)), s)
        | TPat(t) => DrvQuote(TPat(go_tpat(t)), s)
        }
      | _ => term
      };
    term |> rewrap;
  };

  /* Note[Matt]: For IDs, I'm currently using a fresh id
     if anything about the current node changes, if only its
     children change, we use rewrap */

  let transition =
      (
        req: (Environment.t(Exp.t), DHExp.t) => EV.inner_result,
        ~mode: [
           | `Substitution
           | `Environment
         ],
        ~targets: Sample.targets=Sample.no_targets,
        env: Environment.t(Exp.t), // In substitution mode, the bindings not yet written into the term
        d,
      )
      : EV.result => {
    // Split DHExp into term and id information
    let (term, rewrap) = DHExp.unwrap(d);
    let wrap_ctx = (term): EvalCtx.t =>
      Term({
        term,
        ids: [rep_id(d)],
      });
    let generated = term =>
      Id.Map.is_empty(targets) ? Exp.temp(term) : Exp.fresh(term);

    /* Wrap a finished value or stuck form in its environment so unbound
       names inside it stay resolvable. is_value: true because all
       requirements were resolved by req_final; re-evaluating it would
       redundantly traverse sub-expressions and produce spurious probe
       samples. See Test_Evaluator_Probes "Recursive indet" tests. */
    let (let.wrap_closure) = ((env, expr), f: unit => rule) =>
      switch (mode, f()) {
      | (`Substitution, r)
      | (`Environment, (Step(_) | ModuleStep(_)) as r) => r
      | (`Environment, Constructor | Indet | Value) =>
        Step({
          expr: closure(env, expr),
          side_effects: [],
          kind: WrapClosure,
          is_value: true,
          at: None,
        })
      };

    /* If the call is stuck and asks for labels, a cast of its argument may give
       them, and else shows them. */
    let (let.show_labels) = ((dir, d1, d2), f: unit => rule) =>
      switch (f()) {
      | Indet =>
        switch (Ascriptions.cast_to_labels(~fn=d1, d2)) {
        | Some(d2) =>
          Step({
            expr: Ap(dir, d1, d2) |> rewrap,
            side_effects: [],
            kind: AscriptionAp,
            is_value: false,
            at: None,
          })
        | None => Indet
        }
      | (Step(_) | ModuleStep(_) | Constructor | Value) as rule => rule
      };

    /* Environment mode evaluates `expr` under `env` on the next step
       (`SetEnv`). Substitution mode writes `env` into the term (skipping
       the walk when `env` is empty). */
    let under_env = (env, expr, side_effects) =>
      switch (mode) {
      | `Environment => (
          expr,
          [EvaluatorState.SetEnv(env), ...side_effects],
        )
      | `Substitution =>
        switch (env) {
        | Environment.Empty => (expr, side_effects)
        | Environment.E(_) => (
            expr |> Substitution.in_exp(env),
            side_effects,
          )
        }
      };

    /* Runs `expr` with `bindings` added to scope: Environment mode extends
       `env` via `SetEnv`; Substitution mode substitutes only `bindings`
       (skipping the walk when there are none). */
    let under_bindings = (bindings, expr, side_effects) =>
      switch (mode) {
      | `Environment => (
          expr,
          [
            EvaluatorState.SetEnv(Environment.add_bindings(env, bindings)),
            ...side_effects,
          ],
        )
      | `Substitution =>
        switch (bindings) {
        | [] => (expr, side_effects)
        | [_, ..._] => (
            expr |> Substitution.in_exp(Environment.of_bindings(bindings)),
            side_effects,
          )
        }
      };

    /* A signature and the module it checks must agree on the values of
       names in proof_of. The stepper has already substituted those values.
       A parameter pattern belongs to the function's defining environment. */
    let close_type = (env, ty) =>
      switch (mode) {
      | `Environment when Typ.has_proof(ty) =>
        Typ.map_term(~f_exp=_ => Substitution.in_exp(env), ty)
      | `Substitution
      | `Environment => ty
      };
    let match_in = (env, pat, value) =>
      matches(~close_type=close_type(env), targets, pat, value);

    /* Expressions inside a malformed label are not evaluated. Close just
       those expressions where the label occurs. Closing the whole projection
       could capture names in its receiver, and a closure around a tuple would
       hide its known fields from Unboxing. */
    let close_label = (l: Label.t) =>
      switch (mode, l.term) {
      | (`Environment, MultiHole(_)) =>
        Label.map_term(~f_exp=(_, e) => generated(Closure(env, e)), l)
      /* Stepping already substitutes, and no other label carries code. */
      | _ => l
      };

    // Transition rules
    switch (term) {
    | Var(x) =>
      // switch (mode) {
      // | `Environment =>
      let. _ = otherwise(env, Var(x) |> rewrap);
      switch (Environment.lookup(env, x)) {
      | Some({ term: Var(y), _ }) when String.equal(x, y) => Indet // Used in proof to refer to a bound variable.
      | Some(d) =>
        let is_value =
          switch (d |> Exp.term_of) {
          | FixF(_, _, _) => false // fixpoints aren't final
          | Let(_, _, _) => false // could be mutually-recursive fixpoint
          | _ => true // all other closure entries should be final
          };
        Step({
          expr: d |> fast_copy(Id.mk()),
          side_effects: [],
          kind: VarLookup,
          is_value,
          at: None,
        });
      | None =>
        let.wrap_closure _ = (env, d);
        Indet;
      };
    // | `Substitution =>
    //   let. _ = otherwise(env, d);
    //   Indet;
    // }
    | Seq(d1, d2) =>
      let. _ = otherwise(env, d1 => Seq(d1, d2) |> rewrap)
      and. _ = req_final(req(env), d1 => Seq1(d1, d2) |> wrap_ctx, d1);
      Step({
        expr: d2,
        side_effects: [],
        kind: Seq,
        is_value: false,
        at: None,
      });
    | Let(dp, d1, d2) =>
      let. _ = otherwise(env, d1 => Let(dp, d1, d2) |> rewrap)
      and. d1' =
        req_final(req(env), d1 => Let1(dp, d1, d2) |> wrap_ctx, d1);
      let.wrap_closure _ = (env, Let(dp, d1', d2) |> rewrap);
      let { matches, samples } = match_in(env, dp, d1');
      switch (matches) {
      | IndetMatch
      | DoesNotMatch => Indet
      | Matches(bindings) =>
        let matches_str =
          switch (mode) {
          | `Environment => ""
          | `Substitution =>
            bindings |> List.rev_map(~f=fst) |> String.concat(~sep=", ")
          };
        let (expr, side_effects) =
          under_bindings(
            bindings,
            d2,
            [
              RecordPatMatch({
                pat: dp,
                rhs: d1,
                samples,
              }),
            ],
          );
        Step({
          expr,
          side_effects,
          kind: LetBind(matches_str),
          is_value: false,
          at: None,
        });
      };

    | Theorem({ term: Var(n), _ } as dp, e, d1) =>
      let. _ = otherwise(env, d);
      let e' = Substitution.in_exp(env, e);
      let proof = generated(ProofObject(e'));
      let (expr, side_effects) =
        under_bindings(
          [(n, proof)],
          d1,
          [
            RecordTheorem(DHExp.rep_id(d), n, env, e'),
            RecordPatMatch({
              pat: dp,
              rhs: e,
              samples: [],
            }),
          ],
        );
      Step({
        expr,
        side_effects,
        kind: TheoremBind,
        is_value: false,
        at: None,
      });
    | ProofObject(e) =>
      let. _ = otherwise(env, d);
      let e' = Substitution.in_exp(env, e);
      switch (mode) {
      | `Substitution => Value
      | `Environment =>
        Step({
          /* The proof value and the recorded goal close over the same
             environment, just as for a named theorem. */
          expr: ProofObject(e') |> rewrap,
          side_effects: [
            RecordTheorem(DHExp.rep_id(d), "<anon theorem>", env, e'),
          ],
          kind: RecordTheorem,
          is_value: true,
          at: None,
        })
      };
    /* Even a proposition we cannot step can mention an outer binding. */
    | Theorem(_)
    | Forall(_) =>
      let. _ = otherwise(env, d);
      let.wrap_closure _ = (env, d);
      Indet;
    | TypFun(_)
    | Fun(_, _, _, _) =>
      let. _ = otherwise(env, d);
      let.wrap_closure _ = (env, d);
      Value;
    | FixF(dp, d1, None) when Poly.equal(mode, `Environment) =>
      let. _ = otherwise(env, FixF(dp, d1, None) |> rewrap);
      Step({
        expr: FixF(dp, d1, Some(env)) |> rewrap,
        side_effects: [],
        kind: FixClosure,
        is_value: false,
        at: None,
      });
    | FixF(dp, d1, fix_env) =>
      let. _ = otherwise(env, d);
      /* `fix (p : T) -> d1` is of type T, so its names are what a `let` of p
         gives them: each is `let p = d in` that name. */
      let unpack =
        switch (dp.term) {
        | Asc(p, _) => p
        /* Any other binder has no type for the whole on it. */
        | _ => dp
        };
      let bind_self =
        Environment.add_bindings(
          _,
          switch (Pat.strip_wrappers(unpack).term) {
          | Var(v) => [(v, d)]
          /* Only a variable is the whole itself. Whatever else a pattern is, a
             `let` of it says what its names are, if it has any. */
          | _ =>
            /* Taking the value apart is the evaluator's step, not a match the
               program makes. Without the binder's ids, a probe on the binder
               samples the binding itself, not every recursive reference. */
            let parts =
              Grammar.map_pat_annotation(_ => IdTagged.IdTag.temp(), unpack);
            List.map(Pat.bindings(unpack), ~f=(Binding.{ name: v, id: _ }) =>
              (v, let_(parts, d, var(v)))
            );
          },
        );
      /* The body runs where the fixpoint was closed, not where it was looked
         up: a recursive call (or a builtin) must not see the caller's
         bindings. Only substitution mode leaves fixpoints unclosed. */
      let env'' =
        switch (fix_env) {
        | Some(closed) =>
          PhysMemo.find_or_add(unwrapped_envs, term, ~compute=() =>
            bind_self(closed)
          )
        | None =>
          bind_self(
            switch (mode) {
            | `Environment => env
            | `Substitution => Environment.empty
            },
          )
        };
      let (expr, side_effects) =
        under_env(
          env'',
          d1,
          [
            RecordPatMatch({
              pat: dp,
              rhs: d1,
              samples: [],
            }),
          ],
        );
      Step({
        expr,
        side_effects,
        kind: FixUnwrap,
        is_value: false,
        at: None,
      });
    | Test(d'') =>
      let. _ = otherwise(env, d => Test(d) |> rewrap)
      and. d' = req_final(req(env), d => Test(d) |> wrap_ctx, d'');
      let result: TestStatus.t =
        switch (Unboxing.unbox(Atom(Bool), d')) {
        | DoesNotMatch
        | IndetMatch => Indet
        | Matches(b) => b ? Pass : Fail
        };
      Step({
        expr: tuple([]),
        side_effects: [
          RecordTest({
            exp: d,
            status: result,
            hint: None,
          }),
        ],
        kind: UpdateTest,
        is_value: true,
        at: None,
      });
    | HintedTest(d'', h) =>
      let. _ = otherwise(env, d => HintedTest(d, h) |> rewrap)
      and. d' = req_final(req(env), d => HintedTest(d, h) |> wrap_ctx, d'');
      let result: TestStatus.t =
        switch (Unboxing.unbox(Atom(Bool), d')) {
        | DoesNotMatch
        | IndetMatch => Indet
        | Matches(b) => b ? Pass : Fail
        };
      let hint =
        switch (Unboxing.unbox(Atom(String), Exp.strip_wrappers(h))) {
        | Matches(s) => Some(s)
        | DoesNotMatch
        | IndetMatch => None
        };
      Step({
        expr: generated(Tuple([])),
        side_effects: [
          RecordTest({
            exp: d,
            status: result,
            hint,
          }),
        ],
        kind: UpdateTest,
        is_value: true,
        at: None,
      });
    | TypAp(inner, tau) =>
      let. _ = otherwise(env, d => TypAp(d, tau) |> rewrap)
      and. d' = req_final(req(env), d => TypAp(d, tau) |> wrap_ctx, inner);
      let instantiate = (tpat, body) => {
        let (binders, args) = DHExp.type_args(tpat, tau);
        DHExp.ty_subst_many(~into_closures=false, args, binders, body);
      };
      switch (Ascriptions.cast_constructor(d'), DHExp.term_of(d')) {
      | (Some(({ term: Constructor(name, _), _ } as d'', tpat, body)), _) =>
        /* Specialized as below, and its cast with it, in one step. */
        let (binders, args) = DHExp.type_args(tpat, tau);
        let own = DHExp.constructor_type(generated(TypAp(d'', tau)));
        let d'' = generated(Constructor(name, Some(own)));
        let ty = Typ.subst_many(args, binders, body);
        Step({
          expr:
            Ascriptions.transition_multiple(generated(Asc(d'', ty)))
            |> fast_copy(rep_id(d)),
          side_effects: [],
          kind: TypFunAp,
          is_value: true,
          at: None,
        });
      /* Under a cast that failed, and one more. */
      | (Some((d'', tpat, body)), _) =>
        let (binders, args) = DHExp.type_args(tpat, tau);
        Step({
          expr:
            generated(
              Asc(
                TypAp(d'' |> fast_copy(Id.mk()), tau) |> rewrap,
                Typ.subst_many(args, binders, body),
              ),
            ),
          side_effects: [],
          kind: AscriptionAp,
          is_value: false,
          at: None,
        });
      | (_, Constructor(name, Some(Some({ term: Poly(tpat, body), _ })))) =>
        /* A polymorphic constructor is specialized in place, keeping the
           enclosing `TypAp`'s id (`rewrap`, not `fresh`) so probes on
           constructors (both implicit `None` and explicit `None@<Int>`)
           preserve their identity through specialization. */
        let (binders, args) = DHExp.type_args(tpat, tau);
        Step({
          expr:
            Constructor(
              name,
              Some(Some(Typ.subst_many(args, binders, body))),
            )
            |> rewrap,
          side_effects: [],
          kind: TypFunAp,
          is_value: true,
          at: None,
        });
      /* Only a polymorphic constructor is specialized in place; anything else
         must be a type function, which the unboxing below checks. */
      | (None, _) =>
        let-unbox typfun = (TypFun, d');
        switch (typfun) {
        | TypFun(utpat, tfbody, name, closure_env) =>
          /* Rule ITTLam. */
          let substituted =
            DHExp.assign_name_if_none(
              instantiate(utpat, tfbody),
              Option.map(
                ~f=x => x ++ "@<" ++ Typ.pretty_print_short(tau) ++ ">",
                name,
              ),
            );
          /* Like a value call, the body depends on this invocation.
             Its source ids alone cannot key the specialized values. */
          let stack_frame: list(EvaluatorState.effect) = [
            RecordStackFrame(name, None, get_fn_def_id_from_expr(d')),
          ];
          let (expr, side_effects) =
            switch (closure_env) {
            | Some(env) => under_env(env, substituted, stack_frame)
            | None => (substituted, stack_frame)
            };
          Step({
            expr,
            side_effects,
            kind: TypFunAp,
            is_value: false,
            at: None,
          });
        };
      };
    | DeferredAp(d1, ds) =>
      let. _ =
        otherwise(env, (d1, vs) =>
          DeferredAp(d1, TupleEntry.with_values(ds, vs)) |> rewrap
        )
      and. _ =
        req_final(req(env), d1 => DeferredAp1(d1, ds) |> wrap_ctx, d1)
      and. _ =
        req_all_final_entries(
          req(env),
          (d2, ds) => DeferredAp2(d1, d2, ds) |> wrap_ctx,
          ds,
        );
      /* A label not known yet is a hole in the value */
      List.exists(~f=TupleEntry.label_unknown, ds) ? Indet : Value;
    | Ap(dir, d1, d2) =>
      let. _ = otherwise(env, (d1, d2) => Ap(dir, d1, d2) |> rewrap)
      and. d1' = req_final(req(env), d1 => Ap1(dir, d1, d2) |> wrap_ctx, d1)
      and. d2' =
        req_final(req(env), d2 => Ap2(dir, d1, d2) |> wrap_ctx, d2);
      let.show_labels _ = (dir, d1', d2');
      let apply_deferred =
          (~wrap_expr=Fun.id, ~kind: step_kind=DeferredAp, d3, d4s, arg) =>
        /* Where the arguments go is not known before the label is. */
        if (List.exists(d4s, ~f=TupleEntry.label_unknown)) {
          Indet;
        } else {
          let d4s = Exp.number_deferrals(d4s);
          let n_left =
            List.count(d4s, ~f=entry =>
              Exp.is_deferral(TupleEntry.value(entry))
            );
          let is_alone =
            List.exists(d4s, ~f=entry =>
              switch (entry) {
              | Grammar.Unlabeled(d) => n_left == 1 && Exp.is_deferral(d)
              | Labeled(_) => false
              }
            );
          /* Statics has cast the rest to its type (partial_application): a
             tuple, unless it is one argument without a label. */
          let-unboxed rest =
            is_alone
              ? Unboxing.Matches([Grammar.Unlabeled(arg)])
              : Unboxing.unbox(TupleEntriesN(n_left), arg);
          let args =
            List.map(d4s, ~f=entry =>
              switch (Exp.deferral_number(TupleEntry.value(entry)), entry) {
              | (None, _) => entry
              | (Some(n), Unlabeled(_)) => List.nth_exn(rest, n)
              | (Some(n), Labeled(_)) =>
                TupleEntry.map(
                  _ => TupleEntry.value(List.nth_exn(rest, n)),
                  entry,
                )
              }
            );
          Step({
            expr:
              wrap_expr(
                ap(
                  Forward,
                  d3,
                  /* A single argument is a tuple only if something is written
                     for its label, as in f(_=1). */
                  switch (args) {
                  | [Unlabeled(d)] => d
                  | [Labeled(_)]
                  | []
                  | [_, _, ..._] => tuple_entries(args)
                  },
                ),
              ),
            /* record a call frame (carries fn_def_id) so a probe on a
               partial-app call still gets args/step-into/jump-to-def */
            side_effects: [
              RecordStackFrame(
                get_fn_name_from_expr(d3),
                Some(arg),
                get_fn_def_id_from_expr(d3),
              ),
            ],
            kind,
            is_value: false,
            at: None,
          });
        };
      let ascription_ap_step = (d1'', t1, t2) =>
        Step({
          /* inner Ap reuses this redex's id (rewrap, not fresh) so the call
             keeps identity through the cast — probes/step-into still resolve.
             The callee is a value: under its own id it would be probed again. */
          expr:
            generated(
              Asc(
                Ap(
                  Forward,
                  d1'' |> fast_copy(Id.mk()),
                  generated(Asc(d2', t1)),
                )
                |> rewrap,
                t2,
              ),
            ),
          side_effects: [],
          kind: AscriptionAp,
          is_value: false,
          at: None,
        });
      switch (Ascriptions.cast_function(d1')) {
      | Some(({ term: DeferredAp(d3, d4s), _ } as d1'', t1, t2))
          when Poly.equal(mode, `Environment) =>
        /* Avoid re-evaluating the already-evaluated DeferredAp and its
           captured arguments by casting the already-final argument and
           applying the deferral directly. */
        let d2'' = Ascriptions.transition_multiple(generated(Asc(d2', t1)));
        switch (
          apply_deferred(
            ~wrap_expr=inner => generated(Asc(inner, t2)),
            ~kind=AscriptionAp,
            d3,
            d4s,
            d2'',
          )
        ) {
        | (Step(_) | ModuleStep(_)) as step => step
        | Constructor
        | Value
        | Indet => ascription_ap_step(d1'', t1, t2)
        };
      | Some((d1'', t1, t2)) => ascription_ap_step(d1'', t1, t2)
      | None =>
        let-unbox unboxed_fun = (Fun, d1');
        switch (unboxed_fun) {
        /* One that takes no argument is no function. */
        | Constructor(_) => Ascriptions.is_nullary(d1') ? Indet : Constructor
        /* In environment mode a function arrives in its closure; a bare
           one has lost the environment its body needs. */
        | Fun(_, _, None) when Poly.equal(mode, `Environment) => Indet
        | Fun(dp, d3, closure_env) =>
          let matches =
            match_in(Option.value(closure_env, ~default=env), dp, d2');
          switch (matches.matches) {
          | IndetMatch
          | DoesNotMatch => Indet
          | Matches(added_env) =>
            let fn_name = get_fn_name_from_expr(d1');
            let fn_def_id = get_fn_def_id_from_expr(d1');
            let env'' =
              Environment.add_bindings(
                Option.value(closure_env, ~default=Environment.empty),
                added_env,
              );
            let (expr, side_effects) =
              under_env(
                env'',
                d3,
                [
                  RecordStackFrame(fn_name, Some(d2'), fn_def_id),
                  /* Use pre-req_final `d2` so dirty propagation walks the
                   * source tree's stable ids (cache entries live at those). */
                  RecordPatMatch({
                    pat: dp,
                    rhs: d2,
                    samples: matches.samples,
                  }),
                ],
              );
            Step({
              expr,
              side_effects,
              kind: FunAp,
              is_value: false,
              at: None,
            });
          };
        | BuiltinFun(ident) =>
          if (String.equal(ident, "print")) {
            /* Println for probes study */
            Step({
              expr: tuple([]),
              side_effects: [
                RecordStackFrame(Some(ident), Some(d2'), None),
                RecordPrint(d2'),
              ],
              kind: BuiltinAp(ident),
              is_value: true,
              at: None,
            });
          } else {
            let builtin =
              VarMap.lookup(Builtins.forms_init, ident)
              |> Option.value_or_thunk(~default=() => {
                   /* Never raised on an elaborated term: Builtins.env_init
                      only makes a BuiltinFun of a name in forms_init, and
                      Statics elaborates one of any other name to Invalid. */
                   raise(
                     EvaluatorError.Exception(InvalidBuiltin(ident)),
                   )
                 });
            switch (builtin(d2')) {
            | Some(expr) =>
              Step({
                expr,
                side_effects: [
                  RecordStackFrame(Some(ident), Some(d2'), None),
                ],
                kind: BuiltinAp(ident),
                is_value: false,
                at: None,
              })
            | None => Indet
            };
          }
        | DeferredAp(d3, d4s) => apply_deferred(d3, d4s, d2')
        };
      };
    | Deferral(_) =>
      let. _ = otherwise(env, d);
      Indet;
    | Atom(_)
    | LivelitName(_)
    | LabelLit(_)
    | Constructor(_)
    | BuiltinFun(_) =>
      let. _ = otherwise(env, d);
      Constructor;
    | DrvQuote(_) =>
      let. _ = otherwise(env, d);
      let d' = drv_transition(env, d);
      if (DHExp.fast_equal(d, d')) {
        Constructor;
      } else {
        Step({
          expr: d',
          side_effects: [],
          kind: CompleteClosure,
          is_value: true,
          at: None,
        });
      };
    | If(c, d1, d2) =>
      let. _ = otherwise(env, c => If(c, d1, d2) |> rewrap)
      and. c' = req_final(req(env), c => If1(c, d1, d2) |> wrap_ctx, c);
      let.wrap_closure _ = (env, If(c', d1, d2) |> rewrap);
      let-unbox b = (Atom(Bool), c');
      Step({
        expr: {
          b ? d1 : d2;
        },
        side_effects: [],
        // Attach c' to indicate which branch taken.
        kind: Conditional(b),
        is_value: false,
        at: None,
      });
    | UnOp(op, d1) =>
      let. _ = otherwise(env, d1 => UnOp(op, d1) |> rewrap)
      and. d1' = req_final(req(env), d1 => UnOp(op, d1) |> wrap_ctx, d1);
      switch (Operators.semantics_of_un_op(op)) {
      | Undefined(_) => Indet
      | Defined(in_ty, out_ty, f) =>
        let-unbox n = (Atom(in_ty), d1');
        let expr =
          switch (f(n)) {
          | Ok(return_value) =>
            // operator was successful
            generated(Atom(Atom.repack(out_ty, return_value)))
          | Error(error) =>
            // e.g. divide by zero; d1' is a final value, so the hole's
            // contents are closed and never run again
            dynamic_error_hole(UnOp(op, d1') |> rewrap, error)
          };
        Step({
          expr,
          side_effects: [],
          kind: UnOp(op),
          is_value: true,
          at: None,
        });
      };
    | BinOp(Bool(And), d1, d2) =>
      let. _ = otherwise(env, d1 => BinOp(Bool(And), d1, d2) |> rewrap)
      and. d1' =
        req_final(
          req(env),
          d1 => BinOp1(Bool(And), d1, d2) |> wrap_ctx,
          d1,
        );
      let.wrap_closure _ = (env, BinOp(Bool(And), d1', d2) |> rewrap);
      let-unbox b1 = (Atom(Bool), d1');
      Step({
        expr: b1 ? asc(d2, IdTagged.FreshGrammar.Typ.bool()) : bool(false),
        side_effects: [],
        kind: BinOp(Bool(And)),
        is_value: false,
        at: None,
      });
    | BinOp(Bool(Or), d1, d2) =>
      let. _ = otherwise(env, d1 => BinOp(Bool(Or), d1, d2) |> rewrap)
      and. d1' =
        req_final(
          req(env),
          d1 => BinOp1(Bool(Or), d1, d2) |> wrap_ctx,
          d1,
        );
      let.wrap_closure _ = (env, BinOp(Bool(Or), d1', d2) |> rewrap);
      let-unbox b1 = (Atom(Bool), d1');
      Step({
        expr: b1 ? bool(true) : asc(d2, IdTagged.FreshGrammar.Typ.bool()),
        side_effects: [],
        kind: BinOp(Bool(Or)),
        is_value: false,
        at: None,
      });
    | BinOp(op, d1, d2) =>
      let. _ = otherwise(env, (d1, d2) => BinOp(op, d1, d2) |> rewrap)
      and. d1 =
        req_final(req(env), d1 => BinOp1(op, d1, d2) |> wrap_ctx, d1)
      and. d2 =
        req_final(req(env), d2 => BinOp2(op, d1, d2) |> wrap_ctx, d2);
      // Operator semantics are defined in Operators.re
      switch (Operators.semantics_of_bin_op(op)) {
      | Undefined(_) => Indet
      | DefinedPoly(poly_op) =>
        if (!DHExp.ty_comparable(d1, d2)) {
          Indet;
        } else {
          switch (DHExp.poly_equal(d1, d2)) {
          | None => Indet
          | Some(true) =>
            Step({
              expr:
                generated(
                  Atom(Bool(Operators.equal_op_bin_poly(poly_op, Equals))),
                ),
              side_effects: [],
              kind: BinOp(op),
              is_value: true,
              at: None,
            })
          | Some(false) =>
            Step({
              expr:
                generated(
                  Atom(Bool(!Operators.equal_op_bin_poly(poly_op, Equals))),
                ),
              side_effects: [],
              kind: BinOp(op),
              is_value: false,
              at: None,
            })
          };
        }
      | Defined(in_ty1, in_ty2, out_ty, f) =>
        let-unbox n1 = (Atom(in_ty1), d1);
        let-unbox n2 = (Atom(in_ty2), d2);
        let expr =
          switch (f(n1, n2)) {
          | Ok(return_value) =>
            // operator was successful
            generated(Atom(Atom.repack(out_ty, return_value)))
          | Error(error) =>
            // e.g. divide by zero
            dynamic_error_hole(BinOp(op, d1, d2) |> rewrap, error)
          };
        Step({
          expr,
          side_effects: [],
          kind: BinOp(op),
          is_value: true,
          at: None,
        });
      };
    | Dot(d1, l) =>
      let. _ = otherwise(env, d1 => Dot(d1, close_label(l)) |> rewrap)
      and. d1' = req_final(req(env), d1 => Dot(d1, l) |> wrap_ctx, d1);
      let member =
        Option.bind(Label.name(l), ~f=Ascriptions.module_member(d1'));
      switch (l.term, member) {
      | (Label(_), Some(v)) =>
        Step({
          expr: v,
          side_effects: [],
          kind: Dot,
          is_value: true,
          at: None,
        })
      | (Label(name), None) =>
        switch (Unboxing.unbox(LabeledTupleProjection(name), d1')) {
        | Matches(Entries(ds)) =>
          let projected =
            List.filter_map(ds, ~f=entry =>
              Option.equal(
                String.equal,
                TupleEntry.known_label_name(entry),
                Some(name),
              )
                ? Some(TupleEntry.value(entry)) : None
            );

          switch (projected) {
          | [exp] =>
            Step({
              expr: exp,
              side_effects: [],
              kind: Dot,
              /* d1 is req_final so all tuple elements are already values.
                 Must be true to avoid re-entering evaluate on the projected
                 value, which would trigger duplicate probe samples when the
                 value carries a probe target ID. */
              is_value: true,
              at: None,
            })
          | _ => Indet
          };
        | Matches(Elements(ds, row)) =>
          /* Each projection gets its own copy of the label, made as
             generated makes the projection: no two terms share an id */
          let copy_label = () =>
            IdTagged.fast_copy(
              Id.Map.is_empty(targets) ? Id.invalid : Id.mk(),
              l,
            );
          let mapped =
            List.map(~f=d => generated(Dot(d, copy_label())), ds);
          let ty =
            (
              switch (Typ.tuple_type(MatchedTyp.head(Ctx.empty, row))) {
              | Entries(entries) => TupleEntry.find(name, entries)
              | MayBeTuple
              | NoTuple => None
              }
            )
            |> Option.value(~default=Unknown(Internal) |> Typ.temp);
          let ls = generated(ListLit((mapped, ty)));
          Step({
            expr: ls,
            side_effects: [],
            kind: Dot,
            is_value: false,
            at: None,
          });
        | IndetMatch
        | DoesNotMatch => Indet
        }

      | (Invalid(_) | EmptyHole | MultiHole(_) | ExplicitNonlabel, _) => Indet
      };
    | Tuple(ds) =>
      let unknown_label = List.exists(~f=TupleEntry.label_unknown, ds);
      let drop_nonlabel =
        !unknown_label
        && List.length(ds) >= 2
        && List.exists(~f=TupleEntry.is_explicit_nonlabel, ds);
      let. _ =
        otherwise(
          env,
          vs => {
            let entries =
              unknown_label
                ? List.map(
                    ds,
                    ~f=
                      fun
                      | Labeled(eq, l, v) =>
                        Grammar.Labeled(eq, close_label(l), v)
                      | Unlabeled(_) as entry => entry,
                  )
                : ds;
            Tuple(TupleEntry.with_values(entries, vs)) |> rewrap;
          },
        )
      and. vs =
        req_all_final_entries(
          req(env),
          (d1, ds) => Tuple(d1, ds) |> wrap_ctx,
          ds,
        );
      /* An unlabeled entry and `_=` mean the same at run time; a tuple of one
         entry needs the mark to be one. */
      if (unknown_label) {
        Indet;
      } else if (drop_nonlabel) {
        Step({
          expr:
            Tuple(
              TupleEntry.drop_explicit_nonlabel(
                TupleEntry.with_values(ds, vs),
              ),
            )
            |> rewrap,
          side_effects: [],
          kind: RemoveExplicitNonlabel,
          at: None,
          is_value: true,
        });
      } else {
        Constructor;
      };
    | TupleExtension(e1, e2) =>
      let. _ = otherwise(env, (e1, e2) => TupleExtension(e1, e2) |> rewrap)
      and. e1' =
        req_final(req(env), e1 => TupleExtension1(e1, e2) |> wrap_ctx, e1)
      and. e2' =
        req_final(req(env), e2 => TupleExtension2(e1, e2) |> wrap_ctx, e2);
      let-unbox e1_entries = (TupleEntries, e1');
      let-unbox e2_entries = (TupleEntries, e2');
      /* Wait while filling an unknown label could join two entries */
      if (TupleEntry.extension_may_collide(
            ~label_unknown=TupleEntry.label_unknown,
            e1_entries,
            e2_entries,
          )) {
        Indet;
      } else {
        Step({
          expr:
            tuple_entries(
              TupleEntry.drop_explicit_nonlabel(
                TupleEntry.extension(e1_entries, e2_entries),
              ),
            ),
          side_effects: [],
          kind: TupleExtension,
          is_value: true,
          at: None,
        });
      };
    | Cons(d1, d2, ty) =>
      let. _ = otherwise(env, (d1, d2) => Cons(d1, d2, ty) |> rewrap)
      and. d1' =
        req_final(req(env), d1 => Cons1(d1, d2, ty) |> wrap_ctx, d1)
      and. d2' =
        req_final(req(env), d2 => Cons2(d1, d2, ty) |> wrap_ctx, d2);
      switch (Unboxing.unbox(ListLit, d2')) {
      /* The new list has the type statics gives it. The other list may carry
         one that says more, which the head need not have. */
      | Matches((ds, from)) =>
        Step({
          expr:
            list_lit(
              ~ty,
              [d1', ...Ascriptions.cast_elements(ds, ~from, ty)],
            ),
          side_effects: [],
          kind: ListCons,
          is_value: true,
          at: None,
        })
      | DoesNotMatch => Indet
      | IndetMatch => Constructor // Treat list cons with indet tail as constructors
      };
    | ListConcat(d1, d2, ty) =>
      let. _ = otherwise(env, (d1, d2) => ListConcat(d1, d2, ty) |> rewrap)
      and. d1' =
        req_final(req(env), d1 => ListConcat1(d1, d2, ty) |> wrap_ctx, d1)
      and. d2' =
        req_final(req(env), d2 => ListConcat2(d1, d2, ty) |> wrap_ctx, d2);
      let-unbox (ds1, ty1) = (ListLit, d1');
      let-unbox (ds2, ty2) = (ListLit, d2');
      Step({
        expr:
          list_lit(
            ~ty,
            Ascriptions.cast_elements(ds1, ~from=ty1, ty)
            @ Ascriptions.cast_elements(ds2, ~from=ty2, ty),
          ),
        side_effects: [],
        kind: ListConcat,
        is_value: true,
        at: None,
      });
    | ListLit((ds, ty)) =>
      let. _ = otherwise(env, ds => ListLit((ds, ty)) |> rewrap)
      and. _ =
        req_all_final(
          req(env),
          (d1, ds) => ListLit(d1, ds, ty) |> wrap_ctx,
          ds,
        );
      Constructor;
    | Match(d1, rules) =>
      let. _ = otherwise(env, d1 => Match(d1, rules) |> rewrap)
      and. d1' =
        req_final(req(env), d1 => MatchScrut(d1, rules) |> wrap_ctx, d1);
      let rec next_rule = (
        fun
        | [] => None
        | [(dp, d2), ...rules] => {
            let matches = match_in(env, dp, d1');
            switch (matches.matches) {
            | Matches(env') => Some((dp, env', d2, matches.samples))
            | DoesNotMatch => next_rule(rules)
            | IndetMatch => None
            };
          }
      );
      switch (next_rule(rules)) {
      | Some((dp, env', d2, samples)) =>
        let (expr, side_effects) =
          under_bindings(
            env',
            d2,
            /* Use the pre-req_final scrutinee `d1` (not `d1'`) so dirty
             * propagation walks its stable source ids, which carry cache
             * entries. */
            [
              RecordPatMatch({
                pat: dp,
                rhs: d1,
                samples,
              }),
            ],
          );
        Step({
          expr,
          side_effects,
          kind: CaseApply,
          is_value: false,
          at: None,
        });
      | None =>
        let.wrap_closure _ = (env, Match(d1', rules) |> rewrap);
        Indet;
      };
    | Closure(_, body) =>
      /* A closure is a finished form — `let.wrap_closure` only wraps values
         and stuck results, while bodies evaluate under `SetEnv` instead.
         Functions are values; everything else that needed a closure (holes,
         stuck `if`/`case`/`let`/`and`/`or`, stuck propositions, stuck
         modules) is stuck. */
      let. _ = otherwise(env, d);
      switch (DHExp.term_of(body)) {
      | Fun(_)
      | TypFun(_) => Value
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
      | Tuple(_)
      | LabelLit(_)
      | Dot(_)
      | LivelitName(_)
      | Var(_)
      | Let(_)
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
      | ModuleExp(_) => Indet
      };
    | MultiHole(_) =>
      let. _ = otherwise(env, d);
      let.wrap_closure _ = (env, d);
      Indet;
    | EmptyHole
    | Invalid(_) =>
      let. _ = otherwise(env, d);
      Indet;
    /* A dynamic error is final, like the holes above. Its contents are the
       operation or call that failed, built from already-computed values,
       so nothing in it runs again (re-running it would only raise the same
       error inside the hole). A pre-built error hole (e.g. from a generator)
       can still mention a binding in scope, so keep its environment then. */
    | DynamicErrorHole(inner, _) =>
      let. _ = otherwise(env, d);
      if (List.exists(Exp.free_vars(inner), ~f=x =>
            Option.is_some(Environment.lookup(env, x))
          )) {
        let.wrap_closure _ = (env, d);
        Indet;
      } else {
        Indet;
      };
    | Asc(d', annotation) =>
      let t = close_type(env, annotation);
      let d = phys_equal(t, annotation) ? d : Asc(d', t) |> rewrap;
      switch (Ascriptions.transition(d)) {
      | Some(d') =>
        let. _ = otherwise(env, d);
        Step({
          expr: d',
          side_effects: [],
          kind: Ascription,
          is_value: false,
          at: None,
        });
      | None =>
        let. _ = otherwise(env, d => Asc(d, t) |> rewrap)
        and. d' = req_final(req(env), d => Asc(d, t) |> wrap_ctx, d');
        /* ~recursive, since the operand is evaluated: a cast in it is stuck
           for good. */
        switch (
          Ascriptions.transition(~recursive=true, Asc(d', t) |> rewrap)
        ) {
        | Some(d'') =>
          /* Use transition_multiple to fully resolve all Asc layers in one
           * step, and is_value: true to prevent re-evaluation. This is critical
           * because d' was already fully evaluated by req_final above — probes
           * inside d' have already fired. Without this, the distributed Asc
           * wrappers would cause sub-expressions to be re-evaluated, hitting
           * probe targets a second time with a different (shorter) call_stack,
           * producing duplicate samples that bypass dedup. */
          Step({
            expr: Ascriptions.transition_multiple(d''),
            side_effects: [],
            kind: Ascription,
            is_value: true,
            at: None,
          })
        | None => Constructor
        };
      };
    | Undefined =>
      let. _ = otherwise(env, d);
      Indet;
    | Parens(d') =>
      let. _ = otherwise(env, d);
      Step({
        expr: d',
        side_effects: [],
        kind: RemoveParens,
        is_value: false,
        at: None,
      });
    /* TODO: May want a distinct RemoveProjector step kind later for stepper clarity */
    | Projector(_, d') =>
      let. _ = otherwise(env, d);
      Step({
        expr: d',
        side_effects: [],
        kind: RemoveParens,
        is_value: false,
        at: None,
      });
    | TyAlias(_, _, d) =>
      let. _ = otherwise(env, d);
      Step({
        expr: d,
        side_effects: [],
        kind: RemoveTypeAlias,
        is_value: false,
        at: None,
      });
    | Use(_, d) =>
      let. _ = otherwise(env, d);
      Step({
        expr: d,
        side_effects: [],
        kind: RemoveUse,
        is_value: true,
        at: None,
      });
    | Filter(f1, d1) =>
      let. _ = otherwise(env, d1 => Filter(f1, d1) |> rewrap)
      and. d1 = req_final(req(env), d1 => Filter(f1, d1) |> wrap_ctx, d1);
      Step({
        expr: d1,
        side_effects: [],
        kind: CompleteFilter,
        is_value: true,
        at: None,
      });
    | Module(items) =>
      /* Items evaluate in order, each binding scoping over the items after
         it; manifest type items and hole items are inert, and evaluated value
         bindings are ModVal. */
      /* The inert items do not run, so the values of the names in their
         expressions are put into them where the module passes them. Those
         before anything that has run are passed at its first step. */
      let close = (env, items) =>
        List.exists(items, ~f=holds_expression)
          ? Substitution.in_mod_items(env, items) : items;
      let close_leading = prefix =>
        List.exists(prefix, ~f=Mod.has_run) ? prefix : close(env, prefix);
      switch (Mod.split_pending(items)) {
      | (prefix, None) =>
        let prefix = close_leading(prefix);
        let. _ =
          otherwise(env, ds =>
            Module(Mod.with_modval_defs(prefix, ds)) |> rewrap
          )
        and. _ =
          req_all_final(
            req(env),
            (ctx, ds) => ModuleVal(prefix, ctx, ds) |> wrap_ctx,
            Mod.modval_defs(prefix),
          );
        Constructor;
      | (prefix, Some((item, suffix))) =>
        let prefix = close_leading(prefix);
        let rebuild = (item: Mod.t) =>
          Module(prefix @ [item] @ suffix) |> rewrap;
        /* Whether this is the last pending item: only inert type items
           follow, so once it is done the module is a value. A probed literal
           keeps its id, so re-traversing the module would sample it twice. */
        let is_last = Option.is_none(snd(Mod.split_pending(suffix)));
        /* An early binding in the stepper may leave steps in a ModVal.
           They remain available even while a later item cannot match. The
           evaluator has already run those definitions, including probes. */
        let (let.definition) = (d1, rule) => {
          let. _ =
            otherwise(env, (_, d1) => rebuild(Mod.with_def(item, d1)))
          and. _ =
            req_all_final(
              req(env),
              (ctx, ds) => ModuleVal(items, ctx, ds) |> wrap_ctx,
              switch (mode) {
              | `Environment => []
              | `Substitution => Mod.modval_defs(prefix)
              },
            )
          and. d1' =
            req_final(
              req(env),
              d1 => ModuleItem(prefix, item, d1, suffix) |> wrap_ctx,
              d1,
            );
          rule(d1');
        };
        /* A binding item: its definition evaluated, then matched against
           the pattern, the bindings scoping over the items after it. */
        let bind = (dp: Pat.t, d1) => {
          let.definition d1' = d1;
          let.wrap_closure _ = (env, rebuild(Mod.with_def(item, d1')));
          let { matches, samples } = match_in(env, dp, d1');
          switch (matches) {
          | IndetMatch
          | DoesNotMatch => Indet
          /* Unlike an ordinary let, this pattern may still export a
             member, even when its name is not yet known. */
          | Matches(_) when Pat.has_hole_binder(dp) => Indet
          | Matches(env') =>
            let prefix' =
              List.fold_left(
                ~f=
                  (prefix, (x, v)) =>
                    Mod.add_modval(prefix, Mod.label(item, x), v),
                ~init=prefix,
                env',
              );
            let side_effects: list(EvaluatorState.effect) = [
              RecordPatMatch({
                pat: dp,
                rhs: d1,
                samples,
              }),
            ];
            let kind =
              ModuleBind(
                switch (mode) {
                | `Environment => ""
                | `Substitution =>
                  env'
                  |> List.map(~f=((x, _)) => Mod.label(item, x))
                  |> String.concat(~sep=", ")
                },
              );
            if (is_last) {
              let suffix =
                List.exists(suffix, ~f=holds_expression)
                  ? Substitution.in_mod_items(
                      Environment.add_bindings(env, env'),
                      suffix,
                    )
                  : suffix;
              Step({
                expr: Module(prefix' @ suffix) |> rewrap,
                side_effects,
                kind,
                is_value: true,
                at: Some(Mod.rep_id(item)),
              });
            } else {
              /* Fresh id: a probe on the module samples its value once, at
                 this level. The new bindings scope over the items after
                 this one, not the members already evaluated before it. */
              switch (mode) {
              | `Environment =>
                let (rest, side_effects) =
                  under_bindings(
                    env',
                    Module(suffix) |> DHExp.fresh,
                    side_effects,
                  );
                ModuleStep({
                  items: prefix',
                  rest,
                  side_effects,
                  kind,
                });
              | `Substitution =>
                let env'' = Environment.add_bindings(env, env');
                Step({
                  expr:
                    Module(
                      prefix' @ Substitution.in_mod_items(env'', suffix),
                    )
                    |> DHExp.fresh,
                  side_effects,
                  kind,
                  is_value: false,
                  at: Some(Mod.rep_id(item)),
                });
              };
            };
          };
        };
        /* The module once a non-binding item, that the stepper shows [at] an
           id, is discarded. Its id is fresh until it is a value, as after a
           binding item. */
        let discard = at =>
          switch (mode) {
          | `Environment when !is_last =>
            ModuleStep({
              items: prefix,
              rest: Module(suffix) |> DHExp.fresh,
              side_effects: [],
              kind: ModuleDiscardExp,
            })
          | `Environment
          | `Substitution =>
            Step({
              expr:
                is_last
                  ? Module(prefix @ close(env, suffix)) |> rewrap
                  : Module(prefix @ suffix) |> DHExp.fresh,
              side_effects: [],
              kind: ModuleDiscardExp,
              is_value: is_last,
              at: Some(at),
            })
          };
        switch (item.term) {
        | ModExp(d1) =>
          /* The item is rendered as its expression. */
          let.definition d1' = d1;
          discard(DHExp.rep_id(d1'));
        | ModLet(dp, d1)
        | ModRenamed(_, dp, d1) => bind(dp, d1)
        /* Elaboration turns a `module` item into a `let` item, as
           ModuleExp into Let. Type and hole items are skipped by
           split_pending: a hole may be a member still to be written. */
        | ModuleMod(_, _)
        | ModType(_, _)
        | EmptyHole
        | MultiHole(_) =>
          let. _ = otherwise(env, d);
          Indet;
        /* What is no item binds nothing. */
        | Invalid(_) =>
          let. _ = otherwise(env, d);
          discard(Mod.rep_id(item));
        | ModVal(_, _) =>
          /* Never pending: split_pending takes evaluated bindings as the
             prefix. */
          let. _ = otherwise(env, d);
          Indet;
        };
      };
    // ModuleExp is elaborated to Let before reaching dynamics
    | ModuleExp(_) =>
      let. _ = otherwise(env, d);
      Indet;
    };
  };
};

let should_hide_step_kind = (~settings: CoreSettings.Evaluation.t) =>
  fun
  | LetBind(_)
  | TheoremBind
  | Seq
  | UpdateTest
  | TypFunAp
  | FunAp
  | DeferredAp
  | BuiltinAp(_)
  | BinOp(_)
  | Dot
  | UnOp(_)
  | ListCons
  | ListConcat
  | TupleExtension => false
  | CaseApply => !settings.show_case_steps
  | Projection // TODO(Matt): We don't want to show projection to the user
  | Conditional(_)
  | ModuleBind(_)
  | ModuleDiscardExp
  | RemoveTypeAlias
  | RemoveUse
  | InvalidStep
  | VarLookup => false
  | AscriptionAp
  | Ascription => !settings.show_ascription_steps
  | FixUnwrap => !settings.show_fixpoints
  | CompleteClosure
  | CompleteFilter
  | BuiltinWrap
  | WrapClosure
  | FixClosure
  | MarkIncomparable
  | RecordTheorem
  | RemoveParens
  | RemoveExplicitNonlabel => true;

let stepper_justification: step_kind => string =
  fun
  | LetBind(s) => "substitution for " ++ s
  | TheoremBind => "theorem substitution"
  | RecordTheorem => "record theorem"
  | Seq => "sequence"
  | FixUnwrap => "unroll fixpoint"
  | UpdateTest => "update test"
  | TypFunAp => "apply type function"
  | FunAp => "apply function"
  | DeferredAp => "deferred application"
  | BuiltinWrap => "wrap builtin"
  | BuiltinAp(s) => "evaluate " ++ s
  | UnOp(Int(Minus) | Nat(Minus) | Float(Minus) | SInt(Minus))
  | BinOp(SInt(Plus | Minus | Times | Power | Divide))
  | BinOp(Nat(Plus | Minus | Times | Power | Divide))
  | BinOp(Float(Plus | Minus | Times | Power | Divide))
  | BinOp(Int(Plus | Minus | Times | Power | Divide)) => "arithmetic"
  | BinOp(Nat(LessThan | LessThanOrEqual | GreaterThan | GreaterThanOrEqual))
  | BinOp(Int(LessThan | LessThanOrEqual | GreaterThan | GreaterThanOrEqual))
  | BinOp(
      SInt(LessThan | LessThanOrEqual | GreaterThan | GreaterThanOrEqual),
    )
  | BinOp(
      Float(LessThan | LessThanOrEqual | GreaterThan | GreaterThanOrEqual),
    ) => "comparison"
  | BinOp(Float(Equals | NotEquals))
  | BinOp(Poly(Equals | NotEquals)) => "check equality"
  | BinOp(String(Concat)) => "string manipulation"
  | UnOp(Bool(Not))
  | BinOp(Bool(_)) => "boolean logic"
  | Conditional(_) => "conditional"
  | ListCons => "list manipulation"
  | ListConcat => "list manipulation"
  | CaseApply => "case selection"
  | Projection => "projection" // TODO(Matt): We don't want to show projection to the user
  | InvalidStep => "error"
  | VarLookup => "variable lookup"
  | AscriptionAp
  | Ascription => "ascription transition"
  | FixClosure => "fixpoint closure"
  | CompleteFilter => "complete filter"
  | CompleteClosure => "complete closure"
  | WrapClosure => "wrap closure"
  | RemoveTypeAlias => "define type"
  | RemoveUse => "set use type"
  | RemoveParens => "remove parentheses"
  | RemoveExplicitNonlabel => "drop explicit non-label"
  | ModuleBind(s) => "module binding for " ++ s
  | ModuleDiscardExp => "discard module expression"
  | Dot => "member access"
  | TupleExtension => "Tuple extension"
  | MarkIncomparable => "mark equality as incomparable";
