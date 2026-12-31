open Util;
open Transition;

module EvalObj = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    env: Environment.t(Exp.t), // technically can be calculated from ctx
    d_loc: DHExp.t,
    ctx: EvalCtx.t,
    knd: step_kind,
    at: option(Id.t),
    /* A part that the evaluator would evaluate first still has steps. The
       user may choose such a step, but it is not taken automatically. */
    is_early: bool,
  };

  let mk = (~is_early, ctx, env, d_loc, knd, at) => {
    ctx,
    env,
    d_loc,
    knd,
    at,
    is_early,
  };

  let wrap = (f: EvalCtx.t => EvalCtx.t, obj: t) => {
    ...obj,
    ctx: obj.ctx |> f,
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = {
    exp_idx: int, // The index of the expression being stepped
    at_exp: Exp.t // The expression being stepped
  };

  let persist = (obj: t): persistent => {
    let full_exp = EvalCtx.compose(obj.ctx, obj.d_loc);
    {
      exp_idx: ProofHacks.exp_idx(obj.d_loc, full_exp),
      at_exp: obj.d_loc,
    };
  };
};

/* The context is rebuilt by the path walk below. Keep the action's
   priority separate from the level already represented by a residue. */
module State = {
  type t = {
    act: FilterAction.action,
    act_lvl: int,
    ins_lvl: int,
  };
};

/* Filter patterns retain the environment of their definition when the
   candidate path later crosses a closure with a different environment. */
module ScopedFilters = {
  type t = list((TermBase.filter, Environment.t(Exp.t)));
};

/* Equal levels keep the action already selected. */
let bump = ((act, level), (candidate, candidate_level)) =>
  candidate_level > level ? (candidate, candidate_level) : (act, level);

/* Filters are innermost first. A one-shot match may decide the action,
   but scanning continues to find the persistent match whose own action
   must be recorded. At most one residue is added at this position. */
let lookup =
    (env, flt: ScopedFilters.t, exp, s: State.t)
    : (State.t, option((FilterAction.action, int))) => {
  let rec scan = (flt: ScopedFilters.t, level, s: State.t) =>
    switch (flt) {
    | [] => (s, None)
    | _ when level <= s.ins_lvl => (s, None)
    | [(f, definition_env), ...rest] =>
      if (FilterMatcher.matches_exp(
            ~denv=env,
            exp,
            ~fenv=definition_env,
            f.pat,
          )) {
        let (f_act, f_count) = f.act;
        let (act, act_lvl) = bump((s.act, s.act_lvl), (f_act, level));
        let s = {
          ...s,
          act,
          act_lvl,
        };
        switch (f_count) {
        | One => scan(rest, level - 1, s)
        | All => (
            {
              ...s,
              ins_lvl: level,
            },
            Some((f_act, level)),
          )
        };
      } else {
        scan(rest, level - 1, s);
      }
    };
  scan(flt, List.length(flt), s);
};

/* Coverage, not the winning action, determines whether an existing
   residue remains around its body. Preserve its original syntax ids. */
let keep = (ins_lvl, (act, level), ids, ctx): EvalCtx.t =>
  level <= ins_lvl
    ? ctx
    : Term({
        term: Filter(Residue(act, level), ctx),
        ids,
      });

let is_complete_filter_kind: step_kind => bool =
  fun
  | CompleteFilter => true
  | InvalidStep
  | VarLookup
  | Seq
  | LetBind(_)
  | TheoremBind(_)
  | WrapClosure
  | FixUnwrap(_)
  | FixClosure
  | UpdateTest
  | TypFunAp(_)
  | FunAp(_)
  | DeferredAp
  | AscriptionAp
  | BuiltinWrap
  | BuiltinAp(_)
  | UnOp(_)
  | BinOp(_)
  | MarkIncomparable
  | Dot
  | Conditional(_)
  | Projection
  | TupleExtension
  | ListCons
  | ListConcat
  | CaseApply(_)
  | CompleteClosure
  | Ascription
  | RemoveTypeAlias
  | RemoveUse
  | RemoveParens
  | RemoveExplicitNonlabel
  | ModuleBind(_)
  | ModuleDiscardExp => false;

let matches =
    (
      ~complete_filter=false,
      env: Environment.t(Exp.t),
      flt: FilterEnvironment.t,
      ctx: EvalCtx.t,
      exp: DHExp.t,
      act: FilterAction.action,
      idx: int,
    )
    : (FilterAction.action, int, EvalCtx.t) => {
  let rec walk =
          (env, flt, ctx: EvalCtx.t, exp: DHExp.t, s: State.t)
          : (State.t, EvalCtx.t) => {
    let (s, residue) =
      switch (ctx) {
      | Term({ term: Filter(_), _ }) => (s, None)
      | Mark when complete_filter => (s, None)
      | _ => lookup(env, flt, EvalCtx.compose(ctx, exp), s)
      };
    let map = ((s, ctx), f) => (s, f(ctx));
    let (let+) = map;
    let (result, rctx) =
      switch (ctx) {
      | Mark when complete_filter =>
        /* Only the cleanup leaf skips lookup. Ancestors have already
           propagated their actions and residues along this path. */
        let act_lvl =
          switch (exp.term) {
          | Filter(Residue(act, level), _) =>
            bump((s.act, s.act_lvl), (act, level)) |> snd
          | Filter(Filter(_) | Unresolved(_), _)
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
          | Fun(_)
          | TypFun(_)
          | Tuple(_)
          | LabelLit(_)
          | Dot(_)
          | LivelitName(_)
          | Var(_)
          | Let(_)
          | Theorem(_)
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
          | Closure(_)
          | Cons(_)
          | ListConcat(_)
          | UnOp(_)
          | BinOp(_)
          | BuiltinFun(_)
          | Match(_)
          | TupleExtension(_)
          | Asc(_)
          | Parens(_)
          | Projector(_)
          | FilterAction(_)
          | FilterSelector(_)
          | Module(_)
          | ModuleExp(_) => s.act_lvl
          };
        (
          {
            ...s,
            act: Eval,
            act_lvl,
          },
          EvalCtx.Mark,
        );
      | Mark => (s, EvalCtx.Mark)
      | Term({ term, ids }) =>
        let rewrap = term =>
          EvalCtx.Term({
            term,
            ids,
          });
        switch ((term: EvalCtx.term)) {
        | Closure(env, ctx) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          Closure(env, ctx) |> rewrap;
        | Filter(Unresolved(fexp), ctx) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          Filter(Unresolved(fexp), ctx) |> rewrap;
        | Filter(Filter(flt'), ctx) =>
          let flt = [(flt', env), ...flt];
          let+ ctx = walk(env, flt, ctx, exp, s);
          Filter(Filter(flt'), ctx) |> rewrap;
        | Filter(Residue(act, level), ctx) =>
          let (next_act, next_level) =
            bump((s.act, s.act_lvl), (act, level));
          let next: State.t = {
            act: next_act,
            act_lvl: next_level,
            ins_lvl: max(s.ins_lvl, level),
          };
          let (result, ctx) = walk(env, flt, ctx, exp, next);
          (result, keep(s.ins_lvl, (act, level), ids, ctx));
        | Seq1(ctx, d2) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          Seq1(ctx, d2) |> rewrap;
        | Seq2(d1, ctx) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          Seq2(d1, ctx) |> rewrap;
        | Let1(d1, ctx, d3) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          Let1(d1, ctx, d3) |> rewrap;
        | Let2(d1, d2, ctx) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          Let2(d1, d2, ctx) |> rewrap;
        | Theorem(dp, d1, ctx) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          Theorem(dp, d1, ctx) |> rewrap;
        | ModuleItem(prefix, item, ctx, suffix) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          ModuleItem(prefix, item, ctx, suffix) |> rewrap;
        | ModuleVal(items, ctx, ds) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          ModuleVal(items, ctx, ds) |> rewrap;
        | Fun(dp, ctx, ty, name) =>
          // TODO: Should this env include the bound variables?
          let+ ctx = walk(env, flt, ctx, exp, s);
          Fun(dp, ctx, ty, name) |> rewrap;
        | FixF(name, ctx, env') =>
          let+ ctx =
            walk(Option.value(~default=env, env'), flt, ctx, exp, s);
          FixF(name, ctx, env') |> rewrap;
        | Ap1(dir, ctx, d2) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          Ap1(dir, ctx, d2) |> rewrap;
        | Ap2(dir, d1, ctx) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          Ap2(dir, d1, ctx) |> rewrap;
        | TypAp(ctx, ty) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          TypAp(ctx, ty) |> rewrap;
        | DeferredAp1(ctx, d2) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          DeferredAp1(ctx, d2) |> rewrap;
        | DeferredAp2(d1, entry, ds) =>
          let+ ctx = walk(env, flt, TupleEntry.value(entry), exp, s);
          DeferredAp2(d1, TupleEntry.map(_ => ctx, entry), ds) |> rewrap;
        | If1(ctx, d2, d3) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          If1(ctx, d2, d3) |> rewrap;
        | If2(d1, ctx, d3) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          If2(d1, ctx, d3) |> rewrap;
        | If3(d1, d2, ctx) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          If3(d1, d2, ctx) |> rewrap;
        | UnOp(op, ctx) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          UnOp(op, ctx) |> rewrap;
        | BinOp1(op, ctx, d1) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          BinOp1(op, ctx, d1) |> rewrap;
        | BinOp2(op, d1, ctx) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          BinOp2(op, d1, ctx) |> rewrap;
        | TupleExtension1(ctx, d2) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          TupleExtension1(ctx, d2) |> rewrap;
        | TupleExtension2(d1, ctx) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          TupleExtension2(d1, ctx) |> rewrap;
        | Tuple(entry, ds) =>
          let+ ctx = walk(env, flt, TupleEntry.value(entry), exp, s);
          Tuple(TupleEntry.map(_ => ctx, entry), ds) |> rewrap;
        | Dot(ctx, l) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          Dot(ctx, l) |> rewrap;
        | Test(ctx) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          Test(ctx) |> rewrap;
        | HintedTest(ctx, hint) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          HintedTest(ctx, hint) |> rewrap;
        | Parens(ctx) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          Parens(ctx) |> rewrap;
        | ListLit(ctx, ds, ty) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          ListLit(ctx, ds, ty) |> rewrap;
        | Cons1(ctx, d2, ty) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          Cons1(ctx, d2, ty) |> rewrap;
        | Cons2(d1, ctx, ty) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          Cons2(d1, ctx, ty) |> rewrap;
        | ListConcat1(ctx, d2, ty) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          ListConcat1(ctx, d2, ty) |> rewrap;
        | ListConcat2(d1, ctx, ty) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          ListConcat2(d1, ctx, ty) |> rewrap;
        | MultiHole(ctx, (dl, dr)) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          MultiHole(ctx, (dl, dr)) |> rewrap;
        | Asc(ctx, ty) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          Asc(ctx, ty) |> rewrap;
        | MatchScrut(ctx, rs) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          MatchScrut(ctx, rs) |> rewrap;
        | MatchRule(scr, p, ctx, rs) =>
          let+ ctx = walk(env, flt, ctx, exp, s);
          MatchRule(scr, p, ctx, rs) |> rewrap;
        };
      };
    let rctx =
      switch (residue) {
      | None => rctx
      | Some((act, level)) =>
        EvalCtx.Term({
          term: Filter(Residue(act, level), rctx),
          ids: [Id.mk()],
        })
      };
    (result, rctx);
  };
  let initial: State.t = {
    act,
    act_lvl: idx,
    ins_lvl: 0,
  };
  let scoped_filters = List.map(~f=f => (f, env), flt);
  let (result, ctx) = walk(env, scoped_filters, ctx, exp, initial);
  (result.act, result.act_lvl, ctx);
};

let should_hide_eval_obj =
    (~settings: CoreSettings.t, ~env, x: EvalObj.t)
    : (FilterAction.action, EvalObj.t) => {
  let (act, _idx, ctx) =
    matches(
      ~complete_filter=is_complete_filter_kind(x.knd),
      env,
      [],
      x.ctx,
      x.d_loc,
      Step,
      0,
    );
  let x = {
    ...x,
    ctx,
  };
  switch (act) {
  | Eval => (Eval, x)
  | Step
      when
        should_hide_step_kind(~settings=settings.evaluation, x.knd)
        || !settings.show_implicit_quantifiers
        && ImplicitQuantification.is_implicit_typap(x.d_loc) => (
      Eval,
      x,
    )
  | Step => (Step, x)
  };
};

/* Substituting an unfinished expression for a name quoted by a
   derivation freezes it there, since quoted terms do not step. */
let binds_quoted = (d: DHExp.t): bool => {
  let quotes = (p, body) => {
    let quoted = ref([]);
    let f_exp = (continue, e: DHExp.t) => {
      switch (e.term) {
      | DrvQuote(drv, _) =>
        quoted := DrvTermBase.Any.quoted_names(drv) @ quoted^
      /* No other form quotes a name. */
      | _ => ()
      };
      continue(e);
    };
    ignore(Exp.map_term(~f_exp, body));
    let has = (names, x) => List.mem(names, x, ~equal=String.equal);
    switch (List.filter(Pat.bound_vars(p), ~f=has(quoted^))) {
    | [] => false
    | names => List.exists(names, ~f=has(Exp.free_vars(body)))
    };
  };
  let rec is_quoting_function = (f: DHExp.t) =>
    switch (DHExp.term_of(f)) {
    | Fun(p, body, _, _) => quotes(p, body)
    | Parens(f)
    | Closure(_, f) => is_quoting_function(f)
    /* No other form is applied by putting the argument in a body. */
    | _ => false
    };
  switch (DHExp.term_of(d)) {
  | Let(p, _, body) => quotes(p, body)
  | Module(items) =>
    /* As in the module step, the pending binding scopes over the
       remaining items. An earlier value is already substituted. */
    Option.exists(snd(Mod.split_pending(items)), ~f=((item, rest)) =>
      Option.exists(Mod.binder(item), ~f=p =>
        quotes(
          p,
          {
            ...d,
            term: Module(rest),
          },
        )
      )
    )
  | Match(_, rules) =>
    List.exists(rules, ~f=((p, body)) => quotes(p, body))
  | Ap(_, f, _) => is_quoting_function(f)
  /* A theorem binds a proof, and no other step binds a name of the user's. */
  | _ => false
  };
};

module Decompose = {
  module Result = {
    type t =
      | Indet
      | BoxedValue
      | Step(list(EvalObj.t));

    let unbox = (r: t): list(EvalObj.t) => {
      switch (r) {
      | Indet
      | BoxedValue => []
      | Step(objs) => objs
      };
    };
  };

  module DecomposeEVMode: {
    include
      EV_MODE with type inner_result = Result.t and type result = Result.t;
  } = {
    type requirement('a) = (Result.t, 'a);
    type requirements('a, 'b) = ('b, Result.t, Environment.t(Exp.t), 'a);
    type result = Result.t;
    type inner_result = result;

    let (&&&): (Result.t, Result.t) => Result.t = (u, v) =>
      switch (u, v) {
      | (Step(ss1), Step(ss2)) => Step(ss1 @ ss2)
      | (Step(ss), _)
      | (_, Step(ss)) => Step(ss)
      | (Indet, BoxedValue)
      | (BoxedValue, Indet)
      | (Indet, Indet) => Indet
      | (BoxedValue, BoxedValue) => BoxedValue
      };

    let req_final = (cont, wr, d) => {
      (
        switch (cont(d)) {
        | Result.Indet => Result.Indet
        | Result.BoxedValue => Result.BoxedValue
        | Result.Step(objs) =>
          Result.Step(List.map(~f=EvalObj.wrap(wr), objs))
        },
        d,
      );
    };

    let rec req_all_final' = (cont, wr, ds') =>
      fun
      | [] => (Result.BoxedValue, [])
      | [d, ...ds] => {
          let (r1, v) = req_final(cont, wr(_, (ds', ds)), d);
          let (r2, vs) = req_all_final'(cont, wr, [d, ...ds'], ds);
          (r1 &&& r2, [v, ...vs]);
        };

    let req_all_final = (cont, wr, ds) => {
      req_all_final'(cont, wr, [], ds);
    };

    let (let.): (requirements('a, DHExp.t), 'a => rule) => result = (rq, rl) => {
      let (undo, r, env, v) = rq;
      let rq_steps =
        switch (r) {
        | Result.Step(ss) => ss
        | Result.BoxedValue
        | Result.Indet => []
        };
      switch (rl(v)) {
      | Constructor => r
      | Value => List.is_empty(rq_steps) ? Result.BoxedValue : r
      | Indet => List.is_empty(rq_steps) ? Result.Indet : r
      /* Taking the cast early can lose a failure or a parameter cast.
         Discarding an item early would skip the steps of its expression. */
      | Step(s)
          when
            !List.is_empty(rq_steps)
            && (
              is_complete_filter_kind(s.kind)
              || Poly.equal(s.kind, AscriptionAp)
              || Poly.equal(s.kind, ModuleDiscardExp)
              || binds_quoted(undo)
            ) => r
      | Step(s) =>
        Result.Step(
          rq_steps
          @ [
            EvalObj.mk(
              ~is_early=!List.is_empty(rq_steps),
              Mark,
              env,
              undo,
              s.kind,
              s.at,
            ),
          ],
        )
      | ModuleStep({ kind, _ }) =>
        Result.Step(
          rq_steps
          @ [
            EvalObj.mk(
              ~is_early=!List.is_empty(rq_steps),
              Mark,
              env,
              undo,
              kind,
              None,
            ),
          ],
        )
      // TODO: Actually show these exceptions to the user!
      | exception (EvaluatorError.Exception(_)) => Result.Indet
      };
    };

    let (and.)
        : (requirements('a, 'c => 'b), requirement('c)) =>
          requirements(('a, 'c), 'b) =
        ((u, r1, env, v1), (r2, v2)) => (
      u(v2),
      r1 &&& r2,
      env,
      (v1, v2),
    );

    let otherwise = (env, o) => (o, Result.BoxedValue, env, ());
  };

  module Decomp = Transition(DecomposeEVMode);
  let rec decompose = (~in_closure=?, env, exp) =>
    Decomp.transition(decompose, ~mode=`Substitution, ~in_closure?, env, exp);
};

module TakeStep = {
  module TakeStepEVMode: {
    include
      EV_MODE with
        type inner_result = option(DHExp.t) and type result = option(DHExp.t);
  } = {
    type requirement('a) = 'a;
    type requirements('a, 'b) = 'a;
    type result = option(DHExp.t);
    type inner_result = result;

    // Assume that everything is either value or final as required.
    let req_final = (_, _, d) => d;
    let req_all_final = (_, _, ds) => ds;

    let (let.) = (rq: requirements('a, DHExp.t), rl: 'a => rule) =>
      switch (rl(rq)) {
      | Step({ expr, _ }) => Some(expr)
      | ModuleStep({ items, rest, _ }) =>
        Some(Substitution.with_items_in_front(items, rest))
      | Constructor
      | Value
      | Indet => None
      };

    let (and.) = (x1, x2) => (x1, x2);

    let otherwise = (_, _) => ();
  };

  module TakeStepEV = Transition(TakeStepEVMode);

  let take_step = (~in_closure=?, env, d) =>
    TakeStepEV.transition(
      (~in_closure as _=?, _, _) => None,
      ~mode=`Substitution,
      ~in_closure?,
      env,
      d,
    );
};

let take_step = TakeStep.take_step;

let decompose = (d: DHExp.t, env: Environment.t(Exp.t)) => {
  let rs = Decompose.decompose(env, d);
  Decompose.Result.unbox(rs);
};

/* ========== PUBLIC METHODS ========== */
open OptUtil.Syntax;

[@deriving (show({ with_path: false }), sexp, yojson)]
type step = EvalObj.t;

[@deriving (show({ with_path: false }), sexp, yojson)]
type persistent = EvalObj.persistent;

let persist = EvalObj.persist;

[@deriving (show({ with_path: false }), sexp, yojson)]
type status =
  | AutoStep(step)
  | AvailableSteps(list(step));

let get_status = (~settings: CoreSettings.t, exp, env) => {
  let eos =
    decompose(exp, env)
    |> List.map(~f=should_hide_eval_obj(~settings, ~env))  // NOTE: should_hide_eval_obj actually changes the eval obj to do filter bookkeeping!!!
    |> List.filter(~f=((action, step: EvalObj.t)) =>
         !(step.is_early && FilterAction.equal_action(action, Eval))
       );
  switch (
    List.find(~f=((x, _)) => FilterAction.equal_action(x, Eval), eos)
  ) {
  | Some((_, x)) => AutoStep(x)
  | None => AvailableSteps(List.map(~f=((_, x)) => x, eos))
  };
};

let get_step_id = (step: step): Id.t =>
  Option.value(step.at, ~default=DHExp.rep_id(step.d_loc));

let get_step_kind = (step: step): step_kind => step.knd;

let take_step = (step: EvalObj.t) => {
  let+ next_expr = take_step(step.env, step.d_loc);
  /* Preserve [next_expr]'s own implicit-id classification rather than
     overwriting its ids with [step.d_loc]'s (e.g. stepping a `Let` to an
     implicit `TypFun` or an implicit `TypAp` to a plain `Constructor`). */
  let next_expr =
    EvalCtx.compose(step.ctx, next_expr)
    |> Substitution.in_exp(Environment.empty)
    |> Exp.replace_all_ids;
  next_expr;
};

let refresh_step =
    (
      ~settings: CoreSettings.t,
      exp: Exp.t,
      env: Environment.t(Exp.t),
      step: persistent,
    ) => {
  let eos =
    decompose(exp, env)
    |> List.map(~f=should_hide_eval_obj(~settings, ~env)); // NOTE: should_hide_eval_obj actually changes the eval obj to do filter bookkeeping!!!
  let* desired_id =
    ProofHacks.nth_exp(step.at_exp, step.exp_idx, exp)
    |> Option.map(~f=IdTagged.ids);
  let* (h, x) =
    List.find(
      ~f=
        ((_, step': step)) =>
          List.equal(Id.equal, IdTagged.ids(step'.d_loc), desired_id),
      eos,
    );
  Some((h, x));
};
