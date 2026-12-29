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

let rec matches =
        (
          env: Environment.t(Exp.t),
          flt: FilterEnvironment.t,
          ctx: EvalCtx.t,
          exp: DHExp.t,
          act: FilterAction.t,
          idx: int,
        )
        : (FilterAction.t, int, EvalCtx.t) => {
  let composed = EvalCtx.compose(ctx, exp);
  let (pact, pidx) = (act, idx);
  let (mact, midx) = FilterMatcher.matches(~env, ~exp=composed, ~act, flt);
  let (act, idx) =
    switch (ctx) {
    | Term({ term: Filter(_, _), _ }) => (pact, pidx)
    /* No filter picks out a filter form, only what is in it. Every other
       form takes the newest action whose pattern it matches. */
    | _ => midx > pidx ? (mact, midx) : (pact, pidx)
    };
  let map = ((a, i, c), f) => {
    (a, i, f(c));
  };
  let (let+) = map;
  let (ract, ridx, rctx) =
    switch (ctx) {
    | Mark => (act, idx, EvalCtx.Mark)
    | Term({ term, ids }) =>
      let rewrap = term =>
        EvalCtx.Term({
          term,
          ids,
        });
      switch ((term: EvalCtx.term)) {
      | Closure(env, ctx) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        Closure(env, ctx) |> rewrap;
      | Filter(Filter(flt'), ctx) =>
        let flt = flt |> FilterEnvironment.extends(flt');
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        Filter(Filter(flt'), ctx) |> rewrap;
      | Filter(Residue(idx, act), ctx) =>
        let (ract, ridx, rctx) = matches(env, flt, ctx, exp, act, idx);
        if (ridx == idx && FilterAction.equal_count(snd(ract), All)) {
          (ract, ridx, Filter(Residue(idx, act), rctx) |> rewrap);
        } else {
          (ract, ridx, rctx);
        };
      | Seq1(ctx, d2) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        Seq1(ctx, d2) |> rewrap;
      | Seq2(d1, ctx) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        Seq2(d1, ctx) |> rewrap;
      | Let1(d1, ctx, d3) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        Let1(d1, ctx, d3) |> rewrap;
      | Let2(d1, d2, ctx) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        Let2(d1, d2, ctx) |> rewrap;
      | Theorem(dp, d1, ctx) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        Theorem(dp, d1, ctx) |> rewrap;
      | ModuleItem(prefix, item, ctx, suffix) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        ModuleItem(prefix, item, ctx, suffix) |> rewrap;
      | ModuleVal(items, ctx, ds) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        ModuleVal(items, ctx, ds) |> rewrap;
      | Fun(dp, ctx, ty, name) =>
        // TODO: Should this env include the bound variables?
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        Fun(dp, ctx, ty, name) |> rewrap;
      | FixF(name, ctx, env') =>
        let+ ctx =
          matches(Option.value(~default=env, env'), flt, ctx, exp, act, idx);
        FixF(name, ctx, env') |> rewrap;
      | Ap1(dir, ctx, d2) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        Ap1(dir, ctx, d2) |> rewrap;
      | Ap2(dir, d1, ctx) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        Ap2(dir, d1, ctx) |> rewrap;
      | TypAp(ctx, ty) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        TypAp(ctx, ty) |> rewrap;
      | DeferredAp1(ctx, d2) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        DeferredAp1(ctx, d2) |> rewrap;
      | DeferredAp2(d1, entry, ds) =>
        let+ ctx = matches(env, flt, TupleEntry.value(entry), exp, act, idx);
        DeferredAp2(d1, TupleEntry.map(_ => ctx, entry), ds) |> rewrap;
      | If1(ctx, d2, d3) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        If1(ctx, d2, d3) |> rewrap;
      | If2(d1, ctx, d3) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        If2(d1, ctx, d3) |> rewrap;
      | If3(d1, d2, ctx) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        If3(d1, d2, ctx) |> rewrap;
      | UnOp(op, ctx) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        UnOp(op, ctx) |> rewrap;
      | BinOp1(op, ctx, d1) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        BinOp1(op, ctx, d1) |> rewrap;
      | BinOp2(op, d1, ctx) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        BinOp2(op, d1, ctx) |> rewrap;
      | TupleExtension1(ctx, d2) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        TupleExtension1(ctx, d2) |> rewrap;
      | TupleExtension2(d1, ctx) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        TupleExtension2(d1, ctx) |> rewrap;
      | Tuple(entry, ds) =>
        let+ ctx = matches(env, flt, TupleEntry.value(entry), exp, act, idx);
        Tuple(TupleEntry.map(_ => ctx, entry), ds) |> rewrap;
      | Dot(ctx, l) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        Dot(ctx, l) |> rewrap;
      | Test(ctx) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        Test(ctx) |> rewrap;
      | HintedTest(ctx, hint) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        HintedTest(ctx, hint) |> rewrap;
      | Parens(ctx) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        Parens(ctx) |> rewrap;
      | ListLit(ctx, ds, ty) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        ListLit(ctx, ds, ty) |> rewrap;
      | Cons1(ctx, d2, ty) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        Cons1(ctx, d2, ty) |> rewrap;
      | Cons2(d1, ctx, ty) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        Cons2(d1, ctx, ty) |> rewrap;
      | ListConcat1(ctx, d2, ty) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        ListConcat1(ctx, d2, ty) |> rewrap;
      | ListConcat2(d1, ctx, ty) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        ListConcat2(d1, ctx, ty) |> rewrap;
      | MultiHole(ctx, (dl, dr)) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        MultiHole(ctx, (dl, dr)) |> rewrap;
      | Asc(ctx, ty) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        Asc(ctx, ty) |> rewrap;
      | MatchScrut(ctx, rs) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        MatchScrut(ctx, rs) |> rewrap;
      | MatchRule(scr, p, ctx, rs) =>
        let+ ctx = matches(env, flt, ctx, exp, act, idx);
        MatchRule(scr, p, ctx, rs) |> rewrap;
      };
    };
  switch (ctx) {
  | Term({ term: Filter(_), _ }) => (ract, ridx, rctx)
  | _
      when
        midx == ridx
        && midx > pidx
        && FilterAction.equal_count(snd(mact), All) => (
      ract,
      ridx,
      Term({
        term: Filter(Residue(midx, mact), rctx),
        ids: [Id.mk()],
      }),
    )
  /* What was found inside stands, whatever the form. */
  | _ => (ract, ridx, rctx)
  };
};

let should_hide_eval_obj =
    (~settings: CoreSettings.t, x: EvalObj.t)
    : (FilterAction.action, EvalObj.t) =>
  if (should_hide_step_kind(~settings=settings.evaluation, x.knd)
      || !settings.show_implicit_quantifiers
      && ImplicitQuantification.is_implicit_typap(x.d_loc)) {
    (Eval, x);
  } else {
    let (act, _, ctx) =
      matches(Environment.empty, [], x.ctx, x.d_loc, (Step, One), 0);
    switch (act) {
    | (Eval, _) => (
        Eval,
        {
          ...x,
          ctx,
        },
      )
    | (Step, _) => (
        Step,
        {
          ...x,
          ctx,
        },
      )
    };
  };

/* A derivation or proof can quote a bound name. Substituting an unfinished
   expression for that name freezes it there, since quoted terms do not step. */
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
    let f_typ = (continue, ty: Typ.t) =>
      switch (ty.term) {
      | ProofOf(e) =>
        quoted := Exp.free_vars(e) @ quoted^;
        ty;
      /* Only proof types quote expressions. */
      | _ => continue(ty)
      };
    ignore(Exp.map_term(~f_exp, ~f_typ, body));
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
              Poly.equal(s.kind, AscriptionAp)
              || Poly.equal(s.kind, ModuleDiscardExp)
              || binds_quoted(undo)
            ) => r
      | Step(s) =>
        Result.Step([
          EvalObj.mk(
            ~is_early=!List.is_empty(rq_steps),
            Mark,
            env,
            undo,
            s.kind,
            s.at,
          ),
          ...rq_steps,
        ])
      | ModuleStep({ kind, _ }) =>
        Result.Step([
          EvalObj.mk(
            ~is_early=!List.is_empty(rq_steps),
            Mark,
            env,
            undo,
            kind,
            None,
          ),
          ...rq_steps,
        ])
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
  Decompose.Result.unbox(rs) |> List.rev;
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
    |> List.map(~f=should_hide_eval_obj(~settings))  // NOTE: should_hide_eval_obj actually changes the eval obj to do filter bookkeeping!!!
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
    decompose(exp, env) |> List.map(~f=should_hide_eval_obj(~settings)); // NOTE: should_hide_eval_obj actually changes the eval obj to do filter bookkeeping!!!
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
