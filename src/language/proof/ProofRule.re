open Util;

[@deriving (show({with_path: false}), sexp, yojson)]
type conclusion =
  | Equality(Exp.t, Exp.t)
  | Other(Exp.t);

[@deriving (show({with_path: false}), sexp, yojson)]
type t = {
  bindings: list(Ctx.entry),
  // assumptions: list(Exp.t),
  conclusion,
};

let rec exp_to_rule = (exp: Exp.t): t =>
  switch (exp |> Exp.strip_wrappers |> Exp.term_of) {
  | Forall(p, e) =>
    let bindings' =
      ProofHacks.dhpat_extend_ctx(p, Typ.temp(Unknown(Internal)), Ctx.empty)
      |> Option.map(~f=(x: Ctx.t) => x.entries)
      |> OptUtil.get(() => []);
    let {bindings, conclusion} = exp_to_rule(e);
    {
      bindings: bindings' @ bindings,
      conclusion,
    };
  // | BinOp(Bool(Or), {term: UnOp(Bool(Not), e1), _}, e2) =>
  //   // TODO: Negate more generally and implication
  //   let {bindings, assumptions, conclusion} = exp_to_rule(e2);
  //   {
  //     bindings,
  //     assumptions: [e1] @ assumptions,
  //     conclusion,
  //   };
  | BinOp(Poly(Equals), e1, e2) => {
      bindings: [],
      conclusion: Equality(e1, e2),
    }
  | _ => {
      bindings: [],
      conclusion: Other(exp),
    }
  };

let conclusion_exp = (rule: t): Exp.t =>
  switch (rule.conclusion) {
  | Equality(e1, e2) => Exp.fresh(BinOp(Poly(Equals), e1, e2))
  | Other(e) => e
  };

let rec get_empty_bindings = (ctx: list(Ctx.entry)) =>
  switch (ctx) {
  | [] => []
  | [VarEntry(var_entry), ...rs] => [
      (var_entry.name, (var_entry.typ, None)),
      ...get_empty_bindings(rs),
    ]
  | [
      ConstructorEntry(_) | TVarEntry(_) | LivelitEntry(_) | TheoremEntry(_),
      ...rs,
    ] =>
    get_empty_bindings(rs)
  };

let can_eq =
    (~info_map, ~env, rule: t, exp: Exp.t): (option(Exp.t), option(Exp.t)) => {
  switch (rule.conclusion) {
  | Equality(a, b) =>
    let bindings = get_empty_bindings(rule.bindings);
    let statics = ProofStatics.of_info_map(info_map);
    let exp = Substitution.in_exp(env, exp);
    (
      MatchExp.match_exp(
        ~statics,
        ~defs=Environment.empty,
        ~exp_r_ctx=bindings,
        b,
        exp,
      )
      |> Option.map(~f=MatchExp.substitute_exp(_, a)),
      MatchExp.match_exp(
        ~statics,
        ~defs=Environment.empty,
        ~exp_r_ctx=bindings,
        a,
        exp,
      )
      |> Option.map(~f=MatchExp.substitute_exp(_, b)),
    );
  | Other(_) => (None, None)
  };
};

let is_active = (~info_map, ~env, rule: t, exp: Exp.t): bool =>
  switch (can_eq(~info_map, ~env, rule, exp)) {
  | (Some(_), _)
  | (_, Some(_)) => true
  | _ => false
  };

let get_coctx = (ctx: Ctx.t, ana: Typ.t, rule: t): CoCtx.t => {
  let full_ctx = List.fold_left(~f=Ctx.extend, ~init=ctx, rule.bindings);
  let c_exp = conclusion_exp(rule);
  /* TODO[Matt]: using full statics here feels a little overblown
     especially given we need to fake some settings to it, perhaps
     discuss with Andrew */
  let (statics, _) = Statics.mk(~ana, CoreSettings.on, full_ctx, c_exp);
  let root_id = Exp.rep_id(c_exp);
  let inner_coctx =
    switch (Statics.Map.lookup_exp(root_id, statics)) {
    | Some(exp) => Info.exp_co_ctx(exp)
    | None => []
    };
  CoCtx.mk(ctx, full_ctx, inner_coctx);
};
