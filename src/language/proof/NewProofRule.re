open Util;

/* A theorem statement read as a rewrite rule: `forall x -> A ==> l == r`
 * is the rule `l |-> r` (and back) over the binder `x`, with the
 * assumption `A`. */

[@deriving (show({with_path: false}), sexp, yojson)]
type conclusion =
  | Equality(Exp.t, Exp.t)
  | Other(Exp.t);

[@deriving (show({with_path: false}), sexp, yojson)]
type t = {
  bindings: list(Ctx.entry),
  /* Conditions on the rule, in source order: the peeled top-level `==>`
   * antecedents (`A ==> B ==> concl` contributes [A, B]). A rule with
   * assumptions is a conditional rewrite rule; applying it emits each assumption,
   * instantiated by the match, as an obligation. */
  assumptions: list(Exp.t),
  conclusion,
};

/* Peel only the outer `forall` binders off a theorem statement,
 * collecting the binders' ctx entries. Returns the remaining core, which
 * may retain `==>` antecedents. */
let rec peel_binders = (exp: Exp.t): (list(Ctx.entry), Exp.t) =>
  switch (ProofSyntax.forall(exp)) {
  | Some((p, e)) =>
    let bindings' =
      NewSemanticCtx.bind_pattern(p, Typ.temp(Unknown(Internal)), Ctx.empty)
      |> Option.map(~f=(x: Ctx.t) => x.entries)
      |> OptUtil.get(() => []);
    let (bindings, core) = peel_binders(e);
    (bindings' @ bindings, core);
  | None => ([], exp)
  };

/* The rule a statement states, read as written. */
let exp_to_rule = (exp: Exp.t): t => {
  /* `A ==> B ==> concl` yields ([A, B], concl). */
  let rec peel_implications = (exp: Exp.t): (list(Exp.t), Exp.t) =>
    switch (ProofSyntax.implication(exp)) {
    | Some((e1, e2)) =>
      let (assumptions, core) = peel_implications(e2);
      ([e1, ...assumptions], core);
    | None => ([], exp)
    };
  let (bindings, core) = peel_binders(exp);
  let (antecedents, conclusion) = peel_implications(core);
  {
    bindings,
    assumptions: antecedents,
    conclusion:
      switch (ProofSyntax.equation(conclusion)) {
      | Some((e1, e2)) => Equality(e1, e2)
      | None => Other(conclusion)
      },
  };
};

/* Rewriting with a rule: matching one side of its conclusion against an
 * expression (MatchExp) and instantiating the other side. */
module Rewrite = {
  /* The match context with every binder of the rule unassigned. */
  let empty_bindings = (bindings: list(Ctx.entry)): MatchExp.match_ctx =>
    List.filter_map(
      ~f=
        (entry: Ctx.entry) =>
          switch (entry) {
          | VarEntry({name, typ, _}) => Some((name, (typ, None)))
          | ConstructorEntry(_)
          | TVarEntry(_)
          | LivelitEntry(_)
          | TheoremEntry(_) => None
          },
      bindings,
    );

  /* Pre-assign one of the rule's binders in a match context, for a
   * `with <var> = <exp>` clause. `None` when `name` is not a binder of the
   * rule, which the caller reports as `UnknownInstantiationVar`. */
  let seed =
      (name: Var.t, exp: Exp.t, bindings: MatchExp.match_ctx)
      : option(MatchExp.match_ctx) =>
    MatchExp.match_ctx_has(bindings, name)
      ? Some(
          List.map(
            ~f=
              ((n, (t, e))) =>
                String.equal(n, name)
                  ? (n, (t, Some(exp))) : (n, (t, e)),
            bindings,
          ),
        )
      : None;

  /* A rewrite from a match that left a binder unassigned would bring the
   * rule's own variable into the goal free. */
  let has_unassigned = (mctx: MatchExp.match_ctx): bool =>
    List.exists(
      ~f=((_, (_, assigned))) => Option.is_none(assigned),
      mctx,
    );

  /* The rule's rewrites of `exp` in each direction, (Left, Right), i.e.
   * (`rewriteleft`, `rewrite`), each with the match context that produced it,
   * so callers can instantiate the rule's assumptions and detect
   * unassigned binders. `~bindings` overrides the initial (all
   * unassigned) match context, which is how a `with` clause is seeded. */
  let matches =
      (~statics, ~env, ~bindings=?, rule: t, exp: Exp.t)
      : (
          option((Exp.t, MatchExp.match_ctx)),
          option((Exp.t, MatchExp.match_ctx)),
        ) => {
    let bindings =
      switch (bindings) {
      | Some(b) => b
      | None => empty_bindings(rule.bindings)
      };
    let via = (from, to_) =>
      MatchExp.match_exp(~statics, ~defs=env, ~exp_r_ctx=bindings, from, exp)
      |> Option.map(~f=mctx => (MatchExp.substitute_exp(mctx, to_), mctx));
    switch (rule.conclusion) {
    /* Right matches the LHS and rewrites to the RHS. */
    | Equality(a, b) => (via(b, a), via(a, b))
    | Other(_) => (None, None)
    };
  };
};
