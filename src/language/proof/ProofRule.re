open Util;

/* A theorem statement read as a rewrite rule: `forall x -> A ==> l == r`
 * is the rule `l |-> r` (and back) over the binder `x`, with the
 * assumption `A`. */

[@deriving (show({with_path: false}), sexp, yojson)]
type conclusion =
  | Equality(Exp.t, Exp.t)
  /* A boolean conclusion `P`, read as `P == true`. Only `BoolReading`
   * produces it. */
  | BoolFact(Exp.t)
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
      SemanticCtx.bind_pattern(p, Typ.temp(Unknown(Internal)), Ctx.empty)
      |> Option.map(~f=(x: Ctx.t) => x.entries)
      |> OptUtil.get(() => []);
    let (bindings, core) = peel_binders(e);
    (bindings' @ bindings, core);
  /* Binders range over values of unknown type, so a statement proved
   * for a type parameter applies at any type. */
  | None =>
    switch (ProofSyntax.typfun(exp)) {
    | Some((_, e)) => peel_binders(e)
    | None => ([], exp)
    }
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

/* The rule's conclusion as written: a `BoolFact` is the bare boolean,
 * not the equation it is read as. */
let conclusion_exp = (rule: t): Exp.t =>
  switch (rule.conclusion) {
  | Equality(e1, e2) => Exp.fresh(BinOp(Poly(Equals), e1, e2))
  | BoolFact(e)
  | Other(e) => e
  };

/* A rule concluding `l R r`, for an order relation `R` of Int, read as
 * rewriting `l` to `r` by `R`. */
let order = (rule: t): option((Relation.t, t)) =>
  switch (Exp.term_of(conclusion_exp(rule))) {
  | BinOp(Int(op), l, r) =>
    Relation.of_comparison(op)
    |> Option.map(~f=relation =>
         (
           relation,
           {
             ...rule,
             conclusion: Equality(l, r),
           },
         )
       )
  | _ => None
  };

// Instantiating a binder

/* Eliminate the quantifier over `x` in a proposition by substituting
 * `e` for it, the semantics of `revert <fact> with x = e`:
 *
 *   `forall x -> B`            ↦  `B[x := e]`
 *
 * Remove the binder first so capture-avoiding substitution sees the
 * preceding quantifiers too. In `forall y -> forall x -> P(x, y)` at
 * `x = y`, the result is `forall y' -> P(y, y')`. */
let instantiate_binder = (x: Var.t, e: Exp.t, prop: Exp.t): option(Exp.t) => {
  let rec remove = prop =>
    switch (ProofSyntax.shape(prop)) {
    | Forall(pat, body) =>
      switch (ProofSyntax.pat_to_name(pat)) {
      | Some(actual) when String.equal(actual, x) => Some(body)
      | None when List.mem(Pat.bound_vars(pat), x, ~equal=String.equal) =>
        None
      | Some(_)
      | None =>
        remove(body) |> Option.map(~f=b => Exp.fresh(Forall(pat, b)))
      }
    | TypFun(_, body, _) => remove(body)
    | _ => None
    };

  remove(prop)
  |> Option.map(~f=Substitution.in_exp(Environment.of_bindings([(x, e)])));
};

/* The boolean reading.
 *
 * A rule that holds says its conclusion denotes `true`, so a boolean
 * conclusion `P` (a comparison, a connective, a Bool-typed application)
 * can be read as the equation `P == true`, which
 * makes it usable as a rewrite rule. So `... ==> (a * b != 0)` needs no
 * trailing `== true`.
 *
 * The reading is applied where a rule is used, never inside
 * `exp_to_rule`: goal classification and `conclusion_exp` must see the
 * proposition as written. */
module BoolReading = {
  /* A syntactic answer to "is this expression boolean-valued?". `Unclear`
   * is the answer for a variable, an application, a `case` or an `if`,
   * whose type only the statics knows. */
  type shape =
    | Boolean
    | NotBoolean
    | Unclear;

  let rec shape = (e: Exp.t): shape => {
    /* Spelled out rather than read off `Operators.semantics_of_bin_op` so
     * that a new operator is a non-exhaustive-match warning here. */
    let bin_op_is_bool = (op: Operators.op_bin): bool =>
      switch (op) {
      | Bool(And | Or | Implies)
      | Poly(Equals | NotEquals) => true
      | Int(op)
      | SInt(op)
      | Nat(op) =>
        switch (op) {
        | LessThan
        | LessThanOrEqual
        | GreaterThan
        | GreaterThanOrEqual => true
        | Plus
        | Minus
        | Times
        | Power
        | Divide => false
        }
      | Float(op) =>
        switch (op) {
        | LessThan
        | LessThanOrEqual
        | GreaterThan
        | GreaterThanOrEqual
        | Equals
        | NotEquals => true
        | Plus
        | Minus
        | Times
        | Power
        | Divide => false
        }
      | String(Concat) => false
      };
    let un_op_is_bool = (op: Operators.op_un): bool =>
      switch (op) {
      | Bool(Not) => true
      | Int(Minus)
      | Nat(Minus)
      | SInt(Minus)
      | Float(Minus) => false
      };
    switch (e |> Exp.term_of) {
    | Parens(e)
    | Projector(_, e)
    | Asc(e, _) => shape(e)
    | Atom(Bool(_)) => Boolean
    | Atom(Int(_) | Nat(_) | SInt(_) | Float(_) | String(_)) => NotBoolean
    | UnOp(op, _) => un_op_is_bool(op) ? Boolean : NotBoolean
    | Standard(_) => Boolean
    | BinOp(op, _, _) => bin_op_is_bool(op) ? Boolean : NotBoolean
    | ListLit(_)
    | Tuple(_)
    | Cons(_, _)
    | ListConcat(_, _)
    | Fun(_, _, _, _)
    | TypFun(_, _, _) => NotBoolean
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Wildcard(_)
    | Undefined
    | DrvQuote(_)
    | Constructor(_)
    | Label(_)
    | ExplicitNonlabel
    | TupLabel(_)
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
    | Filter(_)
    | Closure(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Module(_)
    | ModuleExp(_) => Unclear
    };
  };

  /* `Other(P)` becomes `BoolFact(P)` when `P` is a boolean proposition.
   * `~statics` is type evidence for an `Unclear` shape; without it the
   * reading is purely syntactic. Anything it can't settle stays `Other`,
   * which can't rewrite. */
  let apply = (~statics: option(ProofStatics.t)=None, rule: t): t => {
    let is_bool_prop = (e: Exp.t): bool =>
      switch (shape(e), statics) {
      | (Boolean, _) => true
      | (NotBoolean, _)
      | (Unclear, None) => false
      | (Unclear, Some(statics)) =>
        switch (Option.map(~f=Typ.term_of, statics.typ(Exp.rep_id(e)))) {
        | Some(Atom(Bool)) => true
        | Some(_)
        | None => false
        }
      };
    switch (rule.conclusion) {
    | Equality(_, _)
    | BoolFact(_) => rule
    | Other(e) =>
      is_bool_prop(e)
        ? {
          ...rule,
          conclusion: BoolFact(e),
        }
        : rule
    };
  };

  /* The equation a `BoolFact` is read as, for display. */
  let equation = (rule: t): option(Exp.t) =>
    switch (rule.conclusion) {
    | BoolFact(e) =>
      Some(
        Exp.fresh(BinOp(Poly(Equals), e, Exp.fresh(Atom(Bool(true))))),
      )
    | Equality(_, _)
    | Other(_) => None
    };
};

let rec conjunction =
  fun
  | [] => Exp.fresh(Atom(Bool(true)))
  | [a] => a
  | [a, ...rest] => Exp.fresh(BinOp(Bool(And), a, conjunction(rest)));

/* The rule read as an implication: its conclusion rewrites to the
 * conjunction of its assumptions (`true` with none). That isn't an
 * equation: what it rewrites to implies what it rewrote. */
let implication = (rule: t): t => {
  bindings: rule.bindings,
  assumptions: [],
  conclusion: Equality(conclusion_exp(rule), conjunction(rule.assumptions)),
};

/* The rule read as an implication the other way: the conjunction of its
 * assumptions rewrites to its conclusion, which it implies. */
let consequence = (rule: t): t => {
  bindings: rule.bindings,
  assumptions: [],
  conclusion: Equality(conjunction(rule.assumptions), conclusion_exp(rule)),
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
      (
        ~statics,
        ~env,
        ~type_of=?,
        ~bindings=?,
        ~reverse=false,
        rule: t,
        exp: Exp.t,
      )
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
      MatchExp.match_exp(
        ~statics,
        ~type_of?,
        ~defs=env,
        ~exp_r_ctx=bindings,
        from,
        exp,
      )
      |> Option.map(~f=mctx => (MatchExp.substitute_exp(mctx, to_), mctx));
    switch (rule.conclusion) {
    /* Right matches the LHS and rewrites to the RHS. */
    | Equality(a, b) => (via(b, a), via(a, b))
    /* Read as `P == true`. Forward (`rewrite`) rewrites `P` to `true`.
     *
     * Reverse (`rewriteleft`) rewrites a `true` in the goal to `P`. That is
     * sound, but `true` occurs everywhere, so offering it during rule
     * discovery would make every boolean rule "active" at every `true`.
     * Only an explicit citation, which names the rule, the direction and
     * the occurrence, turns it on (`~reverse`). */
    | BoolFact(p) => (
        reverse ? via(Exp.fresh(Atom(Bool(true))), p) : None,
        via(p, Exp.fresh(Atom(Bool(true)))),
      )
    | Other(_) => (None, None)
    };
  };

  /* The rewrites the checker accepts: those whose match assigned every
   * binder. */
  let apply =
      (~statics, ~env, ~reverse=false, rule: t, exp: Exp.t)
      : (option(Exp.t), option(Exp.t)) => {
    let (l, r) = matches(~statics, ~env, ~reverse, rule, exp);
    let determined = side =>
      switch (side) {
      | Some((w, mctx)) when !has_unassigned(mctx) => Some(w)
      | Some(_)
      | None => None
      };
    (determined(l), determined(r));
  };

  let is_active = (~statics, ~env, rule: t, exp: Exp.t): bool =>
    switch (apply(~statics, ~env, rule, exp)) {
    | (Some(_), _)
    | (_, Some(_)) => true
    | (None, None) => false
    };
};
