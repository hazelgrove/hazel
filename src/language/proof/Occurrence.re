open Util;

/* Locating the subterm a proof focus selects.
 *
 * `from <nth> <exp> do` selects the nth subterm of the goal that equals
 * `<exp>`, counting left to right in the source and not descending into a
 * counted match. The stepper counts with `index`, which is 0-based; the checker
 * reads the occurrence back with `nth_env_target`. */

/* Immediate expression children, in `map_term` order, including those
 * inside patterns. */
let children = (e: Exp.t): list(Exp.t) => {
  let kids = ref([]);
  let root_id = Exp.rep_id(e);
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (cont, inner) =>
          if (Id.equal(Exp.rep_id(inner), root_id)) {
            cont(inner);
          } else {
            kids := [inner, ...kids^];
            inner;
          },
      e,
    );
  List.rev(kids^);
};

/* The subterms of `e` in source order, each before its own subterms, not
 * descending into a subterm `stop` accepts. `map_term` can't give this
 * order: OCaml evaluates constructor arguments right to left, so it
 * visits `b` before `a` in `a + b`. */
let rec in_source_order = (~stop: Exp.t => bool, e: Exp.t): list(Exp.t) => {
  let in_pat = (p: Pat.t): list(Exp.t) => {
    let found = ref([]);
    let _: Pat.t =
      Pat.map_term(
        ~f_exp=
          (_, e) => {
            found := [e, ...found^];
            e;
          },
        p,
      );
    List.rev(found^);
  };
  let kids =
    switch (Exp.term_of(e)) {
    | Invalid(_)
    | EmptyHole
    | Deferral(_)
    | Undefined
    | Atom(_)
    | Constructor(_)
    | Label(_)
    | ExplicitNonlabel
    | LivelitName(_)
    | Var(_)
    | BuiltinFun(_) => []
    | DynamicErrorHole(a, _)
    | TypFun(_, a, _)
    | TyAlias(_, _, a)
    | Use(_, a)
    | TypAp(a, _)
    | Test(a)
    | Filter(_, a)
    | Closure(_, a)
    | Parens(a)
    | Projector(_, a)
    | UnOp(_, a)
    | Standard(a)
    | Asc(a, _) => [a]
    | TupLabel(a, b)
    | Dot(a, b)
    | Ap(_, a, b)
    | Seq(a, b)
    | HintedTest(a, b)
    | Cons(a, b)
    | ListConcat(a, b)
    | BinOp(_, a, b)
    | TupleExtension(a, b) => [a, b]
    | If(a, b, c) => [a, b, c]
    | ListLit(es)
    | Tuple(es) => es
    | DeferredAp(f, args) => [f, ...args]
    | Fun(p, body, _, _)
    | Forall(p, body)
    | FixF(p, body, _) => in_pat(p) @ [body]
    | Let(p, def, body) => in_pat(p) @ [def, body]
    | Match(scrut, rules) => [
        scrut,
        ...List.concat_map(
             ~f=((p, branch)) => in_pat(p) @ [branch],
             rules,
           ),
      ]
    /* Rare in a goal; their children's order is `map_term`'s. */
    | MultiHole(_)
    | DrvQuote(_)
    | Theorem(_)
    | Explore(_)
    | Module(_)
    | ModuleExp(_) => children(e)
    };
  stop(e)
    ? [e] : [e, ...List.concat_map(~f=in_source_order(~stop), kids)];
};

/* How many subterms equal to `e1` come before the node with `e1`'s id in
 * `e2`, not counting inside an earlier one. `None` if that id is not in
 * `e2`. */
let index = (e1: Exp.t, e2: Exp.t): option(int) => {
  let is_node = e => Id.equal(Exp.rep_id(e), Exp.rep_id(e1));
  let is_equal = e => Equality.ignoring_ascriptions.exp(e, e1);
  let rec count = (n, subterms) =>
    switch (subterms) {
    | [] => None
    | [e, ..._] when is_node(e) => Some(n)
    | [e, ...rest] => count(is_equal(e) ? n + 1 : n, rest)
    };
  count(0, in_source_order(~stop=e => !is_node(e) && is_equal(e), e2));
};

/* The (n+1)th subterm of `e` that `matches`. */
let nth_matching = (matches: Exp.t => bool, n: int, e: Exp.t): option(Exp.t) =>
  List.nth(in_source_order(~stop=matches, e) |> List.filter(~f=matches), n);

/* The (n+1)th occurrence of `e1` in `e2`. */
let nth = (e1: Exp.t, n: int, e2: Exp.t): option(Exp.t) =>
  nth_matching(exp => Equality.ignoring_ascriptions.exp(exp, e1), n, e2);

/* The (n+1)th subterm of `e2` that matches `pat`, an expression that may
 * contain `$e`/`$v`/`$x` metavariables (see MetaVar). A metavariable-free
 * pattern matches exactly the terms it is structurally equal to, so
 * indexing among matches generalizes indexing among occurrences. */
let nth_pattern =
    (
      ~statics: ProofStatics.t=ProofStatics.empty,
      ~env: Environment.t(Exp.t)=Environment.empty,
      pat: Exp.t,
      n: int,
      e2: Exp.t,
    )
    : option(Exp.t) =>
  nth_matching(MatchExp.matches_pattern(~statics, ~env, pat), n, e2);

/* The subterm a selector names. Pattern matching
 * (MatchExp) and the equality `nth` uses (Equality) are different
 * relations, so only a target that uses the pattern language goes
 * through the matcher; a ground target is compared with Equality. */
let nth_target =
    (
      ~statics: ProofStatics.t=ProofStatics.empty,
      ~env: Environment.t(Exp.t)=Environment.empty,
      selector: Exp.t,
      n: int,
      e2: Exp.t,
    )
    : option(Exp.t) =>
  MetaVar.has_meta(selector)
    ? nth_pattern(~statics, ~env, selector, n, e2) : nth(selector, n, e2);

/* `nth_target` modulo the definitions in `env`. The goal is searched as
 * written first. Only if it has too few occurrences there is it searched
 * again, unfolding a name where it hides structure the selector has
 * (`MatchExp`'s `~defs`).
 *
 * Equality compares up to parens/projectors, ascriptions,
 * alpha-renaming (expression and type), function names, filters and
 * hole provenance, but not up to elaboration-supplied type information.
 * Two same-named constructors at different types are different terms,
 * and a step must not retarget across them. So both sides must be
 * elaborated: an unelaborated `Constructor(c, None)` never equals its
 * elaborated `Constructor(c, Some(Some(ty)))`, and the mismatch reads as
 * "target not found". This is why the theorem context records
 * elaborated statements (`Statics`' Theorem arm):
 * `ProofCtx.of_theorem_ctx` splices a cited rule's right-hand side into
 * elaborated goals. */
let nth_env_target =
    (
      ~statics: ProofStatics.t,
      ~env: Environment.t(Exp.t),
      selector: Exp.t,
      n: int,
      e2: Exp.t,
    )
    : option(Exp.t) =>
  switch (nth_target(~statics, ~env, selector, n, e2)) {
  | Some(_) as found => found
  | None =>
    nth_matching(
      MatchExp.matches_pattern(~statics, ~env, ~defs=env, selector),
      n,
      e2,
    )
  };

/* `exp` with the node whose id is `id` replaced by `new_exp`, ids and
 * all, so `new_exp` can be found again in the result. The caller ensures
 * none of its ids occur elsewhere in `exp`. */
let replace_by_id = (id: Id.t, exp: Exp.t, new_exp: Exp.t) =>
  Exp.map_term(
    ~f_exp=
      (cont, exp) => Id.equal(Exp.rep_id(exp), id) ? new_exp : cont(exp),
    exp,
  );

/* `selector` with as many of its subterms replaced by `$e` as keep
 * `nth_env_target` resolving it to the node with id `node` in `goal`, at
 * an index no greater than `index`, and the index it resolves at. Only a
 * replacement that passes this check is kept, so a `selector` that misses
 * the node comes back unchanged. Subterms are tried outermost first, then
 * left to right, so a whole argument becomes one `$e` before its parts are
 * tried. */
let generalize =
    (
      ~statics: ProofStatics.t,
      ~env: Environment.t(Exp.t),
      ~index: int,
      selector: Exp.t,
      node: Id.t,
      goal: Exp.t,
    )
    : (Exp.t, int) => {
  let index_of = candidate =>
    List.init(index + 1, ~f=n => n)
    |> List.find(~f=n =>
         Option.equal(
           Id.equal,
           Option.map(
             ~f=Exp.rep_id,
             nth_env_target(~statics, ~env, candidate, n, goal),
           ),
           Some(node),
         )
       );
  List.fold_left(
    ~f=
      ((current, _) as best, sub) =>
        switch (Exp.find_by_id(Exp.rep_id(sub), current)) {
        /* Inside a subterm already replaced. */
        | None => best
        /* The `_` of `f(_, x)` is what makes it a partial application:
         * written as `$e(…)` it reads back as a call. */
        | Some({term: Deferral(_), _}) => best
        | Some(_) =>
          let candidate =
            replace_by_id(
              Exp.rep_id(sub),
              current,
              Exp.fresh(Var(MetaVar.any_name)),
            );
          switch (index_of(candidate)) {
          | Some(n) => (candidate, n)
          | None => best
          };
        },
    ~init=(selector, index),
    in_source_order(~stop=_ => false, selector),
  );
};

/* The node of `onto` at the position the node with id `id` has in
 * `from`, for two copies of one term with different ids. */
let rec at_same_position =
        (~from: Exp.t, ~onto: Exp.t, id: Id.t): option(Exp.t) =>
  if (Id.equal(Exp.rep_id(from), id)) {
    Some(onto);
  } else {
    let (from_kids, onto_kids) = (children(from), children(onto));
    List.length(from_kids) == List.length(onto_kids)
      ? List.zip_exn(from_kids, onto_kids)
        |> List.find_map(~f=((f, o)) =>
             at_same_position(~from=f, ~onto=o, id)
           )
      : None;
  };

/* What a binder of the goal binds its variables to. */
type binder_source =
  /* A `forall`: any value of the type. */
  | Quantified
  /* A `fun` or `fix`: whatever the function is applied to, which under
   * β may be an unfinished computation. A `fix`'s own name is a
   * function that may loop. */
  | Parameter
  /* A `let`'s definition, or a case's scrutinee, which the pattern
   * destructures. */
  | Destructures(Exp.t);

/* What a node's position in a goal tells a focus on it, read from the
 * root down.
 *
 * `Binder`: the node is inside a binder of the goal.
 *
 * `Side`: the node is in one operand of a connective, and the other
 * operand, `source`, is known while rewriting it, since the connective's
 * value doesn't depend on the node otherwise:
 *   - in `A && B`, `A` while rewriting `B` and `B` while rewriting `A`;
 *   - in `A || B`, `!A` while rewriting `B` and `!B` while rewriting `A`;
 *   - in `A ==> B`, `A` while rewriting `B` and `!B` while rewriting `A`;
 *   - in `if c then t else e`, `c` in `t` and `!c` in `e`.
 * `negated` says the fact is `!source`. `guarded` is false only for an
 * `if`'s condition, which both sides of a rewrite in a branch branch on
 * alike (see `check_focus`). */
type side = {
  source: Exp.t,
  negated: bool,
  guarded: bool,
};

type context =
  | Binder(Pat.t, binder_source)
  | Side(side);

/* The binders and connectives around the node with id `id` in `e`,
 * outermost first. Empty if `id` isn't in `e`. */
let context = (id: Id.t, e: Exp.t): list(context) => {
  let rec go = (outer, e: Exp.t) =>
    if (Id.equal(Exp.rep_id(e), id)) {
      Some(List.rev(outer));
    } else {
      let under = (p, source) => go([Binder(p, source), ...outer]);
      let beside = (~guarded=true, ~negated, source) =>
        go([
          Side({
            source,
            negated,
            guarded,
          }),
          ...outer,
        ]);
      let first_found = attempts => List.find_map(~f=f => f(), attempts);
      switch (Exp.term_of(e)) {
      | Fun(p, _, _, _)
      | FixF(p, _, _) => List.find_map(~f=under(p, Parameter), children(e))
      | Forall(p, _) => List.find_map(~f=under(p, Quantified), children(e))
      | Let(p, def, body) =>
        switch (go(outer, def)) {
        | Some(_) as found => found
        | None => under(p, Destructures(def), body)
        }
      | Match(scrut, rules) =>
        switch (go(outer, scrut)) {
        | Some(_) as found => found
        | None =>
          List.find_map(
            ~f=((p, branch)) => under(p, Destructures(scrut), branch),
            rules,
          )
        }
      | BinOp(Bool(And), a, b) =>
        first_found([
          () => beside(~negated=false, b, a),
          () => beside(~negated=false, a, b),
        ])
      | BinOp(Bool(Or), a, b) =>
        first_found([
          () => beside(~negated=true, b, a),
          () => beside(~negated=true, a, b),
        ])
      | BinOp(Bool(Implies), a, b) =>
        first_found([
          () => beside(~negated=true, b, a),
          () => beside(~negated=false, a, b),
        ])
      | If(c, t, f) =>
        first_found([
          () => go(outer, c),
          () => beside(~guarded=false, ~negated=false, c, t),
          () => beside(~guarded=false, ~negated=true, c, f),
        ])
      | _ => List.find_map(~f=go(outer), children(e))
      };
    };
  go([], e) |> Option.value(~default=[]);
};

/* The patterns binding variables around the node with id `id` in `e`,
 * outermost first, with what each binds to: the parameters of the
 * `fun`s, `fix`es and `forall`s it is inside, the patterns of the
 * `let`s whose body it is in, and of the case arms it is in. Empty if
 * `id` isn't in `e`. */
let binders = (id: Id.t, e: Exp.t): list((Pat.t, binder_source)) =>
  List.filter_map(
    ~f=
      fun
      | Binder(p, source) => Some((p, source))
      | Side(_) => None,
    context(id, e),
  );
