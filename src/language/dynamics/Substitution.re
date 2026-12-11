/*

    _____       __         __  _ __        __  _
   / ___/__  __/ /_  _____/ /_(_) /___  __/ /_(_)___  ____
   \__ \/ / / / __ \/ ___/ __/ / __/ / / / __/ / __ \/ __ \
  ___/ / /_/ / /_/ (__  ) /_/ / /_/ /_/ / /_/ / /_/ / / / /
 /____/\__,_/_.___/____/\__/_/\__/\__,_/\__/_/\____/_/ /_/


 This file defines capture-avoiding substitution of EXPRESSIONS into every sort.

 PRECONDITIONS:
  - The environment should list all free variables (each free variable in the env should just be v ↦ v)
     - This is most important for variables that are free in entries in the environment itself

 POSTCONDITIONS:
  - The resulting expression never contains closures (so this can be used to remove closures after evaluation)

 KNOWN LIMITATIONS:
  - Does not handle unbound variables correctly - these could get captured
 */

/* How far to inline function values. A closed term needs them
   everywhere; a term only shown (a result, a probe sample) inlines
   them once: inside an inlined function, every callee and anything
   else that is not first-order data stays a name. Inlining callees
   there copies each one into every call site at every level of calls,
   which for a stuck term over a module grows exponentially.
   Terms substituted with Shown or Named may mention names bound
   nowhere in the term, so they are never evaluated again. The result
   view does typecheck them: with function bodies shown, such a name is
   marked unbound. */
type fns =
  | Inline
  | Shown
  | Named;

/* Whether a value is first-order data, and so is inlined even inside an
   inlined function (see fns). Anything else, including stuck
   computations, which may hold functions, stays a name there. */
let rec first_order = (v: Exp.t): bool =>
  switch (v.term) {
  | Invalid(_)
  | EmptyHole
  | Deferral(_)
  | Undefined
  | Atom(_)
  | Constructor(_)
  | Label(_)
  | ExplicitNonlabel
  | LivelitName(_)
  | Var(_) => true
  | DynamicErrorHole(v, _)
  | TupLabel(_, v)
  | Parens(v)
  | Projector(_, v)
  | Asc(v, _) => first_order(v)
  | Ap(_, {term: Constructor(_), _}, v) => first_order(v)
  | Cons(v1, v2) => first_order(v1) && first_order(v2)
  | Tuple(vs)
  | ListLit(vs) => List.for_all(vs, ~f=first_order)
  | Fun(_)
  | FixF(_)
  | TypFun(_)
  | BuiltinFun(_)
  | Closure(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | ListConcat(_)
  | MultiHole(_)
  | DrvQuote(_)
  | Dot(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | TyAlias(_)
  | Use(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | UnOp(_)
  | BinOp(_)
  | Match(_)
  | TupleExtension(_)
  | Module(_)
  | ModuleExp(_) => false
  };

let rec in_exp = (~fns=Inline, env: Environment.t(Exp.t), exp: Exp.t) =>
  Exp.map_term(
    ~f_typ=_ => in_typ(~fns, env),
    ~f_exp=
      (cont, e) => {
        let (term, rewrap) = Exp.unwrap(e);
        switch (term) {
        // Variables: lookup if bound
        | Var(x) =>
          switch (Environment.lookup(env, x)) {
          | Some({term: Var(y), _}) when String.equal(y, x) => e
          | Some(v) =>
            let inline = fns =>
              v |> Exp.replace_all_ids |> in_exp(~fns, Environment.empty);
            switch (fns) {
            | Inline => inline(Inline)
            | Shown => inline(first_order(v) ? Shown : Named)
            | Named => first_order(v) ? inline(Named) : e
            };
          | None => e
          }

        // Forms with environments: look up in new environment
        | Closure(env, e) => in_exp(~fns, env, e)
        | Fun(p, e, t, n) =>
          let t' = Option.map(~f=in_typ(~fns, env), t);
          let (env', p') = in_pat(~fns, env, env, p);
          Fun(p', in_exp(~fns, env', e), t', n) |> rewrap;
        | FixF(p, e, Some(env)) =>
          let (env', p') = in_pat(~fns, env, env, p);
          FixF(p', in_exp(~fns, env', e), None) |> rewrap;

        // Cases with binders: remove binder from env
        /* The binder scopes over the body only, so the definition is
           substituted in the OUTER env. In env', a binder that in_pat
           renamed away from capture (x to x') maps x to x' there too, so
           `let x = f(x) in ...` became `let x' = f(x') in ...`: the
           definition's x, which means the outer one, went unbound. A
           recursive let is no exception: its definition is elaborated to a
           FixF, which binds the name itself. */
        | Let(p, e1, e2) =>
          let (env', p') = in_pat(~fns, env, env, p);
          Let(p', in_exp(~fns, env, e1), in_exp(~fns, env', e2)) |> rewrap;
        | Match(e, cases) =>
          Match(
            in_exp(~fns, env, e),
            cases
            |> List.map(~f=((p, e)) => {
                 let (env', p') = in_pat(~fns, env, env, p);
                 (p', in_exp(~fns, env', e));
               }),
          )
          |> rewrap
        | FixF(p, e, None) =>
          let (env', p') = in_pat(~fns, env, env, p);
          FixF(p', in_exp(~fns, env', e), None) |> rewrap;
        | Theorem(p, e1, e2) =>
          let (env', p') = in_pat(~fns, env, env, p);
          Theorem(p', in_exp(~fns, env, e1), in_exp(~fns, env', e2))
          |> rewrap;
        | Forall(pat, e) =>
          let (env', pat') = in_pat(~fns, env, env, pat);
          Forall(pat', in_exp(~fns, env', e)) |> rewrap;

        // Other cases: recurse
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | DynamicErrorHole(_)
        | Deferral(_)
        | Atom(_)
        | DrvQuote(_)
        | ListLit(_)
        | Constructor(_)
        | TypFun(_)
        | Tuple(_)
        | TupLabel(_)
        | TupleExtension(_)
        | Label(_)
        | ExplicitNonlabel
        | Dot(_)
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
        | Parens(_)
        | Projector(_)
        | Cons(_)
        | ListConcat(_)
        | UnOp(_)
        | BinOp(_)
        | BuiltinFun(_)
        | Asc(_)
        | LivelitName(_)
        | ProofObject(_)
        | Undefined
        | Module(_)
        | ModuleExp(_) => cont(e)
        };
      },
    exp,
  )

// Updates a pattern to avoid variable capture
and in_pat =
    (
      ~fns=Inline,
      env_outer: Environment.t(Exp.t), // The environment outside the binding form, used in ProofOfs
      env_acc: Environment.t(Exp.t), // The environment being built up to avoid capture
      p: Pat.t,
    )
    : (Environment.t(Exp.t), Pat.t) => {
  switch (p |> Pat.term_of) {
  // Variables: special case
  | Var(x) =>
    let x' = Environment.free_name(x, env_acc);
    if (String.equal(x, x')) {
      (env_acc |> Environment.extend(_, (x', Exp.fresh(Var(x')))), p);
    } else {
      (
        env_acc
        |> Environment.extend(_, (x, Exp.fresh(Var(x'))))
        |> Environment.extend(_, (x', Exp.fresh(Var(x')))),
        Var(x') |> Pat.fresh,
      );
    };

  // Atomic forms
  | Atom(_) => (env_acc, p)
  | Wild => (env_acc, p)
  | Invalid(_) => (env_acc, p)
  | EmptyHole => (env_acc, p)
  | MultiHole(_) => (env_acc, p)
  | Constructor(_, _) => (env_acc, p)
  | ExplicitNonlabel => (env_acc, p)
  | Label(_) => (env_acc, p)

  // Containers: recurse one at a time
  | Parens(p1) =>
    let (env', p1') = in_pat(~fns, env_outer, env_acc, p1);
    (env', Parens(p1') |> Pat.fresh);
  | Projector(data, p1) =>
    let (env', p1') = in_pat(~fns, env_outer, env_acc, p1);
    (env', Projector(data, p1') |> Pat.fresh);
  | Tuple(l) =>
    let (env', l') =
      List.fold_left(
        ~f=
          ((env_acc, l_acc), p) => {
            let (env_new, p_new) = in_pat(~fns, env_outer, env_acc, p);
            (env_new, l_acc @ [p_new]);
          },
        ~init=(env_acc, []),
        l,
      );
    (env', Tuple(l') |> Pat.fresh);
  | ListLit(l) =>
    let (env', l') =
      List.fold_left(
        ~f=
          ((env_acc, l_acc), p) => {
            let (env_new, p_new) = in_pat(~fns, env_outer, env_acc, p);
            (env_new, l_acc @ [p_new]);
          },
        ~init=(env_acc, []),
        l,
      );
    (env', ListLit(l') |> Pat.fresh);
  | Cons(p1, p2) =>
    let (env', p1') = in_pat(~fns, env_outer, env_acc, p1);
    let (env'', p2') = in_pat(~fns, env_outer, env', p2);
    (env'', Cons(p1', p2') |> Pat.fresh);
  | Ap(p1, p2) =>
    let (env', p1') = in_pat(~fns, env_outer, env_acc, p1);
    let (env'', p2') = in_pat(~fns, env_outer, env', p2);
    (env'', Ap(p1', p2') |> Pat.fresh);
  | TupLabel(p1, p2) =>
    let (env', p1') = in_pat(~fns, env_outer, env_acc, p1);
    let (env'', p2') = in_pat(~fns, env_outer, env', p2);
    (env'', TupLabel(p1', p2') |> Pat.fresh);
  | Asc(p1, t) =>
    let t' = in_typ(~fns, env_outer, t);
    let (env', p1') = in_pat(~fns, env_outer, env_acc, p1);
    (env', Asc(p1', t') |> Pat.fresh);
  };
}

and in_typ = (~fns=Inline, env: Environment.t(Exp.t), typ: Typ.t) =>
  Typ.map_term(
    ~f_exp=_ => in_exp(~fns, env),
    ~f_pat=
      (_, _) =>
        failwith("patterns should be handled separately in substitution"),
    ~f_typ=
      (cont, t) => {
        let (term, _rewrap) = Typ.unwrap(t);
        switch (term) {
        // Cases without patterns: recurse
        | Unknown(_)
        | Atom(_)
        | Var(_)
        | List(_)
        | Arrow(_, _)
        | Sum(_)
        | Prod(_)
        | ExplicitNonlabel
        | Label(_)
        | TupLabel(_, _)
        | Parens(_)
        | Projector(_)
        | Rec(_, _)
        | Poly(_, _)
        | ProdProjection(_, _)
        | ProdExtension(_, _)
        | ProofOf(_)
        | Sig(_)
        | DrvQuoteTy(_) => cont(t)
        };
      },
    typ,
  );
