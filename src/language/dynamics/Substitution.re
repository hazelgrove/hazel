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
   them once: inside an inlined function, the functions it calls (and
   records of functions) stay names. Inlining them there copies each
   callee into every call site at every level of calls, which for a
   stuck term over a module grows exponentially. A module shown stays
   its name (`List.map`, not the library's whole List). */
type fns =
  | Inline
  | Shown
  | Named;

let rec names_fn = (v: Exp.t): bool =>
  switch (v.term) {
  | Fun(_)
  | FixF(_)
  | BuiltinFun(_) => true
  | Closure(_, v)
  | TupLabel(_, v)
  | Parens(v) => names_fn(v)
  | Tuple(vs) => List.exists(~f=names_fn, vs)
  | _ => false
  };

/* `M.x` (or `M.N.x`), M a library module [env] binds: x's value. A closed
   term then carries the member it uses, not M's every member */
let rec library_member =
        (env: Environment.t(Exp.t), e: Exp.t): option(Exp.t) =>
  switch (e.term) {
  | Var(x) =>
    Option.filter(Environment.lookup(env, x), ~f=v =>
      Option.is_some(Builtins.library_module_name(v))
    )
  | Dot(m, {term: Label(name), _}) =>
    Option.bind(library_member(env, m), ~f=(v: Exp.t) =>
      switch (v.term) {
      | Module(items)
      | Closure(_, {term: Module(items), _}) => Mod.member(items, name)
      | _ => None
      }
    )
  | _ => None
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
          | Some({term: Module(_), _}) when Poly.(fns != Inline) => e
          | Some(v) when Poly.(fns == Named) && names_fn(v) => e
          | Some(v) =>
            v
            |> Exp.replace_all_ids
            |> in_exp(
                 ~fns=Poly.(fns != Inline) && names_fn(v) ? Named : fns,
                 Environment.empty,
               )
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
        /* a library module shown is its name, not its every member */
        | Module(_)
            when
              Poly.(fns != Inline)
              && Option.is_some(Builtins.library_module_name(e)) =>
          Var(Option.value_exn(Builtins.library_module_name(e))) |> rewrap
        | Module(items) => Module(in_mod_items(~fns, env, items)) |> rewrap
        | Dot(_) when Poly.(fns == Inline) =>
          switch (library_member(env, e)) {
          | Some(v) =>
            v |> Exp.replace_all_ids |> in_exp(~fns, Environment.empty)
          | None => cont(e)
          }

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
        | ModuleExp(_) => cont(e)
        };
      },
    exp,
  )

/* A pending item shadows the substitution for the items after it; it is not
   renamed, since its name is a member label. An evaluated ModVal does not
   shadow: its binding step already substituted into the items that follow. */
and in_mod_items =
    (~fns=Inline, env: Environment.t(Exp.t), items: list(Mod.t))
    : list(Mod.t) => {
  let shadow = (env, x) =>
    Environment.extend(env, (x, Exp.fresh(Var(x))));
  let (_, rev_items) =
    List.fold(
      items,
      ~init=(env, []),
      ~f=((env, acc), item: Mod.t) => {
        let (env', item') =
          switch (item.term) {
          | ModLet(p, e) => (
              List.fold(Pat.bound_vars(p), ~init=env, ~f=shadow),
              {
                ...item,
                term: (ModLet(p, in_exp(~fns, env, e)): Mod.term),
              },
            )
          | ModuleMod(mp, e) => (
              List.fold(Mod.bound_names(item), ~init=env, ~f=shadow),
              {
                ...item,
                term: (ModuleMod(mp, in_exp(~fns, env, e)): Mod.term),
              },
            )
          | ModVal(x, e) => (
              env,
              {
                ...item,
                term: (ModVal(x, in_exp(~fns, env, e)): Mod.term),
              },
            )
          | ModExp(e) => (
              env,
              {
                ...item,
                term: (ModExp(in_exp(~fns, env, e)): Mod.term),
              },
            )
          | ModType(_, _)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => (env, item)
          };
        (env', [item', ...acc]);
      },
    );
  List.rev(rev_items);
}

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
  | Dot(_) => (env_acc, p)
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
        let (term, rewrap) = Typ.unwrap(t);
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
        | DrvQuoteTy(_) => cont(t)
        // The item types only: the generic traversal would also visit the
        // item patterns
        | Sig(Open(items)) =>
          Sig(Open(List.map(~f=Sig.map_typ(in_typ(~fns, env)), items)))
          |> rewrap
        | Sig(Closed(items)) =>
          Sig(
            Closed(ClosedSig.map(Sig.map_typ(in_typ(~fns, env)), items)),
          )
          |> rewrap
        };
      },
    typ,
  );
