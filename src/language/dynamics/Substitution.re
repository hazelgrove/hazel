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

/* A module item's binder is also its exported label, so in_mod_items
   preserves it. An enclosing binder must not be renamed to that label. */
let module_binders = (body: Exp.t) => {
  let names = ref(String.Set.empty);
  let _ =
    Exp.map_term(
      ~f_mod=
        (continue, item) => {
          names := List.fold(Mod.bound_names(item), ~init=names^, ~f=Set.add);
          continue(item);
        },
      body,
    );
  names^;
};

let rec in_exp = (env: Environment.t(Exp.t), exp: Exp.t) => {
  let enter_scope = (env, p, body) => {
    /* Only scan the body if a variable actually needs renaming. */
    let names = lazy(module_binders(body));
    in_pat(~names, env, env, p);
  };
  Exp.map_term(
    ~f_typ=_ => in_typ(env),
    ~f_exp=
      (cont, e) => {
        let (term, rewrap) = Exp.unwrap(e);
        switch (term) {
        // Variables: lookup if bound
        | Var(x) =>
          switch (Environment.lookup(env, x)) {
          | Some({term: Var(y), _}) when String.equal(y, x) => e
          /* Each copy gets its own ids, given after its closures are
             expanded: re-iding first would miss what they hold (#2493/F31) */
          | Some(e) => e |> in_exp(Environment.empty) |> Exp.replace_all_ids
          | None => e
          }

        // Forms with environments: look up in new environment
        /* A closure can be expanded at several places, as a value used twice
           is; each expansion gets its own ids, as a substituted variable's
           copy does, so binders stay distinct (#2493/F32) */
        | Closure(env, e) => in_exp(env, e) |> Exp.replace_all_ids
        | Fun(p, e, t, n) =>
          let t' = Option.map(~f=in_typ(env), t);
          let (env', p') = enter_scope(env, p, e);
          Fun(p', in_exp(env', e), t', n) |> rewrap;
        | FixF(p, e, Some(env)) =>
          let (env', p') = enter_scope(env, p, e);
          FixF(p', in_exp(env', e), None) |> rewrap;

        // Cases with binders: remove binder from env
        /* The binder scopes over the body only, so the definition is
           substituted in the OUTER env. In env', a binder that in_pat
           renamed away from capture (x to x') maps x to x' there too, so
           `let x = f(x) in ...` became `let x' = f(x') in ...`: the
           definition's x, which means the outer one, went unbound. A
           recursive let is no exception: its definition is elaborated to a
           FixF, which binds the name itself. */
        | Let(p, e1, e2) =>
          let (env', p') = enter_scope(env, p, e2);
          Let(p', in_exp(env, e1), in_exp(env', e2)) |> rewrap;
        | Match(e, cases) =>
          Match(
            in_exp(env, e),
            cases
            |> List.map(~f=((p, e)) => {
                 let (env', p') = enter_scope(env, p, e);
                 (p', in_exp(env', e));
               }),
          )
          |> rewrap
        | FixF(p, e, None) =>
          let (env', p') = enter_scope(env, p, e);
          FixF(p', in_exp(env', e), None) |> rewrap;
        | Theorem(p, e1, e2) =>
          let (env', p') = enter_scope(env, p, e2);
          Theorem(p', in_exp(env, e1), in_exp(env', e2)) |> rewrap;
        | Forall(pat, e) =>
          let (env', pat') = enter_scope(env, pat, e);
          Forall(pat', in_exp(env', e)) |> rewrap;
        | Module(items) => Module(in_mod_items(env, items)) |> rewrap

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
  );
}

/* A pending item shadows the substitution for the items after it; it is not
   renamed, since its name is a member label. An evaluated ModVal does not
   shadow: its binding step already substituted into the items that follow. */
and in_mod_items =
    (env: Environment.t(Exp.t), items: list(Mod.t)): list(Mod.t) => {
  let shadow = (env, x) =>
    Environment.extend(env, (x, Exp.fresh(Var(x))));
  let (_, rev_items) =
    List.fold_left(
      ~f=
        ((env, acc), item: Mod.t) => {
          let (env', item') =
            switch (item.term) {
            | ModLet(p, e) => (
                List.fold_left(~f=shadow, ~init=env, Pat.bound_vars(p)),
                {
                  ...item,
                  term: (ModLet(p, in_exp(env, e)): Mod.term),
                },
              )
            | ModuleMod(mp, e) => (
                List.fold_left(~f=shadow, ~init=env, Mod.bound_names(item)),
                {
                  ...item,
                  term: (ModuleMod(mp, in_exp(env, e)): Mod.term),
                },
              )
            | ModVal(x, e) => (
                env,
                {
                  ...item,
                  term: (ModVal(x, in_exp(env, e)): Mod.term),
                },
              )
            | ModExp(e) => (
                env,
                {
                  ...item,
                  term: (ModExp(in_exp(env, e)): Mod.term),
                },
              )
            | ModType(_, _)
            | Invalid(_)
            | EmptyHole
            | MultiHole(_) => (env, item)
            };
          (env', [item', ...acc]);
        },
      ~init=(env, []),
      items,
    );
  List.rev(rev_items);
}

// Updates a pattern to avoid variable capture
and in_pat =
    (
      ~names,
      env_outer: Environment.t(Exp.t), // The environment outside the binding form, used in ProofOfs
      env_acc: Environment.t(Exp.t), // The environment being built up to avoid capture
      p: Pat.t,
    )
    : (Environment.t(Exp.t), Pat.t) => {
  let in_pat = in_pat(~names);
  switch (p |> Pat.term_of) {
  // Variables: special case
  | Var(x) =>
    let rec fresh = base => {
      let name = Environment.free_name(base, env_acc);
      if (String.equal(name, x) || !Set.mem(Lazy.force(names), name)) {
        name;
      } else {
        fresh(Var.next_name(name));
      };
    };
    let x' = fresh(x);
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
    let (env', p1') = in_pat(env_outer, env_acc, p1);
    (env', Parens(p1') |> Pat.fresh);
  | Projector(data, p1) =>
    let (env', p1') = in_pat(env_outer, env_acc, p1);
    (env', Projector(data, p1') |> Pat.fresh);
  | Tuple(l) =>
    let (env', l') =
      List.fold_left(
        ~f=
          ((env_acc, l_acc), p) => {
            let (env_new, p_new) = in_pat(env_outer, env_acc, p);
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
            let (env_new, p_new) = in_pat(env_outer, env_acc, p);
            (env_new, l_acc @ [p_new]);
          },
        ~init=(env_acc, []),
        l,
      );
    (env', ListLit(l') |> Pat.fresh);
  | Cons(p1, p2) =>
    let (env', p1') = in_pat(env_outer, env_acc, p1);
    let (env'', p2') = in_pat(env_outer, env', p2);
    (env'', Cons(p1', p2') |> Pat.fresh);
  | Ap(p1, p2) =>
    let (env', p1') = in_pat(env_outer, env_acc, p1);
    let (env'', p2') = in_pat(env_outer, env', p2);
    (env'', Ap(p1', p2') |> Pat.fresh);
  | TupLabel(p1, p2) =>
    let (env', p1') = in_pat(env_outer, env_acc, p1);
    let (env'', p2') = in_pat(env_outer, env', p2);
    (env'', TupLabel(p1', p2') |> Pat.fresh);
  | Asc(p1, t) =>
    let t' = in_typ(env_outer, t);
    let (env', p1') = in_pat(env_outer, env_acc, p1);
    (env', Asc(p1', t') |> Pat.fresh);
  };
}

and in_typ = (env: Environment.t(Exp.t), typ: Typ.t) =>
  Typ.map_term(
    ~f_exp=_ => in_exp(env),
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
          Sig(Open(List.map(~f=Sig.map_typ(in_typ(env)), items)))
          |> rewrap
        | Sig(Closed(items)) =>
          Sig(Closed(ClosedSig.map(Sig.map_typ(in_typ(env)), items)))
          |> rewrap
        };
      },
    typ,
  );
