/*

    _____       __         __  _ __        __  _
   / ___/__  __/ /_  _____/ /_(_) /___  __/ /_(_)___  ____
   \__ \/ / / / __ \/ ___/ __/ / __/ / / / __/ / __ \/ __ \
  ___/ / /_/ / /_/ (__  ) /_/ / /_/ /_/ / /_/ / /_/ / / / /
 /____/\__,_/_.___/____/\__/_/\__/\__,_/\__/_/\____/_/ /_/


 This file defines capture-avoiding substitution of expressions into every sort.
 It follows the rules at the top of FreeVars.re.

 POSTCONDITIONS:
  - The resulting expression never contains closures (so this can be used to remove closures after evaluation)
 */

/* The names free in the values `env` puts in for `names` (except those in
   `skip`), added to `init`: full free names for variable occurrences, and
   renamed variable names for type module-path roots. */
let brought_in =
    (~memo, ~skip=[], env, names: FreeVars.t, init: FreeVars.Names.t) => {
  let not_skipped = y => !List.mem(skip, y, ~equal=String.equal);
  let init =
    FreeVars.Names.fold(
      (y, acc) => {
        let z = FreeVars.root(env, y);
        not_skipped(y) && !String.equal(y, z)
          ? FreeVars.Names.add(z, acc) : acc;
      },
      names.roots,
      init,
    );
  FreeVars.Names.fold(
    (y, acc) =>
      switch (FreeVars.replacement(env, y)) {
      | Some(value) when not_skipped(y) =>
        FreeVars.Names.union(FreeVars.all(FreeVars.exp(~memo, value)), acc)
      | Some(_)
      | None => acc
      },
    names.vars,
    init,
  );
};

/* Whether `exp` contains any closure or fixpoint carrying an environment. */
let has_closure = exp =>
  Option.is_some(
    Exp.find_subterm(
      ~f=
        e =>
          switch (e.term) {
          | Closure(_)
          | FixF(_, _, Some(_)) => true
          /* No other form carries an environment. */
          | _ => false
          },
      exp,
    ),
  );

/* The derivation terms that `drv` quotes by name, put in place of the names,
 * for the evaluator (in Transition) and the stepper alike. A name that the
 * environment does not have stays: for the stepper it can still be bound
 * further out. One that stands for a variable that can be quoted (`$y`) takes
 * the name of that: a renamed binder, or a variable without a definition, which
 * then is what is not found. One that stands for any other variable is not
 * found: that has no definition, and its name would look like a variable of the
 * derivation, or keep the quoted one, which the stepper may have renamed. */
let in_drv_with =
    (~normalize: Exp.t => Exp.t, env: Environment.t(Exp.t), drv: Drv.Any.t)
    : Drv.Any.t => {
  let rec unquoted = (d: Exp.t): DrvTermBase.unquoted =>
    switch (d.term) {
    | DrvQuote(drv, _) => Term(drv)
    | Var(y) =>
      String.is_prefix(y, ~prefix="$") ? Name(y) : NoTerm(AbbrNotFound)
    /* Such a variable keeps the annotation of the name. A derivation term does
       so only where it is not of that type. */
    | Asc(d, _) =>
      switch (unquoted(d)) {
      | Term(_) => NoTerm(AbbrNotDrvTerm)
      | (Name(_) | NoTerm(_)) as variable => variable
      }
    /* Only what is final comes here, as the stepper does not offer to bind a
       quoted name before that (EvaluatorStep.binds_quoted). So any other form
       is no derivation term and does not become one. `normalize` leaves no
       closure. */
    | _ => NoTerm(AbbrNotDrvTerm)
    };
  /* The evaluator wraps undefined variables in a closure, and a closure may
     also bind names quoted inside another derivation quotation. So expand
     closures first. */
  Drv.Any.map_quoted(
    x =>
      Environment.lookup(env, x)
      |> Option.value_map(~default=DrvTermBase.Name(x), ~f=value =>
           unquoted(normalize(value))
         ),
    drv,
  );
};

/* A closure sees only its own environment. Its free names may still
   need aliases when it opens below fixed signature labels. */
type scope = {
  danger: FreeVars.Names.t,
  aliases: Environment.t(Exp.t),
};

let unsealed = (scope, names) =>
  switch (scope.aliases) {
  | Empty => names
  | E(_)
  | Fact(_) => FreeVars.Names.map(FreeVars.root(scope.aliases), names)
  };

/* The names that come under a binder as plain syntax when `env` goes into a
   part of the term with free names `names`: those of the values it inserts,
   and those sealed in the part's closures. */
let entering = (~memo, ~scope, ~skip=[], env, names: FreeVars.t) =>
  brought_in(~memo, ~skip, env, names, unsealed(scope, names.sealed));

/* A definition before and after substitution, where it reads back as
   recursive, so that its binder scopes over it too. A module definition
   does as a `let` does (Statics). Printing can hide casts around the
   functions. */
type recursive_def =
  | AlreadyRecursive(Exp.t, Exp.t)
  | NewlyRecursive(Exp.t);

let recursive_def = (p: Pat.t, def: Exp.t, def': Exp.t) => {
  let recursive = e =>
    Option.is_some(Exp.functions_bound(p, Exp.strip_value_wrappers(e)));
  if (!recursive(def')) {
    None;
  } else if (recursive(def)) {
    Some(AlreadyRecursive(def, def'));
  } else {
    Some(NewlyRecursive(def'));
  };
};

/* Choose fresh names for the binders in `bound` that would capture a name
   entering `beneath`, or entering a definition that they scope over once it
   is read back. Run `f` with that renamer, and return its result with
   `danger` widened by every new name chosen. */
let with_renamer =
    (
      memo: FreeVars.memo,
      ~scope: scope,
      ~recursive: option(recursive_def)=?,
      env: Environment.t(Exp.t),
      bound: list(Var.t),
      beneath: FreeVars.t,
      f: (Var.t => Var.t) => 'a,
    )
    : ('a, scope) => {
  /* Even a closed replacement can complete a tuple of functions. Names
     already free in its other entries then come under the binder too. */
  let newly_scoped =
    switch (recursive) {
    | Some(NewlyRecursive(def')) => FreeVars.all(FreeVars.exp(~memo, def'))
    | Some(AlreadyRecursive(_))
    | None => FreeVars.Names.empty
    };
  let at_risk = x =>
    FreeVars.Names.mem(x, scope.danger)
    || FreeVars.Names.mem(x, newly_scoped);
  if (!List.exists(~f=at_risk, bound)) {
    (f(x => x), scope);
  } else {
    let in_scope = entering(~memo, ~scope, ~skip=bound, env, beneath);
    let (captured, others) =
      switch (recursive) {
      | None => (in_scope, FreeVars.Names.empty)
      | Some(NewlyRecursive(_)) => (
          FreeVars.Names.union(in_scope, newly_scoped),
          FreeVars.Names.empty,
        )
      | Some(AlreadyRecursive(def, def')) => (
          FreeVars.Names.union(
            in_scope,
            entering(~memo, ~scope, env, FreeVars.exp(~memo, def)),
          ),
          FreeVars.all(FreeVars.exp(~memo, def')),
        )
      };
    let taken =
      ref(
        List.fold(
          [
            captured,
            others,
            FreeVars.Names.of_list(bound @ FreeVars.members(beneath)),
          ],
          ~init=FreeVars.all(beneath),
          ~f=FreeVars.Names.union,
        ),
      );
    let widened = ref(scope.danger);
    let rename = x =>
      if (FreeVars.Names.mem(x, captured)) {
        let rec fresh = name =>
          FreeVars.Names.mem(name, taken^)
            ? fresh(Var.next_name(name)) : name;
        let x' = fresh(x);
        taken := FreeVars.Names.add(x', taken^);
        widened := FreeVars.Names.add(x', widened^);
        x';
      } else {
        x;
      };
    let result = f(rename);
    (
      result,
      {
        ...scope,
        danger: widened^,
      },
    );
  };
};

/* `scope` holds every name a binder in `exp` could capture: the names sealed
   in it, those free in the values `env` inserts, and those renamed binders
   take. A binder whose names are all outside it is left alone without
   looking beneath it. */
let rec go =
        (
          memo: FreeVars.memo,
          normalized: FreeVars.Memo.t(Exp.t),
          ~scope: scope,
          env: Environment.t(Exp.t),
          exp: Exp.t,
        ) => {
  let enter = ((env, scope), e: Exp.t) => {
    let (term, rewrap) = Exp.unwrap(e);
    switch (term) {
    /* The binder scopes over the body only, so the definition is
       substituted in the outer environment. A recursive let is no
       exception: its definition is elaborated to a FixF, which binds the
       name itself. */
    | Let(p, e1, e2) =>
      let (p, e1) = SugaredLet.desugar(p, e1);
      let e1' = go(memo, normalized, ~scope, env, e1);
      let (env', p', scope') =
        bind_pat(
          memo,
          normalized,
          ~scope,
          ~recursive=?recursive_def(p, e1, e1'),
          env,
          p,
          FreeVars.exp(~memo, e2),
        );
      Some(((env', scope'), (body => rewrap(Let(p', e1', body)))));
    /* A module's name scopes as a `let`'s does. */
    | ModuleExp(mp, def, body) =>
      let (mp, def) = SugaredLet.desugar_module(mp, def);
      let def' = go(memo, normalized, ~scope, env, def);
      let ((env', mp'), scope') =
        with_renamer(
          memo,
          ~scope,
          ~recursive=?recursive_def(MPat.to_pat(mp), def, def'),
          env,
          Pat.bound_vars(MPat.to_pat(mp)),
          FreeVars.exp(~memo, body),
          rename =>
          in_mpat(memo, normalized, ~scope, ~rename, env, mp)
        );
      Some(((env', scope'), (body => rewrap(ModuleExp(mp', def', body)))));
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
    | Module(_) => None
    };
  };

  let ordinary = ((env, scope), cont, e) => {
    let (term, rewrap) = Exp.unwrap(e);
    switch (term) {
    | Var(x) =>
      switch (FreeVars.replacement(env, x)) {
      | Some(value) =>
        /* Normalising each value once and caching it avoids exponential
           blowup on chains of closures. */
        let ready = normalize_value(memo, normalized, value);
        Exp.replace_all_ids(ready);
      | None => e
      }

    | DrvQuote(drv, sort) =>
      DrvQuote(
        in_drv_with(~normalize=normalize_value(memo, normalized), env, drv),
        sort,
      )
      |> rewrap

    /* A closure is a scope barrier: only its own environment applies.
       Each expansion gets its own ids so binders stay distinct
       (#2493/F32). */
    | Closure(env, e) =>
      expand(memo, normalized, scope, env, e) |> Exp.replace_all_ids
    | FixF(p, e, Some(env)) =>
      expand(memo, normalized, scope, env, FixF(p, e, None) |> rewrap)
    | FixF(p, e, None) =>
      let (env', p', scope') =
        bind_pat(memo, normalized, ~scope, env, p, FreeVars.exp(~memo, e));
      FixF(p', go(memo, normalized, ~scope=scope', env', e), None) |> rewrap;

    | Fun(p, e, t, n) =>
      let t' = Option.map(~f=in_typ(memo, normalized, ~scope, env), t);
      let (env', p', scope') =
        bind_pat(memo, normalized, ~scope, env, p, FreeVars.exp(~memo, e));
      Fun(p', go(memo, normalized, ~scope=scope', env', e), t', n) |> rewrap;
    | Let(_)
    | ModuleExp(_) => assert(false)
    | Match(e, cases) =>
      let (e, cases) = in_cases(memo, normalized, ~scope, env, e, cases);
      Match(e, cases) |> rewrap;
    | Forall(p, e) =>
      let (env', p', scope') =
        bind_pat(memo, normalized, ~scope, env, p, FreeVars.exp(~memo, e));
      Forall(p', go(memo, normalized, ~scope=scope', env', e)) |> rewrap;
    | Module(items) =>
      Module(go_mod_items(memo, normalized, ~scope, env, items)) |> rewrap

    // Other cases: recurse
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Atom(_)
    | ListLit(_)
    | Constructor(_)
    | TypFun(_)
    | Tuple(_)
    | TupleExtension(_)
    | LabelLit(_)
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
    /* The theorem name belongs to the fact namespace. */
    | Theorem(_)
    | Undefined => cont(e)
    };
  };
  let f_typ = ((env, scope), _) => in_typ(memo, normalized, ~scope, env);
  let f_rul = ((env, scope), _) => in_rul(memo, normalized, ~scope, env);
  let state = (env, scope);
  Exp.map_term(
    ~f_typ=f_typ(state),
    ~f_rul=f_rul(state),
    ~f_exp=Exp.program(~enter, ~f_exp=ordinary, ~f_typ, ~f_rul, state),
    exp,
  );
}

and in_cases = (memo, normalized, ~scope, env, scrut, cases) => {
  let branch = ((p, body)) => {
    let (env', p', scope') =
      bind_pat(memo, normalized, ~scope, env, p, FreeVars.exp(~memo, body));
    (p', go(memo, normalized, ~scope=scope', env', body));
  };
  (go(memo, normalized, ~scope, env, scrut), List.map(cases, ~f=branch));
}

and in_rul =
    (
      memo: FreeVars.memo,
      normalized: FreeVars.Memo.t(Exp.t),
      ~scope: scope,
      env: Environment.t(Exp.t),
      r: Rul.t,
    )
    : Rul.t =>
  TermBase.Rul.map_term(
    ~f_rul=
      (cont, r) =>
        switch (r.term) {
        | Rules(scrut, cases) =>
          let (scrut, cases) =
            in_cases(memo, normalized, ~scope, env, scrut, cases);
          {
            ...r,
            term: Rules(scrut, cases),
          };
        | Invalid(_) => r
        | MultiHole(_) => cont(r)
        },
    ~f_exp=(_cont, e) => go(memo, normalized, ~scope, env, e),
    ~f_typ=(_cont, t) => in_typ(memo, normalized, ~scope, env, t),
    r,
  )

/* A pending item binds over the items after it, so it is renamed only if it
   would capture, and the member keeps its label. An evaluated ModVal binds
   nothing: its binding step already substituted into the items that follow. */
and go_mod_items =
    (
      memo: FreeVars.memo,
      normalized: FreeVars.Memo.t(Exp.t),
      ~scope: scope,
      env: Environment.t(Exp.t),
      items: list(Mod.t),
    )
    : list(Mod.t) => {
  let (_, suffixes) = FreeVars.mod_items_suffixes(~memo, items);
  let binding =
      (
        env,
        scope,
        item: Mod.t,
        p: Pat.t,
        e: Exp.t,
        after: FreeVars.t,
        unrenamed: (Pat.t, Exp.t) => Mod.term,
      ) => {
    let e' = go(memo, normalized, ~scope, env, e);
    let (env', p', scope') =
      bind_pat(
        memo,
        normalized,
        ~scope,
        ~recursive=?recursive_def(p, e, e'),
        env,
        p,
        after,
      );
    let renamed =
      List.map2_exn(Pat.bound_vars(p), Pat.bound_vars(p'), ~f=(x, x') =>
        (x', Mod.label(item, x))
      )
      |> List.filter(~f=((x', label)) => !String.equal(x', label));
    let term: Mod.term =
      switch (renamed) {
      | [] => unrenamed(p', e')
      | [_, ..._] => ModRenamed(renamed, p', e')
      };
    (
      env',
      scope',
      {
        ...item,
        term,
      },
    );
  };
  let (_, items) =
    List.fold_map(
      List.zip_exn(items, suffixes),
      ~init=(env, scope),
      ~f=((env, scope), (item, after)) => {
        let (env', scope', item') =
          switch (SugaredLet.desugar_item(item).term) {
          | ModLet(p, e)
          | ModRenamed(_, p, e) =>
            binding(env, scope, item, p, e, after, (p, e) => ModLet(p, e))
          | ModuleMod(mp, e) =>
            let (_, mp') =
              in_mpat(memo, normalized, ~scope, ~rename=x => x, env, mp);
            binding(env, scope, item, MPat.to_pat(mp), e, after, (_, e) =>
              ModuleMod(mp', e)
            );
          | ModVal(x, e) => (
              env,
              scope,
              {
                ...item,
                term: (
                  ModVal(x, go(memo, normalized, ~scope, env, e)): Mod.term
                ),
              },
            )
          | ModExp(e) => (
              env,
              scope,
              {
                ...item,
                term: (
                  ModExp(go(memo, normalized, ~scope, env, e)): Mod.term
                ),
              },
            )
          | ModType(tp, ty) => (
              env,
              scope,
              {
                ...item,
                term: (
                  ModType(tp, in_typ(memo, normalized, ~scope, env, ty)): Mod.term
                ),
              },
            )
          | MultiHole(_) => (
              env,
              scope,
              TermBase.Mod.map_term(
                ~f_exp=(_cont, e) => go(memo, normalized, ~scope, env, e),
                ~f_typ=
                  (_cont, t) => in_typ(memo, normalized, ~scope, env, t),
                ~f_rul=
                  (_cont, r) => in_rul(memo, normalized, ~scope, env, r),
                item,
              ),
            )
          | Invalid(_)
          | EmptyHole => (env, scope, item)
          };
        ((env', scope'), item');
      },
    );
  items;
}

/* The environment for a scope whose free names are `beneath`, `p` with each
   binder renamed that must be, and `scope` with the new names. */
and bind_pat =
    (
      memo: FreeVars.memo,
      normalized: FreeVars.Memo.t(Exp.t),
      ~scope: scope,
      ~recursive: option(recursive_def)=?,
      env: Environment.t(Exp.t),
      p: Pat.t,
      beneath: FreeVars.t,
    ) => {
  let bound = Pat.bound_vars(p);
  let ((env', p'), scope') =
    with_renamer(memo, ~scope, ~recursive?, env, bound, beneath, rename =>
      in_pat(memo, normalized, ~scope, ~rename, env, env, p)
    );
  (env', p', scope');
}

and in_mpat =
    (
      memo: FreeVars.memo,
      normalized: FreeVars.Memo.t(Exp.t),
      ~scope: scope,
      ~rename: Var.t => Var.t,
      env: Environment.t(Exp.t),
      mp: MPat.t,
    )
    : (Environment.t(Exp.t), MPat.t) =>
  switch (mp.term) {
  | Var(x) =>
    let x' = rename(x);
    (
      Environment.extend(env, (x, Exp.fresh(Var(x')))),
      String.equal(x, x')
        ? mp
        : {
          ...mp,
          term: Var(x'),
        },
    );
  | Asc(p, t) =>
    let (env', p') = in_mpat(memo, normalized, ~scope, ~rename, env, p);
    (
      env',
      {
        ...mp,
        term: Asc(p', in_typ(memo, normalized, ~scope, env, t)),
      },
    );
  /* Arguments of a name are desugared (SugaredLet). Those of a hole are an
     application pattern, as MPat.to_pat gives, whose head binds nothing. */
  | Arguments(head, arg) =>
    let (_, head') =
      in_mpat(memo, normalized, ~scope, ~rename=x => x, env, head);
    let (env', arg') =
      in_pat(
        memo,
        normalized,
        ~scope,
        ~rename,
        env,
        env,
        MPat.parameter(arg),
      );
    (
      env',
      {
        ...mp,
        term: Arguments(head', MPat.parameter(~written=true, arg')),
      },
    );
  | TypeParams(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => (
      env,
      TermBase.MPat.map_term(
        ~f_exp=(_cont, e) => go(memo, normalized, ~scope, env, e),
        ~f_typ=(_cont, t) => in_typ(memo, normalized, ~scope, env, t),
        ~f_rul=(_cont, r) => in_rul(memo, normalized, ~scope, env, r),
        mp,
      ),
    )
  }

/* Substitute into non-binding positions of a pattern (such as an Ap head or
   MultiHole) under `env_outer`, leaving its own variables untouched. */
and in_pat_nonbinding =
    (
      memo: FreeVars.memo,
      normalized: FreeVars.Memo.t(Exp.t),
      ~scope: scope,
      env_outer: Environment.t(Exp.t),
      p: Pat.t,
    )
    : Pat.t =>
  Pat.map_term(
    ~f_exp=(_cont, e) => go(memo, normalized, ~scope, env_outer, e),
    ~f_typ=(_cont, t) => in_typ(memo, normalized, ~scope, env_outer, t),
    ~f_rul=(_cont, r) => in_rul(memo, normalized, ~scope, env_outer, r),
    p,
  )

and in_pat =
    (
      memo: FreeVars.memo,
      normalized: FreeVars.Memo.t(Exp.t),
      ~scope: scope,
      ~rename: Var.t => Var.t,
      env_outer: Environment.t(Exp.t), // The environment outside the binding form, used in annotations
      env_acc: Environment.t(Exp.t), // The environment being built up to avoid capture
      p: Pat.t,
    )
    : (Environment.t(Exp.t), Pat.t) => {
  let in_pat = in_pat(memo, normalized, ~scope, ~rename, env_outer);
  switch (p |> Pat.term_of) {
  | Var(x) =>
    let x' = rename(x);
    (
      Environment.extend(env_acc, (x, Exp.fresh(Var(x')))),
      String.equal(x, x')
        ? p
        : IdTagged.mk_internal(
            MPat.renamed_ids(IdTagged.ids(p), [Id.mk()]),
            Var(x'): Pat.term,
          ),
    );

  // Atomic forms
  | Atom(_) => (env_acc, p)
  | Wild => (env_acc, p)
  | Invalid(_) => (env_acc, p)
  | EmptyHole => (env_acc, p)
  | Constructor(_, _) => (env_acc, p)
  | LabelLit(_) => (env_acc, p)
  | TypeParams(_)
  | Qualified(_)
  | MultiHole(_) => (
      env_acc,
      in_pat_nonbinding(memo, normalized, ~scope, env_outer, p),
    )

  // Containers: recurse one at a time
  | Parens(p1) =>
    let (env', p1') = in_pat(env_acc, p1);
    (env', Parens(p1') |> Pat.fresh);
  | Projector(data, p1) =>
    let (env', p1') = in_pat(env_acc, p1);
    (env', Projector(data, p1') |> Pat.fresh);
  | Tuple(l) =>
    let in_label = (lbl: Label.t): Label.t =>
      switch (lbl.term) {
      | MultiHole(_) =>
        TermBase.Label.map_term(
          ~f_exp=(_cont, e) => go(memo, normalized, ~scope, env_outer, e),
          ~f_typ=
            (_cont, t) => in_typ(memo, normalized, ~scope, env_outer, t),
          ~f_rul=
            (_cont, r) => in_rul(memo, normalized, ~scope, env_outer, r),
          lbl,
        )
      | Invalid(_)
      | EmptyHole
      | Label(_)
      | ExplicitNonlabel => lbl
      };
    let (env', l') =
      List.fold_map(
        l,
        ~init=env_acc,
        ~f=(env_acc, entry: TupleEntry.t(Pat.t)) => {
          let (env_new, p_new) = in_pat(env_acc, TupleEntry.value(entry));
          let entry' =
            switch (entry) {
            | Labeled(tag, lbl, _) =>
              Grammar.Labeled(tag, in_label(lbl), p_new)
            | Unlabeled(_) => Grammar.Unlabeled(p_new)
            };
          (env_new, entry');
        },
      );
    (env', Tuple(l') |> Pat.fresh);
  | ListLit(l) =>
    let (env', l') = List.fold_map(l, ~init=env_acc, ~f=in_pat);
    (env', ListLit(l') |> Pat.fresh);
  | Cons(p1, p2) =>
    let (env', p1') = in_pat(env_acc, p1);
    let (env'', p2') = in_pat(env', p2);
    (env'', Cons(p1', p2') |> Pat.fresh);
  /* An application's head binds nothing (Pat.bindings); only its argument
     binds, while any expression inside the head is substituted in the outer
     environment. */
  | Ap(p1, p2) =>
    let p1' = in_pat_nonbinding(memo, normalized, ~scope, env_outer, p1);
    let (env', p2') = in_pat(env_acc, p2);
    (env', Ap(p1', p2') |> Pat.fresh);
  | Asc(p1, t) =>
    let t' = in_typ(memo, normalized, ~scope, env_outer, t);
    let (env', p1') = in_pat(env_acc, p1);
    (
      env',
      Asc(p1', t') |> Pat.fresh |> Pat.keep_inserted_cast(~original=p),
    );
  };
}

/* A written module path can change its root only by renaming. */
and in_typ =
    (
      memo: FreeVars.memo,
      normalized: FreeVars.Memo.t(Exp.t),
      ~scope: scope,
      env: Environment.t(Exp.t),
      typ: Typ.t,
    ) =>
  Typ.map_values(
    ~rule=(env, _, r) => in_rul(memo, normalized, ~scope, env, r),
    ~bind=(env, x) => Environment.extend(env, (x, Exp.fresh(Var(x)))),
    ~root=FreeVars.root,
    ~expression=(env, e) => go(memo, normalized, ~scope, env, e),
    env,
    typ,
  )

and expand = (memo, normalized, scope, env, e) => {
  let value = start(Some((memo, normalized)), env, e);
  switch (scope.aliases) {
  | Empty => value
  | E(_)
  | Fact(_) => start(Some((memo, normalized)), scope.aliases, value)
  };
}

and normalize_value =
    (memo: FreeVars.memo, normalized: FreeVars.Memo.t(Exp.t), value: Exp.t)
    : Exp.t => {
  let normalize = (v: Exp.t) =>
    switch (FreeVars.Memo.find_opt(normalized, v)) {
    | Some(ready) => ready
    | None =>
      let caches = Some((memo, normalized));
      let ready =
        switch (v.term) {
        /* An inserted value starts with no outer aliases. Its caller
           freshens each insertion, so the cache needs no copy. */
        | Closure(env, body) => start(caches, env, body)
        /* Other forms, including fixpoints, keep their own binders. */
        | _ => start(caches, Environment.empty, v)
        };
      FreeVars.Memo.add(normalized, v, ready);
      ready;
    };
  /* The name walk finished each captured value before its users.
     Drain once. Lookups made as we go can use the earlier answers. */
  List.iter(FreeVars.take_captured(memo), ~f=v => ignore(normalize(v)));
  normalize(value);
}

/* Substitute into a whole term or an inserted value. The values share one
   memo of free names and one cache of normalized values: a closure's values
   can hold closures over the same values, whose names and expansions would
   otherwise be recomputed at every level. */
and start =
    (
      caches: option((FreeVars.memo, FreeVars.Memo.t(Exp.t))),
      env: Environment.t(Exp.t),
      exp: Exp.t,
    )
    : Exp.t => {
  /* With nothing to replace and no closure to expand there is nothing to do:
     the stepper empties every term it shows of closures, and most values
     inserted are closed. */
  let is_empty =
    switch (env) {
    | Empty => true
    | Fact(_)
    | E(_) => false
    };
  if (is_empty && !has_closure(exp)) {
    exp;
  } else {
    let (memo, normalized) =
      switch (caches) {
      | Some(pair) => pair
      | None => (FreeVars.create_memo(), FreeVars.Memo.create(16))
      };
    let names = FreeVars.exp(~memo, exp);
    let danger = brought_in(~memo, env, names, names.sealed);
    /* A signature member keeps its label. Give each name it would
       capture a second name outside. A call such as f(m).T stays
       inside with its sibling f, as does an unfinished type's expression. */
    let rec protect = (env, scope, guarded: list(FreeVars.guarded)) =>
      switch (guarded) {
      | [] => go(memo, normalized, ~scope, env, exp)
      | [{ name, members, source }, ...rest] =>
        let alias = (y, under) => {
          let avoid =
            FreeVars.members(names)
            @ FreeVars.Names.elements(
                FreeVars.Names.union(FreeVars.all(names), scope.danger),
              );
          let fresh = Var.free_name(Var.next_name(name), avoid);
          let scope = {
            ...scope,
            danger: FreeVars.Names.add(fresh, scope.danger),
          };
          IdTagged.FreshGrammar.(
            Exp.module_exp(
              MPat.var(fresh),
              Exp.var(y),
              under(scope, Exp.var(fresh)),
            )
          );
        };
        let listed = y => List.mem(members, y, ~equal=String.equal);
        switch (source) {
        | Sealed =>
          if (listed(name)
              && Option.is_none(Environment.lookup(scope.aliases, name))) {
            alias(name, (scope, v) =>
              protect(
                env,
                {
                  ...scope,
                  aliases: Environment.extend(scope.aliases, (name, v)),
                },
                rest,
              )
            );
          } else {
            protect(env, scope, rest);
          }
        | PathRoot =>
          let y = FreeVars.root(env, name);
          listed(y)
            ? alias(y, (scope, v) =>
                protect(Environment.extend(env, (name, v)), scope, rest)
              )
            : protect(env, scope, rest);
        | Variable =>
          switch (FreeVars.replacement(env, name)) {
          | None => protect(env, scope, rest)
          | Some(value) =>
            let ready = normalize_value(memo, normalized, value);
            let free = FreeVars.exp(~memo, ready);
            switch (
              List.find(members, ~f=x =>
                FreeVars.Names.mem(x, free.vars)
                || FreeVars.Names.mem(x, free.roots)
              )
            ) {
            | None => protect(env, scope, rest)
            | Some(y) =>
              alias(
                y,
                (scope, v) => {
                  let rename = Environment.of_list([(y, v)]);
                  let value = start(Some((memo, normalized)), rename, ready);
                  /* A single inserted expression may need several aliases. */
                  protect(
                    Environment.extend(env, (name, value)),
                    scope,
                    guarded,
                  );
                },
              )
            };
          }
        };
      };
    protect(
      env,
      {
        danger,
        aliases: Environment.empty,
      },
      names.guarded,
    );
  };
};

let in_exp = (env: Environment.t(Exp.t), exp: Exp.t): Exp.t =>
  switch (exp.term) {
  | Atom(_) => exp
  /* Other values can contain names or closures, including in their types. */
  | _ => start(None, env, exp)
  };

let in_drv = (env: Environment.t(Exp.t), drv: Drv.Any.t): Drv.Any.t =>
  in_drv_with(~normalize=in_exp(Environment.empty), env, drv);

let rec with_items_in_front = (items: list(Mod.t), rest: Exp.t): Exp.t =>
  switch (rest.term) {
  | Module(rest_items) => {
      ...rest,
      term: Module(Mod.in_front(items, ~rest=rest_items)),
    }
  /* The environment is that of the later items of a module that is stuck, and has
     names that [items] may mention otherwise: they ran before it. */
  | Closure(env, d) => with_items_in_front(items, in_exp(env, d))
  /* A path renaming in the closure can put a protecting name around
     the whole remainder. Keep it outside the module without binding
     any name that was free in an earlier item. */
  | ModuleExp({ term: Var(x), _ } as mp, def, body) =>
    let free =
      FreeVars.exp(Module(items) |> Exp.fresh)
      |> FreeVars.all
      |> FreeVars.Names.elements;
    let (mp, body) =
      if (List.mem(free, x, ~equal=String.equal)) {
        let names = FreeVars.exp(body);
        let avoid =
          FreeVars.members(names)
          @ FreeVars.Names.elements(FreeVars.all(names));
        let renamed = Var.free_name(Var.next_name(x), free @ avoid);
        let env = Environment.of_list([(x, Exp.fresh(Var(renamed)))]);
        (
          {
            ...mp,
            term: (Var(renamed): MPat.term),
          },
          in_exp(env, body),
        );
      } else {
        (mp, body);
      };
    {
      ...rest,
      term: ModuleExp(mp, def, with_items_in_front(items, body)),
    };
  /* Transition.re always supplies a module, possibly under these bindings. */
  | _ => failwith("Substitution.with_items_in_front: not a module")
  };

let in_mod_items = (~prefix=[], env, items) =>
  with_items_in_front(prefix, in_exp(env, Module(items) |> Exp.fresh));
