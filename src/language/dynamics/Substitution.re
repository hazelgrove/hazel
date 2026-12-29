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

/* A proposition keeps a module's checked path alongside its value.
   Two spellings (B and A.I) must close to the same pair. */
let with_path = (occurrence: Exp.t, value: Exp.t): Exp.t => {
  ...value,
  annotation: {
    ...value.annotation,
    quoted: occurrence.annotation.quoted,
  },
};

/* The names free in the values `env` puts in for `names` (except those in
   `skip`), added to `init`: full free names for variable occurrences, and
   renamed variable names for type module-path roots. */
let brought_in =
    (~memo, ~skip=[], env, names: FreeVars.t, init: FreeVars.Names.t) => {
  let not_skipped = y => !List.mem(skip, y, ~equal=String.equal);
  let init =
    FreeVars.Names.fold(
      (y, acc) =>
        switch (FreeVars.replacement(env, y)) {
        | Some({ term: Var(z), _ }) when not_skipped(y) =>
          FreeVars.Names.add(z, acc)
        | Some(_)
        | None => acc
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
let has_closure = (exp: Exp.t): bool => {
  let found = ref(false);
  let _ =
    Exp.map_term(
      ~f_exp=
        (cont, e) =>
          found^
            ? e
            : (
              switch (e.term) {
              | Closure(_)
              | FixF(_, _, Some(_)) =>
                found := true;
                e;
              | Dot(_) when Option.is_some(e.annotation.quoted) =>
                found := true;
                e;
              | Var(_)
              | Fun(_)
              | FixF(_, _, None)
              | Let(_)
              | Match(_)
              | Theorem(_)
              | Forall(_)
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
              | ProofObject(_)
              | Undefined
              | Module(_)
              | ModuleExp(_) => cont(e)
              }
            ),
      exp,
    );
  found^;
};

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
  let rec unquoted = (~expanded=false, d: Exp.t): DrvTermBase.unquoted =>
    switch (d.term) {
    | DrvQuote(drv, _) => Term(drv)
    | Var(y) =>
      String.is_prefix(y, ~prefix="$") ? Name(y) : NoTerm(AbbrNotFound)
    /* The evaluator wraps undefined variables in a closure, and a closure
       may also bind names quoted inside another derivation quotation. Expand
       its environment once so those bindings apply. */
    | Closure(_, inner) =>
      expanded
        ? unquoted(~expanded=true, inner)
        : unquoted(~expanded=true, normalize(d))
    /* Such a variable keeps the annotation of the name. A derivation term does
       so only where it is not of that type. */
    | Asc(d, _) =>
      switch (unquoted(~expanded, d)) {
      | Term(_) => NoTerm(AbbrNotDrvTerm)
      | (Name(_) | NoTerm(_)) as variable => variable
      }
    /* Only what is final comes here, as the stepper does not offer to bind a
       quoted name before that (EvaluatorStep.binds_quoted). So any other form
       is no derivation term and does not become one. */
    | _ => NoTerm(AbbrNotDrvTerm)
    };
  Drv.Any.map_quoted(
    x =>
      Environment.lookup(env, x)
      |> Option.value_map(~default=DrvTermBase.Name(x), ~f=unquoted),
    drv,
  );
};

/* Choose fresh names for the binders in `bound` that would capture a name
   sealed in `beneath` or free in a value `env` inserts there, run `f` with
   that renamer, and return its result with `danger` widened by every new
   name chosen. */
let with_renamer =
    (
      memo: FreeVars.Memo.t(FreeVars.t),
      ~danger: FreeVars.Names.t,
      env: Environment.t(Exp.t),
      bound: list(Var.t),
      beneath: FreeVars.t,
      f: (Var.t => Var.t) => 'a,
    )
    : ('a, FreeVars.Names.t) =>
  if (FreeVars.Names.is_empty(danger)
      || !List.exists(~f=x => FreeVars.Names.mem(x, danger), bound)) {
    (f(x => x), danger);
  } else {
    let inserted =
      brought_in(~memo, ~skip=bound, env, beneath, FreeVars.Names.empty);
    let captured = FreeVars.Names.union(inserted, beneath.sealed);
    let taken =
      ref(
        FreeVars.Names.union(
          FreeVars.all(beneath),
          FreeVars.Names.union(inserted, FreeVars.Names.of_list(bound)),
        ),
      );
    let widened = ref(danger);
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
    (result, widened^);
  };

/* Whether `let p = def` reads back as recursive in Hazel's surface syntax
   (mirroring `Statics.re`'s `fn_vars` check, looking through casts/wrappers
   that printing can hide). When so, `p` must also avoid names free in `def`
   so printing and re-parsing cannot capture a free variable inside `def`. */
let rec unasc = (e: Exp.t): Exp.t =>
  switch (e.term) {
  | Asc(e, _)
  | Parens(e)
  | Projector(_, e) => unasc(e)
  /* Any other form is its own head for function-shape detection. */
  | _ => e
  };

let may_recurse = (p: Pat.t, def: Exp.t): bool =>
  switch (Pat.get_num_of_vars(p), Exp.get_num_of_functions(unasc(def))) {
  | (Some(nv), Some(nf)) => nv != 0 && nv == nf
  | (Some(_), None)
  | (None, Some(_))
  | (None, None) => false
  };

/* Names inserted or unsealed into `def'` that `p` must avoid when
   `let p = def'` reads back as recursive: `inserted_in_def` goes into
   `sealed` (forces renaming `p` without renaming inside `def'`), and every
   name free in `def'` goes into `fixed` (so a fresh name for `p` avoids
   colliding with existing names in `def'`). */
let with_rec_def =
    (
      memo: FreeVars.Memo.t(FreeVars.t),
      env: Environment.t(Exp.t),
      p: Pat.t,
      def: Exp.t,
      def': Exp.t,
      beneath: FreeVars.t,
    )
    : FreeVars.t =>
  if (may_recurse(p, def')) {
    let def_names = FreeVars.exp(~memo, def);
    let inserted_in_def = brought_in(~memo, env, def_names, def_names.sealed);
    {
      ...beneath,
      fixed:
        FreeVars.Names.union(
          beneath.fixed,
          FreeVars.all(FreeVars.exp(~memo, def')),
        ),
      sealed: FreeVars.Names.union(beneath.sealed, inserted_in_def),
    };
  } else {
    beneath;
  };

/* `danger` holds every name a binder in `exp` could capture: the names sealed
   in it, those free in the values `env` inserts, and those renamed binders
   take. A binder whose names are all outside it is left alone without
   looking beneath it. */
let rec go =
        (
          memo: FreeVars.Memo.t(FreeVars.t),
          normalized: FreeVars.Memo.t(Exp.t),
          ~danger: FreeVars.Names.t,
          env: Environment.t(Exp.t),
          exp: Exp.t,
        ) =>
  Exp.map_term(
    ~f_typ=(_cont, t) => in_typ(memo, normalized, ~danger, env, t),
    ~f_rul=(_cont, r) => in_rul(memo, normalized, ~danger, env, r),
    ~f_exp=
      (cont, e) => {
        let (term, rewrap) = Exp.unwrap(e);
        switch (term) {
        | Var(x) =>
          switch (FreeVars.replacement(env, x)) {
          | Some(value) =>
            /* Normalising each value once and caching it avoids exponential
               blowup on chains of closures. */
            let ready = normalize_value(memo, normalized, value);
            switch (e.annotation.quoted) {
            /* An item hole can depend on many preceding modules with
               holes of their own. Copy only their reference. Copying
               their syntax would double its size at each binding. */
            | Some(HoleInput(name, _)) =>
              switch (ready.term) {
              | Var(y) => rewrap(Var(y))
              | _ =>
                let input =
                  Environment.extend(
                    Environment.empty,
                    (TyVar.written(name), ready),
                  );
                {
                  term: EmptyHole,
                  annotation: {
                    ...e.annotation,
                    quoted: Some(HoleInput(name, input)),
                  },
                };
              }
            /* Each syntax copy gets its own ids, including those
               of the closures expanded above (#2493/F31). */
            | Some(ModulePath(_)) =>
              with_path(e, Exp.replace_all_ids(ready))
            | Some(FreeName(_))
            | None => Exp.replace_all_ids(ready)
            };
          | None => e
          }

        | Dot(_) when Option.is_some(e.annotation.quoted) =>
          let closed = cont(e);
          switch (closed.term) {
          | Dot(receiver, { term: Label(name), _ }) =>
            switch (Exp.strip_wrappers(receiver).term) {
            | Module(items) =>
              Option.value_map(
                Mod.member(items, name),
                ~default=closed,
                ~f=with_path(e),
              )
            | _ => closed
            }
          | _ => closed
          };

        | DrvQuote(drv, sort) =>
          DrvQuote(
            in_drv_with(
              ~normalize=normalize_value(memo, normalized),
              env,
              drv,
            ),
            sort,
          )
          |> rewrap

        /* A closure is a scope barrier: only its own environment applies.
           Each expansion gets its own ids so binders stay distinct
           (#2493/F32). */
        | Closure(env, e) =>
          go(memo, normalized, ~danger, env, e) |> Exp.replace_all_ids
        /* A fixpoint's own environment is a scope barrier too. */
        | FixF(p, e, fix_env) =>
          let env = Option.value(fix_env, ~default=env);
          let (env', p', danger') =
            bind_pat(memo, normalized, ~danger, env, p, e);
          FixF(p', go(memo, normalized, ~danger=danger', env', e), None)
          |> rewrap;

        | Fun(p, e, t, n) =>
          let t' = Option.map(~f=in_typ(memo, normalized, ~danger, env), t);
          let (env', p', danger') =
            bind_pat(memo, normalized, ~danger, env, p, e);
          Fun(p', go(memo, normalized, ~danger=danger', env', e), t', n)
          |> rewrap;
        /* The binder scopes over the body only, so the definition is
           substituted in the outer environment. A recursive let is no
           exception: its definition is elaborated to a FixF, which binds the
           name itself. */
        | Let(p, e1, e2) =>
          let (p, e1) = SugaredLet.desugar(p, e1);
          let e1' = go(memo, normalized, ~danger, env, e1);
          let beneath =
            with_rec_def(memo, env, p, e1, e1', FreeVars.exp(~memo, e2));
          let (env', p', danger') =
            bind_pat_with(memo, normalized, ~danger, env, p, beneath);
          Let(p', e1', go(memo, normalized, ~danger=danger', env', e2))
          |> rewrap;
        /* A proof can still contain an unelaborated module binding.
           Its pattern and definition are outside the name's scope. */
        | ModuleExp(mp, def, body) =>
          let bound = Option.to_list(MPat.name(mp));
          let ((env', mp'), danger') =
            with_renamer(
              memo, ~danger, env, bound, FreeVars.exp(~memo, body), rename =>
              in_mpat(memo, normalized, ~danger, ~rename, env, mp)
            );
          ModuleExp(
            mp',
            go(memo, normalized, ~danger, env, def),
            go(memo, normalized, ~danger=danger', env', body),
          )
          |> rewrap;
        | Match(e, cases) =>
          Match(
            go(memo, normalized, ~danger, env, e),
            cases
            |> List.map(~f=((p, e)) => {
                 let (env', p', danger') =
                   bind_pat(memo, normalized, ~danger, env, p, e);
                 (p', go(memo, normalized, ~danger=danger', env', e));
               }),
          )
          |> rewrap
        | Theorem(p, e1, e2) =>
          let (env', p', danger') =
            bind_pat(memo, normalized, ~danger, env, p, e2);
          Theorem(
            p',
            go(memo, normalized, ~danger, env, e1),
            go(memo, normalized, ~danger=danger', env', e2),
          )
          |> rewrap;
        | Forall(p, e) =>
          let (env', p', danger') =
            bind_pat(memo, normalized, ~danger, env, p, e);
          Forall(p', go(memo, normalized, ~danger=danger', env', e))
          |> rewrap;
        | Module(items) =>
          Module(go_mod_items(memo, normalized, ~danger, env, items))
          |> rewrap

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
        | ProofObject(_)
        | Undefined => cont(e)
        };
      },
    exp,
  )

and in_rul =
    (
      memo: FreeVars.Memo.t(FreeVars.t),
      normalized: FreeVars.Memo.t(Exp.t),
      ~danger: FreeVars.Names.t,
      env: Environment.t(Exp.t),
      r: Rul.t,
    )
    : Rul.t =>
  TermBase.Rul.map_term(
    ~f_rul=
      (cont, r) =>
        switch (r.term) {
        | Rules(scrut, cases) => {
            ...r,
            term:
              Rules(
                go(memo, normalized, ~danger, env, scrut),
                List.map(
                  cases,
                  ~f=((p, body)) => {
                    let (env', p', danger') =
                      bind_pat(memo, normalized, ~danger, env, p, body);
                    (p', go(memo, normalized, ~danger=danger', env', body));
                  },
                ),
              ),
          }
        | Invalid(_) => r
        | MultiHole(_) => cont(r)
        },
    ~f_exp=(_cont, e) => go(memo, normalized, ~danger, env, e),
    ~f_typ=(_cont, t) => in_typ(memo, normalized, ~danger, env, t),
    r,
  )

/* A pending item binds over the items after it, so it is renamed only if it
   would capture, and the member keeps its label. An evaluated ModVal binds
   nothing: its binding step already substituted into the items that follow. */
and go_mod_items =
    (
      memo: FreeVars.Memo.t(FreeVars.t),
      normalized: FreeVars.Memo.t(Exp.t),
      ~danger: FreeVars.Names.t,
      env: Environment.t(Exp.t),
      items: list(Mod.t),
    )
    : list(Mod.t) => {
  let (_, suffixes) = FreeVars.mod_items_suffixes(~memo, items);
  let binding =
      (
        ~may_rec,
        env,
        danger,
        item: Mod.t,
        p: Pat.t,
        e: Exp.t,
        after: FreeVars.t,
        unrenamed: (Pat.t, Exp.t) => Mod.term,
      ) => {
    let e' = go(memo, normalized, ~danger, env, e);
    let beneath = may_rec ? with_rec_def(memo, env, p, e, e', after) : after;
    let (env', p', danger') =
      bind_pat_with(memo, normalized, ~danger, env, p, beneath);
    let e = e';
    let renamed =
      List.map2_exn(Pat.bound_vars(p), Pat.bound_vars(p'), ~f=(x, x') =>
        (x', Mod.label(item, x))
      )
      |> List.filter(~f=((x', label)) => !String.equal(x', label));
    let term: Mod.term =
      switch (renamed) {
      | [] => unrenamed(p', e)
      | [_, ..._] => ModRenamed(renamed, p', e)
      };
    (
      env',
      danger',
      {
        ...item,
        term,
      },
    );
  };
  let rec walk = (env, danger, acc, items: list(Mod.t), suffixes) =>
    switch (items, suffixes) {
    | ([item, ...rest], [after, ...rest_suffixes]) =>
      let (env', danger', item') =
        switch (item.term) {
        | ModLet(p, e) =>
          let (p, e) = SugaredLet.desugar(p, e);
          binding(~may_rec=true, env, danger, item, p, e, after, (p, e) =>
            ModLet(p, e)
          );
        | ModRenamed(_, p, e) =>
          binding(~may_rec=true, env, danger, item, p, e, after, (p, e) =>
            ModLet(p, e)
          )
        | ModuleMod(mp, e) =>
          let (_, mp') =
            in_mpat(memo, normalized, ~danger, ~rename=x => x, env, mp);
          binding(
            ~may_rec=false,
            env,
            danger,
            item,
            MPat.to_pat(mp),
            e,
            after,
            (_, e) =>
            ModuleMod(mp', e)
          );
        | ModVal(x, e) => (
            env,
            danger,
            {
              ...item,
              term: (
                ModVal(x, go(memo, normalized, ~danger, env, e)): Mod.term
              ),
            },
          )
        | ModExp(e) => (
            env,
            danger,
            {
              ...item,
              term: (
                ModExp(go(memo, normalized, ~danger, env, e)): Mod.term
              ),
            },
          )
        | ModType(tp, ty) => (
            env,
            danger,
            {
              ...item,
              term: (
                ModType(tp, in_typ(memo, normalized, ~danger, env, ty)): Mod.term
              ),
            },
          )
        | MultiHole(_) => (
            env,
            danger,
            TermBase.Mod.map_term(
              ~f_exp=(_cont, e) => go(memo, normalized, ~danger, env, e),
              ~f_typ=(_cont, t) => in_typ(memo, normalized, ~danger, env, t),
              ~f_rul=(_cont, r) => in_rul(memo, normalized, ~danger, env, r),
              item,
            ),
          )
        | Invalid(_)
        | EmptyHole => (env, danger, item)
        };
      walk(env', danger', [item', ...acc], rest, rest_suffixes);
    | ([], [])
    | ([_, ..._], [])
    | ([], [_, ..._]) => List.rev(acc)
    };
  walk(env, danger, [], items, suffixes);
}

/* The environment for a scope whose free names are `beneath`, `p` with each
   binder renamed that must be, and `danger` with the new names. */
and bind_pat_with =
    (
      memo: FreeVars.Memo.t(FreeVars.t),
      normalized: FreeVars.Memo.t(Exp.t),
      ~danger: FreeVars.Names.t,
      env: Environment.t(Exp.t),
      p: Pat.t,
      beneath: FreeVars.t,
    ) => {
  let bound = Pat.bound_vars(p);
  let ((env', p'), danger') =
    with_renamer(memo, ~danger, env, bound, beneath, rename =>
      in_pat(memo, normalized, ~danger, ~rename, env, env, p)
    );
  (env', p', danger');
}

and bind_pat =
    (
      memo: FreeVars.Memo.t(FreeVars.t),
      normalized: FreeVars.Memo.t(Exp.t),
      ~danger: FreeVars.Names.t,
      env: Environment.t(Exp.t),
      p: Pat.t,
      body: Exp.t,
    ) =>
  bind_pat_with(memo, normalized, ~danger, env, p, FreeVars.exp(~memo, body))

and in_mpat =
    (
      memo: FreeVars.Memo.t(FreeVars.t),
      normalized: FreeVars.Memo.t(Exp.t),
      ~danger: FreeVars.Names.t,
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
    let (env', p') = in_mpat(memo, normalized, ~danger, ~rename, env, p);
    (
      env',
      {
        ...mp,
        term: Asc(p', in_typ(memo, normalized, ~danger, env, t)),
      },
    );
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => (
      env,
      TermBase.MPat.map_term(
        ~f_exp=(_cont, e) => go(memo, normalized, ~danger, env, e),
        ~f_typ=(_cont, t) => in_typ(memo, normalized, ~danger, env, t),
        ~f_rul=(_cont, r) => in_rul(memo, normalized, ~danger, env, r),
        mp,
      ),
    )
  }

/* Substitute into non-binding positions of a pattern (such as an Ap head or
   MultiHole) under `env_outer`, leaving its own variables untouched. */
and in_pat_nonbinding =
    (
      memo: FreeVars.Memo.t(FreeVars.t),
      normalized: FreeVars.Memo.t(Exp.t),
      ~danger: FreeVars.Names.t,
      env_outer: Environment.t(Exp.t),
      p: Pat.t,
    )
    : Pat.t =>
  switch (p.term) {
  | Var(_)
  | Atom(_)
  | Wild
  | Invalid(_)
  | EmptyHole
  | Constructor(_, _)
  | LabelLit(_) => p
  | MultiHole(_)
  | Parens(_)
  | Projector(_)
  | Tuple(_)
  | ListLit(_)
  | Cons(_)
  | Ap(_)
  | Asc(_) =>
    Pat.map_term(
      ~f_exp=(_cont, e) => go(memo, normalized, ~danger, env_outer, e),
      ~f_typ=(_cont, t) => in_typ(memo, normalized, ~danger, env_outer, t),
      ~f_rul=(_cont, r) => in_rul(memo, normalized, ~danger, env_outer, r),
      p,
    )
  }

and in_pat =
    (
      memo: FreeVars.Memo.t(FreeVars.t),
      normalized: FreeVars.Memo.t(Exp.t),
      ~danger: FreeVars.Names.t,
      ~rename: Var.t => Var.t,
      env_outer: Environment.t(Exp.t), // The environment outside the binding form, used in ProofOfs
      env_acc: Environment.t(Exp.t), // The environment being built up to avoid capture
      p: Pat.t,
    )
    : (Environment.t(Exp.t), Pat.t) => {
  let in_pat = in_pat(memo, normalized, ~danger, ~rename, env_outer);
  switch (p |> Pat.term_of) {
  | Var(x) =>
    let x' = rename(x);
    (
      Environment.extend(env_acc, (x, Exp.fresh(Var(x')))),
      String.equal(x, x')
        ? p
        : IdTagged.mk_internal(
            MPat.renamed_ids(IdTagged.ids(p), Id.mk()),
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
  | MultiHole(_) => (
      env_acc,
      in_pat_nonbinding(memo, normalized, ~danger, env_outer, p),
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
          ~f_exp=(_cont, e) => go(memo, normalized, ~danger, env_outer, e),
          ~f_typ=
            (_cont, t) => in_typ(memo, normalized, ~danger, env_outer, t),
          ~f_rul=
            (_cont, r) => in_rul(memo, normalized, ~danger, env_outer, r),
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
    let p1' = in_pat_nonbinding(memo, normalized, ~danger, env_outer, p1);
    let (env', p2') = in_pat(env_acc, p2);
    (env', Ap(p1', p2') |> Pat.fresh);
  | Asc(p1, t) =>
    let t' = in_typ(memo, normalized, ~danger, env_outer, t);
    let (env', p1') = in_pat(env_acc, p1);
    (
      env',
      Asc(p1', t') |> Pat.fresh |> Pat.keep_inserted_cast(~original=p),
    );
  };
}

/* An expression in a proof can still bind the root of a written module path.
   Only a renaming can go in a name position. Typ.map_values skips types that
   hold neither expressions nor module paths without walking them. */
and in_typ =
    (
      memo: FreeVars.Memo.t(FreeVars.t),
      normalized: FreeVars.Memo.t(Exp.t),
      ~danger: FreeVars.Names.t,
      env: Environment.t(Exp.t),
      typ: Typ.t,
    ) =>
  Typ.map_values(
    ~bind=(env, x) => Environment.extend(env, (x, Exp.fresh(Var(x)))),
    ~root=
      (env, x) =>
        switch (Environment.lookup(env, x)) {
        | Some({ term: Var(y), _ }) => y
        | _ => x
        },
    ~expression=(env, e) => go(memo, normalized, ~danger, env, e),
    env,
    typ,
  )

and normalize_value =
    (
      memo: FreeVars.Memo.t(FreeVars.t),
      normalized: FreeVars.Memo.t(Exp.t),
      value: Exp.t,
    )
    : Exp.t =>
  switch (FreeVars.Memo.find_opt(normalized, value)) {
  | Some(ready) => ready
  | None =>
    let ready = start(memo, normalized, Environment.empty, value);
    FreeVars.Memo.add(normalized, value, ready);
    ready;
  }

/* Substitute into a whole term or an inserted value. The values share one
   memo of free names and one cache of normalized values: a closure's values
   can hold closures over the same values, whose names and expansions would
   otherwise be recomputed at every level. */
and start =
    (
      memo: FreeVars.Memo.t(FreeVars.t),
      normalized: FreeVars.Memo.t(Exp.t),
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
    | E(_) => false
    };
  if (is_empty && !has_closure(exp)) {
    exp;
  } else {
    let names = FreeVars.exp(~memo, exp);
    let danger = brought_in(~memo, env, names, names.sealed);
    go(memo, normalized, ~danger, env, exp);
  };
};

let in_exp = (env: Environment.t(Exp.t), exp: Exp.t): Exp.t =>
  start(FreeVars.Memo.create(16), FreeVars.Memo.create(16), env, exp);

let in_drv = (env: Environment.t(Exp.t), drv: Drv.Any.t): Drv.Any.t =>
  in_drv_with(~normalize=in_exp(Environment.empty), env, drv);

/* As [in_exp], on the items of a module: the items after a binding that
   its value is substituted into. */
let in_mod_items =
    (env: Environment.t(Exp.t), items: list(Mod.t)): list(Mod.t) => {
  let memo = FreeVars.Memo.create(16);
  let normalized = FreeVars.Memo.create(16);
  let (names, _) = FreeVars.mod_items_suffixes(~memo, items);
  let danger = brought_in(~memo, env, names, names.sealed);
  go_mod_items(memo, normalized, ~danger, env, items);
};
