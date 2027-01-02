/*

    _____       __         __  _ __        __  _
   / ___/__  __/ /_  _____/ /_(_) /___  __/ /_(_)___  ____
   \__ \/ / / / __ \/ ___/ __/ / __/ / / / __/ / __ \/ __ \
  ___/ / /_/ / /_/ (__  ) /_/ / /_/ /_/ / /_/ / /_/ / / / /
 /____/\__,_/_.___/____/\__/_/\__/\__,_/\__/_/\____/_/ /_/


 This file defines capture-avoiding substitution of EXPRESSIONS into every sort.

 Binders are renamed by in_pat, which renames every binder whose name the
 environment lists. So that a binder never captures a name free in a value
 put under it, in_exp first lists each such name as v ↦ v. A renamed
 binder's new name avoids every listed name and every name free in the
 expression, so that it captures nothing either.

 POSTCONDITIONS:
  - The resulting expression never contains closures (so this can be used to remove closures after evaluation)

 KNOWN LIMITATIONS:
  - A binder other than a module's item is renamed whenever the environment
    lists its name, even when it would capture nothing.
  - A closure, or a FixF carrying an environment, inside the expression
    itself, rather than in a value put into it, is not looked into when
    listing names, so a binder above it can capture a name free in its
    environment (#3019).
 */

type avoid = {
  /* The names a renamed binder must not take, besides those the environment
     lists: the ones free in the expression. */
  names: list(Var.t),
  /* All that a binder could capture: the names free in the values that are put
     in, and those that binders were renamed to on the way here. */
  mutable put_in: Set.M(String).t,
};

/* A module binder is visible by name. Rename it only to avoid capture. What is
   put into [exp] is looked for only if the binder has the name of something that
   is put in anywhere: else each block in a block would go through all of those
   in it. */
let captured_by = (avoid, env: Environment.t(Exp.t), exp: Lazy.t(Exp.t)) => {
  let captured =
    lazy(
      Exp.free_vars(Lazy.force(exp))
      |> List.concat_map(~f=y =>
           switch (Environment.lookup(env, y)) {
           | Some({ term: Var(x), _ }) when String.equal(x, y) => []
           | Some(v) => Exp.free_vars(v)
           | None => []
           }
         )
      |> Set.of_list((module String))
    );
  x => Set.mem(avoid.put_in, x) && Set.mem(Lazy.force(captured), x);
};

let bind_name = (~renames=?, avoid, env_acc, x) => {
  let listed = x => Option.is_some(Environment.lookup(env_acc, x));
  if (!Option.value(renames, ~default=listed, x)) {
    (env_acc |> Environment.extend(_, (x, Exp.fresh(Var(x)))), x);
  } else {
    let rec fresh = x =>
      listed(x) || List.mem(avoid.names, x, ~equal=String.equal)
        ? fresh(Var.next_name(x)) : x;
    let x' = fresh(Var.next_name(x));
    avoid.put_in = Set.add(avoid.put_in, x');
    (
      env_acc
      |> Environment.extend(_, (x, Exp.fresh(Var(x'))))
      |> Environment.extend(_, (x', Exp.fresh(Var(x')))),
      x',
    );
  };
};

/* A signature member cannot be renamed. A fresh binder must avoid
   the member labels above its type paths. When a supplied root would
   itself be captured, give it a second name outside the signature.
   Moving the selection f(m).T out would lose f if f is a sibling. */
let names = exp => {
  let fixed = ref([]);
  let paths = ref([]);
  let free =
    Exp.free_vars_with_paths(
      exp,
      ~path=(members, root) => {
        fixed := members @ fixed^;
        Option.iter(root, ~f=x => paths := [(x, members), ...paths^]);
      },
    );
  (free, fixed^ @ free, paths^);
};

let unlimited = () => ();
let rec in_exp = (~visit=unlimited, env: Environment.t(Exp.t), exp: Exp.t) => {
  let (free, names, paths) = names(exp);
  let (env, put_in) = prepare(~visit, env, free);
  let avoid = {
    names,
    put_in,
  };
  let rec protect = (env: Environment.t(Exp.t), paths) =>
    switch (paths) {
    | [] => go(~visit, avoid, env, exp)
    | [(x, members), ...rest] =>
      switch (Environment.lookup(env, x)) {
      | Some({ term: Var(y), _ })
          when List.mem(members, y, ~equal=String.equal) =>
        let (env, fresh) = bind_name(avoid, env, x);
        IdTagged.FreshGrammar.(
          Exp.module_exp(MPat.var(fresh), Exp.var(y), protect(env, rest))
        );
      | _ => protect(env, rest)
      }
    };
  protect(env, paths);
}

/* `env` ready for `go` on an expression whose free names are `free`: each
 * value it puts in the expression is normalised once, here, so `go`
 * inserts it as it is, and each name v free in such a value is listed as
 * v ↦ v, unless `env` already lists it. Normalising a value again at each
 * insertion would take time exponential in the depth of a chain of
 * closures. Only free names are looked up: `go` never inserts the value of
 * a name a binder in the expression shadows, so normalising it would be
 * wasted, and exponential again when such values shadow names in turn.
 * (`Exp.free_vars` can list a bound name as free, which only costs time.)
 * With it, the names that are free in those values. */
and prepare =
    (~visit=unlimited, env: Environment.t(Exp.t), free: list(Var.t)) => {
  let inserted =
    List.filter_map(free, ~f=y =>
      switch (Environment.lookup(env, y)) {
      | Some({ term: Var(x), _ }) when String.equal(x, y) => None
      | Some(v) => Some((y, in_exp(~visit, Environment.empty, v)))
      | None => None
      }
    );
  let put_in =
    List.concat_map(inserted, ~f=((_, v)) => Exp.free_vars(v))
    |> Set.of_list((module String));
  let env =
    Set.to_list(put_in)
    |> List.filter(~f=x => Option.is_none(Environment.lookup(env, x)))
    |> List.fold(~init=Environment.add_bindings(env, inserted), ~f=(env, x) =>
         Environment.extend(env, (x, Exp.fresh(Var(x))))
       );
  (env, put_in);
}

and go =
    (~visit=unlimited, avoid: avoid, env: Environment.t(Exp.t), exp: Exp.t) =>
  Exp.map_term(
    ~f_typ=_ => in_typ(~visit, avoid, env),
    ~f_exp=
      (cont, e) => {
        visit();
        let (term, rewrap) = Exp.unwrap(e);
        switch (term) {
        // Variables: lookup if bound. `prepare` (or `in_pat`, for a
        // binder) has already normalised the value.
        | Var(x) =>
          switch (Environment.lookup(env, x)) {
          | Some({ term: Var(y), _ }) when String.equal(y, x) => e
          | Some(value) =>
            /* Prepared values are copied at each use. Charge those copies
               to the same budget as the captured closure. */
            if (!phys_equal(visit, unlimited)) {
              ignore(
                Exp.map_term(
                  ~f_exp=
                    (cont, e) => {
                      visit();
                      cont(e);
                    },
                  value,
                ),
              );
            };
            Exp.replace_all_ids(value);
          | None => e
          }

        | DrvQuote(drv, sort) => DrvQuote(in_drv(env, drv), sort) |> rewrap

        // Forms with environments: look up in new environment
        /* A closure can be expanded at several places, as a value used twice
           is; each expansion gets its own ids, as a substituted variable's
           copy does, so binders stay distinct (#2493/F32) */
        | Closure(env, e) => in_exp(~visit, env, e) |> Exp.replace_all_ids
        | FixF(p, e, Some(env)) =>
          in_exp(~visit, env, FixF(p, e, None) |> rewrap)
        | Fun(p, e, t, n) =>
          let t' = Option.map(~f=in_typ(~visit, avoid, env), t);
          let (env', p') = in_pat(~visit, avoid, env, env, p);
          Fun(p', go(~visit, avoid, env', e), t', n) |> rewrap;

        // Cases with binders: remove binder from env
        /* The binder scopes over the body only, so the definition is
           substituted in the OUTER env. In env', a binder that in_pat
           renamed away from capture (x to x') maps x to x' there too, so
           `let x = f(x) in ...` became `let x' = f(x') in ...`: the
           definition's x, which means the outer one, went unbound. A
           recursive let is no exception: its definition is elaborated to a
           FixF, which binds the name itself. */
        | Let(p, e1, e2) =>
          let (p, e1) = SugaredLet.desugar(p, e1);
          let (env', p') = in_pat(~visit, avoid, env, env, p);
          Let(p', go(~visit, avoid, env, e1), go(~visit, avoid, env', e2))
          |> rewrap;
        /* In a written module binding the pattern and definition are
           outside the name's scope. */
        | ModuleExp(mp, def, body) =>
          let (mp, def) = SugaredLet.desugar_module(mp, def);
          let rec bind = (mp: MPat.t): (Environment.t(Exp.t), MPat.t) =>
            switch (mp.term) {
            | Var(x) =>
              let (inner, name) =
                bind_name(
                  ~renames=captured_by(avoid, env, lazy(body)),
                  avoid,
                  env,
                  x,
                );
              (
                inner,
                {
                  ...mp,
                  term: Var(name),
                },
              );
            | Asc(p, t) =>
              let (inner, p) = bind(p);
              (
                inner,
                {
                  ...mp,
                  term: Asc(p, in_typ(~visit, avoid, env, t)),
                },
              );
            | Arguments(_)
            | TypeParams(_)
            | Invalid(_)
            | EmptyHole
            | MultiHole(_) => (
                env,
                TermBase.MPat.map_term(
                  ~f_exp=_ => go(~visit, avoid, env),
                  ~f_typ=_ => in_typ(~visit, avoid, env),
                  mp,
                ),
              )
            };
          let (inner, mp) = bind(mp);
          ModuleExp(
            mp,
            go(~visit, avoid, env, def),
            go(~visit, avoid, inner, body),
          )
          |> rewrap;
        | Match(e, cases) =>
          Match(
            go(~visit, avoid, env, e),
            cases
            |> List.map(~f=((p, e)) => {
                 let (env', p') = in_pat(~visit, avoid, env, env, p);
                 (p', go(~visit, avoid, env', e));
               }),
          )
          |> rewrap
        | FixF(p, e, None) =>
          let (env', p') = in_pat(~visit, avoid, env, env, p);
          FixF(p', go(~visit, avoid, env', e), None) |> rewrap;
        // A theorem's name is in the theorem namespace and binds no variable
        | Theorem(p, e1, e2) =>
          Theorem(p, go(~visit, avoid, env, e1), go(~visit, avoid, env, e2))
          |> rewrap
        | Forall(pat, e) =>
          let (env', pat') = in_pat(~visit, avoid, env, env, pat);
          Forall(pat', go(~visit, avoid, env', e)) |> rewrap;
        | Module(items) =>
          Module(go_mod_items(~visit, avoid, env, items)) |> rewrap
        // Other cases: recurse
        | Constructor(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | DynamicErrorHole(_)
        | Deferral(_)
        | Atom(_)
        | ListLit(_)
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
        | Undefined => cont(e)
        };
      },
    exp,
  )

/* A pending item binds over the items after it, so it is renamed as any other
   binder is, but only if it would capture, as it is a name the module shows;
   the member keeps its label. An evaluated ModVal binds
   nothing: its binding step already substituted into the items that follow. */
and go_mod_items =
    (
      ~visit=unlimited,
      avoid: avoid,
      env: Environment.t(Exp.t),
      items: list(Mod.t),
    )
    : list(Mod.t) => {
  /* Avoid every name bound by any item here so renaming one binder neither
     collides with a later binder in the same pattern (`let (x, x') = …`) nor
     forces an unrelated later item to rename. */
  let avoid = {
    ...avoid,
    names: List.concat_map(items, ~f=Mod.bound_names) @ avoid.names,
  };
  /* The names free in the values put into the items. */
  let is_put_in = captured_by(avoid, env, lazy(Module(items) |> Exp.fresh));
  /* And what binders before were renamed to. */
  let renamed_to = ref(Set.empty((module String)));
  let renames = x => Set.mem(renamed_to^, x) || is_put_in(x);
  let binding =
      (env, item: Mod.t, p, e, unrenamed: (Pat.t, Exp.t) => Mod.term) => {
    let e = go(~visit, avoid, env, e);
    let (env', p') = in_pat(~visit, ~renames, avoid, env, env, p);
    renamed_to :=
      List.fold(Pat.bound_vars(p'), ~init=renamed_to^, ~f=(renamed_to, x') =>
        List.mem(Pat.bound_vars(p), x', ~equal=String.equal)
          ? renamed_to : Set.add(renamed_to, x')
      );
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
      {
        ...item,
        term,
      },
    );
  };
  let (_, rev_items) =
    List.fold(
      items,
      ~init=(env, []),
      ~f=((env, acc), item: Mod.t) => {
        visit();
        let (env', item') =
          switch (SugaredLet.desugar_item(item).term) {
          | ModLet(p, e)
          | ModRenamed(_, p, e) =>
            binding(env, item, p, e, (p, e) => ModLet(p, e))
          | ModuleMod(mp, e) =>
            let mp' =
              TermBase.MPat.map_term(
                ~f_exp=_ => go(~visit, avoid, env),
                ~f_typ=_ => in_typ(~visit, avoid, env),
                mp,
              );
            binding(env, item, MPat.to_pat(mp), e, (_, e) =>
              ModuleMod(mp', e)
            );
          | ModVal(x, e) => (
              env,
              {
                ...item,
                term: (ModVal(x, go(~visit, avoid, env, e)): Mod.term),
              },
            )
          | ModExp(e) => (
              env,
              {
                ...item,
                term: (ModExp(go(~visit, avoid, env, e)): Mod.term),
              },
            )
          | ModType(tp, ty) => (
              env,
              {
                ...item,
                term: (
                  ModType(tp, in_typ(~visit, avoid, env, ty)): Mod.term
                ),
              },
            )
          | MultiHole(_) => (
              env,
              TermBase.Mod.map_term(
                ~f_exp=_ => go(~visit, avoid, env),
                ~f_typ=_ => in_typ(~visit, avoid, env),
                item,
              ),
            )
          | Invalid(_)
          | EmptyHole => (env, item)
          };
        (env', [item', ...acc]);
      },
    );
  List.rev(rev_items);
}
/* The derivation terms that `drv` quotes by name, put in place of the names,
 * for the evaluator (in Transition) and the stepper alike. A name that the
 * environment does not have stays: for the stepper it can still be bound
 * further out. One that stands for a variable that can be quoted (`$y`) takes
 * the name of that: a renamed binder, or a variable without a definition, which
 * then is what is not found. One that stands for any other variable is not
 * found: that has no definition, and its name would look like a variable of the
 * derivation, or keep the quoted one, which the stepper may have renamed. */
and in_drv = (env: Environment.t(Exp.t), drv: Drv.Any.t): Drv.Any.t => {
  let rec unquoted = (d: Exp.t): DrvTermBase.unquoted =>
    switch (d.term) {
    | DrvQuote(drv, _) => Term(drv)
    | Var(y) =>
      String.is_prefix(y, ~prefix="$") ? Name(y) : NoTerm(AbbrNotFound)
    /* The evaluator has one around a variable without a definition. */
    | Closure(_, d) => unquoted(d)
    /* Such a variable keeps the annotation of the name. A derivation term does
       so only where it is not of that type. */
    | Asc(d, _) =>
      switch (unquoted(d)) {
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
}

// Updates a pattern to avoid variable capture
and in_pat =
    /* Which binders to rename: by default every one the environment lists. */
    (
      ~visit=unlimited,
      ~renames: option(Var.t => bool)=?,
      avoid: avoid,
      env_outer: Environment.t(Exp.t), // The environment outside the binding form, for ascribed types
      env_acc: Environment.t(Exp.t), // The environment being built up to avoid capture
      p: Pat.t,
    )
    : (Environment.t(Exp.t), Pat.t) => {
  visit();
  switch (p |> Pat.term_of) {
  // Variables: special case
  | Var(x) =>
    let (env, name) = bind_name(~renames?, avoid, env_acc, x);
    (env, String.equal(name, x) ? p : Pat.fresh(Var(name)));

  // Atomic forms
  | Atom(_) => (env_acc, p)
  | Wild => (env_acc, p)
  | Invalid(_) => (env_acc, p)
  | EmptyHole => (env_acc, p)
  | MultiHole(_) => (env_acc, p)
  | Qualified(e, l) => (
      env_acc,
      Pat.fresh(Qualified(in_exp(~visit, env_outer, e), l)),
    )
  | Constructor(_, _)
  | LabelLit(_) => (env_acc, p)

  // Containers: recurse one at a time
  | Parens(p1) =>
    let (env', p1') =
      in_pat(~visit, ~renames?, avoid, env_outer, env_acc, p1);
    (env', Parens(p1') |> Pat.fresh);
  | Projector(data, p1) =>
    let (env', p1') =
      in_pat(~visit, ~renames?, avoid, env_outer, env_acc, p1);
    (env', Projector(data, p1') |> Pat.fresh);
  | Tuple(l) =>
    let (env', l') =
      List.fold_map(
        l,
        ~init=env_acc,
        ~f=(env_acc, entry) => {
          let (env_new, p_new) =
            in_pat(
              ~visit,
              ~renames?,
              avoid,
              env_outer,
              env_acc,
              TupleEntry.value(entry),
            );
          (env_new, TupleEntry.map(_ => p_new, entry));
        },
      );
    (env', Tuple(l') |> Pat.fresh);
  | ListLit(l) =>
    let (env', l') =
      List.fold_map(
        l,
        ~init=env_acc,
        ~f=in_pat(~visit, ~renames?, avoid, env_outer),
      );
    (env', ListLit(l') |> Pat.fresh);
  | Cons(p1, p2) =>
    let (env', p1') =
      in_pat(~visit, ~renames?, avoid, env_outer, env_acc, p1);
    let (env'', p2') = in_pat(~visit, ~renames?, avoid, env_outer, env', p2);
    (env'', Cons(p1', p2') |> Pat.fresh);
  | TypeParams(_) => (env_acc, p)
  | Ap(p1, p2) =>
    let (env', p1') =
      in_pat(~visit, ~renames?, avoid, env_outer, env_acc, p1);
    let (env'', p2') = in_pat(~visit, ~renames?, avoid, env_outer, env', p2);
    (env'', Ap(p1', p2') |> Pat.fresh);
  | Asc(p1, t) =>
    let t' = in_typ(~visit, avoid, env_outer, t);
    let (env', p1') =
      in_pat(~visit, ~renames?, avoid, env_outer, env_acc, p1);
    (
      env',
      Asc(p1', t') |> Pat.fresh |> Pat.keep_inserted_cast(~original=p),
    );
  };
}

/* A written module path can change its root only by renaming. */
and in_typ =
    (~visit=unlimited, avoid: avoid, env: Environment.t(Exp.t), typ: Typ.t) =>
  Typ.map_values(
    ~bind=(env, x) => Environment.extend(env, (x, Exp.fresh(Var(x)))),
    ~root=
      (env, x) =>
        switch (Environment.lookup(env, x)) {
        | Some({ term: Var(y), _ }) => y
        | _ => x
        },
    ~expression=(env, e) => go(~visit, avoid, env, e),
    env,
    typ,
  );

exception Expansion_limit;

let in_exp_bounded = (~max_nodes, env, exp) => {
  let remaining = ref(max_nodes);
  let visit = () => {
    if (remaining^ <= 0) {
      raise(Expansion_limit);
    };
    remaining := remaining^ - 1;
  };
  try(Some(in_exp(~visit, env, exp))) {
  | Expansion_limit => None
  };
};

let in_exp = in_exp(~visit=unlimited);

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
    let free = Exp.free_vars(Module(items) |> Exp.fresh);
    let (mp, body) =
      if (List.mem(free, x, ~equal=String.equal)) {
        let (_, names, _) = names(body);
        let avoid = {
          names: free @ names,
          put_in: Set.empty((module String)),
        };
        let (env, renamed) =
          bind_name(~renames=_ => true, avoid, Environment.empty, x);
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
