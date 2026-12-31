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

/* The names a renamed binder must not take, besides those the environment
 * lists: the ones free in the expression. */
type avoid = {
  names: list(Var.t),
  /* Keep closures intact while substituting a livelit definition. */
  keep_functions: bool,
};

/* A closure's body that is a function, under parentheses and ascriptions. */
let rec is_function = (e: Exp.t): bool =>
  switch (e.term) {
  | Parens(inner)
  | Asc(inner, _) => is_function(inner)
  | Fun(_)
  | TypFun(_)
  | FixF(_) => true
  /* Every other form is listed, so that a new function-like one must be
     decided here. */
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
  | Tuple(_)
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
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
  | Projector(_)
  | Splice(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Module(_)
  | ModuleExp(_) => false
  };

let rec substitute = (~keep_functions, env: Environment.t(Exp.t), exp: Exp.t) => {
  let free = Exp.free_vars(exp);
  go(
    {
      names: free,
      keep_functions,
    },
    prepare(~keep_functions, env, free),
    exp,
  );
}

/* As [in_exp], on the items of a module: the items after a binding that
   its value is substituted into. */
and in_mod_items =
    (env: Environment.t(Exp.t), items: list(Mod.t)): list(Mod.t) => {
  let free = Exp.free_vars(Module(items) |> Exp.fresh);
  go_mod_items(
    {
      names: free,
      keep_functions: false,
    },
    prepare(~keep_functions=false, env, free),
    items,
  );
}

/* `env` ready for `go` on an expression whose free names are `free`: each
 * value it puts in the expression is normalised once, here, so `go`
 * inserts it as it is, and each name v free in such a value is listed as
 * v ↦ v, unless `env` already lists it. Normalising a value again at each
 * insertion would take time exponential in the depth of a chain of
 * closures. Only free names are looked up: `go` never inserts the value of
 * a name a binder in the expression shadows, so normalising it would be
 * wasted, and exponential again when such values shadow names in turn.
 * (`Exp.free_vars` can list a bound name as free, which only costs time.) */
and prepare =
    (~keep_functions, env: Environment.t(Exp.t), free: list(Var.t)) => {
  let inserted =
    List.filter_map(free, ~f=y =>
      switch (Environment.lookup(env, y)) {
      | Some({ term: Var(x), _ }) when String.equal(x, y) => None
      | Some(v) =>
        Some((y, substitute(~keep_functions, Environment.empty, v)))
      | None => None
      }
    );
  List.concat_map(inserted, ~f=((_, v)) => Exp.free_vars(v))
  |> List.filter(~f=x => Option.is_none(Environment.lookup(env, x)))
  |> List.dedup_and_sort(~compare=String.compare)
  |> List.fold(~init=Environment.add_bindings(env, inserted), ~f=(env, x) =>
       Environment.extend(env, (x, Exp.fresh(Var(x))))
     );
}

and go = (avoid: avoid, env: Environment.t(Exp.t), exp: Exp.t) =>
  Exp.map_term(
    ~f_typ=_ => in_typ(avoid, env),
    ~f_exp=
      (cont, e) => {
        let (term, rewrap) = Exp.unwrap(e);
        switch (term) {
        // Variables: lookup if bound. `prepare` (or `in_pat`, for a
        // binder) has already normalised the value.
        | Var(x) =>
          switch (Environment.lookup(env, x)) {
          | Some({ term: Var(y), _ }) when String.equal(y, x) => e
          /* Each copy gets its own ids. `prepare` has already expanded the
             value's closures, so re-iding here reaches what they held
             (#2493/F31) */
          | Some(e) => Exp.replace_all_ids(e)
          | None => e
          }

        // Forms with environments: look up in new environment
        /* A closure can be expanded at several places, as a value used twice
           is; each expansion gets its own ids, as a substituted variable's
           copy does, so binders stay distinct (#2493/F32) */
        | Closure(_, body) when avoid.keep_functions && is_function(body) => e
        | FixF(_, _, Some(_)) when avoid.keep_functions => e
        | Closure(env, e) =>
          substitute(~keep_functions=avoid.keep_functions, env, e)
          |> Exp.replace_all_ids
        | FixF(p, e, Some(env)) =>
          substitute(
            ~keep_functions=avoid.keep_functions,
            env,
            FixF(p, e, None) |> rewrap,
          )
        | Fun(p, e, t, n) =>
          let t' = Option.map(~f=in_typ(avoid, env), t);
          let (env', p') = in_pat(avoid, env, env, p);
          Fun(p', go(avoid, env', e), t', n) |> rewrap;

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
          let (env', p') = in_pat(avoid, env, env, p);
          Let(p', go(avoid, env, e1), go(avoid, env', e2)) |> rewrap;
        | Match(e, cases) =>
          Match(
            go(avoid, env, e),
            cases
            |> List.map(~f=((p, e)) => {
                 let (env', p') = in_pat(avoid, env, env, p);
                 (p', go(avoid, env', e));
               }),
          )
          |> rewrap
        | FixF(p, e, None) =>
          let (env', p') = in_pat(avoid, env, env, p);
          FixF(p', go(avoid, env', e), None) |> rewrap;
        | Theorem(p, e1, e2) =>
          let (env', p') = in_pat(avoid, env, env, p);
          Theorem(p', go(avoid, env, e1), go(avoid, env', e2)) |> rewrap;
        | Forall(pat, e) =>
          let (env', pat') = in_pat(avoid, env, env, pat);
          Forall(pat', go(avoid, env', e)) |> rewrap;
        | Module(items) => Module(go_mod_items(avoid, env, items)) |> rewrap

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
        | Splice(_)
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

/* A pending item binds over the items after it, so it is renamed as any other
   binder is, but only if it would capture, as it is a name the module shows;
   the member keeps its label. An evaluated ModVal binds
   nothing: its binding step already substituted into the items that follow. */
and go_mod_items =
    (avoid: avoid, env: Environment.t(Exp.t), items: list(Mod.t))
    : list(Mod.t) => {
  /* Avoid every name bound by any item here so renaming one binder neither
     collides with a later binder in the same pattern (`let (x, x') = …`) nor
     forces an unrelated later item to rename. */
  let avoid = {
    ...avoid,
    names: List.concat_map(items, ~f=Mod.bound_names) @ avoid.names,
  };
  /* The names free in the values put into the items. */
  let captured =
    ref(
      Exp.free_vars(Module(items) |> Exp.fresh)
      |> List.concat_map(~f=y =>
           switch (Environment.lookup(env, y)) {
           | Some({ term: Var(x), _ }) when String.equal(x, y) => []
           | Some(v) => Exp.free_vars(v)
           | None => []
           }
         )
      |> Set.of_list((module String)),
    );
  let binding =
      (env, item: Mod.t, p, e, unrenamed: (Pat.t, Exp.t) => Mod.term) => {
    let e = go(avoid, env, e);
    let (env', p') =
      in_pat(~renames=Set.mem(captured^), avoid, env, env, p);
    captured :=
      List.fold(Pat.bound_vars(p'), ~init=captured^, ~f=(captured, x') =>
        List.mem(Pat.bound_vars(p), x', ~equal=String.equal)
          ? captured : Set.add(captured, x')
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
        let (env', item') =
          switch (item.term) {
          | ModLet(p, e)
          | ModRenamed(_, p, e) =>
            binding(env, item, p, e, (p, e) => ModLet(p, e))
          | ModuleMod(mp, e) =>
            let mp' =
              TermBase.MPat.map_term(
                ~f_exp=_ => go(avoid, env),
                ~f_typ=_ => in_typ(avoid, env),
                mp,
              );
            binding(env, item, MPat.to_pat(mp), e, (_, e) =>
              ModuleMod(mp', e)
            );
          | ModVal(x, e) => (
              env,
              {
                ...item,
                term: (ModVal(x, go(avoid, env, e)): Mod.term),
              },
            )
          | ModExp(e) => (
              env,
              {
                ...item,
                term: (ModExp(go(avoid, env, e)): Mod.term),
              },
            )
          | ModType(tp, ty) => (
              env,
              {
                ...item,
                term: (ModType(tp, in_typ(avoid, env, ty)): Mod.term),
              },
            )
          | MultiHole(_) => (
              env,
              TermBase.Mod.map_term(
                ~f_exp=_ => go(avoid, env),
                ~f_typ=_ => in_typ(avoid, env),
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

// Updates a pattern to avoid variable capture
and in_pat =
    /* Which binders to rename: by default every one the environment lists. */
    (
      ~renames: option(Var.t => bool)=?,
      avoid: avoid,
      env_outer: Environment.t(Exp.t), // The environment outside the binding form, used in ProofOfs
      env_acc: Environment.t(Exp.t), // The environment being built up to avoid capture
      p: Pat.t,
    )
    : (Environment.t(Exp.t), Pat.t) => {
  switch (p |> Pat.term_of) {
  // Variables: special case
  | Var(x) =>
    let listed = x => Option.is_some(Environment.lookup(env_acc, x));
    if (!Option.value(renames, ~default=listed, x)) {
      (env_acc |> Environment.extend(_, (x, Exp.fresh(Var(x)))), p);
    } else {
      let rec fresh = x =>
        listed(x) || List.mem(avoid.names, x, ~equal=String.equal)
          ? fresh(Var.next_name(x)) : x;
      let x' = fresh(Var.next_name(x));
      (
        env_acc
        |> Environment.extend(_, (x, Exp.fresh(Var(x'))))
        |> Environment.extend(_, (x', Exp.fresh(Var(x')))),
        Pat.fresh(Var(x')),
      );
    };

  // Atomic forms
  | Atom(_) => (env_acc, p)
  | Wild => (env_acc, p)
  | Invalid(_) => (env_acc, p)
  | EmptyHole => (env_acc, p)
  | MultiHole(_) => (env_acc, p)
  | Constructor(_, _) => (env_acc, p)
  | LabelLit(_) => (env_acc, p)

  // Containers: recurse one at a time
  | Parens(p1) =>
    let (env', p1') = in_pat(~renames?, avoid, env_outer, env_acc, p1);
    (env', Parens(p1') |> Pat.fresh);
  | Projector(data, p1) =>
    let (env', p1') = in_pat(~renames?, avoid, env_outer, env_acc, p1);
    (env', Projector(data, p1') |> Pat.fresh);
  | Splice(p1) =>
    let (env', p1') = in_pat(~renames?, avoid, env_outer, env_acc, p1);
    (env', Splice(p1') |> Pat.fresh);
  | Tuple(l) =>
    let (env', l') =
      List.fold_map(
        l,
        ~init=env_acc,
        ~f=(env_acc, entry) => {
          let (env_new, p_new) =
            in_pat(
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
        ~f=in_pat(~renames?, avoid, env_outer),
      );
    (env', ListLit(l') |> Pat.fresh);
  | Cons(p1, p2) =>
    let (env', p1') = in_pat(~renames?, avoid, env_outer, env_acc, p1);
    let (env'', p2') = in_pat(~renames?, avoid, env_outer, env', p2);
    (env'', Cons(p1', p2') |> Pat.fresh);
  | Ap(p1, p2) =>
    let (env', p1') = in_pat(~renames?, avoid, env_outer, env_acc, p1);
    let (env'', p2') = in_pat(~renames?, avoid, env_outer, env', p2);
    (env'', Ap(p1', p2') |> Pat.fresh);
  | Asc(p1, t) =>
    let t' = in_typ(avoid, env_outer, t);
    let (env', p1') = in_pat(~renames?, avoid, env_outer, env_acc, p1);
    (env', Asc(p1', t') |> Pat.fresh);
  };
}

/* Elaboration wrote each type out (Statics.embedded_typ), so a type mentions no
   value, but for a proof's expression. The only patterns outside one are those
   of a signature's items, which name its members and bind nothing here. */
and in_typ = (avoid: avoid, env: Environment.t(Exp.t), typ: Typ.t) =>
  Typ.map_term(~f_exp=_ => go(avoid, env), typ);

let in_exp = substitute(~keep_functions=false);

/* As [in_exp], but a function's closure is left a closure. Substituting
   its environment into it copies the code of every function it reaches,
   once for each path there: a value holding functions defined after many
   others, as a livelit's definition does, grows by as much. */
let in_exp_keeping_functions = substitute(~keep_functions=true);
