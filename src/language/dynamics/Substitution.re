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
  - A binder is renamed whenever the environment lists its name, even
    when it would capture nothing.
  - A closure, or a FixF carrying an environment, inside the expression
    itself, rather than in a value put into it, is not looked into when
    listing names, so a binder above it can capture a name free in its
    environment (#3019).
 */

/* The names a renamed binder must not take, besides those the environment
 * lists: the ones free in the expression. */
type avoid = list(Var.t);

let rec in_exp = (env: Environment.t(Exp.t), exp: Exp.t) => {
  let free = Exp.free_vars(exp);
  go(free, prepare(env, free), exp);
}

/* As [in_exp], on the items of a module: the items after a binding that
   its value is substituted into. */
and in_mod_items =
    (env: Environment.t(Exp.t), items: list(Mod.t)): list(Mod.t) => {
  let free = Exp.free_vars(Module(items) |> Exp.fresh);
  go_mod_items(free, prepare(env, free), items);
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
and prepare = (env: Environment.t(Exp.t), free: list(Var.t)) => {
  let inserted =
    List.filter_map(free, ~f=y =>
      switch (Environment.lookup(env, y)) {
      | Some({ term: Var(x), _ }) when String.equal(x, y) => None
      | Some(v) => Some((y, in_exp(Environment.empty, v)))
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
        /* A quotation's body is closed (checked in the builtin context):
           there is nothing to substitute, and its code stays as written. */
        | Quote(_) => e
        | Unquote(_) => cont(e)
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
        | Closure(env, e) => in_exp(env, e) |> Exp.replace_all_ids
        | FixF(p, e, Some(env)) => in_exp(env, FixF(p, e, None) |> rewrap)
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
          let (env', p') = in_pat(avoid, env, env, p);
          Let(p', go(avoid, env, e1), go(avoid, env', e2)) |> rewrap;
        | Bind(p, e1, e2) =>
          let (env', p') = in_pat(avoid, env, env, p);
          Bind(p', go(avoid, env, e1), go(avoid, env', e2)) |> rewrap;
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

/* A pending item shadows the substitution for the items after it; it is not
   renamed, since its name is a member label. An evaluated ModVal does not
   shadow: its binding step already substituted into the items that follow. */
and go_mod_items =
    (avoid: avoid, env: Environment.t(Exp.t), items: list(Mod.t))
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
                term: (ModLet(p, go(avoid, env, e)): Mod.term),
              },
            )
          | ModuleMod(mp, e) => (
              List.fold(Mod.bound_names(item), ~init=env, ~f=shadow),
              {
                ...item,
                term: (ModuleMod(mp, go(avoid, env, e)): Mod.term),
              },
            )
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
    if (!listed(x)) {
      (env_acc |> Environment.extend(_, (x, Exp.fresh(Var(x)))), p);
    } else {
      let rec fresh = x =>
        listed(x) || List.mem(avoid, x, ~equal=String.equal)
          ? fresh(Var.next_name(x)) : x;
      let x' = fresh(Var.next_name(x));
      /* The renamed binder keeps its ids: a path root naming it (`x.T`)
         names it by its site, and in_typ renames the root along with it */
      let (_, rewrap) = Pat.unwrap(p);
      (
        env_acc
        |> Environment.extend(_, (x, Exp.fresh(Var(x'))))
        |> Environment.extend(_, (x', Exp.fresh(Var(x')))),
        rewrap(Var(x')),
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
    let (env', p1') = in_pat(avoid, env_outer, env_acc, p1);
    (env', Parens(p1') |> Pat.fresh);
  | Projector(data, p1) =>
    let (env', p1') = in_pat(avoid, env_outer, env_acc, p1);
    (env', Projector(data, p1') |> Pat.fresh);
  | Splice(p1) =>
    let (env', p1') = in_pat(avoid, env_outer, env_acc, p1);
    (env', Splice(p1') |> Pat.fresh);
  | Tuple(l) =>
    let (env', l') =
      List.fold_map(l, ~init=env_acc, ~f=in_pat(avoid, env_outer));
    (env', Tuple(l') |> Pat.fresh);
  | ListLit(l) =>
    let (env', l') =
      List.fold_map(l, ~init=env_acc, ~f=in_pat(avoid, env_outer));
    (env', ListLit(l') |> Pat.fresh);
  | Cons(p1, p2) =>
    let (env', p1') = in_pat(avoid, env_outer, env_acc, p1);
    let (env'', p2') = in_pat(avoid, env_outer, env', p2);
    (env'', Cons(p1', p2') |> Pat.fresh);
  | Ap(p1, p2) =>
    let (env', p1') = in_pat(avoid, env_outer, env_acc, p1);
    let (env'', p2') = in_pat(avoid, env_outer, env', p2);
    (env'', Ap(p1', p2') |> Pat.fresh);
  | TupLabel(p1, p2) =>
    let (env', p1') = in_pat(avoid, env_outer, env_acc, p1);
    let (env'', p2') = in_pat(avoid, env_outer, env', p2);
    (env'', TupLabel(p1', p2') |> Pat.fresh);
  | Asc(p1, t) =>
    let t' = in_typ(avoid, env_outer, t);
    let (env', p1') = in_pat(avoid, env_outer, env_acc, p1);
    (env', Asc(p1', t') |> Pat.fresh);
  };
}

/* The name in_pat renamed [x] to, if it did: the environment lists x as
   another variable */
and renamed = (env: Environment.t(Exp.t), x: Var.t): option(Var.t) =>
  switch (Environment.lookup(env, x)) {
  | Some({ term: Var(x'), _ }) when !String.equal(x, x') => Some(x')
  | Some(_)
  | None => None
  }

/* The label a type in a label's place names */
and label_name = (label: Typ.t): option(string) =>
  switch (label.term) {
  | Label(l) => Some(l)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Named(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Parens(_)
  | Projector(_)
  | Splice(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_)
  | TypeMember(_) => None
  }

/* Whether a member's type [ty] has the label [l] a longer path projects,
   as Typ.weak_head_normalize reads the projection: a signature's type
   member or a labeled tuple's entry; any other type has none, and the
   projection is unknown. A type whose head a context decides (a type
   variable, a projection, a recursive type, an extension) [`Depends]: the
   projection is left for statics to read. */
and projects =
    (ty: Typ.t, l: string)
    : [
        | `Has
        | `Lacks
        | `Depends
      ] =>
  switch (ty.term) {
  | Parens(ty) => projects(ty, l)
  | Prod(tys) => Option.is_some(Typ.project_type(tys, l)) ? `Has : `Lacks
  | Sig(s) =>
    Option.is_some(Sig.find_type_def(Typ.sig_members(s), l)) ? `Has : `Lacks
  | Var(_)
  | ProdProjection(_)
  | Rec(_)
  | ProdExtension(_)
  | TypeMember(_)
  | Projector(_)
  | Splice(_) => `Depends
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Named(_)
  | Arrow(_)
  | Sum(_)
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Poly(_)
  | ProofOf(_) => `Lacks
  }

/* What a path whose root names a binder [env] puts a value in for stands
   for, once that binder is gone: a module, whose items a longer path reads
   on through (a sub-module is a value item, as evaluation leaves it); a
   type, its type member's definition, which elaboration has already
   written out in full, so it mentions no other member, and which a longer
   path projects out of; or nothing, when the value has no such member or
   is no module, as statics then reads the path, unknown. The [last] label
   of the whole path names a type, and one before it a sub-module, else a
   type, as in statics (Typ.path_head). None when [env] puts no value in
   for the root: a binder in_pat renamed, one [env] lists as itself, or one
   [env] does not list. */
and inserted =
    (~last: bool, env: Environment.t(Exp.t), path: Typ.t)
    : option(
        [
          | `Module(list(Mod.t))
          | `Type(Typ.t)
          | `Gone
        ],
      ) =>
  switch (path.term) {
  | Var(y) =>
    switch (TyVar.site(y), Environment.lookup(env, TyVar.written(y))) {
    | (Some(Binder(_)), Some({ term: Var(_), _ }))
    | (Some(Binder(_)), None)
    | (Some(Builtin | Opened(_)) | None, _) => None
    | (Some(Binder(_)), Some(v)) =>
      switch (Exp.module_items(v)) {
      | Some(items) => Some(`Module(items))
      | None => Some(`Gone)
      }
    }
  | ProdProjection(prefix, label) =>
    switch (inserted(~last=false, env, prefix)) {
    | None => None
    | Some(`Gone) => Some(`Gone)
    | Some(`Type(ty)) =>
      switch (Option.map(label_name(label), ~f=projects(ty))) {
      | Some(`Lacks)
      | None => Some(`Gone)
      | Some(`Has | `Depends) =>
        Some(`Type(ProdProjection(ty, label) |> Typ.temp))
      }
    | Some(`Module(items)) =>
      switch (label_name(label)) {
      | None => Some(`Gone)
      | Some(l) =>
        switch (last ? None : sub_module(items, l)) {
        | Some(items) => Some(`Module(items))
        | None =>
          switch (member_type(items, l)) {
          | Some(ty) => Some(`Type(ty))
          | None => Some(`Gone)
          }
        }
      }
    }
  | Parens(path) => inserted(~last, env, path)
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Named(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Projector(_)
  | Splice(_)
  | Rec(_)
  | Poly(_)
  | ProofOf(_)
  | ProdExtension(_)
  | Sig(_)
  | TypeMember(_) => None
  }

/* The items of the newest sub-module of [items] named [label] */
and sub_module = (items: list(Mod.t), label: string): option(list(Mod.t)) =>
  List.fold(items, ~init=None, ~f=(found, item: Mod.t) =>
    switch (item.term) {
    | ModVal(x, v) when String.equal(x, label) => Exp.module_items(v)
    | ModVal(_)
    | ModLet(_)
    | ModType(_)
    | ModExp(_)
    | ModuleMod(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => found
    }
  )

/* The definition of the newest type member of [items] named [label] */
and member_type = (items: list(Mod.t), label: string): option(Typ.t) =>
  List.fold(items, ~init=None, ~f=(found, item: Mod.t) =>
    switch (item.term) {
    | ModType(tp, ty)
        when
          Option.equal(
            String.equal,
            Option.map(TPat.tyvar_of_utpat(tp), ~f=TyVar.written),
            Some(label),
          ) =>
      Some(ty)
    | ModType(_)
    | ModVal(_)
    | ModLet(_)
    | ModExp(_)
    | ModuleMod(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => found
    }
  )

and in_typ = (avoid: avoid, env: Environment.t(Exp.t), typ: Typ.t) =>
  Typ.map_term(
    ~f_exp=_ => go(avoid, env),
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
        | Named(_)
        | Arrow(_, _)
        | Sum(_)
        | Prod(_)
        | ExplicitNonlabel
        | Label(_)
        | TupLabel(_, _)
        | Parens(_)
        | Projector(_)
        | Splice(_)
        | Rec(_, _)
        | Poly(_, _)
        | ProdExtension(_, _)
        | ProofOf(_)
        | TypeMember(_)
        | DrvQuoteTy(_) => cont(t)
        /* A path's root names a value binder, by its site. One in_pat
           renamed away from capture (m to m') takes the new name too, so
           the path reads as rooted at the binder it names (`m'.T`), not
           at an outer `m`. Only roots: a type variable of the same name
           is another binding. */
        | ProdProjection(root, label) =>
          let (root_term, rewrap_root) = Typ.unwrap(root);
          /* A path into a value [env] puts in for its root (a call's
             argument, say) no longer has the binder it was rooted at: it
             is the member's type, or unknown when the value has no such
             member. */
          switch (inserted(~last=true, env, t)) {
          | Some(`Type(member)) => member
          | Some(`Module(_) | `Gone) => rewrap(Unknown(Internal))
          | None =>
            switch (root_term) {
            | Var(y) =>
              switch (renamed(env, TyVar.written(y))) {
              | Some(y') =>
                let y' =
                  switch (TyVar.site(y)) {
                  | Some(site) => TyVar.at(y', site)
                  | None => TyVar.of_written(y')
                  };
                cont(
                  ProdProjection(rewrap_root(Var(y')), label) |> rewrap,
                );
              | None => cont(t)
              }
            | Unknown(_)
            | Atom(_)
            | List(_)
            | Named(_)
            | Arrow(_, _)
            | Sum(_)
            | Prod(_)
            | ExplicitNonlabel
            | Label(_)
            | TupLabel(_, _)
            | Parens(_)
            | Projector(_)
            | Splice(_)
            | Rec(_, _)
            | Poly(_, _)
            | ProdProjection(_, _)
            | ProdExtension(_, _)
            | ProofOf(_)
            | DrvQuoteTy(_)
            | Sig(_)
            | TypeMember(_) => cont(t)
            }
          };
        // The item types only: the generic traversal would also visit the
        // item patterns
        | Sig(Open(items)) =>
          Sig(Open(List.map(~f=Sig.map_typ(in_typ(avoid, env)), items)))
          |> rewrap
        | Sig(Closed(items)) =>
          Sig(
            Closed(ClosedSig.map(Sig.map_typ(in_typ(avoid, env)), items)),
          )
          |> rewrap
        };
      },
    typ,
  );
