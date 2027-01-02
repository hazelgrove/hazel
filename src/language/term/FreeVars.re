/*

  _____ ____  _____ _____ __     __    _     ____   ____
 |  ___|  _ \| ____| ____|\ \   / /   / \   |  _ \ / ___|
 | |_  | |_) |  _| |  _|   \ \ / /   / _ \  | |_) |\___ \
 |  _| |  _ <| |___| |___   \ V /   / ___ \ |  _ <  ___) |
 |_|   |_| \_\_____|_____|   \_/   /_/   \_\|_| \_\|____/


 Capture avoidance: the rules FreeVars and Substitution both follow.

 A closure, `Closure(env, body)` or a fixpoint carrying its environment
 `FixF(p, body, Some(env))`, is a scope barrier: inside it only `env`
 applies. No binder around it binds a name inside it, and no outer
 substitution replaces one. So a name free in a term is of one of two kinds:

 - open: an enclosing binder can bind it, and a substitution can replace it;
 - sealed: it is free inside a closure (free in the body and not bound by
   the closure's environment, free in an environment value the body uses,
   or sealed further in), so nothing outside the closure reaches it. Sealed
   is sealed: nesting needs no levels.

 A written module path inside a type (`m.T`) has a value name `m` as its
 root: an enclosing binder binds it, and a renaming (`m ↦ m'`) renames it,
 while a non-variable substitution leaves the root name alone.

 A constructor's name, and a builtin's, is open, but no substitution
 replaces it: each prints as its bare name, so a binder of that name
 (`module A`, `fun abs`) captures it once the term is read back by name.

 Substituting an environment into a term (Substitution.in_exp) replaces the
 term's open variables, renames path roots mapped to variables, and sealed
 names pass through. An entry `x ↦ x` replaces nothing. A closure is
 expanded with its own environment, and a fixpoint carrying one is unrolled
 under it. Then:

 - No name appears or disappears. The names free in the result, which has
   no closures, are the term's open names less those replaced, the names
   free in the values inserted, its path roots (renamed where mapped to a
   variable), and the term's sealed names.
 - A binder is renamed only if its name is sealed beneath it or free in a
   value inserted beneath it: expanding closures and inserting values puts
   those names under the binder as plain syntax. A `let` or `module` whose
   definition is a function reads back as recursive, so its definition is
   beneath its binder too. If substitution makes it recursive, even an
   existing free use in the definition can be captured. A fresh name
   avoids every name free beneath the binder.

 An expression inside a type hole or inside a pattern (`Asc`,
 `MultiHole`, `Ap` head) is read where the pattern stands: outside that
 binder, taking the values of the environment around it. Module items scope
 sequentially over the items that follow, except an evaluated `ModVal`, whose
 value was already substituted into them.

 `exp` sorts a term's free names: `vars` are its open variables (including
 quoted names in `DrvQuote`), `roots` its open module-path roots in types,
 `fixed` its open names no substitution replaces (constructors and builtins),
 `sealed` its sealed names. */

module Names = Stdlib.Set.Make(String);

/* Which names can enter the scope of a signature's fixed labels. */
type source =
  | PathRoot
  | Variable
  | Sealed;
type guarded = {
  name: Var.t,
  members: list(Var.t),
  source,
};

type t = {
  vars: Names.t,
  roots: Names.t,
  guarded: list(guarded),
  fixed: Names.t,
  sealed: Names.t,
};

let empty = {
  vars: Names.empty,
  roots: Names.empty,
  guarded: [],
  fixed: Names.empty,
  sealed: Names.empty,
};

let union = (a: t, b: t): t => {
  vars: Names.union(a.vars, b.vars),
  guarded: a.guarded @ b.guarded,
  roots: Names.union(a.roots, b.roots),
  fixed: Names.union(a.fixed, b.fixed),
  sealed: Names.union(a.sealed, b.sealed),
};

/* Every name free in the term, of any kind. */
let all = (names: t): Names.t =>
  Names.union(
    names.vars,
    Names.union(names.roots, Names.union(names.fixed, names.sealed)),
  );

/* The value `env` puts in place of `x`, if it replaces `x`: any value but `x`
   itself does, whatever its form. */
let replacement = (env: Environment.t(Exp.t), x: Var.t): option(Exp.t) =>
  switch (Environment.lookup(env, x)) {
  | Some({ term: Var(y), _ }) when String.equal(y, x) => None
  | found => found
  };

/* A path only takes a name, even when a closure supplies it. */
let root = (env, x) => {
  let rec closed = (value: Exp.t) =>
    switch (value.term) {
    | Var(y) => y
    | Closure(inner, { term: Var(y), _ }) =>
      Option.value_map(Environment.lookup(inner, y), ~default=y, ~f=closed)
    | Closure(_, e) => closed(e)
    /* Every other value keeps its outer form. */
    | _ => x
    };
  Option.value_map(replacement(env, x), ~default=x, ~f=closed);
};

let members = names => List.concat_map(names.guarded, ~f=occ => occ.members);

/* The memo is local to one substitution and keys terms by physical identity. */
module Memo =
  Stdlib.Hashtbl.Make({
    type t = Exp.t;
    let equal = phys_equal;
    let hash = Stdlib.Hashtbl.hash;
  });

/* The order in which captured values finish is also a substitution
   order. Save it during the name walk, before aliases or fresh ids. */
type memo = {
  names: Memo.t(t),
  mutable captured: list(Exp.t),
};

let create_memo = () => {
  names: Memo.create(16),
  captured: [],
};

let take_captured = memo => {
  let values = memo.captured;
  memo.captured = [];
  List.rev(values);
};

type work =
  | Read(Exp.t)
  | Seal(Exp.t, Names.t);

let remove_vars = (bound: list(Var.t), names: t): t => {
  let drop = set =>
    List.fold(~f=(acc, x) => Names.remove(x, acc), ~init=set, bound);
  {
    ...names,
    vars: drop(names.vars),
    roots: drop(names.roots),
    guarded:
      List.filter(names.guarded, ~f=occ =>
        switch (occ.source) {
        | Sealed => true
        | Variable
        | PathRoot => !List.mem(bound, occ.name, ~equal=String.equal)
        }
      ),
  };
};

let rec exp = (~memo: memo, e: Exp.t): t => {
  let find = e => Memo.find_opt(memo.names, e);
  let save = (e, names) => {
    Memo.replace(memo.names, e, names);
    names;
  };
  /* Save every suffix for substitution, including the ones between
     binders. Only the body sees the names bound by a line. */
  let finish = (line: Exp.t, after) => {
    let binding = (piece, p, def) =>
      union(
        inside(~memo, piece),
        union(exp(~memo, def), remove_vars(Pat.bound_vars(p), after)),
      );
    let names =
      switch (line.term) {
      | Let(p, def, _) =>
        let (p, def) = SugaredLet.desugar(p, def);
        binding(Pat(p), p, def);
      | ModuleExp(mp, def, _) =>
        let (mp, def) = SugaredLet.desugar_module(mp, def);
        binding(MPat(mp), MPat.to_pat(mp), def);
      | Theorem(h, def, _) =>
        union(inside(~memo, Hyp(h)), union(exp(~memo, def), after))
      | TyAlias(tp, ty, _) =>
        union(inside(~memo, TPat(tp)), union(in_typ(~memo, ty), after))
      | Use(ty, _) => union(in_typ(~memo, ty), after)
      | Seq(first, _)
      | Filter(Filter({ pat: first, _ }), _) =>
        union(exp(~memo, first), after)
      /* Grammar.program_body selects just these lines. */
      | _ => assert(false)
      };
    save(line, names);
  };
  let leaf = e => {
    /* Names met directly, and the names of the parts below a binder or in
       a closure, combined once at the end. */
    let vars = ref([]);
    let fixed = ref([]);
    let parts = ref([]);
    let add = names => parts := [names, ...parts^];
    let _ =
      Exp.map_term(
        ~f_typ=
          (_cont, t) => {
            add(in_typ(~memo, t));
            t;
          },
        ~f_rul=
          (_cont, r) => {
            add(in_rul(~memo, r));
            r;
          },
        ~f_exp=
          (cont, e) =>
            switch (Exp.term_of(e)) {
            | Var(x) =>
              vars := [x, ...vars^];
              e;
            | DrvQuote(drv, _) =>
              List.iter(DrvTermBase.Any.quoted_names(drv), ~f=x =>
                vars := [x, ...vars^]
              );
              e;
            | Constructor(name, _)
            | BuiltinFun(name) =>
              fixed := [name, ...fixed^];
              e;
            | Fun(p, body, t, _) =>
              Option.iter(~f=t => add(in_typ(~memo, t)), t);
              add(under(~memo, p, body));
              e;
            | Forall(p, body)
            | FixF(p, body, None) =>
              add(under(~memo, p, body));
              e;
            | Let(_)
            | ModuleExp(_)
            | Theorem(_)
            | TyAlias(_)
            | Use(_)
            | Seq(_)
            | Filter(Filter(_), _) =>
              add(exp(~memo, e));
              e;
            | Match(scrut, rules) =>
              collect_cases(~memo, ~add, scrut, rules);
              e;
            | Module(items) =>
              let (names, _) = mod_items_suffixes(~memo, items);
              add(names);
              e;
            | Closure(_)
            | FixF(_, _, Some(_)) =>
              add(seal(~memo, e));
              e;
            | Invalid(_)
            | EmptyHole
            | Deferral(_)
            | Undefined
            | Atom(_)
            | LabelLit(_)
            | LivelitName(_) => e
            /* a hole's pieces are substituted into, as any operands are
               (`x !!! 1`); types with no expressions or module paths are
               skipped by Typ.map_values without walking them. */
            | MultiHole(_)
            | DynamicErrorHole(_)
            | ListLit(_)
            | TypFun(_)
            | Tuple(_)
            | Dot(_)
            | Ap(_)
            | TypAp(_)
            | DeferredAp(_)
            | If(_)
            | Test(_)
            | HintedTest(_)
            | Filter(Residue(_), _)
            | Parens(_)
            | Projector(_)
            | Cons(_)
            | ListConcat(_)
            | UnOp(_)
            | BinOp(_)
            | TupleExtension(_)
            | Asc(_) => cont(e)
            },
        e,
      );
    let names =
      List.fold(
        ~f=union,
        ~init={
          vars: Names.of_list(vars^),
          roots: Names.empty,
          guarded: [],
          fixed: Names.of_list(fixed^),
          sealed: Names.empty,
        },
        parts^,
      );
    save(e, names);
  };
  Grammar.fold_program(
    ~body_of=Grammar.program_body,
    ~find,
    ~enter=Fn.id,
    ~leaf,
    ~finish,
    e,
  );
}

and collect_cases = (~memo: memo, ~add, scrut, rules) => {
  add(exp(~memo, scrut));
  List.iter(rules, ~f=((p, body)) => add(under(~memo, p, body)));
}

and in_rul = (~memo: memo, r: Rul.t): t => {
  let found = ref(empty);
  let add = names => found := union(found^, names);
  let _ =
    TermBase.Rul.map_term(
      ~f_rul=
        (cont, r) =>
          switch (r.term) {
          | Rules(scrut, rules) =>
            collect_cases(~memo, ~add, scrut, rules);
            r;
          | Invalid(_) => r
          | MultiHole(_) => cont(r)
          },
      ~f_typ=
        (_, t) => {
          add(in_typ(~memo, t));
          t;
        },
      ~f_exp=
        (_, e) => {
          add(exp(~memo, e));
          e;
        },
      r,
    );
  found^;
}

/* The names in a type's expressions and module-path roots. Typ.map_values
   skips types that hold neither without walking them. */
and in_typ = (~memo: memo, t: Typ.t): t => {
  let found = ref(empty);
  let note = (members, names) => {
    let names = remove_vars(members, names);
    let guarded =
      if (List.is_empty(members)) {
        names.guarded;
      } else {
        let add = (source, set, acc) =>
          Names.fold(
            (name, acc) =>
              [
                {
                  name,
                  members,
                  source,
                },
                ...acc,
              ],
            set,
            acc,
          );
        add(
          PathRoot,
          names.roots,
          add(
            Variable,
            names.vars,
            add(Sealed, names.sealed, names.guarded),
          ),
        );
      };
    found :=
      union(
        found^,
        {
          ...names,
          guarded,
        },
      );
  };
  let _ =
    Typ.map_values(
      ~rule=
        (bound, _, r) => {
          note(bound, in_rul(~memo, r));
          r;
        },
      ~bind=(bound, x) => [x, ...bound],
      ~root=
        (bound, x) => {
          note(
            bound,
            {
              ...empty,
              roots: Names.singleton(x),
            },
          );
          x;
        },
      ~expression=
        (bound, e) => {
          note(bound, exp(~memo, e));
          e;
        },
      [],
      t,
    );
  found^;
}

/* A pattern, a module name and an item's definition all see the
   surrounding scope. Their binders affect only what follows. */
and inside = (~memo: memo, piece: TermBase.Any.t): t => {
  let found = ref(empty);
  let collect = (names, node) => {
    found := union(found^, names);
    node;
  };
  let _ =
    TermBase.Any.map_term(
      ~f_rul=(_, r) => collect(in_rul(~memo, r), r),
      ~f_typ=(_, t) => collect(in_typ(~memo, t), t),
      ~f_exp=(_, e) => collect(exp(~memo, e), e),
      piece,
    );
  found^;
}

and under = (~memo: memo, p: Pat.t, body: Exp.t): t =>
  union(
    inside(~memo, Pat(p)),
    remove_vars(Pat.bound_vars(p), exp(~memo, body)),
  )

and mod_items_suffixes = (~memo: memo, items: list(Mod.t)): (t, list(t)) => {
  /* Single right-to-left pass: computes both the total free names of `items`
     and the free names of the suffix strictly after each item. */
  List.fold_right(
    items,
    ~init=(empty, []),
    ~f=(item, (after, suffixes)) => {
      let item = SugaredLet.desugar_item(item);
      let here = inside(~memo, Mod(item));
      let bound =
        Option.value_map(Mod.binder(item), ~default=[], ~f=Pat.bound_vars);
      let total = union(here, remove_vars(bound, after));
      (total, [after, ...suffixes]);
    },
  );
}

/* A closure seals only the values its body actually reads. Suspend it
   while those values are open. A fixpoint binds itself before lookup. */
and seal = (~memo, closure) => {
  let children = (env, inner, pending) => {
    let sealed =
      Names.fold(
        (x, sealed) => Names.add(root(env, x), sealed),
        inner.roots,
        Names.union(inner.fixed, inner.sealed),
      );
    Names.fold(
      (x, (sealed, pending)) =>
        switch (replacement(env, x)) {
        | Some(value) => (sealed, [Read(value), ...pending])
        | None => (Names.add(x, sealed), pending)
        },
      inner.vars,
      (sealed, pending),
    );
  };
  let rec collect = ((sealed, pending)) =>
    switch (pending) {
    | [] => {
        ...empty,
        sealed,
      }
    | [Read(value), ...rest] =>
      let resume = names => (Names.union(sealed, all(names)), rest);
      let next =
        switch (Memo.find_opt(memo.names, value)) {
        | Some(names) => resume(names)
        | None =>
          switch (value.term) {
          | Closure(env, body) =>
            children(env, exp(~memo, body), [Seal(value, sealed), ...rest])
          | FixF(p, body, Some(env)) =>
            children(
              env,
              under(~memo, p, body),
              [Seal(value, sealed), ...rest],
            )
          /* No other value closes over an environment of its own. */
          | _ => resume(exp(~memo, value))
          }
        };
      collect(next);
    | [Seal(value, outer), ...rest] =>
      /* The enclosing exp saves its own result. Only environment
         replacements need to be normalized ahead of their users. */
      if (!phys_equal(value, closure)) {
        Memo.add(
          memo.names,
          value,
          {
            ...empty,
            sealed,
          },
        );
        memo.captured = [value, ...memo.captured];
      };
      collect((Names.union(sealed, outer), rest));
    };
  collect((Names.empty, [Read(closure)]));
};

let exp = (~memo=create_memo(), e) => exp(~memo, e);
let mod_items_suffixes = (~memo=create_memo(), items) =>
  mod_items_suffixes(~memo, items);
