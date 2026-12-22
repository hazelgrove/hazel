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

 A constructor's name, and a builtin's, is open, but no substitution
 replaces it: each prints as its bare name, so a binder of that name
 (`module A`, `fun abs`) captures it once the term is read back by name.

 Substituting an environment into a term (Substitution.in_exp) replaces the
 term's open variables, and sealed names pass through. An entry `x ↦ x`
 replaces nothing. A closure is expanded with its own environment, and a
 fixpoint carrying one is unrolled under it. Then:

 - No name appears or disappears. The names free in the result, which has
   no closures, are the term's open names less those replaced, the names
   free in the values inserted, and the term's sealed names.
 - A binder is renamed only if its name is sealed beneath it or free in a
   value inserted beneath it: expanding closures and inserting values puts
   those names under the binder as plain syntax. The new name avoids every
   name free beneath the binder.

 An expression inside a type (`proof_of`) is read where the type stands:
 one in a pattern's ascription or in a function's argument type is outside
 that binder, and takes the values of the environment around it. The terms
 both see are elaborated, so their modules are already lowered to `let`s:
 neither treats a module item as a binder.

 `exp` sorts a term's free names: `vars` are its open variables, `fixed`
 its open names no substitution replaces (constructors and builtins),
 `sealed` its sealed names. */

module Names = Stdlib.Set.Make(String);

type t = {
  vars: Names.t,
  fixed: Names.t,
  sealed: Names.t,
};

let empty = {
  vars: Names.empty,
  fixed: Names.empty,
  sealed: Names.empty,
};

let union = (a: t, b: t): t => {
  vars: Names.union(a.vars, b.vars),
  fixed: Names.union(a.fixed, b.fixed),
  sealed: Names.union(a.sealed, b.sealed),
};

/* Every name free in the term, of either kind. */
let all = (names: t): Names.t =>
  Names.union(names.vars, Names.union(names.fixed, names.sealed));

/* The value `env` puts in place of `x`, if it replaces `x`: any value but `x`
   itself does, whatever its form. */
let replacement = (env: Environment.t(Exp.t), x: Var.t): option(Exp.t) =>
  switch (Environment.lookup(env, x)) {
  | Some({term: Var(y), _}) when String.equal(y, x) => None
  | found => found
  };

/* Terms' names keyed by physical identity, so a substitution reads a binder's
   body or an environment value from here instead of walking it again. */
module Memo =
  Stdlib.Hashtbl.Make({
    type t = Exp.t;
    let equal = phys_equal;
    let hash = Stdlib.Hashtbl.hash;
  });

/* Whether a type may hold an expression: a `proof_of`, a hole's pieces, a
   signature's items. Only such a type has names a substitution replaces,
   and most types say no without being walked. */
let rec may_hold_exp = (t: Typ.t): bool =>
  switch (Typ.term_of(t)) {
  | Unknown(Hole(MultiHole(_)))
  | ProofOf(_)
  | Sig(_)
  | DrvQuoteTy(_)
  | Projector(_) => true
  | Unknown(_)
  | Atom(_)
  | Var(_)
  | Label(_)
  | ExplicitNonlabel => false
  | List(t)
  | Parens(t) => may_hold_exp(t)
  | Rec(tp, t)
  | Poly(tp, t) =>
    switch (tp.term) {
    | MultiHole(_) => true
    | Var(_)
    | EmptyHole
    | Invalid(_) => may_hold_exp(t)
    }
  | Arrow(t1, t2)
  | TupLabel(t1, t2)
  | ProdProjection(t1, t2)
  | ProdExtension(t1, t2) => may_hold_exp(t1) || may_hold_exp(t2)
  | Prod(ts) => List.exists(ts, ~f=may_hold_exp)
  | Sum(variants) =>
    List.exists(
      variants,
      ~f=
        fun
        | ConstructorMap.Variant(_, _, None) => false
        | Variant(_, _, Some(t))
        | BadEntry(t) => may_hold_exp(t),
    )
  };

let rec exp = (~memo: option(Memo.t(t))=?, e: Exp.t): t =>
  switch (Option.bind(memo, ~f=memo => Memo.find_opt(memo, e))) {
  | Some(names) => names
  | None =>
    /* Names met directly, and the names of the parts below a binder or in
       a closure, combined once at the end. */
    let vars = ref([]);
    let fixed = ref([]);
    let parts = ref([]);
    let add = names => parts := [names, ...parts^];
    /* The names in a type's expressions. Only a type that may hold one
       is walked. */
    let in_typ = (t: Typ.t): t =>
      if (may_hold_exp(t)) {
        let found = ref(empty);
        let _ =
          Typ.map_term(
            ~f_exp=
              (_, e) => {
                found := union(found^, exp(~memo?, e));
                e;
              },
            t,
          );
        found^;
      } else {
        empty;
      };
    /* The names in the types a pattern is ascribed
       (`h : proof_of n > k end`), which its own binders don't bind: the
       types Substitution.in_pat puts values in, and no others (not an
       application's head, a field's label or a hole's pieces). */
    let rec ascribed = (p: Pat.t): t =>
      switch (Pat.term_of(p)) {
      | Var(_)
      | Atom(_)
      | Wild
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | Constructor(_)
      | ExplicitNonlabel
      | Label(_) => empty
      | Parens(p)
      | Projector(_, p)
      | Ap(_, p)
      | TupLabel(_, p) => ascribed(p)
      | Tuple(ps)
      | ListLit(ps) =>
        List.fold(ps, ~init=empty, ~f=(names, p) =>
          switch (ascribed(p)) {
          | found when phys_equal(found, empty) => names
          | found => union(names, found)
          }
        )
      | Cons(p1, p2) => union(ascribed(p1), ascribed(p2))
      | Asc(p, t) => union(ascribed(p), in_typ(t))
      };
    let under = (p: Pat.t, body: Exp.t) => {
      let names = exp(~memo?, body);
      union(
        ascribed(p),
        {
          ...names,
          vars:
            List.fold(
              ~f=(vars, x) => Names.remove(x, vars),
              ~init=names.vars,
              Pat.bound_vars(p),
            ),
        },
      );
    };
    let _ =
      Exp.map_term(
        ~f_exp=
          (cont, e) =>
            switch (Exp.term_of(e)) {
            | Var(x) =>
              vars := [x, ...vars^];
              e;
            | Constructor(name, _)
            | BuiltinFun(name) =>
              fixed := [name, ...fixed^];
              e;
            | Fun(p, body, t, _) =>
              Option.iter(~f=t => add(in_typ(t)), t);
              add(under(p, body));
              e;
            | Forall(p, body)
            | FixF(p, body, None) =>
              add(under(p, body));
              e;
            | Let(p, def, body)
            | Theorem(p, def, body) =>
              add(exp(~memo?, def));
              add(under(p, body));
              e;
            | Match(scrut, rules) =>
              add(exp(~memo?, scrut));
              List.iter(~f=((p, body)) => add(under(p, body)), rules);
              e;
            | Closure(env, body) =>
              add(seal(~memo?, env, exp(~memo?, body)));
              e;
            | FixF(p, body, Some(env)) =>
              add(seal(~memo?, env, under(p, body)));
              e;
            | Invalid(_)
            | EmptyHole
            | Deferral(_)
            | Undefined
            | Atom(_)
            | Label(_)
            | ExplicitNonlabel
            | LivelitName(_) => e
            /* a hole's pieces are substituted into, as any operands are
               (`x !!! 1`) */
            | MultiHole(_)
            | DynamicErrorHole(_)
            | DrvQuote(_)
            | ListLit(_)
            | TypFun(_)
            | Tuple(_)
            | TupLabel(_)
            | Dot(_)
            | ProofObject(_)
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
            | TupleExtension(_)
            | Asc(_)
            | Module(_)
            | ModuleExp(_) => cont(e)
            },
        e,
      );
    let names =
      List.fold(
        ~f=union,
        ~init={
          vars: Names.of_list(vars^),
          fixed: Names.of_list(fixed^),
          sealed: Names.empty,
        },
        parts^,
      );
    Option.iter(~f=memo => Memo.add(memo, e, names), memo);
    names;
  }

/* The names of a closure with environment `env` around a body with names
   `inner`: everything free inside is sealed outside. */
and seal =
    (~memo: option(Memo.t(t))=?, env: Environment.t(Exp.t), inner: t): t => {
  ...empty,
  sealed:
    Names.fold(
      (x, sealed) =>
        switch (replacement(env, x)) {
        | Some(value) => Names.union(all(exp(~memo?, value)), sealed)
        | None => Names.add(x, sealed)
        },
      inner.vars,
      Names.union(inner.fixed, inner.sealed),
    ),
};
