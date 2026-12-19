open Util;

module SSet = Stdlib.Set.Make(Stdlib.String);

/* Evaluation results keep the closure representation.

   A function value in a result is a closure: its body is the function's own
   syntax and its environment binds the body's free names. Environments are
   shared, both between closures and across the worker boundary (Marshal
   keeps sharing), so a result is as big as the program's real environment
   however often its functions call each other. Substituting environments
   into the result instead copied every callee into every call site at
   every level of calls (2^n copies for a chain of n functions that each
   call the previous one twice).

   This module reads closures. `close` prints a result as a closed term that
   binds each shared environment entry once:

     let f0 = fun x -> x + 1 in
     let f1 = fun x -> f0(f0(x)) in
     fun n -> f1(n)

   The result view (ResultDisplay in haz3lcore) instead unfolds closures
   lazily, on request. Both read names through `scope` and `resolve` below,
   and both inline first-order data in place (see `first_order`).

   The stepper keeps substitution semantics and does not use this. */

/* A folded value may contain a shared tree of data before its first
   function. Cache the branching nodes by identity for one rendering.
   Runtime values can share an id, especially temporary literals. */
module ValueMemo =
  Stdlib.Hashtbl.Make({
    type t = Exp.t;
    let equal = phys_equal;
    let hash = v => Stdlib.Hashtbl.hash(Exp.rep_id(v));
  });

let memoized = (memo, v, compute) =>
  switch (ValueMemo.find_opt(memo, v)) {
  | Some(result) => result
  | None =>
    let result = compute();
    ValueMemo.add(memo, v, result);
    result;
  };

/* Whether a value is first-order data, and so is inlined where a closure's
   body names it rather than bound once. Anything else, including stuck
   computations, which may hold functions, is bound to its name once. */
let rec first_order = (~memo=ValueMemo.create(16), v: Exp.t): bool =>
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
  | BuiltinFun(_)
  | Var(_) => true
  | DynamicErrorHole(v, _)
  | TupLabel(_, v)
  | Parens(v)
  | Projector(_, v)
  | Asc(v, _)
  | Ap(_, {term: Constructor(_), _}, v) => first_order(~memo, v)
  | Cons(v1, v2) =>
    memoized(memo, v, () => first_order(~memo, v1) && first_order(~memo, v2))
  | Tuple(vs)
  | ListLit(vs) =>
    memoized(memo, v, () => List.for_all(vs, ~f=first_order(~memo)))
  | Fun(_)
  | FixF(_)
  | TypFun(_)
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

/* What a name in a result means at some point in it. Innermost first: a
   binder printed in the output (`Local`, with the name it is printed as),
   or a closure's environment. A closure's body sees only its own
   environment, so `Env` ends the chain in practice (see `go`). */
type scope =
  | Top
  | Local(Var.t, Var.t, scope)
  | Env(Environment.t(Exp.t), scope);

type resolved =
  | Bound(Var.t) /* a binder in the output, printed as this name */
  | Entry(Id.t, Exp.t) /* a closure environment's binding, and its value */
  | Free; /* bound nowhere in the result (a stuck unbound name) */

let rec resolve = (scope: scope, x: Var.t): resolved =>
  switch (scope) {
  | Top => Free
  | Local(y, out, rest) =>
    String.equal(x, y) ? Bound(out) : resolve(rest, x)
  | Env(env, rest) =>
    switch (Environment.lookup_binding(env, x)) {
    | Some((id, v)) => Entry(id, v)
    | None => resolve(rest, x)
    }
  };

/* Look through parentheses only. A stuck ascription is part of the
   value, even when two ascriptions wrap the very same closure. */
type head =
  | Fix(Pat.t, Exp.t, option(Environment.t(Exp.t)))
  | Closure(Environment.t(Exp.t), Exp.t)
  | Other;

let rec head = (e: Exp.t): head =>
  switch (e.term) {
  | Parens(e) => head(e)
  | FixF(p, body, env) => Fix(p, body, env)
  | Closure(env, body) => Closure(env, body)
  | Asc(_)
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
  | TupLabel(_)
  | TupleExtension(_)
  | Label(_)
  | ExplicitNonlabel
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
  | Projector(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | Module(_)
  | ModuleExp(_) => Other
  };

/* The printer works in two passes over the same traversal. `Collect` finds
   the environment entries the result needs (in dependency order) and every
   name it mentions; `Emit` builds the term, knowing every entry's printed
   name, so it can rename a binder that would capture one. */
type mode =
  | Collect
  | Emit;

type state = {
  mode,
  /* Collect: entries seen, and their order (dependencies first) */
  mutable seen: Id.Set.t,
  mutable order: list((Id.t, Var.t, Exp.t)),
  /* Collect: every name in the result */
  mutable names: SSet.t,
  /* Collect reserves free names and printed builtins. Emit adds the
     printed names of the hoisted entries to the same set. */
  mutable entry_names: Id.Map.t(Var.t),
  mutable global_names: SSet.t,
  memo: ValueMemo.t(bool),
  /* Emit: names taken so far (the result's names, entries', renamings) */
  mutable taken: SSet.t,
  /* Both passes: entries holding the same closure (see `canonical`) */
  same: Stdlib.Hashtbl.t((Id.t, Id.t), list((Exp.t, Id.t))),
};

let mk_state = () => {
  mode: Collect,
  same: Stdlib.Hashtbl.create(16),
  memo: ValueMemo.create(16),
  seen: Id.Set.empty,
  order: [],
  names: SSet.empty,
  entry_names: Id.Map.empty,
  global_names: SSet.empty,
  taken: SSet.empty,
};

let fresh_name = (st: state, x: Var.t): Var.t => {
  let rec go = x => SSet.mem(x, st.taken) ? go(Var.next_name(x)) : x;
  let x' = go(Var.next_name(x));
  st.taken = SSet.add(x', st.taken);
  x';
};

/* The entry that stands for this one. A recursive function is unrolled
   at each call, which binds its name again to an equal fixpoint, and
   `let g = f` binds a second name to the same closure: entries holding the
   same definition (physically) in the same environment are one entry. */
let rec canonical = (st: state, id: Id.t, v: Exp.t): Id.t => {
  let shared = (body: Exp.t, env) =>
    switch (Environment.id(env)) {
    | None => id
    | Some(env_id) =>
      let key = (Exp.rep_id(body), env_id);
      let known =
        Stdlib.Hashtbl.find_opt(st.same, key) |> Option.value(~default=[]);
      switch (List.find(known, ~f=((b, _)) => phys_equal(b, body))) {
      | Some((_, canon)) => canon
      | None =>
        Stdlib.Hashtbl.replace(st.same, key, [(body, id), ...known]);
        id;
      };
    };
  switch (head(v)) {
  | Fix(_, body, Some(env)) => shared(body, env)
  | Closure(env, body) =>
    switch (Environment.innermost(env)) {
    /* `let f = fun ... f ...` binds f to the fixpoint, unrolled to this
       closure, whose environment binds f to the fixpoint: one function */
    | Some((fix_id, (_, fix)))
        when
          switch (head(fix)) {
          | Fix(_, fix_body, _) => phys_equal(fix_body, body)
          | Closure(_)
          | Other => false
          } =>
      canonical(st, fix_id, fix)
    | Some(_)
    | None => shared(body, env)
    }
  | Fix(_, _, None)
  | Other => id
  };
};

let reserve = (st, x) =>
  if (Poly.equal(st.mode, Collect)) {
    st.global_names = SSet.add(x, st.global_names);
  };

/* Rename a binder that would capture a global name. */
let binder_name = (st: state, x: Var.t): Var.t =>
  switch (st.mode) {
  | Collect =>
    st.names = SSet.add(x, st.names);
    x;
  | Emit => SSet.mem(x, st.global_names) ? fresh_name(st, x) : x
  };

let rec go = (st: state, scope: scope, exp: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_typ=(_, t) => go_typ(st, scope, t),
    ~f_exp=
      (cont, e) => {
        let (term, rewrap) = Exp.unwrap(e);
        switch (term) {
        | Var(x) =>
          if (Poly.equal(st.mode, Collect)) {
            st.names = SSet.add(x, st.names);
          };
          switch (resolve(scope, x)) {
          | Bound(out) => String.equal(out, x) ? e : Var(out) |> rewrap
          | Free =>
            reserve(st, x);
            e;
          | Entry(_, v) when first_order(~memo=st.memo, v) =>
            /* Inline data can itself contain free names and builtins. */
            switch (st.mode) {
            | Collect => go(st, Top, v)
            | Emit => v
            }
          | Entry(id, v) => entry(st, id, x, v, e, rewrap)
          };
        | BuiltinFun(x) =>
          reserve(st, x);
          e;
        /* A closure's body sees its environment and nothing else */
        | Closure(env, e) => go(st, Env(env, Top), e)
        | Fun(p, body, t, n) =>
          let t' = Option.map(~f=go_typ(st, scope), t);
          let (scope', p') = go_pat(st, scope, scope, p);
          Fun(p', go(st, scope', body), t', n) |> rewrap;
        | FixF(p, body, env) =>
          let scope =
            switch (env) {
            | Some(env) => Env(env, Top)
            | None => scope
            };
          let (scope', p') = go_pat(st, scope, scope, p);
          FixF(p', go(st, scope', body), None) |> rewrap;
        | Let(p, def, body) =>
          let (scope', p') = go_pat(st, scope, scope, p);
          let def' =
            switch (head(def)) {
            /* Statics reuses the let's pattern for implicit recursion.
               An explicit fix has its own binder even if spelled alike. */
            | Fix(p_fix, fix_body, fix_env)
                when
                  Id.equal(Pat.rep_id(p), Pat.rep_id(p_fix))
                  && Pat.fast_equal(p, p_fix)
                  && Exp.recursive_let_shape(p, fix_body) =>
              let fix_scope =
                switch (fix_env) {
                | Some(env) => rebind(p, scope', Env(env, Top))
                | None => scope'
                };
              go(st, fix_scope, fix_body);
            | Fix(_)
            | Closure(_)
            | Other => go(st, scope, def)
            };
          Let(p', def', go(st, scope', body)) |> rewrap;
        | Match(scrut, cases) =>
          Match(
            go(st, scope, scrut),
            List.map(
              cases,
              ~f=((p, e)) => {
                let (scope', p') = go_pat(st, scope, scope, p);
                (p', go(st, scope', e));
              },
            ),
          )
          |> rewrap
        | Theorem(p, e1, e2) =>
          let (scope', p') = go_pat(st, scope, scope, p);
          Theorem(p', go(st, scope, e1), go(st, scope', e2)) |> rewrap;
        | Forall(p, e) =>
          let (scope', p') = go_pat(st, scope, scope, p);
          Forall(p', go(st, scope', e)) |> rewrap;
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

/* A name bound to an entry that is not first-order data: printed as the
   entry's name, bound once at the top (see `close`). */
and entry = (st, id, x, v, e, rewrap) => {
  let id = canonical(st, id, v);
  switch (st.mode) {
  | Collect =>
    if (!Id.Set.mem(st.seen, id)) {
      st.seen = Id.Set.add(st.seen, id);
      let _: Exp.t = definition(st, x, v);
      st.order = [(id, x, v), ...st.order];
    };
    e;
  | Emit =>
    switch (Id.Map.find(st.entry_names, id)) {
    | Some(out) => String.equal(out, x) ? e : Var(out) |> rewrap
    /* Collect saw every entry Emit meets */
    | None => failwith("ClosedResult: entry missed by the collect pass")
    }
  };
}

/* An entry's value as the definition of its let, which is printed as
   `out` (in Collect, the entry's own name). A recursive function refers to
   itself by the let's name: Statics reads such a let back as the FixF. */
and definition = (st: state, out: Var.t, v: Exp.t): Exp.t =>
  switch (head(v)) {
  | Fix(p, body, env) =>
    switch (p.term) {
    | Var(self) when Exp.recursive_let_shape(p, body) =>
      let base =
        switch (env) {
        | Some(env) => Env(env, Top)
        | None => Top
        };
      go(st, Local(self, out, base), body);
    | _ => go(st, Top, v)
    }
  | Closure(_)
  | Other => go(st, Top, v)
  }

/* Rebind a pattern's names, as printed in `printed`, over `scope`: a
   recursive let's binders seen from inside its closed definition. */
and rebind = (p: Pat.t, printed: scope, scope: scope): scope =>
  List.fold_left(Pat.bound_vars(p), ~init=scope, ~f=(scope, x) =>
    switch (resolve(printed, x)) {
    | Bound(out) => Local(x, out, scope)
    | Entry(_)
    | Free => scope
    }
  )

/* A binding pattern: rename binders that would capture a printed entry
   name. `outer` is the scope outside the binding form, for the pattern's
   type ascriptions. */
and go_pat = (st: state, outer: scope, acc: scope, p: Pat.t): (scope, Pat.t) => {
  let (term, rewrap): (Pat.term, Pat.term => Pat.t) = Pat.unwrap(p);
  switch (term) {
  | Var(x) =>
    let out = binder_name(st, x);
    (Local(x, out, acc), String.equal(out, x) ? p : rewrap(Var(out)));
  | Atom(_)
  | Wild
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Constructor(_, _)
  | ExplicitNonlabel
  | Label(_) => (acc, p)
  | Parens(p1) =>
    let (acc, p1) = go_pat(st, outer, acc, p1);
    (acc, Parens(p1) |> rewrap);
  | Projector(data, p1) =>
    let (acc, p1) = go_pat(st, outer, acc, p1);
    (acc, Projector(data, p1) |> rewrap);
  | Tuple(ps) =>
    let (acc, ps) = go_pats(st, outer, acc, ps);
    (acc, Tuple(ps) |> rewrap);
  | ListLit(ps) =>
    let (acc, ps) = go_pats(st, outer, acc, ps);
    (acc, ListLit(ps) |> rewrap);
  | Cons(p1, p2) =>
    let (acc, p1) = go_pat(st, outer, acc, p1);
    let (acc, p2) = go_pat(st, outer, acc, p2);
    (acc, Cons(p1, p2) |> rewrap);
  | Ap(p1, p2) =>
    let (acc, p1) = go_pat(st, outer, acc, p1);
    let (acc, p2) = go_pat(st, outer, acc, p2);
    (acc, Ap(p1, p2) |> rewrap);
  | TupLabel(p1, p2) =>
    let (acc, p1) = go_pat(st, outer, acc, p1);
    let (acc, p2) = go_pat(st, outer, acc, p2);
    (acc, TupLabel(p1, p2) |> rewrap);
  | Asc(p1, t) =>
    let t = go_typ(st, outer, t);
    let (acc, p1) = go_pat(st, outer, acc, p1);
    (acc, Asc(p1, t) |> rewrap);
  };
}

and go_pats = (st, outer, acc, ps) => {
  let (acc, ps) =
    List.fold_left(
      ps,
      ~init=(acc, []),
      ~f=((acc, ps), p) => {
        let (acc, p) = go_pat(st, outer, acc, p);
        (acc, [p, ...ps]);
      },
    );
  (acc, List.rev(ps));
}

/* Types mention expressions only in rare forms; those see the same names. */
and go_typ = (st: state, scope: scope, t: Typ.t): Typ.t =>
  Typ.map_term(~f_exp=(_, e) => go(st, scope, e), t);

/* The result as a closed term: each environment entry it needs, other than
   first-order data, bound once by a let at the top, in dependency order,
   under its own name unless two entries share one. Fresh ids throughout. */
let close = (result: Exp.t): Exp.t => {
  let collect = mk_state();
  let _: Exp.t = go(collect, Top, result);
  let order = List.rev(collect.order);
  let emit = {
    ...collect,
    mode: Emit,
    taken: SSet.union(collect.names, collect.global_names),
  };
  /* Keep an entry's name unless it shadows another global name. */
  List.iter(
    order,
    ~f=((id, x, _)) => {
      let out =
        SSet.mem(x, emit.global_names)
          ? fresh_name(emit, x)
          : {
            emit.taken = SSet.add(x, emit.taken);
            x;
          };
      emit.entry_names = Id.Map.set(emit.entry_names, ~key=id, ~data=out);
      emit.global_names = SSet.add(out, emit.global_names);
    },
  );
  let main = go(emit, Top, result);
  List.fold_right(
    order,
    ~init=main,
    ~f=((id, _, v), body) => {
      let out = Id.Map.find_exn(emit.entry_names, id);
      Exp.fresh(Let(Pat.fresh(Var(out)), definition(emit, out, v), body));
    },
  )
  |> Exp.replace_all_ids;
};

/* Results are equal if their closed forms are */
let equal = (r1: Exp.t, r2: Exp.t): bool =>
  Exp.fast_equal(close(r1), close(r2));
