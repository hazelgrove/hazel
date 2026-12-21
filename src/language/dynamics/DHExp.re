/* DHExp.re

   This module is specifically for dynamic expressions. They are stored
   using the same data structure as user expressions, have been modified
   slightly during elaboration (performed as part of Statics.re).
   */

open Util;
open OptUtil.Syntax;

include Exp;

let term_of: t => term = IdTagged.term_of;
let fast_copy: (Id.t, t) => t = IdTagged.fast_copy;

let mk = (ids, term): t => IdTagged.mk_internal(ids, term);

// Also strips static error holes - kinda like unelaboration
let rec strip_ascriptions =
  map_term(
    ~f_pat=
      (continue, t) =>
        switch (t.term) {
        | Asc(p, _) => strip_ascriptions_pat(p)
        | _ => continue(t)
        },
    ~f_exp=
      (continue, exp) => {
        switch (term_of(exp)) {
        /* Remove Asciptions */
        | Asc(d, _) => strip_ascriptions(d)
        | _ => continue(exp)
        }
      },
    _,
  )
and strip_ascriptions_pat = (p: Pat.t): Pat.t => {
  Pat.map_term(
    ~f_pat=
      (continue, t) =>
        switch (t.term) {
        | Asc(p, _) => strip_ascriptions_pat(p)
        | _ => continue(t)
        },
    ~f_exp=
      (continue, t) =>
        switch (t.term) {
        | Asc(e, _) => strip_ascriptions(e)
        | _ => continue(t)
        },
    p,
  );
};

let assign_name_if_none = (t, name) =>
  map_fn_name(
    fun
    | None => name
    | Some(_) as n => n,
    t,
  );

/* [exp] with [s] for the type variable [tpat] binds. With
   [~into_closures], the values a closure holds in its environment too: a
   closure over a value that mentions it would otherwise bring the mention
   back when its environment is put into its body. Sealing needs this, since
   a later member's closure holds earlier members' values. Type application
   doesn't: a typfun's environment was bound outside its binder's scope, and
   binders are named by their sites, so nothing in it can mention the binder,
   and walking it costs the size of every value it holds. Closures share
   environments, each holding closures over prefixes of the others, so each
   environment is rewritten once. */
let ty_subst = (~into_closures: bool, s: Typ.t, tpat: TPat.t, exp: t): t => {
  switch (TPat.tyvar_of_utpat(tpat)) {
  | None => exp
  | Some(x) =>
    let envs = ref(Id.Map.empty);
    let rec go_env = (env: Environment.t(t)): Environment.t(t) =>
      switch (env) {
      | Empty => Empty
      | E({ id, binding: (name, value), prev_env, cached_search_tree: _ }) =>
        switch (Id.Map.find(envs^, id)) {
        | Some(env) => env
        | None =>
          let env' =
            Environment.extend(~id, go_env(prev_env), (name, go(value)));
          envs := Id.Map.set(envs^, ~key=id, ~data=env');
          env';
        }
      }
    and in_env = env => into_closures ? go_env(env) : env
    and go = exp =>
      Exp.map_term(
        ~f_typ=(_, typ) => Typ.subst(s, tpat, typ),
        ~f_exp=
          (continue, exp) =>
            switch (term_of(exp)) {
            | Closure(env, body) =>
              continue({
                ...exp,
                term: Closure(in_env(env), body),
              })
            | FixF(p, body, env) =>
              continue({
                ...exp,
                term: FixF(p, body, Option.map(env, ~f=in_env)),
              })
            | TypFun(utpat, _, _) =>
              switch (TPat.tyvar_of_utpat(utpat)) {
              | Some(x') when TyVar.equal(x, x') => exp
              | Some(_)
              | None => continue(exp)
              /* A binder inside an embedded type binds no name, so it
                 captures nothing of `s` (see Typ.subst). The `TypFun` binder
                 here is on the expression side, not the type side, so it
                 cannot capture free type variables in `s`. */
              }
            | Asc(_)
            | Fun(_)
            | TypAp(_)
            | ListLit(_)
            | Test(_)
            | HintedTest(_)
            | Seq(_)
            | Let(_)
            | Theorem(_)
            | ProofObject(_)
            | Forall(_)
            | Ap(_)
            | BuiltinFun(_)
            | BinOp(_)
            | Cons(_)
            | ListConcat(_)
            | Tuple(_)
            | TupLabel(_)
            | TupleExtension(_)
            | Label(_)
            | ExplicitNonlabel
            | Dot(_)
            | Match(_)
            | LivelitName(_)
            | DynamicErrorHole(_)
            | Filter(_)
            | If(_)
            | EmptyHole
            | Invalid(_)
            | Undefined
            | Constructor(_)
            | Var(_)
            | Atom(_)
            | DrvQuote(_)
            | MultiHole(_)
            | Deferral(_)
            | TyAlias(_)
            | Use(_)
            | DeferredAp(_)
            | Parens(_)
            | UnOp(_)
            | Projector(_)
            | Module(_)
            | ModuleExp(_) => continue(exp)
            },
        exp,
      );
    go(exp);
  };
};

let rec ty_comparable = (d1, d2) => {
  switch (term_of(d1), term_of(d2)) {
  | (Invalid(_), _)
  | (EmptyHole, _)
  | (MultiHole(_), _)
  | (DynamicErrorHole(_), _)
  | (Deferral(_), _)
  | (DeferredAp(_), _)
  | (Undefined, _)
  | (Var(_), _)
  | (Let(_), _)
  | (Theorem(_), _)
  | (ProofObject(_), _)
  | (Forall(_), _)
  | (FixF(_), _)
  | (TyAlias(_), _)
  | (TypAp(_), _)
  | (If(_), _)
  | (Seq(_), _)
  | (Test(_), _)
  | (HintedTest(_), _)
  | (Filter(_), _)
  | (Closure(_), _)
  | (Cons(_), _)
  | (ListConcat(_), _)
  | (UnOp(_), _)
  | (BinOp(_), _)
  | (Match(_), _)
  | (Use(_), _)
  | (Dot(_), _)
  | (LivelitName(_), _)
  | (Fun(_), _)
  | (BuiltinFun(_), _)
  | (TypFun(_), _)
  | (TupleExtension(_), _) => false
  | (Parens(d1), _) => ty_comparable(d1, d2)
  | (_, Parens(d2)) => ty_comparable(d1, d2)
  | (Projector(_, d1), _) => ty_comparable(d1, d2)
  | (_, Projector(_, d2)) => ty_comparable(d1, d2)
  | (Asc(d1, _), _) => ty_comparable(d1, d2)
  | (_, Asc(d2, _)) => ty_comparable(d1, d2)
  | (Atom(t1), Atom(t2)) =>
    switch (t1, t2) {
    | (Int(_), Int(_)) => true
    | (Int(_), _) => false
    | (SInt(_), SInt(_)) => true
    | (SInt(_), _) => false
    | (Nat(_), Nat(_)) => true
    | (Nat(_), _) => false
    | (Bool(_), Bool(_)) => true
    | (Bool(_), _) => false
    | (String(_), String(_)) => true
    | (String(_), _) => false
    | (Float(_), Float(_)) => true
    | (Float(_), _) => false
    }
  | (Atom(_), _) => false
  | (DrvQuote(_, t1), DrvQuote(_, t2)) => DrvSort.equal(t1, t2)
  | (DrvQuote(_, _), _) => false
  | (Label(l1), Label(l2)) => String.equal(l1, l2)
  | (Label(_), _) => false
  | (TupLabel(l1, d1), TupLabel(l2, d2)) =>
    ty_comparable(l1, l2) && ty_comparable(d1, d2)
  | (TupLabel({ term: ExplicitNonlabel, _ }, d1), _) =>
    ty_comparable(d1, d2)
  | (_, TupLabel({ term: ExplicitNonlabel, _ }, d2)) =>
    ty_comparable(d1, d2)
  | (TupLabel(_), _) => false
  | (ExplicitNonlabel, ExplicitNonlabel) => true
  | (ExplicitNonlabel, _) => false
  /* [ListLit] checks that *all* elements (across both literals) are mutually
     consistent, unlike [Tuple] below, which checks pairwise consistency. */
  | (ListLit(ds1), ListLit(ds2)) =>
    switch (ds1 @ ds2) {
    | [] => true
    | [hd, ...tl] => List.for_all(~f=ty_comparable(hd), tl)
    }
  | (ListLit(_), _) => false
  | (Tuple(ds1), Tuple(ds2)) =>
    List.length(ds1) == List.length(ds2)
    && List.for_all2_exn(ds1, ds2, ~f=ty_comparable)
  | (Tuple(_), _) => false
  | (
      Constructor(_, Some(Some(t1))) |
      Ap(
        _,
        {
          term: Constructor(_, Some(Some({ term: Arrow(_, t1), _ }))),
          _,
        },
        _,
      ),
      Constructor(_, Some(Some(t2))) |
      Ap(
        _,
        {
          term: Constructor(_, Some(Some({ term: Arrow(_, t2), _ }))),
          _,
        },
        _,
      ),
    ) =>
    Typ.is_consistent(Ctx.empty_post_elaboration, t1, t2) && !Typ.has_fun(t1)
  | (Constructor(_), _) => false
  | (Ap(_), _) => false
  /* Module values: members comparable, matched by name. */
  | (Module(items1), Module(items2)) =>
    switch (Mod.paired_bindings(items1, items2)) {
    | Some(pairs) =>
      List.for_all(~f=((v1, v2)) => ty_comparable(v1, v2), pairs)
    | None => false
    }
  | (Module(_), _) => false
  | (ModuleExp(_), _) => false
  };
};

/* Returns Some(true) if they are definitely equal, Some(false) if they are definitely not equal, and None if either d1 or d2 is indet or incomparable.*/
let rec poly_equal = (d1, d2): option(bool) => {
  // With assumption that the types are consistent and have no arrow type
  switch (term_of(d1), term_of(d2)) {
  // If either is indet or incomparable, return None
  | (Invalid(_), _)
  | (EmptyHole, _)
  | (MultiHole(_), _)
  | (DynamicErrorHole(_), _)
  | (Deferral(_), _)
  | (DeferredAp(_), _)
  | (Undefined, _)
  | (Var(_), _)
  | (Let(_), _)
  | (Theorem(_), _)
  | (ProofObject(_), _)
  | (Forall(_), _)
  | (FixF(_), _)
  | (TyAlias(_), _)
  | (TypAp(_), _)
  | (If(_), _)
  | (Seq(_), _)
  | (Test(_), _)
  | (HintedTest(_), _)
  | (Filter(_), _)
  | (Closure(_), _)
  | (Cons(_), _)
  | (ListConcat(_), _)
  | (UnOp(_), _)
  | (BinOp(_), _)
  | (TupleExtension(_), _)
  | (Match(_), _)
  | (Dot(_), _)
  | (LivelitName(_), _)
  | (Fun(_), _)
  | (TypFun(_), _)
  | (Use(_), _)
  | (BuiltinFun(_), _) => None

  // Wrapping forms: just look through them
  | (Parens(d1), _) => poly_equal(d1, d2)
  | (_, Parens(d2)) => poly_equal(d1, d2)
  | (Projector(_, d1), _) => poly_equal(d1, d2)
  | (_, Projector(_, d2)) => poly_equal(d1, d2)
  | (Asc(d1, _), _) => poly_equal(d1, d2)
  | (_, Asc(d2, _)) => poly_equal(d1, d2)

  // Comparable forms
  | (Atom(t1), Atom(t2)) =>
    (
      switch (t1, t2) {
      | (Int(n1), Int(n2)) => Bigint.equal(n1, n2)
      | (Int(_), _) => false
      | (SInt(n1), SInt(n2)) => n1 == n2
      | (SInt(_), _) => false
      | (Nat(n1), Nat(n2)) => Bigint.equal(n1, n2)
      | (Nat(_), _) => false
      | (Bool(b1), Bool(b2)) => Bool.equal(b1, b2)
      | (Bool(_), _) => false
      | (String(s1), String(s2)) => String.equal(s1, s2)
      | (String(_), _) => false
      | (Float(f1), Float(f2)) => Float.equal(f1, f2)
      | (Float(_), _) => false
      }
    )
    |> Option.some
  | (Atom(_), _) => None
  | (DrvQuote(d1, _), DrvQuote(d2, _)) =>
    Drv.Any.eq(d1, d2, ~skip_hole=false) |> Option.some
  | (DrvQuote(_, _), _) => None
  | (Label(l1), Label(l2)) => String.equal(l1, l2) ? Some(true) : None
  | (Label(_), _) => None
  | (ExplicitNonlabel, ExplicitNonlabel) => Some(true)
  | (ExplicitNonlabel, _) => None
  | (TupLabel({ term: ExplicitNonlabel, _ }, d1), _) => poly_equal(d1, d2)
  | (_, TupLabel({ term: ExplicitNonlabel, _ }, d2)) => poly_equal(d1, d2)
  | (TupLabel(l1, d1), TupLabel(l2, d2)) =>
    let* l_eq = poly_equal(l1, l2);
    let* d_eq = poly_equal(d1, d2);
    Some(l_eq && d_eq);
  | (TupLabel(_), _) => None
  | (ListLit(ds1), ListLit(ds2)) when List.length(ds1) == List.length(ds2) =>
    ListUtil.forall2_opt(poly_equal, ds1, ds2)
  | (ListLit(_), ListLit(_)) => Some(false)
  | (ListLit(_), _) => None
  | (Tuple(ds1), Tuple(ds2)) when List.length(ds1) == List.length(ds2) =>
    ListUtil.forall2_opt(poly_equal, ds1, ds2)
  | (Tuple(_), _) => None
  | (Constructor(c1, _), Constructor(c2, _)) => Some(String.equal(c1, c2))
  // Note: Only Constructor Ap is comparable
  | (
      Ap(_, { term: Constructor(c1, _), _ }, d1),
      Ap(_, { term: Constructor(c2, _), _ }, d2),
    ) =>
    let* d_eq = poly_equal(d1, d2);
    Some(String.equal(c1, c2) && d_eq);
  | (Constructor(_), Ap(_, { term: Constructor(_), _ }, _))
  | (Ap(_, { term: Constructor(_), _ }, _), Constructor(_)) => Some(false)
  | (Ap(_), _) => None
  | (Constructor(_), _) => None
  /* Module values: members equal, matched by name. */
  | (Module(items1), Module(items2)) =>
    let* pairs = Mod.paired_bindings(items1, items2);
    List.fold_left(
      ~f=
        (eq, (v1, v2)) => {
          let* eq = eq;
          let+ v_eq = poly_equal(v1, v2);
          eq && v_eq;
        },
      ~init=Some(true),
      pairs,
    );
  | (Module(_), _) => None
  | (ModuleExp(_), _) => None
  };
};
