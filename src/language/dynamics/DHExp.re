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

/* The type stored on a constructor, which `Exp.map_term` does not visit:
   [f_typ] does not see it, so callers that rewrite types must handle it. */
let map_constructor_typ = (f: Typ.t => Typ.t, exp: t): t =>
  switch (term_of(exp)) {
  | Constructor(c, Some(Some(ty))) =>
    let (_, rewrap) = IdTagged.unwrap(exp);
    (Constructor(c, Some(Some(f(ty)))): term) |> rewrap;
  /* Any other expression stores no constructor type for [f] to rewrite: its
     embedded types, if any, are reached by [f_typ], and its subterms by the
     traversal that calls this helper on each of them. */
  | _ => exp
  };

/* The type variables free in some type embedded in [exp], including the
   types stored on constructors. Those bound by a `TypFun` in [exp] are
   included, which is harmless when picking a name apart from all of them. */
let embedded_ty_vars = (exp: t): list(TyVar.t) => {
  let vars = ref([]);
  let collect = typ => {
    vars := Typ.free_vars(typ) @ vars^;
    typ;
  };
  let _: t =
    Exp.map_term(
      ~f_typ=(_, typ) => collect(typ),
      ~f_exp=(continue, exp) => continue(map_constructor_typ(collect, exp)),
      exp,
    );
  vars^;
};

/* Capture-avoiding: a binder that would capture a type variable free in [s]
   is renamed, here for `TypFun` and by `Typ.subst` inside embedded types.
   The types stored on constructors are substituted too: the comparability
   guard of `==` reads them, so a generic sum instantiated with a function
   type must show that function type there. */
let rec ty_subst = (s: Typ.t, tpat: TPat.t, exp: t): t => {
  switch (TPat.tyvar_of_utpat(tpat)) {
  | None => exp
  | Some(x) =>
    let free_in_s = Typ.free_vars(s);
    Exp.map_term(
      ~f_typ=(_, typ) => Typ.subst(s, tpat, typ),
      ~f_exp=
        (continue, exp) =>
          switch (term_of(exp)) {
          | TypFun(utpat, body, name) =>
            switch (TPat.tyvar_of_utpat(utpat)) {
            | Some(x') when TyVar.equal(x, x') => exp
            | Some(x') when List.mem(free_in_s, x', ~equal=TyVar.equal) =>
              let taken = [x, ...free_in_s] @ embedded_ty_vars(body);
              let fresh =
                TyVar.fresh(~taken=List.mem(taken, ~equal=TyVar.equal), x');
              let (_, rewrap) = IdTagged.unwrap(exp);
              continue(
                (
                  TypFun(
                    TPat.rename(fresh, utpat),
                    ty_subst(Var(fresh) |> Typ.temp, utpat, body),
                    name,
                  ): term
                )
                |> rewrap,
              );
            | Some(_)
            | None => continue(exp)
            }
          | Constructor(_) =>
            continue(map_constructor_typ(Typ.subst(s, tpat), exp))
          | Asc(_)
          | FixF(_)
          | Fun(_)
          | TypAp(_)
          | ListLit(_)
          | Test(_)
          | HintedTest(_)
          | Closure(_)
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
          | TupleExtension(_)
          | LabelLit(_)
          | Dot(_)
          | Match(_)
          | LivelitName(_)
          | DynamicErrorHole(_)
          | Filter(_)
          | If(_)
          | EmptyHole
          | Invalid(_)
          | Undefined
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
  };
};

/* Atoms are comparable only within the same class. */
let same_atom_class = (t1: Atom.t, t2: Atom.t): bool =>
  Atom.equal_cls(Atom.cls_of_t(t1), Atom.cls_of_t(t2));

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
  /* Wrapping forms are looked through on either side. The wildcards are safe:
     whatever the other operand is, the recursive call classifies it. */
  | (Parens(d1), _) => ty_comparable(d1, d2)
  | (_, Parens(d2)) => ty_comparable(d1, d2)
  | (Projector(_, d1), _) => ty_comparable(d1, d2)
  | (_, Projector(_, d2)) => ty_comparable(d1, d2)
  | (Asc(d1, _), _) => ty_comparable(d1, d2)
  | (_, Asc(d2, _)) => ty_comparable(d1, d2)
  | (Atom(t1), Atom(t2)) => same_atom_class(t1, t2)
  | (Atom(_), _) => false
  | (DrvQuote(_, t1), DrvQuote(_, t2)) => DrvSort.equal(t1, t2)
  | (DrvQuote(_, _), _) => false
  | (LabelLit(l1), LabelLit(l2)) => String.equal(l1, l2)
  | (LabelLit(_), _) => false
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
    && List.for_all2_exn(ds1, ds2, ~f=(e1, e2) =>
         switch (TupleEntry.labels_agree(e1, e2)) {
         | Some(true) =>
           ty_comparable(TupleEntry.value(e1), TupleEntry.value(e2))
         /* an unknown label could be filled to disagree, so no answer is
            safe until it is known */
         | Some(false)
         | None => false
         }
       )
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
    /* Both sides are checked: consistency does not make the types equal, so
       `+A+B(?)` and `+A+B(Int -> Int)` are consistent while only the second
       has a function, and the guard must not depend on operand order. */
    Typ.is_consistent(Ctx.empty_post_elaboration, t1, t2)
    && !Typ.has_fun(t1)
    && !Typ.has_fun(t2)
  | (Constructor(_), _) => false
  | (Ap(_), _) => false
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

  // Wrapping forms: just look through them, on either side. The wildcards are
  // safe: whatever the other operand is, the recursive call classifies it.
  | (Parens(d1), _) => poly_equal(d1, d2)
  | (_, Parens(d2)) => poly_equal(d1, d2)
  | (Projector(_, d1), _) => poly_equal(d1, d2)
  | (_, Projector(_, d2)) => poly_equal(d1, d2)
  | (Asc(d1, _), _) => poly_equal(d1, d2)
  | (_, Asc(d2, _)) => poly_equal(d1, d2)

  // Comparable forms
  | (Atom(t1), Atom(t2)) =>
    // Same-class literals compare via `Atom.equal` (Leibniz float equality);
    // atoms of different classes are incomparable, not unequal.
    same_atom_class(t1, t2) ? Some(Atom.equal(t1, t2)) : None
  | (Atom(_), _) => None
  | (DrvQuote(d1, _), DrvQuote(d2, _)) =>
    Drv.Any.eq(d1, d2, ~skip_hole=false) |> Option.some
  | (DrvQuote(_, _), _) => None
  | (LabelLit(l1), LabelLit(l2)) => String.equal(l1, l2) ? Some(true) : None
  | (LabelLit(_), _) => None
  | (ListLit(ds1), ListLit(ds2)) when List.length(ds1) == List.length(ds2) =>
    ListUtil.forall2_opt(poly_equal, ds1, ds2)
  | (ListLit(_), ListLit(_)) => Some(false)
  | (ListLit(_), _) => None
  /* Check every label before any value: an unknown label could be filled
     to pair different values, so a value already unequal decides nothing */
  | (Tuple(ds1), Tuple(ds2))
      when
        List.length(ds1) == List.length(ds2)
        && List.for_all2_exn(ds1, ds2, ~f=(e1, e2) =>
             Option.equal(
               Bool.equal,
               TupleEntry.labels_agree(e1, e2),
               Some(true),
             )
           ) =>
    ListUtil.forall2_opt(
      (e1, e2) => poly_equal(TupleEntry.value(e1), TupleEntry.value(e2)),
      ds1,
      ds2,
    )
  | (Tuple(_), _) => None
  | (Constructor(c1, _), Constructor(c2, _)) => Some(String.equal(c1, c2))
  // Note: Only Constructor Ap is comparable
  | (
      Ap(_, { term: Constructor(_), _ } as f1, d1),
      Ap(_, { term: Constructor(_), _ } as f2, d2),
    ) =>
    // Different constructors settle it, and their arguments may have
    // different types, so compare arguments only under the same constructor
    let* f_eq = poly_equal(f1, f2);
    f_eq ? poly_equal(d1, d2) : Some(false);
  | (Constructor(_), Ap(_, { term: Constructor(_), _ }, _))
  | (Ap(_, { term: Constructor(_), _ }, _), Constructor(_)) => Some(false)
  | (Ap(_), _) => None
  | (Constructor(_), _) => None
  | (Module(_), _) => None
  | (ModuleExp(_), _) => None
  };
};

/* A finished value has no holes, redexes, or stuck casts. In one, an explicit
   `_=v` on a tuple of two or more entries carries no meaning and is dropped for
   display; `(_=v)` keeps it, and anything not finished yet keeps it as written. */
let as_shown = (d: t): t => {
  let rec is_finished_ascribed_fn = (d: t): bool =>
    switch (term_of(d)) {
    | Closure(_, d) => is_finished_ascribed_fn(d)
    | BuiltinFun(_) => true
    | DeferredAp(fn, args) => is_finished_deferred_ap(fn, args)
    | _ => false
    }
  and is_finished_deferred_ap = (fn: t, args: list(TupleEntry.t(t))): bool =>
    Option.is_some(go(fn))
    && List.for_all(args, ~f=e =>
         !TupleEntry.label_unknown(e)
         && (
           is_deferral(TupleEntry.value(e))
           || Option.is_some(go(TupleEntry.value(e)))
         )
       )
  and go = (d: t): option(t) => {
    let rewrap = (term: term): t => {
      ...d,
      term,
    };
    switch (term_of(d)) {
    | Tuple(es) when List.exists(es, ~f=TupleEntry.label_unknown) => None
    | Tuple([entry]) =>
      let+ v = go(TupleEntry.value(entry));
      rewrap(Tuple([TupleEntry.map(_ => v, entry)]));
    | Tuple(es) =>
      let+ es' =
        OptUtil.traverse(
          fun
          | Grammar.Labeled(_, { term: ExplicitNonlabel, _ }, v) =>
            Option.map(go(v), ~f=v => Grammar.Unlabeled(v))
          | Labeled(eq, l, v) =>
            Option.map(go(v), ~f=v => Grammar.Labeled(eq, l, v))
          | Unlabeled(v) => Option.map(go(v), ~f=v => Grammar.Unlabeled(v)),
          es,
        );
      rewrap(Tuple(es'));
    | ListLit(ds) =>
      let+ ds' = OptUtil.traverse(go, ds);
      rewrap(ListLit(ds'));
    | Ap(dir, { term: Constructor(name, _), _ } as con, arg)
        when !String.is_prefix(name, ~prefix="$") =>
      let+ arg' = go(arg);
      rewrap(Ap(dir, con, arg'));
    | Closure(ce, inner) =>
      let+ inner' = go(inner);
      rewrap(Closure(ce, inner'));
    | DeferredAp(fn, args) =>
      is_finished_deferred_ap(fn, args) ? Some(d) : None
    | Atom(_)
    | Fun(_)
    | TypFun(_)
    | BuiltinFun(_)
    | LabelLit(_)
    | DrvQuote(_)
    | ProofObject(_) => Some(d)
    | Constructor(name, _) =>
      String.is_prefix(name, ~prefix="$") ? None : Some(d)
    | Asc(inner, { term: Arrow(_), _ }) when is_finished_ascribed_fn(inner) =>
      Some(d)
    | Asc(_)
    | Cons(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | Let(_)
    | Theorem(_)
    | Forall(_)
    | FixF(_)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Filter(_)
    | Parens(_)
    | Projector(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | Match(_)
    | TupleExtension(_)
    | Module(_)
    | ModuleExp(_) => None
    };
  };
  Option.value(go(d), ~default=d);
};
