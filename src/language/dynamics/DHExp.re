/* DHExp.re

   This module is specifically for dynamic expressions. They are stored
   using the same data structure as user expressions, have been modified
   slightly during elaboration (performed as part of Statics.re).
   */

open Util;
open OptUtil.Syntax;

include Exp;

let term_of: t => term = IdTagged.term_of;
let fast_copy: (Id.t, t) => t = IdTagged.Internal.fast_copy;

let mk = (ids, term): t => IdTagged.Internal.mk_internal(ids, term);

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

/* [exp] with [s] for the type variable [tpat] binds: in the computed types
   it carries, and in the written ones it holds (an alias's definition) */
let ty_subst = (s: Ty.t, tpat: TPat.t, exp: t): t => {
  switch (TPat.tyvar_of_utpat(tpat)) {
  | None => exp
  | Some(x) =>
    let s_written = Typ.of_ty(s);
    let subst = Ty.subst(s, x);
    Exp.map_term(
      ~f_typ=(_, typ) => Typ.subst(s_written, tpat, typ),
      ~f_pat=
        (continue, p) =>
          switch (p.term) {
          | Asc(p1, t) =>
            continue({
              ...p,
              term: Asc(p1, subst(t)),
            })
          | _ => continue(p)
          },
      ~f_exp=
        (continue, exp) => {
          let rewrap = (term): t => {
            ...exp,
            term,
          };
          switch (term_of(exp)) {
          | TypFun(utpat, _, _) =>
            switch (TPat.tyvar_of_utpat(utpat)) {
            | Some(x') when TypVar.equal(x, x') => exp
            | Some(_)
            | None => continue(exp)
            /* Capture avoidance inside embedded types is handled by
               `Typ.subst`, which alpha-renames clashing binders. The
               `TypFun` binder here is on the expression side, not the
               type side, so it cannot capture free type variables in `s`. */
            }
          | Asc(e, t) => continue(Asc(e, subst(t)) |> rewrap)
          | TypAp(e, t) => continue(TypAp(e, subst(t)) |> rewrap)
          | Fun(p, body, Some(t), name) =>
            continue(Fun(p, body, Some(subst(t)), name) |> rewrap)
          | Constructor(c, Some(Some(t))) =>
            continue(Constructor(c, Some(Some(subst(t)))) |> rewrap)
          | FixF(_)
          | Fun(_)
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
          | MetaVar(_)
          | Undefined
          | Constructor(_)
          | Var(_)
          | Atom(_)
          | DrvQuote(_)
          | MultiHole(_)
          | Deferral
          | TyAlias(_)
          | Use(_)
          | DeferredAp(_)
          | Parens(_)
          | UnOp(_)
          | Projector(_)
          | Module(_)
          | ModuleExp(_) => continue(exp)
          };
        },
      exp,
    );
  };
};

/* `_ = e` and plain `e` are both unlabeled */
let same_entry_label = (e1: TupleEntry.t(t), e2: TupleEntry.t(t)): bool =>
  Option.equal(
    LabelName.equal,
    TupleEntry.label_name(e1),
    TupleEntry.label_name(e2),
  );

let rec ty_comparable = (d1, d2) => {
  switch (term_of(d1), term_of(d2)) {
  | (Invalid(_), _)
  | (EmptyHole, _)
  | (MultiHole(_), _)
  | (DynamicErrorHole(_), _)
  | (MetaVar(_), _)
  | (Deferral, _)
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
  | (LabelLit(l1), LabelLit(l2)) => LabelName.equal(l1, l2)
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
         same_entry_label(e1, e2)
         && ty_comparable(TupleEntry.value(e1), TupleEntry.value(e2))
       )
  | (Tuple(_), _) => false
  | (
      Constructor(_, Some(Some(t1))) |
      Ap(
        _,
        {term: Constructor(_, Some(Some({term: Arrow(_, t1), _}))), _},
        _,
      ),
      Constructor(_, Some(Some(t2))) |
      Ap(
        _,
        {term: Constructor(_, Some(Some({term: Arrow(_, t2), _}))), _},
        _,
      ),
    ) =>
    Ty.is_consistent(Ctx.empty_post_elaboration, t1, t2) && !Ty.has_fun(t1)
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
  | (MetaVar(_), _)
  | (Deferral, _)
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
    Drv.Internal.Any.eq(d1, d2, ~skip_hole=false) |> Option.some
  | (DrvQuote(_, _), _) => None
  | (LabelLit(l1), LabelLit(l2)) =>
    LabelName.equal(l1, l2) ? Some(true) : None
  | (LabelLit(_), _) => None
  | (ListLit(ds1), ListLit(ds2)) when List.length(ds1) == List.length(ds2) =>
    ListUtil.forall2_opt(poly_equal, ds1, ds2)
  | (ListLit(_), ListLit(_)) => Some(false)
  | (ListLit(_), _) => None
  | (Tuple(ds1), Tuple(ds2)) when List.length(ds1) == List.length(ds2) =>
    ListUtil.forall2_opt(
      (e1, e2) =>
        same_entry_label(e1, e2)
          ? poly_equal(TupleEntry.value(e1), TupleEntry.value(e2)) : None,
      ds1,
      ds2,
    )
  | (Tuple(_), _) => None
  | (Constructor(c1, _), Constructor(c2, _)) =>
    Some(
      String.equal(Constructor.to_string(c1), Constructor.to_string(c2)),
    )
  // Note: Only Constructor Ap is comparable
  | (
      Ap(_, {term: Constructor(c1, _), _}, d1),
      Ap(_, {term: Constructor(c2, _), _}, d2),
    ) =>
    let* d_eq = poly_equal(d1, d2);
    Some(
      String.equal(Constructor.to_string(c1), Constructor.to_string(c2))
      && d_eq,
    );
  | (Constructor(_), Ap(_, {term: Constructor(_), _}, _))
  | (Ap(_, {term: Constructor(_), _}, _), Constructor(_)) => Some(false)
  | (Ap(_), _) => None
  | (Constructor(_), _) => None
  | (Module(_), _) => None
  | (ModuleExp(_), _) => None
  };
};
