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

let ty_subst = (s: Typ.t, tpat: TPat.t, exp: t): t => {
  switch (TPat.tyvar_of_utpat(tpat)) {
  | None => exp
  | Some(x) =>
    Exp.map_term(
      ~f_typ=(_, typ) => Typ.subst(s, tpat, typ),
      ~f_exp=
        (continue, exp) =>
          switch (term_of(exp)) {
          | TypFun(utpat, _, _) =>
            /* `utpat` may itself be a `TPat.Tuple([…])` for multi-binder
               typfuns. The binder shadows `x` if any of its element names
               equals `x`. Capture avoidance inside embedded types is
               handled by `Typ.subst`, which alpha-renames clashing
               binders. The `TypFun` binder here is on the expression
               side, not the type side, so it cannot capture free type
               variables in `s`. */
            if (List.mem(TPat.tyvars_of(utpat), x, ~equal=TyVar.equal)) {
              exp;
            } else {
              continue(exp);
            }
          /* Exp.map_term treats constructors as leaves. The elaborated
             type is used by casts and equality after instantiation. */
          | Constructor(name, Some(Some(ty))) => {
              ...exp,
              term: Constructor(name, Some(Some(Typ.subst(s, tpat, ty)))),
            }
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
          | Constructor(_, None | Some(None))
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
    )
  };
};

/* Substitute a list of types for a corresponding list of binders all
   at once. Used for reducing `TypAp(TypFun(TPat.Tuple([a, b, …]),
   body, _), TypTuple([t1, t2, …]))` and the analogous `Poly` schema
   specialization in a single step. The lists must have the same
   length; the caller is expected to enforce that. */
/* Simultaneous, as Typ.subst_many. */
let ty_subst_many = (args: list(Typ.t), binders: list(TPat.t), exp: t): t => {
  let names = List.filter_map(~f=TPat.tyvar_of_utpat, binders);
  let subst_all = (binders, exp) =>
    List.fold2_exn(args, binders, ~init=exp, ~f=(exp, arg, binder) =>
      ty_subst(arg, binder, exp)
    );
  if (List.exists(
        ~f=
          arg =>
            List.exists(
              ~f=x => List.mem(names, x, ~equal=TyVar.equal),
              Typ.free_vars(arg),
            ),
        args,
      )) {
    let exp_vars = ref([]);
    let _ =
      Exp.map_term(
        ~f_typ=
          (continue, ty) => {
            Option.iter(Typ.var_of(ty), ~f=x =>
              exp_vars := [x, ...exp_vars^]
            );
            continue(ty);
          },
        ~f_tpat=
          (continue, tp) => {
            Option.iter(TPat.tyvar_of_utpat(tp), ~f=x =>
              exp_vars := [x, ...exp_vars^]
            );
            continue(tp);
          },
        exp,
      );
    let taken_base =
      names @ List.concat_map(args, ~f=Typ.free_vars) @ exp_vars^;
    let (_, rev_renamed) =
      List.fold_left(
        binders, ~init=(taken_base, []), ~f=((taken, acc), b: TPat.t) =>
        switch (TPat.tyvar_of_utpat(b)) {
        | Some(x) =>
          let x' =
            TyVar.fresh(~taken=List.mem(taken, ~equal=TyVar.equal), x);
          ([x', ...taken], [TPat.rename(x', b), ...acc]);
        | None => (taken, [b, ...acc])
        }
      );
    let renamed = List.rev(rev_renamed);
    let exp =
      List.fold2_exn(binders, renamed, ~init=exp, ~f=(exp, b, b') =>
        switch (TPat.tyvar_of_utpat(b')) {
        | Some(x') => ty_subst(Var(x') |> Typ.temp, b, exp)
        | None => exp
        }
      );
    subst_all(renamed, exp);
  } else {
    subst_all(binders, exp);
  };
};

/* The type arguments of `e@<tau>` for the binders of [tpat]: one each
   from a `TypTuple` of matching length, or `tau` itself for a single
   binder. Any other arity is a type error (statics marks it); the
   binders are then taken as unknown so evaluation can go on. */
let type_args = (tpat: TPat.t, tau: Typ.t): (list(TPat.t), list(Typ.t)) => {
  let binders = TPat.binders_of(tpat);
  let unknown = () => Typ.temp(Unknown(Internal));
  switch (binders, Typ.term_of(tau)) {
  | ([_], TypTuple(_)) => (binders, [unknown()])
  | ([_], _) => (binders, [tau])
  | (_, TypTuple(ts)) when List.length(ts) == List.length(binders) => (
      binders,
      ts,
    )
  | _ => (binders, List.map(~f=_ => unknown(), binders))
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
  | (TupLabel({term: ExplicitNonlabel, _}, d1), _) => ty_comparable(d1, d2)
  | (_, TupLabel({term: ExplicitNonlabel, _}, d2)) => ty_comparable(d1, d2)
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
    !Typ.has_fun(t1)
    && !Typ.has_fun(t2)
    && Typ.is_consistent(Ctx.empty_post_elaboration, t1, t2)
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
  | (TupLabel({term: ExplicitNonlabel, _}, d1), _) => poly_equal(d1, d2)
  | (_, TupLabel({term: ExplicitNonlabel, _}, d2)) => poly_equal(d1, d2)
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
      Ap(_, {term: Constructor(c1, _), _}, d1),
      Ap(_, {term: Constructor(c2, _), _}, d2),
    ) =>
    let* d_eq = poly_equal(d1, d2);
    Some(String.equal(c1, c2) && d_eq);
  | (Constructor(_), Ap(_, {term: Constructor(_), _}, _))
  | (Ap(_, {term: Constructor(_), _}, _), Constructor(_)) => Some(false)
  | (Ap(_), _) => None
  | (Constructor(_), _) => None
  | (Module(_), _) => None
  | (ModuleExp(_), _) => None
  };
};
