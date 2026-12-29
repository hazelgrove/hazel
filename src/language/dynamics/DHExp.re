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

let strip_ascriptions = {
  let rec pat = (continue, p: Pat.t) =>
    switch (p.term) {
    | Asc(inner, _) => pat(continue, inner)
    | _ => continue(p)
    };
  let rec exp = (continue, e: Exp.t) =>
    switch (e.term) {
    | Asc(inner, _) => exp(continue, inner)
    | _ => continue(e)
    };
  map_term(
    ~f_pat=pat,
    ~f_exp=exp,
    /* A signature declares a value by its type. The colon in a SigLet
       is part of that declaration, even when casts are hidden. */
    ~f_sig=
      (continue, item) =>
        switch (item.term) {
        | SigLet(_) => item
        | _ => continue(item)
        },
    _,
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

/* The same for the type stored on a constructor in a pattern. */
let map_constructor_pat_typ = (f: Typ.t => Typ.t, pat: Pat.t): Pat.t =>
  switch (Pat.term_of(pat)) {
  | Constructor(c, Some(Some(ty))) =>
    let (_, rewrap) = IdTagged.unwrap(pat);
    (Constructor(c, Some(Some(f(ty)))): Pat.term) |> rewrap;
  /* As in [map_constructor_typ]. */
  | _ => pat
  };

/* The type variables free in some type embedded in [exp], including the
   types stored on constructors. Those bound by a `TypFun` in [exp] are
   included, which is harmless when picking a name apart from all of them. */
let embedded_ty_vars = (exp: t): list(TyVar.t) => {
  let vars = ref([]);
  let collect =
    TypWalk.once_in_term(
      (_, typ) => {
        vars := Typ.mentioned_vars(typ) @ vars^;
        typ;
      },
      Fn.id,
    );
  let _: t =
    Exp.map_term(
      ~f_typ=(_, typ) => collect(typ),
      ~f_exp=(continue, exp) => continue(map_constructor_typ(collect, exp)),
      ~f_pat=
        (continue, pat) => continue(map_constructor_pat_typ(collect, pat)),
      exp,
    );
  vars^;
};

/* Capture-avoiding: a binder that would capture a type variable free in [s]
   is renamed, here for `TypFun` and by `Typ.subst` inside embedded types.
   The types stored on constructors are substituted too: the comparability
   guard of `==` reads them, so a generic sum instantiated with a function
   type must show that function type there, and statics takes the type of a
   pattern's variables from them when it checks a step.

   With [~into_closures], the values a closure holds in its environment are
   substituted into too: a closure over a value that mentions the variable
   would otherwise bring the mention back when its environment is put into
   its body. Sealing needs this, since a later member's closure holds earlier
   members' values. Type application doesn't: a typfun's environment was bound
   outside its binder's scope, and binders are named by their sites, so
   nothing in it can mention the binder, and walking it costs the size of
   every value it holds. Closures share environments, each holding closures
   over prefixes of the others, so each environment is rewritten once. */
let rec ty_subst = (~into_closures: bool, s: Typ.t, tpat: TPat.t, exp: t): t => {
  switch (TPat.tyvar_of_utpat(tpat)) {
  | None => exp
  | Some(x) =>
    let free_in_s = lazy(Typ.mentioned_vars(s));
    /* Many casts and lists hold one type object, and go on holding one. */
    let subst =
      TypWalk.once_in_term((_, typ) => Typ.subst(s, tpat, typ), Fn.id);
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
        ~f_typ=(_, typ) => subst(typ),
        ~f_pat=
          (continue, pat) => continue(map_constructor_pat_typ(subst, pat)),
        ~f_exp=
          (continue, exp) =>
            switch (term_of(exp)) {
            | TypFun(utpat, body, name) =>
              /* `utpat` may bind a tuple of names: any of them shadows `x`,
                 and each one free in `s` is renamed. */
              let bound = TPat.tyvars_of(utpat);
              if (List.mem(bound, x, ~equal=TyVar.equal)) {
                exp;
              } else {
                let (utpat, body) =
                  Typ.avoid_capture(
                    ~x=tpat,
                    ~free_in_s,
                    ~subst=ty_subst(~into_closures),
                    ~free_vars=embedded_ty_vars,
                    utpat,
                    body,
                  );
                let (_, rewrap) = IdTagged.unwrap(exp);
                continue((TypFun(utpat, body, name): term) |> rewrap);
              };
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
            | Constructor(_) => continue(map_constructor_typ(subst, exp))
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
    go(exp);
  };
};

/* Substitute a list of types for a corresponding list of binders all
   at once. Used for reducing `TypAp(TypFun(TPat.Tuple([a, b, …]),
   body, _), TypTuple([t1, t2, …]))` and the analogous `Poly` schema
   specialization in a single step. The lists must have the same
   length; the caller is expected to enforce that. */
/* Simultaneous, as Typ.subst_many. */
let ty_subst_many =
    (~into_closures: bool, args: list(Typ.t), binders: list(TPat.t), exp: t)
    : t => {
  let ty_subst = ty_subst(~into_closures);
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
              Typ.mentioned_vars(arg),
            ),
        args,
      )) {
    let taken_base =
      names
      @ List.concat_map(args, ~f=arg => Typ.mentioned_vars(arg))
      @ embedded_ty_vars(exp);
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

/* A value used through ? gets one unknown per type parameter. */
let unknown_arguments = tp =>
  List.map(TPat.binders_of(tp), ~f=_ => Typ.temp(Unknown(Internal)));

/* The type arguments of `e@<tau>` for the binders of [tpat]: one each
   from a `TypTuple` of matching length, or `tau` itself for a single
   binder. Any other arity is a type error, which statics marks unless the type
   does not say the arity (`poly ? -> …`), or one of no names for the arguments
   (`typfun ? -> …`); the binders are then taken as unknown so evaluation can
   go on. */
let type_args = (tpat: TPat.t, tau: Typ.t): (list(TPat.t), list(Typ.t)) => {
  let binders = TPat.binders_of(tpat);
  let args = TypDeferral.slots(tau);
  (
    binders,
    List.length(args) == List.length(binders)
      ? args : unknown_arguments(tpat),
  );
};

/* The type that a constructor has by itself, at type arguments or not; None for
   any other term. */
let rec constructor_type = (d: t): option(Typ.t) =>
  switch (term_of(d)) {
  | Constructor(_, Some(Some(ty))) => Some(ty)
  | TypAp(d, tau) =>
    switch (constructor_type(d)) {
    | Some({ term: Poly(tpat, body), _ }) =>
      let (binders, args) = type_args(tpat, tau);
      Some(Typ.subst_many(args, binders, body));
    /* It takes no type. */
    | Some(_)
    | None => None
    }
  | Parens(d)
  | Projector(_, d) => constructor_type(d)
  /* Another term. */
  | _ => None
  };

/* A constructor can still carry its schema when used as a value.
   Its value type is the instance at unknown arguments. */
let rec value_type = (ty: Typ.t) =>
  switch (ty.term) {
  | Poly(tp, body) =>
    value_type(
      Typ.subst_many(unknown_arguments(tp), TPat.binders_of(tp), body),
    )
  /* Only a poly is a schema: any other type is a value's own. */
  | _ => ty
  };

/* Atoms are comparable only within the same class. */
let same_atom_class = (t1: Atom.t, t2: Atom.t): bool =>
  Atom.equal_cls(Atom.cls_of_t(t1), Atom.cls_of_t(t2));

let have_common_type = types =>
  Option.is_some(
    OptUtil.fold_left_opt(
      Typ.meet(~labels_known=true, Ctx.empty_post_elaboration),
      List.tl_exn(types),
      List.hd_exn(types),
    ),
  );

/* A module retains type evidence, which can be observed by a cast
   after going through ?. Check it here, before comparing values. */
let common_types = (items, others) => {
  let first = Mod.type_bindings(items);
  let rest = List.map(others, ~f=Mod.type_bindings);
  List.for_all(rest, ~f=types => Map.length(first) == Map.length(types))
  && Map.for_alli(
       first,
       ~f=(~key, ~data) => {
         let (_, ty) = data;
         Option.exists(
           Option.all(List.map(rest, ~f=types => Map.find(types, key))),
           ~f=defs =>
           have_common_type([ty, ...List.map(defs, ~f=snd)])
         );
       },
     );
};

/* A comparison needs one common type for every set of values in the
   same position. For lists all the elements share one position. For a
   sum each tag has its own argument position, even across a list. */
let rec comparison_term = (d: t): term =>
  switch (d.term) {
  | Parens(d)
  | Projector(_, d) => comparison_term(d)
  /* A successful seal has already yielded a module. A remaining cast
     has not supplied a value of its signature. */
  | Asc(d, ty) when !Typ.is_module(Ctx.empty_post_elaboration, ty) =>
    comparison_term(d)
  | term => term
  };

/* The stored sum already supplies its argument types. Only a module
   carries a signature that can be missing there. Leave ordinary values
   to poly_equal, which can decide unequal list lengths or tags without
   comparing the payloads. */
let carries_signature = {
  let seen = ObjectTable.create();
  let rec has = (d: t) =>
    ObjectTable.find_or_add(seen, d, () =>
      switch (comparison_term(d)) {
      | Module(_)
      | Asc(_) => true
      | Tuple(entries) =>
        List.exists(entries, ~f=e => has(TupleEntry.value(e)))
      | ListLit((ds, _)) => List.exists(ds, ~f=has)
      | Ap(_, { term: Constructor(_), _ }, arg) => has(arg)
      /* Only the parts of data values can be compared. */
      | _ => false
      }
    );
  has;
};

let rec comparable = (values: list(t)): bool =>
  switch (values) {
  | []
  | [_] => true
  | [first, ...rest] =>
    let first = comparison_term(first);
    let others = List.map(rest, ~f=comparison_term);
    let all = f => List.for_all(others, ~f);
    let together = (read, check) =>
      List.map(others, ~f=read) |> Option.all |> Option.exists(~f=check);
    switch (first) {
    | Atom(a) =>
      all(
        fun
        | Atom(b) => same_atom_class(a, b)
        | _ => false,
      )
    | DrvQuote(_, a) =>
      all(
        fun
        | DrvQuote(_, b) => DrvSort.equal(a, b)
        | _ => false,
      )
    | LabelLit(x) =>
      all(
        fun
        | LabelLit(y) => String.equal(x, y)
        | _ => false,
      )
    | ListLit((xs, _)) =>
      together(
        (
          fun
          | ListLit((ys, _)) => Some(ys)
          | _ => None
        ),
        ys =>
        comparable(List.concat([xs, ...ys]))
      )
    | Tuple(xs) =>
      together(
        (
          fun
          | Tuple(ys) => Some(ys)
          | _ => None
        ),
        ys =>
        Option.exists(
          List.transpose([xs, ...ys]),
          ~f=
            List.for_all(~f=entries => {
              let entry = List.hd_exn(entries);
              List.for_all(entries, ~f=other =>
                Option.value(
                  TupleEntry.labels_agree(entry, other),
                  ~default=false,
                )
              )
              && comparable(List.map(entries, ~f=TupleEntry.value));
            }),
        )
      )
    | Ap(_)
    | Constructor(_) =>
      let read = (term: term) =>
        switch (term) {
        | Constructor(_, Some(Some(ty))) => Some((value_type(ty), None))
        | Ap(
            _,
            {
              term: Constructor(c, Some(Some({ term: Arrow(_, ty), _ }))),
              _,
            },
            arg,
          ) =>
          Some((ty, Some((c, arg))))
        | _ => None
        };
      Option.exists(
        Option.all(List.map([first, ...others], ~f=read)),
        ~f=sums => {
          let (types, args) = List.unzip(sums);
          /* Inspect each stored type, since consistency with an unknown
             on the other side can hide a function. */
          !List.exists(types, ~f=Typ.has_fun)
          && have_common_type(types)
          && List.filter_map(args, ~f=Fn.id)
          |> String.Map.of_alist_multi
          |> Map.for_all(~f=ds =>
               !List.exists(ds, ~f=carries_signature) || comparable(ds)
             );
        },
      );
    | Module(items) =>
      together(
        (
          fun
          | Module(xs) => Some(xs)
          | _ => None
        ),
        others =>
        common_types(items, others)
        && Option.exists(
             Option.all(List.map(others, ~f=Mod.paired_bindings(items))),
             ~f=rows =>
             List.for_all(
               List.transpose_exn(rows),
               ~f=pairs => {
                 let (_, (first, _)) = List.hd_exn(pairs);
                 comparable([
                   first,
                   ...List.map(pairs, ~f=((_, (_, d))) => d),
                 ]);
               },
             )
           )
      )
    /* No other form is a comparable value. */
    | _ => false
    };
  };

let ty_comparable = (d1: t, d2: t): bool => comparable([d1, d2]);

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
  | (ListLit((ds1, _)), ListLit((ds2, _)))
      when List.length(ds1) == List.length(ds2) =>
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
  /* The type evidence was checked by comparable. This comparison of
     values needs only the value members, matched by name. */
  | (Module(items1), Module(items2)) =>
    let* pairs = Mod.paired_bindings(items1, items2);
    List.fold_left(
      ~f=
        (eq, (_, (v1, v2))) => {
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

let rec with_items_in_front = (items: list(Mod.t), rest: t): t =>
  switch (rest.term) {
  | Module(rest_items) => {
      ...rest,
      term: Module(Mod.in_front(items, ~rest=rest_items)),
    }
  /* The environment is that of the later items of a module that is stuck, and has
     names that [items] may mention otherwise: they ran before it. */
  | Closure(env, d) =>
    with_items_in_front(items, Substitution.in_exp(env, d))
  /* Transition.re gives it a module, or one in a closure, and the rules of those
     two make nothing else of them. */
  | _ => failwith("DHExp.with_items_in_front: not a module")
  };
