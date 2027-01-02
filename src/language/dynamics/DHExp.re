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
    let once = (id, rebuild) =>
      switch (Id.Map.find(envs^, id)) {
      | Some(env) => env
      | None =>
        let env = rebuild();
        envs := Id.Map.set(envs^, ~key=id, ~data=env);
        env;
      };
    let rec in_env = env =>
      into_closures ? Environment.map(~once, go, env) : env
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
      ? args : List.map(~f=_ => Typ.temp(Unknown(Internal)), binders),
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

/* Only an Atom and its Atom type prove a literal cast redundant here. */
let literal_has_type = (d: t, ty: Typ.t): bool =>
  switch (term_of(d), Typ.term_of(ty)) {
  | (Atom(value), Atom(cls)) => Atom.equal_cls(Atom.cls_of_t(value), cls)
  | _ => false
  };

/* Atoms are comparable only within the same class. */
let same_atom_class = (t1: Atom.t, t2: Atom.t): bool =>
  Atom.equal_cls(Atom.cls_of_t(t1), Atom.cls_of_t(t2));

let common_type = types =>
  OptUtil.fold_left_opt(
    Typ.meet(~labels_known=true, Ctx.empty_post_elaboration),
    List.tl_exn(types),
    List.hd_exn(types),
  );

/* A hole in one stored type must not hide a function in another. */
let comparable_type = types =>
  List.exists(types, ~f=Typ.has_fun) ? None : common_type(types);

/* A module retains type evidence, which can be observed by a cast
   after going through ?. Include it in the type of the group. */
let common_types = (items, others) => {
  let first = Mod.type_bindings(items);
  let rest = List.map(others, ~f=Mod.type_bindings);
  let* () =
    Option.some_if(
      List.for_all(rest, ~f=types => Map.length(first) == Map.length(types)),
      (),
    );
  OptUtil.traverse(
    ((key, (_, ty))) => {
      let* defs = OptUtil.traverse(types => Map.find(types, key), rest);
      let+ ty = common_type([ty, ...List.map(defs, ~f=snd)]);
      Sig.item_of_member(TypeManifest(key, ty));
    },
    Map.to_alist(first),
  );
};

/* A comparison needs one common type for every set of values in the
   same position. For lists all the elements share one position. For a
   sum each tag has its own argument position, even across a list. */
let rec comparison_term = (d: t): term =>
  switch (d.term) {
  | Parens(d)
  | Projector(_, d) => comparison_term(d)
  /* A successful cast to a list or signature has already yielded a
     value. Looking through a failed one would lose the conflict. */
  | Asc(inner, ty) =>
    switch (Typ.term_of(Typ.head(Ctx.empty_post_elaboration, ty))) {
    | List(_)
    | Sig(_) => d.term
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | Arrow(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Deferral
    | Sum(_)
    | Prod(_)
    | Label(_)
    | Parens(_)
    | Projector(_)
    | Rec(_)
    | Poly(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypeMember(_)
    | Path(_) => comparison_term(inner)
    }
  | term => term
  };

/* A constructor argument can carry type evidence the sum leaves
   unknown. Leave ordinary values to poly_equal, which can decide
   unequal list lengths or tags without comparing the payloads. */
let carries_evidence = {
  let seen = ObjectTable.create();
  let rec has = (d: t) =>
    ObjectTable.find_or_add(seen, d, () =>
      switch (comparison_term(d)) {
      | Module(_)
      | ListLit(_)
      | Constructor(_)
      | Ap(_, { term: Constructor(_), _ }, _)
      | Asc(_) => true
      | Tuple(entries) =>
        List.exists(entries, ~f=e => has(TupleEntry.value(e)))
      /* Only the parts of data values can be compared. */
      | _ => false
      }
    );
  has;
};

/* Several columns may refer to the same values, even without constructors.
   Bound hashing independently of tree size and check every identity. */
module ValueGroups =
  Stdlib.Hashtbl.Make({
    type nonrec t = list(t);
    let equal = List.equal(phys_equal);
    let hash = Stdlib.Hashtbl.hash_param(10, 20);
  });

/* The same list can occur many times in a shared value. Two copies
   suffice for the checks that distinguish a lone hole or constructor
   argument from one with peers. All stored types are checked separately. */
let observed_elements = rows =>
  switch (rows) {
  | []
  | [_]
  | [_, _] => List.concat(rows)
  | [_, _, _, ..._] =>
    let seen = ObjectTable.create();
    List.concat_map(rows, ~f=row =>
      switch (row) {
      | [] => []
      | [_, ..._] =>
        let count = ObjectTable.find_or_add(seen, row, () => ref(0));
        incr(count);
        count^ <= 2 ? row : [];
      }
    );
  };

let ty_comparable = (~on_group=?, d1: t, d2: t): bool => {
  let completed = lazy(ValueGroups.create(16));
  /* Return the common type to the enclosing list. Even a single
     observed element can contradict a different list's stored type. */
  let rec common = values => {
    let completed = Lazy.force(completed);
    switch (ValueGroups.find_opt(completed, values)) {
    | Some(ty) => ty
    | None =>
      let ty = compute(values);
      ValueGroups.add(completed, values, ty);
      ty;
    };
  }
  and compute = (values: list(t)): option(Typ.t) => {
    Option.iter(on_group, ~f=visit => visit(List.length(values)));
    switch (values) {
    | [] => Some(Typ.temp(Unknown(Internal)))
    /* A lone hole needs only its type. Read a direct annotation before
       comparison_term preserves a possible failed list or module cast.
       An intervening cast can still contradict the annotation. */
    | [{ term: Asc({ term: EmptyHole, _ }, ty), _ }] =>
      comparable_type([ty])
    | [value, ...rest] =>
      let first = comparison_term(value);
      let others = List.map(rest, ~f=comparison_term);
      let all = (ty, f) =>
        Option.some_if(List.for_all(others, ~f), Typ.temp(ty));
      switch (first) {
      | Atom(a) =>
        all(
          Atom(Atom.cls_of_t(a)),
          fun
          | Atom(b) => same_atom_class(a, b)
          | _ => false,
        )
      | DrvQuote(_, a) =>
        all(
          DrvQuoteTy(a),
          fun
          | DrvQuote(_, b) => DrvSort.equal(a, b)
          | _ => false,
        )
      | LabelLit(x) =>
        all(
          Label(x),
          fun
          | LabelLit(y) => String.equal(x, y)
          | _ => false,
        )
      | ListLit((xs, ty)) =>
        let* lists =
          OptUtil.traverse(
            (term: term) =>
              switch (term) {
              | ListLit((ys, other)) => Some((ys, other))
              | _ => None
              },
            others,
          );
        let (elements, types) = List.unzip([(xs, ty), ...lists]);
        let* stored = comparable_type(types);
        let* observed = common(observed_elements(elements));
        let+ ty = common_type([stored, observed]);
        Typ.temp(List(ty));
      | Tuple(xs) =>
        let* ys =
          OptUtil.traverse(
            (term: term) =>
              switch (term) {
              | Tuple(ys) => Some(ys)
              | _ => None
              },
            others,
          );
        let* columns = List.transpose([xs, ...ys]);
        let+ fields =
          OptUtil.traverse(
            entries => {
              let entry = List.hd_exn(entries);
              let* () =
                Option.some_if(
                  List.for_all(entries, ~f=other =>
                    Option.value(
                      TupleEntry.labels_agree(entry, other),
                      ~default=false,
                    )
                  ),
                  (),
                );
              let+ ty = common(List.map(entries, ~f=TupleEntry.value));
              TupleEntry.map(_ => ty, entry);
            },
            columns,
          );
        Typ.temp(Prod(fields));
      | Ap(_)
      | Constructor(_) =>
        let read = (term: term) =>
          switch (term) {
          | Constructor(_, Some(Some(ty))) => Some((ty, None))
          | Ap(
              _,
              {
                term:
                  Constructor(c, Some(Some({ term: Arrow(_, ty), _ }))),
                _,
              },
              arg,
            ) =>
            Some((ty, Some((c, arg))))
          /* Only a typed constructor supplies a sum type. */
          | _ => None
          };
        let* sums = OptUtil.traverse(read, [first, ...others]);
        let (types, args) = List.unzip(sums);
        let* ty = comparable_type(types);
        let groups = List.filter_opt(args) |> String.Map.of_alist_multi;
        Option.some_if(Map.for_all(groups, ~f=payloads_agree), ty);
      | Module(items) =>
        let* others =
          OptUtil.traverse(
            (term: term) =>
              switch (term) {
              | Module(xs) => Some(xs)
              | _ => None
              },
            others,
          );
        let* types = common_types(items, others);
        /* Pair with itself too so a singleton contributes its fields. */
        let* rows =
          OptUtil.traverse(Mod.paired_bindings(items), [items, ...others]);
        let+ fields =
          OptUtil.traverse(
            pairs => {
              let (name, _) = List.hd_exn(pairs);
              let+ ty = common(List.map(pairs, ~f=((_, (_, d))) => d));
              Sig.val_item(name, ty);
            },
            List.transpose_exn(rows),
          );
        Typ.temp(Sig(Closed(ClosedSig.of_items(types @ fields))));
      /* No other form is a comparable value. */
      | _ => None
      };
    };
  }
  and payloads_agree = ds =>
    switch (ds) {
    | []
    | [_] => true
    | [_, _, ..._] =>
      !List.exists(ds, ~f=carries_evidence) || Option.is_some(common(ds))
    };
  /* Only descendants can recur. A scalar comparison needs no table. */
  Option.is_some(compute([d1, d2]));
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
  | (Asc(d, ty), _)
      when literal_has_type(strip_wrappers(d), Typ.strip_wrappers(ty)) =>
    poly_equal(d, d2)
  | (_, Asc(d, ty))
      when literal_has_type(strip_wrappers(d), Typ.strip_wrappers(ty)) =>
    poly_equal(d1, d)
  /* A cast still present on a final operand has not yielded its value.
     In particular, a label it is waiting for can change the comparison. */
  | (Asc(_), _)
  | (_, Asc(_)) => None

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
    ListUtil.forall_opt(((_, (v1, v2))) => poly_equal(v1, v2), pairs);
  | (Module(_), _) => None
  | (ModuleExp(_), _) => None
  };
};
