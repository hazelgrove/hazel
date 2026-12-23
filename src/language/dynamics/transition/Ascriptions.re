/* Ascription Transitions */
open Util.OptUtil.Syntax;

/*
 Handles the transition of type ascriptions.
 In the case of a stuck ascription, it will return None.

 Ascriptions should be propagated inside of expressions when consistent.
 e.g. [1, 2] : [Int] -> [1 : Int, 2 : Int]

 ID PRESERVATION FOR PROBES:
 When an ascription transition transforms an expression, we preserve the original
 expression's ID. This is critical for the probe system, which tracks expressions
 by ID in probe_map.

 The general principle: any case that returns Some(...) should preserve the ID of
 the expression being ascribed (`e` from the outer `Asc(e, t)` pattern). We do this
 either by returning `Some(e)` directly, or by using `IdTagged.fast_copy(DHExp.rep_id(e), ...)`
 when constructing a new expression structure.
 */
/* Whether pushing an ascription through a list's or tuple's parts gave
   back the very same parts. Then the value already had the type -- plain
   data, well typed, no function to wrap -- and the push gives the value
   itself rather than a copy of it: no new nodes, and the same objects for
   anything downstream that keeps values by identity. Only a recursive
   push (transition_multiple) can give a part back unchanged; a stepwise
   one wraps each part in a new ascription. */
let unchanged = (ds: list(DHExp.t), ds': list(DHExp.t)): bool =>
  List.for_all2_exn(ds, ds', ~f=(d, d') => phys_equal(d, d'));

/* Unroll [ty] and unfold a higher-kinded recursive family applied at
   arguments (`(rec L -> abs a -> …)(Int)`) until the head is neither, so
   a value of a parameterized recursive type exposes its sum like any
   other recursive type. As many unfoldings as statics takes to find the
   sum (`Typ.get_sum_constructors`, through the same
   `Typ.unfold_recursive`): `type T = F(T(Int), _)` with `F` recursive
   unfolds at `Bool` to `F(T(Int), Bool)`, which unfolds again, so a match
   statics accepts on a `T(Bool)` is not stuck. */
let unroll = (ty: Typ.t): option(Typ.t) =>
  Typ.unfold_recursive(Ctx.empty, ty);

/* Whether [ty_rec], unrolled, is consistent with [ty]. A self-loop has no
   unrolling and is consistent with nothing. */
let unrolled_consistent = (ty_rec: Typ.t, ty: Typ.t): bool =>
  Option.exists(unroll(ty_rec), ~f=ty_rec =>
    Typ.is_consistent(Ctx.empty, ty_rec, ty)
  );

/* Whether [d] is an entry with a label. */
let rec has_label = (d: DHExp.t): bool =>
  switch (DHExp.term_of(d)) {
  | TupLabel({ term: Label(_), _ }, _) => true
  | Asc(d, _)
  | Closure(_, d)
  | Parens(d) => has_label(d)
  /* Any other form has none. */
  | _ => false
  };

/* What a constructor's own type becomes where it is ascribed another: it is the
   same if it says all that the other does, and what the two say together if
   not. The value then has the type it was ascribed: `None` of type `Option(?)`
   at `Option(Int -> Int)` holds functions from there on, which `==` looks at. */
type refinement =
  | Same
  | To(Typ.t);

/* A refinement as it is remembered: by hash, so for all types equal to the two,
   which can have been written by other names. The one it was ascribed is the one
   at hand, and one made of both has no names. */
type remembered =
  | Its_own
  | As_ascribed
  | Made(Typ.t);

/* The refinement of a constructor's own type [ty_con] by [ty], the type it is
   ascribed; None if the two, unrolled, are not consistent: the question the
   constructor arms of [transition] ask. Every constructor application the
   evaluator ascribes asks it of two copies of the same sum type, a full meet
   each time; the copies are fresh objects, so only their Merkle hashes
   (TypHash) recognize them, and the answer is remembered by the two hashes.
   The context is always Ctx.empty, and whether types meet, and the meet but
   for how a `?` in it came about, ignore an Unknown's provenance, as the hash
   does, so the answer depends only on the two hashes. The memo holds answers
   to this one question, so the question is fixed here rather than passed in.
   Past 4096 pairs the table is dropped whole and refilled.

   VALID for good: in the empty context a name means nothing but itself, and
   embedded types have no aliases in them (StaticsBase.embedded_typ). The type of
   a refinement has the ids of the first pair, which are temporary ones. */
let refinement_memo: Hashtbl.t((TypHash.t, TypHash.t), option(remembered)) =
  Hashtbl.Poly.create(~size=64, ());
let refinement = (ty_con: Typ.t, ty: Typ.t): option(refinement) => {
  let compute = () => {
    let* _ = unroll(ty);
    let* _ = unroll(ty_con);
    let+ met = Typ.meet(Ctx.empty, ty_con, ty);
    if (Typ.is_more_precise(Ctx.empty, ty_con, ty)) {
      Its_own;
    } else if (Typ.fast_equal(met, ty)) {
      As_ascribed;
    } else {
      Made(Typ.nameless(met));
    };
  };
  let remembered =
    switch (TypHash.hash(ty_con), TypHash.hash(ty)) {
    | (Some(ha), Some(hb)) =>
      if (Hashtbl.length(refinement_memo) > 4096) {
        Hashtbl.clear(refinement_memo);
      };
      Hashtbl.find_or_add(refinement_memo, (ha, hb), ~default=compute);
    | (None, _)
    | (_, None) => compute()
    };
  Option.map(
    remembered,
    ~f=
      fun
      | Its_own => Same
      | As_ascribed => To(ty)
      | Made(met) => To(met),
  );
};
let consistent_by_hash = (ty_con: Typ.t, ty: Typ.t): bool =>
  Option.is_some(refinement(ty_con, ty));

/* Whether [d] is a constructor that takes no argument. */
let is_nullary = (d: DHExp.t): bool =>
  switch (DHExp.term_of(d)) {
  | Constructor(_, Some(Some(ty))) =>
    switch (Option.map(unroll(ty), ~f=Typ.term_of)) {
    | Some(Arrow(_) | Poly(_)) => false
    /* Its own type is that of the value. */
    | _ => true
    }
  /* A free one is not known to take none. */
  | _ => false
  };

/* A function under a cast that stays on it, with the argument and result type it
   is cast to: a builtin, a partial application or a constructor, which have no
   body to put the cast in. The type can be a recursive one that unrolls to a
   function type, as `F` is in `type F = Int -> F`. */
let cast_function = (d: DHExp.t): option((DHExp.t, Typ.t, Typ.t)) =>
  switch (DHExp.term_of(d)) {
  /* No function: its cast has failed, and stays. */
  | Asc(d, _) when is_nullary(d) => None
  | Asc(d, ty) =>
    switch (Option.map(unroll(ty), ~f=Typ.term_of)) {
    | Some(Arrow(t1, t2)) => Some((d, t1, t2))
    /* A cast to a type of any other form is no function's. */
    | Some(_)
    | None => None
    }
  /* Nothing else is a cast. */
  | _ => None
  };

/* What `typfun tp -> e` binds where it is cast to `poly tp' -> ty'`, and the type
   [e] is cast to there. As in Typ.shared_binders, what matches is element-wise,
   and binders of which one side does not say the number are the other's. A
   binder that the `typfun` does not name is the `poly`'s, so that the cast says
   of its argument what the type says. None if the numbers differ. */
let binders_for_cast =
    (tp: TPat.t, tp': TPat.t, ty': Typ.t): option((TPat.t, Typ.t)) => {
  let (binders, binders') = (TPat.binders_of(tp), TPat.binders_of(tp'));
  if (List.length(binders) == List.length(binders')) {
    let names = TPat.tyvars_of(tp);
    let (_, binders) =
      List.fold_map(
        List.zip_exn(binders, binders'),
        ~init=names @ TPat.tyvars_of(tp'),
        ~f=(taken, (b, b')) =>
        switch (TPat.tyvar_of_utpat(b), TPat.tyvar_of_utpat(b')) {
        | (None, Some(x)) when List.mem(names, x, ~equal=TyVar.equal) =>
          let x = TyVar.fresh(~taken=List.mem(taken, ~equal=TyVar.equal), x);
          ([x, ...taken], TPat.rename(x, b'));
        | (None, Some(_)) => (taken, b')
        | (Some(_), _)
        | (None, None) => (taken, b)
        }
      );
    let args =
      List.map(binders, ~f=b =>
        switch (TPat.tyvar_of_utpat(b)) {
        | Some(x) => Var(x) |> Typ.temp
        | None => Unknown(Internal) |> Typ.temp
        }
      );
    let tp =
      switch (binders) {
      | [b] => b
      | binders => Tuple(binders) |> TPat.fresh
      };
    Some((tp, Typ.subst_many(args, binders', ty')));
  } else if (TPat.binds_any_number(tp)) {
    Some((tp', ty'));
  } else if (TPat.binds_any_number(tp')) {
    Some((tp, ty'));
  } else {
    None;
  };
};

/* The type of a cast to [ty] of what was cast to [was] last, if that says nothing
   new: the two are one type. A name of it that a signature hides is kept, as the
   definition is not to be shown. */
let same_cast = (was: Typ.t, ty: Typ.t): option(Typ.t) =>
  Typ.fast_equal(was, ty) ? Some(Typ.has_hidden_name(ty) ? ty : was) : None;

/* The parameter [p] of a function, and its result [d], where the function is cast.
   The casts of a tuple are on its parts, as in statics (StaticsBase.ascribe_pat). */
let rec cast_param = (p: Pat.t, ty: Typ.t): Pat.t => {
  let (term, rewrap) = Pat.unwrap(p);
  let around = () => Asc(p, ty) |> Pat.fresh;
  switch (term, Typ.term_of(ty)) {
  | (Asc(inner, was), _) =>
    switch (same_cast(was, ty)) {
    | Some(ty) => phys_equal(ty, was) ? p : Asc(inner, ty) |> rewrap
    | None => around()
    }
  | (Parens(p), _) => Parens(cast_param(p, ty)) |> rewrap
  | (TupLabel(label, p), TupLabel(_, ty)) =>
    TupLabel(label, cast_param(p, ty)) |> rewrap
  | (Tuple(ps), Prod(tys)) when List.length(ps) == List.length(tys) =>
    Tuple(List.map2_exn(ps, tys, ~f=cast_param)) |> rewrap
  /* Any other pattern has no cast in it to compare with. */
  | _ => around()
  };
};
let cast_result = (d: DHExp.t, ty: Typ.t): DHExp.t => {
  let (term, rewrap) = DHExp.unwrap(d);
  switch (term) {
  | Asc(inner, was) =>
    switch (same_cast(was, ty)) {
    | Some(ty) => phys_equal(ty, was) ? d : Asc(inner, ty) |> rewrap
    | None => Asc(d, ty) |> DHExp.fresh
    }
  /* As above. */
  | _ => Asc(d, ty) |> DHExp.fresh
  };
};

/* A member of a module with the types in it that were written by the name [x]
   marked, once a signature hides what that is. What a closure holds is not
   shown, so it is as it was. */
let hide_name = (x: TyVar.t, d: DHExp.t): DHExp.t =>
  Exp.map_term(~f_typ=(_, ty) => Typ.hide_name(x, ty), d);

/* As cast_function, for a constructor that takes types: their binders, and the
   type that it is cast to under them. */
let rec cast_constructor = (d: DHExp.t): option((DHExp.t, TPat.t, Typ.t)) =>
  switch (DHExp.term_of(d)) {
  | Asc(d, ty) =>
    let* tp =
      switch (DHExp.constructor_type(d)) {
      | Some({ term: Poly(tp, _), _ }) => Some(tp)
      /* It may be under another cast. */
      | _ => Option.map(cast_constructor(d), ~f=((_, tp, _)) => tp)
      };
    let* ty = unroll(ty);
    switch (Typ.term_of(ty)) {
    | Poly(tp', body) =>
      let+ (tp, body) = binders_for_cast(tp, tp', body);
      (d, tp, body);
    /* A cast to a type of any other form has failed, and stays. */
    | _ => None
    };
  /* Nothing else is a cast. */
  | _ => None
  };

/* Whether a cast of the constructor [d], which takes an argument or a type, to
   [ty] says nothing that it does not: it is then neither shown nor kept beside
   the one to its own type. One that hides what a type is says that. */
let says_nothing_new = (d: DHExp.t, ty: Typ.t): bool =>
  switch (DHExp.constructor_type(d)) {
  | Some({ term: Arrow(_) | Poly(_), _ } as own) =>
    !Typ.has_hidden_name(ty) && Typ.is_more_precise(Ctx.empty, own, ty)
  | Some(_)
  | None => false
  };

let rec transition_multiple = (d: DHExp.t): DHExp.t => {
  switch (transition(~recursive=true, d)) {
  | Some(d'') => transition_multiple(d'')
  | None => d
  };
}
/* The member [v] of a module given the type [ty] by a signature, the cast to it
   done. What the cast leaves no trace of, that part of the type is unknown, is
   kept beside the value (Mod's ModVal). */
and sealed_member = (v: DHExp.t, ty: Typ.t): DHExp.t => {
  let v = transition_multiple(Asc(v, ty) |> DHExp.fresh);
  Typ.has_unknown(ty) ? Asc(v, ty) |> DHExp.fresh : v;
}
and transition = (~recursive=false, d: DHExp.t): option(DHExp.t) => {
  let recur = (d: DHExp.t): DHExp.t =>
    if (recursive) {
      transition(~recursive, d) |> Option.value(~default=d);
    } else {
      d;
    };
  switch (DHExp.term_of(d)) {
  | Asc(e, t) =>
    /* A self-loop ascribes nothing, so the ascription is stuck. */
    let* t_unrolled = unroll(t);
    switch (DHExp.term_of(e), Typ.term_of(t_unrolled)) {
    // This is only necessary because sometimes we add two ascriptions and aren't marking it as a non-value
    | (Asc(e', _), _) when says_nothing_new(e', t) => Some(e)
    | (Asc(e', t'), _) =>
      if (Typ.has_signature(t)) {
        /* Two signatures are two steps, of which the second may leave out or
           hide what the first has: their meet would show it again. */
        transition(~recursive, e)
        |> Option.map(~f=e => recur(Asc(e, t) |> DHExp.fresh));
      } else {
        let* t'_unrolled = unroll(t');
        let+ met = Typ.meet(Ctx.empty, t_unrolled, t'_unrolled);
        let t =
          met |> Typ.as_hidden_as(~from=t) |> Typ.as_hidden_as(~from=t');
        recur(
          IdTagged.fast_copy(DHExp.rep_id(e), Asc(e', t) |> DHExp.fresh),
        );
      }
    | (_, Parens(t)) =>
      /* An impossible case: types are normalized before they come to
         transitions. e as it is, not a fresh copy: its id is kept, as
         everywhere here, and an e that already has the type comes back
         as itself. */
      transition(~recursive, Asc(e, t) |> DHExp.fresh)
    | (Closure(ce, d), t) =>
      transition(~recursive, Asc(d, t |> Typ.fresh) |> DHExp.fresh)
      |> Option.map(~f=d => Closure(ce, d) |> DHExp.fresh)
    | (Fun(p, body, closure_ty, name), Arrow(t1, t2)) =>
      /* The function is of the type it is cast to from here on. */
      let fn: DHExp.term =
        Fun(
          cast_param(p, t1),
          cast_result(body, t2),
          Option.map(closure_ty, ~f=_ => t1),
          name,
        );
      Some(IdTagged.fast_copy(DHExp.rep_id(e), fn |> DHExp.fresh));
    | (TupLabel({ term: ExplicitNonlabel, _ }, inner), _) =>
      Some(recur(Asc(inner, t) |> DHExp.fresh))
    | (TupLabel(l, inner), TupLabel(_l2, inner_ty)) =>
      // TODO Figure out what to do if the labels don't match
      let inner' = recur(Asc(inner, inner_ty) |> DHExp.fresh);
      phys_equal(inner', inner)
        ? Some(e)
        : Some(
            IdTagged.fast_copy(
              DHExp.rep_id(e),
              TupLabel(l, inner') |> DHExp.fresh,
            ),
          );
    | (Module(items), Sig(s)) =>
      /* Sealing: keep the signature's type members, then the module's other
         type items a hole item in the signature lets it keep, then the
         signature's value members, in signature order, ascribing each to
         its declared type, and, when a hole item in the signature could
         declare them, the module's other value members as they are. A module still evaluating leaves the ascription stuck. A
         member the module lacks is a hole: statics allows that only when a
         hole item stands in for it. */
      let members =
        Typ.sig_members(s)
        |> List.filter_map(~f=(m: Sig.member) =>
             switch (m) {
             | Val(x, ty) => Some((x, ty))
             | TypeManifest(_)
             | TypeAbstract(_) => None
             }
           );
      /* A type item sealing drops, one shadowed by a later item of its name
         or one the signature neither declares nor lets a hole item keep, is
         replaced in later items by its definition, so the sealed module
         mentions no type it does not bind, and a member of the same name
         placed first cannot capture a mention. */
      let is_type_member = name =>
        List.exists(Typ.sig_members(s), ~f=(m: Sig.member) =>
          switch (m) {
          | TypeManifest(member, _)
          | TypeAbstract(member, _) => String.equal(member, name)
          | Val(_) => false
          }
        );
      let type_name = (item: Mod.t) =>
        switch (item.term) {
        | ModType({ term: Var(n), _ }, _) => Some(TyVar.written(n))
        | ModType(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | ModLet(_)
        | ModRenamed(_)
        | ModExp(_)
        | ModuleMod(_)
        | ModVal(_) => None
        };
      let kept_type = (i, name) =>
        !
          List.existsi(items, ~f=(j, later) =>
            j > i
            && Option.equal(String.equal, type_name(later), Some(name))
          )
        && (is_type_member(name) || Sig.has_hole_item(Sig.items(s)));
      let substituted = () =>
        List.foldi(
          items,
          ~init=([], []),
          ~f=(i, (items, dropped), item: Mod.t) => {
            let in_typ = ty =>
              List.fold(dropped, ~init=ty, ~f=(ty, (tp, def)) =>
                Typ.subst(def, tp, ty)
              );
            let in_exp = d =>
              List.fold(dropped, ~init=d, ~f=(d, (tp, def)) =>
                DHExp.ty_subst(~into_closures=true, def, tp, d)
              );
            switch (item.term) {
            | ModType(tp, ty) =>
              let def = in_typ(ty);
              let dropped =
                List.filter(dropped, ~f=((tp', _)) =>
                  !
                    Option.equal(
                      TyVar.equal,
                      TPat.tyvar_of_utpat(tp'),
                      TPat.tyvar_of_utpat(tp),
                    )
                );
              let dropped =
                switch (type_name(item)) {
                | Some(name) when !kept_type(i, name) => [
                    /* Mentions name the item by its site. */
                    (
                      TPat.rename(
                        TyVar.named_at(
                          TyVar.of_written(name),
                          TPat.rep_id(tp),
                        ),
                        tp,
                      ),
                      def,
                    ),
                    ...dropped,
                  ]
                | Some(_)
                | None => dropped
                };
              (
                [
                  {
                    ...item,
                    term: (ModType(tp, def): TermBase.mod_term),
                  },
                  ...items,
                ],
                dropped,
              );
            | ModVal(x, d) => (
                [
                  {
                    ...item,
                    term: (ModVal(x, in_exp(d)): TermBase.mod_term),
                  },
                  ...items,
                ],
                dropped,
              )
            | Invalid(_)
            | EmptyHole
            | MultiHole(_)
            | ModLet(_)
            | ModRenamed(_)
            | ModExp(_)
            | ModuleMod(_) => ([item, ...items], dropped)
            };
          },
        )
        |> fst
        |> List.rev;
      /* The names that the module's own items have for the types that the
         signature hides. */
      let hidden_names = () =>
        List.filter_mapi(items, ~f=(i, item: Mod.t) =>
          switch (item.term, type_name(item)) {
          | (ModType(tp, _), Some(name)) when kept_type(i, name) =>
            Sig.find_type_def(Typ.sig_members(s), name)
            |> Option.filter(~f=IdTagged.is_called_hidden)
            |> Option.map(~f=_ =>
                 TyVar.named_at(TyVar.of_written(name), TPat.rep_id(tp))
               )
          /* It names no type. */
          | _ => None
          }
        );
      /* Substitution keeps each item's kind, so whether the module is a
         value is read before it: a module still evaluating is not walked. */
      let picked =
        switch (Mod.value_bindings(items)) {
        | None => None
        | Some(_) =>
          let items = substituted();
          let hide = d =>
            List.fold(hidden_names(), ~init=d, ~f=(d, x) => hide_name(x, d));
          Mod.value_bindings(items)
          |> Option.map(~f=bindings => {
               let declared =
                 members
                 |> List.map(~f=((x, ty)) => {
                      let d =
                        switch (
                          Util.ListUtil.assoc_opt_by(
                            String.equal,
                            x,
                            bindings,
                          )
                        ) {
                        | Some(v) => sealed_member(hide(v), ty)
                        | None => DHExp.fresh(EmptyHole)
                        };
                      Mod.fresh(ModVal(x, d));
                    });
               let undeclared =
                 Sig.has_hole_item(Sig.items(s))
                   ? bindings
                     |> List.filter(~f=((x, _)) =>
                          !
                            List.exists(
                              ~f=((y, _)) => String.equal(x, y),
                              members,
                            )
                        )
                     |> List.map(~f=((x, v)) => Mod.fresh(ModVal(x, v)))
                   : [];
               let type_member = (name, ty) =>
                 Mod.fresh(
                   ModType(
                     TPat.fresh(Var(TyVar.of_written(name))),
                     Typ.not_hidden(ty),
                   ),
                 );
               let type_members =
                 Typ.sig_members(s)
                 |> List.filter_map(~f=(m: Sig.member) =>
                      switch (m) {
                      | TypeManifest(name, ty) =>
                        Some(type_member(name, ty))
                      | TypeAbstract(name, _) =>
                        Some(
                          type_member(name, Unknown(Internal) |> Typ.temp),
                        )
                      | Val(_) => None
                      }
                    );
               let extra_types =
                 List.filteri(items, ~f=(i, item) =>
                   switch (type_name(item)) {
                   | Some(name) =>
                     kept_type(i, name) && !is_type_member(name)
                   | None => false
                   }
                 );
               type_members @ extra_types @ declared @ undeclared;
             });
        };
      switch (picked) {
      | Some(items') =>
        Some(
          IdTagged.fast_copy(
            DHExp.rep_id(e),
            Module(items') |> DHExp.fresh,
          ),
        )
      | None => None
      };
    /* An entry has no label that the type has: the cast has failed, as a whole. */
    | (Tuple(es), Prod(tys))
        when
          List.length(es) == List.length(tys)
          && List.exists2_exn(es, tys, ~f=(e, ty) =>
               Option.is_some(Typ.match_tup_label(ty)) && !has_label(e)
             ) =>
      None
    | (Tuple(es), Prod(tys)) when List.length(es) == List.length(tys) =>
      let es' =
        List.map2_exn(es, tys, ~f=(e, ty) =>
          recur(Asc(e, ty) |> DHExp.fresh)
        );
      unchanged(es, es')
        ? Some(e)
        : Some(
            IdTagged.fast_copy(DHExp.rep_id(e), Tuple(es') |> DHExp.fresh),
          );
    | (_, Unknown(_)) => Some(e)
    | (Atom(value), Atom(typ)) =>
      switch (value, typ) {
      | (Int(_), Int)
      | (String(_), String)
      | (Nat(_), Nat)
      | (Float(_), Float)
      | (SInt(_), SInt)
      | (Bool(_), Bool) => Some(e)
      | (Int(_), _)
      | (String(_), _)
      | (Nat(_), _)
      | (Float(_), _)
      | (SInt(_), _)
      | (Bool(_), _) => None
      }
    | (ListLit(ds), List(ty)) =>
      let ds' = List.map(~f=d => recur(Asc(d, ty) |> DHExp.fresh), ds);
      unchanged(ds, ds')
        ? Some(e)
        : Some(
            IdTagged.fast_copy(
              DHExp.rep_id(e),
              ListLit(ds') |> DHExp.fresh,
            ),
          );
    | (Cons(d1, d2), List(ty)) =>
      let d1' = recur(Asc(d1, ty) |> DHExp.fresh);
      let d2' = recur(Asc(d2, t) |> DHExp.fresh);
      phys_equal(d1', d1) && phys_equal(d2', d2)
        ? Some(e)
        : Some(
            IdTagged.fast_copy(
              DHExp.rep_id(e),
              Cons(d1', d2') |> DHExp.fresh,
            ),
          );
    | (TypFun(tp, body, name), Poly(tp', t')) =>
      /* Push the ascription into the body, with the `poly`'s binders renamed
         to the `typfun`'s. The ascription stays in the body, even in a recursive
         push, as in a function's body: until the `typfun` is applied its type
         has variables, which in the empty context fit anything, and judged now
         it would be dropped.

         Arities that differ are a type error, and the ascription is stuck, as on
         a tuple of another size: to drop it would leave a value of another
         type. */
      let+ (tp, body_ty) = binders_for_cast(tp, tp', t');
      IdTagged.fast_copy(
        DHExp.rep_id(e),
        TypFun(tp, cast_result(body, body_ty), name) |> DHExp.fresh,
      );
    | (If(cond, e1, e2), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          If(
            recur(cond),
            recur(Asc(e1, t) |> DHExp.fresh),
            recur(Asc(e2, t) |> DHExp.fresh),
          )
          |> DHExp.fresh,
        ),
      )
    | (Match(scrut, rules), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Match(
            scrut,
            List.map(
              ~f=((p, body)) => (p, Asc(body, t) |> DHExp.fresh),
              rules,
            ),
          )
          |> DHExp.fresh,
        ),
      )
    | (
        Ap(
          dir,
          {
            term: Constructor(c, Some(Some({ term: Arrow(_, sumt), _ }))),
            _,
          } as con,
          payload,
        ),
        Sum(m),
      )
        when consistent_by_hash(sumt, t) =>
      let refined =
        switch (refinement(sumt, t)) {
        | Some(To(ty)) =>
          let+ m = Typ.get_sum_constructors(Ctx.empty, ty);
          (ty, m);
        | Some(Same)
        | None => None
        };
      let m = Option.value_map(refined, ~default=m, ~f=snd);
      switch (ConstructorMap.get_entry(c, m)) {
      | Some(Some(t')) =>
        let payload' = recur(Asc(payload, t') |> DHExp.fresh);
        let con' =
          switch (refined) {
          | None => con
          | Some((ty, _)) =>
            let (_, rewrap) = DHExp.unwrap(con);
            Constructor(c, Some(Some(Arrow(t', ty) |> Typ.temp))) |> rewrap;
          };
        phys_equal(payload', payload) && phys_equal(con', con)
          ? Some(e)
          : Some(
              IdTagged.fast_copy(
                DHExp.rep_id(e),
                Ap(dir, con', payload') |> DHExp.fresh,
              ),
            );
      | Some(None) => None
      /* One of those that a hole in the sum stands for: the type says nothing of
         its argument. */
      | None when ConstructorMap.has_bad_entry(m) => Some(e)
      | None => None
      };
    | (Constructor(c, Some(Some(ty_con))), _) =>
      switch (Option.map(unroll(ty_con), ~f=Typ.term_of)) {
      /* The cast stays, and looks at the argument (cast_function), which the
         constructor does not. It is the constructor's own, or says more. */
      | Some(Arrow(_) | Poly(_)) => None
      /* A constructor without an argument is a value of the sum: it has what the
         two types say from here on. */
      | _ =>
        let+ refinement = refinement(ty_con, t);
        switch (refinement) {
        | Same => e
        | To(ty) =>
          let (_, rewrap) = DHExp.unwrap(e);
          Constructor(c, Some(Some(ty))) |> rewrap;
        };
      }
    | (ProofObject(e1), ProofOf(e2)) when Exp.fast_equal(e1, e2) =>
      Some(
        IdTagged.fast_copy(DHExp.rep_id(e), ProofObject(e1) |> DHExp.fresh),
      )
    | (Test(_), Prod([])) => Some(e)
    // These are non-value cases we're handling to process ascriptions as early as possible
    | (BinOp(bin_op, _, _), _) =>
      switch (Operators.semantics_of_bin_op(bin_op)) {
      | DefinedPoly(Equals | NotEquals)
          when Typ.is_consistent(Ctx.empty, t, Atom(Bool) |> Typ.temp) =>
        Some(e)
      | Defined(_, _, ty_out, _)
          when
            Typ.is_consistent(
              Ctx.empty,
              t,
              Atom(Atom.cls_of_kind(ty_out)) |> Typ.temp,
            ) =>
        Some(e)
      | Undefined(_)
      | DefinedPoly(_)
      | Defined(_) => None
      }
    | (UnOp(un_op, _), _) =>
      switch (Operators.semantics_of_un_op(un_op)) {
      | Defined(_, ty_out, _)
          when
            Typ.is_consistent(
              Ctx.empty,
              t,
              Atom(Atom.cls_of_kind(ty_out)) |> Typ.temp,
            ) =>
        Some(e)
      | Undefined(_)
      | Defined(_) => None
      }
    | (ListConcat(d1, d2), List(_)) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          ListConcat(
            recur(Asc(d1, t) |> DHExp.fresh),
            recur(Asc(d2, t) |> DHExp.fresh),
          )
          |> DHExp.fresh,
        ),
      )
    | (Let(p, e1, e2), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Let(p, e1, Asc(e2, t) |> DHExp.fresh) |> DHExp.fresh,
        ),
      )
    | (Seq(e1, e2), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Seq(e1, Asc(e2, t) |> DHExp.fresh) |> DHExp.fresh,
        ),
      )
    | (Parens(pe), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Parens(Asc(pe, t) |> DHExp.fresh) |> DHExp.fresh,
        ),
      )
    | (Projector(data, pe), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Projector(data, Asc(pe, t) |> DHExp.fresh) |> DHExp.fresh,
        ),
      )
    // We _could_ do this, but it would be a bit weird
    | (Use(_), _) // I'm scaredto do Use because the type-directed literals might make this look weird in the stepper
    | (BuiltinFun(_), _)
    | (FixF(_), _)
    | (TypAp(_), _)
    | (Filter(_), _)
    | (TyAlias(_), _)
    | (Theorem(_), _)
    | (Forall(_), _) => None
    // These are non-value cases we don't want to handle
    | (EmptyHole, _)
    | (DynamicErrorHole(_), _)
    | (Dot(_), _)
    | (Undefined, _)
    | (Invalid(_), _)
    | (MultiHole(_), _)
    | (Label(_), _)
    | (ExplicitNonlabel, _)
    | (Var(_), _)
    | (Ap(_), _)
    | (DeferredAp(_), _)
    | (Deferral(_), _)
    | (LivelitName(_), _)
    | (TupleExtension(_, _), _)
    | (ListConcat(_), _) => None
    // These are handled above and must have the wrong type
    | (Atom(_), _)
    | (DrvQuote(_), _)
    | (ListLit(_), _)
    | (TupLabel(_), _)
    | (Tuple(_), _)
    | (Fun(_), _)
    | (TypFun(_), _)
    | (Test(_), _)
    | (HintedTest(_), _)
    | (Cons(_), _)
    | (ProofObject(_), _)
    | (Constructor(_), _)
    | (Module(_), _)
    | (ModuleExp(_), _) => None
    };
  | _ => None
  };
};
