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

/* Whether [ty_rec], unrolled, is consistent with [ty]. A self-loop has no
   unrolling and is consistent with nothing. */
let unrolled_consistent = (ty_rec: Typ.t, ty: Typ.t): bool =>
  Option.exists(Typ.unroll(ty_rec), ~f=ty_rec =>
    Typ.is_consistent(Ctx.empty, ty_rec, ty)
  );

/* Whether a constructor's own type [ty_con], unrolled, is consistent with
   [ty], the type it is ascribed, unrolled: the question both constructor
   arms of [transition] ask. Every constructor application the evaluator
   ascribes asks it of two copies of the same sum type, a full meet each
   time; the copies are fresh objects, so only their Merkle hashes (TypHash)
   recognize them, and the answer is remembered by the two hashes. The
   context is always Ctx.empty, and is_consistent ignores an Unknown's
   provenance, as the hash does, so the answer depends only on the two
   hashes. The memo holds answers to this one question, so the question is
   fixed here rather than passed in. Past 4096 pairs the table is dropped
   whole and refilled. */
let consistent_memo: Hashtbl.t((TypHash.t, TypHash.t), bool) =
  Hashtbl.Poly.create(~size=64, ());
let consistent_by_hash = (ty_con: Typ.t, ty: Typ.t): bool => {
  let compute = () =>
    switch (Typ.unroll(ty)) {
    | Some(ty) => unrolled_consistent(ty_con, ty)
    | None => false
    };
  switch (TypHash.hash(ty_con), TypHash.hash(ty)) {
  | (Some(ha), Some(hb)) =>
    let key = (ha, hb);
    switch (Hashtbl.find(consistent_memo, key)) {
    | Some(r) => r
    | None =>
      let r = compute();
      if (Hashtbl.length(consistent_memo) > 4096) {
        Hashtbl.clear(consistent_memo);
      };
      Hashtbl.set(consistent_memo, ~key, ~data=r);
      r;
    };
  | (None, _)
  | (_, None) => compute()
  };
};

/* Whether a cast to `last` after a cast to `first` gives a list an element
   type that one cast to their meet would not. A list's element type is what
   its elements were last cast to, so it does where `last` has a list of less:
   `([] : [Int]) : [?]` is a list of `?`, and `[] : [Int]` is not. A `?` leaves
   a list as it is. A function's argument goes through the casts the other way
   round. The two types are consistent. Where the answer is not plain it is
   yes: casts taken one by one are always right. `seen` holds the pairs being
   compared through an unrolling on the way here. */
let rec overrides_past =
        (seen: list((Typ.t, Typ.t)), ~first: Typ.t, ~last: Typ.t): bool =>
  !Typ.fast_equal(first, last)
  && {
    let parts = overrides_past(seen);
    /* One of the two is recursive. At a pair in `seen` they only repeat, as in
       Typ.meet. */
    let through_unrolling = () =>
      !
        List.exists(seen, ~f=((first', last')) =>
          Typ.fast_equal(first', first) && Typ.fast_equal(last', last)
        )
      && (
        switch (Typ.unroll(first), Typ.unroll(last)) {
        | (Some(first'), Some(last')) =>
          overrides_past(
            [(first, last), ...seen],
            ~first=first',
            ~last=last',
          )
        | (None, _)
        | (_, None) => true
        }
      );
    switch (Typ.term_of(first), Typ.term_of(last)) {
    | (Unknown(_), _)
    | (_, Unknown(_)) => false
    | (List(a), List(b)) =>
      !Typ.is_more_precise(Ctx.empty, b, a) || parts(~first=a, ~last=b)
    | (Arrow(a1, r1), Arrow(a2, r2)) =>
      parts(~first=a2, ~last=a1) || parts(~first=r1, ~last=r2)
    | (Prod(tys1), Prod(tys2)) when List.length(tys1) == List.length(tys2) =>
      List.exists2_exn(tys1, tys2, ~f=(first, last) => parts(~first, ~last))
    | (TupLabel(_, first), TupLabel(_, last))
    | (Rec(_, first), Rec(_, last))
    | (Poly(_, first), Poly(_, last)) => parts(~first, ~last)
    | (Sum(m1), Sum(m2)) =>
      List.exists(m1, ~f=entry =>
        switch (entry) {
        | ConstructorMap.Variant(name, _, Some(first)) =>
          switch (ConstructorMap.get_entry(name, m2)) {
          | Some(Some(last)) => parts(~first, ~last)
          | Some(None)
          | None => false
          }
        | Variant(_, _, None)
        | BadEntry(_) => false
        }
      )
    /* Consistent, so a recursive type's unrolling has the other's form. */
    | (Rec(_), _)
    | (_, Rec(_)) => through_unrolling()
    /* Bound by the two types' binders, or equal: neither holds a list. */
    | (Var(_), Var(_))
    | (Atom(_), Atom(_)) => false
    | _ => true
    };
  };
let overrides = overrides_past([]);

/* The meet of two casts in a row. A self-loop has none. */
let meet_of_casts = (t1: Typ.t, t2: Typ.t): option(Typ.t) =>
  if (Typ.fast_equal(t1, t2)) {
    Some(t2);
  } else {
    let* _ = Typ.unroll(t1);
    let* _ = Typ.unroll(t2);
    Typ.meet(Ctx.empty, t1, t2);
  };

let is_unknown = (ty: Typ.t): bool =>
  switch (Typ.term_of(ty)) {
  | Unknown(_) => true
  | _ => false
  };

/* Whether a cast to `ty` leaves every value as it is that a cast to `from` has
   left as it is: the elements of a list that carries `from`, for which nobody
   then has to go through them. `from` says all that `ty` does, and no list in
   an element would carry less from there on. */
let leaves_as_is = (~from: Typ.t, ty: Typ.t): bool =>
  is_unknown(ty)
  || Typ.fast_equal(from, ty)
  || Typ.is_more_precise(Ctx.empty, from, ty)
  && !overrides(~first=from, ~last=ty);

/* `d` under one more cast, where `d` is not evaluated yet and may be never:
   the body and the parameter of a function that is cast. Casts that are one
   become one; of others in a row, a type is kept only where it is first and
   where it is last, since what it checks between the two is checked, and
   what it says of a list's elements is said again. So however often a
   function is cast, it holds no more than two casts to each type.
   `split` takes the outermost cast off; `recast(d, d', t)` is `d`, a cast,
   with another operand and type, and `d`'s id, which a probe may be on.
   `inner_first` is the order in which the casts apply: a parameter's go from
   the outside in. */
let add_cast =
    (
      ~split: 'd => option(('d, Typ.t)),
      ~cast: ('d, Typ.t) => 'd,
      ~recast: ('d, 'd, Typ.t) => 'd,
      ~inner_first: bool,
      d: 'd,
      t: Typ.t,
    )
    : 'd => {
  let rec has = (t, d) =>
    switch (split(d)) {
    | Some((d, t')) => Typ.fast_equal(t', t) || has(t, d)
    | None => false
    };
  let rec without_middle = (t, d) =>
    switch (split(d)) {
    | Some((d', t')) when has(t, d') =>
      let rest = without_middle(t, d');
      if (Typ.fast_equal(t', t)) {
        rest;
      } else if (phys_equal(rest, d')) {
        d;
      } else {
        recast(d, rest, t');
      };
    | Some(_)
    | None => d
    };
  let apart = () => cast(without_middle(t, d), t);
  switch (split(d)) {
  /* What is cast to `?` stays as it is. */
  | _ when is_unknown(t) => d
  | Some((d', t')) =>
    let (first, last) = inner_first ? (t', t) : (t, t');
    switch (meet_of_casts(t', t)) {
    | Some(met) when !overrides(~first, ~last) =>
      let rest = without_middle(met, d');
      Typ.fast_equal(met, t') && phys_equal(rest, d')
        ? d : recast(d, rest, met);
    | Some(_)
    | None => apart()
    };
  | None => apart()
  };
};

let add_cast_exp: (DHExp.t, Typ.t) => DHExp.t =
  add_cast(
    ~split=
      d =>
        switch (DHExp.term_of(d)) {
        | Asc(d, t) => Some((d, t))
        | _ => None
        },
    ~cast=(d, t) => Asc(d, t) |> DHExp.fresh,
    ~recast=
      (d, d', t) =>
        IdTagged.fast_copy(DHExp.rep_id(d), Asc(d', t) |> DHExp.fresh),
    ~inner_first=true,
  );

let add_cast_pat: (DHPat.t, Typ.t) => DHPat.t =
  add_cast(
    ~split=
      p =>
        switch (DHPat.term_of(p)) {
        | Asc(p, t) => Some((p, t))
        | _ => None
        },
    ~cast=IdTagged.FreshGrammar.Pat.asc,
    ~recast=
      (p, p', t) =>
        IdTagged.fast_copy(
          DHPat.rep_id(p),
          IdTagged.FreshGrammar.Pat.asc(p', t),
        ),
    ~inner_first=false,
  );

/* Whether `d`, stuck under casts, is a value, or a cons or append that is stuck
   on a hole, which is a list whatever fills it. The first of its casts has then
   failed, and fails whatever comes after it. Anything else, a hole for one,
   may still be filled with a value that passes some of its casts and fails at
   others, or with a list that has its type by the last, so all that they ask
   has to stay. */
let rec is_stuck_value = (d: DHExp.t): bool =>
  switch (DHExp.term_of(d)) {
  | Asc(d, _) => is_stuck_value(d)
  | Atom(_)
  | ListLit(_)
  | Cons(_)
  | ListConcat(_)
  | Tuple(_)
  | TupLabel(_)
  | Fun(_)
  | TypFun(_)
  | Closure(_, { term: Fun(_) | TypFun(_), _ })
  | Constructor(_)
  | Ap(_, { term: Constructor(_), _ }, _) => true
  /* Not surely one. */
  | _ => false
  };

/* What `d`, stuck under casts, was before it was cast on from `t`. */
let rec back_to = (t: Typ.t, d: DHExp.t): option(DHExp.t) =>
  switch (DHExp.term_of(d)) {
  | Asc(_, t') when Typ.fast_equal(t', t) => Some(d)
  | Asc(d, _) => back_to(t, d)
  /* Never cast to `t`. */
  | _ => None
  };

/* `d`, stuck under casts and not a value, under one to `t` too, if a cast to
   `t` between the first and this one can go: see add_cast. None if there is
   none. So however often it is cast on, it holds no more than two casts to each
   type. */
let cast_on = (t: Typ.t, d: DHExp.t): option(DHExp.t) => {
  let cast = add_cast_exp(d, t);
  switch (DHExp.term_of(cast)) {
  | Asc(d', _) when phys_equal(d', d) => None
  /* It holds a cast less. */
  | _ => Some(cast)
  };
};

/* Whether `d` is plainly a value of type `t` already: a literal, or a list
   that carries the type, whose elements have been cast to it. */
let has_type = (d: DHExp.t, t: Typ.t): bool =>
  switch (DHExp.term_of(d), Typ.term_of(t)) {
  | (Atom(value), Atom(cls)) => Atom.equal_cls(Atom.cls_of_t(value), cls)
  | (ListLit((_, ty0)), List(ty)) => Typ.fast_equal(ty0, ty)
  /* Not plain. */
  | _ => false
  };

let rec transition = (~recursive=false, d: DHExp.t): option(DHExp.t) => {
  let recur = (d: DHExp.t): DHExp.t =>
    if (recursive) {
      transition(~recursive, d) |> Option.value(~default=d);
    } else {
      d;
    };
  switch (DHExp.term_of(d)) {
  | Asc(e, t) =>
    /* A self-loop ascribes nothing, so the ascription is stuck. */
    let* t_unrolled = Typ.unroll(t);
    switch (DHExp.term_of(e), Typ.term_of(t_unrolled)) {
    /* What is cast to `?` stays as it is. */
    | (_, Unknown(_)) => Some(e)
    /* Two casts are one, to the meet of their types, unless the second gives
       a list another element type than the meet's: then the first has to be
       taken first. Unless ~recursive, that is for the evaluator to do, which
       evaluates the operand of a cast that is stuck here. A value that is
       stuck there has no elements to cast, so its casts are one after all;
       and if their types do not meet, casting it back to a type it was stuck
       at before gives it back as it was then. So a stuck value holds no two
       casts to one type, and none in a row that agree. A hole can become a
       list, so it keeps such casts too, but no three to one type. */
    | (Asc(e', t'), _) =>
      let met = meet_of_casts(t', t);
      let merged = met =>
        Some(
          recur(
            IdTagged.fast_copy(
              DHExp.rep_id(e),
              Asc(e', met) |> DHExp.fresh,
            ),
          ),
        );
      switch (met) {
      | Some(met) when !overrides(~first=t', ~last=t) => merged(met)
      | Some(_)
      | None when !recursive => None
      | _ =>
        switch (transition(~recursive, e), met) {
        | (Some(e), _) => Some(recur(Asc(e, t) |> DHExp.fresh))
        | (None, _) when !is_stuck_value(e') =>
          cast_on(t, e) |> Option.map(~f=recur)
        | (None, Some(met)) => merged(met)
        | (None, None) => back_to(t, e')
        }
      };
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
      let p' = add_cast_pat(p, t1);
      let body' = add_cast_exp(body, t2);
      phys_equal(p', p) && phys_equal(body', body)
        ? Some(e)
        : Some(
            IdTagged.fast_copy(
              DHExp.rep_id(e),
              Fun(p', body', closure_ty, name) |> DHExp.fresh,
            ),
          );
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
    | (Atom(_), Atom(_)) => has_type(e, t_unrolled) ? Some(e) : None
    /* A list's elements have been cast to the type it carries. Without
       ~recursive this is a step the stepper shows, on each element. */
    | (ListLit(_), List(_)) when recursive && has_type(e, t_unrolled) =>
      Some(e)
    | (ListLit((ds, from)), List(ty))
        when recursive && leaves_as_is(~from, ty) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          ListLit((ds, ty)) |> DHExp.fresh,
        ),
      )
    | (ListLit((ds, _)), List(ty)) =>
      let ds' = List.map(~f=d => recur(Asc(d, ty) |> DHExp.fresh), ds);
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          ListLit((ds', ty)) |> DHExp.fresh,
        ),
      );
    | (Cons(d1, d2, ty0), List(ty)) =>
      let d1' = recur(Asc(d1, ty) |> DHExp.fresh);
      let d2' = recur(Asc(d2, t) |> DHExp.fresh);
      phys_equal(d1', d1) && phys_equal(d2', d2) && Typ.fast_equal(ty0, ty)
        ? Some(e)
        : Some(
            IdTagged.fast_copy(
              DHExp.rep_id(e),
              Cons(d1', d2', ty) |> DHExp.fresh,
            ),
          );
    | (TypFun(tp, body, name), Poly(tp', t')) =>
      let new_ty: Typ.t =
        switch (TPat.tyvar_of_utpat(tp)) {
        | Some(tyvar) => Var(tyvar) |> Typ.temp
        | None => Unknown(Internal) |> Typ.temp
        };
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          TypFun(tp, add_cast_exp(body, Typ.subst(new_ty, tp', t')), name)
          |> DHExp.fresh,
        ),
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
      let entry = ConstructorMap.get_entry(c, m);
      switch (entry) {
      | Some(Some(t')) =>
        let payload' = recur(Asc(payload, t') |> DHExp.fresh);
        phys_equal(payload', payload)
          ? Some(e)
          : Some(
              IdTagged.fast_copy(
                DHExp.rep_id(e),
                Ap(dir, con, payload') |> DHExp.fresh,
              ),
            );
      | Some(None)
      | None => None
      };
    | (Constructor(_, Some(Some(ty_con))), _)
        when consistent_by_hash(ty_con, t) =>
      Some(e)
    | (ProofObject(e1), ProofOf(e2))
        when Exp.fast_equal_ignoring_list_types(e1, e2) =>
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
    | (ListConcat(d1, d2, _), List(ty)) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          ListConcat(
            recur(Asc(d1, t) |> DHExp.fresh),
            recur(Asc(d2, t) |> DHExp.fresh),
            ty,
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

let rec transition_multiple = (d: DHExp.t): DHExp.t => {
  switch (transition(~recursive=true, d)) {
  | Some(d'') => transition_multiple(d'')
  | None => d
  };
};

/* The value `d`, cast to `t`. */
let cast = (d: DHExp.t, t: Typ.t): DHExp.t =>
  has_type(d, t) ? d : transition_multiple(Asc(d, t) |> DHExp.fresh);

/* The elements `ds` of a list that carries `from`, cast to `ty`. */
let cast_elements =
    (ds: list(DHExp.t), ~from: Typ.t, ty: Typ.t): list(DHExp.t) =>
  leaves_as_is(~from, ty) ? ds : List.map(ds, ~f=cast(_, ty));
