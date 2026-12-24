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
let unchanged = (ds: list('a), ds': list('a)): bool =>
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

/* Whether an expression is a function form, and whether consistent Arrow
   ascriptions on it are kept on the value (BuiltinFun, DeferredAp) or
   reduced away by transition (Fun, Constructor). */
type fn_kind =
  | NotFunction
  | ReducedCast
  | KeptCast;

/* The values that a value is made of, or None for a term that is no value yet,
   such as a call or a hole */
let rec parts_of_value = (d: DHExp.t): option(list(DHExp.t)) =>
  switch (DHExp.term_of(d)) {
  | Tuple(es) => Some(List.map(es, ~f=TupleEntry.value))
  | ListLit(ds) => Some(ds)
  | Cons(d1, d2) => Some([d1, d2])
  | Atom(_)
  | Fun(_)
  | TypFun(_)
  | BuiltinFun(_)
  | LabelLit(_)
  | DrvQuote(_)
  | ProofObject(_)
  | DeferredAp(_) => Some([])
  /* A meta constructor stands for any term (Equality) */
  | Constructor(name, _) =>
    String.is_prefix(name, ~prefix="$") ? None : Some([])
  | Ap(_, { term: Constructor(name, _), _ }, d) =>
    String.is_prefix(name, ~prefix="$") ? None : Some([d])
  | Closure(_, d) => parts_of_value(d)
  /* A function may have its own type with it, as a partial application has. Any
     other cast has failed. */
  | Asc(d, { term: Arrow(_), _ })
      when
        switch (fn_kind(d)) {
        | ReducedCast
        | KeptCast => true
        | NotFunction => false
        } =>
    Some([])
  | Asc(_)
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
  }
and fn_kind = (d: DHExp.t): fn_kind =>
  switch (DHExp.term_of(d)) {
  | Closure(_, d) => fn_kind(d)
  | Fun(_)
  | Constructor(_) => ReducedCast
  | BuiltinFun(_)
  | DeferredAp(_) => KeptCast
  /* None of these is called as it is. */
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | TypFun(_)
  | Tuple(_)
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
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
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | Match(_)
  | Asc(_)
  | TupleExtension(_)
  | Module(_)
  | ModuleExp(_) => NotFunction
  };

/* Whether a value cast to a tuple type of one labeled entry, `field`, is that
   entry's value: 1 at (a=Int) is (a=1). Statics lifts a value by its type; one
   whose type it did not know is lifted here, by the same rule
   (Statics.uexp_to_info_map): any value but a tuple of one entry that is, or
   may yet be, the field itself, or that only has the wrong label for it. A
   term that is no value yet may still turn out to be the tuple, so it waits. A
   function goes into the tuple with its closure and its type. */
let is_value_of_field = (field: TupleEntry.t(Typ.t), d: DHExp.t): bool =>
  switch (DHExp.term_of(d)) {
  | Tuple([entry]) =>
    !
      TupleEntry.may_line_up(
        Typ.label_claim(field),
        TupleEntry.value_claim(entry),
      )
    && !
         LabeledTupleStaticsHelpers.is_no_tuple(
           Ctx.empty,
           TupleEntry.value(field),
         )
  /* any other form */
  | _ => Option.is_some(parts_of_value(d))
  };

/* Whether nothing in `d` is still to run or to be filled in, nor is a cast that
   failed. What a function does when it is called is not looked at. */
let rec is_finished = (d: DHExp.t): bool =>
  switch (DHExp.term_of(d)) {
  | Closure(_, d) => is_finished(d)
  /* `_=` is dropped from a tuple of two or more entries (below). */
  | Tuple(es)
      when
        List.exists(es, ~f=TupleEntry.label_unknown)
        || List.length(es) >= 2
        && List.exists(es, ~f=TupleEntry.is_explicit_nonlabel) =>
    false
  /* It has yet to become a list. */
  | Cons(_) => false
  /* A partial application's callee and given arguments run before it is
     finished, and a label hole leaves it waiting. */
  | DeferredAp(fn, args) =>
    !List.exists(args, ~f=TupleEntry.label_unknown)
    && is_finished(fn)
    && List.for_all(
         args,
         ~f=e => {
           let v = TupleEntry.value(e);
           Exp.is_deferral(v) || is_finished(v);
         },
       )
  /* Consistent arrow casts on Fun and Constructor are reduced away by
     transition, so any remaining one is unstepped or stuck. */
  | Asc(d, { term: Arrow(_), _ }) =>
    switch (fn_kind(d)) {
    | KeptCast => is_finished(d)
    | ReducedCast
    | NotFunction => false
    }
  /* any other form */
  | _ => Option.exists(parts_of_value(d), ~f=List.for_all(~f=is_finished))
  };

/* Drop `_=` when a tuple of 2+ entries is finished; None if nothing changes. */
let drop_explicit_nonlabel =
    (entries: list(TupleEntry.t(DHExp.t)))
    : option(list(TupleEntry.t(DHExp.t))) =>
  if (List.length(entries) >= 2
      && List.exists(entries, ~f=TupleEntry.is_explicit_nonlabel)
      && !List.exists(entries, ~f=TupleEntry.label_unknown)
      && List.for_all(entries, ~f=e => is_finished(TupleEntry.value(e)))) {
    Some(TupleEntry.drop_explicit_nonlabel(entries));
  } else {
    None;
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
    /* At the type as written, as in statics: a recursive type that unrolls to
       such a tuple would lift without end. The tuple is new, and the value
       keeps its id as the entry's. */
    | (_, Prod([Labeled(_, { term: Label(name), _ }, ty) as field]))
        when
          Option.is_some(
            LabeledTupleStaticsHelpers.sole_labeled_field(Ctx.empty, t),
          )
          && is_value_of_field(field, e) =>
      Some(
        Tuple([TupleEntry.labeled(name, recur(Asc(e, ty) |> DHExp.fresh))])
        |> DHExp.fresh,
      )
    // This is only necessary because sometimes we add two ascriptions and aren't marking it as a non-value
    | (Asc(e', t'), _) =>
      let* t'_unrolled = Typ.unroll(t');
      /* The inner one may be stuck on a label hole, and the outer one must not
         undo that. The types meet as they are written, as two recursive ones
         meet at a recursive one. Two that are the same are one, also with a
         label hole. */
      let* met =
        Typ.fast_equal(t, t')
          ? Some(t) : Typ.meet(~labels_known=true, Ctx.empty, t, t');
      /* Nor may it undo that no value is lifted at a recursive type (below).
         At what the two meet at, one would be, so the inner one goes first:
         the outer one is for the tuple it gives, or waits as long as it is
         stuck. */
      let is_lifted_at = ty =>
        Option.is_some(
          LabeledTupleStaticsHelpers.sole_labeled_field(Ctx.empty, ty),
        );
      !phys_equal(t'_unrolled, t') && is_lifted_at(met)
        ? transition(~recursive, e)
          |> Option.map(~f=e => recur(Asc(e, t) |> DHExp.fresh))
        : Some(
            recur(
              IdTagged.fast_copy(
                DHExp.rep_id(e),
                Asc(e', met) |> DHExp.fresh,
              ),
            ),
          );
    | (_, Parens(t)) =>
      /* Of a normalized type only an entry's `(?)` has parentheses. e as it
         is, not a fresh copy: its id is kept, as everywhere here, and an e
         that already has the type comes back as itself. */
      transition(~recursive, Asc(e, t) |> DHExp.fresh)
    /* At the type as written too: unrolled, the function would be put into a
       tuple here, inside the closure, where nothing finds the tuple. */
    | (Closure(ce, d), _) =>
      transition(~recursive, Asc(d, t) |> DHExp.fresh)
      |> Option.map(~f=d => Closure(ce, d) |> DHExp.fresh)
    | (Fun(p, body, closure_ty, name), Arrow(t1, t2)) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          IdTagged.FreshGrammar.(
            Exp.(fn(Pat.(asc(p, t1)), asc(body, t2), closure_ty, name))
          ),
        ),
      )
    | (Tuple(es), Prod(tys)) when List.length(es) == List.length(tys) =>
      /* Labels that do not fit leave the ascription stuck, as a size mismatch
         does. So does a label not known yet: filling it in could make them
         differ, and a cast that goes through must still go through once its
         holes are filled. An entry without a label gets none here: the type
         gives its labels only to a tuple that is written out, in statics.
         Entries whose names are those of the type in another order are put
         in its order. */
      let* arranged =
        switch (
          TupleEntry.line_up_all(
            List.map(es, ~f=TupleEntry.value_claim),
            List.map(tys, ~f=Typ.label_claim),
          )
        ) {
        | Fit(_) => Some(es)
        | MayFit(_) => None
        | Misfit =>
          TupleEntry.in_order_of_names(
            ~place=Typ.label_claim,
            ~entry=TupleEntry.value_claim,
            tys,
            es,
          )
        };
      let es' =
        List.map2_exn(arranged, tys, ~f=(entry, ty) =>
          TupleEntry.map(
            v => recur(Asc(v, TupleEntry.value(ty)) |> DHExp.fresh),
            entry,
          )
        );
      let (dropped, es') =
        switch (drop_explicit_nonlabel(es')) {
        | Some(es') => (true, es')
        | None => (false, es')
        };
      Some(
        !dropped
        && unchanged(arranged, es)
        && unchanged(
             List.map(~f=TupleEntry.value, es),
             List.map(~f=TupleEntry.value, es'),
           )
          ? e
          : IdTagged.fast_copy(DHExp.rep_id(e), Tuple(es') |> DHExp.fresh),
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
    | (LabelLit(l), Label(l')) when String.equal(l, l') => Some(e)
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
      let new_ty: Typ.t =
        switch (TPat.tyvar_of_utpat(tp)) {
        | Some(tyvar) => Var(tyvar) |> Typ.temp
        | None => Unknown(Internal) |> Typ.temp
        };
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          TypFun(
            tp,
            recur(Asc(body, Typ.subst(new_ty, tp', t')) |> DHExp.fresh),
            name,
          )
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
          Forward,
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
                Ap(Forward, con, payload') |> DHExp.fresh,
              ),
            );
      | Some(None)
      | None => None
      };
    | (Constructor(_, Some(Some(ty_con))), _)
        when consistent_by_hash(ty_con, t) =>
      Some(e)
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
    | (Var(_), _)
    | (Ap(_), _)
    | (DeferredAp(_), _)
    | (Deferral(_), _)
    | (LivelitName(_), _)
    | (TupleExtension(_, _), _)
    | (ListConcat(_), _) => None
    // These are handled above and must have the wrong type
    | (Atom(_), _)
    | (LabelLit(_), _)
    | (DrvQuote(_), _)
    | (ListLit(_), _)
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

let rec input_type = (fn: DHExp.t): option(Typ.t) =>
  switch (DHExp.term_of(fn)) {
  | Closure(_, fn) => input_type(fn)
  | Fun(_, _, ty, _) => ty
  /* Nothing else has its own type with it. */
  | _ => None
  };

/* The argument `d` of a call that is stuck, cast to the type that `fn` takes, if
   that asks for labels: the cast puts values into tuples of one label, or it
   fails and shows the labels asked for. d has to be finished: a cast goes into
   the branches of an `if`, which would be cast again, and the call waits for a
   label that is a hole. The call may also be stuck for another reason, and is
   then left as it is, or its argument would be cast without end. */
let cast_to_labels = (~fn: DHExp.t, d: DHExp.t): option(DHExp.t) => {
  let* ty = input_type(fn);
  if (LabeledTupleStaticsHelpers.asks_for_labels(Ctx.empty, ty)
      && is_finished(d)) {
    let cast = Asc(d, ty) |> DHExp.fresh;
    let d' = transition_multiple(cast);
    is_finished(d') && Equality.ignoring_ascriptions.exp(d, d')
      ? None : Some(cast);
  } else {
    None;
  };
};
