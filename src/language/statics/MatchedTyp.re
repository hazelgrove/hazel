/*
   Matched type judgements (▷): extract expected shapes from types after WHNF,
   with a recursive type unfolded until its shape shows (unfold_recursive).
   Prefer these over ad hoc `Typ.term_of` switches — parens, unknowns, SynSwitch.
 */

open Typ;

/* A loop has no shape, and stays the type it is. */
let head = (ctx: Ctx.t, ty: Typ.t): Typ.t =>
  is_own_head(ty)
    ? ty
    : Option.value_or_thunk(unfold_recursive(ctx, ty), ~default=() =>
        weak_head_normalize(ctx, ty)
      );

let rec atom = (ctx, ty) =>
  switch (term_of(head(ctx, ty))) {
  | Parens(ty)
  | Projector(_, ty) => atom(ctx, ty)
  | Atom(cls) => Some(cls)
  | _ => None
  };

let rec arrow = (ctx, ty) =>
  switch (term_of(head(ctx, ty))) {
  | Parens(ty) => arrow(ctx, ty)
  | Arrow(ty_in, ty_out) => Some((ty_in, ty_out))
  | Unknown(SynSwitch) =>
    Some((Unknown(SynSwitch) |> temp, Unknown(SynSwitch) |> temp))
  /* No other head has the form of an arrow type. */
  | _ => None
  };

let arrow_tolerant = (ctx, ty) =>
  arrow(ctx, ty)
  |> Option.value_or_thunk(~default=() =>
       (part_of_unknown(Param, ty), part_of_unknown(Result, ty))
     );

let rec poly_pair = (ctx, ty) =>
  switch (term_of(head(ctx, ty))) {
  | Parens(ty) => poly_pair(ctx, ty)
  | Poly(t, ty) => Some((Some(t), ty))
  | Unknown(SynSwitch) => Some((None, Unknown(SynSwitch) |> temp))
  /* No other head has the form of a polymorphic type. */
  | _ => None
  };

let poly_pair_tolerant = (ctx, ty) =>
  poly_pair(ctx, ty)
  |> Option.value_or_thunk(~default=() => (None, part_of_unknown(Other, ty)));

/* The outermost `poly`s of [ty], each instantiated by [args_of], which is given
   its binders and the number of those before. Keep the rest when
   [stop] accepts the type at a group boundary. */
let instantiate_polys =
    (
      ctx: Ctx.t,
      ty: Typ.t,
      ~stop,
      ~args_of: (int, list(TPat.t)) => list(Typ.t),
    )
    : (list(list(Typ.t)), Typ.t) => {
  /* As for an implicit typfun, unfold a recursive head only once
     along a chain of polys. Its arguments can grow on every turn. */
  let rec go = (i, groups, seen, ty) => {
    let binder =
      Typ.recursive_binder(Typ.weak_head_normalize(ctx, ty))
      |> Option.map(~f=TPat.rep_id);
    switch (head(ctx, ty).term) {
    | Poly(tp, _)
        when
          stop(i, ty)
          || TPat.binds_any_number(tp)
          || Option.exists(binder, ~f=List.mem(seen, ~equal=Id.equal)) => (
        List.rev(groups),
        ty,
      )
    | Poly(tp, body) =>
      let binders = TPat.binders_of(tp);
      let args = args_of(i, binders);
      go(
        i + List.length(binders),
        [args, ...groups],
        Option.to_list(binder) @ seen,
        Typ.subst_many(args, binders, body),
      );
    /* Only a `poly` takes type arguments. */
    | _ => (List.rev(groups), ty)
    };
  };
  go(0, [], [], ty);
};

/* The elements arranged as the product's fields are, by what each says about
   its label (TupleEntry.arrange), and the fields */
let rec prod_strict
        : type a.
            (Ctx.t, list(a), a => TupleEntry.claim, Typ.t) =>
            (list(a), option(list(TupleEntry.t(Typ.t)))) =
        (ctx: Ctx.t, es, claim, ty: Typ.t) => {
  switch (term_of(head(ctx, ty))) {
  | Parens(ty) => prod_strict(ctx, es, claim, ty)
  | Prod(tys) =>
    if (List.length(es) != List.length(tys)) {
      (es, None);
    } else {
      (
        TupleEntry.arrange(~place=label_claim, ~entry=claim, tys, es),
        Some(tys),
      );
    }
  | Unknown(SynSwitch) => (
      es,
      Some(
        List.init(List.length(es), ~f=_ =>
          Grammar.Unlabeled(Unknown(SynSwitch) |> temp)
        ),
      ),
    )
  /* No other head has the form of a tuple type. */
  | _ => (es, None)
  };
};

let prod = (ctx, es, claim, ty) => {
  let (es, tys_opt) = prod_strict(ctx, es, claim, ty);
  (
    es,
    tys_opt
    |> Option.value_or_thunk(~default=() =>
         List.init(List.length(es), ~f=i =>
           Grammar.Unlabeled(
             part_of_unknown(Entry(i, List.length(es)), ty),
           )
         )
       ),
  );
};

let rec list_strict = (ctx, ty) =>
  switch (term_of(head(ctx, ty))) {
  | Parens(ty) => list_strict(ctx, ty)
  | List(ty) => Some(ty)
  | Unknown(SynSwitch) => Some(Unknown(SynSwitch) |> temp)
  /* No other head has the form of a list type. */
  | _ => None
  };

let list_tolerant = (ctx, ty) =>
  list_strict(ctx, ty)
  |> Option.value_or_thunk(~default=() => part_of_unknown(Element, ty));

/* Ok: the component types at the requested arity. Error: the arity the type
   actually has, when it disagrees. */
let rec args = (ctx, ty, arity): result(list(TupleEntry.t(Typ.t)), int) => {
  switch (term_of(head(ctx, ty))) {
  | Parens(ty) => args(ctx, ty, arity)
  | Prod(tys) when List.length(tys) == arity => Ok(tys)
  | Prod(tys) => Error(List.length(tys))
  | _ when arity == 1 => Ok([Grammar.Unlabeled(ty)])
  | Unknown(_) =>
    Ok(
      List.init(arity, ~f=i =>
        Grammar.Unlabeled(part_of_unknown(Entry(i, arity), ty))
      ),
    )
  /* Any type but a tuple type is one argument. */
  | _ => Error(1)
  };
};

type ana_ctr_decl =
  | NotInAna
  | DeclaredInAna(option(Id.t));

/* A constructor stands for a sum or takes one payload to a sum. Look
   through recursion for both shapes, and stop after that one arrow:
   the result of a recursive arrow can itself be an arrow forever. */
let constructor = (ctx, name, ana) => {
  let exposed = head(ctx, ana);
  let (result, sums) =
    switch (exposed.term) {
    | Arrow(_, out) => (out, get_sum_constructors(ctx, out))
    /* Only an arrow can supply a separate result type. */
    | _ => (ana, get_sum_constructors(ctx, exposed))
    };
  let variant = (v: ConstructorMap.variant(Typ.t)) =>
    switch (v) {
    | Variant(ctr, { ids, _ }, payload) when Constructor.equal(ctr, name) =>
      let id =
        switch (ids) {
        | [id, ..._] when !Id.equal(id, Id.invalid) => Some(id)
        | []
        | [_, ..._] => None
        };
      let typ =
        switch (payload) {
        | Some(ty) => Arrow(ty, result) |> temp
        | None => result
        };
      Some((DeclaredInAna(id), Some(typ)));
    | Variant(_)
    | BadEntry(_) => None
    };
  Option.bind(sums, ~f=List.find_map(~f=variant))
  |> Option.value(~default=(NotInAna, None));
};

let ana_ctr_decl = (ctx, name, ana) => fst(constructor(ctx, name, ana));
