/*
   Matched type judgements (▷): extract expected shapes from the heads of types.
   Prefer these over ad hoc `Typ.written_term` switches — parens, unknowns, SynSwitch.
 */

open Typ;

let head = (ctx: Ctx.t, ty: Typ.t): Typ.t =>
  is_own_head(ty) ? ty : Typ.head(ctx, ty);

let atom = (ctx, ty) =>
  switch (view(ctx, ty)) {
  | Atom(cls) => Some(cls)
  | _ => None
  };

let arrow = (ctx, ty) =>
  switch (view(ctx, ty)) {
  | Arrow(ty_in, ty_out) => Some((ty_in, ty_out))
  | Unknown(SynSwitch) =>
    Some((Unknown(SynSwitch) |> temp, Unknown(SynSwitch) |> temp))
  /* No other head has the form of an arrow type. */
  | _ => None
  };

let arrow_tolerant = (ctx, ty) =>
  arrow(ctx, ty)
  |> Option.value(
       ~default=(Unknown(Internal) |> temp, Unknown(Internal) |> temp),
     );

let poly_pair = (ctx, ty) =>
  switch (view(ctx, ty)) {
  | Poly(t, ty) => Some((Some(t), ty))
  | Unknown(SynSwitch) => Some((None, Unknown(SynSwitch) |> temp))
  /* No other head has the form of a polymorphic type. */
  | _ => None
  };

let poly_pair_tolerant = (ctx, ty) =>
  poly_pair(ctx, ty)
  |> Option.value(~default=(None, Unknown(Internal) |> temp));

/* The elements arranged as the product's fields are, by what each says about
   its label (TupleEntry.arrange), and the fields */
let prod_strict
    : type a.
        (Ctx.t, list(a), a => TupleEntry.claim, Typ.t) =>
        (list(a), option(list(TupleEntry.t(Typ.t)))) =
    (ctx: Ctx.t, es, claim, ty: Typ.t) => {
  switch (view(ctx, ty)) {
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
    |> Option.value(
         ~default=
           List.init(List.length(es), ~f=_ =>
             Grammar.Unlabeled(Unknown(Internal) |> temp)
           ),
       ),
  );
};

let list_strict = (ctx, ty) =>
  switch (view(ctx, ty)) {
  | List(ty) => Some(ty)
  | Unknown(SynSwitch) => Some(Unknown(SynSwitch) |> temp)
  /* No other head has the form of a list type. */
  | _ => None
  };

let list_tolerant = (ctx, ty) =>
  list_strict(ctx, ty) |> Option.value(~default=Unknown(Internal) |> temp);

/* Ok: the component types at the requested arity. Error: the arity the type
   actually has, when it disagrees. */
let args = (ctx, ty, arity): result(list(TupleEntry.t(Typ.t)), int) => {
  switch (view(ctx, ty)) {
  | Prod(tys) when List.length(tys) == arity => Ok(tys)
  | Prod(tys) => Error(List.length(tys))
  | _ when arity == 1 => Ok([Grammar.Unlabeled(ty)])
  | Unknown(_) =>
    Ok(
      List.init(arity, ~f=_ => Grammar.Unlabeled(Unknown(Internal) |> temp)),
    )
  /* Any type but a tuple type is one argument. */
  | _ => Error(1)
  };
};

type ana_ctr_decl =
  | NotInAna
  | DeclaredInAna(option(Id.t));

/* Look for the expected sum through arrows. A recursive arrow can
   grow its arguments forever, so stop at a repeated definition site. */
let constructor = (ctx, name, ana) => {
  let rec find_sum = (seen, ty: Typ.t) =>
    switch (is_own_head(ty) ? Some(view(ctx, ty)) : None) {
    /* A written arrow needs no unfolding or recursion check. */
    | Some(Arrow(_, out)) => find_sum(seen, out)
    | Some(Sum(sums)) => (ty, Some(sums))
    | Some(Unknown(Hole(MultiHole(_)))) => (
        ty,
        get_sum_constructors(ctx, ty),
      )
    | Some(
        Unknown(_) | Atom(_) | DrvQuoteTy(_) | Label(_) | List(_) | Prod(_) |
        TypAbs(_) |
        Poly(_) |
        Sig(_) |
        TypTuple(_) |
        Variable(_) |
        Hidden(_),
      ) => (
        ty,
        None,
      )
    /* Ask for the sum first so a named sum is only unfolded once. */
    | None =>
      switch (get_sum_constructors(ctx, ty)) {
      | Some(_) as sums => (ty, sums)
      | None =>
        switch (view(ctx, ty)) {
        | Arrow(_, out) =>
          switch (recursive_site(ctx, ty)) {
          | Some(id) when List.mem(seen, id, ~equal=Id.equal) => (ty, None)
          | Some(id) => find_sum([id, ...seen], out)
          | None => find_sum(seen, out)
          }
        | Unknown(_)
        | Atom(_)
        | DrvQuoteTy(_)
        | Label(_)
        | List(_)
        | Prod(_)
        | Sum(_)
        | TypAbs(_)
        | Poly(_)
        | Sig(_)
        | TypTuple(_)
        | Variable(_)
        | Hidden(_) => (ty, None)
        }
      }
    };
  let (result, sums) = find_sum([], ana);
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
