/*
   Matched type judgements (▷): extract expected shapes from types after WHNF,
   with a recursive type unrolled so that its shape is its unrolling's.
   Prefer these over ad hoc `Typ.term_of` switches — parens, unknowns, SynSwitch.
 */

open Typ;

/* Unroll a type already in weak head normal form. A self-loop has no
   unrolling and stays a Rec, which has no shape. */
let head_of_whnf = (ctx: Ctx.t, ty: Typ.t): Typ.t =>
  switch (term_of(ty)) {
  | Rec(_) =>
    switch (unroll(ty)) {
    | Some(ty) => weak_head_normalize(ctx, ty)
    | None => ty
    }
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Var(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | Prod(_)
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Parens(_)
  | Projector(_)
  | Poly(_)
  | ProofOf(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => ty
  };

let head = (ctx: Ctx.t, ty: Typ.t): Typ.t =>
  head_of_whnf(ctx, weak_head_normalize(ctx, ty));

let rec arrow = (ctx, ty) =>
  switch (term_of(head(ctx, ty))) {
  | Parens(ty) => arrow(ctx, ty)
  | Arrow(ty_in, ty_out) => Some((ty_in, ty_out))
  | Unknown(SynSwitch) =>
    Some((Unknown(SynSwitch) |> temp, Unknown(SynSwitch) |> temp))
  | _ => None
  };

let arrow_tolerant = (ctx, ty) =>
  arrow(ctx, ty)
  |> Option.value(
       ~default=(Unknown(Internal) |> temp, Unknown(Internal) |> temp),
     );

let rec poly_pair = (ctx, ty) =>
  switch (term_of(head(ctx, ty))) {
  | Parens(ty) => poly_pair(ctx, ty)
  | Poly(t, ty) => Some((Some(t), ty))
  | Unknown(SynSwitch) => Some((None, Unknown(SynSwitch) |> temp))
  | _ => None
  };

let poly_pair_tolerant = (ctx, ty) =>
  poly_pair(ctx, ty)
  |> Option.value(~default=(None, Unknown(Internal) |> temp));

let rec prod_strict
        : type a.
            (
              Ctx.t,
              list(a),
              a => option((string, a)),
              Typ.t,
              (string, a) => a
            ) =>
            (list(a), option(list(Typ.t))) =
        (ctx: Ctx.t, es, get_label_es, ty: Typ.t, constructor) => {
  switch (term_of(head(ctx, ty))) {
  | Parens(ty) => prod_strict(ctx, es, get_label_es, ty, constructor)
  | Prod(tys: list(Typ.t)) =>
    if (List.length(es) != List.length(tys)) {
      (es, None);
    } else {
      (
        LabeledTuple.rearrange(
          match_tup_label,
          get_label_es,
          tys,
          es,
          constructor,
        ),
        Some(tys),
      );
    }
  | Unknown(SynSwitch) => (
      es,
      Some(List.init(List.length(es), ~f=_ => Unknown(SynSwitch) |> temp)),
    )
  | _ => (es, None)
  };
};

let prod = (ctx, es, get_label_es, ty, constructor) => {
  let (es, tys_opt) = prod_strict(ctx, es, get_label_es, ty, constructor);
  (
    es,
    tys_opt
    |> Option.value(
         ~default=
           List.init(List.length(es), ~f=_ => Unknown(Internal) |> temp),
       ),
  );
};

let rec list_strict = (ctx, ty) =>
  switch (term_of(head(ctx, ty))) {
  | Parens(ty) => list_strict(ctx, ty)
  | List(ty) => Some(ty)
  | Unknown(SynSwitch) => Some(Unknown(SynSwitch) |> temp)
  | _ => None
  };

let list_tolerant = (ctx, ty) =>
  list_strict(ctx, ty) |> Option.value(~default=Unknown(Internal) |> temp);

/* Ok: the component types at the requested arity. Error: the arity the type
   actually has, when it disagrees. */
let rec args = (ctx, ty, arity): result(list(Typ.t), int) => {
  switch (term_of(head(ctx, ty))) {
  | Parens(ty) => args(ctx, ty, arity)
  | Prod(tys) when List.length(tys) == arity => Ok(tys)
  | Prod(tys) => Error(List.length(tys))
  | _ when arity == 1 => Ok([ty])
  | Unknown(_) => Ok(List.init(arity, ~f=_ => Unknown(Internal) |> temp))
  | _ => Error(1)
  };
};

/* The entries of a product type. */
let entries = (ctx, ty): option(list(Typ.t)) =>
  switch (term_of(head(ctx, ty))) {
  | Prod(tys) => Some(tys)
  /* Heads of other types. */
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | List(_)
  | Arrow(_)
  | Sum(_)
  | ExplicitNonlabel
  | Label(_)
  | TupLabel(_)
  | Poly(_)
  | ProofOf(_) => None
  /* `head` leaves these only where they have no shape: a type variable, or a
     type that unrolls to itself. */
  | Var(_)
  | Rec(_) => None
  /* `head` resolves the first four. A signature's entries are found by
     normalizing it, as elaboration does with every type it embeds. */
  | Parens(_)
  | Projector(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Sig(_) => None
  };

let label = (ctx, ty): option((Typ.t, Typ.t)) =>
  switch (term_of(head(ctx, ty))) {
  | TupLabel({ term: Label(ml), _ }, ty) => Some((Label(ml) |> temp, ty))
  | Unknown(SynSwitch) =>
    Some((Unknown(SynSwitch) |> temp, Unknown(SynSwitch) |> temp))
  | _ => None
  };
