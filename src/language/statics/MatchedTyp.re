/*
   Matched type judgements (▷): extract expected shapes from types after WHNF,
   with a recursive type unrolled so that its shape is its unrolling's.
   Prefer these over ad hoc `Ty.term_of` switches — unknowns, SynSwitch.
 */

open Ty;

/* [ty] in weak head normal form, a recursive type unrolled. A self-loop has
   no unrolling and stays a Rec, which has no shape. */
let head = (ctx: Ctx.t, ty: Ty.t): Ty.t => {
  let ty = weak_head_normalize(ctx, ty);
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
  | Label(_)
  | Poly(_)
  | ProofOf(_) => ty
  };
};

let arrow = (ctx, ty) =>
  switch (term_of(head(ctx, ty))) {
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

let poly_pair = (ctx, ty) =>
  switch (term_of(head(ctx, ty))) {
  | Poly(t, ty) => Some((Some(t), ty))
  | Unknown(SynSwitch) => Some((None, Unknown(SynSwitch) |> temp))
  | _ => None
  };

let poly_pair_tolerant = (ctx, ty) =>
  poly_pair(ctx, ty)
  |> Option.value(~default=(None, Unknown(Internal) |> temp));

/* The elements rearranged to the product's fields, and the fields */
let prod_strict:
  type a.
    (
      Ctx.t,
      list(a),
      a => option((LabelName.t, a)),
      Ty.t,
      (LabelName.t, a) => a
    ) =>
    (list(a), option(list(Ty.entry))) =
  (ctx: Ctx.t, es, get_label_es, ty: Ty.t, constructor) => {
    switch (term_of(head(ctx, ty))) {
    | Prod(tys) =>
      if (List.length(es) != List.length(tys)) {
        (es, None);
      } else {
        (
          LabeledTuple.rearrange(
            get_label,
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
        Some(
          List.init(List.length(es), ~f=_ =>
            TyBase.Unlabeled(Unknown(SynSwitch) |> temp)
          ),
        ),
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
           List.init(List.length(es), ~f=_ =>
             TyBase.Unlabeled(Unknown(Internal) |> temp)
           ),
       ),
  );
};

let list_strict = (ctx, ty) =>
  switch (term_of(head(ctx, ty))) {
  | List(ty) => Some(ty)
  | Unknown(SynSwitch) => Some(Unknown(SynSwitch) |> temp)
  | _ => None
  };

let list_tolerant = (ctx, ty) =>
  list_strict(ctx, ty) |> Option.value(~default=Unknown(Internal) |> temp);

/* Ok: the component types at the requested arity. Error: the arity the type
   actually has, when it disagrees. */
let args = (ctx, ty, arity): result(list(Ty.t), int) => {
  switch (term_of(head(ctx, ty))) {
  | Prod(tys) when List.length(tys) == arity => Ok(List.map(~f=value, tys))
  | Prod(tys) => Error(List.length(tys))
  | _ when arity == 1 => Ok([ty])
  | Unknown(_) => Ok(List.init(arity, ~f=_ => Unknown(Internal) |> temp))
  | _ => Error(1)
  };
};
