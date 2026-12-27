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

/* A product stays a product even if some labels repeat. Asking only
   whether its head is unknown must not clean the entries again at every
   let around a module's closing tuple. */
let is_unknown = (ctx, ty) =>
  switch (term_of(ty)) {
  | Prod(_) => false
  /* Every other form must be classified by its head. */
  | _ => Typ.is_unknown(head(ctx, ty))
  };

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
let rec args = (ctx, ty, arity): result(list(TupleEntry.t(Typ.t)), int) => {
  switch (term_of(head(ctx, ty))) {
  | Parens(ty) => args(ctx, ty, arity)
  | Prod(tys) when List.length(tys) == arity => Ok(tys)
  | Prod(tys) => Error(List.length(tys))
  | _ when arity == 1 => Ok([Grammar.Unlabeled(ty)])
  | Unknown(_) =>
    Ok(
      List.init(arity, ~f=_ => Grammar.Unlabeled(Unknown(Internal) |> temp)),
    )
  | _ => Error(1)
  };
};

type ana_ctr_decl =
  | NotInAna
  | DeclaredInAna(option(Id.t));

/* Whether the sum that the expected type [ana] (or its result, for
   `C(arg)`) denotes declares a constructor named [name], and if so,
   that variant's declaration id (when valid). */
let ana_ctr_decl = (ctx: Ctx.t, name: Constructor.t, ana: Typ.t): ana_ctr_decl => {
  let rec result = (ty: Typ.t): Typ.t => {
    let ty = Typ.weak_head_normalize(ctx, ty);
    switch (Typ.term_of(ty)) {
    | Arrow(_, out) => result(out)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Sum(_)
    | Prod(_)
    | Label(_)
    | Parens(_)
    | Projector(_)
    | Rec(_)
    | Poly(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Deferral
    | Sig(_) => ty
    };
  };
  switch (Typ.get_sum_constructors(ctx, result(ana))) {
  | None => NotInAna
  | Some(ctrs) =>
    switch (
      List.find_map(ctrs, ~f=(v: ConstructorMap.variant(Typ.t)) =>
        switch (v) {
        | Variant(ctr, { ids, _ }, _) when String.equal(ctr, name) =>
          switch (ids) {
          | [id, ..._] when !Id.equal(id, Id.invalid) => Some(Some(id))
          | []
          | [_, ..._] => Some(None)
          }
        | Variant(_)
        | BadEntry(_) => None
        }
      )
    ) {
    | None => NotInAna
    | Some(id_opt) => DeclaredInAna(id_opt)
    }
  };
};
