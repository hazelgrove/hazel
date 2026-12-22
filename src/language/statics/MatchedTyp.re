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
    switch (unroll(ctx, ty)) {
    | Some(ty) => weak_head_normalize(ctx, ty)
    | None => ty
    }
  /* likewise a recursive family at an argument, one unfolding at a time */
  | TypParamAp(_) =>
    switch (unfold_family(ctx, ty)) {
    | Some(ty) => weak_head_normalize(ctx, ty)
    | None => ty
    }
  | TypAbs(_)
  | TypTuple(_)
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

let label = (ctx, ty): option((Typ.t, Typ.t)) =>
  switch (term_of(head(ctx, ty))) {
  | TupLabel({ term: Label(ml), _ }, ty) => Some((Label(ml) |> temp, ty))
  | Unknown(SynSwitch) =>
    Some((Unknown(SynSwitch) |> temp, Unknown(SynSwitch) |> temp))
  | _ => None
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
    | ExplicitNonlabel
    | Label(_)
    | TupLabel(_)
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
