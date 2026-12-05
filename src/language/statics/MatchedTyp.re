/*
   Matched type judgements (▷): extract expected shapes from types after WHNF,
   with a recursive type unrolled so that its shape is its unrolling's.
   Prefer these over ad hoc `Typ.term_of` switches — parens, unknowns, SynSwitch.
 */

open Typ;

/* Matching an unknown keeps its identity: constraints on a component must
   reach the hole from which that component was projected. */
let component = (p: Prov.t, term: Prov.term): Typ.t =>
  Unknown({
    ...p,
    term,
  })
  |> temp;

let arrow_of_prov = (p: Prov.t) => (
  component(p, LArrow(p.term)),
  component(p, RArrow(p.term)),
);

/* [ty] in weak head normal form, a recursive type unrolled. A self-loop has
   no unrolling and stays a Rec, which has no shape. */
let head = (ctx: Ctx.t, ty: Typ.t): Typ.t => {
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
};

let rec arrow = (ctx, ty) =>
  switch (term_of(head(ctx, ty))) {
  | Parens(ty) => arrow(ctx, ty)
  | Arrow(ty_in, ty_out) => Some((ty_in, ty_out))
  | Unknown(p) when Typ.is_prov_syn(p.term) => Some(arrow_of_prov(p))
  | _ => None
  };

let arrow_tolerant = (ctx, ty) =>
  switch (arrow(ctx, ty)) {
  | Some(pair) => pair
  | None =>
    switch (term_of(weak_head_normalize(ctx, ty))) {
    | Unknown(p) => arrow_of_prov(p)
    | _ => arrow_of_prov(Internal |> Prov.anonymous)
    }
  };

let rec poly_pair = (ctx, ty) =>
  switch (term_of(head(ctx, ty))) {
  | Parens(ty) => poly_pair(ctx, ty)
  | Poly(t, ty) => Some((Some(t), ty))
  | Unknown(p) when Typ.is_prov_syn(p.term) =>
    Some((None, component(p, RForall(p.term))))
  | _ => None
  };

let poly_pair_tolerant = (ctx, ty) =>
  switch (poly_pair(ctx, ty)) {
  | Some(pair) => pair
  | None =>
    switch (term_of(weak_head_normalize(ctx, ty))) {
    | Unknown(p) => (None, component(p, RForall(p.term)))
    | _ => (None, Unknown(Internal |> Prov.anonymous) |> temp)
    }
  };

let prod_of_prov = (p, arity) =>
  List.init(arity, ~f=n => component(p, NProduct(n, p.term)));

let rec prod_strict:
  type a.
    (Ctx.t, list(a), a => option((string, a)), Typ.t, (string, a) => a) =>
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
    | Unknown(p) when Typ.is_prov_syn(p.term) => (
        es,
        Some(prod_of_prov(p, List.length(es))),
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
           switch (term_of(weak_head_normalize(ctx, ty))) {
           | Unknown(p) => prod_of_prov(p, List.length(es))
           | _ => prod_of_prov(Internal |> Prov.anonymous, List.length(es))
           },
       ),
  );
};

let rec list_strict = (ctx, ty) =>
  switch (term_of(head(ctx, ty))) {
  | Parens(ty) => list_strict(ctx, ty)
  | List(ty) => Some(ty)
  | Unknown(p) when Typ.is_prov_syn(p.term) =>
    Some(component(p, MList(p.term)))
  | _ => None
  };

let list_tolerant = (ctx, ty) =>
  switch (list_strict(ctx, ty)) {
  | Some(ty) => ty
  | None =>
    switch (term_of(weak_head_normalize(ctx, ty))) {
    | Unknown(p) => component(p, MList(p.term))
    | _ => Unknown(Internal |> Prov.anonymous) |> temp
    }
  };

/* Ok: the component types at the requested arity. Error: the arity the type
   actually has, when it disagrees. */
let rec args = (ctx, ty, arity): result(list(Typ.t), int) => {
  switch (term_of(head(ctx, ty))) {
  | Parens(ty) => args(ctx, ty, arity)
  | Prod(tys) when List.length(tys) == arity => Ok(tys)
  | Prod(tys) => Error(List.length(tys))
  | _ when arity == 1 => Ok([ty])
  | Unknown(p) => Ok(prod_of_prov(p, arity))
  | _ => Error(1)
  };
};

let label = (ctx, ty): option((Typ.t, Typ.t)) =>
  switch (term_of(head(ctx, ty))) {
  | TupLabel({term: Label(ml), _}, ty) => Some((Label(ml) |> temp, ty))
  | Unknown(p) when Typ.is_prov_syn(p.term) =>
    Some((
      component(p, TupLabel(p.term)),
      component(p, TupLabelArg(p.term)),
    ))
  | _ => None
  };
