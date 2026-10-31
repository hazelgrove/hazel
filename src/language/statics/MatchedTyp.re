/*
   Matched type judgements (▷): extract expected shapes from types after WHNF.
   Prefer these over ad hoc `Typ.term_of` switches — parens, unknowns, SynSwitch.
 */

open Util;
open Either;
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

let rec arrow = (ctx, ty) =>
  switch (term_of(weak_head_normalize(ctx, ty))) {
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
  switch (term_of(weak_head_normalize(ctx, ty))) {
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
  List.init(arity, n => component(p, NProduct(n, p.term)));

let rec prod_strict:
  type a.
    (Ctx.t, list(a), a => option((string, a)), Typ.t, (string, a) => a) =>
    (list(a), option(list(Typ.t))) =
  (ctx: Ctx.t, es, get_label_es, ty: Typ.t, constructor) => {
    switch (term_of(weak_head_normalize(ctx, ty))) {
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
  switch (term_of(weak_head_normalize(ctx, ty))) {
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

let rec args = (ctx, ty, arity): Either.t('a, int) => {
  switch (term_of(weak_head_normalize(ctx, ty))) {
  | Parens(ty) => args(ctx, ty, arity)
  | Prod(tys) when List.length(tys) == arity => L(tys)
  | Prod(tys) => R(List.length(tys))
  | _ when arity == 1 => L([ty])
  | Unknown(p) => L(prod_of_prov(p, arity))
  | _ => R(1)
  };
};

let label = (ctx, ty): option((Typ.t, Typ.t)) =>
  switch (term_of(weak_head_normalize(ctx, ty))) {
  | TupLabel({term: Label(ml), _}, ty) => Some((Label(ml) |> temp, ty))
  | Unknown(p) when Typ.is_prov_syn(p.term) =>
    Some((
      component(p, TupLabel(p.term)),
      component(p, TupLabelArg(p.term)),
    ))
  | _ => None
  };
