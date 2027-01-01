/*
   Matched type judgements (▷): extract expected shapes from the heads of types.
   Prefer these over ad hoc `Typ.term_of` switches — parens, unknowns, SynSwitch.
 */

open Typ;

let head = (ctx: Ctx.t, ty: Typ.t): Typ.t =>
  is_own_head(ty) ? ty : Typ.head(ctx, ty);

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
  |> Option.value(
       ~default=(Unknown(Internal) |> temp, Unknown(Internal) |> temp),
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

let rec list_strict = (ctx, ty) =>
  switch (term_of(head(ctx, ty))) {
  | Parens(ty) => list_strict(ctx, ty)
  | List(ty) => Some(ty)
  | Unknown(SynSwitch) => Some(Unknown(SynSwitch) |> temp)
  /* No other head has the form of a list type. */
  | _ => None
  };

let list_tolerant = (ctx, ty) =>
  list_strict(ctx, ty) |> Option.value(~default=Unknown(Internal) |> temp);

/* A single list layer turns a field projection into a column projection.
   Both the typing rule and navigation look up the label in this product. */
type projection =
  | Field(Typ.tuple_type)
  | Column(Typ.tuple_type);
let projection = (ctx, ty) => {
  let receiver = head(ctx, ty);
  switch (receiver.term) {
  | List(elem) => Column(tuple_type(head(ctx, elem)))
  /* Only a list introduces a column. For every other receiver tuple_type
     decides exhaustively whether the receiver itself is a product. */
  | _ => Field(tuple_type(receiver))
  };
};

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
    switch (ty.term) {
    /* A written arrow needs no unfolding or recursion check. */
    | Arrow(_, out) => find_sum(seen, out)
    /* Ask for the sum first so a named sum is only unfolded once. */
    | _ =>
      switch (get_sum_constructors(ctx, ty)) {
      | Some(_) as sums => (ty, sums)
      | None =>
        switch (head(ctx, ty).term) {
        | Arrow(_, out) =>
          switch (recursive_site(ctx, ty)) {
          | Some(id) when List.mem(seen, id, ~equal=Id.equal) => (ty, None)
          | Some(id) => find_sum([id, ...seen], out)
          | None => find_sum(seen, out)
          }
        /* Only an arrow has a separate result. */
        | _ => (ty, None)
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
