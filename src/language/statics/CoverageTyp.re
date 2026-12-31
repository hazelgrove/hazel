open StaticsBase;

let unknown: Typ.t = Unknown(Internal) |> Typ.temp;

/* What [tys] say, the first of them where two contradict each other */
let first_wins = (ctx, tys) =>
  List.fold_left(tys, ~init=unknown, ~f=(acc, ty) =>
    refined_where_consistent(ctx, ty, acc)
  );

let without_conflicts = refined_where_consistent(~only_conflicts=true);

/* What all of [tys] say, in any order: their meet, with `?` where two of them
   contradict each other, whatever a third says there. */
let common = (ctx, tys) =>
  switch (Typ.meet_all(~empty=unknown, ctx, tys)) {
  | Some(ty) => ty
  | None =>
    List.fold_left(tys, ~init=first_wins(ctx, tys), ~f=(acc, ty) =>
      without_conflicts(ctx, ty, acc)
    )
  };

/* The type of the values that an elaborated pattern is for, as far as it says.
   Statics has its `ty` for that, but not all that the pattern says is in it:
   `Some(true)` at `?` is of type `Option(?)` there, and `_ :: true :: _` of type
   `[?]`. */
let rec of_pattern = (ctx: Ctx.t, pat: Pat.t): Typ.t => {
  let of_pattern = of_pattern(ctx);
  switch (pat.term) {
  /* A resolved M.C is a Constructor in the elaborated pattern. */
  | Qualified(_)
  | TypeParams(_)
  | Wild
  | Var(_)
  | EmptyHole
  | Invalid(_)
  | MultiHole(_)
  | LabelLit(_) => unknown
  | Atom(c) => Atom(Atom.cls_of_t(c)) |> Typ.temp
  | ListLit(ps) =>
    List(common(ctx, List.map(ps, ~f=of_pattern))) |> Typ.temp
  | Cons(hd, tl) =>
    common(ctx, [List(of_pattern(hd)) |> Typ.temp, of_pattern(tl)])
  | Tuple(entries) =>
    let entry = (p: TupleEntry.t(Pat.t)): TupleEntry.t(Typ.t) =>
      switch (p) {
      | Labeled(_, l, p) =>
        Labeled(IdTagged.IdTag.temp(), Label.for_type(l), of_pattern(p))
      | Unlabeled(p) => Unlabeled(of_pattern(p))
      };
    Prod(List.map(entries, ~f=entry)) |> Typ.temp;
  | Parens(p)
  | Projector(_, p) => of_pattern(p)
  | Constructor(_, None | Some(None)) => unknown
  | Constructor(_, Some(Some(ty))) =>
    /* An unknown can still declare the pattern's constructors, e.g. at
       a disputed type member. Use the same sum as for a payload below. */
    let head = Typ.head(ctx, ty);
    switch (
      Typ.written_unknown(head) ? Typ.get_sum_constructors(ctx, head) : None
    ) {
    | Some(ctrs) => Sum(ctrs) |> Typ.temp
    | None => ty
    };
  | Ap(fn, arg) =>
    switch (Pat.ctr_name(fn), MatchedTyp.arrow(ctx, of_pattern(fn))) {
    | (Some(ctr), Some((_, sum))) =>
      with_argument(ctx, sum, ctr, of_pattern(arg))
    | (None, _)
    | (_, None) => unknown
    }
  | Asc(p, ty) => refined_where_consistent(ctx, of_pattern(p), ty)
  };
}
/* [sum], where a `?` in what [ctr] holds is what [arg] says. A recursive type is
   unrolled for that, so what it holds further in is not said with it. */
and with_argument = (ctx, sum, ctr, arg) =>
  switch (Typ.has_unknown(sum) ? Typ.get_sum_constructors(ctx, sum) : None) {
  | Some(syn) =>
    let ana = [
      ConstructorMap.Variant(
        ctr,
        ConstructorMap.empty_variant_ann,
        Some(arg),
      ),
    ];
    Sum(ConstructorMap.refine(refined_where_consistent(ctx), ~ana, ~syn))
    |> Typ.temp;
  | None => sum
  };

let of_patterns = (ctx, ty, pats) =>
  Typ.has_unknown(ty)
    ? refined_where_consistent(
        ctx,
        common(ctx, List.map(pats, ~f=of_pattern(ctx))),
        ty,
      )
      |> Typ.normalize(ctx)
    : ty;

let at_each_arm = (ctx, known, pats) =>
  if (Typ.has_unknown(known)) {
    let tys = List.map(pats, ~f=of_pattern(ctx));
    Sequence.of_list(tys)
    |> Sequence.filter_map(~f=own => {
         let ty =
           refined_where_consistent(
             ctx,
             first_wins(ctx, [own, ...tys]),
             known,
           )
           |> Typ.normalize(ctx);
         /* Nothing of it is lost. What is left can say more of labels. */
         let fits = own =>
           Typ.is_more_precise(ctx, without_conflicts(ctx, ty, own), own);
         /* Unrolling a recursive payload alone tells us nothing more.
            Only a different type calls for a concrete witness. */
         Typ.equal_up_to_aliases(ctx, ty, known)
           ? None : Some((ty, List.map(tys, ~f=fits)));
       });
  } else {
    Sequence.empty;
  };
