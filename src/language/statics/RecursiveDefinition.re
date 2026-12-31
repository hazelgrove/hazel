/* Only functions in a candidate group need arrow types. Match the
   entries in the same label order as the tuple rule. */
let rec fits = (ctx, e, ty) => {
  let ty = MatchedTyp.head(ctx, ty);
  switch (Exp.definition_head(e).term, ty.term) {
  | (_, Unknown(_)) => true
  | (Tuple(es), _) when RecursiveBinding.has_function(e) =>
    let (es, tys) =
      MatchedTyp.prod_strict(ctx, es, TupleEntry.term_claim, ty);
    Option.exists(tys, ~f=tys =>
      List.for_all2_exn(es, tys, ~f=(e, t) =>
        fits(ctx, TupleEntry.value(e), TupleEntry.value(t))
      )
    );
  /* A single function can acquire a label from its expected type. */
  | (_, Prod([t])) when Exp.is_fun(e) =>
    Typ.is_function(ctx, TupleEntry.value(t))
  /* A plain value imposes no arrow requirement. */
  | _ => !Exp.is_fun(e) || Typ.is_function(ctx, ty)
  };
};
