/* The query an inconsistency asks of its two sides: the first clash and the shell around it. */

let same_head = (s: Typ.t, a: Typ.t): bool =>
  switch (
    Typ.term_of(Typ.strip_wrappers(s)),
    Typ.term_of(Typ.strip_wrappers(a)),
  ) {
  | (Arrow(_), Arrow(_))
  | (List(_), List(_))
  | (Poly(_), Poly(_))
  | (Rec(_), Rec(_)) => true
  | (Prod(xs), Prod(ys)) => List.length(xs) == List.length(ys)
  | (Sum(xs), Sum(ys)) =>
    List.length(xs) == List.length(ys)
    && List.for_all2_exn(
         xs,
         ys,
         ~f=ConstructorMap.same_constructor(Typ.equal),
       )
  | _ => false
  };

let rec clash = (ctx: Ctx.t, s: Typ.t, a: Typ.t, at: list(int)) =>
  if (Typ.is_consistent(ctx, s, a)) {
    None;
  } else {
    let below =
      same_head(s, a)
        ? List.find_mapi(
            List.zip_exn(TypGap.children(s), TypGap.children(a)),
            ~f=(i, (s', a')) =>
            clash(ctx, s', a', at @ [i])
          )
        : None;
    switch (below) {
    | Some(_) => below
    | None => Some(at)
    };
  };

let shell = (ty: Typ.t, at: list(int)): list(list(int)) =>
  switch (TypGap.at(ty, at)) {
  | Some(t) => [
      at,
      ...List.mapi(TypGap.children(t), ~f=(i, _) => at @ [i]),
    ]
  | None => [at]
  };

let of_types =
    (ctx: Ctx.t, syn: Typ.t, ana: Typ.t): option((TypSlice.t, TypSlice.t)) =>
  Option.map(clash(ctx, syn, ana, []), ~f=at =>
    (
      TypSlice.of_paths(syn, shell(syn, at)),
      TypSlice.of_paths(ana, shell(ana, at)),
    )
  );
