/* The six query families every slicing property runs on, built from a probe's gapped type. */
open Language;

type family =
  | Whole
  | Spine
  | Hole
  | Source
  | Alias
  | Unroll;

let show_family =
  fun
  | Whole => "whole"
  | Spine => "spine"
  | Hole => "hole"
  | Source => "source"
  | Alias => "alias"
  | Unroll => "unroll";

let cap = TypedGen.env_int("SLICING_QUERY_CAP", 24);
let seed = TypedGen.seed;

let rec replace = (ty: Typ.t, path: list(int), f: Typ.t => Typ.t): Typ.t =>
  switch (path) {
  | [] => f(ty)
  | [i, ...rest] =>
    TypGap.rebuild(ty, (j, c) => j == i ? replace(c, rest, f) : c)
  };

let paths = (ty: Typ.t): list(list(int)) => TypGap.subterm_paths(ty);

let spines = (ty: Typ.t): list(Typ.t) =>
  List.map(paths(ty), ~f=TypGap.spine_to(ty));

let holes = (ty: Typ.t): list(Typ.t) =>
  List.map(paths(ty), ~f=TypGap.gap_at(ty));

let is_alias = (ctx: Ctx.t, ty: Typ.t): bool =>
  switch (Typ.term_of(TypGap.unparen(ty))) {
  | Var(name) =>
    switch (Ctx.lookup_tvar(ctx, name)) {
    | Some(Singleton(_)) => true
    | _ => false
    }
  | TypParamAp(_) =>
    switch (Typ.term_of(Typ.weak_head_normalize(ctx, ty))) {
    | Unknown(_) => false
    | _ => true
    }
  | _ => false
  };

let is_rec = (ty: Typ.t): bool =>
  switch (Typ.term_of(TypGap.unparen(ty))) {
  | Rec(_) => true
  | _ => false
  };

let rec bound_on = (ty: Typ.t, path: list(int), name: TyVar.t): bool =>
  switch (path) {
  | [] => false
  | [i, ...rest] =>
    (
      switch (Typ.term_of(TypGap.unparen(ty))) {
      | TypAbs(tp, _)
      | Rec(tp, _)
      | Poly(tp, _) =>
        List.mem(TPat.tyvars_of(tp), name, ~equal=TyVar.equal)
      | _ => false
      }
    )
    || (
      switch (List.nth(TypGap.children(ty), i)) {
      | Some(c) => bound_on(c, rest, name)
      | None => false
      }
    )
  };

let rec ctx_along = (ctx: Ctx.t, ty: Typ.t, path: list(int)): Ctx.t =>
  switch (path) {
  | [] => ctx
  | [i, ...rest] =>
    let under =
      switch (Typ.term_of(TypGap.unparen(ty))) {
      | TypAbs(tp, _)
      | Rec(tp, _)
      | Poly(tp, _) => Typ.bind_apart(ctx, tp)
      | _ => ctx
      };
    switch (List.nth(TypGap.children(ty), i)) {
    | Some(c) => ctx_along(under, c, rest)
    | None => under
    };
  };

let head_name = (ty: Typ.t): option(TyVar.t) =>
  switch (Typ.term_of(TypGap.unparen(ty))) {
  | Var(name) => Some(name)
  | TypParamAp(f, _) =>
    switch (Typ.term_of(TypGap.unparen(f))) {
    | Var(name) => Some(name)
    | _ => None
    }
  | _ => None
  };

let alias_pairs = (ctx: Ctx.t, ty: Typ.t): list(Typ.t) =>
  [[], ...paths(ty)]
  |> List.filter(~f=p =>
       Option.value_map(TypGap.at(ty, p), ~default=false, ~f=t =>
         is_alias(ctx_along(ctx, ty, p), t)
         && !
              Option.value_map(
                head_name(t),
                ~default=false,
                ~f=bound_on(ty, p),
              )
       )
     )
  |> List.concat_map(~f=p =>
       [ty, replace(ty, p, Typ.weak_head_normalize(ctx_along(ctx, ty, p)))]
     );

let unrolled = (ctx: Ctx.t, ty: Typ.t): list(Typ.t) =>
  [[], ...paths(ty)]
  |> List.filter(~f=p =>
       Option.value_map(TypGap.at(ty, p), ~default=false, ~f=is_rec)
     )
  |> List.concat_map(~f=p => {
       let open_ =
         replace(ty, p, t =>
           Option.value(Typ.unroll(ctx, TypGap.unparen(t)), ~default=t)
         );
       switch (TypGap.at(open_, p)) {
       | Some(u) =>
         List.mapi(TypGap.children(u), ~f=(i, _) =>
           TypGap.spine_to(open_, p @ [i])
         )
       | None => []
       };
     });

let pairs = xs =>
  List.concat(
    List.mapi(xs, ~f=(i, a) =>
      List.filteri(xs, ~f=(j, _) => j > i) |> List.map(~f=b => (a, b))
    ),
  );

let sample = (n: int, salt: int, xs: list('a)): list('a) =>
  if (List.length(xs) <= n) {
    xs;
  } else {
    let st = Random.State.make([|seed, salt|]);
    List.map(xs, ~f=x => (Random.State.bits(st), x))
    |> List.sort(~compare=((a, _), (b, _)) => Int.compare(a, b))
    |> List.take(_, n)
    |> List.map(~f=snd);
  };

let families =
    (ctx: Ctx.t, ~sources: list(Typ.t)=[], whole: Typ.t)
    : list((family, TypSlice.t)) => {
  let s = TypSlice.of_typ;
  let restricted = q => TypSlice.meet(ctx, s(whole), s(q));
  let srcs = List.map(sources, ~f=restricted);
  let overlap =
    pairs(srcs)
    |> List.map(~f=((a, b)) => TypSlice.meet(ctx, a, b))
    |> List.filter(~f=q => !TypSlice.is_bot(q));
  let fixed =
    [(Whole, s(whole))]
    @ List.map(srcs @ overlap, ~f=q => (Source, q))
    @ List.map(alias_pairs(ctx, whole), ~f=q => (Alias, s(q)))
    @ List.map(unrolled(ctx, whole), ~f=q => (Unroll, s(q)));
  let room = max(0, cap - List.length(fixed));
  let sampled =
    sample(
      room,
      List.length(paths(whole)),
      List.map(spines(whole), ~f=q => (Spine, s(q)))
      @ List.map(holes(whole), ~f=q => (Hole, s(q))),
    );
  fixed
  @ sampled
  |> List.filter(~f=((_, q)) => !TypSlice.is_bot(q))
  |> List.fold(~init=[], ~f=(acc, (f, q)) =>
       List.exists(acc, ~f=((_, r)) => TypSlice.equal(q, r))
         ? acc : [(f, q), ...acc]
     )
  |> List.rev;
};

let linear = (q: TypSlice.t): list(TypSlice.t) =>
  [q, ...List.map(spines(TypSlice.typ(q)), ~f=TypSlice.of_typ)]
  |> List.filter(~f=s => !TypSlice.is_bot(s))
  |> List.dedup_and_sort(~compare=TypSlice.compare);
