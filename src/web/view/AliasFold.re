open Language;

let normal = (ctx: Ctx.t, t: Typ.t): Typ.t =>
  try(Typ.normalize(ctx, t)) {
  | _ => t
  };

let rec unwrap_rec = (t: Typ.t): Typ.t =>
  switch (Typ.term_of(t)) {
  | Rec(_, body)
  | Parens(body) => unwrap_rec(body)
  | _ => t
  };

let arity = (def: Typ.t): int =>
  switch (Typ.term_of(unwrap_rec(def))) {
  | TypFun(binder, _) => List.length(TPat.binders_of(binder))
  | _ => 0
  };

let structural = (t: Typ.t): bool =>
  switch (Typ.term_of(unwrap_rec(t))) {
  | Unknown(_)
  | Atom(_)
  | Var(_) => false
  | _ => true
  };

let named = (t: Typ.t): bool =>
  switch (Typ.term_of(t)) {
  | Var(_)
  | TypParamAp({term: Var(_), _}, _) => true
  | _ => false
  };

let aliases = (ctx: Ctx.t): list((string, Typ.t)) =>
  Ctx.filter_shadowed(ctx).entries
  |> List.filter_map((entry: Ctx.entry) =>
       switch (entry) {
       | TVarEntry({name, kind: Singleton(def), _}) =>
         let body =
           switch (Typ.term_of(unwrap_rec(def))) {
           | TypFun(_, body) => body
           | _ => def
           };
         structural(normal(ctx, body)) ? Some((name, def)) : None;
       | _ => None
       }
     );

let subterms = (t: Typ.t): list(Typ.t) => {
  let found = ref([]);
  let _ =
    Typ.map_term(
      ~f_typ=
        (continue, t) => {
          if (!List.exists(Typ.equal(t), found^)) {
            found := [t, ...found^];
          };
          continue(t);
        },
      t,
    );
  Util.ListUtil.take(24, found^);
};

let same = (ctx: Ctx.t, a: Typ.t, b: Typ.t): bool => {
  let (a, b) = (normal(ctx, a), normal(ctx, b));
  Typ.fast_equal(a, b)
  || Typ.fast_equal(Typ.unroll(a), b)
  || Typ.fast_equal(a, Typ.unroll(b));
};

let fold_as = (ctx: Ctx.t, t: Typ.t, (name, def): (string, Typ.t)) => {
  let head = Var(name) |> Typ.temp;
  let applied = arg => TypParamAp(head, arg) |> Typ.temp;
  let candidates =
    switch (arity(def)) {
    | 0 => [head]
    | 1 => List.map(applied, subterms(t))
    | 2 =>
      let parts = subterms(t);
      List.concat_map(
        a => List.map(b => applied(TypTuple([a, b]) |> Typ.temp), parts),
        parts,
      );
    | _ => []
    };
  List.find_opt(c => same(ctx, c, t), candidates);
};

let fold = (ctx: Ctx.t, ty: Typ.t): Typ.t =>
  switch (aliases(ctx)) {
  | [] => ty
  | aliases =>
    Typ.map_term(
      ~f_typ=
        (continue, t) =>
          switch (Typ.term_of(t)) {
          | Projector(_) => t
          | _ =>
            let t = continue(t);
            let t =
              switch (Typ.term_of(t)) {
              | Parens(inner) when named(inner) || !structural(inner) => inner
              | _ => t
              };
            named(t) || !structural(t)
              ? t
              : List.fold_left(
                  (found, alias) =>
                    switch (found) {
                    | Some(_) => found
                    | None => fold_as(ctx, t, alias)
                    },
                  None,
                  aliases,
                )
                |> Option.value(~default=t);
          },
      ty,
    )
  };

let rec body_ctx = (~info_map: Statics.Map.t, ci: Info.t): Ctx.t =>
  switch (ci) {
  | InfoExp({user_term: {term: TyAlias(_, _, body), _}, _}) =>
    switch (Statics.Map.lookup(Exp.rep_id(body), info_map)) {
    | Some(inner) => body_ctx(~info_map, inner)
    | None => Info.ctx_of(ci)
    }
  | _ => Info.ctx_of(ci)
  };

let refresh = (t: Typ.t): Typ.t =>
  Typ.map_term(
    ~f_typ=
      (continue, t) =>
        {
          ...continue(t),
          annotation: IdTagged.IdTag.fresh(),
        },
    t,
  );

let fold = (ctx: Ctx.t, ty: Typ.t): Typ.t => {
  let folded = fold(ctx, ty);
  Typ.equal(folded, ty) ? ty : refresh(folded);
};
