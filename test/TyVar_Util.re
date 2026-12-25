open Language;

/* The [n]th renaming statics gives a type binder written [x]: the one
   `Typ.unshadow` picks with [x] and its earlier renamings in scope. */
let renamed = (x: string, n: int): TyVar.t => {
  let written = TyVar.of_written(x);
  let bind = (ctx, name): Ctx.t =>
    Ctx.extend_tvar(
      ctx,
      {
        name,
        in_term: name,
        id: Id.invalid,
        kind: Abstract,
        typ_kind: TypKind.Type,
      },
    );
  let rec go = (ctx, name, k) => {
    let ctx = bind(ctx, name);
    let next = Option.value_exn(Typ.unshadow(ctx, written));
    k == n ? next : go(ctx, next, k + 1);
  };
  go(Ctx.empty, written, 1);
};
