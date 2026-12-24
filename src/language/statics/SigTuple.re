let rec of_closed = (ty: Typ.t): Typ.t =>
  Typ.map_term(
    ~f_typ=
      (continue, ty) => {
        let (term, rewrap) = Typ.unwrap(ty);
        switch (term) {
        | Sig(Closed(_) as items) =>
          Prod(
            List.filter_map(
              ~f=
                fun
                | Sig.Val(name, ty) =>
                  Some(Typ.labeled_entry(name, of_closed(ty)))
                | TypeManifest(_) => None,
              Typ.sig_members(items),
            ),
          )
          |> rewrap
        /* No other form is changed by itself. */
        | _ => continue(ty)
        };
      },
    ty,
  );

let read = (ctx: Ctx.t, ty: Typ.t): Typ.t =>
  TypeDecl.close(ctx, ty) |> of_closed;

let resolve = (ctx: Ctx.t, ty: Typ.t): Typ.t =>
  read(ctx, Typ.resolve_vars(ctx, ty));

let declaration = (ctx: Ctx.t, tpat: TPat.t, def: Typ.t): option(TypeDecl.t) =>
  TypeDecl.resolve(ctx, tpat, def)
  |> Option.map(~f=(decl: TypeDecl.t) =>
       {
         ...decl,
         meaning:
           switch (decl.meaning) {
           | Plain => Plain
           | Recursive(ty) => Recursive(of_closed(ty))
           },
         typ: of_closed(decl.typ),
       }
     );

let bind_item = (ctx: Ctx.t, tpat: TPat.t, def: Typ.t): Ctx.t =>
  switch (declaration(ctx, tpat, def)) {
  | Some(decl) when !Ctx.is_base_typ(decl.written) =>
    TypeDecl.bind(ctx, decl)
  | Some(_)
  | None => ctx
  };

let bind_types = (ctx: Ctx.t, value: Ctx.var_entry, types: Typ.t) => {
  let written = TyVar.of_written(TyVar.written(value.name));
  let binder = IdTagged.fast_copy(value.id, TPat.fresh(Var(written)));
  let (ctx, name, _) =
    Typ.bind_tvar(ctx, ~name=written, binder, Singleton(types));
  (ctx, name);
};

let lookup_types = (ctx: Ctx.t, name: string): option(Typ.t) =>
  Ctx.lookup_var(ctx, name)
  |> Option.bind(~f=(value: Ctx.var_entry) =>
       List.find_map(ctx.entries, ~f=entry =>
         switch (entry) {
         | TVarEntry({ id, kind: Singleton(types), _ })
             when Id.equal(id, value.id) =>
           Some(types)
         | TVarEntry(_)
         | VarEntry(_)
         | ConstructorEntry(_)
         | LivelitEntry(_) => None
         }
       )
     );
