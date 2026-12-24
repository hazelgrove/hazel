let of_typ = (continue, ty: Typ.t): Typ.t => {
  let (term, rewrap) = Typ.unwrap(ty);
  switch (term) {
  /* A hole may be any member, which a tuple type cannot say. */
  | Sig(items) when Sig.has_hole_item(Sig.items(items)) =>
    Unknown(Internal) |> rewrap
  | Sig(items) =>
    Prod(
      List.filter_map(
        ~f=
          fun
          | Sig.Val(name, ty) => Some(Typ.labeled_entry(name, ty))
          | TypeManifest(_) => None,
        Typ.sig_members(items),
      ),
    )
    |> rewrap
    |> continue
  /* No other form is changed by itself. */
  | _ => continue(ty)
  };
};

let of_items = (~id: Id.t, items: list(Mod.t)): Exp.t => {
  let bind = (item: Mod.t, p, def, body) =>
    IdTagged.fast_copy(Mod.rep_id(item), Exp.fresh(Let(p, def, body)));
  let values =
    List.concat_map(items, ~f=(item: Mod.t) =>
      switch (item.term) {
      | ModLet(p, _) => Pat.bound_vars(p)
      | ModType(_)
      | ModExp(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      /* Elaborated to a ModLet */
      | ModuleMod(_)
      /* Made by evaluation only */
      | ModRenamed(_)
      | ModVal(_) => []
      }
    );
  let exported =
    List.fold_right(values, ~init=[], ~f=(name, later) =>
      List.mem(later, name, ~equal=String.equal) ? later : [name, ...later]
    );
  let derived = salt => IdTagged.derived(~salt="module as a tuple" ++ salt);
  let tuple: Exp.t =
    derived(
      "",
      id,
      Tuple(
        List.map(exported, ~f=name =>
          TupleEntry.labeled(name, derived(name, id, Var(name): Exp.term))
        ),
      ): Exp.term,
    );
  let body =
    List.fold_right(items, ~init=tuple, ~f=(item, body) =>
      switch (item.term) {
      | ModLet(p, def) => bind(item, p, def, body)
      | ModExp(def) => bind(item, Pat.fresh(Wild), def, body)
      | (Invalid(_) | EmptyHole | MultiHole(_)) as hole =>
        let hole: Exp.term =
          switch (hole) {
          | Invalid(s) => Invalid(s)
          | MultiHole(es) => MultiHole(es)
          | _ => EmptyHole
          };
        derived(
          "",
          Mod.rep_id(item),
          Let(
            Pat.fresh(Wild),
            IdTagged.fast_copy(Mod.rep_id(item), Exp.fresh(hole)),
            body,
          ): Exp.term,
        );
      /* The types of the elaborated items name no type (embedded_typ). */
      | ModType(_)
      | ModuleMod(_)
      | ModRenamed(_)
      | ModVal(_) => body
      }
    );
  /* What is kept of the module for the next run is kept at its id. */
  IdTagged.fast_copy(id, Exp.fresh(Parens(body)));
};

let of_exp = (exp: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_typ=TypWalk.once(of_typ),
    ~f_exp=
      (continue, exp) => {
        let exp = continue(exp);
        switch (exp.term) {
        | Module(items) => of_items(~id=Exp.rep_id(exp), items)
        /* No other form is changed by itself. */
        | _ => exp
        };
      },
    exp,
  );
