/* The context before layout. Every statics context extends the same
   builtins. An exercise can instead supply its own, smaller context. */
open Language;
open ValueOutline;

let visible = ctx =>
  (ctx |> Ctx.filter_shadowed |> Ctx.filter_stepper_filter_variables).entries;

let split = (ctx: Ctx.t) => {
  let given = Builtins.ctx_init(None);
  let n = ctx.size - given.size;
  if (n >= 0 && phys_equal(List.drop(ctx.entries, n), given.entries)) {
    let local = visible(Ctx.added_bindings(ctx, given));
    /* Filter the whole ctx on demand so a local shadow stays hidden
       in an open prelude, including while searching. */
    (local, Some(lazy(List.drop(visible(ctx), List.length(local)))));
  } else {
    (visible(ctx), None);
  };
};

let name = (entry: Ctx.entry) =>
  switch (entry) {
  | VarEntry({ name, _ })
  | TVarEntry({ name, _ })
  | ConstructorEntry({ name, _ }) => TyVar.written(name)
  | TheoremEntry({ name, _ })
  | LivelitEntry({ name, _ }) => name
  };
let signature = (ctx, typ: Typ.t) =>
  switch (typ.term) {
  | Sig(s) => Some(s)
  /* Direct signatures need no head lookup; every other type delegates
     to Typ.head_sig. */
  | _ => Typ.head_sig(ctx, typ)
  };
let is_module = (ctx, entry: Ctx.entry) =>
  switch (entry) {
  | VarEntry({ typ, _ }) => Option.is_some(signature(ctx, typ))
  | TVarEntry(_)
  | ConstructorEntry(_)
  | TheoremEntry(_)
  | LivelitEntry(_) => false
  };

/* Filter names, never printed types. Stop at a repeated recursive site. A
   matching module itself retains its entire subtree for later disclosure.
   Two modules can share one signature, and what each keeps names the types
   of that module by its own path. So only a signature proven to have no
   match without cutting off an enclosing cycle is remembered. */
let search = (~reveal=?, ~ctx, ~query) => {
  let query = String.lowercase(query);
  let matches = s =>
    String.is_substring(String.lowercase(s), ~substring=query);
  let results = ObjectTable.create();
  let unmatched = ObjectTable.create();
  let rec inside = (parents, self, typ: Typ.t): (option(Typ.t), list(Id.t)) =>
    switch (signature(ctx, typ)) {
    | None => (None, [])
    | Some(s) when Option.is_some(ObjectTable.find(unmatched, s)) => (
        None,
        [],
      )
    | Some(s) =>
      let head = Typ.is_sig(typ) ? None : Typ.recursive_site(ctx, typ);
      let repeated =
        Option.exists(head, ~f=h => List.mem(parents, h, ~equal=Id.equal));
      let parents = Option.to_list(head) @ parents;
      let cut = ref(repeated ? Option.to_list(head) : []);
      let add_cut = ids =>
        cut :=
          List.fold(ids, ~init=cut^, ~f=(acc, id) =>
            List.mem(acc, id, ~equal=Id.equal) ? acc : [id, ...acc]
          );
      let select = item =>
        switch (Sig.declared_by(item)) {
        | Some((name, _)) when matches(name) => Some(item)
        | Some((label, _)) when !repeated && !Sig.declares_type(item) =>
          let path = Typ.project(~last=ModuleStep, self, [label]);
          Sig.typ_of_item(item)
          |> Option.bind(~f=child => {
               let (found, child_cut) = inside(parents, path, child);
               add_cut(child_cut);
               found;
             })
          |> Option.map(~f=t => Sig.map_typ(_ => t, item));
        | Some(_)
        | None => None
        };
      let items =
        switch (s) {
        | Closed(_) => Typ.resolved_items(~ctx, ~self, s)
        | Open(items) => items
        };
      switch (List.filter_map(items, ~f=select)) {
      | [] =>
        let outside =
          switch (repeated, head) {
          | (false, Some(h)) => List.filter(cut^, ~f=id => !Id.equal(id, h))
          | (true, Some(_) | None)
          | (false, None) => cut^
          };
        if (List.is_empty(outside)) {
          ObjectTable.set(unmatched, s, ());
        };
        (None, outside);
      | kept =>
        let filtered = Typ.fresh(Sig(Closed(ClosedSig.of_items(kept))));
        Option.iter(reveal, ~f=ids =>
          ids := Id.Set.add(ids^, Typ.rep_id(filtered))
        );
        (Some(filtered), []);
      };
    };
  entries =>
    String.is_empty(query)
      ? entries
      : List.filter_map(entries, ~f=entry =>
          if (matches(name(entry))) {
            Some(entry);
          } else {
            switch (entry) {
            | VarEntry(v) =>
              ObjectTable.find_or_add(results, v, () =>
                Option.map(
                  fst(inside([], Typ.temp(Var(v.name)), v.typ)), ~f=typ =>
                  Ctx.VarEntry({
                    ...v,
                    typ,
                  })
                )
              )
            | TVarEntry(_)
            | ConstructorEntry(_)
            | TheoremEntry(_)
            | LivelitEntry(_) => None
            };
          }
        );
};

type section =
  | Local
  | Modules
  | Prelude;
let title =
  fun
  | Local => "Local names"
  | Modules => "Modules"
  | Prelude => "Prelude";
let closed = change(no_folds, "", Open(false));
let layout = (~width, ~rows, ~fit_rows=?, ~folds, section, entries) => {
  let child = entry => (
    "",
    from(entry, leaf(~inline=_ => Some(""), _ => [])),
  );
  group(
    ~inline=_ => None,
    ~noun="binding",
    ~opener=title(section),
    ~closer="",
    ~separator="",
    ~child,
    entries,
  )
  |> ValueOutline.layout(~width, ~rows, ~fit_rows?, ~folds);
};

/* Only the sources actually retained by the layout participate in
   choosing disambiguating tags beside each other. */
let bindings = rows => {
  let rec loop = (acc, row) =>
    switch (row) {
    | Row(_, Text(_, Some(entry)), _) => [entry, ...acc]
    | Block({ kids, _ }) => List.fold(kids, ~init=acc, ~f=loop)
    | Row(
        _,
        Text(_, None) | Segment(_) | Summary(_) | Reference(_) | Pretty(_) |
        More(_),
        _,
      ) => acc
    };
  List.fold(rows, ~init=[], ~f=loop) |> List.rev;
};
