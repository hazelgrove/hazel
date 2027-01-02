[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | ModLet
  | ModType
  | ModExp
  | ModImport
  | ModuleMod
  | ModVal;

include TermBase.Mod;

let fast_equal = Equality.syntactic.mod_;
let equal = fast_equal;
let fast_equal_with_annotations = Equality.syntactic_with_annotations.mod_;

let rep_id: t => Id.t = IdTagged.rep_id;

let fresh: term => t = IdTagged.fresh;

/* Evaluation of the remaining items starts at their first item. A
   bare expression uses that id itself, so cannot name a suffix too. */
let suffix_id = (item: t) =>
  switch (item.term) {
  | ModExp(_) => None
  | _ => Some(rep_id(item))
  };

let suffix = (items: list(t)): TermBase.Exp.t => {
  let term: TermBase.Exp.term = Module(items);
  switch (Option.bind(List.hd(items), ~f=suffix_id)) {
  | Some(id) => IdTagged.mk_internal([id], term)
  | None => IdTagged.fresh(term)
  };
};

/* A bare expression item is its expression: they share ids. */
let of_exp = (e: TermBase.Exp.t): t =>
  IdTagged.mk_internal(IdTagged.ids(e), ModExp(e): term);

let token_as_exp = (item: t): t =>
  switch (item.term) {
  | Invalid(token) =>
    of_exp(
      IdTagged.mk_internal(
        IdTagged.ids(item),
        Invalid(token): TermBase.Exp.term,
      ),
    )
  | EmptyHole
  | MultiHole(_)
  | ModLet(_)
  | ModRenamed(_)
  | ModType(_)
  | ModExp(_)
  | ModImport(_)
  | ModuleMod(_)
  | ModVal(_) => item
  };

let hole = (tms: list(TermBase.Any.t)): TermBase.Mod.term =>
  switch (tms) {
  | [] => EmptyHole
  | [_, ..._] => MultiHole(tms)
  };

let cls_of_term: Grammar.mod_term('a) => cls =
  fun
  | Invalid(_) => Invalid
  | EmptyHole => EmptyHole
  | MultiHole(_) => MultiHole
  | ModLet(_, _)
  | ModRenamed(_, _, _) => ModLet
  | ModType(_, _) => ModType
  | ModExp(_) => ModExp
  | ModImport(_) => ModImport
  | ModuleMod(_) => ModuleMod
  | ModVal(_, _) => ModVal;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid module"
  | MultiHole => "Broken module"
  | EmptyHole => "Module hole"
  | ModLet => "Let definition"
  | ModType => "Type definition"
  | ModExp => "Module expression"
  | ModImport => "Import"
  | ModuleMod => "Module definition"
  | ModVal => "Module binding";

let temp: term => t = term => {
  term,
  annotation: IdTagged.IdTag.temp(),
};

/* The value pattern a binding item binds: a `let` item's binder, a
   `module` item's name. */
let binder = (item: t): option(TermBase.Pat.t) =>
  switch (item.term) {
  | ModLet(p, _) => Some(SugaredLet.binder(p))
  | ModRenamed(_, p, _) => Some(p)
  | ModuleMod(mp, _) => Some(SugaredLet.binder(MPat.to_pat(mp)))
  | ModVal(_, _)
  | ModType(_, _)
  | ModImport(_)
  | ModExp(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };

/* The parts of an item as written: what it binds, and what it binds it to.
   A bare expression item is its expression; an evaluated binding has no
   written pattern. */
let pat = (item: t): option(TermBase.Any.t) =>
  switch (item.term) {
  | ModLet(p, _)
  | ModRenamed(_, p, _) => Some(Pat(p))
  | ModuleMod(mp, _) => Some(MPat(mp))
  | ModType(tp, _) => Some(TPat(tp))
  | ModVal(_, _)
  | ModImport(_)
  | ModExp(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };

let def = (item: t): option(TermBase.Any.t) =>
  switch (item.term) {
  | ModLet(_, e)
  | ModRenamed(_, _, e)
  | ModuleMod(_, e)
  | ModImport(e)
  | ModExp(e)
  | ModVal(_, e) => Some(Exp(e))
  | ModType(_, ty) => Some(Typ(ty))
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };

/* Before statics has the signature these are potential binders.
   Statics determines which namespaces each name actually occupies. */
let import_bindings = (source: TermBase.Exp.t): Binding.s =>
  switch (source.term) {
  | Dot(_, { term: Many(names), _ }) =>
    List.filter_map(names, ~f=l =>
      Option.map(Label.name(l), ~f=name =>
        Binding.{
          name,
          id: Label.rep_id(l),
        }
      )
    )
  /* Only a dot with a member list names imported members. */
  | _ => []
  };

/* The value names an item binds for the items after it. */
let bound_names = (item: t): list(Var.t) =>
  switch (item.term) {
  | ModVal(x, _) => [x]
  | ModLet(_)
  | ModRenamed(_)
  | ModuleMod(_)
  | ModType(_, _)
  | ModImport(_)
  | ModExp(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) =>
    binder(item)
    |> Option.map(~f=Pat.bound_vars)
    |> Option.value(~default=[])
  };

/* The label of the member an item binds under a name: the name itself, unless
   substitution renamed the binder. */
let label = (item: t, name: Var.t): Var.t =>
  switch (item.term) {
  | ModRenamed(labels, _, _) =>
    Util.ListUtil.assoc_opt_by(String.equal, name, labels)
    |> Option.value(~default=name)
  | ModLet(_)
  | ModuleMod(_)
  | ModVal(_)
  | ModType(_, _)
  | ModImport(_)
  | ModExp(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => name
  };

let labels = (item: t): list(Var.t) =>
  List.map(~f=label(item), bound_names(item));

/* An import expands to local let items. Preserve this distinction when
   a partially evaluated module is checked again after a step. */
let is_local = (item: t) =>
  switch (item.annotation.checked) {
  | Exports([]) => true
  | Exports([_, ..._])
  | Unchecked
  | Selected
  | SelectedAt(_) => false
  };

let local = (item: t): t => {
  ...item,
  annotation: {
    ...item.annotation,
    checked: Exports([]),
  },
};

let exported = (item: t) =>
  switch (item.annotation.checked) {
  | Exports(entries) => entries
  | Unchecked
  | Selected
  | SelectedAt(_) => []
  };

let with_exports = (entries, item: t) =>
  switch (entries) {
  | [] => item
  | _ => {
      ...item,
      annotation: {
        ...item.annotation,
        checked: Exports(entries),
      },
    }
  };

/* The item on its own, e.g. a piece in a hole. In a module
   WrittenNames also maps the occurrences in the following items. */
let renamed_as_written = (labels, p, e): term =>
  ModLet(
    Pat.map_term(
      ~f_pat=
        (go, p) =>
          switch (p.term) {
          | Var(x) => {
              ...p,
              term:
                Var(
                  Option.value(
                    List.Assoc.find(labels, x, ~equal=String.equal),
                    ~default=x,
                  ),
                ),
            }
          | _ => go(p)
          },
      p,
    ),
    e,
  );

/* ==================== Evaluated bindings (dynamics) ====================
   A module evaluates item by item; each evaluated binding becomes a ModVal
   item. */

/* Replace the definition carried by an item. */
let with_def = (item: t, d: TermBase.Exp.t): t =>
  switch (item.term) {
  | ModLet(p, _) => {
      ...item,
      term: (ModLet(p, d): term),
    }
  | ModRenamed(labels, p, _) => {
      ...item,
      term: (ModRenamed(labels, p, d): term),
    }
  | ModuleMod(mp, _) => {
      ...item,
      term: (ModuleMod(mp, d): term),
    }
  | ModImport(_) => {
      ...item,
      term: (ModImport(d): term),
    }
  | ModExp(_) => {
      ...item,
      term: (ModExp(d): term),
    }
  | ModVal(x, _) => {
      ...item,
      term: (ModVal(x, d): term),
    }
  | ModType(_, _)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => item
  };

/* A `let` of a module's name is the `module` item it was before elaboration,
   and so is that name's evaluated binding: as a `let`, the name would read as a
   constructor. */
let module_item_as_written = (item: t): t =>
  switch (item.term) {
  | ModLet(p, d) =>
    switch (MPat.of_pat(p)) {
    | Some(mp) => {
        ...item,
        term: (ModuleMod(mp, d): term),
      }
    | None => item
    }
  | ModVal(x, d) when Token.is_ctr(x) => {
      ...item,
      term: (ModuleMod(MPat.fresh(Var(x)), d): term),
    }
  | ModVal(_)
  | ModRenamed(_)
  | ModImport(_)
  | ModuleMod(_)
  | ModExp(_)
  | ModType(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => item
  };

/* Holes in definitions and annotations do not count. */
let is_type_hole = (item: t): bool =>
  switch (item.term) {
  | EmptyHole
  | MultiHole(_) => true
  | ModType(tp, _) => Sig.has_hole_head(tp)
  | _ => false
  };
let is_value_hole = (item: t): bool =>
  switch (item.term) {
  | EmptyHole
  | MultiHole(_) => true
  | ModLet(_)
  | ModRenamed(_)
  | ModuleMod(_) => Option.exists(binder(item), ~f=Pat.has_hole_binder)
  | ModImport(_)
  | ModType(_)
  | ModExp(_)
  | ModVal(_)
  | Invalid(_) => false
  };
let holes = (items: list(t)): Sig.holes => {
  values: List.exists(items, ~f=is_value_hole),
  types: List.exists(items, ~f=is_type_hole),
};
let is_hole_item = item => is_type_hole(item) || is_value_hole(item);
let has_hole_item: list(t) => bool = List.exists(~f=is_hole_item);

let has_run = (item: t): bool =>
  switch (item.term) {
  | ModVal(_) => true
  | EmptyHole
  | MultiHole(_)
  | Invalid(_)
  | ModLet(_)
  | ModRenamed(_)
  | ModType(_)
  | ModExp(_)
  | ModImport(_)
  | ModuleMod(_) => false
  };

/* Type declarations and hole items are inert; split at the first pending value
   item. */
let split_pending = (items: list(t)): (list(t), option((t, list(t)))) => {
  let rec go = (prefix: list(t), items: list(t)) =>
    switch (items) {
    | [] => (List.rev(prefix), None)
    | [
        { term: ModVal(_, _) | ModType(_, _) | EmptyHole | MultiHole(_), _ } as item,
        ...rest,
      ] =>
      go([item, ...prefix], rest)
    | [item, ...rest] => (List.rev(prefix), Some((item, rest)))
    };
  go([], items);
};

let modval_defs = (items: list(t)): list(TermBase.Exp.t) =>
  List.filter_map(
    ~f=
      (item: t) =>
        switch (item.term) {
        | ModVal(_, d) => Some(d)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | ModLet(_, _)
        | ModRenamed(_, _, _)
        | ModType(_, _)
        | ModExp(_)
        | ModImport(_)
        | ModuleMod(_, _) => None
        },
    items,
  );

/* Replace the definitions of the evaluated bindings, in order. */
let with_modval_defs =
    (items: list(t), defs: list(TermBase.Exp.t)): list(t) => {
  let rec go = (items: list(t), defs: list(TermBase.Exp.t)) =>
    switch (items, defs) {
    | ([{ term: ModVal(x, _), _ } as item, ...items], [d, ...defs]) => [
        {
          ...item,
          term: (ModVal(x, d): term),
        },
        ...go(items, defs),
      ]
    | ([item, ...items], defs) => [item, ...go(items, defs)]
    | ([], _) => []
    };
  go(items, defs);
};

/* The value bindings of a module: ignore retained type declarations and hole
   items and return None while any value item is still pending. */
let value_bindings =
    (items: list(t)): option(list((Var.t, TermBase.Exp.t))) =>
  List.fold_right(items, ~init=Some([]), ~f=(item: t, bindings) =>
    switch (item.term) {
    | ModType(_, _)
    | EmptyHole
    | MultiHole(_) => bindings
    | ModVal(x, d) =>
      Option.map(bindings, ~f=bindings => [(x, d), ...bindings])
    | Invalid(_)
    | ModLet(_, _)
    | ModRenamed(_, _, _)
    | ModExp(_)
    | ModImport(_)
    | ModuleMod(_, _) => None
    }
  );

let type_name = (item: t) =>
  switch (item.term) {
  | ModType({ term: Var(n), _ }, _) => Some(TyVar.written(n))
  | ModType(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | ModLet(_)
  | ModRenamed(_)
  | ModExp(_)
  | ModImport(_)
  | ModuleMod(_)
  | ModVal(_) => None
  };

/* The definition of each type member, by its last item. */
let type_bindings = (items: list(t)) =>
  List.foldi(items, ~init=String.Map.empty, ~f=(i, types, item) =>
    switch (item.term, type_name(item)) {
    | (ModType(_, ty), Some(name)) =>
      Map.set(types, ~key=name, ~data=(i, ty))
    | (ModType(_), None)
    | (
        Invalid(_) | EmptyHole | MultiHole(_) | ModLet(_) | ModVal(_) |
        ModRenamed(_) |
        ModImport(_) |
        ModExp(_) |
        ModuleMod(_),
        _,
      ) => types
    }
  );

/* The bindings of two module values paired by name, with the name: None unless both are
   values binding the same names, and neither has a hole item, which could bind
   others. */
let paired_bindings =
    (items1: list(t), items2: list(t))
    : option(list((Var.t, (TermBase.Exp.t, TermBase.Exp.t)))) =>
  switch (value_bindings(items1), value_bindings(items2)) {
  | _ when has_hole_item(items1) || has_hole_item(items2) => None
  | (Some(b1), Some(b2)) when List.length(b1) == List.length(b2) =>
    b1
    |> List.map(~f=((x, v1)) =>
         Util.ListUtil.assoc_opt_by(String.equal, x, b2)
         |> Option.map(~f=v2 => (x, (v1, v2)))
       )
    |> Option.all
  | (Some(_) | None, Some(_) | None) => None
  };

/* Member [name] of a module, which may be stuck on an item: its value, if an
   evaluated item binds it and no item from the stuck one on binds it again. */
let member = {
  let cache = ObjectTable.create();
  let index = items => {
    let (evaluated, pending) = split_pending(items);
    let values =
      List.fold_right(evaluated, ~init=String.Map.empty, ~f=(item: t, values) =>
        switch (item.term) {
        | ModVal(x, d) => Map.set(values, ~key=x, ~data=d)
        | _ => values
        }
      );
    switch (pending) {
    | None => values
    | Some((item, rest)) =>
      List.fold([item, ...rest], ~init=values, ~f=(values, item) =>
        List.fold(labels(item), ~init=values, ~f=Map.remove)
      )
    };
  };
  items => {
    let values =
      switch (items) {
      | [] => String.Map.empty
      | [_, ..._] =>
        ObjectTable.find_or_add(cache, items, () => index(items))
      };
    name => Map.find(values, name);
  };
};

/* The same of a module that went through `?`, where a hole item can be an item
   of any name: a member that an item after all of those binds. */
let member_through_unknown =
    (items: list(t), name: Var.t): option(TermBase.Exp.t) =>
  List.rev(items)
  |> List.take_while(~f=item => !is_value_hole(item))
  |> List.rev
  |> member(_, name);

/* Record an evaluated binding at the end, replacing any earlier binding of
   [name]. */
let add_modval =
    (~item=?, items: list(t), name: Var.t, d: TermBase.Exp.t): list(t) => {
  let checked =
    Option.value_map(item, ~default=[], ~f=source =>
      List.filter(exported(source), ~f=((x, _)) => String.equal(x, name))
    );
  /* A path in a later item still refers to this binding even though
     the pattern has been replaced by the exported value. */
  let site =
    Option.bind(item, ~f=source =>
      Option.bind(binder(source), ~f=p =>
        Pat.map_bindings(p, ~f=(x, p) => (label(source, x), p))
        |> List.find_map(~f=((x, p)) =>
             String.equal(name, x) ? IdTagged.place(p) : None
           )
      )
    );
  let value =
    switch (site) {
    | Some(id) =>
      IdTagged.mk_internal([Id.mk_implicit(), id], ModVal(name, d): term)
    | None => fresh(ModVal(name, d))
    };
  List.filter(
    ~f=
      (item: t) =>
        switch (item.term) {
        | ModVal(x, _) => !String.equal(x, name)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | ModLet(_, _)
        | ModRenamed(_, _, _)
        | ModType(_, _)
        | ModExp(_)
        | ModImport(_)
        | ModuleMod(_, _) => true
        },
    items,
  )
  @ [with_exports(checked, value)];
};

/* The names of the evaluated bindings among [items]. */
let run_names: list(t) => String.Set.t = {
  /* VALID for good: it depends on the list alone. A longer list is found from
     its tail, in one more step. */
  let table = ObjectTable.create();
  let rec tails_not_seen = (above, items: list(t)) =>
    switch (items) {
    | [] => (above, String.Set.empty)
    | [item, ...rest] =>
      switch (ObjectTable.find(table, items)) {
      | Some(names) => (above, names)
      | None => tails_not_seen([(items, item), ...above], rest)
      }
    };
  items => {
    let (above, names) = tails_not_seen([], items);
    List.fold(
      above,
      ~init=names,
      ~f=(names, (items, item: t)) => {
        let names =
          switch (item.term) {
          | ModVal(x, _) => Set.add(names, x)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_)
          | ModLet(_, _)
          | ModRenamed(_, _, _)
          | ModType(_, _)
          | ModExp(_)
          | ModImport(_)
          | ModuleMod(_, _) => names
          };
        ObjectTable.set(table, items, names);
        names;
      },
    );
  };
};

let in_front = (items: list(t), ~rest: list(t)): list(t) =>
  List.fold_right(
    items,
    ~init=rest,
    ~f=(item, rest) => {
      let bound_again =
        switch (item.term) {
        | ModVal(x, _) => Set.mem(run_names(rest), x)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | ModLet(_, _)
        | ModRenamed(_, _, _)
        | ModType(_, _)
        | ModExp(_)
        | ModImport(_)
        | ModuleMod(_, _) => false
        };
      bound_again ? rest : [item, ...rest];
    },
  );
