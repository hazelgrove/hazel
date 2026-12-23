/* The pattern of a module's name as one, if it is: elaboration made a value
   pattern of it. */
let rec module_name = (p: Pat.t): option(MPat.t) => {
  let at = (term: MPat.term): MPat.t => {
    term,
    annotation: p.annotation,
  };
  switch (Pat.term_of(p)) {
  | Var(x) when Token.is_ctr(x) => Some(at(Var(x)))
  | Asc(p, ty) =>
    Option.map(module_name(p), ~f=(name: MPat.t) => at(Asc(name, ty)))
  | Parens(p) => module_name(p)
  /* No other pattern is a name: a program's own, in capitals, is a
     constructor. */
  | _ => None
  };
};

let item_as_written = (item: Mod.t): Mod.t => {
  let item = Mod.binding_label(item);
  switch (item.term) {
  | ModLet(p, def) =>
    Option.value_map(module_name(p), ~default=item, ~f=name =>
      {
        ...item,
        term: ModuleMod(name, def),
      }
    )
  | ModVal(_)
  | ModRenamed(_)
  | ModuleMod(_)
  | ModType(_)
  | ModExp(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => item
  };
};

/* A binding, as a module's if it binds one. */
let binding = (p: Pat.t, def: Exp.t, body: Exp.t): Exp.term =>
  switch (module_name(p)) {
  | Some(name) => ModuleExp(name, def, body)
  | None => Let(p, def, body)
  };

/* The items, each as written, and the names to bind around them, each with
   the variable it stands for. */
let items_as_written =
    (items: list(Mod.t)): (list((Var.t, Var.t)), list(Mod.t)) => {
  let free = items => Exp.free_vars(Module(items) |> Exp.fresh);
  let mem = (xs, x) => List.mem(xs, x, ~equal=String.equal);
  /* What a name bound around the items must not be. */
  let taken = lazy(free(items) @ List.concat_map(items, ~f=Mod.labels));
  let rec go = (aliases, items: list(Mod.t)) =>
    switch (items) {
    | [] => (aliases, [])
    | [item, ...rest] =>
      let names = Mod.bound_names(item);
      let renamed =
        List.filter_map(
          names,
          ~f=name => {
            let label = Mod.label(item, name);
            String.equal(name, label) ? None : Some((name, label));
          },
        );
      /* The member's names that mean another variable in the items after it. */
      let hiding =
        switch (item.term) {
        | ModVal(x, _) => [x]
        | ModRenamed(_)
        | ModLet(_)
        | ModuleMod(_)
        | ModType(_)
        | ModExp(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_) => List.map(renamed, ~f=snd)
        };
      let used = List.is_empty(hiding) ? [] : free(rest);
      let (aliases, moved) =
        List.filter(hiding, ~f=mem(used))
        |> List.fold_map(
             ~init=aliases,
             ~f=(aliases, x) => {
               let bound = List.map(aliases, ~f=fst);
               let alias =
                 Var.free_name(Var.next_name(x), bound @ Lazy.force(taken));
               ([(alias, x), ...aliases], (x, alias));
             },
           );
      let rest =
        switch (moved @ renamed) {
        | [] => rest
        | [_, ..._] as renames =>
          Substitution.in_mod_items(
            List.map(renames, ~f=((x, x')) => (x, Exp.fresh(Var(x'))))
            |> Environment.of_list,
            rest,
          )
        };
      let (aliases, rest) = go(aliases, rest);
      (aliases, [item_as_written(item), ...rest]);
    };
  go([], items);
};

let f_exp = (continue: Exp.t => Exp.t, e: Exp.t): Exp.t => {
  let (term, rewrap) = Exp.unwrap(e);
  switch (term) {
  | Let(p, def, body) => continue(binding(p, def, body) |> rewrap)
  | Module(items) =>
    let (aliases, items) = items_as_written(items);
    List.fold(
      aliases, ~init=continue(Module(items) |> rewrap), ~f=(e, (alias, x)) =>
      binding(Pat.fresh(Var(alias)), Exp.fresh(Var(x)), e) |> Exp.fresh
    );
  /* No other form is a module's. */
  | _ => continue(e)
  };
};

let exp = (e: Exp.t): Exp.t => Exp.map_term(~f_exp, e);

let any = (any: Any.t): Any.t =>
  Any.map_term(
    ~f_exp,
    switch (any) {
    | Mod(item) => Mod(item_as_written(item))
    | Exp(_)
    | Pat(_)
    | Typ(_)
    | TPat(_)
    | Rul(_)
    | Drv(_)
    | Sig(_)
    | MPat(_)
    | Any(_) => any
    },
  );
