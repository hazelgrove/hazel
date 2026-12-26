[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | ModTheorem
  | ModUse
  | ModFilter
  | ModLet
  | ModType
  | ModExp
  | ModuleMod
  | ModVal;

include TermBase.Mod;

let fast_equal = Equality.syntactic.mod_;
let equal = fast_equal;
let fast_equal_with_annotations = Equality.syntactic_with_annotations.mod_;

let rep_id: t => Id.t = IdTagged.rep_id;

let fresh: term => t = IdTagged.fresh;

/* A bare expression item is its expression: they share ids. */
let of_exp = (e: TermBase.Exp.t): t =>
  IdTagged.mk_internal(IdTagged.ids(e), ModExp(e): term);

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
  | ModTheorem(_) => ModTheorem
  | ModUse(_) => ModUse
  | ModFilter(_) => ModFilter
  | ModLet(_, _, _)
  | ModRenamed(_, _, _) => ModLet
  | ModType(_, _, _) => ModType
  | ModExp(_) => ModExp
  | ModuleMod(_) => ModuleMod
  | ModVal(_, _) => ModVal;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid module"
  | MultiHole => "Broken module"
  | EmptyHole => "Module hole"
  | ModTheorem => "Theorem"
  | ModUse => "Use"
  | ModFilter => "Filter"
  | ModLet => "Let declaration"
  | ModType => "Type declaration"
  | ModExp => "Module expression"
  | ModuleMod => "Module declaration"
  | ModVal => "Module binding";

let temp: term => t = term => {
  term,
  annotation: IdTagged.IdTag.temp(),
};

/* The value pattern a binding item binds: a `let` item's binder, a
   `module` item's name. */
let binder = (item: t): option(TermBase.Pat.t) =>
  switch (item.term) {
  | ModLet(_, p, _) => Some(SugaredLet.binder(p))
  | ModTheorem(_, p, _)
  | ModRenamed(_, p, _) => Some(p)
  | ModuleMod(_, mp, _) => Some(SugaredLet.binder(MPat.to_pat(mp)))
  | ModVal(_, _)
  | ModType(_, _, _)
  | ModUse(_)
  | ModFilter(_)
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
  | ModLet(_, p, _)
  | ModTheorem(_, p, _)
  | ModRenamed(_, p, _) => Some(Pat(p))
  | ModuleMod(_, mp, _) => Some(MPat(mp))
  | ModType(_, tp, _) => Some(TPat(tp))
  | ModVal(_, _)
  | ModUse(_)
  | ModFilter(_)
  | ModExp(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };

let def = (item: t): option(TermBase.Any.t) =>
  switch (item.term) {
  | ModUse(t) => Some(Typ(t))
  | ModFilter(_, e)
  | ModTheorem(_, _, e)
  | ModLet(_, _, e)
  | ModRenamed(_, _, e)
  | ModuleMod(_, _, e)
  | ModExp(e)
  | ModVal(_, e) => Some(Exp(e))
  | ModType(_, _, ty) => Some(Typ(ty))
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };

/* The value names an item binds for the items after it. */
let bound_names = (item: t): list(Var.t) =>
  switch (item.term) {
  | ModVal(x, _) => [x]
  | ModLet(_)
  | ModRenamed(_)
  | ModuleMod(_)
  | ModType(_, _, _)
  | ModTheorem(_)
  | ModUse(_)
  | ModFilter(_)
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
  | ModTheorem(labels, _, _)
  | ModRenamed(labels, _, _) =>
    Util.ListUtil.assoc_opt_by(String.equal, name, labels)
    |> Option.value(~default=name)
  | ModLet(_)
  | ModuleMod(_)
  | ModVal(_)
  | ModType(_, _, _)
  | ModUse(_)
  | ModFilter(_)
  | ModExp(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => name
  };

let labels = (item: t): list(Var.t) =>
  List.map(~f=label(item), bound_names(item));

/* `label=name`, in parentheses, for each renamed binder. */
let renamed_as_written =
    (labels: list((Var.t, Var.t)), p: TermBase.Pat.t, e: TermBase.Exp.t)
    : term =>
  ModLet(
    Plain,
    Pat.map_term(
      ~f_pat=
        (cont, p) =>
          switch (p.term) {
          | Var(name) =>
            switch (Util.ListUtil.assoc_opt_by(String.equal, name, labels)) {
            | Some(label) =>
              Pat.fresh(
                Parens(Pat.fresh(Tuple([TupleEntry.labeled(label, p)]))),
              )
            | None => p
            }
          | Invalid(_)
          | EmptyHole
          | MultiHole(_)
          | Wild
          | Atom(_)
          | ListLit(_)
          | Constructor(_)
          | Cons(_)
          | Tuple(_)
          | LabelLit(_)
          | Parens(_)
          | Projector(_)
          | TypeParams(_)
          | Ap(_)
          | Asc(_) => cont(p)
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
  | ModLet(_, p, _) => {
      ...item,
      term: (ModLet(Plain, p, d): term),
    }
  | ModRenamed(labels, p, _) => {
      ...item,
      term: (ModRenamed(labels, p, d): term),
    }
  | ModuleMod(_, mp, _) => {
      ...item,
      term: (ModuleMod(Plain, mp, d): term),
    }
  | ModTheorem(ls, p, _) => {
      ...item,
      term: (ModTheorem(ls, p, d): term),
    }
  | ModFilter(a, _) => {
      ...item,
      term: (ModFilter(a, d): term),
    }
  | ModUse(_) => item
  | ModExp(_) => {
      ...item,
      term: (ModExp(d): term),
    }
  | ModVal(x, _) => {
      ...item,
      term: (ModVal(x, d): term),
    }
  | ModType(_, _, _)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => item
  };

/* A `let` of a module's name is the `module` item it was before elaboration,
   and so is that name's evaluated binding: as a `let`, the name would read as a
   constructor. */
let module_item_as_written = (item: t): t =>
  switch (item.term) {
  | ModLet(_, p, d) =>
    switch (MPat.of_pat(p)) {
    | Some(mp) => {
        ...item,
        term: (ModuleMod(Plain, mp, d): term),
      }
    | None => item
    }
  | ModVal(x, d) when Token.is_ctr(x) => {
      ...item,
      term: (ModuleMod(Plain, MPat.fresh(Var(x)), d): term),
    }
  | ModVal(_)
  | ModRenamed(_)
  | ModuleMod(_)
  | ModTheorem(_)
  | ModUse(_)
  | ModFilter(_)
  | ModExp(_)
  | ModType(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => item
  };

/* Whether a type pattern's head is a hole: what a type name could still fill,
   following `TPat.head_name_of` through parentheses and parameters. */
let rec has_hole_head = (tp: TermBase.TPat.t): bool =>
  switch (tp.term) {
  | EmptyHole
  | MultiHole(_) => true
  | Parens(inner) => has_hole_head(inner)
  | Param(head, _) => has_hole_head(head)
  | Var(_)
  | Tuple(_)
  | Invalid(_) => false
  };

/* Holes in definitions and annotations do not count. */
let is_hole_item = (item: t): bool =>
  switch (item.term) {
  | EmptyHole
  | MultiHole(_) => true
  | ModType(_, tp, _) => has_hole_head(tp)
  | ModLet(_)
  | ModTheorem(_)
  | ModRenamed(_)
  | ModuleMod(_) => Option.exists(binder(item), ~f=Pat.has_hole_binder)
  | Invalid(_)
  | ModUse(_)
  | ModFilter(_)
  | ModExp(_)
  | ModVal(_) => false
  };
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
  | ModTheorem(_)
  | ModUse(_)
  | ModFilter(_)
  | ModExp(_)
  | ModuleMod(_) => false
  };

/* Type declarations and hole items are inert; split at the first pending value
   item. */
let split_pending = (items: list(t)): (list(t), option((t, list(t)))) => {
  let rec go = (prefix: list(t), items: list(t)) =>
    switch (items) {
    | [] => (List.rev(prefix), None)
    | [
        {
          term: ModVal(_, _) | ModType(_, _, _) | EmptyHole | MultiHole(_),
          _,
        } as item,
        ...rest,
      ] =>
      go([item, ...prefix], rest)
    | [item, ...rest] => (List.rev(prefix), Some((item, rest)))
    };
  go([], items);
};

/* Evidence that a member has a hidden type is for displaying the
   module. Evaluation, projection and equality operate on the value. */
let member_value = (d: TermBase.Exp.t) =>
  switch (d.term) {
  | Asc(v, { term: Unknown(Internal), _ }) => v
  | _ => d
  };

let modval_defs = (items: list(t)): list(TermBase.Exp.t) =>
  List.filter_map(
    ~f=
      (item: t) =>
        switch (item.term) {
        | ModVal(_, d) => Some(member_value(d))
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | ModLet(_, _, _)
        | ModRenamed(_, _, _)
        | ModType(_, _, _)
        | ModTheorem(_)
        | ModUse(_)
        | ModFilter(_)
        | ModExp(_)
        | ModuleMod(_, _, _) => None
        },
    items,
  );

/* Replace the definitions of the evaluated bindings, in order. */
let with_modval_defs =
    (items: list(t), defs: list(TermBase.Exp.t)): list(t) => {
  let rec go = (items: list(t), defs: list(TermBase.Exp.t)) =>
    switch (items, defs) {
    | ([{ term: ModVal(x, old), _ } as item, ...items], [d, ...defs]) =>
      let d =
        switch (old.term) {
        | Asc(_, { term: Unknown(Internal), _ } as ty) => {
            ...old,
            term: (Asc(d, ty): TermBase.Exp.term),
          }
        | _ => d
        };
      [
        {
          ...item,
          term: (ModVal(x, d): term),
        },
        ...go(items, defs),
      ];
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
    | ModType(_, _, _)
    | EmptyHole
    | MultiHole(_) => bindings
    | ModVal(x, d) =>
      Option.map(bindings, ~f=bindings =>
        [(x, member_value(d)), ...bindings]
      )
    | Invalid(_)
    | ModLet(_, _, _)
    | ModRenamed(_, _, _)
    | ModTheorem(_)
    | ModUse(_)
    | ModFilter(_)
    | ModExp(_)
    | ModuleMod(_, _, _) => None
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
let member = (items: list(t), name: Var.t): option(TermBase.Exp.t) => {
  let (evaluated, pending) = split_pending(items);
  let rebound =
    switch (pending) {
    | None => false
    | Some((item, rest)) =>
      List.exists(
        ~f=(item: t) => List.exists(~f=String.equal(name), labels(item)),
        [item, ...rest],
      )
    };
  rebound
    ? None
    : List.find_map(
        ~f=
          (item: t) =>
            switch (item.term) {
            | ModVal(x, d) when String.equal(x, name) =>
              Some(member_value(d))
            | ModVal(_, _)
            | Invalid(_)
            | EmptyHole
            | MultiHole(_)
            | ModLet(_, _, _)
            | ModRenamed(_, _, _)
            | ModType(_, _, _)
            | ModTheorem(_)
            | ModUse(_)
            | ModFilter(_)
            | ModExp(_)
            | ModuleMod(_, _, _) => None
            },
        evaluated,
      );
};

/* The same of a module that went through `?`, where a hole item can be an item
   of any name: a member that an item after all of those binds. */
let member_through_unknown =
    (items: list(t), name: Var.t): option(TermBase.Exp.t) =>
  List.rev(items)
  |> List.take_while(~f=item => !is_hole_item(item))
  |> List.rev
  |> member(_, name);

/* Record an evaluated binding at the end, replacing any earlier binding of
   [name]. */
let add_modval = (items: list(t), name: Var.t, d: TermBase.Exp.t): list(t) =>
  List.filter(
    ~f=
      (item: t) =>
        switch (item.term) {
        | ModVal(x, _) => !String.equal(x, name)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | ModLet(_, _, _)
        | ModRenamed(_, _, _)
        | ModType(_, _, _)
        | ModTheorem(_)
        | ModUse(_)
        | ModFilter(_)
        | ModExp(_)
        | ModuleMod(_, _, _) => true
        },
    items,
  )
  @ [fresh(ModVal(name, d))];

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
          | ModLet(_, _, _)
          | ModRenamed(_, _, _)
          | ModType(_, _, _)
          | ModTheorem(_)
          | ModUse(_)
          | ModFilter(_)
          | ModExp(_)
          | ModuleMod(_, _, _) => names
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
        | ModLet(_, _, _)
        | ModRenamed(_, _, _)
        | ModType(_, _, _)
        | ModTheorem(_)
        | ModUse(_)
        | ModFilter(_)
        | ModExp(_)
        | ModuleMod(_, _, _) => false
        };
      bound_again ? rest : [item, ...rest];
    },
  );
