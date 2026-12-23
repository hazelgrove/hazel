[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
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
  | ModLet(_, _)
  | ModRenamed(_, _, _) => ModLet
  | ModType(_, _) => ModType
  | ModExp(_) => ModExp
  | ModuleMod(_) => ModuleMod
  | ModVal(_, _) => ModVal;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid module"
  | MultiHole => "Broken module"
  | EmptyHole => "Module hole"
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
  | ModLet(p, _) => Some(Pat.binder(p))
  | ModRenamed(_, p, _) => Some(p)
  | ModuleMod(mp, _) => Some(MPat.to_pat(mp))
  | ModVal(_, _)
  | ModType(_, _)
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
  | ModExp(e)
  | ModVal(_, e) => Some(Exp(e))
  | ModType(_, ty) => Some(Typ(ty))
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
  | ModType(_, _)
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
  | ModExp(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => name
  };

let labels = (item: t): list(Var.t) =>
  List.map(~f=label(item), bound_names(item));

/* The item with each renamed binder named by its label, as the member it
   declares. The items after it are not told. */
let binding_label = (item: t): t =>
  switch (item.term) {
  | ModRenamed(labels, p, e) =>
    let p =
      Pat.map_term(
        ~f_pat=
          (cont, p) =>
            switch (p.term) {
            | Var(name) => {
                ...p,
                term:
                  Var(
                    Util.ListUtil.assoc_opt_by(String.equal, name, labels)
                    |> Option.value(~default=name),
                  ),
              }
            /* No other pattern binds a name itself. */
            | _ => cont(p)
            },
        p,
      );
    {
      ...item,
      term: ModLet(p, e),
    };
  | ModLet(_)
  | ModuleMod(_)
  | ModVal(_)
  | ModType(_)
  | ModExp(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => item
  };

/* ==================== Evaluated bindings (dynamics) ====================
   A module evaluates item by item; each evaluated binding becomes a ModVal
   item. Its definition is a value `v`, or `v : ty` where a signature gave the
   member a type that says less than the value does: a type it hides is unknown
   there, and the member must not show it. */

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

/* Type declarations are inert; split at the first pending value item. */
let split_pending = (items: list(t)): (list(t), option((t, list(t)))) => {
  let rec go = (prefix: list(t), items: list(t)) =>
    switch (items) {
    | [] => (List.rev(prefix), None)
    | [{ term: ModVal(_, _) | ModType(_, _), _ } as item, ...rest] =>
      go([item, ...prefix], rest)
    | [item, ...rest] => (List.rev(prefix), Some((item, rest)))
    };
  go([], items);
};

/* The value in the definition of an evaluated binding, and the definition with
   another in its place. */
let modval_value =
    (d: TermBase.Exp.t): (TermBase.Exp.t, TermBase.Exp.t => TermBase.Exp.t) =>
  switch (d.term) {
  | Asc(v, ty) => (
      v,
      (
        v => {
          ...d,
          term: Asc(v, ty),
        }
      ),
    )
  /* Any other definition is the value. */
  | _ => (d, Fun.id)
  };

let modval_defs = (items: list(t)): list(TermBase.Exp.t) =>
  List.filter_map(
    ~f=
      (item: t) =>
        switch (item.term) {
        | ModVal(_, d) => Some(fst(modval_value(d)))
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | ModLet(_, _)
        | ModRenamed(_, _, _)
        | ModType(_, _)
        | ModExp(_)
        | ModuleMod(_, _) => None
        },
    items,
  );

/* Replace the values of the evaluated bindings, in order. */
let with_modval_defs =
    (items: list(t), defs: list(TermBase.Exp.t)): list(t) => {
  let rec go = (items: list(t), defs: list(TermBase.Exp.t)) =>
    switch (items, defs) {
    | ([{ term: ModVal(x, d0), _ } as item, ...items], [d, ...defs]) => [
        {
          ...item,
          term: (ModVal(x, snd(modval_value(d0), d)): term),
        },
        ...go(items, defs),
      ]
    | ([item, ...items], defs) => [item, ...go(items, defs)]
    | ([], _) => []
    };
  go(items, defs);
};

/* The value bindings of a module: ignore retained type declarations and
   return None while any value item is still pending. */
let value_bindings =
    (items: list(t)): option(list((Var.t, TermBase.Exp.t))) =>
  List.fold_right(items, ~init=Some([]), ~f=(item: t, bindings) =>
    switch (item.term) {
    | ModType(_, _) => bindings
    | ModVal(x, d) =>
      Option.map(bindings, ~f=bindings => [(x, d), ...bindings])
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | ModLet(_, _)
    | ModRenamed(_, _, _)
    | ModExp(_)
    | ModuleMod(_, _) => None
    }
  );

/* The bindings of two module values paired by name: None unless both are
   values binding the same names. */
let paired_bindings =
    (items1: list(t), items2: list(t))
    : option(list((TermBase.Exp.t, TermBase.Exp.t))) =>
  switch (value_bindings(items1), value_bindings(items2)) {
  | (Some(b1), Some(b2)) when List.length(b1) == List.length(b2) =>
    b1
    |> List.map(~f=((x, v1)) =>
         Util.ListUtil.assoc_opt_by(String.equal, x, b2)
         |> Option.map(~f=v2 => (v1, v2))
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
            | ModVal(x, d) when String.equal(x, name) => Some(d)
            | ModVal(_, _)
            | Invalid(_)
            | EmptyHole
            | MultiHole(_)
            | ModLet(_, _)
            | ModRenamed(_, _, _)
            | ModType(_, _)
            | ModExp(_)
            | ModuleMod(_, _) => None
            },
        evaluated,
      );
};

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
        | ModLet(_, _)
        | ModRenamed(_, _, _)
        | ModType(_, _)
        | ModExp(_)
        | ModuleMod(_, _) => true
        },
    items,
  )
  @ [fresh(ModVal(name, d))];
