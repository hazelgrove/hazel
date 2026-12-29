/* What the value of an expression is another name for: a module, by its path;
   the parts of a tuple, in the order of the fields of its type; or nothing. */
type named =
  | Nothing
  | Module(Typ.t, Ctx.t)
  | Members(list((string, Typ.t, Ctx.module_aliases, Ctx.t)))
  | Parts(list(named));

/* The entries of a tuple in the order statics matched them with the fields of
   the type expected, as it noted. */
let as_matched =
    (
      ~rep_id: 'e => Id.t,
      label_inference: option(Info.label_inference(_)),
      entries: list(TupleEntry.t('e)),
    )
    : option(list('e)) =>
  switch (label_inference) {
  | Some(MultiLabelInference({ matched, _ })) =>
    let values = List.map(entries, ~f=TupleEntry.value);
    List.map(matched, ~f=id =>
      List.find(values, ~f=e => Id.equal(rep_id(e), id))
    )
    |> Option.all;
  /* The infos of a value that was put into a tuple are its own. */
  | Some(SingletonLabelInference(_))
  | None => None
  };

/* [m] has what the parts of [e] were found to be. */
let rec result_of = (e: Exp.t) =>
  switch (e.term) {
  | Parens(inner) =>
    let result = result_of(inner);
    phys_equal(result, inner) ? e : result;
  | Projector(_, e)
  | Let(_, _, e)
  | TyAlias(_, _, e)
  | ModuleExp(_, _, e)
  | Theorem(_, _, e)
  | Use(_, e)
  | Filter(_, e)
  | Seq(_, e) => result_of(e)
  | _ => e
  };

let rec named_by = (m: StaticsBase.Map.t, e: Exp.t): named => {
  named_at(m, e, StaticsBase.Map.lookup_exp(Exp.rep_id(e), m));
}
and named_at = (m, e: Exp.t, analyzed: option(Info.exp)): named =>
  switch (e.term, analyzed) {
  /* A lifted value names the same part as an explicit one-field tuple.
     The info before the lift can itself describe a tuple or another lift. */
  | (
      _,
      Some({
        label_inference:
          Some(SingletonLabelInference({ pre_labeled_info, _ })),
        _,
      }),
    ) =>
    Parts([named_at(m, e, Some(pre_labeled_info))])
  | (Var(_) | Constructor(_), Some({ ctx, _ })) =>
    switch (ModuleHelpers.path_root(ctx, e)) {
    | Some({ name, typ, _ }) when Typ.is_module(ctx, typ) =>
      Module(Typ.canonical_path(ctx, Var(name) |> Typ.temp), ctx)
    | Some(_)
    | None => Nothing
    }
  | (Dot(_), Some({ ctx, elab_syn_ty, _ }))
      when Typ.is_module(ctx, elab_syn_ty) =>
    let root = e =>
      switch (named_by(m, e)) {
      | Module(path, _) => Some(path)
      | Members(_)
      | Parts(_)
      | Nothing => None
      };
    ModuleHelpers.path_of(~root, m, e)
    |> Option.value_map(~default=Nothing, ~f=path =>
         Module(Typ.canonical_path(ctx, path), ctx)
       );
  | (
      Parens(e) | Projector(_, e) | Let(_, _, e) | TyAlias(_, _, e) |
      ModuleExp(_, _, e) |
      Theorem(_, _, e) |
      Use(_, e) |
      Filter(_, e) |
      Seq(_, e),
      _,
    ) =>
    named_by(m, e)
  | (Module(items), _) =>
    Members(
      List.concat_map(items, ~f=item =>
        switch (StaticsBase.Map.lookup(Mod.rep_id(item), m)) {
        | Some(InfoMod({ exported_modules, ctx, _ })) =>
          List.map(exported_modules, ~f=((label, path, aliases)) =>
            (label, path, aliases, ctx)
          )
        | _ => []
        }
      ),
    )
  | (Tuple(entries), Some({ label_inference, elab_syn_ty, _ })) =>
    switch (
      as_matched(~rep_id=Exp.rep_id, label_inference, entries),
      Typ.term_of(elab_syn_ty),
    ) {
    | (Some(es), Prod(fields)) when List.length(es) == List.length(fields) =>
      Parts(List.map(es, ~f=named_by(m)))
    /* One with a label twice has fewer fields than entries. */
    | (Some(_) | None, _) => Nothing
    }
  | (
      Var(_) | Constructor(_) | Dot(_) | Tuple(_) | Asc(_) | Ap(_) |
      DeferredAp(_) |
      TypAp(_) |
      If(_) |
      Match(_) |
      ListLit(_) |
      Cons(_) |
      ListConcat(_) |
      TupleExtension(_) |
      Fun(_) |
      TypFun(_) |
      FixF(_) |
      Forall(_) |
      ProofObject(_) |
      Test(_) |
      HintedTest(_) |
      UnOp(_) |
      BinOp(_) |
      BuiltinFun(_) |
      Closure(_) |
      Atom(_) |
      DrvQuote(_) |
      LivelitName(_) |
      LabelLit(_) |
      Deferral(_) |
      Undefined |
      Invalid(_) |
      EmptyHole |
      MultiHole(_) |
      DynamicErrorHole(_),
      _,
    ) =>
    Nothing
  };

/* A module literal may export the owner of a value in any
   member position. The module aliases have already been checked
   when matching its patterns. Use exactly those identities. */
let bind_owners = (~inner, m, e, ty, paths) => {
  let available =
    switch (named_by(m, e)) {
    | Members(members) => members
    | _ => []
    };
  let remaining = ref(None);
  let on_path = (~up, path) =>
    if (!List.mem(paths, path, ~equal=Typ.fast_equal)) {
      None;
    } else {
      let find = owner =>
        List.find_map(
          available,
          ~f=((label, exported, aliases, _)) => {
            let root =
              Typ.temp(
                TypeMember({
                  up,
                  root: ValueRoot(label),
                }),
              );
            let bind = p =>
              Option.some_if(Typ.fast_equal(p, exported), root);
            Typ.fast_equal(exported, owner)
              ? Some(root)
              : List.find_map(aliases, ~f=((from, to_)) =>
                  Typ.fast_equal(to_, owner)
                    ? Typ.rebase(~find=bind, from) : None
                );
          },
        );
      let alias = Typ.rebase(~find, Typ.canonical_path(inner, path));
      if (Option.is_none(alias)) {
        remaining := Some(path);
      };
      alias;
    };
  switch ((ty: Typ.t).term) {
  | Sig(Closed(_)) =>
    let ty = Typ.bind_paths(~on_path, ty);
    (ty, remaining^);
  | _ => (ty, List.hd(paths))
  };
};

/* The path each variable of [pat] is bound to, in the order they are bound. By
   its place, as a pattern can have two of one name. [m] has what the parts of
   [pat] were found to be. */
let rec paths_of_vars =
        (m: StaticsBase.Map.t, pat: Pat.t, named: named)
        : list((TyVar.t, named)) =>
  switch (pat.term, named) {
  | (Var(x), (Module(_) | Members(_)) as named) => [
      (TyVar.at(x, Binder(Pat.rep_id(pat))), named),
    ]
  | (Parens(pat) | Projector(_, pat), _) => paths_of_vars(m, pat, named)
  | (Tuple(entries), Parts(parts)) =>
    let label_inference =
      switch (StaticsBase.Map.lookup(Pat.rep_id(pat), m)) {
      | Some(InfoPat({ label_inference, _ })) => label_inference
      | Some(
          InfoExp(_) | InfoTyp(_) | InfoTPat(_) | InfoDrv(_) | InfoMod(_) |
          InfoSig(_) |
          InfoMPat(_) |
          InfoLabel(_) |
          Secondary(_),
        )
      | None => None
      };
    /* As many as there are fields are in the order of these. */
    switch (as_matched(~rep_id=Pat.rep_id, label_inference, entries)) {
    | Some(pats) when List.length(pats) == List.length(parts) =>
      List.map2_exn(pats, parts, ~f=paths_of_vars(m)) |> List.concat
    | Some(_)
    | None => []
    };
  | (Var(_) | Tuple(_), _)
  /* An annotation makes a module of its own. */
  | (Asc(_), _)
  | (
      Wild | Atom(_) | Constructor(_) | Ap(_) | Cons(_) | ListLit(_) |
      LabelLit(_) |
      Invalid(_) |
      EmptyHole |
      MultiHole(_),
      _,
    ) =>
    []
  };

let rec depth = (path: Typ.t): int =>
  switch (Typ.term_of(path)) {
  | Path(Select(left, _, _))
  | ProdProjection(left, _) => 1 + depth(left)
  /* A path's root. */
  | _ => 0
  };

/* Binding an item already found the paths of all the parts of its
   pattern. Keep those of exported modules while their context is here,
   including a fresh name for a module with no other name. */
let exported = (ctx, entries) =>
  List.filter_map(entries, ~f=((label, entry: Ctx.var_entry)) =>
    if (Typ.is_module(ctx, entry.typ)) {
      switch (entry.stands_for) {
      | Some(path) => Some((label, path, Typ.member_aliases(ctx, path)))
      | None =>
        Some((label, Typ.temp(Var(entry.name)), entry.member_aliases))
      };
    } else {
      None;
    }
  );

type export = {
  name: TyVar.t,
  destination: Typ.t,
  path: Typ.t,
  aliases: Ctx.module_aliases,
  inside: Ctx.t,
};

type bindings = Ctx.TyVarMap.t((option(Typ.t), Ctx.module_aliases));

let empty = Ctx.TyVarMap.empty;
let at_binder = (notes, name, ctx) =>
  switch (Ctx.TyVarMap.find(notes, name)) {
  | None => ctx
  | Some(data) =>
    Ctx.note_modules(Ctx.TyVarMap.set(empty, ~key=name, ~data), ctx)
  };

let note =
    (
      ~ctx: Ctx.t,
      ~scope: Ctx.t,
      ~declared: list(Var.t)=[],
      (pat: Pat.t, m_pat: StaticsBase.Map.t),
      (def: Exp.t, m_def: StaticsBase.Map.t),
    )
    : bindings => {
  let is_declared = ((x, _)) =>
    List.mem(declared, TyVar.written(x), ~equal=String.equal);
  let is_bound = path =>
    Typ.long_path_root(path)
    |> Option.exists(~f=root =>
         Option.is_some(Ctx.lookup_var_named(ctx, root))
       );
  let paths =
    paths_of_vars(m_pat, pat, named_by(m_def, def))
    |> List.filter(~f=Fn.non(is_declared))
    |> List.concat_map(~f=((x, named)) =>
         switch (Ctx.lookup_var_named(scope, x)) {
         | Some({ name, typ, _ }) when Typ.is_module(scope, typ) =>
           let root = Typ.temp(Var(name));
           switch (named) {
           | Module(path, inside) => [
               {
                 name,
                 destination: root,
                 path,
                 aliases: Typ.member_aliases(inside, path),
                 inside,
               },
             ]
           | Members(members) =>
             List.map(members, ~f=((label, path, aliases, inside)) =>
               {
                 name,
                 destination: Typ.project(~last=ModuleStep, root, [label]),
                 path,
                 aliases,
                 inside,
               }
             )
           | Nothing
           | Parts(_) => []
           };
         | Some(_)
         | None => []
         }
       );
  /* Bind a module before its members, in whichever order they were
     exported. Only the first new owner of a departing module has to
     carry its aliases. The other names already go through that one. */
  let rec bind = (own, notes, paths) =>
    switch (paths) {
    | [] => notes
    | [_, ..._] =>
      let paths =
        List.stable_sort(paths, ~compare=(a, b) =>
          Int.compare(depth(a.path), depth(b.path))
        );
      let (own, notes, next) =
        List.fold(
          paths,
          ~init=(own, notes, []),
          ~f=(
               (own, notes, next),
               { name, destination, path, aliases, inside },
             ) => {
            let find = path => List.Assoc.find(own, path, ~equal=Typ.equal);
            let survives =
              is_bound(path) ? Some(path) : Typ.rebase(~find, path);
            switch (survives) {
            | Some(to_) =>
              let notes =
                Ctx.TyVarMap.update(notes, name, ~f=old =>
                  switch (Typ.term_of(destination)) {
                  | Var(_) => (Some(to_), [])
                  | _ =>
                    let (_, members) =
                      Option.value(old, ~default=(None, []));
                    (None, [(destination, to_), ...members]);
                  }
                );
              (own, notes, next);
            | None =>
              let find = from =>
                Option.some_if(Typ.equal(from, path), destination);
              let next =
                List.fold(aliases, ~init=next, ~f=(next, (from, to_)) =>
                  switch (Typ.rebase(~find, from)) {
                  | None => next
                  | Some(destination) => [
                      {
                        name,
                        destination,
                        path: to_,
                        aliases: Typ.member_aliases(inside, to_),
                        inside,
                      },
                      ...next,
                    ]
                  }
                );
              ([(path, destination), ...own], notes, next);
            };
          },
        );
      bind(own, notes, List.rev(next));
    };
  bind([], Ctx.TyVarMap.empty, paths);
};
