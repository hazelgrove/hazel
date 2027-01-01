open Language;
open Language.Statics;

/* The infos of the wanted parts of a binding, out of those of the program. A
   part is not checked again by itself: what it means can depend on where it
   stands. A function's name in `let f(x) = …` is no constructor pattern, and
   the definition in `let id : a -> a = fun (x : a) -> x` is checked in the
   `typfun` that its annotation puts around it. */
let subtree_of =
    (
      ~info: Info.t,
      ~orig_info_map: Id.Map.t(Info.t),
      ~of_pat: bool,
      ~of_def: bool,
      ~of_body: bool,
    )
    : Statics.Map.t => {
  let no_binding = () =>
    raise(
      Failure(
        "UNIMPLEMENTED_NODE_TYPE: Only let, type alias, and module expressions are currently supported as nodes",
      ),
    );
  let (pat, def, body) =
    switch (info) {
    | InfoExp({ user_term, _ }) =>
      switch (Exp.term_of(user_term)) {
      | Let(pat, def, body) => (
          Pat.rep_id(pat),
          Exp.rep_id(def),
          Exp.rep_id(body),
        )
      | TyAlias(tpat, def, body) => (
          TPat.rep_id(tpat),
          Typ.rep_id(def),
          Exp.rep_id(body),
        )
      | ModuleExp(mpat, def, body) => (
          MPat.rep_id(mpat),
          Exp.rep_id(def),
          Exp.rep_id(body),
        )
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | DynamicErrorHole(_)
      | Deferral(_)
      | Undefined
      | Atom(_)
      | DrvQuote(_)
      | ListLit(_)
      | Constructor(_)
      | Fun(_)
      | TypFun(_)
      | Tuple(_)
      | LabelLit(_)
      | Dot(_)
      | LivelitName(_)
      | Var(_)
      | Theorem(_)
      | Forall(_)
      | FixF(_)
      | Use(_)
      | Ap(_)
      | TypAp(_)
      | DeferredAp(_)
      | If(_)
      | Seq(_)
      | Test(_)
      | HintedTest(_)
      | Filter(_)
      | Closure(_)
      | Cons(_)
      | ListConcat(_)
      | UnOp(_)
      | BinOp(_)
      | BuiltinFun(_)
      | Match(_)
      | TupleExtension(_)
      | Asc(_)
      | Parens(_)
      | Projector(_)
      | Module(_) => no_binding()
      }
    | InfoMod({ user_term: item, _ }) =>
      /* A module item has no body. An item is checked as part of its module. */
      let id = part =>
        Option.value_map(part, ~default=Id.invalid, ~f=Any.rep_id);
      (id(Mod.pat(item)), id(Mod.def(item)), Id.invalid);
    | InfoPat(_)
    | InfoTyp(_)
    | InfoTPat(_)
    | InfoLabel(_)
    | InfoSig(_)
    | InfoHyp(_)
    | InfoMPat(_)
    | InfoDrv(_)
    | Secondary(_) => raise(Failure("Current node is not an expression"))
    };
  let roots =
    (of_pat ? [pat] : []) @ (of_def ? [def] : []) @ (of_body ? [body] : []);
  let is_root = List.mem(roots, ~equal=Id.equal);
  Id.Map.filteri(orig_info_map, ~f=(~key as id, ~data as part) =>
    is_root(id) || List.exists(Info.ancestors_of(part), ~f=is_root)
  );
};

/* Match names in the order they occur on the two sides of a pattern
   edit. A function definition also binds its arguments in the definition. */
let pattern_bindings = (curr: Info.t): Binding.s => {
  let p =
    switch (curr) {
    | InfoPat({ user_term: p, _ }) => p
    | InfoMPat({ user_term: mp, _ }) => MPat.to_pat(mp)
    | _ => raise(Failure("Expected a value or module pattern"))
    };
  switch (SugaredLet.detect(p)) {
  | Some((f, args, _)) =>
    List.concat_map([f, ...SugaredLet.value_params(args)], ~f=Pat.bindings)
  | None => Pat.bindings(p)
  };
};

let names_module = (curr: Info.t): bool =>
  switch (curr) {
  | InfoPat({ user_term: p, _ }) => Option.is_some(MPat.module_name(p))
  | InfoMPat(_) => true
  | InfoExp(_)
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoDrv(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoHyp(_)
  | InfoLabel(_)
  | Secondary(_) => false
  };

/* Check the whole scope conservatively, even under local shadowing. A module
   item's scope is the rest of the literal, including bare expression items.
   An earlier member of the same name would also lose its exported label, but
   locals in earlier definitions are out of scope. [is_module]: a module can bring a
   type of its name along, which a type of that name would then mean. */
let name_occurs_within =
    (
      ~is_module: bool,
      ~root_id: Id.t,
      ~info_map: Id.Map.t(Info.t),
      name: string,
    )
    : bool => {
  let (earlier, scope) =
    switch (
      Statics.Map.lookup(root_id, info_map),
      Statics.Map.parent_term_of(info_map, root_id),
    ) {
    | (Some(InfoMod(_)), Some(Exp({ term: Module(items), _ }))) =>
      let (earlier, scope) =
        List.split_while(items, ~f=item =>
          !Id.equal(Mod.rep_id(item), root_id)
        );
      (earlier, Id.Set.of_list(List.map(scope, ~f=Mod.rep_id)));
    | _ => ([], Id.Set.singleton(root_id))
    };
  let occurs = (info: Info.t) =>
    switch (info) {
    | InfoExp({ user_term: { term: Var(n) | Constructor(n, _), _ }, _ })
    | InfoMPat({ user_term: { term: Var(n), _ }, _ })
    | InfoPat({ user_term: { term: Var(n), _ }, _ }) =>
      String.equal(n, name)
    | InfoTPat({ user_term: { term: Var(n), _ }, _ })
    | InfoTyp({
        user_term: { term: Var(n), _ },
        expects: ProjectionExpected,
        _,
      }) =>
      String.equal(TyVar.written(n), name)
    | InfoTyp({ user_term: { term: Var(n), _ }, _ }) when is_module =>
      String.equal(TyVar.written(n), name)
    | InfoExp(_)
    | InfoPat(_)
    | InfoDrv(_)
    | InfoTyp(_)
    | InfoTPat(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoHyp(_)
    | InfoMPat(_)
    | InfoLabel(_)
    | Secondary(_) => false
    };
  List.exists(earlier, ~f=item =>
    List.mem(Mod.labels(item), name, ~equal=String.equal)
  )
  || Id.Map.exists(info_map, ~f=info =>
       occurs(info)
       && (
         Id.Set.mem(scope, Info.id_of(info))
         || List.exists(Info.ancestors_of(info), ~f=Id.Set.mem(scope))
       )
     );
};

/* Resolve each use in the original program. Once the binder is gone
   the same token may name an outer variable or a constructor, or cease
   to be a path. Only edit lexical references. A selected label (M.x)
   belongs to the interface of the module. So does the type that a module brings
   along: under another name the module brings it no more, and a use of it becomes
   the path that it is short for. */
let update_use_sites_of_pat =
    (~z, ~info_map: Statics.Map.t, ~old_bindings: Binding.s, ~new_names) => {
  let changes =
    List.map2_exn(old_bindings, new_names, ~f=(binding: Binding.t, name) =>
      (binding.id, (binding.name, name))
    )
    |> Id.Map.of_list;
  let change_at = site =>
    Option.bind(site, ~f=Id.Map.find(changes))
    |> Option.filter(~f=((before, after)) => !String.equal(before, after));
  Id.Map.fold(info_map, ~init=z, ~f=(~key as id, ~data as info, z) =>
    switch (info) {
    | InfoExp({ user_term: { term: Var(_) | Constructor(_), _ }, _ })
    | InfoTyp({ user_term: { term: Var(_), _ }, _ }) =>
      let text =
        switch (
          change_at(Info.brought_by(info)),
          change_at(Info.get_binding_site(info)),
        ) {
        | (Some((before, after)), _) => Some(after ++ "." ++ before)
        | (None, Some((_, after))) => Some(after)
        | (None, None) => None
        };
      switch (text, Select.tile(id, z)) {
      | (Some(text), Some(selected)) =>
        Parser.to_zipper(~root=Exp, ~zipper_init=selected, text)
        |> Option.value(~default=z)
      | (Some(_) | None, _) => z
      };
    | _ => z
    }
  );
};
