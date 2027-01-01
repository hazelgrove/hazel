open Language;
open Language.Statics;

/* Module members end at their separator. Both selection and validation
   need to distinguish them from bindings with a continuation. */
let is_module_member = info =>
  Option.is_some(Option.bind(Info.any_of(info), ~f=Any.is_mod));

/* The infos of the wanted parts of a binding, out of those of the program. A
   part is not checked again by itself: what it means can depend on where it
   stands. A function's name in `let f(x) = …` is no constructor pattern, and
   the definition in `let id : a -> a = fun (x : a) -> x` is checked in the
   `typfun` that its annotation puts around it. */
let subtree_of =
    (
      ~info: Info.t,
      ~orig_info_map: Id.Map.t(Info.t),
      ~target: Action.Structural.target,
      ~initial_info_map: Statics.Map.t,
      ~before: Info.t,
    )
    : Statics.Map.t => {
  let no_binding = () =>
    raise(
      Failure(
        "UNIMPLEMENTED_NODE_TYPE: Only let, theorem, type alias, and module expressions are currently supported as nodes",
      ),
    );
  let binding_ids = () =>
    switch (info) {
    | InfoExp({ user_term, _ }) =>
      switch (DefForm.binding_ids(user_term)) {
      | Some(ids) => ids
      | None => no_binding()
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
  let (roots, stop) =
    switch (target) {
    | Pattern =>
      let (pat, _, _) = binding_ids();
      ([pat], None);
    | Definition =>
      let (pat, def, _) = binding_ids();
      ([pat, def], None);
    | Body =>
      let (pat, def, body) = binding_ids();
      ([pat, def, body], None);
    | BindingClause when is_module_member(before) =>
      /* Replacement members are siblings. The unchanged members keep their
         ids, and EditIdentity can also reuse the selected member itself. */
      let items =
        Info.parent_id_of(before)
        |> Option.bind(~f=id => Statics.Map.lookup_exp(id, orig_info_map))
        |> Option.bind(~f=(parent: Info.exp) =>
             Exp.module_items(parent.user_term)
           )
        |> Util.OptUtil.get_or_fail("Expected an enclosing module");
      let roots =
        List.map(items, ~f=Mod.rep_id)
        |> List.filter(~f=id =>
             Id.equal(id, Info.id_of(before))
             || !Id.Map.mem(initial_info_map, id)
           );
      (roots, None);
    | BindingClause =>
      /* The original continuation and surrounding scope bound the entire
         replacement, even when the first or last header has no name.
         Include marks on the headers themselves (e.g. an invalid use). */
      let continuation =
        Info.any_of(before)
        |> Option.bind(~f=Any.is_exp)
        |> Option.bind(~f=DefForm.body)
        |> Option.map(~f=Exp.rep_id);
      let outside = Id.Set.of_list(Info.ancestors_of(before));
      let ancestors =
        switch (
          Option.bind(continuation, ~f=id =>
            Statics.Map.lookup(id, orig_info_map)
          )
        ) {
        | Some(ci) => Info.ancestors_of(ci)
        /* A hole can acquire a fresh id. */
        | None => Info.ancestors_of(info)
        };
      let root =
        List.take_while(ancestors, ~f=id => !Id.Set.mem(outside, id))
        |> List.last
        |> Option.value(~default=Info.id_of(info));
      ([root], continuation);
    };
  let is_root = Id.Set.mem(Id.Set.of_list(roots));
  let rec inside = ids =>
    switch (ids) {
    | [] => false
    | [id, ...rest] =>
      !Option.exists(stop, ~f=Id.equal(id))
      && (is_root(id) || inside(rest))
    };
  Id.Map.filter(orig_info_map, ~f=part =>
    inside([Info.id_of(part), ...Info.ancestors_of(part)])
  );
};

/* Match names in the order they occur on the two sides of a pattern
   edit. A function definition also binds its arguments in the definition. */
let pattern_bindings = (curr: Info.t): Binding.s => {
  switch (curr) {
  /* A theorem names a fact. It binds no value references to rewrite. */
  | InfoHyp(_) => []
  | _ =>
    let p =
      switch (curr) {
      | InfoPat({ user_term: p, _ }) => p
      | InfoMPat({ user_term: mp, _ }) => MPat.to_pat(mp)
      | _ => raise(Failure("Expected a value or module pattern"))
      };
    switch (SugaredLet.detect(p)) {
    | Some((f, args, _)) =>
      List.concat_map(
        [f, ...SugaredLet.value_params(args)],
        ~f=Pat.bindings,
      )
    | None => Pat.bindings(p)
    };
  };
};

/* Check the whole scope conservatively, even under local shadowing. A module
   item's scope is the rest of the literal, including bare expression items.
   An earlier member of the same name would also lose its exported label, but
   locals in earlier definitions are out of scope. */
let name_occurs_within =
    (~root_id: Id.t, ~info_map: Id.Map.t(Info.t), name: string): bool => {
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
   belongs to the interface of the module. */
let update_use_sites_of_pat =
    (~z, ~info_map: Statics.Map.t, ~old_bindings: Binding.s, ~new_names) => {
  let changes =
    List.map2_exn(old_bindings, new_names, ~f=(binding: Binding.t, name) =>
      (binding.id, (binding.name, name))
    )
    |> Id.Map.of_list;
  Id.Map.fold(info_map, ~init=z, ~f=(~key as id, ~data as info, z) =>
    switch (info) {
    | InfoExp({ user_term: { term: Var(_) | Constructor(_), _ }, _ })
    | InfoTyp({ user_term: { term: Var(_), _ }, _ }) =>
      switch (
        Option.bind(Info.get_binding_site(info), ~f=Id.Map.find(changes))
      ) {
      | Some((before, after)) when !String.equal(before, after) =>
        switch (Select.tile(id, z)) {
        | Some(selected) =>
          Parser.to_zipper(~root=Exp, ~zipper_init=selected, after)
          |> Option.value(~default=z)
        | None => z
        }
      | _ => z
      }
    | _ => z
    }
  );
};
