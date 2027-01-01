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
