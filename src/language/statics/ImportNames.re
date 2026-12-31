/* Read the list against one signature, before any of the names can
   shadow another. The definitions themselves are checked as ordinary
   lets and type aliases by Statics. */
type member = {
  label: Label.t,
  name: string,
  value: bool,
  type_: option(Typ.t),
  constructor: option(Typ.t),
  missing: bool,
};

type selection = {
  names: list(string),
  members: list(member),
  errors: list(list(Mark.t)),
  receiver_error: list(Mark.t),
};

let read = (~ctx, receiver: Info.exp, labels) => {
  let self = Path.here(ctx, receiver.known);
  let signature = Typ.head_sig(ctx, receiver.elab_syn_ty);
  let items = Option.value_map(signature, ~default=[], ~f=Sig.items);
  let members = Sig.members(items);
  let holes = Sig.holes(items);
  let exports = Option.map(signature, ~f=ConstructorStaticsHelpers.exports(ctx));
  let names =
    Option.value_map(exports, ~default=[], ~f=e => e.labels)
    @ Sig.type_names(members)
    |> List.stable_dedup;
  let receiver_error =
    switch (signature, Typ.head(ctx, receiver.elab_syn_ty).term) {
    | (Some(_), _)
    | (None, Unknown(_)) => []
    | _ when !List.is_empty(receiver.marks) => []
    | _ => [Mark.ImportError("Expected a module to import from.")]
    };
  let seen = Hash_set.create((module String));
  let read_one = label =>
    switch (Label.name(label)) {
    | None => (None, [])
    | Some(name) when Hash_set.mem(seen, name) =>
      (None, [Mark.DuplicateLabel(name, Typ.temp(Label(name)))])
    | Some(name) =>
      Hash_set.add(seen, name);
      let type_member = Sig.has_type(members, name);
      let field = Option.is_some(Sig.find_value(members, name));
      let selected =
        Option.value_map(exports, ~default=ConstructorStaticsHelpers.Missing,
          ~f=e => e.select(~self?, ~before_dot=false, name));
      let constructor =
        switch (selected) {
        | Variant(q) => Some(q.schema)
        | _ => None
        };
      let missing = !field && !type_member && Option.is_none(constructor);
      let marks =
        switch (selected) {
        | NeedsPath => [Mark.TypWantPath]
        | _ when missing && Option.is_some(signature) && !holes.values && !holes.types =>
          [Mark.ModuleMemberNotFound({name, members: names})]
        | _ when type_member && Option.is_none(self) => [Mark.TypWantPath]
        | _ => []
        };
      let type_ =
        if (type_member) {
          Option.map(self, ~f=p => Typ.project(p, [name]));
        } else if (missing && Token.is_ctr(name)) {
          Some(Typ.temp(Unknown(Internal)));
        } else {
          None;
        };
      (Some({label, name, value: field || missing, type_, constructor, missing}), marks);
    };
  let (requested, errors) = List.unzip(List.map(labels, ~f=read_one));
  {names, members: List.filter_opt(requested), errors, receiver_error};
};

let aliases = (ctx, member: member) => {
  let id = Label.rep_id(member.label);
  let name = TyVar.of_written(member.name);
  let ctx =
    switch (member.type_) {
    | None => ctx
    | Some(ty) =>
      let tp: TPat.t = IdTagged.mk_internal([id], Var(name));
      switch (TypeDecl.resolve(ctx, tp, ty)) {
      | None => ctx
      | Some(decl) => TypeDecl.bind_constructors(TypeDecl.bind(ctx, decl), decl)
      };
    };
  switch (member.constructor) {
  | None => ctx
  | Some(typ) =>
    Ctx.extend(ctx, ConstructorEntry({
      name, id, typ, known: Known.nothing, custom_statics: None,
    }))
  };
};

/* Type references and constructor patterns have binding sites but
   are not free variables of the running program. */
let warnings = (members, scope_co_ctx, m: StaticsBase.Map.t) => {
  let uses = lazy(
    Id.Map.fold(m, ~init=Id.Set.empty, ~f=(~key as _, ~data, ids) =>
      switch (data) {
      | Info.InfoTyp({user_term: {term: Var(_), _}, _})
      | InfoPat({user_term: {term: Constructor(_), _}, _})
      | InfoExp({user_term: {term: Constructor(_), _}, _}) =>
        Option.value_map(Info.get_binding_site(data), ~default=ids, ~f=Id.Set.add(ids))
      | _ => ids
      }
    )
  );
  List.fold(members, ~init=m, ~f=(m, member) => {
    let id = Label.rep_id(member.label);
    switch (Id.Map.find(m, id)) {
    | Some(Info.InfoLabel({marks: [], _} as info)) when !member.missing =>
      let used =
        (Option.is_some(member.type_) || Option.is_some(member.constructor))
        && Id.Set.mem(Lazy.force(uses), id);
      let warnings = used ? [] : Warning.var_is_unused(scope_co_ctx, member.name);
      Id.Map.set(m, ~key=id, ~data=Info.InfoLabel({...info, warnings}));
    | _ => m
    }
  });
};
