/* Read the list against one signature, before any of the names can
   shadow another. The definitions themselves are checked as ordinary
   lets and type aliases by Statics. */
type member = {
  label: Label.t,
  name: string,
  value: bool,
  type_: option(Typ.t),
  constructor: option(ConstructorStaticsHelpers.qualified),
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
  let holes = ModuleHelpers.selection_holes(receiver.known, items);
  let exports =
    Option.map(signature, ~f=ConstructorStaticsHelpers.exports(ctx));
  let names =
    Option.value_map(exports, ~default=[], ~f=e => e.labels)
    @ Sig.type_names(members)
    |> List.stable_dedup(~compare=String.compare);
  let receiver_error =
    switch (signature, Typ.head(ctx, receiver.elab_syn_ty).term) {
    | (Some(_), _)
    | (None, Unknown(_)) => []
    /* Any other non-signature type with prior marks already reports its own error. */
    | _ when !List.is_empty(receiver.marks) => []
    /* Any other non-signature type without prior marks is not a module. */
    | _ => [Mark.ImportError("Expected a module to import from.")]
    };
  let seen = Hash_set.create((module String));
  let read_one = label =>
    switch (Label.name(label)) {
    | None => (None, [])
    | Some(name) when !Token.is_label_name(name) => (
        None,
        [Mark.BadLabel(Label(label))],
      )
    | Some(name) when Hash_set.mem(seen, name) => (
        None,
        [Mark.DuplicateLabel(name, Typ.temp(Label(name)))],
      )
    | Some(name) =>
      Hash_set.add(seen, name);
      let type_member = Sig.has_type(members, name);
      let field = Option.is_some(Sig.find_value(members, name));
      let selected =
        Option.value_map(
          exports, ~default=ConstructorStaticsHelpers.Missing, ~f=e =>
          e.select(~self?, ~before_dot=false, name)
        );
      let constructor =
        switch (selected) {
        | Variant(q) => Some(q)
        | Field(_)
        | NeedsPath
        | Missing => None
        };
      let missing = !field && !type_member && Option.is_none(constructor);
      let marks =
        switch (selected) {
        | NeedsPath => [Mark.TypWantPath]
        | Field(_)
        | Variant(_)
        | Missing
            when
              missing
              && Option.is_some(signature)
              && !holes.values
              && !holes.types => [
            Mark.ModuleMemberNotFound({
              name,
              members: names,
            }),
          ]
        | Field(_)
        | Variant(_)
        | Missing when type_member && Option.is_none(self) => [
            Mark.ImportError(
              "A type member needs a module path. Give the module a name first.",
            ),
          ]
        | Field(_)
        | Variant(_)
        | Missing => []
        };
      let type_ =
        if (type_member) {
          Option.map(self, ~f=p => Typ.project(p, [name]));
        } else if (missing && Token.is_typ_var(name)) {
          Some(Typ.temp(Unknown(Internal)));
        } else {
          None;
        };
      (
        Some({
          label,
          name,
          value: field || missing,
          type_,
          constructor,
          missing,
        }),
        marks,
      );
    };
  let (requested, errors) = List.unzip(List.map(labels, ~f=read_one));
  {
    names,
    members: List.filter_opt(requested),
    errors,
    receiver_error,
  };
};

/* A generated M.x is a separate occurrence from M.y. In particular
   the label of the selection and its binder cannot share a cache key. */
let definition = (receiver, member: member) => {
  let id = Label.rep_id(member.label);
  let copy = (tag: IdTagged.IdTag.t) => {
    ...tag,
    ids: List.map(tag.ids, ~f=Id.derive(~salt="import-" ++ member.name)),
  };
  let label = Grammar.map_label_annotation(copy, member.label);
  /* A constructor and a submodule can both be named A. The definition
     of the variable is the selection of the submodule, as in M.A.x. */
  let label =
    Option.is_none(member.constructor)
      ? label
      : {
        ...label,
        annotation: {
          ...label.annotation,
          checked: Selected,
        },
      };
  let term: Exp.term =
    Dot(Grammar.map_exp_annotation(copy, receiver), label);
  IdTagged.derived(~salt="import-dot", id, term);
};

let aliases = (~source_ctx, ctx, member: member) => {
  let id = Label.rep_id(member.label);
  let name = TyVar.of_written(member.name);
  let ctx =
    switch (member.type_) {
    | None => ctx
    | Some(ty) =>
      let tp: TPat.t = IdTagged.mk_internal([id], Var(name): TPat.term);
      switch (TypeDecl.resolve(source_ctx, tp, ty)) {
      | None => ctx
      /* Bind the alias itself. Only a listed constructor is imported,
         even when the type on the right is a sum. */
      | Some(decl) => TypeDecl.bind(ctx, decl)
      };
    };
  switch (member.constructor) {
  | None => ctx
  | Some({ schema: typ, _ }) =>
    Ctx.extend(
      ctx,
      ConstructorEntry({
        name,
        id,
        typ,
        known: Known.nothing,
        custom_statics: None,
      }),
    )
  };
};

/* Type references and constructor patterns have binding sites but
   are not free variables of the running program. */
let warnings = (members, scope_co_ctx, m: StaticsBase.Map.t) => {
  let uses =
    lazy(
      Id.Map.fold(m, ~init=Id.Set.empty, ~f=(~key as _, ~data, ids) =>
        switch (data) {
        | Info.InfoTyp({ user_term: { term: Var(_), _ }, _ }) =>
          Option.value_map(
            Info.get_binding_site(data),
            ~default=ids,
            ~f=Id.Set.add(ids),
          )
        /* The expected sum can already point at the original declaration. */
        | InfoPat({ user_term: { term: Constructor(name, _), _ }, ctx, _ })
        | InfoExp({
            cls: Exp(Constructor),
            user_term: { term: Constructor(name, _), _ },
            ctx,
            _,
          }) =>
          Option.value_map(Ctx.lookup_ctr(ctx, name), ~default=ids, ~f=e =>
            Id.Set.add(ids, e.id)
          )
        /* Only type variable and constructor nodes carry binding sites outside CoCtx. */
        | _ => ids
        }
      )
    );
  List.fold(
    members,
    ~init=m,
    ~f=(m, member) => {
      let id = Label.rep_id(member.label);
      switch (Id.Map.find(m, id)) {
      | Some(Info.InfoLabel({ marks: [], _ } as info)) when !member.missing =>
        let used =
          (
            Option.is_some(member.type_) || Option.is_some(member.constructor)
          )
          && Id.Set.mem(Lazy.force(uses), id);
        let warnings =
          used ? [] : Warning.var_is_unused(scope_co_ctx, member.name);
        let constructor_site =
          Option.bind(member.constructor, ~f=q =>
            switch (MatchedTyp.ana_ctr_decl(info.ctx, member.name, q.family)) {
            | DeclaredInAna(id) => id
            | NotInAna => None
            }
          );
        Id.Map.set(
          m,
          ~key=id,
          ~data=
            Info.InfoLabel({
              ...info,
              warnings,
              constructor_site,
            }),
        );
      /* Only unmarked, non-missing imported labels receive unused-import warnings. */
      | _ => m
      };
    },
  );
};
