open Language;
open Language.Statics;
open HighLevelNodeMap.Utils;

let subtree_of =
    (
      ~info: Info.t,
      ~orig_info_map: Id.Map.t(Info.t),
      ~of_pat: bool,
      ~of_def: bool,
      ~of_body: bool,
    )
    : Statics.Map.t => {
  let map =
    switch (info) {
    | InfoExp({ user_term: term, _ }) =>
      switch (Exp.term_of(term)) {
      | Let(pat, def, body) when Option.is_some(FunctionSugar.detect(pat)) =>
        /* The surface f(args) binder is only a function definition in
           its enclosing let. Rechecking it as a standalone pattern
           incorrectly demands that f be a constructor. Reuse the
           authoritative statics for the requested surface subtrees. */
        let roots =
          (of_pat ? [Pat.rep_id(pat)] : [])
          @ (of_def ? [Exp.rep_id(def)] : [])
          @ (of_body ? [Exp.rep_id(body)] : []);
        Id.Map.filteri(orig_info_map, ~f=(~key as id, ~data as child) =>
          List.mem(roots, id, ~equal=Id.equal)
          || List.exists(roots, ~f=root =>
               List.mem(Info.ancestors_of(child), root, ~equal=Id.equal)
             )
        );
      | Let(pat, def, body) =>
        let pat_info = pat_to_pat(pat, orig_info_map);
        let def_info = exp_to_exp(def, orig_info_map);
        let body_info = exp_to_exp(body, orig_info_map);

        let pat_map =
          of_pat
            ? {
              let (_, _, m) =
                Statics.upat_to_info_map(
                  ~is_synswitch=false,
                  ~ctx=pat_info.ctx,
                  ~co_ctx=pat_info.co_ctx,
                  ~ana=pat_info.ana,
                  ~ancestors=pat_info.ancestors,
                  pat,
                  Statics.Map.empty,
                );
              m;
            }
            : Statics.Map.empty;

        let def_map =
          of_def
            ? {
              let (_, _, m) =
                Statics.uexp_to_info_map(
                  ~ctx=def_info.ctx,
                  ~ana=def_info.ana,
                  ~is_in_filter=false,
                  ~ancestors=def_info.ancestors,
                  def,
                  pat_map,
                );
              m;
            }
            : pat_map;

        let body_map =
          of_body
            ? {
              let (_, _, m) =
                Statics.uexp_to_info_map(
                  ~ctx=body_info.ctx,
                  ~ana=body_info.ana,
                  ~is_in_filter=false,
                  ~ancestors=body_info.ancestors,
                  body,
                  def_map,
                );
              m;
            }
            : def_map;

        body_map;

      | TyAlias(tpat, tdef, body) =>
        let tpat_info = tpat_to_tpat(tpat, orig_info_map);
        let tdef_info = typ_to_typ(tdef, orig_info_map);
        let body_info = exp_to_exp(body, orig_info_map);

        let tpat_map =
          of_pat
            ? Statics.utpat_to_info_map(
                ~ctx=tpat_info.ctx,
                ~ancestors=tpat_info.ancestors,
                tpat,
                Statics.Map.empty,
              )
              |> snd
            : Statics.Map.empty;
        let tpat_map =
          of_def
            ? Statics.utyp_to_info_map(
                ~ctx=tdef_info.ctx,
                ~ancestors=tdef_info.ancestors,
                tdef,
                tpat_map,
              )
              |> snd
            : tpat_map;

        let body_map =
          of_body
            ? {
              let (_, _, m) =
                Statics.uexp_to_info_map(
                  ~ctx=body_info.ctx,
                  ~ana=body_info.ana,
                  ~is_in_filter=false,
                  ~ancestors=body_info.ancestors,
                  body,
                  tpat_map,
                );
              m;
            }
            : tpat_map;

        body_map;

      | ModuleExp(_, def, body) =>
        let def_info = exp_to_exp(def, orig_info_map);
        let body_info = exp_to_exp(body, orig_info_map);

        /* ModuleExp is expanded to Let in Statics; the MPat gets the same id as the
           expanded Pat, so the map has InfoPat not InfoMPat. We don't need to add
           the MPat - def_info.ctx already has the correct context. */
        let mp_map = Statics.Map.empty;

        let def_map =
          of_def
            ? {
              let (_, _, m) =
                Statics.uexp_to_info_map(
                  ~ctx=def_info.ctx,
                  ~ana=def_info.ana,
                  ~is_in_filter=false,
                  ~ancestors=def_info.ancestors,
                  def,
                  mp_map,
                );
              m;
            }
            : mp_map;

        let body_map =
          of_body
            ? {
              let (_, _, m) =
                Statics.uexp_to_info_map(
                  ~ctx=body_info.ctx,
                  ~ana=body_info.ana,
                  ~is_in_filter=false,
                  ~ancestors=body_info.ancestors,
                  body,
                  def_map,
                );
              m;
            }
            : def_map;

        body_map;

      | _ =>
        raise(
          Failure(
            "UNIMPLEMENTED_NODE_TYPE: Only let, type alias, and module expressions are currently supported as nodes",
          ),
        )
      }
    | _ => raise(Failure("Current node is not an expression"))
    };

  map;
};

/* The names that a binding's pattern binds, with their binding sites. Those of
   `let f(x) = ...` are f and, if PARAMS, its parameters. */
let binders_of = (~params: bool, pat: Info.t): Binding.s =>
  switch (pat) {
  | InfoPat({ user_term, _ }) =>
    switch (FunctionSugar.detect(user_term)) {
    | Some((f, args, _)) =>
      List.concat_map(~f=Pat.bindings, params ? [f, ...args] : [f])
    | None => Pat.bindings(user_term)
    }
  | InfoTPat({ user_term: { term: Var(name), _ } as tpat, _ }) => [
      {
        name: TyVar.written(name),
        id: TPat.rep_id(tpat),
      },
    ]
  | InfoTPat({
      user_term: { term: Invalid(_) | EmptyHole | MultiHole(_), _ },
      _,
    }) =>
    []
  /* Statics has already expanded each module binding to a let, with
     InfoPat at the module pattern's id. */
  | InfoMPat(_)
  | InfoExp(_)
  | InfoTyp(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoLabel(_)
  | InfoDrv(_)
  | Secondary(_) => raise(Failure("Pat is not a pattern"))
  };

/* A binder before an edit of its pattern, if there was one, and after. */
type renaming = (option(Binding.t), Binding.t);

/* Writes the new names at the uses that BEFORE, the statics of the program
   before the edit, records for the old binders. The uses keep their ids. */
let rename_uses =
    (~before: Statics.Map.t, renamings: list(renaming), z: Zipper.t)
    : Zipper.t => {
  let names =
    List.fold(renamings, ~init=Id.Map.empty, ~f=(names, (old, by)) =>
      switch (old) {
      | Some(old) when !String.equal(old.name, by.name) =>
        Statics.Map.ids_referencing_binding(before, old.id)
        |> Id.Set.to_list
        |> List.fold(~init=names, ~f=(names, id) =>
             Id.Map.set(names, ~key=id, ~data=by.name)
           )
      | Some(_)
      | None => names
      }
    );
  let rec rename = (p: Piece.t): Piece.t =>
    switch (p) {
    | Tile(t) =>
      Id.Map.find(names, t.id)
      |> Option.value_map(~default=p, ~f=name =>
           Piece.Tile({
             ...t,
             form: Tok(name),
           })
         )
    | Projector(pr) =>
      Projector({
        ...pr,
        syntax: Zipper.MapPiece.of_piece(updater, rename(pr.syntax)),
      })
    | Grout(_)
    | Secondary(_) => p
    }
  and updater = p => [rename(p)];
  Id.Map.is_empty(names) ? z : Zipper.MapPiece.go(updater, z);
};

let refusal = ((old, by): renaming, reason: string): string => {
  let old =
    Option.value_map(old, ~default="a hole", ~f=(old: Binding.t) =>
      "\"" ++ old.name ++ "\""
    );
  "Not renaming " ++ old ++ " to \"" ++ by.name ++ "\": " ++ reason;
};

/* The labels that INFO's term writes. A module is a labeled tuple of its
   members, so each may be the name of one. */
let labels_of = (info: Info.t): list(string) =>
  switch (info) {
  /* After a dot, and in a tuple, its pattern and its type */
  | InfoLabel({ user_term: { term: Label(l), _ }, _ })
  /* As a value, in backticks */
  | InfoExp({ user_term: { term: LabelLit(l), _ }, _ })
  | InfoPat({ user_term: { term: LabelLit(l), _ }, _ }) => [l]
  | InfoSig({ user_term: { term: SigLet(p), _ }, _ }) =>
    Binding.variable_names(Pat.bindings(p))
  | InfoSig({
      user_term: { term: SigType({ term: Var(name), _ }, _), _ },
      _,
    }) => [
      TyVar.written(name),
    ]
  | InfoLabel(_)
  | InfoSig(_)
  /* A label inside another form is a term of the sort Label, with the info
     above, so these write none themselves. */
  | InfoExp(_)
  | InfoPat(_)
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoMod(_)
  | InfoMPat(_)
  | InfoDrv(_)
  | Secondary(_) => []
  };

/* Why a member of a module may not be renamed. EXPORTED are its binders after
   the edit, without parameters, and OTHERS the names of the other members. */
let member_refusal =
    (
      ~before: Statics.Map.t,
      ~after: Statics.Map.t,
      ~others: list(string),
      ~exported: Binding.s,
      (old, by) as renaming: renaming,
    )
    : option(string) => {
  let old_name = Option.map(old, ~f=(old: Binding.t) => old.name);
  let is_exported =
    List.exists(exported, ~f=({ id, _ }) => Id.equal(id, by.id))
    && !Option.equal(String.equal, old_name, Some(by.name));
  let twice =
    List.find(
      Option.to_list(old_name) @ [by.name],
      ~f=List.mem(others, ~equal=String.equal),
    );
  /* A label has no binding site, so any may be this member's. Those that only
     one of the programs has are not written in it: statics makes them up for a
     module's members. */
  let labels = () =>
    Id.Map.fold(before, ~init=[], ~f=(~key as id, ~data as info, labels) =>
      Id.Map.mem(after, id) ? labels_of(info) @ labels : labels
    );
  switch (old_name, twice) {
  | _ when !is_exported => None
  | (_, Some(name)) =>
    /* The last member of a name is the one that is seen outside, so renaming
       one of two adds a member or takes one away. */
    Some(
      refusal(
        renaming,
        "the module has another member \""
        ++ name
        ++ "\", and only the last one of a name can be used outside.",
      ),
    )
  | (Some(name), None) =>
    let labels = labels();
    /* A label with the new name may be read as this member afterwards. */
    List.find([name, by.name], ~f=List.mem(labels, ~equal=String.equal))
    |> Option.map(~f=label =>
         refusal(
           renaming,
           "the program uses the label \""
           ++ label
           ++ "\", as in `."
           ++ label
           ++ "`, which may be this member and is not renamed.",
         )
       );
  | (None, None) => None
  };
};

/* Whether statics reads the pattern `x` as `x=x`, as it does where the
   definition is a tuple with the one label x: then x is not the tuple but what
   is in it. */
let takes_label = (info: Info.t): bool =>
  switch (info) {
  | InfoPat({ label_inference: Some(SingletonLabelInference(_)), _ }) => true
  | InfoPat({ label_inference: Some(MultiLabelInference(_)) | None, _ })
  /* Only a pattern binds a name. */
  | InfoExp(_)
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoMPat(_)
  | InfoLabel(_)
  | InfoDrv(_)
  | Secondary(_) => false
  };

/* Why a renaming may not stay: a use refers to another binding AFTER it than
   it did BEFORE, or a pattern takes a label only in one of the programs. The
   binder is in the pattern with the id PAT_BEFORE, and then
   PAT_AFTER. */
let capture =
    (
      ~before: Statics.Map.t,
      ~after: Statics.Map.t,
      ~pat_before: Id.t,
      ~pat_after: Id.t,
      (old, by) as renaming: renaming,
    )
    : option(string) => {
  /* Statics binds a module's types at the whole pattern, so with an annotation
     on the module the uses `M.T` are not among those of its name. */
  let uses = (m, pat, binder: Binding.t) =>
    Statics.Map.ids_referencing_binding(m, pat)
    |> Id.Set.to_list
    |> List.fold(
         ~init=Statics.Map.ids_referencing_binding(m, binder.id),
         ~f=Id.Set.add,
       );
  let uses_before =
    Option.value_map(
      old,
      ~default=Id.Set.empty,
      ~f=uses(before, pat_before),
    );
  let uses_after = uses(after, pat_after, by);
  /* Of the uses that both programs have: not the binder itself, nor what
     statics makes up, as the uses that export a module's members. */
  let not_among = (uses', uses) =>
    Id.Set.to_list(uses)
    |> List.filter(~f=id =>
         !Id.Set.mem(uses', id)
         && Id.Map.mem(before, id)
         && Id.Map.mem(after, id)
       );
  let refers = id =>
    Id.Map.find(after, id)
    |> Option.bind(~f=Info.get_binding_site)
    |> Option.is_some;
  let of_types = id =>
    Id.Map.find(before, id)
    |> Option.bind(~f=Info.get_binding_site)
    |> Option.exists(~f=Id.equal(pat_before));
  let is_annotated =
    Option.exists(old, ~f=(old: Binding.t) => !Id.equal(old.id, pat_before));
  let lost = not_among(uses_after, uses_before);
  let changes_label =
    switch (old) {
    | Some(old) when !String.equal(old.name, by.name) =>
      let takes = (m, id) =>
        Id.Map.find(m, id) |> Option.exists(~f=takes_label);
      let differ = (id, id') =>
        !Bool.equal(takes(before, id), takes(after, id'));
      /* The edited pattern has new ids; every other one keeps its own. */
      differ(pat_before, pat_after)
      || differ(old.id, by.id)
      || Id.Map.existsi(before, ~f=(~key as id, ~data as _) =>
           Id.Map.mem(after, id) && differ(id, id)
         );
    | Some(_)
    | None => false
    };
  if (changes_label) {
    Some(
      refusal(
        renaming,
        "a pattern with the name of the only label in its definition stands for what has that label, and this would change for one.",
      ),
    );
  } else if (is_annotated && List.exists(lost, ~f=of_types)) {
    Some(
      refusal(
        renaming,
        "types of this module are used, and with its annotation those uses are not renamed.",
      ),
    );
  } else if (!List.is_empty(lost)) {
    Some(
      refusal(
        renaming,
        List.exists(lost, ~f=refers)
          ? "a use of it is in the scope of another binding of \""
            ++ by.name
            ++ "\", and would refer to that one."
          : "a use of it would no longer be in its scope.",
      ),
    );
  } else if (!List.is_empty(not_among(uses_before, uses_after))) {
    Some(
      refusal(
        renaming,
        "a use of \""
        ++ by.name
        ++ "\" in its scope does not refer to this binding, and then would.",
      ),
    );
  } else {
    None;
  };
};
