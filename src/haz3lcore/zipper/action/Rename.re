open Util;

/* Rename a binder together with every reference to it (#1292).

   The occurrences are the ones variable highlighting already shows
   (Statics.Map.var_highlight_ids): the binding site indicated at the caret,
   or the one the indicated reference resolves to, plus every term that
   resolves to that site. Each occurrence is a single-token tile, so the
   rename relabels those tiles in place, keeping their ids.

   Member names are part of a module's type:
   1. A member written in a signature is not renamed (refused, naming the
      signature).
   2. A member of a module (`let`, `type`, or `module` item) is renamed only
      if the module is the whole definition of a name without a written
      signature and every use of that name is the head of a projection
      (`M.x`, `M.T`, a path through it), or the module is never named.
   3. The new name must not already be a member of the same module.

   A rename is refused rather than applied when it would not be a pure
   rename:
   - the new name must be a single atom of the same classes as the old one
     at each occurrence's position (Form.atomic_classes), so a variable
     stays a variable rather than becoming a keyword, literal, constructor,
     wildcard or operator;
   - every occurrence must be an editable tile spelled with the old name;
   - after the rename every term must resolve to the same binding site as
     before, so the new name neither captures other references nor is
     captured by an inner binder;
   - the rename must not make any term erroneous, e.g. a type alias named
     after a base type. */

let check_term = term =>
  fst(
    Language.Statics.mk(
      Language.CoreSettings.on,
      Language.Builtins.ctx_init(Some(Language.Operators.default_mode)),
      term,
    ),
  );

let statics = (~root: Sort.t, z: Zipper.t): Language.Statics.Map.t =>
  check_term(MakeTerm.from_zip_for_sem(z, ~root).term);

/* The binding site each term resolves to, including projection labels. */
let binding_sites = (info_map: Language.Statics.Map.t): Id.Map.t(Id.t) =>
  Id.Map.filter_map(
    info_map,
    ~f=Language.Statics.Map.binding_site_of(info_map),
  );

let preserves_bindings = (~before, after) =>
  Id.Map.equal(Id.equal, binding_sites(before), binding_sites(after));

/* Whether some term is erroneous in after but not in before */
let adds_errors =
    (~before: Language.Statics.Map.t, after: Language.Statics.Map.t): bool =>
  Id.Map.existsi(after, ~f=(~key, ~data) =>
    Language.Info.is_error(data)
    && !(
         Id.Map.find(before, key)
         |> Option.value_map(~default=false, ~f=Language.Info.is_error)
       )
  );

/* ==================== Module and signature members ==================== */

module Member = {
  open Language;

  type site =
    | SigMember(Id.t, string)
    | ModMember(Id.t, list(string), string);

  let type_member_names = (items: list(Mod.t)): list(string) =>
    List.filter_map(items, ~f=(item: Mod.t) =>
      switch (item.term) {
      | ModType(tp, _) =>
        TPat.head_name_of(tp) |> Option.map(~f=TyVar.written)
      | ModLet(_)
      | ModRenamed(_)
      | ModuleMod(_)
      | ModVal(_)
      | ModExp(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => None
      }
    );

  let member_of_binding = (m: Statics.Map.t, binding_id: Id.t): option(site) => {
    open OptUtil.Syntax;
    let rec enclosing_item =
      fun
      | [] => None
      | [anc, ...rest] =>
        switch (Statics.Map.lookup(anc, m)) {
        | Some(InfoPat(_) | InfoMPat(_) | InfoTPat(_)) =>
          enclosing_item(rest)
        | Some(InfoMod(mi)) => Some(`Mod(mi))
        | Some(InfoSig(si)) => Some(`Sig(si))
        /* Only patterns sit between a member binder and its Mod/Sig item. */
        | Some(_)
        | None => None
        };
    let type_member = tp => {
      let* (written, head, _) = TPat.alias_head(tp);
      Option.some_if(
        Id.equal(TPat.rep_id(head), binding_id)
        || Id.equal(TPat.rep_id(tp), binding_id),
        TyVar.written(written),
      );
    };
    let* info = Statics.Map.lookup(binding_id, m);
    switch (enclosing_item(Info.ancestors_of(info))) {
    | Some(`Sig({ user_term, ancestors: [sig_id, ..._], _ })) =>
      switch (user_term.term) {
      | SigType(tp, _) =>
        let+ name = type_member(tp);
        SigMember(sig_id, name);
      | SigLet(_)
      | SigModule(_) =>
        let* (name, id) = Sig.declared_value(user_term);
        Option.some_if(Id.equal(id, binding_id), SigMember(sig_id, name));
      | SigHole(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => None
      }
    | Some(`Mod({ user_term, ancestors: [mod_id, ..._], _ })) =>
      let* items =
        switch (Statics.Map.lookup_exp(mod_id, m)) {
        | Some({ user_term: { term: Module(items), _ }, _ }) => Some(items)
        /* Only a Module expression owns Mod items. */
        | Some(_)
        | None => None
        };
      switch (user_term.term) {
      | ModType(tp, _) =>
        let+ name = type_member(tp);
        ModMember(mod_id, type_member_names(items), name);
      | ModLet(_)
      | ModRenamed(_)
      | ModuleMod(_) =>
        let* pat = Mod.binder(user_term);
        let+ b =
          List.find(Pat.bindings(pat), ~f=(b: Binding.t) =>
            Id.equal(b.id, binding_id)
          );
        ModMember(mod_id, List.concat_map(items, ~f=Mod.labels), b.name);
      | ModVal(_)
      | ModExp(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => None
      };
    | Some(`Sig({ ancestors: [], _ }) | `Mod({ ancestors: [], _ }))
    | None => None
    };
  };

  let describe_signature = (m: Statics.Map.t, sig_id: Id.t): string =>
    switch (Statics.Map.lookup_typ(sig_id, m)) {
    | None => "a signature"
    | Some(typ_info) =>
      let alias =
        Option.bind(List.hd(typ_info.ancestors), ~f=anc =>
          switch (Statics.Map.lookup(anc, m)) {
          | Some(InfoExp({ user_term: { term: TyAlias(tp, _, _), _ }, _ }))
          | Some(InfoMod({ user_term: { term: ModType(tp, _), _ }, _ }))
          | Some(
              InfoSig({ user_term: { term: SigType(tp, Some(_)), _ }, _ }),
            ) =>
            TPat.head_name_of(tp) |> Option.map(~f=TyVar.written)
          /* Only a type alias binds a name to a signature; other parents fall
             back to printing the signature type itself. */
          | Some(_)
          | None => None
          }
        );
      "signature "
      ++ (
        switch (alias) {
        | Some(name) => name
        | None =>
          ErrorPrint.Print.typ_among(
            typ_info.ctx,
            [typ_info.ty],
            typ_info.ty,
          )
        }
      );
    };

  /* Whether [use_id] stands directly at the head of a projection (`M.x`,
     `M.T`, or a path through it). */
  let is_projection_head = (m: Statics.Map.t, use_id: Id.t): bool => {
    let rec climb = (child_id, ancs) =>
      switch (ancs) {
      | [anc, ...rest] =>
        switch (Statics.Map.lookup(anc, m)) {
        | Some(
            InfoExp({
              user_term: { term: Parens(_) | Projector(_, _), _ },
              _,
            }) |
            InfoTyp({
              user_term: { term: Parens(_) | Projector(_, _), _ },
              _,
            }),
          ) =>
          climb(anc, rest)
        | Some(
            InfoExp({ user_term: { term: Dot(recv, _), _ }, _ }) |
            InfoPat({ user_term: { term: Qualified(recv, _), _ }, _ }),
          ) =>
          Id.equal(Exp.rep_id(recv), child_id)
        | Some(InfoTyp({ user_term: { term, _ }, _ })) =>
          switch (term) {
          | Path(Select(base, _, _))
          | ProdProjection(base, _) => Id.equal(Typ.rep_id(base), child_id)
          /* Any other type form (including functor calls) uses the module
             as a whole; refusing unknown forms keeps renames sound. */
          | _ => false
          }
        /* Any other enclosing form uses the module as a whole value or type;
           refusing unknown forms keeps renames sound. */
        | Some(_)
        | None => false
        }
      | [] => false
      };
    switch (Statics.Map.lookup(use_id, m)) {
    | Some(InfoExp({ ancestors, _ }) | InfoTyp({ ancestors, _ })) =>
      climb(use_id, ancestors)
    | Some(InfoLabel({ ancestors: [parent, ...rest], _ })) =>
      climb(parent, rest)
    /* Only a value/type use or nested-module label can head a projection. */
    | Some(_)
    | None => false
    };
  };

  let every_use_projects = (m: Statics.Map.t, binder_id: Id.t): bool =>
    Option.exists(Statics.Map.lookup(binder_id, m), ~f=ci =>
      Statics.Map.var_highlight_ids(m, ci)
      |> List.for_all(~f=id =>
           Id.equal(id, binder_id) || is_projection_head(m, id)
         )
    );

  let binding_projects = (m: Statics.Map.t, binder) =>
    switch (binder) {
    | `MPat(mp: MPat.t) =>
      switch (mp.term) {
      | Var(_) => every_use_projects(m, MPat.rep_id(mp))
      /* Any annotated, functor, or hole MPat asks for or abstracts the
         module's type; refusing unknown forms keeps renames sound. */
      | _ => false
      }
    | `Pat(p: Pat.t) =>
      switch (Pat.strip_wrappers(p)) {
      | { term: Var(_), _ } as p => every_use_projects(m, Pat.rep_id(p))
      | { term: Wild, _ } => true
      /* Any other pattern ascribes a signature or destructures the module;
         refusing unknown forms keeps renames sound. */
      | _ => false
      }
    };

  /* Clauses 2 & 4: the module is either the whole definition of an unannotated
     name whose every use is a projection head (recursively through nested
     modules), or never named (top-level, discarded, or directly projected). */
  let rec module_may_rename_member = (m: Statics.Map.t, mod_id: Id.t): bool => {
    let rec climb = (child_id, ancs) =>
      switch (ancs) {
      | [] => true
      | [anc, ...rest] =>
        switch (Statics.Map.lookup(anc, m)) {
        | Some(
            InfoExp({
              user_term: { term: Parens(_) | Projector(_, _), _ },
              _,
            }),
          ) =>
          climb(anc, rest)
        | Some(InfoExp({ user_term: { term: Dot(recv, _), _ }, _ })) =>
          Id.equal(Exp.rep_id(recv), child_id)
        | Some(
            InfoExp({ user_term: { term: ModuleExp(mp, def, _), _ }, _ }),
          )
            when Id.equal(Exp.rep_id(def), child_id) =>
          binding_projects(m, `MPat(mp))
        | Some(InfoExp({ user_term: { term: Let(p, def, _), _ }, _ }))
            when Id.equal(Exp.rep_id(def), child_id) =>
          binding_projects(m, `Pat(p))
        | Some(
            InfoMod({
              user_term: { term: ModuleMod(mp, def), _ },
              ancestors: [outer, ..._],
              _,
            }),
          )
            when Id.equal(Exp.rep_id(def), child_id) =>
          binding_projects(m, `MPat(mp))
          && module_may_rename_member(m, outer)
        | Some(
            InfoMod({
              user_term: { term: ModLet(p, def), _ },
              ancestors: [outer, ..._],
              _,
            }),
          )
            when Id.equal(Exp.rep_id(def), child_id) =>
          binding_projects(m, `Pat(p)) && module_may_rename_member(m, outer)
        /* Any other context (ascription, call argument, branch, tuple, body)
           asks for or exposes the module's type elsewhere; refusing unknown
           forms keeps renames sound. */
        | Some(_)
        | None => false
        }
      };
    Option.exists(Statics.Map.lookup_exp(mod_id, m), ~f=info =>
      climb(mod_id, info.ancestors)
    );
  };

  let check_site = (m: Statics.Map.t, site: site): Result.t(unit, string) =>
    switch (site) {
    | SigMember(sig_id, old_name) =>
      Error(
        Printf.sprintf(
          "Cannot rename \"%s\" because it is a member of %s.",
          old_name,
          describe_signature(m, sig_id),
        ),
      )
    | ModMember(mod_id, names, old_name) =>
      if (List.count(names, ~f=String.equal(old_name)) != 1) {
        Error(
          Printf.sprintf(
            "Renaming \"%s\" would change the members of this module.",
            old_name,
          ),
        );
      } else if (!module_may_rename_member(m, mod_id)) {
        Error(
          Printf.sprintf(
            "Cannot rename \"%s\" because this module's type is used elsewhere.",
            old_name,
          ),
        );
      } else {
        Ok();
      }
    };

  let check_new_name = (new_name: string, site: site): Result.t(unit, string) =>
    switch (site) {
    | SigMember(_) => Ok()
    | ModMember(_, names, old_name) =>
      List.mem(names, new_name, ~equal=String.equal)
        ? Error(
            Printf.sprintf(
              "Renaming \"%s\" to \"%s\" collides with an existing member of this module.",
              old_name,
              new_name,
            ),
          )
        : Ok()
    };

  let check_stitched = (~ids: Id.Set.t, before: Statics.Map.t): bool =>
    List.for_all(Id.Set.to_list(ids), ~f=id =>
      Option.for_all(member_of_binding(before, id), ~f=site =>
        Result.is_ok(check_site(before, site))
      )
    );
};

/* The tiles (outside projectors) whose ids are in ids */
let tiles_of = (ids: Id.Set.t, z: Zipper.t): list(Tile.t) => {
  let found = ref([]);
  let _: Zipper.t =
    ZipperBase.MapPiece.go(
      p => {
        switch (p) {
        | Tile(t) when Id.Set.mem(ids, t.id) => found := [t, ...found^]
        | Tile(_)
        | Grout(_)
        | Projector(_)
        | Secondary(_) => ()
        };
        [p];
      },
      z,
    );
  found^;
};

let resolve_occurrences =
    (info_map: Language.Statics.Map.t, z: Zipper.t)
    : Result.t((Id.Set.t, Token.t, option(Member.site)), string) => {
  open Result.Let_syntax;
  let (ids, member) =
    switch (Indicated.ci_of(z, info_map)) {
    | None => (Id.Set.empty, None)
    | Some(ci) =>
      let ids =
        Id.Set.of_list(Language.Statics.Map.var_highlight_ids(info_map, ci));
      let member =
        if (Id.Set.is_empty(ids)) {
          None;
        } else {
          let binding_id =
            Option.value(
              Language.Statics.Map.binding_site_of(info_map, ci),
              ~default=Language.Info.id_of(ci),
            );
          Member.member_of_binding(info_map, binding_id);
        };
      (ids, member);
    };
  let%bind () =
    switch (member) {
    | Some(site) => Member.check_site(info_map, site)
    | None => Ok()
    };
  let tiles = tiles_of(ids, z);
  if (Id.Set.is_empty(ids)) {
    Error("There is no bound name at the caret to rename.");
  } else if (List.length(tiles) != Id.Set.length(ids)) {
    Error("Some occurrences of this name are hidden (e.g. folded).");
  } else {
    switch (List.map(~f=Tile.single_token, tiles)) {
    | [Some(name), ...rest]
        when List.for_all(rest, ~f=Option.equal(String.equal, Some(name))) =>
      Ok((ids, name, member))
    | [Some(_), ..._]
    | [None, ..._]
    | [] => Error("Not every occurrence of this name is spelled the same.")
    };
  };
};

/* The occurrences of the name at the caret, and that name, given z's
   statics */
let occurrences =
    (info_map: Language.Statics.Map.t, z: Zipper.t)
    : Result.t((Id.Set.t, Token.t), string) =>
  resolve_occurrences(info_map, z)
  |> Result.map(~f=((ids, name, _)) => (ids, name));

/* The name a rename at the caret would replace, or why there is none */
let current_name = (~root: Sort.t, z: Zipper.t): Result.t(Token.t, string) =>
  occurrences(statics(~root, z), z) |> Result.map(~f=snd);

/* The new spelling of tile t, spelled old_name, when name is an atom of the
   same classes there. Delimiters of compound forms (let, in, fun, ...)
   classify as atoms on their own but would misparse in context. */
let relabel = (~old_name: Token.t, name: Token.t, t: Tile.t): option(Tile.t) => {
  let (form, sort) = Form.classify_label(t.sort, [name]);
  let mold = Tile.mold(t);
  !List.mem(Form.delims, name, ~equal=String.equal)
  && Form.equal(form, Tok(name))
  && Sort.equal(sort, t.sort)
  && Mold.equal(Form.mold_of(form, sort), mold)
  && List.equal(
       Form.equal_atomic_form,
       Form.atomic_classes(name, mold),
       Form.atomic_classes(old_name, mold),
     )
    ? Some({
        ...t,
        form,
      })
    : None;
};

/* An inner offset belongs to its own piece. Clamp the start to the
   last selectable character and the end to the right edge, so a
   nonempty selection stays nonempty even within a shortened token. */
let fix_caret = (ids: Id.Set.t, name, z: Zipper.t): Zipper.t => {
  let fit = (~ending, piece: option(Piece.t), caret: CaretBase.t) =>
    switch (caret) {
    | Outer => CaretBase.Outer
    | Inner(n) =>
      switch (piece) {
      | Some(Tile(t)) when Id.Set.mem(ids, t.id) =>
        let last = Token.length(name) - 2;
        last < 0 || ending && n > last
          ? CaretBase.Outer : Inner(min(n, last));
      | Some(Tile(_) | Grout(_) | Secondary(_) | Projector(_))
      | None => caret
      }
    };
  let sel = z.selection;
  if (Selection.is_empty(sel)) {
    let piece = Siblings.neighbor(Right, z.relatives.siblings);
    {
      ...z,
      caret: fit(~ending=false, piece, z.caret),
    };
  } else {
    let right = Direction.equal(sel.focus, Right);
    let caret = fit(~ending=right, Selection.focus_piece(sel), z.caret);
    let anchor_caret =
      fit(~ending=!right, Selection.anchor_piece(sel), sel.anchor_caret);
    {
      ...z,
      caret,
      selection: {
        ...sel,
        anchor_caret,
      },
    };
  };
};

/* A joined editor can verify the settled edit in every program that
   contains one of the renamed tiles. */
type check = (Id.Set.t, Zipper.t) => bool;

/* Whether every distinct stitched program containing a renamed tile keeps its
   bindings, member rules, and acquires no new static errors. */
let check_programs =
    (ids: Id.Set.t, programs: list((Language.Exp.t, Language.Exp.t))): bool => {
  let changed = Id.Set.to_list(ids);
  let checked = ref([]);
  List.for_all(programs, ~f=((before, after)) =>
    if (List.exists(checked^, ~f=((a, b)) =>
          phys_equal(before, a) && phys_equal(after, b)
        )) {
      true;
    } else {
      checked := [(before, after), ...checked^];
      let old_map = check_term(before);
      !List.exists(changed, ~f=Id.Map.mem(old_map))
      || {
        let new_map = check_term(after);
        Member.check_stitched(~ids, old_map)
        && preserves_bindings(~before=old_map, new_map)
        && !adds_errors(~before=old_map, new_map);
      };
    }
  );
};

let go =
    (
      ~check_rename: check=(_, _) => true,
      ~root: Sort.t,
      name: Token.t,
      z: Zipper.t,
    )
    : Result.t(Zipper.t, string) => {
  open Result.Let_syntax;
  let info_map = statics(~root, z);
  let%bind (ids, old_name, member) = resolve_occurrences(info_map, z);
  let not_valid = () => Error("\"" ++ name ++ "\" is not a valid name here.");
  if (String.equal(name, old_name)) {
    Ok(z);
  } else {
    let%bind () =
      switch (member) {
      | Some(site) => Member.check_new_name(name, site)
      | None => Ok()
      };
    let invalid = ref(false);
    let renamed =
      ZipperBase.MapPiece.go(
        p =>
          switch (p) {
          | Tile(t) when Id.Set.mem(ids, t.id) =>
            switch (relabel(~old_name, name, t)) {
            | Some(t) => [Tile(t)]
            | None =>
              invalid := true;
              [p];
            }
          | Tile(_)
          | Grout(_)
          | Projector(_)
          | Secondary(_) => [p]
          },
        z,
      );
    if (invalid^) {
      not_valid();
    } else {
      /* Verify exactly the settled source that the editor will install. */
      let renamed =
        fix_caret(ids, name, renamed) |> Settle.go(~was=z, ~root);
      let renamed_map = statics(~root, renamed);
      if (!preserves_bindings(~before=info_map, renamed_map)) {
        Error(
          "Renaming \""
          ++ old_name
          ++ "\" to \""
          ++ name
          ++ "\" would change what some name refers to.",
        );
      } else if (adds_errors(~before=info_map, renamed_map)) {
        not_valid();
      } else if (!check_rename(ids, renamed)) {
        Error("This change would affect another cell.");
      } else {
        Ok(renamed);
      };
    };
  };
};
