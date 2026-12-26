open Util;

/* Rename a binder together with every reference to it (#1292).

   The occurrences are the ones variable highlighting already shows
   (Statics.Map.var_highlight_ids): the binding site indicated at the caret,
   or the one the indicated reference resolves to, plus every term that
   resolves to that site. Each occurrence is a single-token tile, so the
   rename relabels those tiles in place, keeping their ids.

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

module Sites = Language.Statics.Map;
type target = {
  site: Id.t,
  ids: Id.Set.t,
  name: string,
};

/* An outline row points at the entire declaration. Resolve its pattern
   without moving the zipper, and leave the choice of a tuple member to
   the user in the code. */
let row_site = (map: Sites.t, info: Language.Info.t) => {
  open Language;
  let pat =
    switch (info) {
    | InfoExp({
        user_term: { term: Let(p, _, _) | Theorem(p, _, _), _ },
        _,
      }) =>
      Some(Pat.rep_id(p))
    | InfoExp({ user_term: { term: ModuleExp(p, _, _), _ }, _ }) =>
      Some(MPat.rep_id(p))
    | InfoExp({ user_term: { term: TyAlias(p, _, _), _ }, _ }) =>
      Some(TPat.rep_id(p))
    | InfoMod({ user_term, _ }) =>
      Option.map(Mod.pat(user_term), ~f=Any.rep_id)
    /* Statements, tests and results have no pattern to name. */
    | _ => None
    };
  switch (Option.bind(pat, ~f=id => Sites.lookup(id, map))) {
  | Some((InfoPat(_) | InfoTPat(_)) as p) =>
    switch (GeneralTreeUtils.binders_of(~params=false, p)) {
    | [b] => Some(b.id)
    | []
    | [_, _, ..._] => None
    }
  /* An unfinished item can have no checked pattern. */
  | _ => None
  };
};

let target = (~id=?, map: Sites.t, z: Zipper.t) => {
  let site =
    switch (id) {
    | None =>
      Indicated.ci_of(z, map) |> Option.bind(~f=Sites.symbol_id(map))
    | Some(id) =>
      Sites.lookup(id, map)
      |> Option.bind(~f=info =>
           switch (Sites.symbol_id(map, info)) {
           | Some(_) as found => found
           | None => row_site(map, info)
           }
         )
    };
  switch (site) {
  | None => Error("Choose a name defined in this editor.")
  | Some(site) =>
    let ids = Sites.ids_referencing_binding(map, site);
    let name = ref(None);
    let _ =
      GeneralTreeUtils.map_tiles(
        t => {
          if (Id.equal(t.id, site)) {
            name := Tile.single_token(t);
          };
          None;
        },
        z,
      );
    switch (name^) {
    | None => Error("This definition is outside the editor.")
    | Some(name) =>
      Ok({
        site,
        ids,
        name,
      })
    };
  };
};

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

/* Inner(n) indexes the token at the caret (the right neighbor, or with a
   char-level selection the selection's focus-side piece): keep it within
   the new name, or leave the token if the new name has no inner positions. */
let fix_caret = (ids: Id.Set.t, name: Token.t, z: Zipper.t): Zipper.t => {
  let indexed =
    switch (z.selection.content) {
    | [] => Siblings.neighbor(Right, z.relatives.siblings)
    | [_, ..._] => Selection.focus_piece(z.selection)
    };
  let renamed =
    switch (indexed) {
    | Some(Tile(t)) => Id.Set.mem(ids, t.id)
    | Some(Grout(_) | Secondary(_) | Projector(_))
    | None => false
    };
  switch (z.caret) {
  | Inner(n) when renamed =>
    let last = Unicode.length(name) - 2;
    {
      ...z,
      caret: last < 0 ? Outer : Inner(min(n, last)),
    };
  | Inner(_)
  | Outer => z
  };
};

/* Exercises check the same edit in each program sharing this cell.
   Only pass the already found uses for the map they came from. */
let verify = (~before, ~after, ~uses_before=?, ~site, ~old_name, name) => {
  let old =
    Language.Binding.{
      name: old_name,
      id: site,
    };
  let by =
    Language.Binding.{
      name,
      id: site,
    };
  switch (
    GeneralTreeUtils.capture(
      ~uses_before?,
      ~before,
      ~after,
      ~pat_before=site,
      ~pat_after=site,
      (Some(old), by),
    )
  ) {
  | Some(reason) => Error(reason)
  | None =>
    if (Id.Map.existsi(after, ~f=(~key, ~data) =>
          switch (Sites.lookup(key, before)) {
          | None => Language.Info.is_error(data)
          | Some(prev) =>
            Language.Info.is_error(data) && !Language.Info.is_error(prev)
          }
        )) {
      Error("\"" ++ name ++ "\" is not a valid name here.");
    } else {
      Ok();
    }
  };
};

let go =
    (
      ~root: Sort.t,
      ~settings=Language.CoreSettings.on,
      ~statics=CachedStatics.empty,
      ~id=?,
      name: Token.t,
      z: Zipper.t,
    )
    : Result.t(Zipper.t, string) => {
  open Result.Let_syntax;
  /* The cache certifies only unstitched editor programs. With exercise
     context, check the local program and require its uses to agree with
     those in the whole exercise before editing it. */
  let settings = {
    ...settings,
    Language.CoreSettings.statics: true,
  };
  let initial = CachedStatics.for_zipper(~settings, z, statics);
  let before =
    Option.value_map(
      initial,
      ~f=(s: CachedStatics.t) => s.info_map,
      ~default=Sites.empty,
    );
  let before =
    Id.Map.is_empty(before)
      ? CompositionGo.Public.mk_statics_with(~root, settings, z) : before;
  let%bind { site, ids, name: old_name } = target(~id?, before, z);
  let%bind () =
    if (Option.is_none(initial)
        && !Id.Map.is_empty(statics.info_map)
        && !statics.outdated) {
      let full = Sites.ids_referencing_binding(statics.info_map, site);
      Id.Set.is_subset(full, ~of_=ids) && Id.Set.is_subset(ids, ~of_=full)
        ? Ok() : Error("This name is also used outside this editor.");
    } else {
      Ok();
    };
  let invalid = Error("\"" ++ name ++ "\" is not a valid name here.");
  if (String.equal(name, old_name)) {
    Ok(z);
  } else {
    let seen = ref(Id.Set.empty);
    let renamed =
      GeneralTreeUtils.map_tiles(
        t =>
          if (Id.Set.mem(ids, t.id)
              && Option.equal(
                   String.equal,
                   Tile.single_token(t),
                   Some(old_name),
                 )) {
            let changed = relabel(~old_name, name, t);
            if (Option.is_some(changed)) {
              seen := Id.Set.add(seen^, t.id);
            };
            changed;
          } else {
            None;
          },
        z,
      );
    if (!Id.Set.is_subset(ids, ~of_=seen^)) {
      invalid;
    } else {
      let checked =
        CachedStatics.init(
          ~settings,
          ~root,
          ~is_dynamic_term=false,
          ~stitch=Fn.id,
          renamed,
        );
      let after = checked.info_map;
      let%bind () =
        verify(~before, ~after, ~uses_before=ids, ~site, ~old_name, name);
      if (Option.is_some(initial)) {
        CachedStatics.offer(~settings, renamed, checked);
      };
      Ok(fix_caret(ids, name, renamed));
    };
  };
};
