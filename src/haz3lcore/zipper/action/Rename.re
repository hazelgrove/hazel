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
let row_site = (map: PageStatics.t, info: Language.Info.t) => {
  let (pat, _, _) = GeneralTreeUtils.declaration_parts(info);
  switch (
    Option.bind(pat, ~f=id =>
      PageStatics.optional(PageStatics.lookup(id, map))
    )
  ) {
  | Some((InfoPat(_) | InfoTPat(_)) as p) =>
    switch (GeneralTreeUtils.binders_of(~params=false, p)) {
    | [b] => Some(b.id)
    | []
    | [_, _, ..._] => None
    }
  /* An unfinished item can have no checked pattern. */
  | Some(
      InfoExp(_) | InfoMod(_) | InfoSig(_) | InfoMPat(_) | InfoTyp(_) |
      InfoLabel(_) |
      InfoDrv(_) |
      Secondary(_),
    )
  | None => None
  };
};

let target = (~id=?, source: PageStatics.t, z: Zipper.t) => {
  let symbol = info =>
    PageStatics.optional(PageStatics.symbol(source, info));
  let site =
    switch (id) {
    | None => Indicated.ci_of(z, source) |> Option.bind(~f=symbol)
    | Some(id) =>
      PageStatics.optional(PageStatics.lookup(id, source))
      |> Option.bind(~f=info =>
           switch (symbol(info)) {
           | Some(_) as found => found
           | None => row_site(source, info)
           }
         )
    };
  switch (site) {
  | None => Error("Choose a name defined in this editor.")
  | Some(site) =>
    open Result.Let_syntax;
    let%bind ids =
      switch (PageStatics.occurrences(source, site)) {
      | Current(_, ids) => Ok(ids)
      | Not_asked => Error("Rename needs the whole program.")
      | Pending(_) => Error("Still checking this program.")
      };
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

/* An inner offset belongs to its own piece. Clamp the start to the
   last selectable character and the end to the right edge, so a
   nonempty selection stays nonempty even within a shortened token. */
let fix_caret = (ids: Id.Set.t, name, z: Zipper.t): Zipper.t => {
  let fit = (~ending, piece: option(Piece.t), caret: CaretBase.t) =>
    switch (caret, piece) {
    | (Inner(n), Some(Tile(t))) when Id.Set.mem(ids, t.id) =>
      let last = Token.length(name) - 2;
      last < 0 || ending && n > last ? CaretBase.Outer : Inner(min(n, last));
    /* Outer caret or non-renamed piece keeps its offset unchanged. */
    | _ => caret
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
          Language.Info.is_error(data)
          && !
               Option.exists(
                 Sites.lookup(key, before),
                 ~f=Language.Info.is_error,
               )
        )) {
      Error("Renaming this definition would cause an error.");
    } else {
      Ok();
    }
  };
};

/* A joined editor verifies the candidate in every program containing it. */
type check =
  (target, string, Zipper.t, CachedStatics.t) => result(unit, string);
let go =
    (
      ~root: Sort.t,
      ~settings=Language.CoreSettings.on,
      ~statics=CachedStatics.empty,
      ~check_rename=?,
      ~id=?,
      name: Token.t,
      z: Zipper.t,
    )
    : Result.t(Zipper.t, string) => {
  open Result.Let_syntax;
  let settings = {
    ...settings,
    Language.CoreSettings.statics: true,
  };
  let initial =
    switch (check_rename) {
    | Some(_) => Some(statics)
    | None => CachedStatics.for_zipper(~settings, z, statics)
    };
  let before =
    switch (initial) {
    | Some(s) => s.info_map
    | None => CompositionGo.Public.mk_statics_with(~root, settings, z)
    };
  let source =
    switch (initial) {
    | Some(s) => PageStatics.of_cache(s)
    | None => PageStatics.local(before)
    };
  let%bind { site, ids, name: old_name } as target = target(~id?, source, z);
  if (String.equal(name, old_name)) {
    Ok(z);
  } else {
    let invalid = ref(false);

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
            if (Option.is_none(changed)) {
              invalid := true;
            };
            changed;
          } else {
            None;
          },
        z,
      );
    if (invalid^) {
      Error("\"" ++ name ++ "\" is not a valid name here.");
    } else {
      let renamed =
        fix_caret(ids, name, renamed) |> Settle.go(~was=z, ~root);
      /* Some references are generated by statics and have no tile. The
         binding comparison in verify checks every surviving id, including
         uses in a different cell that the edit could not reach. */
      let%bind () =
        switch (check_rename) {
        | Some(check) => check(target, name, renamed, statics)
        | None =>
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
          if (Sort.equal(root, Exp)) {
            CachedStatics.offer(~settings, renamed, checked);
          };
          Ok();
        };
      Ok(renamed);
    };
  };
};
