open Util;

/* Rename a binder together with every reference to it (#1292).

   The occurrences are the ones variable highlighting already shows
   (Statics.Map.var_highlight_ids): the binding site indicated at the caret,
   or the one the indicated reference resolves to, plus every term that
   resolves to that site. Each occurrence is a single-token tile, so the
   rename relabels those tiles in place, keeping their ids.

   A rename is refused rather than applied when it would not be a pure
   rename:
   - the new name must be a single atom of the same kind at each
     occurrence's position (so not a keyword, literal or operator);
   - every occurrence must be an editable tile spelled with the old name;
   - after the rename every term must resolve to the same binding site as
     before, so the new name neither captures other references nor is
     captured by an inner binder. */

let statics = (~root: Sort.t, z: Zipper.t): Language.Statics.Map.t =>
  fst(
    Language.Statics.mk(
      Language.CoreSettings.on,
      Language.Builtins.ctx_init(Some(Language.Operators.default_mode)),
      MakeTerm.from_zip_for_sem(z, ~root).term,
    ),
  );

/* The binding site each term resolves to */
let binding_sites = (~root: Sort.t, z: Zipper.t): Id.Map.t(Id.t) =>
  Id.Map.filter_map(statics(~root, z), ~f=Language.Info.get_binding_site);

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

/* The occurrences of the name at the caret, and that name */
let occurrences =
    (~root: Sort.t, z: Zipper.t): Result.t((Id.Set.t, Token.t), string) => {
  let info_map = statics(~root, z);
  let ids =
    switch (Indicated.ci_of(z, info_map)) {
    | Some(ci) =>
      Id.Set.of_list(Language.Statics.Map.var_highlight_ids(info_map, ci))
    | None => Id.Set.empty
    };
  let tiles = tiles_of(ids, z);
  switch (List.map(~f=Tile.single_token, tiles)) {
  | _ when Id.Set.is_empty(ids) =>
    Error("There is no bound name at the caret to rename.")
  | _ when List.length(tiles) != Core.Set.Tree.length(ids) =>
    Error("Some occurrences of this name are hidden (e.g. folded).")
  | [Some(name), ...rest]
      when List.for_all(rest, ~f=Option.equal(String.equal, Some(name))) =>
    Ok((ids, name))
  | _ => Error("Not every occurrence of this name is spelled the same.")
  };
};

/* The name a rename at the caret would replace, if any */
let current_name = (~root: Sort.t, z: Zipper.t): option(Token.t) =>
  occurrences(~root, z) |> Result.ok |> Option.map(~f=snd);

/* The new spelling of tile t, when name is an atom of t's own kind there.
   Delimiters of compound forms (let, in, fun, ...) classify as atoms on
   their own but would misparse in context. */
let relabel = (name: Token.t, t: Tile.t): option(Tile.t) => {
  let (form, sort) = Form.classify_label(t.sort, [name]);
  !List.mem(Form.delims, name, ~equal=String.equal)
  && Form.equal(form, Tok(name))
  && Sort.equal(sort, t.sort)
  && Mold.equal(Form.mold_of(form, sort), Tile.mold(t))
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
  switch (z.caret, indexed) {
  | (Inner(n), Some(Tile(t))) when Id.Set.mem(ids, t.id) =>
    let last = Unicode.length(name) - 2;
    {
      ...z,
      caret: last < 0 ? Outer : Inner(min(n, last)),
    };
  | (Inner(_) | Outer, _) => z
  };
};

let go =
    (~root: Sort.t, name: Token.t, z: Zipper.t): Result.t(Zipper.t, string) => {
  open Result.Let_syntax;
  let%bind (ids, old_name) = occurrences(~root, z);
  let invalid = ref(false);
  let renamed =
    ZipperBase.MapPiece.go(
      p =>
        switch (p) {
        | Tile(t) when Id.Set.mem(ids, t.id) =>
          switch (relabel(name, t)) {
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
  if (String.equal(name, old_name)) {
    Ok(z);
  } else if (invalid^) {
    Error("\"" ++ name ++ "\" is not a valid name here.");
  } else if (!
               Id.Map.equal(
                 Id.equal,
                 binding_sites(~root, z),
                 binding_sites(~root, renamed),
               )) {
    Error(
      "Renaming \""
      ++ old_name
      ++ "\" to \""
      ++ name
      ++ "\" would change what some name refers to.",
    );
  } else {
    Ok(fix_caret(ids, name, renamed));
  };
};
