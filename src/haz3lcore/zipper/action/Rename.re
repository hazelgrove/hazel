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

/* The occurrences of the name at the caret, and that name, given z's
   statics */
let occurrences =
    (info_map: Language.Statics.Map.t, z: Zipper.t)
    : Result.t((Id.Set.t, Token.t), string) => {
  let ids =
    switch (Indicated.ci_of(z, info_map)) {
    | Some(ci) =>
      Id.Set.of_list(Language.Statics.Map.var_highlight_ids(info_map, ci))
    | None => Id.Set.empty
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
      Ok((ids, name))
    | [Some(_), ..._]
    | [None, ..._]
    | [] => Error("Not every occurrence of this name is spelled the same.")
    };
  };
};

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
   bindings and acquires no new static errors. */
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
        preserves_bindings(~before=old_map, new_map)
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
  let%bind (ids, old_name) = occurrences(info_map, z);
  let not_valid = () => Error("\"" ++ name ++ "\" is not a valid name here.");
  if (String.equal(name, old_name)) {
    Ok(z);
  } else {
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
