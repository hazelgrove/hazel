open Util;

/* Whether the token to the right of the caret opens a form of several
 * delimiters, or is a delimiter that a form around the caret is missing. Asks
 * the tile, not the token: `<=` is a leading delimiter to Form.Expansion,
 * but of a form with no other delimiter. */
let at_form_delimiter = (z: Zipper.t): bool =>
  switch (Siblings.neighbor(Right, z.relatives.siblings)) {
  | None
  | Some(Grout(_) | Secondary(_) | Projector(_)) => false
  | Some(Tile(t)) =>
    switch (Tile.label(t)) {
    | [] => false
    | [token] =>
      String.equal(token, "->") || Option.is_some(Zipper.find_missing_shard(token, z))
    | [_, _, ..._] => Tile.has_end(Left, t)
    }
  };

/* What is selected is code, but a suggestion is only shown. */
let selected_code = (z: Zipper.t): Segment.t =>
  Zipper.clear_buffer(z).selection.content;

let program = (z: Zipper.t): Segment.t =>
  Relatives.zip(~sel=selected_code(z), z.relatives);

/* Put together, with the delimiters that lost their form set free (the `=`,
 * where the `let` before it became `letter`), molded and grouted around the
 * caret. New holes go to the `d` side of it. */
let around_caret =
    (~was: Segment.t, ~settled, ~d: Direction.t, z: Zipper.t, ~root): Zipper.t => {
  let z =
    switch (z.caret) {
    /* Only a delimiter there can have a form to join: any other token may have
       just broken one (`=` typed into `==`), and its form would then take a
       later token instead, which deleting the character again does not undo. */
    | Inner(_) => at_form_delimiter(z) ? Zipper.rescan(z) : z
    | Outer => Zipper.rescan(z)
    };
  Zipper.settle(~was, ~settled, ~root, ~d, z);
};

/* A deletion may have removed one side of an operator hole. Test
   whether the tokens now join across it. Never cross a typed space. */
let without_gap = (z: Zipper.t) => {
  let gap = (p: Piece.t) =>
    switch (p) {
    | Grout({shape: Concave, spaces: 0, id}) => !Zipper.has_manual(z,id)
    | _ => false
    };
  let (l,r) = z.relatives.siblings;
  switch (Siblings.neighbors((l,r))) {
  | (Some(p), _) when gap(p) => Zipper.update_siblings(_ => (List.drop_last_exn(l),r), z)
  | (_, Some(p)) when gap(p) => Zipper.update_siblings(_ => (l,List.tl_exn(r)), z)
  | _ => z
  };
};

/* Merge adjacent tokens, if possible, before settling the edit. */
let merging = (~deleted, ~was: Segment.t, ~settled, ~d, z: Zipper.t, ~root): Zipper.t => {
  let seam = deleted ? without_gap(z) : z;
  switch (Insert.will_merge(seam)) {
  | Some(_) =>
    seam
    |> Insert.merge_or_noop(~root)
    |> around_caret(~was, ~settled, ~d=Left, ~root)
  | None => around_caret(~was, ~settled, ~d, z, ~root)
  };
};

/* Settle with nothing selected, and select again what is left of what was. */
let around_selection =
    (~was: Segment.t, z: Zipper.t, ~reassociate, ~root): Zipper.t => {
  let { selection, caret, _ }: Zipper.t = z;
  /* A wrap selects the entire child. Its end survives even when its
     last delimiter changes owner (and id) or joins another piece. */
  let through_end = List.is_empty(snd(z.relatives.siblings));
  let is_hole = Piece.is_grout;
  let z: Zipper.t =
    {
      ...z,
      caret: Outer,
      selection: Selection.empty,
      relatives: Relatives.prepend(Right, selection.content, z.relatives),
    }
    |> around_caret(~was, ~settled=[], ~d=Left, ~root)
    |> reassociate;
  let ids =
    List.filter_map(selection.content, ~f=p =>
      is_hole(p) ? None : Some(Piece.id(p))
    );
  let (l, r) = z.relatives.siblings;
  let last =
    List.foldi(r, ~init=0, ~f=(i, n, p) =>
      (through_end ? !is_hole(p) : List.mem(ids, Piece.id(p), ~equal=Id.equal))
        ? i + 1 : n
    );
  let (content, r) = ListUtil.split_n(last, r);
  let (holes, r) =
    Option.exists(List.last(selection.content), ~f=is_hole)
      ? List.split_while(r, ~f=is_hole) : ([], r);
  {
    ...z,
    caret,
    selection: {
      ...selection,
      content: content @ holes,
    },
    relatives: {
      ...z.relatives,
      siblings: (l, r),
    },
  };
};

let go =
    (
      ~was: Zipper.t,
      ~settled: Segment.t=[],
      ~d: Direction.t=Right,
      ~merge_tokens=true,
      ~deleted=false,
      ~reassociate: Zipper.t => Zipper.t=Fn.id,
      z: Zipper.t,
      ~root: Sort.t,
    )
    : Zipper.t =>
  if (phys_equal(z.relatives, was.relatives)
      && List.equal(phys_equal, selected_code(z), selected_code(was))) {
    z;
  } else {
    let deleted = deleted || !List.is_empty(selected_code(was));
    let was = program(was);
    switch (selected_code(z)) {
    | [_, ..._] => around_selection(~was, z, ~reassociate, ~root)
    | [] =>
      let selection = z.selection;
      let z =
        {
          ...z,
          selection: Selection.empty,
        }
        |> (merge_tokens ? merging(~deleted) : around_caret)(~was, ~settled, ~d, ~root)
        |> reassociate;
      {
        ...z,
        selection,
      };
    };
  };

let trigger = (~ci=None, z: Zipper.t, ~root): Zipper.t =>
  if (!Selection.is_empty(z.selection)) {
    z;
  } else {
    let expanded = Triggers.insert(~ci, z);
    let after = go(~was=z, expanded, ~root);
    /* If removing the parentheses gives the root to an outer form
       (fun x ^^probe(-> 2)), leave the invocation visible. */
    switch (expanded.refractors.manuals) {
    | [(id, _), ..._] when !phys_equal(expanded.refractors, z.refractors)
        && !List.mem(Segment.ids(program(after)), id, ~equal=Id.equal) => z
    | _ => after
    };
  };

let type_text =
    (~was: option(Zipper.t)=?, ~auto_indent=true, cs, z: Zipper.t, ~root)
    : option(Zipper.t) =>
  OptUtil.fold_left_opt(
    (z, c) =>
      Insert.go(~auto_indent, c, z, ~root)
      |> Option.map(~f=z' => trigger(go(~was=z, z', ~root), ~root)),
    cs,
    Option.value_map(was, ~default=z, ~f=was => go(~was, z, ~root)),
  );
