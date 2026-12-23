open Util;

/* The one place where code is settled after an edit. An edit only puts pieces in
 * or takes them out, and may leave what is around them as it was: forms whose
 * delimiters are there but apart, tokens with the molds of another place, holes
 * that nothing needs. Perform.go settles what an action left, whatever it did,
 * and what types several keys settles each of them (type_text), as the next
 * reads the code before it. */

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
    | [token] => Option.is_some(Zipper.find_missing_shard(token, z))
    | [_, _, ..._] => Tile.has_end(Left, t)
    }
  };

/* What is selected is code, but a suggestion is only shown. */
let selected_code = (z: Zipper.t): Segment.t =>
  switch (z.selection.mode) {
  | Normal => z.selection.content
  | Buffer(Parsed | Unparsed) => []
  };

let program = (z: Zipper.t): Segment.t =>
  Relatives.zip(~sel=selected_code(z), z.relatives);

/* A hole between the caret and the token that it is inside goes before it. */
let keep_inside = (z: Zipper.t): Zipper.t =>
  switch (z.caret, z.relatives.siblings) {
  | (Inner(_), (l, [Grout(_) as hole, ...r])) =>
    Zipper.update_siblings(_ => (l @ [hole], r), z)
  | (Inner(_) | Outer, _) => z
  };

/* Put together, molded and grouted around the caret. New holes go to the `d`
 * side of it. */
let around_caret =
    (~was: Segment.t, ~d: Direction.t, z: Zipper.t, ~root): Zipper.t => {
  let z =
    switch (z.caret) {
    /* Only a delimiter there can have a form to join: any other token may have
       just broken one (`=` typed into `==`), and its form would then take a
       later token instead, which deleting the character again does not undo. */
    | Inner(_) => at_form_delimiter(z) ? Zipper.rescan(z) : z
    | Outer => Zipper.rescan(z)
    };
  {
    ...z,
    relatives: Relatives.settle(~was, ~root, z.relatives),
  }
  |> Zipper.regrout(Direction.toggle(d))
  |> keep_inside;
};

/* As around_caret, where the tokens on both sides of the caret may be one now,
 * also once a hole between them is gone. */
let merging = (~was: Segment.t, ~d, z: Zipper.t, ~root): Zipper.t => {
  let merge = (~was, z: Zipper.t): option(Zipper.t) =>
    Insert.will_merge(z)
    |> Option.map(~f=_ =>
         z
         |> Insert.merge_or_noop(~root)
         |> around_caret(~was, ~d=Left, ~root)
       );
  switch (merge(~was, z)) {
  | Some(z) => z
  | None =>
    let z = around_caret(~was, ~d, z, ~root);
    merge(~was=program(z), z) |> Option.value(~default=z);
  };
};

/* Settle with nothing selected, and select again what is left of what was. */
let around_selection =
    (~was: Segment.t, z: Zipper.t, ~reassociate, ~root): Zipper.t => {
  let { selection, caret, _ }: Zipper.t = z;
  let is_hole = (p: Piece.t) => Piece.is_grout(p);
  let z: Zipper.t =
    {
      ...z,
      caret: Outer,
      selection: Selection.empty,
      relatives: Relatives.prepend(Right, selection.content, z.relatives),
    }
    |> around_caret(~was, ~d=Left, ~root)
    |> reassociate;
  let ids =
    List.filter_map(selection.content, ~f=p =>
      is_hole(p) ? None : Some(Piece.id(p))
    );
  let (l, r) = z.relatives.siblings;
  let last =
    List.foldi(r, ~init=0, ~f=(i, n, p) =>
      List.mem(ids, Piece.id(p), ~equal=Id.equal) ? i + 1 : n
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

/* `z`, that an edit made of the settled `was`, settled. New holes go to the `d`
 * side of the caret. Free if no code changed. `reassociate` is what else the
 * edit wants once it is settled (Reassociate). */
let go =
    (
      ~was: Zipper.t,
      ~d: Direction.t=Right,
      ~reassociate: Zipper.t => Zipper.t=Fn.id,
      z: Zipper.t,
      ~root: Sort.t,
    )
    : Zipper.t =>
  if (phys_equal(z.relatives, was.relatives)
      && List.equal(phys_equal, selected_code(z), selected_code(was))) {
    z;
  } else {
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
        |> merging(~was, ~d, ~root)
        |> reassociate;
      {
        ...z,
        selection,
      };
    };
  };

/* What a key that was typed and settled sets off: a projector or a probe that is
 * now written out. That reads the terms in the code it takes, so it comes when
 * they are settled, and is settled itself. */
let trigger = (~ci=None, z: Zipper.t, ~root): Zipper.t =>
  go(~was=z, Triggers.insert(~ci, z), ~root);

/* Type the characters `cs` one by one, as the user would. `was` is the settled
 * code before, if some of it is gone since. */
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
