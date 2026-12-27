open Util;

/* Whether the token to the right of the caret opens a form of several
 * delimiters, or is a delimiter that a form around the caret is missing, or has
 * later only (the first `then` of `if a then b then c`, when its `h` is typed
 * again): see Zipper.reopen_pair. Asks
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
      String.equal(token, "->")
      || Option.is_some(Zipper.find_missing_shard(token, z))
      || Option.exists(Zipper.next_delimiter(z), ~f=String.equal(token))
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
    (
      ~deleted=false,
      ~was: Segment.t,
      ~settled,
      ~d: Direction.t,
      z: Zipper.t,
      ~root,
    )
    : Zipper.t => {
  let z =
    switch (z.caret) {
    /* Only a delimiter there can have a form to join: a character may have just
       broken one on the way to another token (the `2` of `1 + 2 in`, typed right
       before the `in`), and its form would then take a later token instead. But
       what a deletion breaks stays broken: with the `in` of `1 in y in 2` joined
       to the `y`, the `let` takes the other. */
    | Inner(_) => deleted || at_form_delimiter(z) ? Zipper.rescan(z) : z
    | Outer => Zipper.rescan(z)
    };
  Zipper.settle(~was, ~settled, ~root, ~d, z);
};

/* A deletion may have removed one side of a hole. Test
   whether the tokens now join across it. Never cross a typed space. */
let without_gap = (~was, z: Zipper.t) => {
  /* Only an old gap can have lost a neighbor. Introduce, for
     example, puts the caret at a new hole inside Wrap(?). */
  let gap = p =>
    Piece.is_gap(p)
    && !Zipper.has_manual(z, Piece.id(p))
    && List.exists(Segment.holes(was), ~f=(g: Grout.t) =>
         Id.equal(g.id, Piece.id(p))
       );
  let (l, r) = z.relatives.siblings;
  switch (Siblings.neighbors((l, r))) {
  | (Some(p), _) when gap(p) =>
    Zipper.update_siblings(_ => (List.drop_last_exn(l), r), z)
  | (_, Some(p)) when gap(p) =>
    Zipper.update_siblings(_ => (l, List.tl_exn(r)), z)
  | _ => z
  };
};

/* Merge adjacent tokens, if possible, before settling the edit. */
let merging =
    (~deleted, ~was: Segment.t, ~settled, ~d, z: Zipper.t, ~root): Zipper.t => {
  let seam = deleted ? without_gap(~was, z) : z;
  switch (Insert.will_merge(seam)) {
  | Some(_) =>
    seam
    |> Insert.merge_or_noop(~root)
    |> Insert.join_decimal
    |> around_caret(~deleted, ~was, ~settled, ~d=Left, ~root)
  | None =>
    around_caret(~deleted, ~was, ~settled, ~d, Insert.join_decimal(z), ~root)
  };
};

/* Settle with nothing selected, and select again what is left of what was. */
let around_selection =
    (~was: Segment.t, z: Zipper.t, ~reassociate, ~root): Zipper.t => {
  let { selection, caret, _ }: Zipper.t = z;
  let z: Zipper.t =
    {
      ...z,
      caret: Outer,
      selection: Selection.empty,
      relatives: Relatives.prepend(Right, selection.content, z.relatives),
    }
    |> around_caret(~was, ~settled=[], ~d=Left, ~root)
    |> reassociate;
  /* A delimiter can change id or even become part of an ancestor.
     Unlike CaretPreserving.restore_selection, which can rely on stable
     ids across layout changes, walk the old and new ranges one token at a time. Only the holes
     can change in number. Relatives.pop also crosses a new boundary. */
  let rec take = (old, rs, acc) =>
    switch (Siblings.pop(Right, old), Relatives.pop(Right, rs)) {
    | (None, _)
    | (_, None) => (rs, Segment.reassemble(List.rev(acc)))
    | (Some((before, rest)), Some((after, rs'))) =>
      switch (Piece.is_grout(before), Piece.is_grout(after)) {
      | (true, false) => take(rest, rs, acc)
      | (false, true) when List.is_empty(acc) =>
        take(old, Relatives.push(Left, after, rs'), acc)
      | (false, true) => take(old, rs', [after, ...acc])
      | _ => take(rest, rs', [after, ...acc])
      }
    };
  let (relatives, content) = take(([], selection.content), z.relatives, []);
  {
    ...z,
    caret,
    selection: {
      ...selection,
      content,
    },
    relatives,
  };
};

/* A bracket and a hole can stand between two others that now belong together
   (the `(` typed into `f(g)`, until its `)` comes). Two with nothing else
   between are an empty pair, which is one token however it was typed. */
let close_empty_pairs = (z: Zipper.t): Zipper.t =>
  Zipper.MapPiece.go(
    fun
    | Tile({ children: [[Grout(hole) as p]], sort, _ } as t)
        when
          Tile.is_complete(t)
          && Piece.is_gap(p)
          && Token.is_opening_bracket(Tile.token(t, 0))
          && !Zipper.has_manual(z, hole.id) => {
        let (form, sort) =
          Form.classify_label(sort, [String.concat(Tile.label(t))]);
        let token: Piece.t =
          Tile({
            ...t,
            form,
            sort,
            shards: [0],
            children: [],
          });
        [token];
      }
    | (Tile(_) | Grout(_) | Secondary(_) | Projector(_)) as p => [p],
    z,
  );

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
      && List.equal(phys_equal, selected_code(z), selected_code(was))
      /* Losing its probe can make an operand hole redundant even
         when no piece has changed. */
      && (
        phys_equal(was.refractors.manuals, z.refractors.manuals)
        || List.is_empty(was.refractors.manuals)
        || List.for_all(Segment.holes(program(z)), ~f=(g: Grout.t) =>
             !Zipper.has_manual(was, g.id) || Zipper.has_manual(z, g.id)
           )
      )) {
    z;
  } else {
    /* Removing a probe invocation exposes its argument to a neighbor.
       Keep the two tokens distinct, whether pasted or typed. Regrouting
       supplies the missing operator when one is needed. */
    let merge_tokens =
      merge_tokens
      && (
        phys_equal(was.refractors.manuals, z.refractors.manuals)
        || List.is_empty(z.refractors.manuals)
      );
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
        |> (merge_tokens ? merging(~deleted) : around_caret(~deleted))(
             ~was,
             ~settled,
             ~d,
             ~root,
           );
      let reassociated = reassociate(z);
      let z =
        phys_equal(reassociated, z)
          ? z
          : close_empty_pairs(reassociated)
            |> Zipper.settle(~was=Zipper.zip(reassociated), ~root, ~d=Right);
      {
        ...z,
        selection,
      };
    };
  };

let trigger = (~loading=false, ~ci=None, z: Zipper.t, ~root): Zipper.t =>
  if (!Selection.is_empty(z.selection)) {
    z;
  } else {
    let expanded = Triggers.insert(~loading, ~ci, z);
    let after = go(~was=z, expanded, ~root);
    /* If removing the parentheses gives the root to an outer form
       (fun x ^^probe(-> 2)), leave the invocation visible. */
    switch (expanded.refractors.manuals) {
    | [(id, _), ..._]
        when
          !phys_equal(expanded.refractors, z.refractors)
          && !List.mem(Segment.ids(program(after)), id, ~equal=Id.equal) => z
    | _ => after
    };
  };

let type_text =
    (
      ~loading=false,
      ~was: option(Zipper.t)=?,
      ~auto_indent=true,
      cs,
      z: Zipper.t,
      ~root,
    )
    : option(Zipper.t) =>
  OptUtil.fold_left_opt(
    (z, c) =>
      Insert.go(~auto_indent, c, z, ~root)
      |> Option.map(~f=z' => trigger(~loading, go(~was=z, z', ~root), ~root)),
    cs,
    Option.value_map(was, ~default=z, ~f=was => go(~was, z, ~root)),
  );
