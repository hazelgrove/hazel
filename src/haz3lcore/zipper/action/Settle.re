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
      String.equal(token, "->")
      || Option.is_some(Zipper.find_missing_shard(token, z))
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

/* A deletion may have removed one side of a hole. Test
   whether the tokens now join across it. Never cross a typed space. */
let without_gap = (~was, z: Zipper.t) => {
  let gap = (p: Piece.t) =>
    switch (p) {
    /* Only an old gap can have lost a neighbor. Introduce, for
       example, puts the caret at a new hole inside Wrap(?). */
    | Grout({ spaces: 0, id, _ }) =>
      !Zipper.has_manual(z, id)
      && List.exists(Segment.holes(was), ~f=(g: Grout.t) =>
           Id.equal(g.id, id)
         )
    | _ => false
    };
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
    |> around_caret(~was, ~settled, ~d=Left, ~root)
  | None => around_caret(~was, ~settled, ~d, z, ~root)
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
     Walk the old and new ranges one token at a time. Only the holes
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

/* The next key can be a tighter operator. If the old argument
   survives intact beside the caret, keep the probe on those pieces. */
let keep_argument = (was, z: Zipper.t, (id, _)) => {
  open OptUtil.Syntax;
  let keep = () => {
    let* () = Zipper.has_manual(z, id) ? Some() : None;
    let* (scope, i, _) = Segment.find_ctx(was, id);
    /* A selection can leave a fragment without an operand. Only
       protect an argument that already had a complete range. */
    let* term =
      try(Skel.at(i, Segment.skel(scope))) {
      | Skel.Nonconvex_segment
      | Failure(_) => None
      };
    let (a, b) = Skel.range(term);
    let* () = a == b ? None : Some();
    let old = ListUtil.sublist((a, b + 1), scope);
    let (l, r) = z.relatives.siblings;
    let (left, from) =
      List.split_while(l @ r, ~f=p =>
        !Id.equal(Piece.id(p), Piece.id(List.hd_exn(old)))
      );
    let (arg, right) = List.split_n(from, List.length(old));
    /* A new word on the right may just be the start of a
       delimiter (the i in in). It is not an operator. */
    let* () =
      switch (Segment.shape_affix(Right, right, Nib.Shape.concave())) {
      | Convex => None
      | Concave(_) => Some()
      };
    let n = List.length(l) - List.length(left);
    let* () = n > 0 && n < List.length(old) ? None : Some();
    let* () =
      List.equal(Piece.equal, old, arg)
      && snd(Segment.refractor_target(~left, ~right, arg))
        ? Some() : None;
    let p = Segment.parenthesize(arg);
    let offset =
      n > 0 ? List.length(l) - List.length(arg) + 1 : List.length(l);
    Some(
      Zipper.update_siblings(
        _ => List.split_n(left @ [p, ...right], offset),
        z,
      )
      |> ProjectorPerform.migrate_refractor(id, Piece.id(p)),
    );
  };
  Option.value(keep(), ~default=z);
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
    let existing = was.refractors.manuals;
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
        |> (z => List.fold(existing, ~init=z, ~f=keep_argument(was)))
        |> (merge_tokens ? merging(~deleted) : around_caret)(
             ~was,
             ~settled,
             ~d,
             ~root,
           )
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
    | [(id, _), ..._]
        when
          !phys_equal(expanded.refractors, z.refractors)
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
