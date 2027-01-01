/* Completion-triggered local re-indentation (plans/local-reformat.md,
 * gated by CoreSettings.auto_reindent). When an edit completes a tile
 * (a shard gloms onto its form, via typed delimiter or put-down), the
 * children it absorbed are re-indented per the child_plan policy below. */

let incomplete_ids = (seg: Segment.t): Id.Map.t(unit) =>
  Segment.incomplete_tiles_deep(seg)
  |> List.fold_left(
       ~f=(acc, t: Tile.t) => Id.Map.set(acc, ~key=t.id, ~data=()),
       ~init=Id.Map.empty,
     );

let snapshot_seg = (~enabled: bool, seg: Segment.t): option(Id.Map.t(unit)) =>
  enabled ? Some(incomplete_ids(seg)) : None;

let snapshot = (~enabled: bool, z: Zipper.t): option(Id.Map.t(unit)) =>
  enabled ? Some(incomplete_ids(Zipper.unselect_and_zip(z))) : None;

/* Last linebreak (textual order) within a segment, deep */
let rec last_lb_in_seg = (seg: Segment.t): option(Id.t) =>
  List.fold_left(
    ~f=
      (acc, p: Piece.t) =>
        switch (p) {
        | Secondary(w) when Secondary.is_linebreak(w) => Some(w.id)
        | Tile(t) =>
          switch (
            List.fold_left(
              ~f=
                (a, ch) =>
                  switch (last_lb_in_seg(ch)) {
                  | Some(id) => Some(id)
                  | None => a
                  },
              ~init=None,
              t.children,
            )
          ) {
          | Some(id) => Some(id)
          | None => acc
          }
        | Secondary(_)
        | Grout(_)
        | Projector(_) => acc
        },
    ~init=None,
    seg,
  );

/* Linebreak governing the caret's line: nearest textually-preceding
   linebreak (current level, then ancestor left segments outward);
   None = the buffer's first line. */
let governing_lb = (z: Zipper.t): option(Id.t) =>
  switch (last_lb_in_seg(fst(z.relatives.siblings))) {
  | Some(id) => Some(id)
  | None =>
    List.find_map(
      z.relatives.ancestors, ~f=((anc, sibs): Ancestors.generation) =>
      switch (List.find_map(List.rev(fst(anc.children)), ~f=last_lb_in_seg)) {
      | Some(_) as lb => lb
      | None => last_lb_in_seg(fst(sibs))
      }
    )
  };

/* In a child, a final linebreak followed only by spaces puts the
   enclosing delimiter on its own row. It belongs to the enclosing form. */
type row = {
  id: Id.t,
  col: int,
  closing: bool,
};

/* Only the tiles whose rows we collect can make this region unsettled. */
let collect_lb_indents = (~skip, ~child, seg: Segment.t) => {
  let rec go = (~child, (rows, settled), seg: Segment.t) =>
    switch (seg) {
    | [] => (rows, settled)
    | [Piece.Secondary(w), ...rest] when Secondary.is_linebreak(w) =>
      let (spaces, rest) = Segment.split_space_run(rest);
      let row = {
        id: w.id,
        col: List.length(spaces),
        closing: child && List.is_empty(rest),
      };
      go(~child, ([row, ...rows], settled), rest);
    | [p, ...rest] =>
      let acc = (rows, settled && Piece.is_complete(p));
      let acc =
        switch (p) {
        | Tile(t) =>
          Id.Map.mem(skip, t.id)
            ? acc : List.fold_left(~f=go(~child=true), ~init=acc, t.children)
        | Secondary(_)
        | Grout(_)
        | Projector(_) => acc
        };
      go(~child, acc, rest);
    };
  let (rows, settled) = go(~child, ([], true), seg);
  (List.rev(rows), settled);
};

/* The run of [spaces] cut or extended to [n], reusing its pieces */
let resize_run = (n: int, spaces: Segment.t): Segment.t => {
  let len = List.length(spaces);
  n <= len
    ? List.take(spaces, n)
    : spaces
      @ List.init(n - len, ~f=_ =>
          Piece.Secondary(Secondary.mk_space(Id.mk()))
        );
};

/* An inner caret in a comment whose rows moved stays on its character */
let keep_inner_caret = (~before: Zipper.t, z: Zipper.t): Zipper.t => {
  let realign = (before_token, after_token, idx) =>
    switch (before_token, after_token) {
    | (Some(b), Some(a)) when !String.equal(a, b) && Token.is_comment(a) =>
      Token.realign_offset(~before=b, ~after=a, idx + 1) - 1
    | _ => idx
    };
  let anchor_token = (z: Zipper.t) =>
    Option.bind(Selection.anchor_piece(z.selection), ~f=Piece.token_of);
  {
    ...z,
    caret:
      switch (z.caret) {
      | Inner(idx) =>
        Inner(
          realign(Zipper.caret_token(before), Zipper.caret_token(z), idx),
        )
      | Outer => Outer
      },
    selection: {
      ...z.selection,
      anchor_caret:
        switch (z.selection.anchor_caret) {
        | Inner(idx) =>
          Inner(realign(anchor_token(before), anchor_token(z), idx))
        | Outer => Outer
        },
    },
  };
};

/* Re-indenting moves rows: carry each multiline comment's continuation
   rows along with the row its `#` is on (Indentation.follow_comments) */
let follow_comments_seg =
    (~shift=?, ~before_seg: Segment.t, z: Zipper.t): Zipper.t => {
  let cols = Indentation.comment_columns(before_seg);
  let texts =
    Id.Map.is_empty(cols)
      ? Id.Map.empty
      : Indentation.realigned_comments(
          ~shift?,
          ~before=cols,
          Zipper.unselect_and_zip(z),
        );
  Id.Map.is_empty(texts)
    ? z
    : ZipperBase.MapSegment.go(Indentation.set_comment_texts(texts), z)
      |> keep_inner_caret(~before=z);
};

let follow_comments = (~before, z) =>
  follow_comments_seg(~before_seg=before, z);

/* Undo a clamped shift only if the same comment is moving back and
   its contents have not been edited in the meantime. Keep clamped
   entries for comments that did not move on this edit, so an unrelated
   delimiter edit elsewhere does not drop them. */
let follow_auto_comments = (~before_seg, z: Zipper.t) => {
  /* A paste can clamp many comments at once. Index the saved rows once
     for the whole edit, and only if a comment actually moves. */
  let clamped =
    lazy(
      Hashtbl.create_with_key_exn(
        (module Id.Key),
        ~get_key=((id, _, _)) => id,
        z.clamped_comments,
      )
    );
  let shift = (id, delta, text) => {
    let move = Token.shift_continuation_rows;
    let saved = Lazy.force(clamped);
    let prev = Hashtbl.find_and_remove(saved, id);
    if (delta < 0) {
      let shifted = move(delta, text);
      if (!String.equal(move(- delta, shifted), text)) {
        Hashtbl.set(saved, ~key=id, ~data=(id, delta, text));
      };
      shifted;
    } else {
      switch (prev) {
      | Some((_, d, original))
          when d == - delta && String.equal(move(d, original), text) => original
      | Some(_)
      | None => move(delta, text)
      };
    };
  };
  let z = follow_comments_seg(~shift, ~before_seg, z);
  switch (Lazy.peek(clamped)) {
  | None => z
  | Some(saved) => {
      ...z,
      clamped_comments: Hashtbl.data(saved),
    }
  };
};

let rec find_tiles = (ids: Id.Map.t(unit), seg: Segment.t): list(Tile.t) =>
  List.concat_map(
    ~f=
      (p: Piece.t) =>
        switch (p) {
        | Tile(t) =>
          (Id.Map.mem(ids, t.id) ? [t] : [])
          @ List.concat_map(~f=find_tiles(ids), t.children)
        | _ => []
        },
    seg,
  );

/* === Region re-indent (paste-like insertions) ===
   Trigger: linebreaks present after the action but absent before —
   the inserted material's own lines (copied pieces re-mint ids on
   paste; text paste mints fresh ids). Same policy as the completion
   trigger: settled -> exact canonical per new line; unsettled ->
   shift content together from the first new content line, and
   take closing rows from the indentation map.
   Caveat: a caret sitting inside a new line's indentation run splits
   it across zipper sub-segments; the remainder is left alone. */

let all_piece_ids = (seg: Segment.t): Id.Map.t(unit) =>
  Segment.ids(seg)
  |> List.fold_left(
       ~f=(acc, id) => Id.Map.set(acc, ~key=id, ~data=()),
       ~init=Id.Map.empty,
     );

let snapshot_pieces = (~enabled: bool, z: Zipper.t): option(Id.Map.t(unit)) =>
  enabled ? Some(all_piece_ids(Zipper.unselect_and_zip(z))) : None;

/* map_indents already descends into children. Apply it once per outer
   segment, including the children held apart by the caret. */
let set_lb_indents = (targets: Id.Map.t(int), z: Zipper.t): Zipper.t => {
  let resize = (w: Secondary.t, spaces) =>
    switch (Id.Map.find(targets, w.id)) {
    | None => spaces
    | Some(n) => resize_run(n, spaces)
    };
  ZipperBase.map_segments(Segment.map_indents(~f=resize), z);
};

/* Pasted text holds its comments' continuation rows in the clipboard's
   frame, where the first pasted row starts at column 0: a new comment
   landing on that row moves by the column the paste started at */
let follow_pasted_comments = (~before: Zipper.t, z: Zipper.t): Zipper.t => {
  let original = Zipper.unselect_and_zip(before);
  let (prefix, _) =
    Segment.split_tokens(
      Relatives.tokens_before(before.relatives),
      original,
    );
  let existing = all_piece_ids(original);
  let seg = Zipper.unselect_and_zip(z);
  let cols =
    Indentation.comment_columns(
      ~paste=(prefix, p => !Id.Map.mem(existing, Piece.id(p))),
      seg,
    )
    |> Id.Map.filter_keys(~f=id => !Id.Map.mem(existing, id));
  let texts = Indentation.realigned_comments(~before=cols, seg);
  Id.Map.is_empty(texts)
    ? z
    : ZipperBase.MapSegment.go(Indentation.set_comment_texts(texts), z)
      |> keep_inner_caret(~before=z);
};

/* Settled lines take their canonical indentation. For incomplete syntax
   shift the content rows equally, anchored at the first, unless a row would
   have to clamp to zero. Record absolute columns against the original
   text so overlapping regions cannot add their shifts together. */
let target_columns = (~levels, ~settled, targets, rows) =>
  switch (rows) {
  | [] => targets
  | [_, ..._] =>
    let canonical = row =>
      Id.Map.find(Lazy.force(levels), row.id)
      |> Option.value(~default=row.col);
    let content = row => !row.closing;
    let shift =
      settled
        ? None
        : (
          switch (List.find(rows, ~f=content)) {
          | None => None
          | Some(first) =>
            let delta = canonical(first) - first.col;
            let clamps = row => content(row) && row.col + delta < 0;
            Some(List.exists(rows, ~f=clamps) ? 0 : delta);
          }
        );
    List.fold_left(
      rows,
      ~init=targets,
      ~f=(acc, row) => {
        let target =
          switch (shift) {
          | Some(delta) when content(row) => row.col + delta
          | Some(_)
          | None => canonical(row)
          };
        target == row.col
          ? Id.Map.remove(acc, row.id)
          : Id.Map.set(acc, ~key=row.id, ~data=target);
      },
    );
  };

let region_targets = (~skip, ~levels, ~before_pieces, full, targets) =>
  switch (before_pieces) {
  | None => targets
  | Some(before) =>
    let (rows, settled) = collect_lb_indents(~skip, ~child=false, full);
    rows
    |> List.filter(~f=row => !Id.Map.mem(before, row.id))
    |> target_columns(~levels, ~settled, targets);
  };

let apply_targets = (~full, targets, z) =>
  Id.Map.is_empty(targets)
    ? z
    : set_lb_indents(targets, z) |> follow_auto_comments(~before_seg=full);

/* Leading delimiters, completed tiles and the pasted region all use
   the same layout. A delimiter supplies the final target on its own line. */
let go_with_seg = (~before, ~before_pieces, ~full, ~levels, ~leading, z) => {
  let completed =
    switch (before) {
    | None => Id.Map.empty
    | Some(before) =>
      let after = incomplete_ids(full);
      Id.Map.filteri(before, ~f=(~key as id, ~data as _) =>
        !Id.Map.mem(after, id)
      );
    };
  /* Each newly completed tile owns its own rows outside any nested
     newly completed tile; pasted rows outside all of them take their
     own target in the same pass. */
  let targets =
    Id.Map.is_empty(completed)
      ? Id.Map.empty
      : find_tiles(completed, full)
        |> List.fold_left(~init=Id.Map.empty, ~f=(acc, t: Tile.t) =>
             List.fold_left(
               t.children,
               ~init=acc,
               ~f=(acc, child) => {
                 let (rows, settled) =
                   collect_lb_indents(~skip=completed, ~child=true, child);
                 target_columns(~levels, ~settled, acc, rows);
               },
             )
           );
  let targets =
    region_targets(~skip=completed, ~levels, ~before_pieces, full, targets);
  let targets =
    Id.Map.fold(leading, ~init=targets, ~f=(~key, ~data, acc) =>
      Id.Map.set(acc, ~key, ~data)
    );
  apply_targets(~full, targets, z);
};

let go = (~root=Sort.Exp, ~before, ~before_pieces=None, z) =>
  switch (before, before_pieces) {
  | (None, None) => z
  | (Some(_), _)
  | (None, Some(_)) =>
    let full = Zipper.unselect_and_zip(z);
    let levels = lazy(Indentation.level_map(~root, full));
    go_with_seg(
      ~before,
      ~before_pieces,
      ~full,
      ~levels,
      ~leading=Id.Map.empty,
      z,
    );
  };
