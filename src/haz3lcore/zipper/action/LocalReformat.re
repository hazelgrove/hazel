/* Completion-triggered local re-indentation (plans/local-reformat.md,
 * gated by CoreSettings.auto_reindent). When an edit completes a tile
 * (a shard gloms onto its form, via typed delimiter or put-down), the
 * children it absorbed are re-indented as for pasted lines. */

let incomplete_ids = (seg: Segment.t): Id.Map.t(unit) =>
  Segment.incomplete_tiles_deep(seg)
  |> List.fold_left(
       ~f=(acc, t: Tile.t) => Id.Map.set(acc, ~key=t.id, ~data=()),
       ~init=Id.Map.empty,
     );

let snapshot = (~enabled: bool, z: Zipper.t): option(Id.Map.t(unit)) =>
  enabled ? Some(incomplete_ids(Zipper.unselect_and_zip(z))) : None;

/* In a child, a final linebreak followed only by spaces puts the
   enclosing delimiter on its own row. It belongs to the enclosing form. */
type row = {
  id: Id.t,
  col: int,
  closing: bool,
};

let collect_lb_indents =
    (~skip=Id.Map.empty, ~child, seg: Segment.t): list(row) => {
  let rec go = (~child, acc, seg: Segment.t) =>
    switch (seg) {
    | [] => acc
    | [Piece.Secondary(w), ...rest] when Secondary.is_linebreak(w) =>
      let (spaces, rest) = Segment.split_space_run(rest);
      let row = {
        id: w.id,
        col: List.length(spaces),
        closing: child && List.is_empty(rest),
      };
      go(~child, [row, ...acc], rest);
    | [Tile(t), ...rest] =>
      let acc =
        Id.Map.mem(skip, t.id)
          ? acc : List.fold_left(~f=go(~child=true), ~init=acc, t.children);
      go(~child, acc, rest);
    | [Secondary(_) | Grout(_) | Projector(_), ...rest] =>
      go(~child, acc, rest)
    };
  List.rev(go(~child, [], seg));
};

/* Settled outside tiles that own their own indentation targets. */
let rec own_complete = (~skip: Id.Map.t(unit), seg: Segment.t): bool =>
  List.for_all(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      Tile.is_complete(t)
      && (
        Id.Map.mem(skip, t.id)
        || List.for_all(t.children, ~f=own_complete(~skip))
      )
    | Secondary(_)
    | Grout(_)
    | Projector(_) => true
    }
  );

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
let follow_comments = (~before: Zipper.t, z: Zipper.t): Zipper.t => {
  let cols = Indentation.comment_columns(Zipper.unselect_and_zip(before));
  let texts =
    Id.Map.is_empty(cols)
      ? Id.Map.empty
      : Indentation.realigned_comments(
          ~before=cols,
          Zipper.unselect_and_zip(z),
        );
  Id.Map.is_empty(texts)
    ? z
    : ZipperBase.MapSegment.go(Indentation.set_comment_texts(texts), z)
      |> keep_inner_caret(~before=z);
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

let set_lb_indents = (targets: Id.Map.t(int), seg: Segment.t): Segment.t =>
  Segment.map_indents(seg, ~f=(w, spaces) =>
    switch (Id.Map.find(targets, w.id)) {
    | None => spaces
    | Some(n) => resize_run(n, spaces)
    }
  );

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
  let column = Indentation.end_column(prefix);
  let existing = all_piece_ids(original);
  let seg = Zipper.unselect_and_zip(z);
  let cols =
    Indentation.comment_columns(
      ~paste=(column, p => !Id.Map.mem(existing, Piece.id(p))),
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

let apply_targets = (z, targets) =>
  Id.Map.is_empty(targets)
    ? z
    : ZipperBase.map_segments(set_lb_indents(targets), z)
      |> follow_comments(~before=z);

let region_targets =
    (~skip=Id.Map.empty, ~levels, ~before_pieces, full, targets) =>
  switch (before_pieces) {
  | None => targets
  | Some(before) =>
    collect_lb_indents(~skip, ~child=false, full)
    |> List.filter(~f=row => !Id.Map.mem(before, row.id))
    |> target_columns(~levels, ~settled=own_complete(~skip, full), targets)
  };

let go_region =
    (~before_pieces: option(Id.Map.t(unit)), z: Zipper.t): Zipper.t =>
  switch (before_pieces) {
  | None => z
  | Some(_) =>
    let full = Zipper.unselect_and_zip(z);
    region_targets(
      ~levels=lazy(Indentation.level_map(full)),
      ~before_pieces,
      full,
      Id.Map.empty,
    )
    |> apply_targets(z);
  };

let go =
    (
      ~before: option(Id.Map.t(unit)),
      ~before_pieces: option(Id.Map.t(unit))=None,
      z: Zipper.t,
    )
    : Zipper.t =>
  switch (before, before_pieces) {
  | (None, None) => z
  | (Some(_), _)
  | (None, Some(_)) =>
    let full = Zipper.unselect_and_zip(z);
    let completed =
      switch (before) {
      | None => Id.Map.empty
      | Some(before) =>
        let after = incomplete_ids(full);
        Id.Map.filteri(before, ~f=(~key as id, ~data as _) =>
          !Id.Map.mem(after, id)
        );
      };
    let levels = lazy(Indentation.level_map(full));
    /* Each newly completed tile owns its own rows outside any nested
       newly completed tile; pasted rows outside all of them take their
       own target in the same pass. */
    let targets =
      Id.Map.is_empty(completed)
        ? Id.Map.empty
        : find_tiles(completed, full)
          |> List.fold_left(~init=Id.Map.empty, ~f=(acc, t: Tile.t) =>
               List.fold_left(t.children, ~init=acc, ~f=(acc, child) =>
                 target_columns(
                   ~levels,
                   ~settled=own_complete(~skip=completed, child),
                   acc,
                   collect_lb_indents(~skip=completed, ~child=true, child),
                 )
               )
             );
    region_targets(~skip=completed, ~levels, ~before_pieces, full, targets)
    |> apply_targets(z);
  };
