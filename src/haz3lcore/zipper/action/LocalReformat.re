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

/* Each linebreak (deep, in textual order) with the count of spaces after it */
let collect_lb_indents = (seg: Segment.t): list((Id.t, int)) => {
  let rec go = (acc, seg: Segment.t) =>
    switch (seg) {
    | [] => acc
    | [Piece.Secondary(w), ...rest] when Secondary.is_linebreak(w) =>
      let (spaces, rest) = Segment.split_space_run(rest);
      go([(w.id, List.length(spaces)), ...acc], rest);
    | [Tile(t), ...rest] =>
      go(List.fold_left(~f=go, ~init=acc, t.children), rest)
    | [_, ...rest] => go(acc, rest)
    };
  List.rev(go([], seg));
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
   uniform clamp-guarded shift anchored at the first new line.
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
let follow_pasted_comments =
    (~before_pieces: option(Id.Map.t(unit)), z: Zipper.t): Zipper.t =>
  switch (before_pieces) {
  | None => z
  | Some(before) =>
    let seg = Zipper.unselect_and_zip(z);
    let cols =
      Indentation.comment_columns(
        ~restart=p => !Id.Map.mem(before, Piece.id(p)),
        seg,
      )
      |> Id.Map.filter_keys(~f=id => !Id.Map.mem(before, id));
    let texts = Indentation.realigned_comments(~before=cols, seg);
    Id.Map.is_empty(texts)
      ? z
      : ZipperBase.MapSegment.go(Indentation.set_comment_texts(texts), z)
        |> keep_inner_caret(~before=z);
  };

/* Settled lines take their canonical indentation. For incomplete syntax
   shift all rows equally, anchored at the first, unless a row would
   have to clamp to zero. Targets are absolute columns. */
let target_columns = (~levels, ~region, targets, rows) =>
  switch (rows) {
  | [] => targets
  | [(first, col), ..._] =>
    let settled = Segment.deep_tile_complete(region);
    let canonical = (id, fallback) =>
      Id.Map.find(Lazy.force(levels), id) |> Option.value(~default=fallback);
    let shift = canonical(first, col) - col;
    if (!settled && List.exists(rows, ~f=((_, n)) => n + shift < 0)) {
      targets;
    } else {
      List.fold_left(
        rows,
        ~init=targets,
        ~f=(acc, (id, n)) => {
          let target = settled ? canonical(id, n) : n + shift;
          target == n ? acc : Id.Map.set(acc, ~key=id, ~data=target);
        },
      );
    };
  };

let apply_targets = (z, targets) =>
  Id.Map.is_empty(targets)
    ? z
    : ZipperBase.map_segments(set_lb_indents(targets), z)
      |> follow_comments(~before=z);

let go_region =
    (~before_pieces: option(Id.Map.t(unit)), z: Zipper.t): Zipper.t =>
  switch (before_pieces) {
  | None => z
  | Some(before) =>
    let full = Zipper.unselect_and_zip(z);
    collect_lb_indents(full)
    |> List.filter(~f=((id, _)) => !Id.Map.mem(before, id))
    |> target_columns(
         ~levels=lazy(Indentation.level_map(full)),
         ~region=full,
         Id.Map.empty,
       )
    |> apply_targets(z);
  };

let go = (~before: option(Id.Map.t(unit)), z: Zipper.t): Zipper.t =>
  switch (before) {
  | None => z
  | Some(before) =>
    let full = Zipper.unselect_and_zip(z);
    let after = incomplete_ids(full);
    let completed =
      Id.Map.filteri(before, ~f=(~key as id, ~data as _) =>
        !Id.Map.mem(after, id)
      );
    if (Id.Map.is_empty(completed)) {
      z;
    } else {
      let levels = lazy(Indentation.level_map(full));
      /* A nested completion owns both its rows and any unfinished
         syntax in them. That syntax cannot prevent the outer closing
         line from taking its own canonical indentation. */
      let owned =
        Id.Map.length(completed) == 1
          ? Fn.id
          : Segment.map_deep(
              List.filter(~f=p => !Id.Map.mem(completed, Piece.id(p))),
            );
      find_tiles(completed, full)
      |> List.fold_left(~init=Id.Map.empty, ~f=(acc, t: Tile.t) =>
           List.fold_left(
             t.children,
             ~init=acc,
             ~f=(acc, child) => {
               let child = owned(child);
               target_columns(
                 ~levels,
                 ~region=child,
                 acc,
                 collect_lb_indents(child),
               );
             },
           )
         )
      |> apply_targets(z);
    };
  };
