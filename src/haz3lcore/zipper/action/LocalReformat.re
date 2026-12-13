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

let snapshot = (~enabled: bool, z: Zipper.t): option(Id.Map.t(unit)) =>
  enabled ? Some(incomplete_ids(Zipper.unselect_and_zip(z))) : None;

/* First linebreak (textual order, descending into children) and the
 * count of space pieces following it at its own level */
let rec first_linebreak = (seg: Segment.t): option((Id.t, int)) =>
  switch (seg) {
  | [] => None
  | [Secondary(w), ...rest] when Secondary.is_linebreak(w) =>
    let (spaces, _) = Segment.split_space_run(rest);
    Some((w.id, List.length(spaces)));
  | [Tile(t), ...rest] =>
    switch (List.find_map(~f=first_linebreak, t.children)) {
    | Some(r) => Some(r)
    | None => first_linebreak(rest)
    }
  | [_, ...rest] => first_linebreak(rest)
  };

/* Minimum current indent over all linebreaks in the segment (deep) */
let rec min_indent = (seg: Segment.t): option(int) => {
  let min_opt = (a, b) =>
    switch (a, b) {
    | (Some(a), Some(b)) => Some(min(a, b))
    | (Some(a), None)
    | (None, Some(a)) => Some(a)
    | (None, None) => None
    };
  switch (seg) {
  | [] => None
  | [Secondary(w), ...rest] when Secondary.is_linebreak(w) =>
    let (spaces, _) = Segment.split_space_run(rest);
    min_opt(Some(List.length(spaces)), min_indent(rest));
  | [Tile(t), ...rest] =>
    List.fold_left(
      ~f=(acc, ch) => min_opt(acc, min_indent(ch)),
      ~init=min_indent(rest),
      t.children,
    )
  | [_, ...rest] => min_indent(rest)
  };
};

/* Uniformly shift the indentation of every line in the segment,
 * reusing existing space pieces where possible */
let shift = (delta: int, seg: Segment.t): Segment.t => {
  let rec level = (seg: Segment.t): Segment.t =>
    switch (seg) {
    | [] => []
    | [Piece.Secondary(w), ...rest] when Secondary.is_linebreak(w) =>
      let (spaces, rest) = Segment.split_space_run(rest);
      let n = max(0, List.length(spaces) + delta);
      let spaces =
        n <= List.length(spaces)
          ? spaces |> List.filteri(~f=(i, _) => i < n)
          : spaces
            @ List.init(n - List.length(spaces), ~f=_ =>
                Piece.Secondary(Secondary.mk_space(Id.mk()))
              );
      [Piece.Secondary(w)] @ spaces @ level(rest);
    | [p, ...rest] => [p, ...level(rest)]
    };
  Segment.map_deep(level, seg);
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

/* Per newly-completed tile, a plan per child:
   - Fix: child contains no incomplete tiles (deeply settled), so its
     canonical indentation is unambiguous — recompute every line. This
     also repairs enter-indent's type-time ambiguity (continuation
     lines are indented at base while their successor is unknown).
   - Shift(d): child contains incomplete tiles, so its whitespace is
     load-bearing for completion — only translate uniformly, preserving
     the relative comparisons completion reads. Skipped when the shift
     would clamp a line at column 0 (uniformity would break). */
type child_plan =
  | Fix
  | Shift(int)
  | Leave;

let plan_tile = (full: Segment.t, t: Tile.t): list(child_plan) =>
  t.children
  |> List.map(~f=child =>
       switch (first_linebreak(child)) {
       | None => Leave
       | Some((lb_id, current)) =>
         if (Id.Map.is_empty(incomplete_ids(child))) {
           Fix;
         } else {
           let canonical = Indentation.level_of(~target_id=lb_id, full);
           let delta = canonical - current;
           if (delta == 0) {
             Leave;
           } else {
             switch (min_indent(child)) {
             | Some(m) when m + delta < 0 => Leave /* would clamp */
             | _ => Shift(delta)
             };
           };
         }
       }
     );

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

let apply_plans =
    (
      ~indent_map: Lazy.t(Id.Map.t(int)),
      plans: Id.Map.t(list(child_plan)),
      seg: Segment.t,
    ) =>
  seg
  |> List.map(~f=(p: Piece.t) =>
       switch (p) {
       | Tile(t) =>
         switch (Id.Map.find(plans, t.id)) {
         | Some(child_plans) =>
           Piece.Tile({
             ...t,
             children:
               List.mapi(
                 ~f=
                   (i, ch) =>
                     switch (List.nth(child_plans, i)) {
                     | Some(Fix) =>
                       Indentation.fix_indentation_in_segment(
                         Lazy.force(indent_map),
                         ch,
                       )
                     | Some(Shift(d)) => shift(d, ch)
                     | _ => ch
                     },
                 t.children,
               ),
           })
         | None => p
         }
       | p => p
       }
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

let rec collect_lb_indents = (seg: Segment.t): list((Id.t, int)) =>
  switch (seg) {
  | [] => []
  | [Piece.Secondary(w), ...rest] when Secondary.is_linebreak(w) =>
    let (spaces, rest) = Segment.split_space_run(rest);
    [(w.id, List.length(spaces)), ...collect_lb_indents(rest)];
  | [Tile(t), ...rest] =>
    List.concat_map(~f=collect_lb_indents, t.children)
    @ collect_lb_indents(rest)
  | [_, ...rest] => collect_lb_indents(rest)
  };

let set_lb_indents = (targets: Id.Map.t(int), seg: Segment.t): Segment.t => {
  let rec level = (seg: Segment.t): Segment.t =>
    switch (seg) {
    | [] => []
    | [Piece.Secondary(w) as p, ...rest] when Secondary.is_linebreak(w) =>
      let (spaces, rest) = Segment.split_space_run(rest);
      let spaces =
        switch (Id.Map.find(targets, w.id)) {
        | None => spaces
        | Some(n) =>
          List.length(spaces) >= n
            ? spaces |> List.filteri(~f=(i, _) => i < n)
            : spaces
              @ List.init(n - List.length(spaces), ~f=_ =>
                  Piece.Secondary(Secondary.mk_space(Id.mk()))
                )
        };
      [p] @ spaces @ level(rest);
    | [p, ...rest] => [p, ...level(rest)]
    };
  Segment.map_deep(level, seg);
};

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

let go_region =
    (~before_pieces: option(Id.Map.t(unit)), z: Zipper.t): Zipper.t =>
  switch (before_pieces) {
  | None => z
  | Some(before) =>
    let full = Zipper.unselect_and_zip(z);
    let new_lbs =
      collect_lb_indents(full)
      |> List.filter(~f=((id, _)) => !Id.Map.mem(before, id));
    switch (new_lbs) {
    | [] => z
    | [(first_id, first_cur), ..._] =>
      let indent_map = Indentation.level_map(full);
      let settled = Id.Map.is_empty(incomplete_ids(full));
      let targets =
        settled
          ? new_lbs
            |> List.filter_map(~f=((id, _)) =>
                 Id.Map.find(indent_map, id) |> Option.map(~f=l => (id, l))
               )
          : {
            let canonical =
              Id.Map.find(indent_map, first_id)
              |> Option.value(~default=first_cur);
            let delta = canonical - first_cur;
            delta == 0
            || List.exists(~f=((_, cur)) => cur + delta < 0, new_lbs)
              ? []
              : new_lbs |> List.map(~f=((id, cur)) => (id, cur + delta));
          };
      List.is_empty(targets)
        ? z
        : ZipperBase.MapSegment.go(
            set_lb_indents(targets |> Id.Map.of_list),
            z,
          )
          |> follow_comments(~before=z);
    };
  };

/* Linebreaks starting a line with a just-completed case rule, in a settled
   segment: Enter indented that line before its `|` was there to read.
   One pass: also returns whether `seg` is settled (no incomplete tile at
   any depth), so nesting levels share the work. */
let rec completed_rule_lines =
        (completed: Id.Map.t(unit), seg: Segment.t): (list(Id.t), bool) => {
  /* (rule lines at this level, rule lines in children, settled) */
  let rec scan = (lb: option(Id.t), seg: Segment.t) =>
    switch (seg) {
    | [] => ([], [], true)
    | [Piece.Secondary(w), ...rest] when Secondary.is_linebreak(w) =>
      scan(Some(w.id), rest)
    | [Secondary(w), ...rest] when Secondary.is_space(w) => scan(lb, rest)
    | [Tile(t), ...rest] =>
      let here =
        switch (lb) {
        | Some(id) when Tile.is_case_rule(t) && Id.Map.mem(completed, t.id) => [
            id,
          ]
        | _ => []
        };
      let (nested, kids_settled) =
        List.map(t.children, ~f=completed_rule_lines(completed))
        |> List.unzip;
      let (here', nested', settled') = scan(None, rest);
      (
        here @ here',
        List.concat(nested) @ nested',
        Tile.is_complete(t)
        && List.for_all(kids_settled, ~f=Fn.id)
        && settled',
      );
    | [_, ...rest] => scan(None, rest)
    };
  let (here, nested, settled) = scan(None, seg);
  ((settled ? here : []) @ nested, settled);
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
      let plans =
        find_tiles(completed, full)
        |> List.filter_map(~f=(t: Tile.t) => {
             let child_plans = plan_tile(full, t);
             List.exists(
               ~f=
                 fun
                 | Leave => false
                 | Fix
                 | Shift(_) => true,
               child_plans,
             )
               ? Some((t.id, child_plans)) : None;
           })
        |> Id.Map.of_list;
      let indent_map = lazy(Indentation.level_map(full));
      let planned =
        Id.Map.is_empty(plans)
          ? z : ZipperBase.MapSegment.go(apply_plans(~indent_map, plans), z);
      let rule_lines =
        fst(completed_rule_lines(completed, full))
        |> List.filter_map(~f=id =>
             Id.Map.find(Lazy.force(indent_map), id)
             |> Option.map(~f=l => (id, l))
           );
      let reindented =
        List.is_empty(rule_lines)
          ? planned
          : ZipperBase.MapSegment.go(
              set_lb_indents(rule_lines |> Id.Map.of_list),
              planned,
            );
      Id.Map.is_empty(plans) && List.is_empty(rule_lines)
        ? z : reindented |> follow_comments(~before=z);
    };
  };

/* Bracket an edit with the completion trigger: snapshot incomplete
   tiles, run the edit, re-indent what it completed */
let around =
    (~enabled: bool, z: Zipper.t, f: Zipper.t => option(Zipper.t))
    : option(Zipper.t) => {
  let before = snapshot(~enabled, z);
  f(z) |> Option.map(~f=go(~before));
};

let around_res =
    (~enabled: bool, z: Zipper.t, f: Zipper.t => result(Zipper.t, 'e))
    : result(Zipper.t, 'e) => {
  let before = snapshot(~enabled, z);
  f(z) |> Result.map(~f=go(~before));
};
