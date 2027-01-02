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

/* Minimum current indent over all linebreaks in the segment (deep) */
let min_indent = (seg: Segment.t): option(int) =>
  collect_lb_indents(seg)
  |> List.map(~f=snd)
  |> List.min_elt(~compare=Int.compare);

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

/* Uniformly shift the indentation of every line in the segment,
 * reusing existing space pieces where possible */
let shift = (delta: int, seg: Segment.t): Segment.t =>
  Segment.map_indents(seg, ~f=(_, spaces) =>
    resize_run(max(0, List.length(spaces) + delta), spaces)
  );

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

let follow_comments = (~before: Zipper.t, z: Zipper.t): Zipper.t =>
  follow_comments_seg(~before_seg=Zipper.unselect_and_zip(before), z);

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
           let canonical =
             Indentation.level_of(~local=false, ~target_id=lb_id, full);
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
                       Indentation.fix_leading_indentation(
                         Lazy.force(indent_map),
                         ch,
                       )
                     | Some(Shift(d)) => shift(d, ch)
                     | Some(Leave)
                     | None => ch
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
        : set_lb_indents(Id.Map.of_list(targets), z)
          |> follow_auto_comments(~before_seg=full);
    };
  };

/* Callers follow comments once, after any leading delimiter moves too. */
let go_with_seg =
    (
      ~before: option(Id.Map.t(unit)),
      ~full: Segment.t,
      ~levels: Lazy.t(Id.Map.t(int)),
      z: Zipper.t,
    )
    : Zipper.t =>
  switch (before) {
  | None => z
  | Some(before) =>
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
      if (Id.Map.is_empty(plans)) {
        z;
      } else if (!Selection.is_buffer(z.selection)
                 && (
                   !Selection.is_empty(z.selection)
                   || List.exists(z.relatives.ancestors, ~f=((a, _)) =>
                        Id.Map.mem(plans, a.id)
                      )
                 )) {
        /* A tile completed by uncommenting a closer (which selects the
           line) or enclosing the caret is split across the zipper. */
        CaretPreserving.transform(
          z,
          Segment.map_deep(apply_plans(~indent_map=levels, plans)),
        );
      } else {
        ZipperBase.MapSegment.go(apply_plans(~indent_map=levels, plans), z);
      };
    };
  };

let go = (~before: option(Id.Map.t(unit)), z: Zipper.t): Zipper.t =>
  switch (before) {
  | None => z
  | Some(_) =>
    let full = Zipper.unselect_and_zip(z);
    let levels = lazy(Indentation.level_map(full));
    let updated = go_with_seg(~before, ~full, ~levels, z);
    phys_equal(updated, z)
      ? z : follow_auto_comments(~before_seg=full, updated);
  };
