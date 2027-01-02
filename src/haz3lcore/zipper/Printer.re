open Util;
open Poly;

/* Restore the invocation text with the original term IDs. As in
   Base.segment_to_string, restore manual triggers before descending
   into children. Each pin wraps its target only once. */
let invocations =
    (
      ~refractors=[],
      ~projector_to_segment=Triggers.projector_to_invoke,
      segment: Segment.t,
    ) => {
  let pending = ref(refractors);
  let render: Piece.t => Segment.t =
    fun
    | Projector(pr) => projector_to_segment(pr)
    | (Tile(_) | Grout(_) | Secondary(_)) as x => [x];
  segment
  |> Segment.map_deep(seg => {
       let (rest, seg) = Triggers.refractor_seg_to_seg(pending^, seg);
       pending := rest;
       List.concat_map(seg, ~f=render);
     });
};

let measured_no_projectors =
    (~projector_to_segment=Triggers.projector_to_invoke, segment: Segment.t) => {
  /* A probe can be on the projector itself as well as inside it. Its
     end is the last tile of the printed invocation (or the fold marker). */
  let projector_to_segment = (pr: Base.projector) => {
    let printed = projector_to_segment(pr);
    switch (ListUtil.split_last_opt(printed)) {
    | Some((before, Tile(last))) =>
      before
      @ [
        Piece.Tile({
          ...last,
          id: pr.id,
        }),
      ]
    | Some((_, Grout(_) | Secondary(_) | Projector(_)))
    | None => printed
    };
  };
  invocations(~projector_to_segment, segment)
  |> Measured.of_segment(_, ProjectorCore.Shape.Map.empty, Id.Map.empty);
};

let insert_string = (s: string, point: Point.t, rows: list(string)) => {
  switch (ListUtil.split_nth_opt(point.row, rows)) {
  | Some((pre, caret_row, suf)) =>
    let idx = Token.column_to_grapheme_index(caret_row, point.col);
    pre @ [Token.insert_nth(idx, s, caret_row)] @ suf;
  | None => rows
  };
};

/* Point columns come from Measured on the raw segment, so they include
 * the real indentation (Secondary space pieces) and line up exactly with
 * the printed rows. No extra indent offset is needed. */
let add_caret =
    (
      ~caret: option((string, Point.t)),
      ~selection_anchor: option((string, Point.t)),
      rows: list(string),
    )
    : list(string) => {
  switch (caret, selection_anchor) {
  | (Some((caret_str, caret_point)), Some((anchor_str, anchor_point))) =>
    // Insert in reverse order to prevent offsetting the insertion position in the string
    if (Point.compare(caret_point, anchor_point) < 0) {
      insert_string(anchor_str, anchor_point, rows)
      |> insert_string(caret_str, caret_point);
    } else {
      insert_string(caret_str, caret_point, rows)
      |> insert_string(anchor_str, anchor_point);
    }
  | (Some((caret_str, caret_point)), None) =>
    insert_string(caret_str, caret_point, rows)
  | (None, Some((anchor_str, anchor_point))) =>
    insert_string(anchor_str, anchor_point, rows)
  | (None, None) => rows
  };
};

/* Use this to pretty-print segments. Note that printing holes with
 * a space may result in extraneous whitespace, but printing without
 * a space may result in tokens getting glued together. You can't win.
 * Indentation is the segment's own space pieces, printed as is. */
let of_segment =
    (
      ~holes=" ",
      ~concave_holes=" ",
      ~projector_to_segment=Triggers.projector_to_invoke,
      ~refractors=[],
      ~refractor_seg_to_seg=Triggers.refractor_seg_to_seg,
      ~caret: option((string, Point.t))=None,
      ~selection_anchor: option((string, Point.t))=None,
      segment: Segment.t,
    )
    : string =>
  segment
  |> Segment.to_string(
       ~holes,
       ~concave_holes,
       ~refractors,
       ~refractor_seg_to_seg,
       ~projector_to_segment,
     )
  |> String.split(~on='\n')
  |> add_caret(~caret, ~selection_anchor)
  |> String.concat(~sep="\n");

/* What is selected of [printed], and all that [printed] is printed as. */
let selected_text =
    (~holes=?, ~concave_holes=?, ~refractors, ~printed=?, z: Zipper.t) => {
  let content = z.selection.content;
  let (left, right) = Zipper.char_selection_offsets(z);
  let cut =
    List.filter_opt([
      Option.bind(left, ~f=_ => List.hd(content)),
      Option.bind(right, ~f=_ => List.last(content)),
    ])
    |> List.map(~f=Piece.id);
  let full =
    of_segment(
      ~holes?,
      ~concave_holes?,
      ~refractors,
      ~refractor_seg_to_seg=Triggers.refractor_seg_to_seg_uncut(~cut),
      Option.value(printed, ~default=content),
    );
  (Zipper.trim_selected_text(~printed?, z, full), full);
};

type copied = {
  segment: Segment.t,
  text: string,
  is_whole: bool,
};

let copied = (~holes=?, ~concave_holes=?, ~shown, z: Zipper.t): copied => {
  let content = z.selection.content;
  let content = shown ? CutTypes.to_copy(content) : content;
  let segment =
    Id.Map.is_empty(Indentation.comment_columns(content))
      ? content
      : Indentation.follow_comments(
          ~before=Indentation.comment_columns(Zipper.unselect_and_zip(z)),
          content,
        );
  let (text, full) =
    selected_text(
      ~holes?,
      ~concave_holes?,
      ~refractors=z.refractors.manuals,
      ~printed=segment,
      z,
    );
  {
    segment,
    text,
    is_whole: String.equal(text, full),
  };
};

/* A marker between pieces is itself printable secondary text. Put it
   outside the selected pieces before any probe or projector renders them.
   Only a marker inside a token needs a measured point. */
let mark_boundaries = (caret, anchor, z: Zipper.t) => {
  let sel = z.selection;
  let order = (a, b) =>
    switch (sel.focus) {
    | Left => (a, b)
    | Right => (b, a)
    };
  let marker = (text, offset) =>
    switch (text, offset) {
    | (Some(s), None) => ([Piece.mk_secondary(Id.mk(), s)], None)
    | _ => ([], text)
    };
  let (l, r) = Zipper.char_selection_offsets(z);
  let (focus, other) = order(l, r);
  let (focus, caret) = marker(caret, focus);
  let (other, anchor) =
    Selection.is_empty(sel) ? ([], None) : marker(anchor, other);
  let (left, right) = order(focus, other);
  let marked =
    Zipper.replace_selection(sel.focus, left @ sel.content @ right, z);
  (Zipper.unselect_and_zip(marked), caret, anchor);
};

/* Inner positions use the original token ids. Expand wrappers once,
   including projectors returned directly by the renderer, and replace
   grouts with their printed text after probes match so Measured agrees
   with of_segment on custom hole strings and multi-space holes. */
let rec render =
        (~holes, ~concave_holes, projector_to_segment, remaining, seg) => {
  let (remaining, seg) = Triggers.refractor_seg_to_seg(remaining, seg);
  List.concat_map(seg, ~f=(piece: Piece.t) =>
    switch (piece) {
    | Projector(pr) =>
      render(
        ~holes,
        ~concave_holes,
        projector_to_segment,
        remaining,
        projector_to_segment(pr),
      )
    | Tile(t) => [
        Piece.Tile(
          Tile.map_children(
            render(~holes, ~concave_holes, projector_to_segment, remaining),
            t,
          ),
        ),
      ]
    | Grout(g) => [
        Piece.mk_secondary(
          g.id,
          Base.grout_to_string(~holes, ~concave_holes, g),
        ),
      ]
    | Secondary(_) => [piece]
    }
  );
};

/* Use this to pretty-print zippers. See above comments on holes */
let of_zipper =
    (
      ~holes=" ",
      ~concave_holes=" ",
      ~projector_to_segment=Triggers.projector_to_invoke,
      ~caret=?,
      ~selection_anchor=?,
      z: Zipper.t,
    )
    : string => {
  let z = Zipper.clear_unparsed_buffer(z);
  let refractors = z.refractors.manuals;
  let (segment, caret, selection_anchor) =
    switch (caret, selection_anchor) {
    | (None, None) => (Zipper.unselect_and_zip(z), None, None)
    | _ => mark_boundaries(caret, selection_anchor, z)
    };
  switch (caret, selection_anchor) {
  | (None, None) =>
    of_segment(
      ~holes,
      ~concave_holes,
      ~projector_to_segment,
      ~refractors,
      segment,
    )
  | _ =>
    let segment =
      render(
        ~holes,
        ~concave_holes,
        projector_to_segment,
        refractors,
        segment,
      );
    let measured =
      Measured.of_segment(
        segment,
        ProjectorCore.Shape.Map.empty,
        Id.Map.empty,
      );
    let caret =
      Option.map(caret, ~f=char => (char, Zipper.Caret.point(measured, z)));
    let selection_anchor =
      Option.bind(selection_anchor, ~f=char =>
        Option.map(Zipper.selection_anchor_point(measured, z), ~f=pt =>
          (char, pt)
        )
      );
    of_segment(~holes, ~concave_holes, ~caret, ~selection_anchor, segment);
  };
};
