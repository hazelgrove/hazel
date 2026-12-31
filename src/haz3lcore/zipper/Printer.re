open Util;
open Poly;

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
  let full =
    of_segment(
      ~holes?,
      ~concave_holes?,
      ~refractors=z.refractors.manuals,
      segment,
    );
  let text = Zipper.trim_selected_text(~printed=segment, z, full);
  {
    segment,
    text,
    is_whole: String.equal(text, full),
  };
};

/* A boundary between pieces stays outside any wrappers around them.
   Within a token, use its own grapheme offset. The grid width of earlier
   pieces (especially grout) need not match the text printed for them. */
let mark_boundaries = (caret, anchor, z: Zipper.t) => {
  let z = Zipper.clear_unparsed_buffer(z);
  let sel = z.selection;
  let order = (a, b) =>
    switch (sel.focus) {
    | Left => (a, b)
    | Right => (b, a)
    };
  let marker = (text, offset, piece) =>
    switch (text, offset) {
    | (None, _) => ([], None)
    | (Some(s), None) => ([Piece.mk_secondary(Id.mk(), s)], None)
    | (Some(s), Some(n)) =>
      let inner =
        Option.map(
          piece(),
          ~f=p => {
            let shard =
              Option.value_map(
                Piece.is_tile(p),
                ~default=0,
                ~f=Tile.l_shard,
              );
            (Piece.id(p), shard, Zipper.Caret.inner_grapheme_offset(n), s);
          },
        );
      ([], inner);
    };
  let (l, r) = Zipper.char_selection_offsets(z);
  let (focus, other) = order(l, r);
  let (focus, caret) =
    marker(caret, focus, () =>
      Selection.is_empty(sel)
        ? Zipper.generalized_neighbor(Right, z) : Selection.focus_piece(sel)
    );
  let (other, anchor) =
    Selection.is_empty(sel)
      ? ([], None) : marker(anchor, other, () => Selection.anchor_piece(sel));
  let (left, right) = order(focus, other);
  let marked =
    Zipper.replace_selection(sel.focus, left @ sel.content @ right, z);
  /* Work right to left when both endpoints are in the same token. */
  let (left, right) = order(caret, anchor);
  let insert = (id, shard, text, (target, index, n, mark)) =>
    Id.equal(id, target) && shard == index
      ? Token.insert_nth(n, mark, text) : text;
  let marks = List.filter_opt([right, left]);
  let token = (id, shard, text) =>
    List.fold(marks, ~init=text, ~f=insert(id, shard));
  (Zipper.unselect_and_zip(marked), token);
};

/* Use this to pretty-print zippers. See above comments on holes */
let of_zipper =
    (
      ~holes=?,
      ~concave_holes=?,
      ~projector_to_segment=Triggers.projector_to_invoke,
      ~caret=?,
      ~selection_anchor=?,
      z: Zipper.t,
    )
    : string => {
  let (segment, token) =
    switch (caret, selection_anchor) {
    | (None, None) => (
        Zipper.unselect_and_zip(~erase_buffer=true, z),
        ((_, _, text) => text),
      )
    | (Some(_), _)
    | (None, Some(_)) => mark_boundaries(caret, selection_anchor, z)
    };
  Segment.to_string(
    ~token,
    ~holes?,
    ~concave_holes?,
    ~projector_to_segment,
    ~refractors=z.refractors.manuals,
    ~refractor_seg_to_seg=Triggers.refractor_seg_to_seg,
    segment,
  );
};
