open Util;
open Poly;

let remove_projector: Piece.t => Segment.t =
  fun
  | Projector(pr) => Triggers.projector_to_invoke(pr)
  | x => [x];

let measured_no_projectors = (segment: Segment.t) =>
  segment
  |> ZipperBase.MapPiece.of_segment(remove_projector)
  |> Measured.of_segment(_, ProjectorCore.Shape.Map.empty, Id.Map.empty);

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

/* The selection as it goes on the clipboard. A multiline comment on its
   first row moves to the clipboard's frame, where that row starts at
   column 0, so its continuation rows keep their place relative to `#`.
   A comment the selection only partly covers is copied as the text shown,
   which the trim offsets index, so it stays where it is. */
let copied_segment = (z: Zipper.t): Segment.t => {
  let content = z.selection.content;
  switch (content) {
  | [] => content
  | [first, ..._]
      when !Id.Map.is_empty(Indentation.comment_columns(content)) =>
    let (l, r) = Zipper.selection_trim_offsets(z);
    let partial =
      (l > 0 ? [Piece.id(first)] : [])
      @ (r > 0 ? [Piece.id(ListUtil.last(content))] : []);
    let before =
      List.fold_left(
        partial,
        ~init=Indentation.comment_columns(Zipper.unselect_and_zip(z)),
        ~f=Id.Map.remove,
      );
    Indentation.follow_comments(~before, content);
  | _ => content
  };
};

let selected_text = (~holes=" ", ~refractors=[], z: Zipper.t): string => {
  let full = of_segment(~holes, ~refractors, copied_segment(z));
  Zipper.trim_selected_text(z, full);
};

/* Use this to pretty-print zippers. See above comments on holes */
let of_zipper =
    (
      ~holes=?,
      ~concave_holes=?,
      ~projector_to_segment=?,
      ~caret=?,
      ~selection_anchor=?,
      z: Zipper.t,
    )
    : string => {
  let segment = Zipper.unselect_and_zip(~erase_buffer=true, z);
  /* Note that we can't just pass in the measured from editor as
   * we must recalculate the measured after removing projectors */
  let measured = measured_no_projectors(segment);
  let caret =
    Option.map(~f=char => (char, Zipper.Caret.point(measured, z)), caret);
  let selection_anchor =
    Option.bind(selection_anchor, ~f=char =>
      Zipper.selection_anchor_point(measured, z)
      |> Option.map(~f=pt => (char, pt))
    );

  of_segment(
    ~holes?,
    ~concave_holes?,
    ~projector_to_segment?,
    ~refractors=z.refractors.manuals,
    ~caret,
    ~selection_anchor,
    segment,
  );
};
