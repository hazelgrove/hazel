open Util;

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type segment = list(piece)
and piece =
  | Tile(tile)
  | Grout(Grout.t)
  | Secondary(Secondary.t)
  | Projector(projector)
  | Splice(splice)
and tile = {
  // invariants:
  // - length(mold.in_) + 1 == length(label)
  // - length(shards) <= length(label)
  // - length(shards) == length(children) + 1
  // - sort(shards) == shards
  [@equal (_, _) => true]
  id: Id.t,
  label: Label.t,
  mold: Mold.t,
  shards: list(int),
  children: list(segment),
}
and projector = ProjectorCore.t(segment)
and splice = {
  [@equal (_, _) => true]
  id: Id.t,
  content: segment,
};

let rec map_piece = (~f_piece, x: piece) => {
  let rec_call = (piece: piece) => {
    switch (piece) {
    | Tile(t) =>
      Tile({
        ...t,
        children: t.children |> List.map(List.map(map_piece(~f_piece))),
      })
    | Grout(_)
    | Secondary(_)
    | Projector(_) => piece
    | Splice(s) =>
      Splice({
        ...s,
        content: s.content |> List.map(map_piece(~f_piece)),
      })
    };
  };
  x |> f_piece(rec_call);
};
/* If the piece is parentheses, return the child. Otherwise,
 * return a singleton segment consisting of the piece.
 * Note: projector syntax is now a segment directly; this helper
 * remains for the parenthesized-tile case. */
let unparenthesize = (piece: piece): segment =>
  switch (piece) {
  | Tile({
      label: ["(", ")"],
      mold: {nibs: ({shape: Convex, _}, {shape: Convex, _}), _},
      children: [seg],
      _,
    }) => seg
  | _ => [piece]
  };

/* A splice is an implicit group: its content parses as one operand of the
 * surrounding syntax however loosely it binds (a cell holding `1, 5` is the
 * tuple `(1, 5)`). Whenever a splice is dissolved into text or into plain
 * syntax, that grouping must become explicit parentheses, or the program
 * changes meaning. Parentheses are omitted when the content, ignoring
 * whitespace and comments, is a single convex piece (an operand on its own);
 * otherwise they are added, even where the slot's precedence would make
 * them redundant (e.g. `(f(x))`). */
let splice_needs_parens = (content: segment): bool => {
  let convex: Nib.Shape.t => bool =
    fun
    | Convex => true
    | Concave(_) => false;
  let is_operand =
    fun
    | Tile({mold: {nibs: (l, r), _}, _}) =>
      convex(l.shape) && convex(r.shape)
    | Grout({shape: Convex, _}) => true
    | Grout({shape: Concave, _}) => false
    | Projector(_)
    | Splice(_) => true
    | Secondary(_) => false;
  let is_syntax =
    fun
    | Secondary(_) => false
    | Tile(_)
    | Grout(_)
    | Projector(_)
    | Splice(_) => true;
  switch (List.filter(is_syntax, content)) {
  | [] => false /* nothing to group; Piece.mk_splice never makes these */
  | [p] => !is_operand(p)
  | [_, _, ..._] => true
  };
};

let rec segment_to_string =
        (
          ~holes=" ",
          ~concave_holes=" ",
          ~refractors: list((Id.t, _))=[],
          ~refractor_seg_to_seg:
             (list((Id.t, _)), segment) => (list((Id.t, _)), segment),
          ~projector_to_segment,
          seg: segment,
        )
        : string => {
  let (refractors, seg) = refractor_seg_to_seg(refractors, seg);
  seg
  |> List.map(
       piece_to_string(
         ~holes,
         ~concave_holes,
         ~refractors,
         ~refractor_seg_to_seg,
         ~projector_to_segment,
       ),
     )
  |> String.concat("");
}
and piece_to_string =
    (
      ~holes: string,
      ~concave_holes: string,
      ~refractors: list((Id.t, _)),
      ~refractor_seg_to_seg,
      ~projector_to_segment,
      p: piece,
    )
    : string =>
  switch (p) {
  | Tile(t) =>
    tile_to_string(
      ~holes,
      ~concave_holes,
      ~refractors,
      ~refractor_seg_to_seg,
      ~projector_to_segment,
      t,
    )
  | Grout({shape: Concave, _}) => concave_holes
  | Grout({shape: Convex, _}) => holes
  | Secondary(w) => Secondary.get_string(w.content)
  | Projector(p) =>
    segment_to_string(
      ~holes,
      ~concave_holes,
      ~refractors,
      ~refractor_seg_to_seg,
      ~projector_to_segment,
      projector_to_segment(p),
    )
  | Splice(s) =>
    let content =
      segment_to_string(
        ~holes,
        ~concave_holes,
        ~refractors,
        ~refractor_seg_to_seg,
        ~projector_to_segment,
        s.content,
      );
    splice_needs_parens(s.content) ? "(" ++ content ++ ")" : content;
  }
and tile_to_string =
    (
      ~holes: string,
      ~concave_holes: string,
      ~refractors: list((Id.t, _)),
      ~refractor_seg_to_seg,
      ~projector_to_segment,
      t: tile,
    )
    : string =>
  Aba.mk(t.shards, t.children)
  |> Aba.join(
       List.nth(t.label),
       segment_to_string(
         ~holes,
         ~concave_holes,
         ~refractors,
         ~refractor_seg_to_seg,
         ~projector_to_segment,
       ),
     )
  |> String.concat("");
