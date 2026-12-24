include (module type of {
  include CaretBase;
});
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type caret = CaretBase.t;
module Refractor = Refractors;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  selection: Selection.t,
  relatives: Relatives.t,
  caret,
  refractors: Refractor.t,
  [@sexp.default []] [@sexp_drop_if _ => true] [@yojson.default []] [@yojson_drop_if
                                                                    _ => true
                                                                    ] [@equal
                                                                    (_, _) =>
                                                                    true
                                                                    ]
  clamped_comments: list((Util.Id.t, int, string)),
};
let update_refractors: (t, Refractor.t => Refractor.t) => t;
let update_manuals:
  (Refractor.RefractorList.t => Refractor.RefractorList.t, t) => t;
let add_manual: (~model: string=?, Util.Id.t, ProjectorCore.Kind.t, t) => t;
let update_ephemerals: (Refractor.Map.t => Refractor.Map.t, t) => t;
let update_suppressed: (Util.Id.Map.t(unit) => Util.Id.Map.t(unit), t) => t;
let update_refractor:
  (Util.Id.t, option(Refractors.entry) => option(Refractors.entry), t) => t;
let update_siblings: (Siblings.t => Siblings.t, t) => t;
let parent: t => option(Piece.t);
let sibs_with_sel: t => Siblings.t;
module MapPiece: {
  type updater = Piece.t => Segment.t;
  let of_segment: (updater, Tile.segment) => Segment.t;
  let of_piece: (updater, Piece.t) => Piece.t;
  let of_tile: (updater, Tile.t) => Tile.t;
  let of_siblings: (updater, Siblings.t) => Siblings.t;
  let of_ancestor: (updater, Ancestor.t) => Ancestor.t;
  let of_generation: (updater, Ancestors.generation) => Ancestors.generation;
  let of_ancestors: (updater, Ancestors.t) => Ancestors.t;
  let of_selection: (updater, Selection.t) => Selection.t;
  let go: (updater, t) => t;
  let sib_has_id: (Siblings.t => option(Piece.t), t, Util.Id.t) => bool;
  let left_sib_has_id: (t, Util.Id.t) => bool;
  let right_sib_has_id: (t, Util.Id.t) => bool;
  let update_left_sib: (Piece.t => Segment.t, t) => t;
  let update_right_sib: (Piece.t => Segment.t, t) => t;
  let fast_local_seg: (Piece.t => Segment.t, Util.Id.t, t) => t;
};
module MapSegment: {
  type updater = Segment.t => Segment.t;
  let of_segment: (updater, Segment.t) => Segment.t;
  let of_siblings: (updater, Siblings.t) => Siblings.t;
  let of_ancestor: (updater, Ancestor.t) => Ancestor.t;
  let of_generation: (updater, Ancestors.generation) => Ancestors.generation;
  let of_ancestors: (updater, Ancestors.t) => Ancestors.t;
  let of_selection: (updater, Selection.t) => Selection.t;
  let go: (updater, t) => t;
};
