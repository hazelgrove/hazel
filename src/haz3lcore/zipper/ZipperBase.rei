include (module type of {
  include CaretBase;
});
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type caret = CaretBase.t;
module Refractor = Refractors;
/* A single inverse belongs to the editor that made the change. The page
   undo stack owns earlier versions. Persistence saves only accepted code. */
type reversal('a) =
  option(
    (
      [
        | `Toggle
        | `Paren
        | `Hash
        | `Close
        | `Half
      ],
      'a,
    ),
  );
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  selection: Selection.t,
  relatives: Relatives.t,
  caret,
  refractors: Refractor.t,
  reversal: reversal(t),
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
let manual_in: (Refractor.t, Util.Id.t) => bool;
let has_manual: (t, Util.Id.t) => bool;
let add_manual: (~model: string=?, Util.Id.t, ProjectorCore.Kind.t, t) => t;
let update_ephemerals: (Refractor.Map.t => Refractor.Map.t, t) => t;
let update_suppressed: (Util.Id.Map.t(unit) => Util.Id.Map.t(unit), t) => t;
let update_refractor:
  (Util.Id.t, option(Refractors.entry) => option(Refractors.entry), t) => t;
let update_siblings: (Siblings.t => Siblings.t, t) => t;
let parent: t => option(Piece.t);
let sibs_with_sel: t => Siblings.t;
/* Apply f once to each outer segment. Open tiles sit outside those
   segments, so their ids can be transformed separately. */
let map_segments:
  (~ancestor_id: Util.Id.t => Util.Id.t=?, Segment.t => Segment.t, t) => t;
module MapPiece: {
  type updater = Piece.t => Segment.t;
  let of_segment: (updater, Tile.segment) => Segment.t;
  let go: (updater, t) => t;
  let left_sib_has_id: (t, Util.Id.t) => bool;
  let fast_local_seg: (Piece.t => Segment.t, Util.Id.t, t) => t;
};
module MapSegment: {
  type updater = Segment.t => Segment.t;
  let go: (updater, t) => t;
};
