open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type segment = list(piece)
and piece =
  | Tile(tile)
  | Grout(Grout.t)
  | Secondary(Secondary.t)
  | Projector(projector)
and tile = {
  // invariants (arity = length(Form.label_of(form))):
  // - length(shards) <= arity
  // - length(shards) == length(children) + 1
  // - sort(shards) == shards
  id: Id.t,
  form: Form.t,
  // the local sort guess cached at insertion classification / remold
  // (the only writers); mold = Form.mold_of(form, sort)
  sort: Sort.t,
  shards: list(int),
  children: list(segment),
}
and projector = ProjectorCore.t(piece);

let map_piece: (~f_piece: (piece => piece, piece) => piece, piece) => piece;

/* If the piece is parentheses, its child; otherwise the piece alone. Only
   the Parens family counts, not Ap, which shares the ["(", ")"] label. */
let unparenthesize: piece => segment;

/* The text a grout prints as for these hole markers. */
let grout_to_string:
  (~holes: string, ~concave_holes: string, Grout.t) => string;

let segment_to_string:
  (
    ~holes: string=?,
    ~concave_holes: string=?,
    ~refractors: list((Id.t, 'r))=?,
    ~refractor_seg_to_seg:
      (list((Id.t, 'r)), segment) => (list((Id.t, 'r)), segment),
    ~projector_to_segment: projector => segment,
    segment
  ) =>
  string;
let piece_to_string:
  (
    ~holes: string,
    ~concave_holes: string,
    ~refractors: list((Id.t, 'r)),
    ~refractor_seg_to_seg:
      (list((Id.t, 'r)), segment) => (list((Id.t, 'r)), segment),
    ~projector_to_segment: projector => segment,
    piece
  ) =>
  string;
