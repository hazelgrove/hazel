type settings = {
  width: int,
  break_fun_params: bool,
  hanging_delimiters: bool,
  soft_semis: bool,
};
let default_settings: settings;
type doc =
  | Empty
  | Piece(Piece.t, int)
  | Space
  | Break
  | SoftBreak
  | HardBreak
  | Cat(doc, doc)
  | Nest(int, doc)
  | Group(doc);
let indent_unit: int;
type delimited_breaks = {
  edge: doc,
  soft_semis: bool,
};
let delimited_breaks: (Tile.t, Segment.t) => delimited_breaks;
let cats: list(doc) => doc;
let piece_width: Base.piece => int;
let segment_flat_width: Piece.segment => int;
type mode =
  | Flat
  | Breaking;
let fits: (int, list((mode, doc))) => bool;
type output =
  | OPiece(Piece.t)
  | OSpace
  | ONewline;
let layout: (int, int, list((int, mode, doc))) => list(output);
let output_to_segment: list(output) => Segment.t;
let is_whitespace: Piece.t => bool;
let is_linebreak: Piece.t => bool;
let strip_whitespace: Segment.t => list(Piece.t);
let classify_blank_lines: Segment.t => Id.Map.t(unit);
let reinsert_blank_lines: (Id.Map.t(unit), Segment.t) => Segment.t;
let is_comment: Piece.t => bool;
let absorbable_comments: ref(Id.Map.t(unit));
let classify_trailing_comments: Segment.t => Id.Map.t(unit);
let absorb_comments: list(Piece.t) => (list(Piece.t), list(Piece.t));
let is_infix: Piece.t => bool;
let is_label_eq: Piece.t => bool;
let infix_precedence: Piece.t => option(int);
let piece_precedence: Piece.t => option(int);
let find_loosest_prec: list(Piece.t) => option(int);
let split_infix_chain:
  (int, list(Piece.t)) => (list(list(Piece.t)), list(Piece.t));
let is_single_prefix: Piece.t => bool;
let is_compound_prefix: Piece.t => bool;
let is_trailing_hole: Piece.t => bool;
let is_block_form: Piece.t => bool;
let segment_starts_with_block: Segment.t => bool;
let is_paren_or_bracket: Piece.t => bool;
let starts_with_arrow_prefix: list(Piece.t) => bool;
let is_right_convex: Piece.t => bool;
let split_at_next_rule: list(Piece.t) => (list(Piece.t), list(Piece.t));
let split_at_comma:
  list(Piece.t) => option((list(Piece.t), Piece.t, list(Piece.t)));
let piece_doc: Piece.t => doc;
let piece_with_comments: (Piece.t, list(Piece.t)) => doc;
let child_doc: (settings, Segment.t) => doc;
let build_tile_doc: (settings, Tile.t, list(Piece.t)) => doc;
let semi_tail_doc: (settings, list(Piece.t)) => doc;
let split_at_semi_multi:
  list(Piece.t) => option((Piece.segment, Piece.t, list(Piece.t)));
let segment_to_doc: (settings, Piece.segment) => doc;
let seg_finish: (list(doc), doc) => doc;
let seg_loop: (settings, list(doc), list(Piece.t)) => doc;
let build_infix_chain_doc:
  (settings, list(list(Piece.t)), list(Piece.t)) => doc;
let tighten_applications: list(output) => list(output);
let format_segment: (~settings: settings, Segment.t) => Segment.t;
let prettify: (~width: int=?, ~settings: settings=?, Segment.t) => Segment.t;
type pretty = Segment.t;
let p_just: Segment.t => pretty;
let (let+): ('a, 'a => 'b) => 'b;
let (and+): ('a, 'b) => ('a, 'b);
let ( let* ): ('a, 'a => 'b) => 'b;
let ( and* ): ('a, 'b) => ('a, 'b);
let all: 'a => 'a;
let select: pretty => Segment.t;
