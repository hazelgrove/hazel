let trim_non_content: Segment.t => Segment.t;
let compute_context:
  Segment.t => list((option(Piece.t), option(Piece.t), option(Piece.t)));
let shallow_complete_segment: Segment.t => Segment.t;
let incomplete_subseg_before_blank_line:
  Segment.t => option((Segment.t, Segment.t));
let complete_segment: Segment.t => Segment.t;
let is_incomplete_case_rule: Piece.t => bool;
let has_content: Segment.t => bool;
let is_complete_case_rule_with_body: Piece.t => bool;
let is_module_semi: Piece.t => bool;
let is_convex_grout: Piece.t => bool;
let is_incrementor: Piece.t => bool;
exception Found_indent(int);
let go:
  (
    ~not_top: bool,
    ~target_id: Id.t=?,
    ~into: Id.Map.t(int)=?,
    int,
    Segment.t
  ) =>
  Id.Map.t(int);
let partitions: Segment.t => list(Segment.t);
let level_map: Segment.t => Id.Map.t(int);
let level_of: (~target_id: Id.t, Segment.t) => int;
let drop_leading_spaces: Segment.t => Segment.t;
let drop_trailing_spaces: Segment.t => Segment.t;
let strip_trailing_whitespace: Segment.t => Segment.t;
let fix_leading_indentation: (Id.Map.t(int), Segment.t) => Segment.t;
let fix_indentation_in_segment: (Id.Map.t(int), Segment.t) => Segment.t;
let make_indent_spaces: int => Segment.t;
let reindent_segment: Segment.t => Segment.t;
