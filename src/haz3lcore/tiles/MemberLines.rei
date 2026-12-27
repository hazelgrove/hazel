let at_members: Sort.t => bool;
/* a form only a member level holds */
let is_member_head: Piece.t => bool;
/* A semicolon or a hole for a missing one. */
let is_member_sep: Piece.t => bool;
/* the spaces of one step of indentation */
let indent_step: int;
/* the member level of a module whose `{` is on a line at [level] */
let member_level: int => int;
/* the spaces from the piece at that index on */
let spaces_from: (array(Piece.t), int) => int;
/* the level of the line holding the array's piece at the index, of a
   segment that is the array from [from] on. [line]: its first line's
   level, when it starts mid-line */
let level_at: (~line: option(int), ~from: int=?, array(Piece.t), int) => int;
/* the level of the line the segment ends on */
let line_after: (~line: option(int), Segment.t) => option(int);
let continuation_line: (list(Tile.t), Segment.t) => bool;
/* pairs of a subsegment and its incomplete tiles, split by layout after an
   incomplete tile: at a blank line, unless a rule of an unclosed `case`
   follows, and with [use_indent_heuristic] at a
   line indented at-or-left of it */
let partition_segment:
  (
    ~use_indent_heuristic: bool=?,
    ~absorb_empty_lines: bool=?,
    ~line: option(int)=?,
    Segment.t
  ) =>
  list((Segment.t, list(Tile.t)));
/* a `case` whose rules may go on below */
let is_open_case: Tile.t => bool;
/* a line opening with that piece continues the line above */
let continues: Piece.t => bool;
/* what follows a part of a level: its first content, and the indentation
   of that content's line */
type follows = {
  indent: int,
  head: Piece.t,
};
let same_follows: (option(follows), option(follows)) => bool;
/* what a segment starts with, as what follows the one before it */
let lead: Segment.t => option(follows);
/* the member holding a piece of a member level: its first content's
   index, and the level of the line that content is on */
let member_at:
  (~line: option(int)=?, ~floor: int=?, array(Piece.t), int) => (int, int);
/* per partition: what follows it, and, where it ends a member, the id of
   the member's first content */
let member_ends:
  (
    ~line: option(int)=?,
    ~sort: Sort.t,
    ~follows: option(follows),
    Segment.t,
    list((Segment.t, list(Tile.t)))
  ) =>
  list((option(follows), option(Util.Id.t)));
/* a level's unit: an item, or a part of one cut where a member ends, with
   what follows it */
type unit_ = (Segment.t, option(follows));
/* a member-level item cut where completion ends a member */
let member_parts:
  (~line: option(int)=?, ~sort: Sort.t, Segment.t) => list(unit_);

let recover_heads: (~sort: Sort.t, Segment.t) => Segment.t;
