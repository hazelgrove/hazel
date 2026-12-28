let at_members: Sort.t => bool;
let is_member_head: Piece.t => bool;
/* Read declarations after a gap as members, keeping the gap and indices. */
let recover_heads: (~sort: Sort.t, Segment.t) => Segment.t;
/* the spaces of one step of indentation */
let indent_step: int;
/* an unclosed tile whose open interior is a member list (a module's `{`) */
let opens_members: Tile.t => bool;
/* a member list's closer that is a tile by itself, its `{` elsewhere or gone */
let closes_members: Tile.t => bool;
/* the member level of a module whose `{` is on a line at [level] */
let member_level: int => int;
/* the level that the first line of a tile's child of that sort has, the tile
   on a line at that level */
let child_level: (Sort.t, int) => int;
/* the spaces from the piece at that index on */
let spaces_from: (array(Piece.t), int) => int;
/* the level of the line holding the array's piece at the index, of a
   segment that is the array from [from] on. [line]: its first line's
   level, when it starts mid-line */
let level_at: (~line: option(int), ~from: int=?, array(Piece.t), int) => int;
/* the same, read piece by piece: a line's level so far, and whether only its
   indentation was read yet */
let line_start: option(int) => (int, bool);
let line_step: ((int, bool), Piece.t) => (int, bool);
/* the level of the line the segment ends on */
let line_after: (~line: option(int), Segment.t) => option(int);
let continuation_line: (list(Tile.t), Segment.t) => bool;
/* pairs of a subsegment and its incomplete tiles, split by layout after an
   incomplete tile: at a blank line, unless a rule of an unclosed `case`
   follows, and with [use_indent_heuristic] at a
   line indented at-or-left of it. With [keep_trailing_linebreak], a
   trailing linebreak with nothing after it stays in the partition (used
   when the segment was already cut before another unit at a blank line). */
let partition_segment:
  (
    ~use_indent_heuristic: bool=?,
    ~absorb_empty_lines: bool=?,
    ~keep_trailing_linebreak: bool=?,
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
/* what ends a member: a `;`, or a concave grout, which is a missing one */
let is_member_sep: Piece.t => bool;
/* does a member end before the line that the segment starts, at its `;` or for
   a missing one at its grout. [before]: the last content above; [gap]: a
   concave grout is between */
let ends_at_line:
  (~members: bool, ~before: option(Piece.t), ~gap: bool, Segment.t) => bool;
/* the member holding a piece of a member level: its first content's
   index, and the level of the line that content is on */
let member_at:
  (~line: option(int)=?, ~floor: int=?, array(Piece.t), int) => (int, int);
/* For each partition that ends a member, the next member's lead. */
let member_ends:
  (
    ~line: option(int)=?,
    ~sort: Sort.t,
    ~follows: option(follows),
    Segment.t,
    list((Segment.t, list(Tile.t)))
  ) =>
  list(option(follows));
/* a level's unit: an item, or a part of one cut where a member ends, with
   what follows it */
type unit_ = (Segment.t, option(follows));
/* a member-level item cut where completion ends a member */
let member_parts:
  (~line: option(int)=?, ~sort: Sort.t, Segment.t) => list(unit_);
/* the member level that holds what comes after the pieces, which start at [line]
   a level at [sort]: its sort, where in them it starts, and the level of the
   line it starts on */
let holding_level:
  (~sort: Sort.t, ~line: unit => option(int), array(Piece.t)) =>
  option((Sort.t, int, option(int)));
/* the member level whose member line the caret after the segment starts,
   if it does */
let member_line_sort:
  (~sort: Sort.t, ~line: unit => option(int), Segment.t) => option(Sort.t);
