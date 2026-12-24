let at_members: Sort.t => bool;
/* a form only a member level holds */
let is_member_label: Label.t => bool;
let is_member_head: Piece.t => bool;
/* an unclosed tile whose open interior is a member list (a module's `{`) */
let opens_members: Tile.t => bool;
/* whether one of these unclosed tiles opens a member list, whose members
   blank lines part */
let in_members: list(Tile.t) => bool;
/* spaces, and the concave grout a missing operator leaves: a line of these
   is blank */
let is_blank: Piece.t => bool;
/* the rest of a blank line, and what follows it from its linebreak on, if
   the segment starts with one */
let blank_line: Segment.t => option((Segment.t, Segment.t));
/* the member level of a module whose `{` is on a line at [level] */
let member_level: int => int;
/* the level of the line holding the array's piece at the index, of a
   segment that is the array from [from] on. [line]: its first line's
   level, when it starts mid-line */
let level_at: (~line: option(int), ~from: int=?, array(Piece.t), int) => int;
/* the level of the line the segment ends on */
let line_after: (~line: option(int), Segment.t) => option(int);
/* pairs of a subsegment and its incomplete tiles, split by layout after an
   incomplete tile: at a blank line, and with [use_indent_heuristic] at a
   line indented at-or-left of it */
let partition_segment:
  (
    ~use_indent_heuristic: bool=?,
    ~absorb_empty_lines: bool=?,
    ~line: option(int)=?,
    Segment.t
  ) =>
  list((Segment.t, list(Tile.t)));
/* what follows a part of a level: its first content, and the indentation
   of that content's line */
type follows = {
  indent: int,
  head: Piece.t,
};
let same_follows: (option(follows), option(follows)) => bool;
/* an open `in`: a body slot, which the line below fills */
let is_body_slot: Piece.t => bool;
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
/* the member level whose member line the caret after the segment starts,
   if it does */
let member_line_sort:
  (~sort: Sort.t, ~line: unit => option(int), Segment.t) => option(Sort.t);
