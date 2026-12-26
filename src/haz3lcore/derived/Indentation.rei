let shallow_complete_segment: Segment.t => Segment.t;
exception Found_indent(int);
/* the indentation of each line of a program with that root sort, by its
   linebreak */
let level_map: (~root: Sort.t, Segment.t) => Id.Map.t(int);
let level_of: (~root: Sort.t, ~target_id: Id.t, Segment.t) => int;
/* Column of each multiline comment's opening `#` */
let comment_columns:
  (~restart: Tile.piece => bool=?, Segment.t) => Id.Map.t(int);
/* New text for each multiline comment whose `#` sits at a different
   column than in `before`. Later rows see earlier comments already moved,
   so a comment opening on another's continuation row moves with it. */
let realigned_comments:
  (~before: Id.Map.t(int), Segment.t) => Id.Map.t(string);
let set_comment_texts: (Id.Map.t(string), Segment.t) => Segment.t;
/* Move each multiline comment's continuation rows by how far its `#`
   moved since `before` (columns from comment_columns) */
let follow_comments: (~before: Id.Map.t(int), Segment.t) => Segment.t;
let fix_indentation_in_segment: (Id.Map.t(int), Segment.t) => Segment.t;
let make_indent_spaces: int => Segment.t;
let reindent_segment: (~root: Sort.t, Segment.t) => Segment.t;
let resize_run: (int, Segment.t) => Segment.t;
let shift: (~keep_blank: bool=?, int, Segment.t) => Segment.t;
