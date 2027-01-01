let opening_indents:
  (
    ~local: bool=?,
    ~line: (Id.t, option((Tile.t, int))) => unit=?,
    Segment.t,
    Id.t,
    int
  ) =>
  int;
let is_rule_delimiter: (~pending: Id.Set.t=?, Tile.t) => bool;
let shallow_complete_segment: Segment.t => Segment.t;
exception Found_indent(int);
let level_map:
  (
    ~root: Sort.t=?,
    ~ignore_indent: Id.t => bool=?,
    ~opening_indent: (Id.t, int) => int=?,
    Segment.t
  ) =>
  Id.Map.t(int);
/* Local edits use the visible opener. Reformatting uses its computed level. */
let level_of:
  (
    ~root: Sort.t=?,
    ~new_member: bool=?,
    ~local: bool,
    ~target_id: Id.t,
    Segment.t
  ) =>
  int;
/* For a paste, measure each comment from the original prefix, in clipboard columns. */
let comment_columns:
  (~paste: (Segment.t, Tile.piece => bool)=?, Segment.t) => Id.Map.t(int);
/* New text for each multiline comment whose `#` sits at a different
   column than in `before`. Later rows see earlier comments already moved,
   so a comment opening on another's continuation row moves with it. */
let realigned_comments:
  (
    ~shift: (Id.t, int, string) => string=?,
    ~before: Id.Map.t(int),
    Segment.t
  ) =>
  Id.Map.t(string);
let set_comment_texts: (Id.Map.t(string), Segment.t) => Segment.t;
/* Move each multiline comment's continuation rows by how far its `#`
   moved since `before` (columns from comment_columns) */
let follow_comments: (~before: Id.Map.t(int), Segment.t) => Segment.t;
/* Only an explicit format also trims spaces before line breaks. */
let fix_leading_indentation: (Id.Map.t(int), Segment.t) => Segment.t;
let fix_indentation_in_segment: (Id.Map.t(int), Segment.t) => Segment.t;
let make_indent_spaces: int => Segment.t;
let reindent_segment: Segment.t => Segment.t;
