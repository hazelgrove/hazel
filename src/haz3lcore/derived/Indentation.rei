let shallow_complete_segment: Segment.t => Segment.t;
exception Found_indent(int);
let level_map: Segment.t => Id.Map.t(int);
let level_of: (~target_id: Id.t, Segment.t) => int;
let fix_indentation_in_segment: (Id.Map.t(int), Segment.t) => Segment.t;
let make_indent_spaces: int => Segment.t;
let reindent_segment: Segment.t => Segment.t;
