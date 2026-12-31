[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Whitespace
  | Comment;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type secondary_content =
  | Whitespace(string)
  | Comment(string)
  | UnclosedComment(string);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  id: Util.Id.t,
  content: secondary_content,
};
let get_string: secondary_content => string;
let cls_of: t => cls;
