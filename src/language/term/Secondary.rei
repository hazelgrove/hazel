[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Whitespace
  | Comment;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type secondary_content =
  | Whitespace(string)
  | Comment(string);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  id: Util.Id.t,
  content: secondary_content,
};
let cls_of: t => cls;
