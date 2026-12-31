open Util;

[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Whitespace
  | Comment;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type secondary_content =
  | Whitespace(string)
  | Comment(string)
  | UnclosedComment(string);

/* Basic secondary type for use in term annotations.
   The full Secondary module in haz3lcore extends this with utility functions. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  id: Id.t,
  content: secondary_content,
};

let get_string: secondary_content => string =
  fun
  | Comment(s)
  | UnclosedComment(s)
  | Whitespace(s) => s;

let cls_of = (s: t): cls =>
  switch (s.content) {
  | Whitespace(_) => Whitespace
  | Comment(_)
  | UnclosedComment(_) => Comment
  };
