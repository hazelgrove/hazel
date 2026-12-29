open Util;
open Language.Secondary;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = Language.Secondary.t;

let mk_space = id => {
  content: Whitespace(Token.space),
  id,
};

let mk_newline = id => {
  content: Whitespace(Token.linebreak),
  id,
};

let mk = (id: Id.t, content: string): t => {
  id,
  content:
    Option.value(Token.comment(content), ~default=Whitespace(content)),
};

let is_space: t => bool = w =>
  switch (w.content) {
  | Whitespace(s) => String.equal(s, Token.space)
  | Comment(_)
  | UnclosedComment(_) => false
  };

let is_linebreak: t => bool = w =>
  switch (w.content) {
  | Whitespace(s) => String.equal(s, Token.linebreak)
  | Comment(_)
  | UnclosedComment(_) => false
  };

let is_comment: t => bool = w =>
  switch (w.content) {
  | Comment(_)
  | UnclosedComment(_) => true
  | Whitespace(_) => false
  };

let get_string = Language.Secondary.get_string;

/* Grapheme clusters. For layout use `columns`: a comment can contain wide
   characters, which occupy two columns each. */
let length = (s: t): int => Token.length(get_string(s.content));

let columns = (s: t): int => Token.columns(get_string(s.content));

let id = w => w.id;
