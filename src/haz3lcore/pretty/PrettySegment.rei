type settings = {
  width: int,
  break_fun_params: bool,
  hanging_delimiters: bool,
  soft_semis: bool,
};
let default_settings: settings;
type doc =
  | Empty
  | Piece(Piece.t, int)
  | Space
  | Break
  | SoftBreak
  | HardBreak
  | Cat(doc, doc)
  | Nest(int, doc)
  | Group(doc);
type delimited_breaks = {
  edge: doc,
  soft_semis: bool,
};
type mode =
  | Flat
  | Breaking;
type output =
  | OPiece(Piece.t)
  | OSpace
  | ONewline;
let layout: (int, int, list((int, mode, doc))) => list(output);
/* Apply a layout only if unfinished syntax keeps its completion and
   a second application would leave the layout unchanged. */
let try_layout: (~segment: 'a => Segment.t, 'a => 'a, 'a) => option('a);
/* None when the proposed layout of unfinished code fails its reading
   or stability check. prettify keeps the original segment in that case. */
/* By default continuation rows move with the opening # in the editor.
   Source formatting keeps the comment text verbatim. */
let try_prettify:
  (
    ~width: int=?,
    ~settings: settings=?,
    ~reindent_comments: bool=?,
    Segment.t
  ) =>
  option(Segment.t);
let is_compound_prefix: Piece.t => bool;
let prettify:
  (
    ~width: int=?,
    ~settings: settings=?,
    ~reindent_comments: bool=?,
    Segment.t
  ) =>
  Segment.t;
type pretty = Segment.t;
let p_just: Segment.t => pretty;
let (let+): ('a, 'a => 'b) => 'b;
let (and+): ('a, 'b) => ('a, 'b);
let ( let* ): ('a, 'a => 'b) => 'b;
let ( and* ): ('a, 'b) => ('a, 'b);
let all: 'a => 'a;
let select: pretty => Segment.t;
