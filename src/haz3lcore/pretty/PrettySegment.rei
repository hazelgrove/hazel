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
/* For work budgets: pieces visited for layout, including repeated
   visits in fit checks and the one pass for on_one_line. */
let layout_visits: ref(int);
let layout: (int, int, list((int, mode, doc))) => list(output);
/* None when the proposed layout of unfinished code fails its reading
   or stability check. prettify keeps the original segment in that case. */
let try_prettify:
  (~root: Sort.t, ~width: int=?, ~settings: settings=?, Segment.t) =>
  option(Segment.t);
/* [root]: the sort at which the program is read */
let prettify:
  (~root: Sort.t, ~width: int=?, ~settings: settings=?, Segment.t) => Segment.t;
/* The segment on one line, but for line breaks inside its tokens. */
let on_one_line: Segment.t => Segment.t;
type pretty = Segment.t;
let p_just: Segment.t => pretty;
let (let+): ('a, 'a => 'b) => 'b;
let (and+): ('a, 'b) => ('a, 'b);
let ( let* ): ('a, 'a => 'b) => 'b;
let ( and* ): ('a, 'b) => ('a, 'b);
let all: 'a => 'a;
let select: pretty => Segment.t;
