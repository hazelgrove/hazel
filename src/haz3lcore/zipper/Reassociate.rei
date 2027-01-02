/* Touching runs examined, for the editing budgets. */
let runs_cut: ref(int);
/* Extra pieces visited and bytes supplied to the comment lexer. */
let comment_pieces: ref(int);
let comment_bytes: ref(int);
type t = ZipperBase.t;

/* Caret in the text a comment would cover, including probe invocations. */
let source_offset: t => int;
let before_hash: (~writes_hash: bool, Action.t, t) => t;
/* Read a literal opener without reassociating a partial program. */
let comments: (~root: Sort.t, t) => t;
let taken_apart: Segment.t => Segment.t;
/* Restore IDs on the unchanged sides of a paste, or throughout
   the same text after its tokens were cut again. */
let preserve_ids:
  (
    ~was: t,
    [
      | `Paste
      | `Recut
    ],
    t
  ) =>
  t;
let join_run: (~is_probed: Util.Id.t => bool, Segment.t) => Segment.t;
/* The settled code that typing its tokens from left to right makes,
   or None if that leaves something unfinished */
let read: (~root: Sort.t, Segment.t) => option(Segment.t);
/* What an edit of the program `was` left, with its delimiters put together. If its
   text is finished, that is what typing the text makes. `join` is whether tokens
   that touch become one. */
let go:
  (
    ~was: Segment.t,
    ~join: bool,
    ~root: Sort.t,
    ~writes_hash: bool=?,
    ~writes_quote: bool=?,
    ~d: Util.Direction.t=?,
    t
  ) =>
  t;
