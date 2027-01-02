/* Touching runs examined, for the editing budgets. */
let runs_cut: ref(int);
type t = ZipperBase.t;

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
let go: (~was: Segment.t, ~join: bool, ~root: Sort.t, t) => t;

/* Tokens in the order Relatives.tokens_before counts them. */
let taken_apart: Segment.t => Segment.t;
