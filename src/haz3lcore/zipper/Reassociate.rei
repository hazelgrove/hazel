type t = ZipperBase.t;

let join_run: (~is_probed: Util.Id.t => bool, Segment.t) => Segment.t;
/* The code that typing its tokens from left to right makes, still to be settled,
   or None if that leaves something unfinished */
let read: (~root: Sort.t, Segment.t) => option(Segment.t);
/* What an edit of the program `was` left, with its delimiters put together. If its
   text is finished, that is what typing the text makes. `join` is whether tokens
   that touch become one. */
let go: (~was: Segment.t, ~join: bool, ~root: Sort.t, t) => t;
/* `z` as its text is read, the same `z` if that has the same forms, and None if the
   text is unfinished. Also whether tokens were joined. */
let finish: (~join: bool, ~root: Sort.t, t) => (option(t), bool);
