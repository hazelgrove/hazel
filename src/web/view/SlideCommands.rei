/* A command that needs types waits for the answer to exactly this program and
   caret, and all keys typed after it wait behind it, in order. */

type wait = {
  mutable request_id: int,
  view_id: int,
  cursor: Haz3lcore.Zipper.t,
  command: CodeEditable.Update.t,
  following: Queue.t(unit => unit),
};
let pending: ref(option(wait));
/* Forget the wait and everything behind it. */
let clear: unit => unit;

/* Shows a message and gives back how to close it. Tests replace it. */
let notice: ref((string, unit) => unit);

/* The probed calls that a command needs to know about, if it needs any. */
let probe_sites: CodeEditable.Update.t => option(list(Haz3lcore.Id.t));

/* True if the action now waits, and must not be performed yet. */
let hold:
  (
    ~dispatch: CodeEditable.Update.t => unit,
    ~arm: (~dispatch: CodeEditable.Update.t => unit, wait) => unit,
    CodeEditable.Update.t,
    CodeEditable.Model.t
  ) =>
  bool;
/* The same for what never reaches a cell, such as Undo. */
let behind_command: (unit => unit) => bool;
/* The deadlines of a wait. */
let arm: (~dispatch: CodeEditable.Update.t => unit, wait) => unit;
/* After every calculation: end the wait if its answer is there, or can no
   longer come. */
let resume:
  (~dispatch: CodeEditable.Update.t => unit, CodeEditable.Model.t) => unit;
