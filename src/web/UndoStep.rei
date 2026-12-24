/* The rule for which edits share an undo step, stated at the top of the .re.
   It reads no clock: the time of an edit is given to it. */

/* The longest pause, in milliseconds, between two edits in one step. */
let pause_ms: float;

/* What a step did. Kept with its undo entry, where it also says what the entry
   would undo. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t =
  | Typed(string) /* all the text typed in the step */
  | Erased(Util.Direction.t)
  | Slid /* a slider moved */
  | Other;

/* An edit that can share a step, or a caret move, which ends one. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type edit;

/* Where and when the newest step left off. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type tail;

/* None for an action that is always a step of its own, or that is no edit and
   leaves the caret alone. `before` must be calculated: a projector is found
   through its cached syntax. */
let of_action:
  (
    Haz3lcore.Action.t,
    ~before: Haz3lcore.Editor.t,
    ~after: Haz3lcore.Editor.t
  ) =>
  option(edit);

let did: edit => t;
let tail: (~now: float, edit) => tail;
let joins: (~now: float, ~step: t, ~tail: tail, edit) => bool;
/* The step once an edit has joined it. */
let extend: (t, edit) => t;
