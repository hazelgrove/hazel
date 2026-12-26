/* On a slide the page draws a key without checking types. This module asks
   the worker about the slide on screen, and brings the answer to a render. */

/* The question the slide on screen waits for, or was last answered. */
type flight;
let current: ref(option(flight));

/* The page's clock. Main installs the browser's; by default all runs at once. */
let after_frame: ref((unit => unit) => unit);
let after_ms: ref((int, unit => unit) => unit);

/* Queue the question for this cell unless it is already asked, and give the
   cell what may be shown until the answer is there. */
let prepare:
  (
    ~refresh: unit => unit,
    ~is_edited: bool,
    ~autoprobe_mode: Haz3lcore.AutoProbe.t,
    ~settings: Language.CoreSettings.t,
    ~show_incremental_deco: bool,
    ~requests: EvalRequest.t,
    CellEditor.Model.t
  ) =>
  CellEditor.Model.t;

/* Send a queued question after the frame, unless it is overtaken by then. */
let post: (int, unit => unit) => unit;
/* The worker's two answers to a question: its check, and what it evaluated.
   Answers to any question but the current one are dropped. */
let deliver: (~refresh: unit => unit, int, Haz3lcore.PageReply.t) => unit;
let result: (int, unit => unit) => unit;

/* Whether the calculated cell has probes or calls that no answer covers yet. */
let needs_refresh: (Haz3lcore.Editor.t, CodeEditable.Model.t) => bool;
