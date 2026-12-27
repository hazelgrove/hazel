/* One active slide. State columns are idle, asked, waiting for a command,
   answered, failed. Only messages belonging to the live request count.
   Event                  Idle       Asked      Waiting      Answered    Failed
   key                    ask        replace    queue        replace     ask
   command needing types  ask+hold   hold/send  queue        run or ask  report
   frame                  -          post       post         show        show
   send timer             -          post       sent         -           -
   mark timer             -          expire     expire       -           -
   command timer          -          -          warn/drop    -           -
   Checked                -          answer     release      ignore      ignore
   Result                 -          value      value        combine     value
   undo/slide/reset       switch     switch     queue        switch      switch
   settings               ask        replace    retarget     ask         ask
   worker lost            local      retry      retry        retry       local
   check failed           -          fail       drop         -           -
   Bad base retries once in full. Retry keeps the deadline. Release or drop
   drains in order through the last performed action. New input joins the
   tail even if the next released action is already in the page queue. */

/* Page input is gated once, before history and all cell-replacing actions.
   advance is called after applying a released input, including an Undo. */
let behind: (unit => unit) => bool;
let hold:
  (~replay: unit => unit, CodeEditable.Update.t, CodeEditable.Model.t) => bool;
let advance: unit => unit;
/* Last displayed Problems list for this slide, never used for commands. */
let problems:
  (
    ~make: unit => Haz3lcore.ProblemCollection.problem_collection,
    ~inspected: option(Language.Info.t),
    CodeEditable.Model.t
  ) =>
  (Haz3lcore.ProblemCollection.problem_collection, option(Language.Info.t));
let resume: CodeEditable.Model.t => unit;
let reset: unit => unit;
/* The page's clock. Main installs the browser's; by default all runs at once. */
let after_frame: ref((unit => unit) => unit);
let after_ms: ref((int, unit => unit) => unit);

/* Reserve a question if needed and give the cell what may be shown.
   Apply the returned function to the calculated cell to queue its probes. */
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
  (CellEditor.Model.t, CellEditor.Model.t => CellEditor.Model.t);

/* Send a queued question after the frame, unless it is overtaken by then. */
let post: (int, unit => unit) => unit;
/* The worker's two answers to a question: its check, and what it evaluated.
   Answers to any question but the current one are dropped. */
let deliver:
  (~refresh: unit => unit, int, option(Haz3lcore.PageReply.t)) => unit;
let result: (int, unit => unit) => unit;

/* Whether the calculated cell has probes or calls that no answer covers yet. */
let needs_refresh: (Haz3lcore.Editor.t, CodeEditable.Model.t) => bool;
let accepts: (int, int) => bool;
