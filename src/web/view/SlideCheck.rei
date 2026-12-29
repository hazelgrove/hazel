/* One active slide's remote-check coordination and FIFO command barrier.
   State columns: Idle, Asked, Waiting (command held), Answered, Failed.
   Only messages belonging to the live request count. */

/* The page's clock. Main installs requestAnimationFrame / setTimeout;
   by default callbacks run immediately, and tests install a virtual clock. */
let after_frame: ref((unit => unit) => unit);
let after_ms: ref((int, unit => unit) => unit);

let notice_ms: int;
let cap_ms: int;

/* Begin tracking a new remote check request for the slide. */
let start_flight: (~request_id: int, ~expects_value: bool) => unit;

/* Queue an input behind a held command (returns true if queued). */
let behind: (unit => unit) => bool;

/* Hold a command that needs current statics until the live check arrives
   or cap_ms expires. Returns true if the command was held. */
let hold:
  (
    ~pending: bool,
    ~replay: unit => unit,
    CodeEditable.Update.t,
    CodeEditable.Model.t
  ) =>
  bool;

/* Drain the next queued input after a released action finishes. */
let advance: unit => unit;

/* Release a held command once the check is current (if still_here holds). */
let resume: (~pending: bool, CodeEditable.Model.t) => unit;

/* Deliver the worker's PageReply for request_id. Expands against the last
   confirmed base and updates it on success; ignores stale requests. */
let deliver:
  (~refresh: unit => unit, int, option(Haz3lcore.PageReply.t)) =>
  option(Haz3lcore.PageReply.t);

/* Deliver the worker's evaluation Result for request_id. Ignores stale ids. */
let result: (int, unit => unit) => unit;

/* Whether request_id is still live (not overtaken by a newer flight). */
let accepts: int => bool;

/* The last confirmed (request_id, full PageReply.t) kept as diff base
   across edits and undo (c770c47fe4). */
let confirmed_base: unit => option((int, Haz3lcore.PageReply.t));

let is_waiting: unit => bool;
let is_settled: unit => bool;
let reset: unit => unit;
