/* Live MVU apps, keyed by the syntax id of the projector rendering them. */

/* Live DOM/timer handles: opaque to (de)serialization. */
module Handles: {
  [@deriving (show, sexp, yojson)]
  type t = list(Haz3lcore.SubManager.sub_handle);
};

module Entry: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    /* the program's evaluation result this entry derives from */
    source_result: Language.DHExp.t,
    model: Language.DHExp.t,
    update_fn: Language.DHExp.t,
    view_fn: Language.DHExp.t,
    subs_fn: option(Language.DHExp.t),
    /* view_fn(model) */
    html: Language.DHExp.t,
    sub_handles: Handles.t,
  };
};

[@deriving (show, sexp, yojson)]
type t = Language.Id.Map.t(Entry.t);

let empty: t;
let lookup: (Language.Id.t, t) => option(Entry.t);
/* Insert the app at an id, or rebind it, keeping its model if the incoming
   view still accepts it. */
let init:
  (
    ~schedule_msg: (Language.Id.t, Language.DHExp.t) => unit,
    Language.Id.t,
    ~source_result: Language.DHExp.t,
    ~init_model: Language.DHExp.t,
    ~update_fn: Language.DHExp.t,
    ~view_fn: Language.DHExp.t,
    ~subs_fn: option(Language.DHExp.t),
    ~checkpoint: option(string)=?,
    t
  ) =>
  t;
/* Evaluate update(model, msg), run its command, and re-derive the view and
   subscriptions. */
let dispatch:
  (
    ~schedule_msg: (Language.Id.t, Language.DHExp.t) => unit,
    ~run_cmd: (Haz3lcore.CmdRunner.context, Language.DHExp.t) => unit,
    Language.Id.t,
    Language.DHExp.t,
    t
  ) =>
  t;
/* The entry's model, serialized, if it is checkpointable. */
let checkpoint: (Language.Id.t, t) => option(string);
/* Drop every entry whose id fails the liveness predicate. */
let gc: (Language.Id.t => bool, t) => t;
