open Util;
open Language;
open IdTagged.FreshGrammar;

/* Live MVU apps, keyed by the syntax id of the projector rendering them.
 * Dispatching evaluates update(model, msg) and stores the result.
 *
 * `model` is THE state and is owned here; the three closures are memos
 * re-derived whenever the program re-evaluates (see `init` rebind).
 *
 * `sub_handles` are live DOM/timer subscriptions owned by the entry: every
 * operation that changes `model` reconciles them (SubManager.reconcile:
 * unchanged subscriptions keep running with refreshed handlers), so
 * subscription lifecycle lives in this update path and never at render time.
 * An entry whose projector is deleted is reclaimed by `sweep`, which stops
 * its subscriptions.
 *
 * `start_sub` (optional throughout) overrides how a subscription is started;
 * tests use it to observe the lifecycle without touching the DOM. */

/* Live DOM/timer handles: opaque to (de)serialization. */
module Handles = {
  type t = list(Haz3lcore.SubManager.sub_handle);
  let pp = (fmt: Format.formatter, _: t) =>
    Format.fprintf(fmt, "<sub_handles>");
  let show = (_: t) => "<sub_handles>";
  let sexp_of_t = (_: t) => Sexplib.Sexp.Atom("<sub_handles>");
  let t_of_sexp = _: t => [];
  let yojson_of_t = (_: t): Yojson.Safe.t => `String("<sub_handles>");
  let t_of_yojson = _: t => [];
};

module Entry = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    source_result: DHExp.t, // program eval result this entry derives from
    model: DHExp.t, // THE state
    update_fn: DHExp.t, // memo: update: (model, msg) -> (model', cmd)
    view_fn: DHExp.t, // memo: view: model -> Html
    subs_fn: option(DHExp.t), // memo: subscriptions: model -> Sub
    html: DHExp.t, // current view value: view_fn(model)
    sub_handles: Handles.t // owned lifecycle
  };
};

[@deriving (sexp, yojson)]
type t = Id.Map.t(Entry.t);

/* Id.Map.pp only supports empty maps; summarize instead. */
let pp = (fmt: Format.formatter, store: t): unit =>
  Format.fprintf(fmt, "<AppStore: %d apps>", Id.Map.length(store));
let show = (store: t): string => Format.asprintf("%a", pp, store);

let empty: t = Id.Map.empty;

let lookup = (id: Id.t, store: t): option(Entry.t) =>
  Id.Map.find(store, id);

// === Evaluation helpers ===

// Direct evaluation: MVU runtime values are already elaborated + evaluated
let eval = Haz3lcore.MvuShape.evaluate;
let safe_eval = Haz3lcore.MvuShape.safe_evaluate;

let mk_inject =
    (~schedule_msg: (Id.t, DHExp.t) => unit, id: Id.t, m: DHExp.t)
    : Ui_effect.t(unit) => {
  schedule_msg(id, m);
  Ui_effect.Ignore;
};

// Reconcile the live handles with subs_fn(model). Handlers that close over
// the model stay fresh because every model change goes through here, and
// SubManager swaps the fresh handler into each kept subscription.
let resubscribe =
    (
      ~start_sub: option(Haz3lcore.SubManager.starter)=?,
      ~schedule_msg: (Id.t, DHExp.t) => unit,
      id: Id.t,
      ~model: DHExp.t,
      ~subs_fn: option(DHExp.t),
      old_handles: list(Haz3lcore.SubManager.sub_handle),
    )
    : list(Haz3lcore.SubManager.sub_handle) => {
  let ctx: Haz3lcore.SubManager.context = {
    inject: mk_inject(~schedule_msg, id),
  };
  let reconcile = sub =>
    Haz3lcore.SubManager.reconcile(~start=?start_sub, ctx, old_handles, sub);
  switch (subs_fn) {
  | None => reconcile(Haz3lcore.MvuShape.sub_none)
  | Some(subs_fn) =>
    switch (safe_eval(Exp.ap(Forward, subs_fn, model))) {
    | Error(err) =>
      prerr_endline("AppStore: subscriptions eval error: " ++ err);
      reconcile(Haz3lcore.MvuShape.sub_none);
    | Ok(sub) => reconcile(sub)
    }
  };
};

// Insert (or rebind) the app at `id`. Rebind: when the program re-evaluated
// and this id already has an entry, memos are re-derived from the incoming
// closures but the existing model is KEPT if the incoming view still accepts
// it (live-edit keeps app state); otherwise reset to the incoming init model.
let init =
    (
      ~start_sub: option(Haz3lcore.SubManager.starter)=?,
      ~schedule_msg: (Id.t, DHExp.t) => unit,
      id: Id.t,
      ~source_result: DHExp.t,
      ~init_model: DHExp.t,
      ~update_fn: DHExp.t,
      ~view_fn: DHExp.t,
      ~subs_fn: option(DHExp.t),
      ~checkpoint: option(string)=None,
      store: t,
    )
    : t => {
  let old = lookup(id, store);
  let (model, html) = {
    /* Building the entry from scratch: prefer a checkpointed model, but
       only if the current view still renders it — otherwise discard it
       silently and start from the app's own init model. */
    let restored = () =>
      Option.bind(checkpoint, ~f=Haz3lcore.MvuShape.restore_model(~view_fn));
    let fresh = () =>
      switch (restored()) {
      | Some(restored) => restored
      | None => (init_model, eval(Exp.ap(Forward, view_fn, init_model)))
      };
    switch (old) {
    | Some(old) =>
      switch (safe_eval(Exp.ap(Forward, view_fn, old.model))) {
      | Ok(html) => (old.model, html)
      | Error(_) => fresh()
      }
    | None => fresh()
    };
  };
  let old_handles =
    switch (old) {
    | Some(old) => old.sub_handles
    | None => []
    };
  let sub_handles =
    resubscribe(
      ~start_sub?,
      ~schedule_msg,
      id,
      ~model,
      ~subs_fn,
      old_handles,
    );
  Id.Map.set(
    store,
    ~key=id,
    ~data=
      Entry.{
        source_result,
        model,
        update_fn,
        view_fn,
        subs_fn,
        html,
        sub_handles,
      },
  );
};

// Route a msg through the entry's update_fn: eval update(model, msg), accept
// both `model'` and `(model', cmd)` results (a pair only counts as the
// latter when its second half is a Cmd: MvuShape.split_update_result), run
// the cmd, re-derive html, and reconcile subscriptions.
//
// `on_transition(id)` runs after every successful transition, whatever sent
// the msg (DOM event, subscription, Delay/Random cmd): that is where
// checkpoint persistence is scheduled (HTMLProj.Checkpoint.schedule).
let dispatch =
    (
      ~start_sub: option(Haz3lcore.SubManager.starter)=?,
      ~on_transition: Id.t => unit=_ => (),
      ~schedule_msg: (Id.t, DHExp.t) => unit,
      ~run_cmd: (Haz3lcore.CmdRunner.context, DHExp.t) => unit,
      id: Id.t,
      msg: DHExp.t,
      store: t,
    )
    : t =>
  switch (lookup(id, store)) {
  | None => store
  | Some(entry) =>
    try({
      let (new_model, cmd) =
        eval(
          /* Model first: `update(model, action)`. */
          Exp.ap(Forward, entry.update_fn, Exp.tuple([entry.model, msg])),
        )
        |> Haz3lcore.MvuShape.split_update_result;
      let html = eval(Exp.ap(Forward, entry.view_fn, new_model));
      // Run cmd (CmdRunner handles CmdNone as a no-op)
      let cmd_ctx: Haz3lcore.CmdRunner.context = {
        inject: mk_inject(~schedule_msg, id),
      };
      run_cmd(cmd_ctx, cmd);
      let sub_handles =
        resubscribe(
          ~start_sub?,
          ~schedule_msg,
          id,
          ~model=new_model,
          ~subs_fn=entry.subs_fn,
          entry.sub_handles,
        );
      let store =
        Id.Map.set(
          store,
          ~key=id,
          ~data=
            Entry.{
              ...entry,
              model: new_model,
              html,
              sub_handles,
            },
        );
      on_transition(id);
      store;
    }) {
    | exn =>
      Js_of_ocaml.Firebug.console##error(
        Js_of_ocaml.Js.string(
          "AppStore.dispatch EXCEPTION: " ++ Stdlib.Printexc.to_string(exn),
        ),
      );
      store;
    }
  };

/* The entry's model, serialized, unless it carries a captured environment
 * (see MvuShape.is_checkpointable). Not checkpointing is not an error: the
 * app just starts from `init` next time. */
let checkpoint = (id: Id.t, store: t): option(string) =>
  switch (lookup(id, store)) {
  | None => None
  | Some(entry) => Haz3lcore.MvuShape.serialize_model(entry.model)
  };

let remove = (id: Id.t, store: t): t =>
  switch (lookup(id, store)) {
  | None => store
  | Some(entry) =>
    Haz3lcore.SubManager.cleanup(entry.sub_handles);
    Id.Map.remove(store, id);
  };

// Drop every entry whose id fails the liveness predicate.
let gc = (live: Id.t => bool, store: t): t =>
  Id.Map.fold(store, ~init=store, ~f=(~key as id, ~data as _, acc) =>
    live(id) ? acc : remove(id, acc)
  );

/* === Reclaiming deleted apps ===
 *
 * Liveness is judged from the HTML projectors of the editors on screen
 * (`view`: which page they belong to, and the projector ids found there).
 * Comparing consecutive views of the SAME page, a projector id that was
 * there and no longer is has been deleted (or turned into another kind):
 * its entry is reclaimed and its subscriptions stopped. An undo that brings
 * the projector back simply re-creates the entry (from its checkpoint).
 *
 * Only disappearance is evidence: ids never seen on screen are left alone,
 * so an app rendered somewhere `view` doesn't cover is never thrashed.
 * Moving to another page is not deletion either: those entries stay (and
 * keep their live state) and are only reported as `hidden`. */
module Liveness = {
  type view = {
    page: string,
    projectors: list(Id.t),
  };

  type change = {
    /* Projectors deleted from the page: reclaim. */
    deleted: list(Id.t),
    /* Projectors no longer on screen because the page changed. */
    hidden: list(Id.t),
  };

  let no_change = {
    deleted: [],
    hidden: [],
  };

  let diff = (~prev: option(view), ~next: view): change =>
    switch (prev) {
    | None => no_change
    | Some(prev) =>
      let now = Id.Map.of_list(List.map(next.projectors, ~f=id => (id, ())));
      let gone = List.filter(prev.projectors, ~f=id => !Id.Map.mem(now, id));
      String.equal(prev.page, next.page)
        ? {
          deleted: gone,
          hidden: [],
        }
        : {
          deleted: [],
          hidden: gone,
        };
    };
};

// Reclaim the entries of deleted projectors (see Liveness).
let sweep = (~deleted: list(Id.t), store: t): t =>
  List.fold(deleted, ~init=store, ~f=(acc, id) => remove(id, acc));
