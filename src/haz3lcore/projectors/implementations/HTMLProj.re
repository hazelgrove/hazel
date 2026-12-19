open Util;
open ProjectorBase;
open Language;
open IdTagged.FreshGrammar;

// The HTML projector: one projector, two commit modes, picked by what the
// projected expression's live value turns out to be.
//
// - Elm app — an (init, update, view, subs) 4-tuple — commits to STATE: the
//   app's model lives in the web-side AppStore, reached through AppBridge,
//   and a msg goes to update(model, msg). An app can sit anywhere in a
//   program (and, docked with Alt+S, anywhere on screen).
// - bare HTML commits to SYNTAX (update = apply): msgs are Html -> Html
//   transforms, and committing evaluates msg(model) and splices the result
//   back into the document via SetSyntax.
//
// Detection is two-phase, because `init` only ever sees pre-evaluation
// syntax: `init` is permissive and syntactic (anything that could evaluate
// to HTML or to an app), while `view` is authoritative and reads the live
// value recorded by this projector's probe (`dynamics = true`).

/* RESIZE DRAG. Size is `ui.cols` x `ui.rows` character cells, so a drag just
 * converts a pixel delta into a cell delta. Everything needed is sampled once
 * at pointerdown into `resize_anchor` and the new size is always
 * `anchor + round(delta / cell)` — nothing is re-read from the DOM mid-drag,
 * so a reflow caused by the resize can't move the frame of reference. */

/* Which of the two dimensions a given handle drives. */
type resize_axes = {
  horizontal: bool,
  vertical: bool,
};

type resize_anchor = {
  start_x: float,
  start_y: float,
  start_cols: int,
  start_rows: int,
  axes: resize_axes,
  /* The editor's true cell size, from FontMetrics — not a ratio derived
   * from the projector's own rendered box. */
  col_width: float,
  row_height: float,
};

/* Only one drag can be live at a time, so this state is global. */
let resize_anchor: ref(option(resize_anchor)) = ref(None);
let resize_cols = ref(40);
let resize_rows = ref(12);
// Whether this drag gesture has dispatched its first (undoable) tick.
// First tick goes through `local` so undo restores the pre-drag size;
// later ticks stream through `local_quiet` (no undo entry per tick).
let resize_committed = ref(false);

/* Cursor lock: while dragging, every element shows the drag cursor, so
 * passing over app content doesn't flicker back to a text or pointer
 * cursor. One class per axis pair; see proj-html.css. */
let drag_cursor_classes = [
  "html-proj-resizing-x",
  "html-proj-resizing-y",
  "html-proj-resizing-xy",
];

let set_drag_cursor = (cls: option(string)): unit => {
  let body = Js_of_ocaml.Dom_html.document##.body;
  List.iter(
    ~f=c => body##.classList##remove(Js_of_ocaml.Js.string(c)),
    drag_cursor_classes,
  );
  switch (cls) {
  | Some(c) => body##.classList##add(Js_of_ocaml.Js.string(c))
  | None => ()
  };
};

let drag_cursor_class = (axes: resize_axes): string =>
  switch (axes) {
  | {horizontal: true, vertical: true} => "html-proj-resizing-xy"
  | {horizontal: true, vertical: false} => "html-proj-resizing-x"
  | _ => "html-proj-resizing-y"
  };

/* Pointer position in client coordinates, as floats: the drag is
 * delta-based, so sub-pixel precision keeps it smooth under zoom. */
let client_pos = (evt): (float, float) => {
  let e = Js_of_ocaml.Js.Unsafe.coerce(evt);
  let x: float = e##.clientX;
  let y: float = e##.clientY;
  (x, y);
};

/* virtual_dom 0.16 has Attr.on_pointerdown/on_pointerup but no
 * on_pointermove. Assigning the IDL event-handler property is equivalent,
 * and being an ordinary vdom attr it is reapplied on every render, so the
 * handler never closes over a stale model. */
let on_pointer_prop =
    (
      name: string,
      handler:
        Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.pointerEvent) =>
        Virtual_dom.Vdom.Effect.t(unit),
    ) =>
  Virtual_dom.Vdom.Attr.property(
    name,
    Js_of_ocaml.Js.Unsafe.inject(
      Js_of_ocaml.Js.wrap_callback(evt =>
        Bonsai.Effect.Expert.handle(handler(evt))
      ),
    ),
  );

let target_of = evt =>
  evt##.currentTarget |> Js_of_ocaml.Js.Opt.get(_, _ => failwith("no target"));

/* === Live projectors ===
 *
 * Per projector id, what the projector looked like at its latest render (or
 * commit): the projected expression and the closures that write back into
 * it. Messages that arrive LATER than the render that produced them — a
 * Delay or Random cmd firing, a checkpoint timer — read this at the moment
 * they act, so they apply to the current expression rather than one that
 * has since been edited, and go through the current projector closures. An
 * entry is forgotten when its projector is deleted or leaves the screen
 * (Page's liveness sweep); late messages for it are then dropped. */

// Pending checkpoint writes, per app (see Checkpoint below).
type pending_checkpoint = {
  timer: Js_of_ocaml.Dom_html.timeout_id,
  /* When the first still-unsaved transition happened. */
  first: float,
};
let pending_checkpoints: Stdlib.Hashtbl.t(Id.t, pending_checkpoint) =
  Stdlib.Hashtbl.create(4);

let cancel_checkpoint = (id: Id.t): unit =>
  switch (Stdlib.Hashtbl.find_opt(pending_checkpoints, id)) {
  | Some({timer, _}) =>
    Js_of_ocaml.Dom_html.window##clearTimeout(timer);
    Stdlib.Hashtbl.remove(pending_checkpoints, id);
  | None => ()
  };

module Live = {
  type entry = {
    /* Syntax-commit mode: the projected expression, as of the latest render
       or (newer) the latest commit not yet rendered. */
    exp: option(DHExp.t),
    set_syntax: DHExp.t => Ui_effect.t(unit),
    /* State-commit mode: the checkpoint the projector model carries, and how
       to replace it (quietly: a checkpoint is not an edit). */
    checkpoint: option(string),
    save_checkpoint: option(string) => Ui_effect.t(unit),
  };

  let table: Stdlib.Hashtbl.t(Id.t, entry) = Stdlib.Hashtbl.create(8);

  let register = (id: Id.t, entry: entry): unit =>
    Stdlib.Hashtbl.replace(table, id, entry);

  let lookup = (id: Id.t): option(entry) =>
    Stdlib.Hashtbl.find_opt(table, id);

  let update = (id: Id.t, f: entry => entry): unit =>
    switch (lookup(id)) {
    | Some(entry) => register(id, f(entry))
    | None => ()
    };

  /* The projector is gone (or off screen): drop it and anything pending. */
  let forget = (id: Id.t): unit => {
    Stdlib.Hashtbl.remove(table, id);
    cancel_checkpoint(id);
  };
};

/* === Syntax commit ===
 * Evaluate msg(exp) and splice the result back. A (Html, Cmd) result also
 * runs the Cmd; msgs the Cmd produces later (Delay, Random) are resolved
 * against the projector as it is when they arrive (`deferred_msg`). */
let rec commit_syntax_msg =
        (id: Id.t, entry: Live.entry, msg: DHExp.t): Ui_effect.t(unit) =>
  switch (entry.exp) {
  /* Syntax commit needs an expression to transform; without one there is
     nothing to apply the msg to. */
  | None => Ui_effect.Ignore
  | Some(exp) =>
    switch (MvuShape.safe_evaluate(Exp.ap(Forward, msg, exp))) {
    | Error(err) =>
      prerr_endline("HTMLProj: msg eval error: " ++ err);
      Ui_effect.Ignore;
    | Ok(result) =>
      let (new_exp, cmd) = MvuShape.split_update_result(result);
      /* Record the commit right away, so a msg handled before the next
         render composes with it instead of overwriting it. */
      Live.update(id, e =>
        {
          ...e,
          exp: Some(new_exp),
        }
      );
      let cmd_ctx: CmdRunner.context = {inject: deferred_msg(id)};
      Ui_effect.Many([
        entry.set_syntax(new_exp),
        CmdRunner.run(cmd_ctx, cmd),
      ]);
    }
  }
/* A msg arriving after the render that scheduled it. Dropped if the
   projector has been removed. */
and deferred_msg = (id: Id.t, msg: DHExp.t): Ui_effect.t(unit) =>
  switch (Live.lookup(id)) {
  | None => Ui_effect.Ignore
  | Some(entry) => commit_syntax_msg(id, entry, msg)
  };

/* === Checkpoints ===
 * A state-commit app's model is persisted into the projector model, debounced
 * per app: written once the app has been idle `idle_ms`, but at least every
 * `max_wait_ms` while transitions keep coming (a ticking app is never idle).
 * Scheduled on every successful transition, whatever sent the msg (see
 * AppStore.dispatch's on_transition). */
module Checkpoint = {
  let idle_ms = 2000.0;
  let max_wait_ms = 10000.0;

  /* How long to wait, at `now`, when the oldest unsaved transition happened
     at `first`. */
  let delay = (~now: float, ~first: float): float =>
    Float.max(0.0, Float.min(idle_ms, first +. max_wait_ms -. now));

  /* Write the app's current checkpoint into its projector, if it changed.
     Nothing to write into once the projector is gone. */
  let flush = (id: Id.t): unit => {
    Stdlib.Hashtbl.remove(pending_checkpoints, id);
    switch (Live.lookup(id)) {
    | None => ()
    | Some(entry) =>
      let checkpoint = AppBridge.checkpoint^(id);
      if (!Option.equal(String.equal, checkpoint, entry.checkpoint)) {
        Live.update(id, e =>
          {
            ...e,
            checkpoint,
          }
        );
        Bonsai.Effect.Expert.handle(entry.save_checkpoint(checkpoint));
      };
    };
  };

  let schedule = (id: Id.t): unit => {
    let now = JsUtil.timestamp();
    let first =
      switch (Stdlib.Hashtbl.find_opt(pending_checkpoints, id)) {
      | Some(pending) =>
        Js_of_ocaml.Dom_html.window##clearTimeout(pending.timer);
        pending.first;
      | None => now
      };
    let timer =
      Js_of_ocaml.Dom_html.window##setTimeout(
        Js_of_ocaml.Js.wrap_callback(() => flush(id)),
        delay(~now, ~first),
      );
    Stdlib.Hashtbl.replace(
      pending_checkpoints,
      id,
      {
        timer,
        first,
      },
    );
  };
};

/* The live value of the projected syntax, if the probe has recorded one.
 * Sample-selection rule: the latest sample by `seq`. For an app or an HTML
 * value that's the value produced by the most recent evaluation of this
 * expression — and the only sample at all, for the common case of an
 * expression evaluated once per run. */
let live_value = (info: ProjectorBase.info): option(DHExp.t) =>
  switch (info.dynamics) {
  | None => None
  | Some({samples, _}) =>
    List.fold(samples, ~init=None, ~f=(acc, s: Sample.t) =>
      switch (acc) {
      | Some(best: Sample.t) when best.seq >= s.seq => acc
      | _ => Some(s)
      }
    )
    |> Option.map(~f=(s: Sample.t) => MvuShape.strip_wrappers(s.value))
  };

module M: Projector = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type ui_state = {
    cols: int,
    rows: int,
  };

  let default_ui: ui_state = {
    cols: 40,
    rows: 12,
  };

  // Shadow derived deserializers to handle migration from old format
  let ui_state_of_sexp = sexp =>
    try(ui_state_of_sexp(sexp)) {
    | _ => default_ui
    };
  let ui_state_of_yojson = json =>
    try(ui_state_of_yojson(json)) {
    | _ => default_ui
    };

  [@deriving (show({with_path: false}), sexp, yojson)]
  /* GUI state only. The projected expression is NOT kept here: it already
     lives in the projector's syntax, and a copy would go stale (nothing
     updates it) and would embed ids, which stops the projector round-tripping
     through text. */
  type model = {
    ui: ui_state,
    /* State-commit mode only: the app model, serialized, when it is
       checkpointable (MvuShape.is_checkpointable). Defaulted so models
       persisted before checkpoints existed still load. */
    [@sexp.default None] [@yojson.default None]
    checkpoint: option(string),
  };

  [@deriving (show({with_path: false}), sexp, yojson)]
  type action =
    | SetDimensions(int, int)
    | ResetSize
    | SetCheckpoint(option(string));

  /* Permissive and syntactic: accept bare HTML, plus anything that could
     evaluate to an app. `view` has the live value and makes the call. */
  let init = (any: Any.t) => {
    let accept =
      Some({
        ui: default_ui,
        checkpoint: None,
      });
    switch (any) {
    // HTML constructor applied to arguments: Div(...), Button(...), etc.
    | Exp({term: Ap(_, {term: Constructor(name, _), _}, _), _})
        when MvuShape.is_html_constructor(name) => accept
    // Nullary HTML constructor: Br
    | Exp({term: Constructor("Br", _), _}) => accept
    // A literal 4-tuple, or an expression whose value we can't know yet
    | Exp({term: Tuple([_, _, _, _]), _})
    | Exp({term: Parens({term: Tuple([_, _, _, _]), _}), _})
    | Exp({term: Var(_), _})
    | Exp({term: Ap(_), _}) => accept
    | _ => None
    };
  };

  let focusable = Focusable.non;
  /* Instruments this projector with a probe, so `info.dynamics` carries the
     live value of the syntax it replaces (see live_value). */
  let dynamics = true;
  let elaborate_syntax = false;
  let error = (_, _): option(ProjectorBase.error) => None;

  let placeholder = (m: model, _) =>
    ProjectorCore.Shape.{
      horizontal: m.ui.cols,
      vertical: Block(m.ui.rows - 1),
    };

  let update = (m: model, _, action: action) => {
    switch (action) {
    | SetDimensions(cols, rows) => {
        ...m,
        ui: {
          cols: max(8, cols),
          rows: max(3, rows),
        },
      }
    | ResetSize => {
        ...m,
        ui: default_ui,
      }
    | SetCheckpoint(checkpoint) => {
        ...m,
        checkpoint,
      }
    };
  };

  let view =
      (
        {
          model,
          info,
          parent,
          local,
          local_quiet,
          view_seg,
          status,
          col_width,
          row_height,
          _,
        }:
          View.args(model, action),
      ) => {
    open Virtual_dom.Vdom;

    /* The projector's syntax is the only source for the expression. If it
       won't convert (mid-edit, malformed), there is nothing honest to render
       and the `content` switch below falls through to a message. */
    let current_exp: option(DHExp.t) =
      switch (info.syntax |> info.utility.seg_to_term) {
      | Some(Exp(term)) => Some(term)
      | _ => None
      };

    // Splice a new expression into the underlying syntax
    let set_syntax = (new_exp: DHExp.t) =>
      parent(
        SetSyntax(Exp(new_exp) |> info.utility.term_to_seg(~inline=true)),
      );

    /* This render's view of the projector, for msgs that act later. */
    let live: Live.entry = {
      exp: current_exp,
      set_syntax,
      checkpoint: model.checkpoint,
      save_checkpoint: c => local_quiet(SetCheckpoint(c)),
    };
    Live.register(info.id, live);

    // Commit a msg from this view (a DOM event): evaluate msg(model) and
    // splice the result. Resolved through the registry, so it composes with
    // a commit made since this view rendered; Delay msgs from the Cmd are
    // resolved when they fire (deferred_msg).
    let inject_msg = (msg: DHExp.t): Ui_effect.t(unit) =>
      commit_syntax_msg(
        info.id,
        Live.lookup(info.id) |> Option.value(~default=live),
        msg,
      );

    // Unknown terms fall back to an embedded read-only syntax view
    let view_term = term =>
      Exp(term)
      |> info.utility.term_to_seg(~inline=true)
      |> view_seg(~background=false, Exp);

    let syntax_seed: HazelDOM.t = {
      inject: inject_msg,
      view_term,
      commit: HazelDOM.Syntax,
    };

    let message = (text: string) =>
      Node.div(
        ~attrs=[Attr.classes(["html-proj-message"])],
        [Node.text(text)],
      );

    /* State commit. The store owns the model; we hand it the evaluated app
       (plus any checkpoint to restore from) and render whatever html it
       currently holds. `ensure_app` is a no-op once the entry is current,
       which is what keeps this render-time call cheap. */
    let app_content = (app: DHExp.t) => {
      AppBridge.ensure_app^(info.id, app, model.checkpoint);
      switch (AppBridge.current_html^(info.id)) {
      | None => message("starting app…")
      | Some(html) =>
        /* Checkpoints are scheduled by the store on every transition
           (Checkpoint.schedule), not here: msgs also come from
           subscriptions and cmds. */
        let seed: HazelDOM.t = {
          inject: msg => AppBridge.dispatch^(info.id, msg),
          view_term,
          commit: HazelDOM.State,
        };
        HazelDOM.go(seed, html);
      };
    };

    /* What this projector is showing is decided by the live value: an app
       renders from the store, HTML renders (and edits) the syntax, and
       anything else says so instead of dumping a term. Without a value
       (dynamics off, or not evaluated yet) we fall back to the syntax,
       which is exactly the pre-app behavior for bare HTML. */
    let syntax_is_html =
      switch (current_exp) {
      | Some(exp) => MvuShape.is_html(exp)
      | None => false
      };
    let content =
      switch (live_value(info), current_exp) {
      | (Some(value), _)
          when Option.is_some(MvuShape.detect_app_kind(value)) =>
        app_content(value)
      | (Some(value), _) when !MvuShape.is_html(value) && !syntax_is_html =>
        message("not an HTML value or app")
      | (None, _) when !syntax_is_html => message("no value yet")
      | (_, Some(exp)) => HazelDOM.go(syntax_seed, exp)
      | (_, None) => message("no value yet")
      };

    /* One drag tick: the size is always measured from the anchor, never
       from the previous tick or from the element's current geometry. */
    let resize_move = evt =>
      switch (resize_anchor^) {
      | None => Effect.Ignore
      | Some(anchor) =>
        let (x, y) = client_pos(evt);
        let delta = (d: float, cell: float) =>
          int_of_float(Float.round(d /. cell));
        let cols =
          anchor.axes.horizontal
            ? max(
                8,
                anchor.start_cols
                + delta(x -. anchor.start_x, anchor.col_width),
              )
            : anchor.start_cols;
        let rows =
          anchor.axes.vertical
            ? max(
                3,
                anchor.start_rows
                + delta(y -. anchor.start_y, anchor.row_height),
              )
            : anchor.start_rows;
        if (cols != resize_cols^ || rows != resize_rows^) {
          resize_cols := cols;
          resize_rows := rows;
          if (resize_committed^) {
            local_quiet(SetDimensions(cols, rows));
          } else {
            resize_committed := true;
            local(SetDimensions(cols, rows));
          };
        } else {
          Effect.Ignore;
        };
      };

    /* Ends the gesture, from pointerup or from losing capture. Idempotent:
       releasing capture in pointerup fires lostpointercapture right after. */
    let resize_end = evt =>
      switch (resize_anchor^) {
      | None => Effect.Ignore
      | Some(_) =>
        let target = target_of(evt);
        if (JsUtil.hasPointerCapture(target, evt##.pointerId)) {
          JsUtil.releasePointerCapture(target, evt##.pointerId);
        };
        let committed = resize_committed^;
        let (cols, rows) = (resize_cols^, resize_rows^);
        resize_anchor := None;
        resize_committed := false;
        set_drag_cursor(None);
        /* Settle on the last computed size, in case a move was dropped.
           Quiet, so the gesture stays one undo step. */
        committed ? local_quiet(SetDimensions(cols, rows)) : Effect.Ignore;
      };

    let resize_handle = (~clss: list(string), axes: resize_axes) =>
      Node.div(
        ~attrs=[
          Attr.classes(["html-proj-resize", ...clss]),
          Attr.on_pointerdown(
            (evt: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.pointerEvent)) => {
            let target = target_of(evt);
            JsUtil.setPointerCapture(target, evt##.pointerId);
            let (x, y) = client_pos(evt);
            resize_anchor :=
              Some({
                start_x: x,
                start_y: y,
                start_cols: model.ui.cols,
                start_rows: model.ui.rows,
                axes,
                col_width: Float.max(1.0, col_width),
                row_height: Float.max(1.0, row_height),
              });
            resize_cols := model.ui.cols;
            resize_rows := model.ui.rows;
            resize_committed := false;
            set_drag_cursor(Some(drag_cursor_class(axes)));
            /* Don't let the grab start a text selection in the app below */
            Effect.Prevent_default;
          }),
          on_pointer_prop("onpointermove", resize_move),
          on_pointer_prop("onlostpointercapture", resize_end),
          Attr.on_pointerup(resize_end),
        ],
        [],
      );

    /* Inline, the projector owns both dimensions: right edge, bottom edge,
       and corner. Docked, the panel owns the width, so only the bottom
       edge is grabbable. */
    let inline_placement =
      ProjectorCore.Placement.equal(
        status.placement,
        ProjectorCore.Placement.Inline,
      );
    let handles =
      (
        inline_placement
          ? [
            resize_handle(
              ~clss=["edge-x"],
              {
                horizontal: true,
                vertical: false,
              },
            ),
          ]
          : []
      )
      @ [
        resize_handle(
          ~clss=["edge-y"],
          {
            horizontal: false,
            vertical: true,
          },
        ),
      ]
      @ (
        inline_placement
          ? [
            resize_handle(
              ~clss=["corner"],
              {
                horizontal: true,
                vertical: true,
              },
            ),
          ]
          : []
      );

    /* The handles are siblings of the scrolling wrapper, not children of
       it: inside an `overflow: auto` box they would anchor to the content,
       not to the visible edge, and drift as the app content grew. */
    let wrapped =
      Node.div(~attrs=[Attr.classes(["html-proj-wrapper"])], [content]);
    let frame =
      Node.div(
        ~attrs=[
          Attr.classes(
            ["html-proj-frame", "resizable-y"]
            @ (inline_placement ? ["resizable-x"] : []),
          ),
        ],
        [wrapped, ...handles],
      );

    View.mk(frame);
  };
};
