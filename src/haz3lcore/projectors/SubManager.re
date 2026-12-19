open Language;
open IdTagged.FreshGrammar;
open MvuShape;

// SubManager: Manages subscriptions for Hazel apps
//
// Sub is a sum type defined in BuiltinsADT.re (handlers take event data and
// produce a msg):
//   | SubNone
//   | SubBatch(List(Sub))
//   | OnResize((Int, Int) -> Msg)
//   | OnVisibilityChange(Bool -> Msg)
//   | OnDocumentKeyDown(KeyEvent -> Msg)
//   | OnDocumentKeyUp(KeyEvent -> Msg)
//   | Every(Float, Float -> Msg)
//   | AnimationFrame(Float -> Msg)

type context = {inject: DHExp.t => Ui_effect.t(unit)};

// Lifecycle: subscriptions are RECONCILED, not recreated. Each leaf of the
// Sub value is keyed by its kind and configuration (for Every, the period)
// plus its occurrence index among leaves with that same signature. On every
// model change the new Sub value is matched against the live handles by key:
// a match keeps running (its timer deadline/listener untouched) and just has
// its handler and inject swapped for the fresh ones; unmatched new leaves
// start; unmatched old handles stop. So a fast Every(100.0, ...) ticking the
// model no longer resets a slower Every(1000.0, ...) before it can fire.

// A leaf subscription, by kind and configuration.
[@deriving (show({with_path: false}), eq)]
type leaf =
  | Resize
  | Visibility
  | DocumentKeyDown
  | DocumentKeyUp
  | Every(float)
  | AnimationFrame;

let signature: leaf => string =
  fun
  | Resize => "OnResize"
  | Visibility => "OnVisibilityChange"
  | DocumentKeyDown => "OnDocumentKeyDown"
  | DocumentKeyUp => "OnDocumentKeyUp"
  | Every(ms) => "Every:" ++ Float.to_string(ms)
  | AnimationFrame => "AnimationFrame";

// What a running subscription reads when it fires: swapped in place on
// reconcile, so a kept timer/listener always applies the current handler.
type live = {
  handler: ref(DHExp.t),
  ctx: ref(context),
};

// Starts a leaf, returning the function that stops it. The real one touches
// the DOM; tests pass their own.
type starter = (leaf, live, unit) => unit;

type sub_handle = {
  key: string,
  leaf,
  live,
  alive: ref(bool),
  stop: unit => unit,
};

type active_subs = list(sub_handle);

// Apply a handler to event data, producing a msg dispatched via ctx.inject.
// Error boundary: on handler-eval error, log and dispatch nothing.
let apply_handler = (ctx: context, handler: DHExp.t, args: list(DHExp.t)) => {
  let result =
    switch (args) {
    | [] => Ok(handler) // handler IS the msg (no event data)
    | [single] => safe_evaluate(Exp.ap(Forward, handler, single))
    | _ => safe_evaluate(Exp.ap(Forward, handler, Exp.tuple(args)))
    };
  switch (result) {
  | Ok(msg) => Bonsai.Effect.Expert.handle(ctx.inject(msg))
  | Error(err) =>
    Js_of_ocaml.Firebug.console##error(
      Js_of_ocaml.Js.string("Subscription handler error: " ++ err),
    )
  };
};

// Fire a live subscription with its CURRENT handler and context.
let fire = (live: live, args: list(DHExp.t)) =>
  apply_handler(live.ctx^, live.handler^, args);

// Build a KeyEvent value (labeled tuple, see BuiltinsADT.Event.key)
// from a JS keyboard event
let key_event_of_js = evt => {
  open Js_of_ocaml;
  let get_key = evt =>
    Js.to_string(Js.Optdef.get(evt##.key, () => Js.string("")));
  let get_code = evt =>
    Js.to_string(Js.Optdef.get(evt##.code, () => Js.string("")));
  Exp.tuple([
    field("key", Exp.string(get_key(evt))),
    field("code", Exp.string(get_code(evt))),
    field("ctrl", Exp.bool(Js.to_bool(evt##.ctrlKey))),
    field("shift", Exp.bool(Js.to_bool(evt##.shiftKey))),
    field("alt", Exp.bool(Js.to_bool(evt##.altKey))),
    field("meta", Exp.bool(Js.to_bool(evt##.metaKey))),
  ]);
};

// The leaves of a Sub value, in order, each with its (unevaluated) handler.
let rec leaves = (sub: DHExp.t): list((leaf, DHExp.t)) =>
  switch (of_constructor_raw(sub)) {
  | None =>
    prerr_endline("SubManager: not a Sub constructor");
    [];
  | Some(("SubNone", _)) => []
  | Some(("SubBatch", body)) =>
    switch (of_list(body)) {
    | Some(subs) => List.concat_map(~f=leaves, subs)
    | None => []
    }
  | Some(("OnResize", handler)) => [(Resize, handler)]
  | Some(("OnVisibilityChange", handler)) => [(Visibility, handler)]
  | Some(("OnDocumentKeyDown", handler)) => [(DocumentKeyDown, handler)]
  | Some(("OnDocumentKeyUp", handler)) => [(DocumentKeyUp, handler)]
  | Some(("Every", body)) =>
    switch (of_tuple(body)) {
    | Some([ms_exp, handler]) =>
      switch (of_float(ms_exp)) {
      | Some(ms) => [(Every(ms), handler)]
      | None => []
      }
    | _ => []
    }
  | Some(("AnimationFrame", handler)) => [(AnimationFrame, handler)]
  | Some((name, _)) =>
    prerr_endline("SubManager: unknown subscription: " ++ name);
    [];
  };

// Key each leaf by signature + occurrence index among same-signature leaves,
// so two identical Every(1000.0, ...) leaves are told apart by position.
let keyed = (leaves: list((leaf, DHExp.t))): list((string, leaf, DHExp.t)) => {
  let seen: Stdlib.Hashtbl.t(string, int) = Stdlib.Hashtbl.create(8);
  List.map(
    ~f=
      ((leaf, handler)) => {
        let sig_ = signature(leaf);
        let n =
          Stdlib.Hashtbl.find_opt(seen, sig_) |> Option.value(~default=0);
        Stdlib.Hashtbl.replace(seen, sig_, n + 1);
        (sig_ ++ "#" ++ string_of_int(n), leaf, handler);
      },
    leaves,
  );
};

let listen = (target, event: string, ~capture: bool, f) => {
  open Js_of_ocaml;
  let listener =
    Dom.addEventListener(
      target,
      Dom.Event.make(event),
      Dom.handler(evt => {
        f(evt);
        Js._true;
      }),
      Js.bool(capture),
    );
  () => Dom.removeEventListener(listener);
};

// The real starter: attach the DOM listener / timer for one leaf.
let start_leaf: starter =
  (leaf, live) =>
    Js_of_ocaml.(
      switch (leaf) {
      | Resize =>
        listen(Dom_html.window, "resize", ~capture=false, _ =>
          fire(
            live,
            [
              Exp.int(Dom_html.window##.innerWidth),
              Exp.int(Dom_html.window##.innerHeight),
            ],
          )
        )
      | Visibility =>
        listen(
          Dom_html.document,
          "visibilitychange",
          ~capture=false,
          _ => {
            let visible = Dom_html.document##.hidden |> Js.to_bool |> (!);
            fire(live, [Exp.bool(visible)]);
          },
        )
      // Capture phase, so these fire before Hazel's editor handlers
      | DocumentKeyDown =>
        listen(Dom_html.document, "keydown", ~capture=true, evt =>
          fire(live, [key_event_of_js(evt)])
        )
      | DocumentKeyUp =>
        listen(Dom_html.document, "keyup", ~capture=true, evt =>
          fire(live, [key_event_of_js(evt)])
        )
      | Every(ms) =>
        let interval_id =
          Dom_html.window##setInterval(
            Js.wrap_callback(() => {
              let perf = Js.Unsafe.coerce(Dom_html.window)##.performance;
              let timestamp = Js.to_float(perf##now());
              fire(live, [Exp.float(timestamp)]);
            }),
            ms,
          );
        (() => Dom_html.window##clearInterval(interval_id));
      | AnimationFrame =>
        // Recursive animation frame loop, stopped via the running flag
        let running = ref(true);
        let rec request_frame = () =>
          if (running^) {
            let _ =
              Dom_html.window##requestAnimationFrame(
                Js.wrap_callback(timestamp =>
                  if (running^) {
                    fire(live, [Exp.float(Js.to_float(timestamp))]);
                    request_frame();
                  }
                ),
              );
            ();
          };
        request_frame();
        (() => running := false);
      }
    );

// Stop a handle (idempotent).
let dispose = (h: sub_handle): unit =>
  if (h.alive^) {
    h.alive := false;
    h.stop();
  };

// Stop all handles.
let cleanup = (handles: active_subs): unit => List.iter(~f=dispose, handles);

// Bring `old` in line with `sub` (see Lifecycle above). Returns the handles
// now live, in leaf order. Handles already stopped are never reused.
let reconcile =
    (~start: starter=start_leaf, ctx: context, old: active_subs, sub: DHExp.t)
    : active_subs => {
  let available: Stdlib.Hashtbl.t(string, sub_handle) =
    Stdlib.Hashtbl.create(8);
  List.iter(
    ~f=
      h =>
        if (h.alive^) {
          Stdlib.Hashtbl.replace(available, h.key, h);
        },
    old,
  );
  let handles =
    List.map(
      ~f=
        ((key, leaf, handler)) =>
          switch (Stdlib.Hashtbl.find_opt(available, key)) {
          | Some(h) =>
            Stdlib.Hashtbl.remove(available, key);
            h.live.handler := handler;
            h.live.ctx := ctx;
            h;
          | None =>
            let live = {
              handler: ref(handler),
              ctx: ref(ctx),
            };
            let stop = start(leaf, live);
            {
              key,
              leaf,
              live,
              alive: ref(true),
              stop,
            };
          },
      keyed(leaves(sub)),
    );
  Stdlib.Hashtbl.iter((_, h) => dispose(h), available);
  handles;
};

// Subscribe from scratch.
let subscribe = (~start: starter=start_leaf, ctx: context, sub: DHExp.t) =>
  reconcile(~start, ctx, [], sub);
