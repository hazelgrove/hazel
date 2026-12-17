open Virtual_dom.Vdom;
open Util;
open Language;
open IdTagged.FreshGrammar;
open MvuShape;

/* Where a dispatched msg is committed:
 * - State: the web-side AppStore evaluates update(model, msg) and stores
 *   the new model.
 * - Syntax: the inline projector (HTMLProj) evaluates msg(model) and
 *   splices the result back into the document. A msg is an Html -> Html
 *   transform: self-modifying = Elm with update = apply. */
[@deriving (show({with_path: false}), sexp, yojson)]
type commit =
  | State
  | Syntax;

/* How an event's msg relates to the commit target. Mouse down/move are
   Transient: they preview the next model locally (the livelit renders it
   optimistically) without committing, so a drag is one commit — issued by
   the gesture-ending event (mouse up, click, ...), which is Commit like
   every other event. State-commit targets (apps) treat both alike. */
[@deriving (show({with_path: false}), sexp, yojson)]
type gesture =
  | Transient
  | Commit;

[@deriving (show({with_path: false}), sexp, yojson)]
type t = {
  inject: (gesture, DHExp.t) => Ui_effect.t(unit),
  view_term: DHExp.t => Node.t,
  /* Resolve a splice by the id a SpliceRef carries, rendering it as a
     live sub-editor. By id rather than by position: the ref now comes
     from the model, which is where Figure 3 puts it, so a view names the
     splice it means instead of counting. None when no splice of the host
     has that id -- a stale or forged ref, or a host with no splices at
     all, which is every projector but a livelit today. */
  splice_view: string => option(Node.t),
  commit,
};

let render_style_attr = (d: DHExp.t): option(string) =>
  switch (of_pair(d)) {
  | Some((name, value)) => Some(name ++ ": " ++ value)
  | _ => None
  };

let render_styles = styles =>
  styles
  |> List.filter_map(render_style_attr)
  |> String.concat(";")
  |> Attr.create("style");

// === Event handlers ===
//
// One dispatch path: a handler's job is always to produce a msg, which is
// handed to mvu.inject; the commit target decides what committing means
// (see `commit` above).

let dispatch = (mvu: t, ~gesture=Commit, msg: DHExp.t): Ui_effect.t(unit) =>
  Effect.Many([Effect.Stop_propagation, mvu.inject(gesture, msg)]);

// Syntax-commit msg for a payload event: fun m -> handler((m, payload)).
// The already-evaluated handler closure and payload value are embedded
// directly in the constructed term (the evaluator handles embedded
// Closures); the commit side applies the msg to the current model.
let payload_transform = (handler: DHExp.t, payload: DHExp.t): DHExp.t =>
  Exp.fn(
    Pat.var("m"),
    Exp.ap(Forward, handler, Exp.tuple([Exp.var("m"), payload])),
    None,
    None,
  );

// Simple event: the handler IS the msg (in Syntax mode: an Html -> Html
// transform).
let on_ = (mvu: t, handler, _evt) => dispatch(mvu, handler);

// Payload event.
// State: handler is payload -> msg; evaluate it now. On error, dispatch
//   nothing (never commit garbage).
// Syntax: handler is (Html, payload) -> Html; the msg is the transform
//   fun m -> handler((m, payload)), applied at commit time.
let on_payload =
    (mvu: t, ~gesture=Commit, what: string, handler, payload: DHExp.t) =>
  switch (mvu.commit) {
  | Syntax => dispatch(mvu, ~gesture, payload_transform(handler, payload))
  | State =>
    switch (safe_evaluate(Exp.ap(Forward, handler, payload))) {
    | Ok(msg) => dispatch(mvu, ~gesture, msg)
    | Error(err) =>
      prerr_endline("HazelDOM: " ++ what ++ " handler error: " ++ err);
      Effect.Ignore;
    }
  };

let on_input = (mvu: t, ~gesture=Commit, handler, _evt, arg) =>
  on_payload(mvu, ~gesture, "input", handler, Exp.string(arg));

/* MouseEvent value (labeled tuple, see BuiltinsADT.Event.mouse); also
   HazelJitDOM's, which carries it into a compiled handler (^ticket(714)) */
let mouse_event_value = evt =>
  Exp.tuple([
    field("x", Exp.float(float_of_int(evt##.clientX))),
    field("y", Exp.float(float_of_int(evt##.clientY))),
    field("button", Exp.int(evt##.button)),
    field("ctrl", Exp.bool(Js_of_ocaml.Js.to_bool(evt##.ctrlKey))),
    field("shift", Exp.bool(Js_of_ocaml.Js.to_bool(evt##.shiftKey))),
    field("alt", Exp.bool(Js_of_ocaml.Js.to_bool(evt##.altKey))),
    field("meta", Exp.bool(Js_of_ocaml.Js.to_bool(evt##.metaKey))),
    /* Not in js_of_ocaml's event class type, so read unsafely -- the
       same way JsUtil reaches performance.now(). Both clocks share
       that origin, so handled - occurred is the queue delay. */
    field(
      "occurred",
      Exp.float(Js_of_ocaml.Js.Unsafe.coerce(evt)##.timeStamp),
    ),
    field("handled", Exp.float(JsUtil.precise_timestamp())),
  ]);
let on_mouse = (mvu: t, ~gesture=Commit, handler, evt) =>
  on_payload(mvu, ~gesture, "mouse", handler, mouse_event_value(evt));

/* Pointer position relative to the element the handler is attached to, as
   an (x, y) int pair — what a widget needs to interpret events on its own
   surface (clientX/clientY in MouseEvent can't be, since Hazel code can't
   learn the element's origin). Measured against currentTarget's rect, not
   offsetX/offsetY: offset coords are target-relative, so they jump when the
   pointer passes over a child element mid-gesture. */
let relative_xy = evt =>
  switch (Js_of_ocaml.Js.Opt.to_option(evt##.currentTarget)) {
  | Some(el) =>
    let rect = el##getBoundingClientRect;
    (
      float_of_int(evt##.clientX) -. rect##.left,
      float_of_int(evt##.clientY) -. rect##.top,
    );
  | None => (float_of_int(evt##.offsetX), float_of_int(evt##.offsetY))
  };

let px = (f: float): DHExp.t => Exp.int(int_of_float(Float.round(f)));

let relative_pos = (evt): DHExp.t => {
  let (x, y) = relative_xy(evt);
  Exp.tuple([px(x), px(y)]);
};

let on_mouse_at = (mvu: t, ~gesture=Commit, what: string, handler, evt) =>
  on_payload(mvu, ~gesture, what, handler, relative_pos(evt));

/* Capturing on pointerdown keeps move/up events flowing to this element
   when a drag leaves it mid-gesture (Chrome retargets the compatibility
   mouse events with the captured pointer; same pattern as ProbeProj).
   Effect.Ignore — a re-render here would lose the capture. */
let capture_on_pointerdown =
  Attr.on_pointerdown(evt => {
    switch (Js_of_ocaml.Js.Opt.to_option(evt##.currentTarget)) {
    | Some(el) => JsUtil.setPointerCapture(el, evt##.pointerId)
    | None => ()
    };
    Effect.Ignore;
  });

/* Wheel payload: (x, y, dx, dy) — element-relative position plus scroll
   deltas. Default is prevented so a zoom/pan surface doesn't also scroll
   the page. */
let wheel_value = evt => {
  let (x, y) = relative_xy(evt);
  Exp.tuple([
    px(x),
    px(y),
    Exp.float(evt##.deltaX),
    Exp.float(evt##.deltaY),
  ]);
};
let on_wheel_at = (mvu: t, handler, evt) =>
  Effect.Many([
    Effect.Prevent_default,
    on_payload(mvu, "wheel-at", handler, wheel_value(evt)),
  ]);

let on_key = (mvu: t, handler, evt) =>
  on_payload(mvu, "keyboard", handler, SubManager.key_event_of_js(evt));

// === Attribute rendering ===

let render_attr = (mvu: t, d: DHExp.t): Attr.t => {
  let attr_err = (d: DHExp.t) => {
    let name =
      switch (of_constructor(d)) {
      | Some((name, _)) => name
      | None => "<not a constructor>"
      };
    prerr_endline("HazelDOM: unrecognized attribute: " ++ name);
    Attr.empty;
  };
  /* closed, not stripped: handler funs keep their captured bindings */
  switch (of_constructor_closed(d)) {
  | Some(x) =>
    switch (x) {
    // === Identity ===
    | ("Id", body) =>
      switch (of_string(body)) {
      | Some(s) => Attr.id(s)
      | None => attr_err(d)
      }
    | ("Class", body) =>
      switch (of_string(body)) {
      | Some(s) => Attr.class_(s)
      | None => attr_err(d)
      }
    | ("Classes", body) =>
      switch (of_string_list(body)) {
      | Some(ss) => Attr.classes(ss)
      | None => attr_err(d)
      }

    // === Common properties ===
    | ("Disabled", body) =>
      switch (of_bool(body)) {
      | Some(true) => Attr.disabled
      | Some(false) => Attr.empty
      | None => attr_err(d)
      }
    | ("Placeholder", body) =>
      switch (of_string(body)) {
      | Some(s) => Attr.placeholder(s)
      | None => attr_err(d)
      }
    | ("Value", body) =>
      switch (of_string(body)) {
      /* Both the attribute and the property: once a user has typed into an
         input, the browser stops mirroring the attribute into the displayed
         value, so an attribute-only update cannot clear or reset the field.
         An MVU app that empties `Value` after a submit needs the property. */
      | Some(s) => Attr.many([Attr.value(s), Attr.value_prop(s)])
      | None => attr_err(d)
      }
    | ("Checked", body) =>
      switch (of_bool(body)) {
      | Some(true) => Attr.checked
      | Some(false) => Attr.empty
      | None => attr_err(d)
      }
    | ("Selected", body) =>
      switch (of_bool(body)) {
      | Some(true) => Attr.create("selected", "selected")
      | Some(false) => Attr.empty
      | None => attr_err(d)
      }
    | ("ReadOnly", body) =>
      switch (of_bool(body)) {
      | Some(true) => Attr.create("readonly", "readonly")
      | Some(false) => Attr.empty
      | None => attr_err(d)
      }
    | ("Required", body) =>
      switch (of_bool(body)) {
      | Some(true) => Attr.create("required", "required")
      | Some(false) => Attr.empty
      | None => attr_err(d)
      }
    | ("AutoFocus", body) =>
      switch (of_bool(body)) {
      | Some(true) => Attr.autofocus(true)
      | Some(false) => Attr.empty
      | None => attr_err(d)
      }

    // === Links/media ===
    | ("Href", body) =>
      switch (of_string(body)) {
      | Some(s) => Attr.href(s)
      | None => attr_err(d)
      }
    | ("Src", body) =>
      switch (of_string(body)) {
      | Some(s) => Attr.create("src", s)
      | None => attr_err(d)
      }
    | ("Alt", body) =>
      switch (of_string(body)) {
      | Some(s) => Attr.create("alt", s)
      | None => attr_err(d)
      }
    | ("Title", body) =>
      switch (of_string(body)) {
      | Some(s) => Attr.title(s)
      | None => attr_err(d)
      }
    | ("Target", body) =>
      switch (of_string(body)) {
      | Some(s) => Attr.create("target", s)
      | None => attr_err(d)
      }

    // === Input specifics ===
    | ("Type", body) =>
      switch (of_string(body)) {
      | Some(s) => Attr.type_(s)
      | None => attr_err(d)
      }
    | ("Name", body) =>
      switch (of_string(body)) {
      | Some(s) => Attr.name(s)
      | None => attr_err(d)
      }
    | ("Min", body) =>
      switch (of_string(body)) {
      | Some(s) => Attr.create("min", s)
      | None => attr_err(d)
      }
    | ("Max", body) =>
      switch (of_string(body)) {
      | Some(s) => Attr.create("max", s)
      | None => attr_err(d)
      }
    | ("Step", body) =>
      switch (of_string(body)) {
      | Some(s) => Attr.create("step", s)
      | None => attr_err(d)
      }
    | ("MaxLength", body) =>
      switch (of_int(body)) {
      | Some(n) => Attr.create("maxlength", string_of_int(n))
      | None => attr_err(d)
      }
    | ("Pattern", body) =>
      switch (of_string(body)) {
      | Some(s) => Attr.create("pattern", s)
      | None => attr_err(d)
      }

    // === Layout ===
    | ("Width", body) =>
      switch (of_string(body)) {
      | Some(s) => Attr.create("width", s)
      | None => attr_err(d)
      }
    | ("Height", body) =>
      switch (of_string(body)) {
      | Some(s) => Attr.create("height", s)
      | None => attr_err(d)
      }
    | ("ColSpan", body) =>
      switch (of_int(body)) {
      | Some(n) => Attr.create("colspan", string_of_int(n))
      | None => attr_err(d)
      }
    | ("RowSpan", body) =>
      switch (of_int(body)) {
      | Some(n) => Attr.create("rowspan", string_of_int(n))
      | None => attr_err(d)
      }

    // === Styling ===
    | ("Style", {term: ListLit(styles), _}) => render_styles(styles)

    // === Data attributes ===
    | ("Data", p) =>
      switch (of_pair(p)) {
      | Some((name, value)) => Attr.create("data-" ++ name, value)
      | None => attr_err(d)
      }

    // === Simple event handlers: the handler IS the msg ===
    | ("OnClick", handler) => Attr.on_click(on_(mvu, handler))
    | ("OnDoubleClick", handler) => Attr.on_double_click(on_(mvu, handler))
    | ("OnMouseEnter", handler) => Attr.on_mouseenter(on_(mvu, handler))
    | ("OnMouseLeave", handler) => Attr.on_mouseleave(on_(mvu, handler))
    | ("OnFocus", handler) => Attr.on_focus(_ => on_(mvu, handler, ()))
    | ("OnBlur", handler) => Attr.on_blur(_ => on_(mvu, handler, ()))
    // Prevent the browser's default form submission (page reload)
    | ("OnSubmit", handler) =>
      Attr.on_submit(evt =>
        Effect.Many([Effect.Prevent_default, on_(mvu, handler, evt)])
      )

    // === Mouse event handlers (payload: MouseEvent) ===
    // Down/move are Transient (live preview, no commit); up commits.
    | ("OnMouseDown", handler) =>
      Attr.many([
        capture_on_pointerdown,
        Attr.on_mousedown(on_mouse(mvu, ~gesture=Transient, handler)),
      ])
    | ("OnMouseUp", handler) => Attr.on_mouseup(on_mouse(mvu, handler))
    | ("OnMouseMove", handler) =>
      Attr.on_mousemove(on_mouse(mvu, ~gesture=Transient, handler))

    // === Element-relative mouse handlers (payload: (x, y) px int pair) ===
    | ("OnClickAt", handler) =>
      Attr.on_click(on_mouse_at(mvu, "click-at", handler))
    | ("OnMouseDownAt", handler) =>
      Attr.many([
        capture_on_pointerdown,
        Attr.on_mousedown(
          on_mouse_at(mvu, ~gesture=Transient, "mousedown-at", handler),
        ),
      ])
    | ("OnMouseMoveAt", handler) =>
      Attr.on_mousemove(
        on_mouse_at(mvu, ~gesture=Transient, "mousemove-at", handler),
      )
    | ("OnMouseUpAt", handler) =>
      Attr.on_mouseup(on_mouse_at(mvu, "mouseup-at", handler))
    | ("OnWheelAt", handler) => Attr.on_wheel(on_wheel_at(mvu, handler))

    // === Keyboard event handlers (payload: KeyEvent) ===
    | ("OnKeyDown", handler) =>
      Attr.on_keydown(evt =>
        SubManager.scrolls_page(evt)
          ? Effect.Many([Effect.Prevent_default, on_key(mvu, handler, evt)])
          : on_key(mvu, handler, evt)
      )
    | ("OnKeyUp", handler) => Attr.on_keyup(on_key(mvu, handler))
    | ("OnKeyPress", handler) => Attr.on_keypress(on_key(mvu, handler))

    // === Input event handlers (payload: String) ===
    /* For livelits (State commit), input streams are gestures: each
       input event previews (Transient) and the browser's once-on-release
       change event commits the composed value (the dirty-flush path
       accepts the no-op update). Apps (Syntax commit) have no transient
       tier — they keep plain per-event dispatch, and no change handler
       is added (it would double-fire the final action). */
    | ("OnInput", handler) =>
      switch (mvu.commit) {
      | State =>
        Attr.many([
          Attr.on_input(on_input(mvu, ~gesture=Transient, handler)),
          Attr.on_change(on_input(mvu, handler)),
        ])
      | Syntax => Attr.on_input(on_input(mvu, handler))
      }
    | ("OnChange", handler) => Attr.on_change(on_input(mvu, handler))

    // (^ticket(998)) a <hazel-canvas>'s display list, its `ops` property
    | ("OpsRevChunks", {term: ListLit(cs), _}) =>
      /* chunks, newest first, each newest first: flattened, then reversed */
      let nums =
        List.concat_map(
          (c: DHExp.t) =>
            switch (c.term) {
            | ListLit(xs) =>
              List.filter_map(
                (x: DHExp.t) =>
                  switch (x.term) {
                  | Atom(Float(f)) => Some(f)
                  | Atom(Int(n)) => Some(Bigint.to_float(n))
                  | _ => None
                  },
                xs,
              )
            | _ => []
            },
          cs,
        )
        |> List.rev;
      let arr =
        Js_of_ocaml.Js.array(
          Array.map(
            f =>
              Js_of_ocaml.Js.Unsafe.inject(
                Js_of_ocaml.Js.number_of_float(f),
              ),
            Array.of_list(nums),
          ),
        );
      Attr.property(
        "ops",
        Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.wrap_callback(() => arr)),
      );
    | (("Ops" | "OpsRev") as nm, {term: ListLit(xs), _}) =>
      let nums =
        List.filter_map(
          (x: DHExp.t) =>
            switch (x.term) {
            | Atom(Float(f)) => Some(f)
            | Atom(Int(n)) => Some(Bigint.to_float(n))
            | _ => None
            },
          xs,
        );
      /* as a function returning the array (see HazelJitDOM's Ops) */
      let nums = nm == "OpsRev" ? List.rev(nums) : nums;
      /* by arrays, not List.map: a layer is about 100,000 numbers */
      let arr =
        Js_of_ocaml.Js.array(
          Array.map(
            f =>
              Js_of_ocaml.Js.Unsafe.inject(
                Js_of_ocaml.Js.number_of_float(f),
              ),
            Array.of_list(nums),
          ),
        );
      Attr.property(
        "ops",
        Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.wrap_callback(() => arr)),
      );
    // === Generic attributes (escape hatches) ===
    | ("Create", p) =>
      switch (of_pair(p)) {
      | Some((k, v)) => Attr.create(k, v)
      | None => attr_err(d)
      }
    | ("BoolAttr", p) =>
      switch (of_string_bool_pair(p)) {
      | Some((k, true)) => Attr.create(k, k)
      | Some((_, false)) => Attr.empty
      | None => attr_err(d)
      }

    | _ => attr_err(d)
    }
  | None => attr_err(d)
  };
};

/* What to draw where an Html node is not well formed -- which, for a
   livelit whose view computes from a splice, mostly means the splice does
   not reduce yet: a hole in a bound, a name not in scope, a type error.

   Dumping the term is right when you are debugging a view and wrong when
   someone is using the widget: `Html.text(" = " ++ string_of_int(at(m)))`
   renders as its own unreduced source, which swamps the widget and reads
   as corruption. Eliding shows a hole instead, which is what an
   expression with no value actually is. The class is there so a host can
   mark it; the hole itself carries the meaning. */
let of_error = (elide_errors: bool, mvu: t, d: DHExp.t): Node.t =>
  elide_errors
    ? Node.span(
        ~attrs=[Attr.classes(["mvu-indet"])],
        [mvu.view_term(Exp.empty_hole())],
      )
    : mvu.view_term(d);

/* Tags a generic Node(tag, attrs, children) creates in the SVG namespace.
   createElement on these yields an inert HTMLUnknownElement that renders
   nothing; createElementNS is required. Ambiguous names shared with HTML
   (a, script, style) are deliberately absent and stay HTML. */
let svg_tags = [
  "svg",
  "g",
  "defs",
  "symbol",
  "use",
  "circle",
  "ellipse",
  "rect",
  "line",
  "polyline",
  "polygon",
  "path",
  "text",
  "tspan",
  "textPath",
  "image",
  "marker",
  "pattern",
  "mask",
  "clipPath",
  "linearGradient",
  "radialGradient",
  "stop",
  "filter",
  "feBlend",
  "feColorMatrix",
  "feComposite",
  "feDropShadow",
  "feFlood",
  "feGaussianBlur",
  "feMerge",
  "feMergeNode",
  "feMorphology",
  "feOffset",
  "feTurbulence",
  "foreignObject",
  "desc",
  "title",
  "animate",
  "animateMotion",
  "animateTransform",
];

let is_svg_tag = (tag: string): bool => List.mem(tag, svg_tags);

let rec render_elem = (~elide_errors=false, mvu: t, d: DHExp.t): Node.t =>
  switch (of_constructor(d)) {
  | Some(x) =>
    switch (x) {
    // === Text content ===
    | ("Text", body)
        when {
          switch (body.term) {
          | Atom(String(_)) => false
          | _ => true
          };
        } =>
      of_error(elide_errors, mvu, d)
    | ("Text", {term: Atom(String(str)), _}) => Node.text(str)

    // === Primitive value display ===
    | ("Bool", {term: Atom(Bool(b)), _}) => Node.text(string_of_bool(b))
    | ("Int", {term: Atom(Int(n)), _}) =>
      switch (Bigint.to_int(n)) {
      | Some(n) => Node.text(string_of_int(n))
      | None => of_error(elide_errors, mvu, d)
      }
    | ("Float", {term: Atom(Float(f)), _}) =>
      Node.text(string_of_float(f))

    // === Utility elements ===
    | ("Br", _) => Node.br()
    | ("Hr", body) =>
      let (attrs, _) = attrs_only(mvu, body);
      Node.hr(~attrs, ());

    // === Splice: a hole in the widget holding the CLIENT's code ===
    /* `Html.splice(n)` places the host projector's nth splice here, as a
       live sub-editor. The content is the client's own expression, typed
       in the client's scope (splices are transparent to statics), and is
       edited in place inside the widget rather than in the surrounding
       program text. Out-of-range renders as an error rather than nothing,
       so a miscounted index is visible instead of silently blank. */
    | ("Splice", body) =>
      /* SpliceRef((id, value)): only the id matters here. */
      let ref_id =
        switch (of_constructor(strip_wrappers(body))) {
        | Some(("SpliceRef", payload)) =>
          switch (of_tuple(payload)) {
          | Some([id, _]) => of_string(id)
          | _ => None
          }
        | _ => None
        };
      switch (ref_id) {
      | Some(id) =>
        switch (mvu.splice_view(id)) {
        | Some(node) =>
          /* Keyed: see the note in CodeEditable's render_splice. The
             wrapper has to be stable too, or the diff still recreates
             the subtree it wraps. */
          Node.div(
            ~key="livelit-splice-" ++ id,
            ~attrs=[Attr.classes(["livelit-splice"])],
            [node],
          )
        | None => of_error(elide_errors, mvu, d)
        }
      | _ => of_error(elide_errors, mvu, d)
      };

    // === SpliceResult: a splice's value in this run, drawn by Hazel ===
    /* result_view's node. SpliceResult(SpliceRef((id, value))): the ref
       carries the value its code had, so this draws that value the way
       the projector draws any term, and needs no lookup. result_view only
       makes one for a value; anything else here is a forged node, and
       renders as an error. */
    | ("SpliceResult", body) =>
      switch (of_constructor(strip_wrappers(body))) {
      | Some(("SpliceRef", payload)) =>
        switch (of_tuple(payload)) {
        | Some([id, v]) =>
          switch (of_string(id)) {
          | Some(id) =>
            Node.span(
              ~key="livelit-splice-result-" ++ id,
              ~attrs=[Attr.classes(["livelit-splice-result"])],
              [mvu.view_term(v)],
            )
          | None => of_error(elide_errors, mvu, d)
          }
        | _ => of_error(elide_errors, mvu, d)
        }
      | _ => of_error(elide_errors, mvu, d)
      }

    // === Input element ===
    | ("Input", body) =>
      let (attrs, _) = attrs_only(mvu, body);
      Node.input(~attrs, ());

    // === TextArea: (attrs, content) ===
    | ("TextArea", body) =>
      switch (attrs_and_string(mvu, body)) {
      | Some((attrs, content)) =>
        /* Property as well as attribute, for the same reason as `Value` */
        Node.textarea(
          ~attrs=attrs @ [Attr.value(content), Attr.value_prop(content)],
          [],
        )
      | None => of_error(elide_errors, mvu, d)
      }

    // === Option: (attrs, label) ===
    | ("Option", body) =>
      switch (attrs_and_string(mvu, body)) {
      | Some((attrs, label)) => Node.option(~attrs, [Node.text(label)])
      | None => of_error(elide_errors, mvu, d)
      }

    // === Img (attrs only) ===
    | ("Img", body) =>
      let (attrs, _) = attrs_only(mvu, body);
      Node.img(~attrs, ());

    // === Node: custom element (tagName, attrs, children) ===
    | ("Node", body) =>
      switch (node_body(~elide_errors, mvu, body)) {
      | Some((tag, attrs, children)) =>
        is_svg_tag(tag)
          ? Node.create_svg(tag, ~attrs, children)
          : Node.create(tag, ~attrs, children)
      | None => of_error(elide_errors, mvu, d)
      }

    // === Standard elements with (attrs, children) ===
    // Structural
    | ("Div", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.div(~attrs, children);
    | ("Span", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.span(~attrs, children);
    | ("P", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.p(~attrs, children);
    | ("Pre", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.pre(~attrs, children);
    | ("Code", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.code(~attrs, children);
    | ("Blockquote", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.blockquote(~attrs, children);

    // Headings
    | ("H1", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.h1(~attrs, children);
    | ("H2", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.h2(~attrs, children);
    | ("H3", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.h3(~attrs, children);
    | ("H4", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.h4(~attrs, children);
    | ("H5", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.h5(~attrs, children);
    | ("H6", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.h6(~attrs, children);

    // Lists
    | ("Ul", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.ul(~attrs, children);
    | ("Ol", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.ol(~attrs, children);
    | ("Li", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.li(~attrs, children);

    // Forms
    | ("Form", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.create("form", ~attrs, children);
    | ("Label", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.label(~attrs, children);
    | ("Button", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.button(~attrs, children);
    | ("Select", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.select(~attrs, children);

    // Tables
    | ("Table", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.table(~attrs, children);
    | ("Thead", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.thead(~attrs, children);
    | ("Tbody", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.tbody(~attrs, children);
    | ("Tr", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.tr(~attrs, children);
    | ("Th", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.th(~attrs, children);
    | ("Td", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.td(~attrs, children);

    // Semantic (using Node.create since Virtual_dom may not have dedicated functions)
    | ("Header", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.header(~attrs, children);
    | ("Footer", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.footer(~attrs, children);
    | ("Nav", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.create("nav", ~attrs, children);
    | ("Main", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.main(~attrs, children);
    | ("Section", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.section(~attrs, children);
    | ("Article", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.create("article", ~attrs, children);
    | ("Aside", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.create("aside", ~attrs, children);

    // Links
    | ("A", body) =>
      let (attrs, children) = attrs_and_elems(~elide_errors, mvu, body);
      Node.a(~attrs, children);

    // Fallback
    | (_name, _body) => of_error(elide_errors, mvu, d)
    }
  | None => of_error(elide_errors, mvu, d)
  }

// Extract (attrs, children) from a tuple body
and attrs_and_elems =
    (~elide_errors, mvu: t, body: DHExp.t): (list(Attr.t), list(Node.t)) => {
  let body = strip_wrappers(body);
  switch (body.term) {
  | Tuple([attrs_exp, elems_exp]) =>
    let attrs_exp = strip_wrappers(attrs_exp);
    let elems_exp = strip_wrappers(elems_exp);
    switch (attrs_exp.term, elems_exp.term) {
    | (ListLit(attrs), ListLit(elems)) => (
        List.map(render_attr(mvu), attrs),
        List.map(render_elem(~elide_errors, mvu), elems),
      )
    | _ => ([], [mvu.view_term(body)])
    };
  | _ => ([], [mvu.view_term(body)])
  };
}

// Extract attrs from a list body (for elements that don't take children)
and attrs_only = (mvu: t, body: DHExp.t): (list(Attr.t), unit) => {
  let body = strip_wrappers(body);
  switch (body.term) {
  | ListLit(attrs) => (List.map(render_attr(mvu), attrs), ())
  | _ => ([], ())
  };
}

// Extract (attrs, string) from a tuple body (for TextArea, Option)
and attrs_and_string =
    (mvu: t, body: DHExp.t): option((list(Attr.t), string)) => {
  let body = strip_wrappers(body);
  switch (body.term) {
  | Tuple([attrs_exp, str_exp]) =>
    let attrs_exp = strip_wrappers(attrs_exp);
    let str_exp = strip_wrappers(str_exp);
    switch (attrs_exp.term, str_exp.term) {
    | (ListLit(attrs), Atom(String(s))) =>
      Some((List.map(render_attr(mvu), attrs), s))
    | _ => None
    };
  | _ => None
  };
}

// Extract (tagName, attrs, children) for custom Node element
and node_body =
    (~elide_errors, mvu: t, body: DHExp.t)
    : option((string, list(Attr.t), list(Node.t))) => {
  let body = strip_wrappers(body);
  switch (body.term) {
  | Tuple([tag_exp, attrs_exp, elems_exp]) =>
    let tag_exp = strip_wrappers(tag_exp);
    let attrs_exp = strip_wrappers(attrs_exp);
    let elems_exp = strip_wrappers(elems_exp);
    switch (tag_exp.term, attrs_exp.term, elems_exp.term) {
    | (Atom(String(tag)), ListLit(attrs), ListLit(elems)) =>
      Some((
        tag,
        List.map(render_attr(mvu), attrs),
        List.map(render_elem(~elide_errors, mvu), elems),
      ))
    | _ => None
    };
  | _ => None
  };
};

// Render-only: subscriptions are owned and reconciled by the web-side
// AppStore update path, never at render time.
let go = (~elide_errors=false, mvu: t, html: DHExp.t): Node.t => {
  let attrs = [Attr.tabindex(2), Attr.classes(["MVU-render"])];
  Node.div(~attrs, [render_elem(~elide_errors, mvu, html)]);
};
