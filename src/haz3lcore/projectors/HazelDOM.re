/* Uses Effect.Prevent_default, deprecated in virtual_dom v0.18 (#3124). */
[@alert "-deprecated"];

open Util;
open OptUtil.Syntax;
open Virtual_dom.Vdom;
open Language;
open IdTagged.FreshGrammar;

/* Renders a value of type Html(m) (BuiltinsADT.HTML) to the page. Only the
   constructors in the tables below are drawn; anything else draws as a
   marked hole, never as raw markup, so the sum types are the whole list
   of what a livelit may put on the page. From livelits-mvp-core2's
   HazelDOM.re, without its splices and its app (State/Syntax) commits. */

type t = {inject: DHExp.t => Ui_effect.t(unit)};

/* A value's parts, read with Unboxing. An indet part (a hole, say) is no
   more drawable than a part of the wrong form. */
let unbox = Unboxing.read_data;
let constructor_of = d => unbox(Variant, d);

let str = d => unbox(Atom(String), d);
/* A missing attribute cannot be drawn as a child on a void element. */
let missing_attr = Attr.create("data-hazel-dom-error", "?");
let pair = d => {
  let* (k, v) = Unboxing.read_pair(d);
  let+ k = str(k)
  and+ v = str(v);
  (k, v);
};
let each = (read, mk, d) => {
  let (items, tail) = Unboxing.list_prefix(d);
  let (known, bad) =
    List.partition_map(items, ~f=x =>
      switch (read(x)) {
      | Some(value) => Either.First(value)
      | None => Second()
      }
    );
  let attr = mk(known);
  Option.is_none(tail) && List.is_empty(bad)
    ? attr : Attr.many([attr, missing_attr]);
};

/* A handler runs inside the browser's event, so past this it is dropped. */
let handler_step_limit = 100000;

let valid_message = msg =>
  ValueChecker.is_value(msg) && Ascriptions.is_finished(msg);

/* The msg a payload event makes: the handler applied to the payload. A
   handler that loops would freeze the editor, so one that runs past
   handler_step_limit makes none. Nor does one that fails: a failure does
   not raise, but ends in a term that is not a value (an error hole, a call
   that could not be made, a failed cast, a hole), which no update can
   read. */
let msg_of = (handler: DHExp.t, payload: DHExp.t): result(DHExp.t, string) =>
  try(
    switch (
      Evaluator.evaluate_and_limit(
        ~step_limit=handler_step_limit,
        ~env=Builtins.env_init,
        Exp.ap(Forward, handler, payload),
      )
    ) {
    | LimitedCompleted((msg, _)) when valid_message(msg) => Ok(msg)
    | LimitedCompleted(_) =>
      Error("its result is not a value: a hole or an error is in it")
    | StepLimitExceeded =>
      Error(
        "ran more than "
        ++ string_of_int(handler_step_limit)
        ++ " steps, too long to run in the editor",
      )
    }
  ) {
  | exn => Error(Exn.to_string(exn))
  };

let send = (~decision=?, dom: t, name, handler, payload) => {
  let error = reason => {
    prerr_endline("HazelDOM: " ++ name ++ " handler error: " ++ reason);
    Effect.Ignore;
  };
  switch (msg_of(handler, payload), decision) {
  /* A failure supplies no decision for any event. In particular it must
     leave the automatic dragover response enabled. */
  | (Error(reason), _) => error(reason)
  | (Ok(msg), None) => dom.inject(msg)
  | (Ok(result), Some(answered)) =>
    switch (BuiltinsHtml.response(result)) {
    | Some((msg, prevent, stop)) =>
      answered := true;
      Effect.Many([
        prevent ? Effect.Prevent_default : Effect.Ignore,
        stop ? Effect.Stop_propagation : Effect.Ignore,
        dom.inject(msg),
      ]);
    | None => error("expected message, preventDefault and stopPropagation")
    }
  };
};

let on_msg = (dom: t, h: DHExp.t) =>
  if (valid_message(h)) {
    dom.inject(h);
  } else {
    prerr_endline(
      "HazelDOM: handler is not a value: a hole or an error is in it",
    );
    Effect.Ignore;
  };

/* Event names on the page are case sensitive. Keep one listener per
   name and element, replacing the callback when the view changes. */
module Listener =
  Attr.Hooks.Make_js_of_ocaml({
    open Js_of_ocaml;
    module Input = {
      /* Shared only within one dispatch on one element. */
      type t = (
        string,
        (Js.t(Dom_html.event), ref(bool)) => Ui_effect.t(unit),
      );
      let sexp_of_t = ((name, _): t) => Sexplib0.Sexp.Atom(name);
      let combine = ((name, f), (_, g)) => (
        name,
        (e, answered) => {
          let first = f(e, answered);
          Effect.Many([first, g(e, answered)]);
        },
      );
    };
    module State = {
      type t = (Dom_html.event_listener_id, ref(Input.t));
    };
    let init = ((name, _) as input, el) => {
      let current = ref(input);
      let listener =
        Dom_html.addEventListenerWithOptions(
          el,
          Dom.Event.make(name),
          Dom.handler(e => {
            Effect.Expert.handle_js_of_ocaml(
              ~on_exn=raise,
              e,
              snd(current^, e, ref(false)),
            );
            Js._true;
          }),
          ~passive=Js._false,
        );
      (listener, current);
    };
    let on_mount = `Do_nothing;
    let update = (~old_input as _, ~new_input, (_, current), _) =>
      current := new_input;
    let destroy = (_, (listener, _), _) =>
      Dom_html.removeEventListener(listener);
  });

[@for_tests]
let listener_id = Listener.For_testing.type_id;

/* Native events caused synchronously by a patch are not user actions. */
let patching = ref(false);
let during_patch = (update, state, el) =>
  Core.Ref.set_temporarily(patching, true, ~f=() => update(state, el));

let listen = (name, f) => {
  let handle = (evt, answered) =>
    patching^
      ? Effect.Ignore : f(Js_of_ocaml.Js.Unsafe.inject(evt), answered);
  Attr.create_hook("hazel-event-" ++ name, Listener.create((name, handle)));
};

let named_event =
    (name, kind: option(BuiltinsADT.Event.payload), dom, handler) =>
  switch (kind) {
  | None =>
    listen(
      name,
      (_, _) => {
        let msg = on_msg(dom, handler);
        String.equal(name, "submit")
          ? Effect.Many([Effect.Prevent_default, msg]) : msg;
      },
    )
  | Some(kind) =>
    listen(name, (evt, _) =>
      send(dom, name, handler, HazelDOMEvent.payload(kind, evt))
    )
  };

/* How an attribute's argument is read and drawn. */
type attr =
  | Str(string => Attr.t)
  | Value
  /* present when true, absent when false */
  | Flag(Attr.t)
  /* a bool property, set both ways: once the user has changed the field,
     the browser stops showing the attribute */
  | BoolProp(string)
  /* an Int, drawn as the named attribute */
  | Num(string)
  | Strs(list(string) => Attr.t)
  | Pair(((string, string)) => Attr.t)
  | Style
  /* (name, present) */
  | NamedFlag
  /* the argument is the handler */
  | Handler(string, option(BuiltinsADT.Event.payload))
  /* (event name, handler), with or without decisions about the event */
  | General(bool);

let attrs: list((string, attr)) =
  [
    ("Id", Str(s => Attr.id(s))),
    ("For", Str(s => Attr.for_(s))),
    ("TabIndex", Num("tabindex")),
    ("Class", Str(s => Attr.class_(s))),
    ("Classes", Strs(ss => Attr.classes(ss))),
    ("Disabled", Flag(Attr.disabled)),
    ("Placeholder", Str(s => Attr.placeholder(s))),
    ("Value", Value),
    ("Checked", BoolProp("checked")),
    ("Selected", BoolProp("selected")),
    ("ReadOnly", Flag(Attr.create("readonly", "readonly"))),
    ("Required", Flag(Attr.create("required", "required"))),
    ("AutoFocus", Flag(Attr.autofocus(true))),
    ("Href", Str(s => Attr.href(s))),
    ("Src", Str(s => Attr.create("src", s))),
    ("Title", Str(s => Attr.title(s))),
    ("Target", Str(s => Attr.create("target", s))),
    ("Type", Str(s => Attr.type_(s))),
    ("Name", Str(s => Attr.name(s))),
    ("Min", Str(s => Attr.create("min", s))),
    ("Max", Str(s => Attr.create("max", s))),
    ("Step", Str(s => Attr.create("step", s))),
    ("MaxLength", Num("maxlength")),
    ("Pattern", Str(s => Attr.create("pattern", s))),
    ("Width", Str(s => Attr.create("width", s))),
    ("Height", Str(s => Attr.create("height", s))),
    ("ColSpan", Num("colspan")),
    ("RowSpan", Num("rowspan")),
    ("Style", Style),
    ("Data", Pair(((k, v)) => Attr.create("data-" ++ k, v))),
    ("On", General(false)),
    ("OnCustom", General(true)),
    ("Create", Pair(((k, v)) => Attr.create(k, v))),
    ("BoolAttr", NamedFlag),
  ]
  @ List.map(BuiltinsADT.Event.named, ~f=((ctor, name, kind)) =>
      (ctor, Handler(name, kind))
    );

[@for_tests]
let attr_names: list(string) = List.map(~f=fst, attrs);

/* Over constructor names, an open set: a name not in the table is not
   one HazelDOM draws. */
let lookup = (table, name) =>
  List.Assoc.find(table, ~equal=String.equal, name);

/* Whether a tag or an attribute name is one the DOM takes: a letter (or,
   for an attribute, _ or :) and then letters, digits, -, _, . and, for an
   attribute, :. Any other makes createElement or setAttribute raise while
   drawing, so it is refused here: the element draws as a marked hole, the
   attribute is left off. A tag has no : as createElementNS, which makes SVG,
   reads what is before it as a namespace's prefix, and raises for some. Names
   past ASCII, which the DOM also takes, are refused too. */
let name_char = c =>
  Char.is_alphanum(c)
  || Char.equal(c, '-')
  || Char.equal(c, '_')
  || Char.equal(c, '.');
let valid_name = (~first, ~rest, s: string): bool =>
  String.length(s) > 0 && first(s.[0]) && String.for_all(s, ~f=rest);
/* A drawing shares the editor's document. Exclude elements that run
   code, embed documents, change document metadata or rewrite attributes
   through SVG animation. Apply the same check to Node and Keyed. */
let valid_tag = tag =>
  valid_name(~first=Char.is_alpha, ~rest=name_char, tag)
  && !
       List.mem(
         [
           "script",
           "iframe",
           "frame",
           "object",
           "embed",
           "base",
           "meta",
           "link",
           "style",
           "animate",
           "animatemotion",
           "animatetransform",
           "animatecolor",
           "set",
           "discard",
         ],
         tag,
         ~equal=String.Caseless.equal,
       );
let valid_attr_name =
  valid_name(
    ~first=
      c => Char.is_alpha(c) || Char.equal(c, '_') || Char.equal(c, ':'),
    ~rest=c => name_char(c) || Char.equal(c, ':'),
  );
let named = (k: string): option(string) =>
  /* Browser event attributes interpret their text as code. Events
     go through the typed listeners instead. */
  valid_attr_name(k)
  && !String.is_prefix(String.lowercase(k), ~prefix="on")
  && !String.Caseless.equal(k, "srcdoc")
    ? Some(k) : None;

/* Relative references and ordinary web links. A scheme ends before the
   first /, ? or #. Reject unrecognized schemes, including ones containing
   whitespace or controls that the browser would remove. */
let allowed_reference = s => {
  let rec scan = i =>
    if (i == String.length(s)) {
      true;
    } else {
      switch (s.[i]) {
      | '/'
      | '?'
      | '#' => true
      | ':' =>
        List.mem(
          ["https", "http", "mailto", "tel"],
          String.prefix(s, i),
          ~equal=String.Caseless.equal,
        )
      | _ => scan(i + 1)
      };
    };
  scan(0);
};

let allowed_attribute = (key, value) =>
  !
    List.mem(
      ["href", "src", "xlink:href", "action", "formaction", "data"],
      key,
      ~equal=String.Caseless.equal,
    )
  || allowed_reference(value);

let named_flag = arg => {
  let* (k, b) = Unboxing.read_pair(arg);
  let+ k = Option.bind(str(k), ~f=named)
  and+ b = unbox(Atom(Bool), b);
  (k, b);
};

/* Most boolean attributes are true by being there. */
let flag = (name, b) =>
  switch (String.lowercase(name)) {
  /* The attribute counts only when the browser's parser makes the element.
     The property is set when the drawing changes, so that a user who turns
     the sound on keeps it. */
  | "muted" => Attr.bool_property("muted", b)
  /* These say true or false, and any other value counts as neither. */
  | "draggable"
  /* Rich edits in contenteditable can split a text node and insert
     siblings that virtual_dom cannot see when patching that text. */
  | "contenteditable"
  | "spellcheck" => Attr.create(name, Bool.to_string(b))
  | lower when String.is_prefix(lower, ~prefix="aria-") =>
    Attr.create(name, Bool.to_string(b))
  | _ => b ? Attr.create(name, name) : Attr.empty
  };

/* The argument of On and OnCustom: an event's name and its handler. */
let named_handler = arg => {
  let* (event, handler) = Unboxing.read_pair(arg);
  let* event = str(event);
  String.is_empty(event) ? None : Some((event, handler));
};

/* A custom dragover overrides automatic acceptance only if it actually
   replied. Prevent navigation independently of how a drop was accepted. */
let drop_target = (~drops, ~decides) => {
  /* Native text controls insert into their value without changing children. */
  let protect = (evt, _) =>
    HazelDOMEvent.in_text_field(~drop=true, evt)
      ? Effect.Ignore : Effect.Prevent_default;
  let accept = (evt, answered) =>
    answered^ ? Effect.Ignore : protect(evt, answered);
  (drops ? [listen("dragover", accept)] : [])
  @ (drops || decides ? [listen("drop", protect)] : []);
};

/* A single CSS declaration list retains source order, repeated properties
   and custom properties. The browser parses even a partly edited style. */
let style_attr = kvs =>
  List.map(kvs, ~f=((k, v)) => k ++ ": " ++ v)
  |> String.concat(~sep=";")
  |> Attr.create("style");

/* Only declarations that affect other parts of this element need
   collecting. All its other attributes can be emitted immediately. */
type declarations = {
  mutable kind: option((string, Attr.t)),
  mutable value: option(string),
  mutable encoding: option(string),
  mutable styles: list(list((string, string))),
  mutable drops: bool,
  mutable decides: bool,
};

let declare = (state, key, s, attr) =>
  if (String.Caseless.equal(key, "type")) {
    state.kind = Some((s, attr));
    Attr.empty;
  } else {
    if (String.equal(key, "encoding")) {
      state.encoding = Some(s);
    };
    attr;
  };

let declare_event = (state, name, ~custom) => {
  state.drops = state.drops || String.equal(name, "drop");
  state.decides = state.decides || custom && String.equal(name, "dragover");
};

let read_attr = (state, dom: t, d: DHExp.t): option(Attr.t) => {
  let* (name, arg) = constructor_of(d);
  let* arg = arg;
  let* kind = lookup(attrs, name);
  switch (kind) {
  | Str(mk) =>
    let* s = str(arg);
    allowed_attribute(name, s)
      ? Some(declare(state, name, s, mk(s))) : None;
  | Value =>
    let+ s = str(arg);
    state.value = Some(s);
    Attr.empty;
  | Flag(attr) =>
    let+ b = unbox(Atom(Bool), arg);
    b ? attr : Attr.empty;
  | BoolProp(prop) =>
    let+ b = unbox(Atom(Bool), arg);
    WebUtil.bool_property(prop, b);
  | Num(html_name) =>
    let+ n = unbox(Atom(Int), arg);
    Attr.create(html_name, Bigint.to_string(n));
  | Strs(mk) => Some(each(str, mk, arg))
  | Pair(mk) =>
    let* (k, v) = pair(arg);
    /* Data's name goes after data-, so it too must be a name's rest. */
    let* key = named(String.equal(name, "Data") ? "data-" ++ k : k);
    allowed_attribute(key, v)
      ? Some(declare(state, key, v, mk((k, v)))) : None;
  | Style =>
    let collect = pairs => {
      state.styles = [pairs, ...state.styles];
      Attr.empty;
    };
    Some(each(pair, collect, arg));
  | NamedFlag =>
    let+ (k, b) = named_flag(arg);
    let attr = flag(k, b);
    b ? declare(state, k, k, attr) : attr;
  | Handler(name, kind) =>
    declare_event(state, name, ~custom=false);
    Some(named_event(name, kind, dom, arg));
  | General(custom) =>
    let+ (name, handler) = named_handler(arg);
    declare_event(state, name, ~custom);
    listen(
      name,
      (evt, answered) => {
        let decision = custom ? Some(answered) : None;
        send(
          ~decision?,
          dom,
          name,
          handler,
          HazelDOMEvent.general(name, evt),
        );
      },
    );
  };
};

/* An attribute HazelDOM does not draw is left off, and logged. */
let attribute = (~log, state, dom, d) =>
  switch (read_attr(state, dom, d)) {
  | Some(attr) => attr
  | None =>
    log(
      "HazelDOM: not an attribute: "
      ++ Language.Exp.show_cls(Language.Exp.cls_of_term(d.term)),
    );
    Attr.empty;
  };

/* An HTML element of any tag. A form, as Form or as Node("form", ...),
   never does the browser's own submit, which reloads the page, OnSubmit or
   not: a Button in a form submits it when clicked. */
let html_element = (tag: string, attrs: list(Attr.t), kids): Node.t =>
  Node.create(
    tag,
    ~attrs=
      String.Caseless.equal(tag, "form")
        ? attrs @ [listen("submit", (_, _) => Effect.Prevent_default)]
        : attrs,
    kids,
  );

let elements = BuiltinsADT.HTML.elements;

/* The namespace an element is made in. */
type namespace =
  | Html
  | Svg
  | MathML;

/* The parent determines the namespace until a tag starts a new one. */
type parent =
  | In(namespace)
  | AnnotationXml;
let namespace_of = (~parent, tag: string): namespace =>
  switch (parent, tag) {
  | (In(Html) | AnnotationXml, "svg") => Svg
  | (In(Html), "math") => MathML
  /* Other children use the surrounding namespace. */
  | (In(ns), _) => ns
  | (AnnotationXml, _) => MathML
  };

let kids_namespace = (~encoding=?, ns: namespace, tag: string): parent =>
  switch (ns, tag) {
  | (Svg, "foreignObject" | "title" | "desc") => In(Html)
  | (MathML, "annotation-xml") =>
    Option.exists(encoding, ~f=value =>
      String.Caseless.equal(value, "text/html")
      || String.Caseless.equal(value, "application/xhtml+xml")
    )
      ? In(Html) : AnnotationXml
  | (MathML, "mi" | "mo" | "mn" | "ms" | "mtext") => In(Html)
  /* All other elements pass on their own namespace. */
  | _ => In(ns)
  };

/* A keyed widget owns its rows. virtual_dom sees just the shell, so it
   patches the attributes without first detaching children for reordering. */
let patch = (previous, current, el) => {
  let diff = Node.Patch.create(~previous, ~current);
  Node.Patch.is_empty(diff) ? el : Node.Patch.apply_js_of_ocaml(diff, el);
};

/* An editing host can be outside this list. Keep the whole selected
   interval and the active row if their relative order survives. Otherwise
   the active row takes priority over the anchor. */
let pinned_rows = (parent, rows) => {
  open Js_of_ocaml;
  let inside = node =>
    Js.to_bool(parent##contains(node))
      ? List.find(rows, ~f=el => Js.to_bool(el##contains(node))) : None;
  let active =
    Option.bind(Js.Opt.to_option(Dom_html.document##.activeElement), ~f=el =>
      inside((el :> Js.t(Dom.node)))
    );
  let selection: option(Js.opt(Js.t(Dom_html.selection))) =
    HazelDOMEvent.call(Dom_html.document, "getSelection", [||]);
  let range = {
    let* s = Option.bind(selection, ~f=Js.Opt.to_option);
    let* anchor = Js.Opt.to_option(s##.anchorNode);
    Js.to_bool(parent##contains(anchor))
    || Js.to_bool(s##containsNode(parent, Js._true))
      ? Some((s, anchor)) : None;
  };
  switch (range) {
  | None => Option.to_list(active)
  | Some((s, anchor)) =>
    let keep = el =>
      Option.exists(active, ~f=phys_equal(el))
      || Js.to_bool(el##contains(anchor))
      || Js.to_bool(s##containsNode(el, Js._true));
    let pins = List.filter(rows, ~f=keep);
    let old =
      List.filter(Dom.list_of_nodeList(parent##.childNodes), ~f=keep);
    List.equal(phys_equal, old, pins)
      ? pins : Option.to_list(Option.first_some(active, inside(anchor)));
  };
};

/* Walk backwards, inserting between the fixed rows without detaching
   them even temporarily: removal commits edits and collapses ranges. */
let order_rows = (parent, rows) => {
  Js_of_ocaml.(
    ignore(
      List.fold_right(
        rows,
        ~init=(Js.null, List.rev(pinned_rows(parent, rows))),
        ~f=(el, (next, pins)) =>
        switch (pins) {
        | [last, ...rest] when phys_equal(last, el) => (Js.some(el), rest)
        /* A movable row can already be in place. */
        | _ =>
          if (!(
                phys_equal(el##.parentNode, Js.some(parent))
                && phys_equal(el##.nextSibling, next)
              )) {
            ignore(parent##insertBefore(el, next));
          };
          (Js.some(el), pins);
        }
      ),
    )
  );
};

/* The virtual_dom map compares JS strings by value. Use the key bytes
   directly for both duplicate detection and matching. */
module Keys = Virtual_dom.Js_map;
let patch_rows = (parent, old, rows) => {
  open Js_of_ocaml;
  let previous = Keys.create();
  List.iter(old, ~f=((key, pair)) => Keys.set(previous, key, pair));
  let current =
    List.map(
      rows,
      ~f=((key, node)) => {
        let key = Js.bytestring(key);
        let el =
          switch (Keys.get(previous, key)) {
          | Some((previous, el)) => patch(previous, node, el)
          | None => Node.to_dom_js_of_ocaml(node)
          };
        Keys.delete(previous, key);
        (key, (node, el));
      },
    );
  /* A patch to empty text releases nested widgets and hooks. */
  List.iter(old, ~f=((key, (node, el))) =>
    if (Option.is_some(Keys.get(previous, key))) {
      let empty = patch(node, Node.text(""), el);
      ignore(parent##removeChild((empty :> Js.t(Dom.node))));
    }
  );
  let children =
    List.map(current, ~f=((_, (_, el))) => (el :> Js.t(Dom.node)));
  if (!List.is_empty(children)) {
    order_rows((parent :> Js.t(Dom.node)), children);
  };
  current;
};

type drawing = {
  node: Node.t,
  preview: Lazy.t(Node.t),
  rows: option(list((string, Node.t))),
  math: option(string),
  /* Some(None) keeps an uncontrolled field mounted across changes of Value. */
  value: option(option(string)),
};
let plain = node => {
  node,
  preview: lazy(node),
  rows: None,
  math: None,
  value: None,
};

/* Bounds and type may have normalized the last value we supplied.
   Compare with that result before patching, and keep it across edits. */
type field_value = {
  declared: string,
  shown: string,
};
let live_value = el => Js_of_ocaml.Js.(to_string(Unsafe.get(el, "value")));

let sync_value = (el, value, edit) => {
  open Js_of_ocaml;
  let* declared = Option.join(value);
  let set = () => Js.Unsafe.set(el, "value", Js.string(declared));
  if (String.Caseless.equal(Js.to_string(el##.tagName), "select")) {
    /* Re-select after the options change, even for duplicate or empty values. */
    set();
    None;
  } else {
    /* A change of type or bounds can discard the edit during the patch. */
    let current = live_value(el);
    switch (edit) {
    | Some((last, text))
        when
          String.equal(last.declared, declared)
          && String.equal(text, current) =>
      Some(last)
    | Some(_)
    | None =>
      if (!String.equal(current, declared)) {
        set();
      };
      Some({
        declared,
        shown: live_value(el),
      });
    };
  };
};

/* A DOM object can carry only one virtual_dom widget state. The root
   therefore uses the same widget as MathML, keyed lists and controls. */
let mount = {
  open Js_of_ocaml;
  let id = Type_equal.Id.create(~name="HazelDOM", sexp_of_opaque);
  let clear = (el, old) =>
    List.is_empty(old) ? [] : patch_rows(el, old, []);
  let destroy = ((_, previous, old, _), el) => {
    ignore(clear(el, old));
    ignore(patch(previous, Node.text(""), el));
  };
  (~root, { node, preview, math, rows, value }) => {
    let finish = (el, old, edit) => {
      let current =
        switch (rows) {
        | None => old
        | Some(rows) => patch_rows(el, old, rows)
        };
      /* Type, bounds and options must be in place before setting a live value. */
      ((math, node, current, sync_value(el, value, edit)), el);
    };
    let init = () => {
      let el =
        switch (math) {
        | None => Node.to_dom_js_of_ocaml(node)
        | Some(tag) =>
          let el =
            Dom_html.document##createElementNS(
              Js.string("http://www.w3.org/1998/Math/MathML"),
              Js.string(tag),
            );
          patch(Node.create(tag, []), node, el);
        };
      finish(el, [], None);
    };
    let update = ((was_math, previous, old, last) as state, el) =>
      if (!Option.equal(String.equal, math, was_math)) {
        let result = init();
        /* Replace inside the guard, before virtual_dom returns to its caller. */
        Option.iter(Js.Opt.to_option(el##.parentNode), ~f=p =>
          ignore(
            p##replaceChild(
              (snd(result) :> Js.t(Dom.node)),
              (el :> Js.t(Dom.node)),
            ),
          )
        );
        destroy(state, el);
        result;
      } else {
        let edit =
          Option.bind(
            last,
            ~f=previous => {
              let text = live_value(el);
              String.equal(previous.shown, text)
                ? None : Some((previous, text));
            },
          );
        let old = Option.is_none(rows) ? clear(el, old) : old;
        let next = patch(previous, node, el);
        if (phys_equal(el, next)) {
          finish(next, old, edit);
        } else {
          finish(next, clear(el, old), None);
        };
      };
    if (root
        || Option.is_some(rows)
        || Option.is_some(math)
        || Option.is_some(value)) {
      Node.widget_js_of_ocaml(
        ~id,
        ~vdom_for_testing=preview,
        ~init,
        ~update=root ? during_patch(update) : update,
        ~destroy,
        (),
      );
    } else {
      node;
    };
  };
};

let element = (~keyed=false, ~value=None, ns, tag, attrs, kids) => {
  let (attrs, kids, value) =
    switch (ns, String.lowercase(tag)) {
    | (Html, "input" | "textarea" | "select") => (attrs, kids, Some(value))
    | (Html, "output") =>
      /* Setting output.value replaces the children. Keep a text node even
         without Value so unkeyed children keep their positions. User keys
         always have a prefix, even the empty key. */
      let text = Node.text(Option.value(value, ~default=""));
      (attrs, [("", text), ...kids], None);
    /* Other tags reflect Value through the attribute. */
    | (Html | Svg | MathML, _) =>
      let attrs =
        switch (value) {
        | None => attrs
        | Some(s) => attrs @ [Attr.create("value", s)]
        };
      (attrs, kids, None);
    };
  let make = (attrs, children) =>
    switch (ns) {
    | Html => html_element(tag, attrs, children)
    | Svg => Node.create_svg(tag, ~attrs, children)
    | MathML => Node.create(tag, ~attrs, children)
    };
  let children = List.map(kids, ~f=snd);
  let node = make(attrs, keyed ? [] : children);
  let preview =
    lazy(
      switch (Option.join(value)) {
      | Some(s) =>
        make([Attr.string_property("value", s), ...attrs], children)
      | None => keyed ? make(attrs, children) : node
      }
    );
  {
    node,
    preview,
    rows: keyed ? Some(kids) : None,
    math: Poly.equal(ns, MathML) ? Some(tag) : None,
    value,
  };
};

/* Where a node is not a value of type Html(m): a marked hole, rather than
   the term, which would swamp the widget. */
let error_node = (~parent): drawing => {
  switch (namespace_of(~parent, "span")) {
  | Html =>
    plain(
      Node.span(
        ~attrs=[
          Attr.classes(["hazel-dom-error"]),
          Attr.title("Expected a value of type Html(?)"),
        ],
        [Node.text("?")],
      ),
    )
  | MathML =>
    element(
      MathML,
      "mtext",
      [Attr.class_("hazel-dom-error")],
      [("", Node.text("?"))],
    )
  /* A span is inert inside an svg: there the mark is SVG text, its
     title a child, as SVG has it. Text sits above its y, which is 0 unless
     given: a line down, the mark is inside the svg and not cut off. */
  | Svg =>
    plain(
      Node.create_svg(
        "text",
        ~attrs=[Attr.classes(["hazel-dom-error"]), Attr.create("y", "1em")],
        [
          Node.create_svg(
            "title",
            [Node.text("Expected a value of type Html(?)")],
          ),
          Node.text("?"),
        ],
      ),
    )
  };
};

/* Last readable Type and Value win. File inputs reject nonempty assignment. */
let attributes = (~log, dom, ~ns=Html, tag, d) => {
  let state = {
    kind: None,
    value: None,
    encoding: None,
    styles: [],
    drops: false,
    decides: false,
  };
  let (items, tail) = Unboxing.list_prefix(d);
  let drawn = List.map(items, ~f=attribute(~log, state, dom));
  let file =
    Poly.equal(ns, Html)
    && String.Caseless.equal(tag, "input")
    && Option.exists(state.kind, ~f=((k, _)) =>
         String.Caseless.equal(k, "file")
       );
  let attrs =
    Option.to_list(Option.map(state.kind, ~f=snd))
    @ drawn
    @ (
      List.is_empty(state.styles)
        ? [] : [style_attr(List.concat(List.rev(state.styles)))]
    )
    @ drop_target(~drops=state.drops, ~decides=state.decides)
    @ (Option.is_some(tail) ? [missing_attr] : []);
  let value =
    file ? Option.filter(state.value, ~f=String.is_empty) : state.value;
  (attrs, value, state.encoding);
};

let rec read_elem = (dom, ~parent, ~key_again, ~log, d): option(drawing) => {
  let kids_of = (~keyed=false, ~parent, d) => {
    let render = render_in(dom, ~parent, ~key_again, ~log, ~root=false);
    let (kids, tail) = Unboxing.list_prefix(d);
    let seen = lazy(Keys.create());
    let duplicate = key =>
      Option.is_some(
        Keys.get(Lazy.force(seen), Js_of_ocaml.Js.bytestring(key)),
      );
    let unkeyed = ref(0);
    let free = node => {
      incr(unkeyed);
      (Int.to_string(unkeyed^), node);
    };
    let missing = () => free(mount(~root=false, error_node(~parent)));
    let row = d =>
      switch (Unboxing.read_pair(d)) {
      | None => [missing()]
      | Some((k, child)) =>
        switch (str(k)) {
        | None => [missing(), free(render(child))]
        | Some(key) when duplicate(key) =>
          key_again(key);
          [free(render(child))];
        | Some(key) =>
          Keys.set(Lazy.force(seen), Js_of_ocaml.Js.bytestring(key), ());
          [(":" ++ key, render(child))];
        }
      };
    let nodes =
      keyed
        ? List.concat_map(kids, ~f=row)
        : List.map(kids, ~f=d => ("", render(d)));
    Option.is_some(tail) ? nodes @ [missing()] : nodes;
  };
  let* (name, arg) = constructor_of(d);
  let* kind = lookup(elements, name);
  switch (kind, arg) {
  | (Text, Some(arg)) =>
    let+ text = str(arg);
    plain(Node.text(text));
  | (Break, None) => Some(plain(Node.br()))
  | (Leaf(tag), Some(arg)) =>
    let (attrs, value, _) = attributes(~log, dom, tag, arg);
    Some(element(~value, Html, tag, attrs, []));
  | ((Parent(_) | Select) as kind, Some(arg)) =>
    let* (a, k) = Unboxing.read_pair(arg);
    let tag =
      switch (kind) {
      | Parent(tag) => tag
      /* Only Select remains. */
      | _ => "select"
      };
    let ns = namespace_of(~parent=In(Html), tag);
    let (attrs, value, _) = attributes(~log, dom, ~ns, tag, a);
    Some(element(~value, ns, tag, attrs, kids_of(~parent=In(ns), k)));
  | ((Option | TextArea) as control, Some(arg)) =>
    let* (a, s) = Unboxing.read_pair(arg);
    let option = Poly.equal(control, Option);
    let tag = option ? "option" : "textarea";
    let (attrs, value, _) = attributes(~log, dom, tag, a);
    let text = str(s);
    let attrs = Option.is_some(text) ? attrs : [missing_attr, ...attrs];
    if (option) {
      let label = Node.text(Option.value(text, ~default="?"));
      Some(element(~value, Html, tag, attrs, [("", label)]));
    } else {
      let contents =
        Option.first_some(text, value) |> Option.value(~default="?");
      Some(element(~value=Some(contents), Html, tag, attrs, []));
    };
  | ((Custom | Keyed) as kind, Some(arg)) =>
    let keyed = Poly.equal(kind, Keyed);
    let* (tag, a, k) = Unboxing.read_triple(arg);
    let* tag = str(tag);
    let* _ = valid_tag(tag) ? Some() : None;
    let ns = namespace_of(~parent, tag);
    let (attrs, value, encoding) = attributes(~log, dom, ~ns, tag, a);
    let kids =
      kids_of(~keyed, ~parent=kids_namespace(~encoding?, ns, tag), k);
    Some(element(~keyed, ~value, ns, tag, attrs, kids));
  | (
      Text | Leaf(_) | Parent(_) | Select | Option | TextArea | Custom | Keyed,
      None,
    )
  | (Break, Some(_)) => None
  };
}
and render_in = (~root, dom, ~parent, ~key_again, ~log, d) =>
  mount(
    ~root,
    switch (read_elem(dom, ~parent, ~key_again, ~log, d)) {
    | Some(node) => node
    | None => error_node(~parent)
    },
  );

/* What a livelit draws goes in an HTML element, its box. */
let render = (~log=prerr_endline, dom: t, d: DHExp.t): Node.t => {
  /* One line for a drawing, however many keys are repeated in it. */
  let logged = ref(false);
  let key_again = key =>
    if (! logged^) {
      logged := true;
      log(
        "HazelDOM: two children in a Keyed have the key \""
        ++ key
        ++ "\"; what is typed into them can change places",
      );
    };
  render_in(~root=true, dom, ~parent=In(Html), ~key_again, ~log, d);
};

/* Keys typed into the box around what a livelit or projector draws stay
   out of the editor, but a shortcut (Ctrl or Cmd held) reaches it: after
   a drag a slider keeps focus, and Ctrl+Z must still undo the drag. A
   text field (a textarea, a text input, a contenteditable element) keeps
   its own shortcuts, as its undo. A slider is no text field. */
let keep_keys: Attr.t =
  Attr.on_keydown(evt => {
    let shortcut = Key.ctrl_held(evt) || Key.meta_held(evt);
    shortcut && !HazelDOMEvent.in_text_field(evt)
      ? Effect.Ignore : Effect.Stop_propagation;
  });
