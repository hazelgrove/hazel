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

/* Where a fired handler's msg goes, and what a handler that makes none
   does, given the handler and why. */
type t = {
  /* Prepare the original handler before applying even its first argument. */
  prepare_handler: DHExp.t => result(DHExp.t, string),
  /* A syntax editor can retain widgets in the result of applying a
     payload, before the evaluator assigns new IDs to the message. */
  restore_syntax: (DHExp.t, DHExp.t) => DHExp.t,
  inject: DHExp.t => Ui_effect.t(unit),
  no_msg: (DHExp.t, string) => Ui_effect.t(unit),
};

/* A value's parts, read with Unboxing. An indet part (a hole, say) is no
   more drawable than a part of the wrong form. */
let unbox = Unboxing.read_data;
let constructor_of = d => unbox(Variant, d);

let str = d => unbox(Atom(String), d);
/* A list literal's items; its type is not drawn. */
let items = d => Option.map(unbox(ListLit, d), ~f=fst);
let pair = d => {
  let* parts = unbox(Tuple(2), d);
  switch (parts) {
  | [k, v] =>
    let+ k = str(k)
    and+ v = str(v);
    (k, v);
  /* Tuple(2) unboxes only to two parts. */
  | _ => None
  };
};
let each = (read, d) => {
  let* items = items(d);
  Option.all(List.map(items, ~f=read));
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
   read.

   It runs with the builtins alone, not the program's definitions, which
   are not at hand here: for now a handler that uses a name only the
   program defines fails, though the statics, which see the program,
   accept it. */
let msg_of =
    (
      ~env=Builtins.env_init,
      ~before_freshen=Fn.id,
      handler: DHExp.t,
      payload: DHExp.t,
    )
    : result(DHExp.t, string) => {
  /* Check the evaluated value before restoring any source widgets.
     A Projector itself is syntax that still has an evaluation step. */
  let finished = ref(false);
  try(
    switch (
      Evaluator.evaluate_and_limit(
        ~step_limit=handler_step_limit,
        ~before_freshen=
          msg => {
            finished := valid_message(msg);
            finished^ ? before_freshen(msg) : msg;
          },
        ~env,
        Exp.ap(Forward, handler, payload),
      )
    ) {
    | LimitedCompleted((msg, _)) when finished^ => Ok(msg)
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
};

/* As before, OnSubmit prevents navigation. Other listeners leave both
   browser actions alone unless a successful OnCustom asks otherwise. */
let response = d => {
  let* fields = unbox(TupleEntriesN(3), d);
  let flag = name => {
    let* field = TupleEntry.find(name, fields);
    unbox(Atom(Bool), field);
  };
  let+ msg = TupleEntry.find("message", fields)
  and+ prevent = flag("preventDefault")
  and+ stop = flag("stopPropagation");
  (msg, prevent, stop);
};

let with_handler = (dom: t, handler, run) =>
  switch (dom.prepare_handler(handler)) {
  | Error(reason) => dom.no_msg(handler, reason)
  | Ok(prepared) => run(prepared)
  };

let send = (~custom=false, dom: t, name, handler, payload) => {
  let error = reason => {
    prerr_endline("HazelDOM: " ++ name ++ " handler error: " ++ reason);
    dom.no_msg(handler, reason);
  };
  with_handler(dom, handler, prepared =>
    switch (
      msg_of(~before_freshen=dom.restore_syntax(prepared), prepared, payload)
    ) {
    | Error(reason) => error(reason)
    | Ok(msg) when !custom => dom.inject(msg)
    | Ok(result) =>
      switch (response(result)) {
      | Some((msg, prevent, stop)) =>
        Effect.Many([
          prevent ? Effect.Prevent_default : Effect.Ignore,
          stop ? Effect.Stop_propagation : Effect.Ignore,
          dom.inject(msg),
        ])
      | None => error("expected message, preventDefault and stopPropagation")
      }
    }
  );
};

let on_msg = (dom: t, h: DHExp.t) =>
  with_handler(dom, h, h =>
    if (valid_message(h)) {
      dom.inject(h);
    } else {
      let err = "it is not a value: a hole or an error is in it";
      prerr_endline("HazelDOM: handler error: " ++ err);
      dom.no_msg(h, err);
    }
  );

/* Event names on the page are case sensitive. Keep one listener per
   name and element, replacing the callback when the view changes. */
module Listener =
  Attr.Hooks.Make_js_of_ocaml({
    open Js_of_ocaml;
    module Input = {
      type t = (string, Js.t(Dom_html.event) => Ui_effect.t(unit));
      let sexp_of_t = ((name, _): t) => Sexplib0.Sexp.Atom(name);
      let combine = ((name, f), (_, g)) => (
        name,
        e => {
          let first = f(e);
          Effect.Many([first, g(e)]);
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
              snd(current^, e),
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

let listener_id = Listener.For_testing.type_id;

let hook = (name, f) =>
  Attr.create_hook("hazel-event-" ++ name, Listener.create((name, f)));

/* While a keyed list is patched. A row that is moved loses focus and gets
   it back, which is no news to the program: a message for it could move the
   rows again, without end. */
let moving = ref(false);

/* Use virtual_dom's handlers where the editor already uses them, and
   addEventListener for events without a corresponding property. */
let listen = (name, f) => {
  let handle = evt =>
    moving^ ? Effect.Ignore : f(Js_of_ocaml.Js.Unsafe.inject(evt));
  switch (name) {
  | "click" => Attr.on_click(handle)
  | "dblclick" => Attr.on_double_click(handle)
  | "mouseenter" => Attr.on_mouseenter(handle)
  | "mouseleave" => Attr.on_mouseleave(handle)
  | "focus" => Attr.on_focus(handle)
  | "blur" => Attr.on_blur(handle)
  | "submit" => Attr.on_submit(handle)
  | "mousedown" => Attr.on_mousedown(handle)
  | "mouseup" => Attr.on_mouseup(handle)
  | "mousemove" => Attr.on_mousemove(handle)
  | "keydown" => Attr.on_keydown(handle)
  | "keyup" => Attr.on_keyup(handle)
  | _ => hook(name, handle)
  };
};

/* virtual_dom reads input and change only from form controls. A
   contenteditable host instead reports its textContent. */
let text_handler = (name, control, dom, handler) => {
  let editable = evt => {
    open Js_of_ocaml;
    let target = Js.Unsafe.get(evt, "target");
    if (Js.Opt.test(target)
        && Js.to_bool(Js.Unsafe.get(target, "isContentEditable"))) {
      send(
        dom,
        name,
        handler,
        HazelDOMEvent.payload(Value, Js.Unsafe.inject(evt)),
      );
    } else {
      Effect.Ignore;
    };
  };
  Attr.many([
    control((_, text) => send(dom, name, handler, Exp.string(text))),
    hook(name, editable),
  ]);
};

let named_event =
    (name, kind: option(BuiltinsADT.Event.payload), dom, handler) =>
  switch (kind) {
  | None =>
    listen(
      name,
      _ => {
        let msg = on_msg(dom, handler);
        String.equal(name, "submit")
          ? Effect.Many([Effect.Prevent_default, msg]) : msg;
      },
    )
  | Some(Value) =>
    String.equal(name, "input")
      ? text_handler(name, Attr.on_input, dom, handler)
      : text_handler(name, Attr.on_change, dom, handler)
  | Some(kind) =>
    listen(name, evt =>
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
  | Url(string)
  | Pair(string)
  | Pairs(list((string, string)) => Attr.t)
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
    ("Href", Url("href")),
    ("Src", Url("src")),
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
    (
      "Style",
      Pairs(
        kvs =>
          List.map(kvs, ~f=((k, v)) => k ++ ": " ++ v)
          |> String.concat(~sep=";")
          |> Attr.create("style"),
      ),
    ),
    ("Data", Pair("data-")),
    ("On", General(false)),
    ("OnCustom", General(true)),
    ("Create", Pair("")),
    ("BoolAttr", NamedFlag),
  ]
  @ List.map(BuiltinsADT.Event.named, ~f=((ctor, name, kind)) =>
      (ctor, Handler(name, kind))
    );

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
/* A browser can execute a script element without any attributes. Exclude
   document loaders, page-wide metadata and SVG elements that can change
   other elements' attributes, in both Node and Keyed. */
let valid_tag = tag =>
  valid_name(~first=Char.is_alpha, ~rest=name_char, tag)
  && (
    switch (String.lowercase(tag)) {
    | "script"
    | "iframe"
    | "frame"
    | "frameset"
    | "embed"
    | "object"
    | "base"
    | "link"
    | "meta"
    | "style"
    | "applet"
    | "portal"
    | "animate"
    | "animatemotion"
    | "animatetransform"
    | "animatecolor"
    | "set"
    | "discard" => false
    /* Other syntactically valid tags keep their normal rendering. */
    | _ => true
    }
  );

/* Permit relative references and explicit HTTP(S), mailto and tel. Reject controls before
   inspecting the scheme, since browsers can ignore tabs and newlines in it.
   A colon in a path, query or fragment does not introduce a scheme. */
let allowed_url = value => {
  let s = String.strip(value);
  let rec scan = i =>
    i == String.length(s)
    || (
      switch (s.[i]) {
      | '/'
      | '?'
      | '#' => true
      | ':' =>
        let scheme = String.lowercase(String.prefix(s, i));
        List.mem(
          ["http", "https", "mailto", "tel"],
          scheme,
          ~equal=String.equal,
        );
      /* Continue to the end of the first path component. */
      | _ => scan(i + 1)
      }
    );
  String.for_all(value, ~f=c => Char.to_int(c) >= 32) && scan(0);
};

let valid_attr_name =
  valid_name(
    ~first=
      c => Char.is_alpha(c) || Char.equal(c, '_') || Char.equal(c, ':'),
    ~rest=c => name_char(c) || Char.equal(c, ':'),
  );
/* Raw event attributes contain browser code. Hazel's typed events have
   their own listener path. Reject embedded documents, custom upgrades and
   URL lists here instead of interpreting those languages. */
let named = (k: string, value: string): option(Attr.t) => {
  let key = String.lowercase(k);
  let allowed =
    valid_attr_name(k)
    && !String.is_prefix(key, ~prefix="on")
    && (
      switch (key) {
      | "srcdoc"
      | "is"
      | "srcset"
      | "imagesrcset"
      | "ping" => false
      | "href"
      | "src"
      | "xlink:href"
      | "action"
      | "formaction"
      | "poster"
      | "data"
      | "background"
      | "cite"
      | "longdesc"
      | "usemap"
      | "xml:base"
      | "codebase"
      | "manifest" => allowed_url(value)
      /* Other names carry ordinary attribute text. */
      | _ => true
      }
    );
  allowed ? Some(Attr.create(k, value)) : None;
};

let named_flag = arg => {
  let* parts = unbox(Tuple(2), arg);
  switch (parts) {
  | [k, b] =>
    let+ k = str(k)
    and+ b = unbox(Atom(Bool), b);
    (k, b);
  /* Tuple(2) unboxes only to two parts. */
  | _ => None
  };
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
  | "contenteditable"
  | "spellcheck" => Attr.create(name, Bool.to_string(b))
  | lower when String.is_prefix(lower, ~prefix="aria-") =>
    Attr.create(name, Bool.to_string(b))
  | _ => b ? Attr.create(name, name) : Attr.empty
  };

/* The argument of On and OnCustom: an event's name and its handler. */
let named_handler = arg => {
  let* parts = unbox(Tuple(2), arg);
  switch (parts) {
  | [event, handler] =>
    let* event = str(event);
    String.is_empty(event) ? None : Some((event, handler));
  /* Tuple(2) unboxes only to two parts. */
  | _ => None
  };
};

/* The event an attribute listens to, and whether it decides about the
   browser's own reaction. */
let event_of = (d: DHExp.t): option((string, bool)) => {
  let* (name, arg) = constructor_of(d);
  let* arg = arg;
  let* kind = lookup(attrs, name);
  switch (kind) {
  | Handler(event, _) => Some((event, false))
  | General(custom) =>
    let+ (event, _) = named_handler(arg);
    (event, custom);
  | Str(_)
  | Value
  | Flag(_)
  | BoolProp(_)
  | Num(_)
  | Strs(_)
  | Url(_)
  | Pair(_)
  | Pairs(_)
  | NamedFlag => None
  };
};

/* Whether an event is aimed at a field whose text the user edits, which
   has shortcuts of its own, as its undo, and takes dropped text by itself.
   :read-write is exactly those: no range, checkbox, button, submit, file or
   hidden input, and no contenteditable=false. */
let in_text_field = (evt): bool =>
  Js_of_ocaml.Js.(
    HazelDOMEvent.call(
      HazelDOMEvent.get(evt, "target"),
      "matches",
      [|
        Unsafe.inject(
          string(
            "textarea:read-write, input:read-write, [contenteditable]:read-write",
          ),
        ),
      |],
    )
  )
  |> Option.exists(~f=Js_of_ocaml.Js.to_bool);

/* The browser drops only where dragover is prevented, so an element that
   listens to drop prevents it, unless the program decides about dragover
   itself. The browser's own reaction to that drop, which can be to open a
   dropped link in place of the editor, is then prevented too. A text field
   takes a drop anyway, and inserts the text only if neither is prevented. */
let drop_target = (attrs: list(DHExp.t)): list(Attr.t) => {
  let events = List.filter_map(attrs, ~f=event_of);
  let drops =
    List.exists(events, ~f=((event, _)) => String.equal(event, "drop"));
  let decides =
    List.exists(events, ~f=((event, custom)) =>
      custom && String.equal(event, "dragover")
    );
  drops && !decides
    ? List.map(
        ["dragover", "drop"],
        ~f=
          listen(_, evt =>
            in_text_field(evt) ? Effect.Ignore : Effect.Prevent_default
          ),
      )
    : [];
};

let read_attr = (~tag, dom: t, d: DHExp.t): option(Attr.t) => {
  let* (name, arg) = constructor_of(d);
  let* arg = arg;
  let* kind = lookup(attrs, name);
  switch (kind) {
  | Str(mk) => Option.map(str(arg), ~f=mk)
  | Value =>
    /* An input needs the property once someone has typed in it. On
       progress and meter that property takes only finite numbers. Let
       the browser parse their attributes, even for an invalid string. */
    let+ s = str(arg);
    String.Caseless.equal(tag, "progress")
    || String.Caseless.equal(tag, "meter")
      ? Attr.create("value", s) : Attr.string_property("value", s);
  | Flag(attr) =>
    let+ b = unbox(Atom(Bool), arg);
    b ? attr : Attr.empty;
  | BoolProp(prop) =>
    let+ b = unbox(Atom(Bool), arg);
    WebUtil.bool_property(prop, b);
  | Num(html_name) =>
    let+ n = unbox(Atom(Int), arg);
    Attr.create(html_name, Bigint.to_string(n));
  | Strs(mk) => Option.map(each(str, arg), ~f=mk)
  | Url(key) =>
    let* value = str(arg);
    named(key, value);
  | Pair(prefix) =>
    let* (k, v) = pair(arg);
    named(prefix ++ k, v);
  | Pairs(mk) => Option.map(each(pair, arg), ~f=mk)
  | NamedFlag =>
    let* (k, b) = named_flag(arg);
    let+ _ = named(k, k);
    flag(k, b);
  | Handler(name, kind) => Some(named_event(name, kind, dom, arg))
  /* A general handler is a pair. A successful Tuple(2) read always
     has exactly two parts. */
  | General(custom) =>
    let+ (name, handler) = named_handler(arg);
    listen(name, evt =>
      send(~custom, dom, name, handler, HazelDOMEvent.general(name, evt))
    );
  };
};

/* An attribute HazelDOM does not draw is left off, and logged. */
let render_attr = (~log=prerr_endline, ~tag="", dom: t, d: DHExp.t): Attr.t =>
  switch (read_attr(~tag, dom, d)) {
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
        ? attrs @ [Attr.on_submit(_ => Effect.Prevent_default)] : attrs,
    kids,
  );

let elements = BuiltinsADT.HTML.elements;
let element_names: list(string) = List.map(~f=fst, elements);

/* The namespace an element is made in. */
type namespace =
  | Html
  | Svg
  | MathML;

/* The namespace of Node(tag, attrs, children), from the namespace its
   parent makes children in, as the browser's parser decides it: svg starts
   SVG, and an SVG element's children are SVG. So a, title or script is SVG
   inside an svg and HTML outside it, and every SVG tag (feBlend, animate,
   ...) is SVG without a list of them. An element made in the wrong
   namespace is inert and draws nothing. */
let namespace_of = (~parent: namespace, tag: string): namespace =>
  switch (parent) {
  | Svg => Svg
  | MathML => MathML
  | Html =>
    switch (tag) {
    | "svg" => Svg
    | "math" => MathML
    | _ => Html
    }
  };

/* Only HTML encodings make annotation-xml an HTML integration point. */
let html_annotation = attrs => {
  let encoding = d => {
    let* arg =
      switch (constructor_of(d)) {
      | Some(("Create", arg)) => arg
      /* Other constructors do not set the encoding attribute. */
      | _ => None
      };
    let* (key, value) = pair(arg);
    String.equal(key, "encoding") ? Some(value) : None;
  };
  Option.exists(items(attrs), ~f=xs =>
    Option.exists(List.find_map(List.rev(xs), ~f=encoding), ~f=value =>
      String.Caseless.equal(value, "text/html")
      || String.Caseless.equal(value, "application/xhtml+xml")
    )
  );
};

let kids_namespace = (~attrs=?, ns: namespace, tag: string): namespace =>
  switch (ns) {
  | Svg when String.equal(tag, "foreignObject") => Html
  | MathML
      when
        String.equal(tag, "annotation-xml")
        && Option.exists(attrs, ~f=html_annotation) =>
    Html
  | MathML
      when
        List.mem(["mi", "mo", "mn", "ms", "mtext"], tag, ~equal=String.equal) =>
    Html
  | MathML
  | Svg
  | Html => ns
  };

/* A keyed move in virtual_dom removes the child, then reinserts the
   same object. Removal leaves focus on the body, or on the root of the
   app, where Bonsai at once puts a focus that is lost. Give it back only
   if the old field survived and nothing beside the list took focus. */
let patch_with_focus =
    (patch, el: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)) => {
  open Js_of_ocaml;
  let active = () => Js.Opt.to_option(Dom_html.document##.activeElement);
  let before = active();
  let outer = moving^;
  moving := true;
  Exn.protect(
    ~finally=() => moving := outer,
    ~f=
      () => {
        let el = Node.Patch.apply_js_of_ocaml(patch, el);
        Option.iter(
          before,
          ~f=field => {
            let vacant =
              switch (active()) {
              | None => true
              | Some(now) =>
                Js.to_bool(now##contains((el :> Js.t(Dom.node))))
              };
            if (vacant
                && Js.to_bool(el##contains((field :> Js.t(Dom.node))))) {
              Js.Unsafe.coerce(field)##focus(
                Js.Unsafe.obj([|
                  ("preventScroll", Js.Unsafe.inject(Js._true)),
                |]),
              );
            };
          },
        );
        el;
      },
  );
};

/* MathML needs createElementNS, and a keyed list needs to preserve
   focus across the patch. In both cases virtual_dom still reconciles all
   attributes, listeners and children. */
let element = {
  open Js_of_ocaml;
  let id = Type_equal.Id.create(~name="HazelDOM", sexp_of_opaque);
  let empty = (ns, tag) =>
    switch (ns) {
    | Html
    | MathML => Node.create(tag, [])
    | Svg => Node.create_svg(tag, [])
    };
  let destroy = ((ns, tag, node), el) =>
    ignore(
      Node.Patch.apply_js_of_ocaml(
        Node.Patch.create(~previous=node, ~current=empty(ns, tag)),
        el,
      ),
    );
  (~keyed=false, ns, tag, attrs, children) => {
    let node =
      switch (ns) {
      | Html => html_element(tag, attrs, children)
      | Svg => Node.create_svg(tag, ~attrs, children)
      | MathML => Node.create(tag, ~attrs, children)
      };
    if (!keyed && !Poly.equal(ns, MathML)) {
      node;
    } else {
      let state = (ns, tag, node);
      let init = () => {
        let el =
          switch (ns) {
          | MathML =>
            let el =
              Dom_html.document##createElementNS(
                Js.string("http://www.w3.org/1998/Math/MathML"),
                Js.string(tag),
              );
            Node.Patch.apply_js_of_ocaml(
              Node.Patch.create(~previous=empty(ns, tag), ~current=node),
              el,
            );
          | Html
          | Svg => Node.to_dom_js_of_ocaml(node)
          };
        (state, el);
      };
      Node.widget_js_of_ocaml(
        ~id,
        ~vdom_for_testing=lazy(node),
        ~init,
        ~update=
          ((old_ns, old_tag, previous) as old, el) =>
            if (Poly.equal(old_ns, ns) && String.equal(old_tag, tag)) {
              let patch = Node.Patch.create(~previous, ~current=node);
              let apply =
                keyed ? patch_with_focus : Node.Patch.apply_js_of_ocaml;
              (state, apply(patch, el));
            } else {
              destroy(old, el);
              init();
            },
        ~destroy,
        (),
      );
    };
  };
};

/* Prefix keys, including "" and "__proto__", for virtual_dom's JS
   object index. A thunk can carry a key for a text node or a widget
   without introducing a wrapper element. */
let with_key = (key, node: Node.t): Node.t => {
  let key = ":" ++ key;
  switch (node) {
  | Element(el) => Element(Node.Element.with_key(el, key))
  | Text(_)
  | Widget(_)
  | Lazy(_)
  | None
  | Fragment(_) => Node.lazy_(~key, lazy(node))
  };
};

/* Where a node is not a value of type Html(m): a marked hole, rather than
   the term, which would swamp the widget. */
let error_node = (~parent: namespace, ~label): Node.t => {
  /* The browser includes the visible hole in an option's text. */
  Option.iter(label, ~f=buf => Stdlib.Buffer.add_char(buf, '?'));
  switch (parent) {
  | Html =>
    Node.span(
      ~attrs=[
        Attr.classes(["hazel-dom-error"]),
        Attr.title("Expected a value of type Html(?)"),
      ],
      [Node.text("?")],
    )
  | MathML =>
    element(
      MathML,
      "mtext",
      [Attr.class_("hazel-dom-error")],
      [Node.text("?")],
    )
  /* A span is inert inside an svg: there the mark is SVG text, its
     title a child, as SVG has it. Text sits above its y, which is 0 unless
     given: a line down, the mark is inside the svg and not cut off. */
  | Svg =>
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
    )
  };
};

/* Whether an attribute is a Value: it is set last, after the attributes
   that bound it (a range's Type, Min, Max, Step), which would otherwise
   fit it to the default range. */
let is_value_attr = (d: DHExp.t): bool =>
  switch (constructor_of(d)) {
  | Some(("Value", _)) => true
  /* Names are strings, an open set: any other, or none, is not Value. */
  | _ => false
  };

/* The string a list of attributes gives as its Value, if any. */
let value_in = (attrs: DHExp.t): option(string) => {
  let* items = items(attrs);
  List.find_map(items, ~f=d =>
    switch (constructor_of(d)) {
    | Some(("Value", Some(arg))) => str(arg)
    /* As in is_value_attr; and a Value without its argument gives none. */
    | _ => None
    }
  );
};

/* A file input's value is owned by the browser. Assigning any nonempty
   string throws, even when the control is changing from another type. */
let file_type = d =>
  switch (constructor_of(d)) {
  | Some(("Type", Some(arg))) =>
    Option.exists(str(arg), ~f=String.Caseless.equal("file"))
  | Some(("Create", Some(arg))) =>
    Option.exists(pair(arg), ~f=((key, value)) =>
      String.Caseless.equal(key, "type")
      && String.Caseless.equal(value, "file")
    )
  /* Only attributes setting type can make an input a file picker. */
  | _ => false
  };

/* A select's value names its first matching option in tree order. Each
   select owns a fresh predicate, shared with the options in its groups. */
let first_match = wanted => {
  let found = ref(false);
  value => {
    let matches = ! found^ && String.equal(wanted, value);
    if (matches) {
      found := true;
    };
    matches;
  };
};

/* An option without an explicit value uses its label with runs of
   ASCII whitespace collapsed, including across adjacent text nodes. */
let option_value = (attrs, text) => {
  let explicit = () => {
    let* attrs = items(attrs);
    List.find_map(attrs, ~f=d =>
      switch (constructor_of(d)) {
      | Some(("Create", Some(arg))) =>
        let* (name, value) = pair(arg);
        String.Caseless.equal(name, "value") ? Some(value) : None;
      | Some(("BoolAttr", Some(arg))) =>
        let* (name, present) = named_flag(arg);
        present && String.Caseless.equal(name, "value") ? Some(name) : None;
      /* Other attribute constructors do not supply a custom value. */
      | _ => None
      }
    );
  };
  switch (Option.first_some(value_in(attrs), explicit())) {
  | Some(value) => value
  | None =>
    String.split_on_chars(text(), ~on=[' ', '\t', '\n', '\r', '\012'])
    |> List.filter(~f=s => !String.is_empty(s))
    |> String.concat(~sep=" ")
  };
};

let option_attrs = (chosen, a, text, attrs) =>
  switch (chosen) {
  | None => attrs
  | Some(pick) =>
    attrs
    @ [WebUtil.bool_property("selected", pick(option_value(a, text)))]
  };

/* While drawing a custom option, collect descendant text in rendering
   order. A nested span can contribute to its label just like direct text. */
let rec read_elem =
        (
          dom: t,
          ~parent: namespace,
          ~chosen: option(string => bool),
          ~label: option(Stdlib.Buffer.t),
          ~key_again: string => unit,
          d: DHExp.t,
        )
        : option(Node.t) => {
  let attrs_of = (~without_value=false, ~tag="", d) =>
    Option.map(
      items(d),
      ~f=items => {
        let (values, others) = List.partition_tf(items, ~f=is_value_attr);
        List.map(
          without_value
          || String.Caseless.equal(tag, "input")
          && List.exists(others, ~f=file_type)
            ? others : others @ values,
          ~f=render_attr(~tag, dom),
        )
        @ drop_target(items);
      },
    );
  let kids_of = (~keyed=false, ~parent, ~chosen, ~label=label, d) => {
    let render = render_in(dom, ~parent, ~chosen, ~label, ~key_again);
    let+ kids = items(d);
    if (!keyed) {
      List.map(kids, ~f=render);
    } else {
      let seen = String.Hash_set.create();
      List.map(kids, ~f=pair =>
        switch (unbox(Tuple(2), pair)) {
        | Some([k, child]) =>
          switch (str(k)) {
          | None => error_node(~parent, ~label)
          /* Only the first sibling with a given key owns that key. */
          | Some(key) when Hash_set.mem(seen, key) =>
            key_again(key);
            render(child);
          | Some(key) =>
            Hash_set.add(seen, key);
            with_key(key, render(child));
          }
        /* A successfully unboxed pair always has a key and a child. */
        | Some(_)
        | None => error_node(~parent, ~label)
        }
      );
    };
  };
  let* (name, arg) = constructor_of(d);
  let* kind = lookup(elements, name);
  switch (kind, arg) {
  | (Text, Some(arg)) =>
    let+ text = str(arg);
    Option.iter(label, ~f=buf => Stdlib.Buffer.add_string(buf, text));
    Node.text(text);
  | (Break, None) => Some(Node.br())
  | (Leaf(tag), Some(arg)) =>
    let+ attrs = attrs_of(~tag, arg);
    Node.create(tag, ~attrs, []);
  | (Parent(tag), Some(arg)) =>
    let* parts = unbox(Tuple(2), arg);
    switch (parts) {
    | [a, k] =>
      let math = String.equal(tag, "math");
      let+ a = attrs_of(~tag, a)
      and+ k = kids_of(~parent=math ? MathML : Html, ~chosen, k);
      element(math ? MathML : Html, tag, a, k);
    /* Tuple(2) unboxes only to two parts. */
    | _ => None
    };
  /* virtual_dom sets a property before it draws the children, so a select
     whose own value is set has not yet the option it names, and shows
     another or none. Instead each Option under it, also in an optgroup, is
     told the Value and sets its own property. */
  | (Select, Some(arg)) =>
    let* parts = unbox(Tuple(2), arg);
    switch (parts) {
    | [a, k] =>
      let chosen = Option.map(value_in(a), ~f=first_match);
      let+ a = attrs_of(~without_value=Option.is_some(chosen), a)
      and+ k = kids_of(~parent=Html, ~chosen, k);
      Node.select(~attrs=a, k);
    /* Tuple(2) unboxes only to two parts. */
    | _ => None
    };
  | (Option, Some(arg)) =>
    let* parts = unbox(Tuple(2), arg);
    switch (parts) {
    | [a, s] =>
      let+ attrs = attrs_of(a)
      and+ s = str(s);
      Node.option(
        ~attrs=option_attrs(chosen, a, () => s, attrs),
        [Node.text(s)],
      );
    /* Tuple(2) unboxes only to two parts. */
    | _ => None
    };
  | (TextArea, Some(arg)) =>
    let* parts = unbox(Tuple(2), arg);
    switch (parts) {
    | [a, s] =>
      let+ a = attrs_of(a)
      and+ s = str(s);
      Node.textarea(~attrs=a @ [Attr.string_property("value", s)], []);
    /* Tuple(2) unboxes only to two parts. */
    | _ => None
    };
  | ((Custom | Keyed) as kind, Some(arg)) =>
    let keyed = Poly.equal(kind, Keyed);
    let* parts = unbox(Tuple(3), arg);
    switch (parts) {
    | [tag, a, k] =>
      let* tag = str(tag);
      let* _ = valid_tag(tag) ? Some() : None;
      let ns = namespace_of(~parent, tag);
      let select =
        Poly.equal(ns, Html) && String.Caseless.equal(tag, "select");
      let chosen = select ? Option.map(value_in(a), ~f=first_match) : chosen;
      let* attrs =
        attrs_of(~without_value=select && Option.is_some(chosen), ~tag, a);
      let kids =
        kids_of(~keyed, ~parent=kids_namespace(~attrs=a, ns, tag), ~chosen);
      switch (ns, chosen) {
      | (Html, Some(_)) when String.Caseless.equal(tag, "option") =>
        let text = Stdlib.Buffer.create(32);
        let+ nodes = kids(~label=Some(text), k);
        element(
          ~keyed,
          ns,
          tag,
          option_attrs(chosen, a, () => Stdlib.Buffer.contents(text), attrs),
          nodes,
        );
      | (Html | MathML | Svg, _) =>
        let+ nodes = kids(k);
        element(~keyed, ns, tag, attrs, nodes);
      };
    /* Tuple(3) unboxes only to three parts. */
    | _ => None
    };
  | (
      Text | Leaf(_) | Parent(_) | Select | Option | TextArea | Custom | Keyed,
      None,
    )
  | (Break, Some(_)) => None
  };
}
and render_in =
    (
      dom: t,
      ~parent: namespace,
      ~chosen: option(string => bool),
      ~label: option(Stdlib.Buffer.t),
      ~key_again: string => unit,
      d: DHExp.t,
    )
    : Node.t =>
  switch (read_elem(dom, ~parent, ~chosen, ~label, ~key_again, d)) {
  | Some(node) => node
  | None => error_node(~parent, ~label)
  };

/* What a livelit draws goes in an HTML element, its box. */
let key_warning = log => {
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
  key_again;
};
let render = (~log=prerr_endline, dom: t, d: DHExp.t): Node.t =>
  render_in(
    dom,
    ~parent=Html,
    ~chosen=None,
    ~label=None,
    ~key_again=key_warning(log),
    d,
  );
let read = (~log=prerr_endline, dom: t, d: DHExp.t): option(Node.t) =>
  read_elem(
    dom,
    ~parent=Html,
    ~chosen=None,
    ~label=None,
    ~key_again=key_warning(log),
    d,
  );

/* Keys typed into the box around what a livelit or projector draws stay
   out of the editor, but a shortcut (Ctrl or Cmd held) reaches it: after
   a drag a slider keeps focus, and Ctrl+Z must still undo the drag. A
   text field (a textarea, a text input, a contenteditable element) keeps
   its own shortcuts, as its undo. A slider is no text field. */
let keep_keys: Attr.t =
  Attr.on_keydown(evt => {
    let shortcut = Key.ctrl_held(evt) || Key.meta_held(evt);
    shortcut && !in_text_field(evt) ? Effect.Ignore : Effect.Stop_propagation;
  });
