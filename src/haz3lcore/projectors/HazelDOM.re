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
/* A failed cast is evidence that the enclosed data cannot be used here.
   Do not erase it just because a constructor has a familiar spelling. */
let readable = (d: DHExp.t) => {
  let value = DHExp.strip_value_layers(~casts=false, d);
  switch (value.term) {
  | Asc(_, _) when Ascriptions.is_finished(value) =>
    Some(DHExp.strip_value_wrappers(value))
  | Asc(_, _) => None
  /* Only casts can hide a failed check here. The reader checks the shape
     of every remaining term against the requested data constructor. */
  | _ => Some(value)
  };
};

let unbox = (request: Unboxing.unbox_request('a), d: DHExp.t): option('a) => {
  let* data = readable(d);
  switch (Unboxing.unbox(request, data)) {
  | Matches(x) => Some(x)
  | IndetMatch
  | DoesNotMatch => None
  };
};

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

/* Which constructor a value is, and its argument. Unboxing can only be
   asked whether a value is a constructor already named; drawing has to
   learn the name, to look it up in the tables below. */
let constructor_of = (d: DHExp.t): option((string, option(DHExp.t))) => {
  let* value = readable(d);
  switch (value.term) {
  | Constructor(name, _) => Some((name, None))
  | Ap(_, fn, arg) =>
    let* fn = readable(fn);
    switch (fn.term) {
    | Constructor(name, _) => Some((name, Some(arg)))
    /* Any other function applied is not a constructor value. */
    | _ => None
    };
  /* Only a constructor, alone or applied, is a constructor value; every
     other form of term, including any added later, is not one. */
  | _ => None
  };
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

/* The event still bubbles, as dev's built-in livelit views let it: the
   editor listens above, and stopping it here broke undo after a drag. */
let dispatch = (dom: t, msg: DHExp.t): Ui_effect.t(unit) => dom.inject(msg);

/* A handler that makes no msg dispatches nothing. */
let on_payload = (dom: t, what: string, handler, payload: DHExp.t) =>
  switch (msg_of(handler, payload)) {
  | Ok(msg) => dispatch(dom, msg)
  | Error(err) =>
    prerr_endline("HazelDOM: " ++ what ++ " handler error: " ++ err);
    Effect.Ignore;
  };

/* A payload-less handler is itself the msg, sent only when it is a value:
   a hole or an error hole there is no msg any update can read. */
let on_msg = (dom: t, h: DHExp.t) =>
  if (valid_message(h)) {
    dispatch(dom, h);
  } else {
    prerr_endline(
      "HazelDOM: handler is not a value: a hole or an error is in it",
    );
    Effect.Ignore;
  };

/* Event fields, read by name. A JS number is an OCaml float. */
let js_get = (evt, name: string) =>
  Js_of_ocaml.Js.Unsafe.get(evt, Js_of_ocaml.Js.string(name));
let js_num = (evt, name: string): float => js_get(evt, name);
let js_bool = (evt, name: string): bool =>
  Js_of_ocaml.Js.to_bool(js_get(evt, name));
let js_str = (evt, name: string): string =>
  Js_of_ocaml.Js.to_string(js_get(evt, name));

/* Labeled, as BuiltinsADT.Event declares the payloads. */
let field = (name: string, v: DHExp.t) => Exp.labeled(name, v);

let mods = evt => [
  field("ctrl", Exp.bool(js_bool(evt, "ctrlKey"))),
  field("shift", Exp.bool(js_bool(evt, "shiftKey"))),
  field("alt", Exp.bool(js_bool(evt, "altKey"))),
  field("meta", Exp.bool(js_bool(evt, "metaKey"))),
];

let mouse_event = (evt): DHExp.t =>
  Exp.tuple_entries([
    field("x", Exp.float(js_num(evt, "clientX"))),
    field("y", Exp.float(js_num(evt, "clientY"))),
    field("button", Exp.int(int_of_float(js_num(evt, "button")))),
    ...mods(evt),
  ]);

let key_event = (evt): DHExp.t =>
  Exp.tuple_entries([
    field("key", Exp.string(js_str(evt, "key"))),
    field("code", Exp.string(js_str(evt, "code"))),
    ...mods(evt),
  ]);

/* The pointer relative to the element the handler is on, as an (x, y)
   pair of whole pixels: what a widget needs to read events on its own
   surface. Measured against currentTarget's box, not offsetX/offsetY,
   which jump when the pointer crosses a child. */
let relative_pos = (evt): DHExp.t => {
  let target = js_get(evt, "currentTarget");
  let (x, y) =
    if (Js_of_ocaml.Js.Opt.test(target)) {
      let rect =
        Js_of_ocaml.Js.Unsafe.meth_call(
          target,
          "getBoundingClientRect",
          [||],
        );
      (
        js_num(evt, "clientX") -. js_num(rect, "left"),
        js_num(evt, "clientY") -. js_num(rect, "top"),
      );
    } else {
      (js_num(evt, "offsetX"), js_num(evt, "offsetY"));
    };
  let px = f => Exp.int(int_of_float(Float.round(f)));
  Exp.tuple([px(x), px(y)]);
};

let on_mouse = (dom, handler, evt) =>
  on_payload(dom, "mouse", handler, mouse_event(evt));
let on_mouse_at = (dom, handler, evt) =>
  on_payload(dom, "mouse", handler, relative_pos(evt));
let on_key = (dom, handler, evt) =>
  on_payload(dom, "keyboard", handler, key_event(evt));
let on_text = (dom, handler, _evt, text: string) =>
  on_payload(dom, "input", handler, Exp.string(text));

/* virtual_dom's text handlers read value only on form controls. A browser
   sends input to the editing host instead when its contents are editable.
   Keep the listener on the node so bubbling and repeated handlers work. */
module Editable =
  Attr.Hooks.Make_js_of_ocaml({
    open Js_of_ocaml;
    module Input = {
      type t = (string, Js.t(Dom_html.event) => Ui_effect.t(unit));
      let sexp_of_t = ((name, _): t) => Sexplib0.Sexp.Atom(name);
      let combine = ((name, f), (_, g)) => (
        name,
        e => Effect.Many([f(e), g(e)]),
      );
    };
    module State = {
      type t = (Dom_html.event_listener_id, ref(Input.t));
    };
    let init = ((name, _) as input, el) => {
      let current = ref(input);
      let listener =
        Dom_html.addEventListener(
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
          Js._false,
        );
      (listener, current);
    };
    let on_mount = `Do_nothing;
    let update = (~old_input as _, ~new_input, (_, current), _) =>
      current := new_input;
    let destroy = (_, (listener, _), _) =>
      Dom_html.removeEventListener(listener);
  });

let editable_id = Editable.For_testing.type_id;

let text_handler = (name, control, dom, handler) => {
  let editable = evt => {
    let target = js_get(evt, "target");
    if (Js_of_ocaml.Js.Opt.test(target)
        && js_bool(target, "isContentEditable")) {
      on_text(dom, handler, evt, js_str(target, "textContent"));
    } else {
      Effect.Ignore;
    };
  };
  Attr.many([
    control(on_text(dom, handler)),
    Attr.create_hook("editable-" ++ name, Editable.create((name, editable))),
  ]);
};

/* How an attribute's argument is read and drawn. */
type attr =
  | Str(string => Attr.t)
  /* present when true, absent when false */
  | Flag(Attr.t)
  /* a bool property, set both ways: once the user has changed the field,
     the browser stops showing the attribute */
  | BoolProp(string)
  /* an Int, drawn as the named attribute */
  | Num(string)
  | Strs(list(string) => Attr.t)
  | Pair(((string, string)) => Attr.t)
  | Pairs(list((string, string)) => Attr.t)
  /* (name, present) */
  | NamedFlag
  /* the argument is the handler */
  | Handler((t, DHExp.t) => Attr.t);

let attrs: list((string, attr)) = [
  ("Id", Str(s => Attr.id(s))),
  ("Class", Str(s => Attr.class_(s))),
  ("Classes", Strs(ss => Attr.classes(ss))),
  ("Disabled", Flag(Attr.disabled)),
  ("Placeholder", Str(s => Attr.placeholder(s))),
  /* The property, not the attribute: once someone has typed into an
     input, the browser stops showing the attribute, so an update made by
     the attribute cannot reset the field. */
  ("Value", Str(s => Attr.string_property("value", s))),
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
  (
    "Style",
    Pairs(
      kvs =>
        List.map(kvs, ~f=((k, v)) => k ++ ": " ++ v)
        |> String.concat(~sep=";")
        |> Attr.create("style"),
    ),
  ),
  ("Data", Pair(((k, v)) => Attr.create("data-" ++ k, v))),
  /* No payload: the handler IS the msg. */
  ("OnClick", Handler((dom, h) => Attr.on_click(_ => on_msg(dom, h)))),
  (
    "OnDoubleClick",
    Handler((dom, h) => Attr.on_double_click(_ => on_msg(dom, h))),
  ),
  (
    "OnMouseEnter",
    Handler((dom, h) => Attr.on_mouseenter(_ => on_msg(dom, h))),
  ),
  (
    "OnMouseLeave",
    Handler((dom, h) => Attr.on_mouseleave(_ => on_msg(dom, h))),
  ),
  ("OnFocus", Handler((dom, h) => Attr.on_focus(_ => on_msg(dom, h)))),
  ("OnBlur", Handler((dom, h) => Attr.on_blur(_ => on_msg(dom, h)))),
  /* Not the browser's own submit, which reloads the page. */
  (
    "OnSubmit",
    Handler(
      (dom, h) =>
        Attr.on_submit(_ =>
          Effect.Many([Effect.Prevent_default, on_msg(dom, h)])
        ),
    ),
  ),
  (
    "OnMouseDown",
    Handler((dom, h) => Attr.on_mousedown(on_mouse(dom, h))),
  ),
  ("OnMouseUp", Handler((dom, h) => Attr.on_mouseup(on_mouse(dom, h)))),
  (
    "OnMouseMove",
    Handler((dom, h) => Attr.on_mousemove(on_mouse(dom, h))),
  ),
  ("OnClickAt", Handler((dom, h) => Attr.on_click(on_mouse_at(dom, h)))),
  (
    "OnMouseDownAt",
    Handler((dom, h) => Attr.on_mousedown(on_mouse_at(dom, h))),
  ),
  (
    "OnMouseMoveAt",
    Handler((dom, h) => Attr.on_mousemove(on_mouse_at(dom, h))),
  ),
  (
    "OnMouseUpAt",
    Handler((dom, h) => Attr.on_mouseup(on_mouse_at(dom, h))),
  ),
  ("OnKeyDown", Handler((dom, h) => Attr.on_keydown(on_key(dom, h)))),
  ("OnKeyUp", Handler((dom, h) => Attr.on_keyup(on_key(dom, h)))),
  ("OnInput", Handler(text_handler("input", Attr.on_input))),
  ("OnChange", Handler(text_handler("change", Attr.on_change))),
  ("Create", Pair(((k, v)) => Attr.create(k, v))),
  ("BoolAttr", NamedFlag),
];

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
let valid_tag = valid_name(~first=Char.is_alpha, ~rest=name_char);
let valid_attr_name =
  valid_name(
    ~first=
      c => Char.is_alpha(c) || Char.equal(c, '_') || Char.equal(c, ':'),
    ~rest=c => name_char(c) || Char.equal(c, ':'),
  );
let named = (k: string): option(string) =>
  valid_attr_name(k) ? Some(k) : None;

let named_flag = arg => {
  let* parts = unbox(Tuple(2), arg);
  switch (parts) {
  | [k, b] =>
    let+ k = Option.bind(str(k), ~f=named)
    and+ b = unbox(Atom(Bool), b);
    (k, b);
  /* Tuple(2) unboxes only to two parts. */
  | _ => None
  };
};

let read_attr = (dom: t, d: DHExp.t): option(Attr.t) => {
  let* (name, arg) = constructor_of(d);
  let* arg = arg;
  let* kind = lookup(attrs, name);
  switch (kind) {
  | Str(mk) => Option.map(str(arg), ~f=mk)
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
  | Pair(mk) =>
    let* (k, v) = pair(arg);
    /* Data's name goes after data-, so it too must be a name's rest. */
    let+ _ = named(String.equal(name, "Data") ? "data-" ++ k : k);
    mk((k, v));
  | Pairs(mk) => Option.map(each(pair, arg), ~f=mk)
  | NamedFlag =>
    let+ (k, b) = named_flag(arg);
    b ? Attr.create(k, k) : Attr.empty;
  | Handler(mk) => Some(mk(dom, arg))
  };
};

/* An attribute HazelDOM does not draw is left off, and logged. */
let render_attr = (dom: t, d: DHExp.t): Attr.t =>
  switch (read_attr(dom, d)) {
  | Some(attr) => attr
  | None =>
    prerr_endline(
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

/* How an element's argument is read and drawn. */
type elem =
  /* (attrs, children) */
  | Parent((list(Attr.t), list(Node.t)) => Node.t)
  /* attrs */
  | Leaf(list(Attr.t) => Node.t)
  /* (attrs, text) */
  | Labeled((list(Attr.t), string) => Node.t)
  /* text */
  | Text
  /* no argument */
  | Break
  /* (attrs, children): a Select, whose Value picks an Option under it */
  | Select
  /* (attrs, text): an Option, picked by the Select it is under */
  | Option
  /* (tag, attrs, children) */
  | Custom;

let elements: list((string, elem)) = [
  ("Text", Text),
  ("Div", Parent((attrs, kids) => Node.div(~attrs, kids))),
  ("Span", Parent((attrs, kids) => Node.span(~attrs, kids))),
  ("P", Parent((attrs, kids) => Node.p(~attrs, kids))),
  ("Pre", Parent((attrs, kids) => Node.pre(~attrs, kids))),
  ("Code", Parent((attrs, kids) => Node.code(~attrs, kids))),
  ("Blockquote", Parent((attrs, kids) => Node.blockquote(~attrs, kids))),
  ("H1", Parent((attrs, kids) => Node.h1(~attrs, kids))),
  ("H2", Parent((attrs, kids) => Node.h2(~attrs, kids))),
  ("H3", Parent((attrs, kids) => Node.h3(~attrs, kids))),
  ("H4", Parent((attrs, kids) => Node.h4(~attrs, kids))),
  ("H5", Parent((attrs, kids) => Node.h5(~attrs, kids))),
  ("H6", Parent((attrs, kids) => Node.h6(~attrs, kids))),
  ("Ul", Parent((attrs, kids) => Node.ul(~attrs, kids))),
  ("Ol", Parent((attrs, kids) => Node.ol(~attrs, kids))),
  ("Li", Parent((attrs, kids) => Node.li(~attrs, kids))),
  ("Form", Parent(html_element("form"))),
  ("Label", Parent((attrs, kids) => Node.label(~attrs, kids))),
  ("Input", Leaf(attrs => Node.input(~attrs, ()))),
  (
    "TextArea",
    /* The property, as for Value. */
    Labeled(
      (attrs, s) =>
        Node.textarea(
          ~attrs=attrs @ [Attr.string_property("value", s)],
          [],
        ),
    ),
  ),
  ("Button", Parent((attrs, kids) => Node.button(~attrs, kids))),
  ("Select", Select),
  ("Option", Option),
  ("Anchor", Parent((attrs, kids) => Node.a(~attrs, kids))),
  ("Img", Leaf(attrs => Node.create("img", ~attrs, []))),
  ("Table", Parent((attrs, kids) => Node.table(~attrs, kids))),
  ("Thead", Parent((attrs, kids) => Node.thead(~attrs, kids))),
  ("Tbody", Parent((attrs, kids) => Node.tbody(~attrs, kids))),
  ("Tr", Parent((attrs, kids) => Node.tr(~attrs, kids))),
  ("Th", Parent((attrs, kids) => Node.th(~attrs, kids))),
  ("Td", Parent((attrs, kids) => Node.td(~attrs, kids))),
  ("Header", Parent((attrs, kids) => Node.create("header", ~attrs, kids))),
  ("Footer", Parent((attrs, kids) => Node.create("footer", ~attrs, kids))),
  ("Nav", Parent((attrs, kids) => Node.create("nav", ~attrs, kids))),
  ("Main", Parent((attrs, kids) => Node.create("main", ~attrs, kids))),
  (
    "Section",
    Parent((attrs, kids) => Node.create("section", ~attrs, kids)),
  ),
  (
    "Article",
    Parent((attrs, kids) => Node.create("article", ~attrs, kids)),
  ),
  ("Aside", Parent((attrs, kids) => Node.create("aside", ~attrs, kids))),
  ("Br", Break),
  ("Hr", Leaf(attrs => Node.create("hr", ~attrs, []))),
  ("Node", Custom),
];

let element_names: list(string) = List.map(~f=fst, elements);

/* The namespace an element is made in. */
type namespace =
  | Html
  | Svg;

/* The namespace of Node(tag, attrs, children), from the namespace its
   parent makes children in, as the browser's parser decides it: svg starts
   SVG, and an SVG element's children are SVG. So a, title or script is SVG
   inside an svg and HTML outside it, and every SVG tag (feBlend, animate,
   ...) is SVG without a list of them. An element made in the wrong
   namespace is inert and draws nothing. */
let namespace_of = (~parent: namespace, tag: string): namespace =>
  switch (parent) {
  | Svg => Svg
  | Html => String.equal(tag, "svg") ? Svg : Html
  };

/* The namespace an element makes its children in: its own, except that
   foreignObject holds HTML. (The parser makes HTML in SVG's desc and title
   too, which draw nothing.) */
let kids_namespace = (ns: namespace, tag: string): namespace =>
  switch (ns) {
  | Svg when String.equal(tag, "foreignObject") => Html
  | Svg
  | Html => ns
  };

/* Where a node is not a value of type Html(m): a marked hole, rather than
   the term, which would swamp the widget. */
let error_node = (~parent: namespace): Node.t =>
  switch (parent) {
  | Html =>
    Node.span(
      ~attrs=[
        Attr.classes(["hazel-dom-error"]),
        Attr.title("Expected a value of type Html(?)"),
      ],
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
          d: DHExp.t,
        )
        : option(Node.t) => {
  let attrs_of = (~without_value=false, ~input=false, d) =>
    Option.map(
      items(d),
      ~f=items => {
        let (values, others) = List.partition_tf(items, ~f=is_value_attr);
        List.map(
          without_value || input && List.exists(others, ~f=file_type)
            ? others : others @ values,
          ~f=render_attr(dom),
        );
      },
    );
  let kids_of = (~parent, ~chosen, ~label=label, d) =>
    Option.map(
      items(d),
      ~f=List.map(~f=render_in(dom, ~parent, ~chosen, ~label)),
    );
  let* (name, arg) = constructor_of(d);
  let* kind = lookup(elements, name);
  switch (kind, arg) {
  | (Text, Some(arg)) =>
    let+ text = str(arg);
    Option.iter(label, ~f=buf => Stdlib.Buffer.add_string(buf, text));
    Node.text(text);
  | (Break, None) => Some(Node.br())
  | (Leaf(mk), Some(arg)) =>
    Option.map(attrs_of(~input=String.equal(name, "Input"), arg), ~f=mk)
  | (Parent(mk), Some(arg)) =>
    let* parts = unbox(Tuple(2), arg);
    switch (parts) {
    | [a, k] =>
      /* A named element is an HTML one, so its children are HTML. */
      let+ a = attrs_of(a)
      and+ k = kids_of(~parent=Html, ~chosen, k);
      mk(a, k);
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
  | (Labeled(mk), Some(arg)) =>
    let* parts = unbox(Tuple(2), arg);
    switch (parts) {
    | [a, s] =>
      let+ a = attrs_of(a)
      and+ s = str(s);
      mk(a, s);
    /* Tuple(2) unboxes only to two parts. */
    | _ => None
    };
  | (Custom, Some(arg)) =>
    let* parts = unbox(Tuple(3), arg);
    switch (parts) {
    | [tag, a, k] =>
      let* tag = str(tag);
      let* _ = valid_tag(tag) ? Some() : None;
      /* MathML is a namespace of its own, which virtual_dom cannot make:
         made as HTML, a formula loses its layout, so it is a marked hole. */
      let* _ = String.equal(tag, "math") ? None : Some();
      let ns = namespace_of(~parent, tag);
      let select =
        Poly.equal(ns, Html) && String.Caseless.equal(tag, "select");
      let chosen = select ? Option.map(value_in(a), ~f=first_match) : chosen;
      let* attrs =
        attrs_of(
          ~without_value=select && Option.is_some(chosen),
          ~input=String.Caseless.equal(tag, "input"),
          a,
        );
      let kids = kids_of(~parent=kids_namespace(ns, tag), ~chosen);
      switch (ns, chosen) {
      | (Html, Some(_)) when String.Caseless.equal(tag, "option") =>
        let text = Stdlib.Buffer.create(32);
        let+ nodes = kids(~label=Some(text), k);
        html_element(
          tag,
          option_attrs(chosen, a, () => Stdlib.Buffer.contents(text), attrs),
          nodes,
        );
      | (Html, _) =>
        let+ nodes =
          kids(
            ~label=String.Caseless.equal(tag, "script") ? None : label,
            k,
          );
        html_element(tag, attrs, nodes);
      | (Svg, _) =>
        let+ nodes = kids(k);
        Node.create_svg(tag, ~attrs, nodes);
      };
    /* Tuple(3) unboxes only to three parts. */
    | _ => None
    };
  | (Text | Leaf(_) | Parent(_) | Select | Option | Labeled(_) | Custom, None)
  | (Break, Some(_)) => None
  };
}
and render_in =
    (
      dom: t,
      ~parent: namespace,
      ~chosen: option(string => bool),
      ~label: option(Stdlib.Buffer.t),
      d: DHExp.t,
    )
    : Node.t =>
  switch (read_elem(dom, ~parent, ~chosen, ~label, d)) {
  | Some(node) => node
  | None => error_node(~parent)
  };

/* What a livelit draws goes in an HTML element, its box. */
let render = (dom: t, d: DHExp.t): Node.t =>
  render_in(dom, ~parent=Html, ~chosen=None, ~label=None, d);

/* Whether a key event is aimed at a field whose text the user edits,
   which has shortcuts of its own, as its undo. :read-write is exactly
   those: no range, checkbox, button, submit, file or hidden input, and no
   contenteditable=false. */
let in_text_field = (evt): bool =>
  Js_of_ocaml.Js.(
    to_bool(
      Unsafe.meth_call(
        Unsafe.get(evt, "target"),
        "matches",
        [|
          Unsafe.inject(
            string(
              "textarea:read-write, input:read-write, [contenteditable]:read-write",
            ),
          ),
        |],
      ),
    )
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
