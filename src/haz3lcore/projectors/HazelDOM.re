/* Uses Effect.Prevent_default, deprecated in virtual_dom v0.18 (#3124). */
[@alert "-deprecated"];

open Util;
open OptUtil.Syntax;
open Virtual_dom.Vdom;
open Language;
open IdTagged.FreshGrammar;

/* Renders a value of type HTML (BuiltinsADT.HTML) to the page. Only the
   constructors in the tables below are drawn; anything else draws as a
   marked hole, never as raw markup, so the sum types are the whole list
   of what a livelit may put on the page. From livelits-mvp-core2's
   HazelDOM.re, without its splices and its app (State/Syntax) commits. */

type t = {inject: DHExp.t => Ui_effect.t(unit)};

/* A value's parts, read with Unboxing. An indet part (a hole, say) is no
   more drawable than a part of the wrong form. */
let unbox = (request: Unboxing.unbox_request('a), d: DHExp.t): option('a) =>
  switch (Unboxing.unbox(request, DHExp.strip_value_wrappers(d))) {
  | Matches(x) => Some(x)
  | IndetMatch
  | DoesNotMatch => None
  };

let str = d => unbox(Atom(String), d);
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
  let* items = unbox(ListLit, d);
  Option.all(List.map(items, ~f=read));
};

/* Which constructor a value is, and its argument. Unboxing can only be
   asked whether a value is a constructor already named; drawing has to
   learn the name, to look it up in the tables below. */
let constructor_of = (d: DHExp.t): option((string, option(DHExp.t))) =>
  switch (DHExp.strip_value_wrappers(d).term) {
  | Constructor(name, _) => Some((name, None))
  | Ap(_, fn, arg) =>
    switch (DHExp.strip_value_wrappers(fn).term) {
    | Constructor(name, _) => Some((name, Some(arg)))
    /* Any other function applied is not a constructor value. */
    | _ => None
    }
  /* Only a constructor, alone or applied, is a constructor value; every
     other form of term, including any added later, is not one. */
  | _ => None
  };

/* The msg a payload event makes: the handler applied to the payload. */
let msg_of = (handler: DHExp.t, payload: DHExp.t): result(DHExp.t, string) =>
  try(
    Ok(
      fst(
        Evaluator.evaluate(
          ~env=Builtins.env_init,
          Exp.ap(Forward, handler, payload),
        ),
      ),
    )
  ) {
  | exn => Error(Exn.to_string(exn))
  };

/* The event still bubbles, as dev's built-in livelit views let it: the
   editor listens above, and stopping it here broke undo after a drag. */
let dispatch = (dom: t, msg: DHExp.t): Ui_effect.t(unit) => dom.inject(msg);

/* A handler that raises dispatches nothing. */
let on_payload = (dom: t, what: string, handler, payload: DHExp.t) =>
  switch (msg_of(handler, payload)) {
  | Ok(msg) => dispatch(dom, msg)
  | Error(err) =>
    prerr_endline("HazelDOM: " ++ what ++ " handler error: " ++ err);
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
let field = (name: string, v: DHExp.t): DHExp.t =>
  Exp.tup_label(Exp.label(name), v);

let mods = evt => [
  field("ctrl", Exp.bool(js_bool(evt, "ctrlKey"))),
  field("shift", Exp.bool(js_bool(evt, "shiftKey"))),
  field("alt", Exp.bool(js_bool(evt, "altKey"))),
  field("meta", Exp.bool(js_bool(evt, "metaKey"))),
];

let mouse_event = (evt): DHExp.t =>
  Exp.tuple([
    field("x", Exp.float(js_num(evt, "clientX"))),
    field("y", Exp.float(js_num(evt, "clientY"))),
    field("button", Exp.int(int_of_float(js_num(evt, "button")))),
    ...mods(evt),
  ]);

let key_event = (evt): DHExp.t =>
  Exp.tuple([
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

/* How an attribute's argument is read and drawn. */
type attr =
  | Str(string => Attr.t)
  /* present when true, absent when false */
  | Flag(Attr.t)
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
  ("Checked", Flag(Attr.checked)),
  ("Selected", Flag(Attr.create("selected", "selected"))),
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
  ("OnClick", Handler((dom, h) => Attr.on_click(_ => dispatch(dom, h)))),
  (
    "OnDoubleClick",
    Handler((dom, h) => Attr.on_double_click(_ => dispatch(dom, h))),
  ),
  (
    "OnMouseEnter",
    Handler((dom, h) => Attr.on_mouseenter(_ => dispatch(dom, h))),
  ),
  (
    "OnMouseLeave",
    Handler((dom, h) => Attr.on_mouseleave(_ => dispatch(dom, h))),
  ),
  ("OnFocus", Handler((dom, h) => Attr.on_focus(_ => dispatch(dom, h)))),
  ("OnBlur", Handler((dom, h) => Attr.on_blur(_ => dispatch(dom, h)))),
  /* Not the browser's own submit, which reloads the page. */
  (
    "OnSubmit",
    Handler(
      (dom, h) =>
        Attr.on_submit(_ =>
          Effect.Many([Effect.Prevent_default, dispatch(dom, h)])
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
  ("OnInput", Handler((dom, h) => Attr.on_input(on_text(dom, h)))),
  ("OnChange", Handler((dom, h) => Attr.on_change(on_text(dom, h)))),
  ("Create", Pair(((k, v)) => Attr.create(k, v))),
  ("BoolAttr", NamedFlag),
];

let attr_names: list(string) = List.map(~f=fst, attrs);

/* Over constructor names, an open set: a name not in the table is not
   one HazelDOM draws. */
let lookup = (table, name) =>
  List.Assoc.find(table, ~equal=String.equal, name);

let read_attr = (dom: t, d: DHExp.t): option(Attr.t) => {
  let* (name, arg) = constructor_of(d);
  let* arg = arg;
  let* kind = lookup(attrs, name);
  switch (kind) {
  | Str(mk) => Option.map(str(arg), ~f=mk)
  | Flag(attr) =>
    let+ b = unbox(Atom(Bool), arg);
    b ? attr : Attr.empty;
  | Num(html_name) =>
    let+ n = unbox(Atom(Int), arg);
    Attr.create(html_name, Bigint.to_string(n));
  | Strs(mk) => Option.map(each(str, arg), ~f=mk)
  | Pair(mk) => Option.map(pair(arg), ~f=mk)
  | Pairs(mk) => Option.map(each(pair, arg), ~f=mk)
  | NamedFlag =>
    let* parts = unbox(Tuple(2), arg);
    switch (parts) {
    | [k, b] =>
      let+ k = str(k)
      and+ b = unbox(Atom(Bool), b);
      b ? Attr.create(k, k) : Attr.empty;
    /* Tuple(2) unboxes only to two parts. */
    | _ => None
    };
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
  ("Form", Parent((attrs, kids) => Node.create("form", ~attrs, kids))),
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
  ("Select", Parent((attrs, kids) => Node.select(~attrs, kids))),
  ("Option", Labeled((attrs, s) => Node.option(~attrs, [Node.text(s)]))),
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

/* Tags Node(tag, attrs, children) makes in the SVG namespace, where
   createElement would make an inert element that draws nothing. Names
   HTML shares (a, script, style) stay HTML. */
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
  "foreignObject",
  "desc",
  "title",
];

/* Where a node is not a value of type HTML: a marked hole, rather than
   the term, which would swamp the widget. */
let error_node = (): Node.t =>
  Node.span(
    ~attrs=[
      Attr.classes(["hazel-dom-error"]),
      Attr.title("Expected a value of type HTML"),
    ],
    [Node.text("?")],
  );

let rec read_elem = (dom: t, d: DHExp.t): option(Node.t) => {
  let attrs_of = d =>
    Option.map(unbox(ListLit, d), ~f=List.map(~f=render_attr(dom)));
  let kids_of = d =>
    Option.map(unbox(ListLit, d), ~f=List.map(~f=render(dom)));
  let* (name, arg) = constructor_of(d);
  let* kind = lookup(elements, name);
  switch (kind, arg) {
  | (Text, Some(arg)) => Option.map(str(arg), ~f=s => Node.text(s))
  | (Break, None) => Some(Node.br())
  | (Leaf(mk), Some(arg)) => Option.map(attrs_of(arg), ~f=mk)
  | (Parent(mk), Some(arg)) =>
    let* parts = unbox(Tuple(2), arg);
    switch (parts) {
    | [a, k] =>
      let+ a = attrs_of(a)
      and+ k = kids_of(k);
      mk(a, k);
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
      let+ tag = str(tag)
      and+ a = attrs_of(a)
      and+ k = kids_of(k);
      List.mem(svg_tags, tag, ~equal=String.equal)
        ? Node.create_svg(tag, ~attrs=a, k) : Node.create(tag, ~attrs=a, k);
    /* Tuple(3) unboxes only to three parts. */
    | _ => None
    };
  | (Text | Leaf(_) | Parent(_) | Labeled(_) | Custom, None)
  | (Break, Some(_)) => None
  };
}
and render = (dom: t, d: DHExp.t): Node.t =>
  switch (read_elem(dom, d)) {
  | Some(node) => node
  | None => error_node()
  };

/* Whether a key event is aimed at a field that edits text, which has
   shortcuts of its own. A range, a checkbox or a button does not. */
let in_text_field = (evt): bool =>
  Js_of_ocaml.Js.(
    to_bool(
      Unsafe.meth_call(
        Unsafe.get(evt, "target"),
        "matches",
        [|
          Unsafe.inject(
            string(
              "textarea, [contenteditable], input:not([type=range]):not([type=checkbox]):not([type=radio]):not([type=button]):not([type=color])",
            ),
          ),
        |],
      ),
    )
  );

/* Keys typed into a drawn control stay out of the editor, but a shortcut
   (Ctrl or Cmd held) reaches it: after a drag a slider keeps focus, and
   Ctrl+Z must still undo the drag. A text field keeps its own shortcuts,
   as its undo. */
let keep_keys: Attr.t =
  Attr.on_keydown(evt =>
    (Key.ctrl_held(evt) || Key.meta_held(evt)) && !in_text_field(evt)
      ? Effect.Ignore : Effect.Stop_propagation
  );
