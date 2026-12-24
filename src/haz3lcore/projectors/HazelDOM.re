/* Uses Effect.Prevent_default, deprecated in virtual_dom v0.18 (#3124). */
[@alert "-deprecated"];

open Virtual_dom.Vdom;
open Language;
open IdTagged.FreshGrammar;
open MvuShape;

/* Renders an HTML value (BuiltinsADT.HTML) to the page. Only the
   constructors below are drawn: an element or attribute the renderer
   does not know draws as an error, never as raw markup. Event handlers
   are values; firing one makes a msg, which goes to `inject`, and what
   the host does with it is up to the host. From livelits-mvp-core2's
   HazelDOM.re, without its splices and its app (State/Syntax) commits. */

type t = {inject: DHExp.t => Ui_effect.t(unit)};

/* The msg a payload event makes: the handler applied to the payload. */
let msg_of = (handler: DHExp.t, payload: DHExp.t): result(DHExp.t, string) =>
  safe_evaluate(Exp.ap(Forward, handler, payload));

let dispatch = (dom: t, msg: DHExp.t): Ui_effect.t(unit) =>
  Effect.Many([Effect.Stop_propagation, dom.inject(msg)]);

/* A handler that errs dispatches nothing: never send garbage. */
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

let mods = evt => [
  field("ctrl", Exp.bool(js_bool(evt, "ctrlKey"))),
  field("shift", Exp.bool(js_bool(evt, "shiftKey"))),
  field("alt", Exp.bool(js_bool(evt, "altKey"))),
  field("meta", Exp.bool(js_bool(evt, "metaKey"))),
];

/* A MouseEvent value (BuiltinsADT.Event.mouse). */
let mouse_event = (evt): DHExp.t =>
  Exp.tuple([
    field("x", Exp.float(js_num(evt, "clientX"))),
    field("y", Exp.float(js_num(evt, "clientY"))),
    field("button", Exp.int(int_of_float(js_num(evt, "button")))),
    ...mods(evt),
  ]);

/* A KeyEvent value (BuiltinsADT.Event.key). */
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

/* Attributes whose argument is a string, by constructor. */
let string_attrs: list((string, string => Attr.t)) = [
  ("Id", s => Attr.id(s)),
  ("Class", s => Attr.class_(s)),
  ("Placeholder", s => Attr.placeholder(s)),
  /* The property as well as the attribute: once someone has typed into
     an input, the browser stops showing the attribute, so an update made
     by the attribute alone cannot reset the field. */
  (
    "Value",
    s => Attr.many([Attr.value(s), Attr.string_property("value", s)]),
  ),
  ("Href", s => Attr.href(s)),
  ("Src", s => Attr.create("src", s)),
  ("Title", s => Attr.title(s)),
  ("Target", s => Attr.create("target", s)),
  ("Type", s => Attr.type_(s)),
  ("Name", s => Attr.name(s)),
  ("Min", s => Attr.create("min", s)),
  ("Max", s => Attr.create("max", s)),
  ("Step", s => Attr.create("step", s)),
  ("Pattern", s => Attr.create("pattern", s)),
  ("Width", s => Attr.create("width", s)),
  ("Height", s => Attr.create("height", s)),
];

/* Boolean attributes: present when true, absent when false. */
let bool_attrs: list((string, Attr.t)) = [
  ("Disabled", Attr.disabled),
  ("Checked", Attr.checked),
  ("Selected", Attr.create("selected", "selected")),
  ("ReadOnly", Attr.create("readonly", "readonly")),
  ("Required", Attr.create("required", "required")),
  ("AutoFocus", Attr.autofocus(true)),
];

let int_attrs: list((string, string)) = [
  ("MaxLength", "maxlength"),
  ("ColSpan", "colspan"),
  ("RowSpan", "rowspan"),
];

/* Events, by constructor, given the handler. */
let event_attrs: list((string, (t, DHExp.t) => Attr.t)) = [
  /* No payload: the handler IS the msg. */
  ("OnClick", (dom, h) => Attr.on_click(_ => dispatch(dom, h))),
  (
    "OnDoubleClick",
    (dom, h) => Attr.on_double_click(_ => dispatch(dom, h)),
  ),
  ("OnMouseEnter", (dom, h) => Attr.on_mouseenter(_ => dispatch(dom, h))),
  ("OnMouseLeave", (dom, h) => Attr.on_mouseleave(_ => dispatch(dom, h))),
  ("OnFocus", (dom, h) => Attr.on_focus(_ => dispatch(dom, h))),
  ("OnBlur", (dom, h) => Attr.on_blur(_ => dispatch(dom, h))),
  /* Not the browser's own submit, which reloads the page. */
  (
    "OnSubmit",
    (dom, h) =>
      Attr.on_submit(_ =>
        Effect.Many([Effect.Prevent_default, dispatch(dom, h)])
      ),
  ),
  ("OnMouseDown", (dom, h) => Attr.on_mousedown(on_mouse(dom, h))),
  ("OnMouseUp", (dom, h) => Attr.on_mouseup(on_mouse(dom, h))),
  ("OnMouseMove", (dom, h) => Attr.on_mousemove(on_mouse(dom, h))),
  ("OnClickAt", (dom, h) => Attr.on_click(on_mouse_at(dom, h))),
  ("OnMouseDownAt", (dom, h) => Attr.on_mousedown(on_mouse_at(dom, h))),
  ("OnMouseMoveAt", (dom, h) => Attr.on_mousemove(on_mouse_at(dom, h))),
  ("OnMouseUpAt", (dom, h) => Attr.on_mouseup(on_mouse_at(dom, h))),
  ("OnKeyDown", (dom, h) => Attr.on_keydown(on_key(dom, h))),
  ("OnKeyUp", (dom, h) => Attr.on_keyup(on_key(dom, h))),
  ("OnInput", (dom, h) => Attr.on_input(on_text(dom, h))),
  ("OnChange", (dom, h) => Attr.on_change(on_text(dom, h))),
];

let lookup = (table, name) =>
  List.Assoc.find(table, ~equal=String.equal, name);

let render_attr = (dom: t, d: DHExp.t): Attr.t => {
  let err = () => {
    prerr_endline(
      "HazelDOM: not an attribute: "
      ++ (
        switch (of_constructor(d)) {
        | Some((name, _)) => name
        | None => "<not a constructor>"
        }
      ),
    );
    Attr.empty;
  };
  switch (of_constructor(d)) {
  | None => err()
  | Some((name, arg)) =>
    switch (
      lookup(string_attrs, name),
      lookup(bool_attrs, name),
      lookup(int_attrs, name),
      lookup(event_attrs, name),
    ) {
    | (Some(mk), _, _, _) =>
      switch (of_string(arg)) {
      | Some(s) => mk(s)
      | None => err()
      }
    | (_, Some(attr), _, _) =>
      switch (of_bool(arg)) {
      | Some(true) => attr
      | Some(false) => Attr.empty
      | None => err()
      }
    | (_, _, Some(html_name), _) =>
      switch (of_int(arg)) {
      | Some(n) => Attr.create(html_name, string_of_int(n))
      | None => err()
      }
    | (_, _, _, Some(mk)) => mk(dom, arg)
    | (None, None, None, None) =>
      switch (name) {
      | "Classes" =>
        switch (of_string_list(arg)) {
        | Some(ss) => Attr.classes(ss)
        | None => err()
        }
      | "Style" =>
        switch (of_list(arg)) {
        | Some(styles) =>
          styles
          |> List.filter_map(~f=of_pair)
          |> List.map(~f=((k, v)) => k ++ ": " ++ v)
          |> String.concat(~sep=";")
          |> Attr.create("style")
        | None => err()
        }
      | "Data" =>
        switch (of_pair(arg)) {
        | Some((k, v)) => Attr.create("data-" ++ k, v)
        | None => err()
        }
      | "Create" =>
        switch (of_pair(arg)) {
        | Some((k, v)) => Attr.create(k, v)
        | None => err()
        }
      | "BoolAttr" =>
        switch (of_string_bool_pair(arg)) {
        | Some((k, true)) => Attr.create(k, k)
        | Some((_, false)) => Attr.empty
        | None => err()
        }
      | _ => err()
      }
    }
  };
};

/* The attributes rendered by a case of their own above. */
let other_attrs = ["Classes", "Style", "Data", "Create", "BoolAttr"];

let attr_names: list(string) =
  List.map(~f=fst, string_attrs)
  @ List.map(~f=fst, bool_attrs)
  @ List.map(~f=fst, int_attrs)
  @ List.map(~f=fst, event_attrs)
  @ other_attrs;

/* Elements of (attrs, children), by constructor. */
let parent_elems: list((string, (list(Attr.t), list(Node.t)) => Node.t)) = [
  ("Div", (attrs, kids) => Node.div(~attrs, kids)),
  ("Span", (attrs, kids) => Node.span(~attrs, kids)),
  ("P", (attrs, kids) => Node.p(~attrs, kids)),
  ("Pre", (attrs, kids) => Node.pre(~attrs, kids)),
  ("Code", (attrs, kids) => Node.code(~attrs, kids)),
  ("Blockquote", (attrs, kids) => Node.blockquote(~attrs, kids)),
  ("H1", (attrs, kids) => Node.h1(~attrs, kids)),
  ("H2", (attrs, kids) => Node.h2(~attrs, kids)),
  ("H3", (attrs, kids) => Node.h3(~attrs, kids)),
  ("H4", (attrs, kids) => Node.h4(~attrs, kids)),
  ("H5", (attrs, kids) => Node.h5(~attrs, kids)),
  ("H6", (attrs, kids) => Node.h6(~attrs, kids)),
  ("Ul", (attrs, kids) => Node.ul(~attrs, kids)),
  ("Ol", (attrs, kids) => Node.ol(~attrs, kids)),
  ("Li", (attrs, kids) => Node.li(~attrs, kids)),
  ("Form", (attrs, kids) => Node.create("form", ~attrs, kids)),
  ("Label", (attrs, kids) => Node.label(~attrs, kids)),
  ("Button", (attrs, kids) => Node.button(~attrs, kids)),
  ("Select", (attrs, kids) => Node.select(~attrs, kids)),
  ("Anchor", (attrs, kids) => Node.a(~attrs, kids)),
  ("Table", (attrs, kids) => Node.table(~attrs, kids)),
  ("Thead", (attrs, kids) => Node.thead(~attrs, kids)),
  ("Tbody", (attrs, kids) => Node.tbody(~attrs, kids)),
  ("Tr", (attrs, kids) => Node.tr(~attrs, kids)),
  ("Th", (attrs, kids) => Node.th(~attrs, kids)),
  ("Td", (attrs, kids) => Node.td(~attrs, kids)),
  ("Header", (attrs, kids) => Node.create("header", ~attrs, kids)),
  ("Footer", (attrs, kids) => Node.create("footer", ~attrs, kids)),
  ("Nav", (attrs, kids) => Node.create("nav", ~attrs, kids)),
  ("Main", (attrs, kids) => Node.create("main", ~attrs, kids)),
  ("Section", (attrs, kids) => Node.create("section", ~attrs, kids)),
  ("Article", (attrs, kids) => Node.create("article", ~attrs, kids)),
  ("Aside", (attrs, kids) => Node.create("aside", ~attrs, kids)),
];

/* Elements of attrs alone. */
let leaf_elems: list((string, list(Attr.t) => Node.t)) = [
  ("Input", attrs => Node.input(~attrs, ())),
  ("Img", attrs => Node.create("img", ~attrs, [])),
  ("Hr", attrs => Node.create("hr", ~attrs, [])),
];

/* Elements rendered by a case of their own below. */
let other_elems = ["Text", "Br", "TextArea", "Option", "Node"];

let element_names: list(string) =
  List.map(~f=fst, parent_elems) @ List.map(~f=fst, leaf_elems) @ other_elems;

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

let is_svg_tag = (tag: string): bool =>
  List.mem(svg_tags, tag, ~equal=String.equal);

/* What draws where a node is not well formed: a hole, marked, rather
   than the term, which would swamp the widget. */
let error_node = (): Node.t =>
  Node.span(~attrs=[Attr.classes(["hazel-dom-error"])], [Node.text("?")]);

let rec render = (dom: t, d: DHExp.t): Node.t => {
  let attrs = d =>
    switch (of_list(d)) {
    | Some(items) => Some(List.map(items, ~f=render_attr(dom)))
    | None => None
    };
  let kids = d =>
    switch (of_list(d)) {
    | Some(items) => Some(List.map(items, ~f=render(dom)))
    | None => None
    };
  switch (of_constructor(d)) {
  | None => error_node()
  | Some((name, arg)) =>
    switch (lookup(parent_elems, name), lookup(leaf_elems, name)) {
    | (Some(mk), _) =>
      switch (of_tuple(arg)) {
      | Some([a, k]) =>
        switch (attrs(a), kids(k)) {
        | (Some(a), Some(k)) => mk(a, k)
        | _ => error_node()
        }
      | _ => error_node()
      }
    | (_, Some(mk)) =>
      switch (attrs(arg)) {
      | Some(a) => mk(a)
      | None => error_node()
      }
    | (None, None) =>
      switch (name, of_tuple(arg)) {
      | ("Text", _) =>
        switch (of_string(arg)) {
        | Some(s) => Node.text(s)
        | None => error_node()
        }
      | ("Br", _) => Node.br()
      | ("TextArea", Some([a, s])) =>
        switch (attrs(a), of_string(s)) {
        | (Some(a), Some(s)) =>
          /* The property too, as for Value. */
          Node.textarea(
            ~attrs=a @ [Attr.value(s), Attr.string_property("value", s)],
            [],
          )
        | _ => error_node()
        }
      | ("Option", Some([a, s])) =>
        switch (attrs(a), of_string(s)) {
        | (Some(a), Some(s)) => Node.option(~attrs=a, [Node.text(s)])
        | _ => error_node()
        }
      | ("Node", Some([tag, a, k])) =>
        switch (of_string(tag), attrs(a), kids(k)) {
        | (Some(tag), Some(a), Some(k)) =>
          is_svg_tag(tag)
            ? Node.create_svg(tag, ~attrs=a, k)
            : Node.create(tag, ~attrs=a, k)
        | _ => error_node()
        }
      | _ => error_node()
      }
    }
  };
};
