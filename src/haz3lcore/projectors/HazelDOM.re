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
   HazelDOM.re, without its app (State/Syntax) commits. */

/* Where a fired handler's msg goes, and what a handler that makes none
   does, given the handler and why. */
type t = {
  /* Check the original handler before applying even its first argument. */
  check_handler: DHExp.t => option(string),
  inject: DHExp.t => Ui_effect.t(unit),
  no_msg: (DHExp.t, string) => Ui_effect.t(unit),
  splice_view: (string, option(DHExp.t)) => option(Node.t),
};

let no_splices = (_, _) => None;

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
  let* (items, _) = unbox(ListLit, d);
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

/* A handler runs inside the browser's event, so past this it is dropped. */
let handler_step_limit = 100000;

/* Whether a finished evaluation's result is a value. A function is one,
   whatever its body; but evaluation has by now taken off the closure
   around it, and ValueChecker takes a function with none for a step still
   to make. So each function is put out of sight first. Every other form
   is listed, so that a new function-like one must be decided here. */
let is_value = (d: DHExp.t): bool =>
  ValueChecker.is_value(
    Language.Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          | Fun(_)
          | TypFun(_)
          | FixF(_) => Exp.tuple([])
          | Invalid(_)
          | EmptyHole
          | MultiHole(_)
          | DynamicErrorHole(_)
          | Deferral(_)
          | Undefined
          | Atom(_)
          | DrvQuote(_)
          | ListLit(_)
          | Constructor(_)
          | Tuple(_)
          | LabelLit(_)
          | Dot(_)
          | LivelitName(_)
          | Var(_)
          | Let(_)
          | Theorem(_)
          | ProofObject(_)
          | Forall(_)
          | TyAlias(_)
          | Use(_)
          | Ap(_)
          | TypAp(_)
          | DeferredAp(_)
          | If(_)
          | Seq(_)
          | Test(_)
          | HintedTest(_)
          | Filter(_)
          | Closure(_)
          | Parens(_)
          | Projector(_)
          | Splice(_)
          | Cons(_)
          | ListConcat(_)
          | UnOp(_)
          | BinOp(_)
          | BuiltinFun(_)
          | Match(_)
          | TupleExtension(_)
          | Asc(_)
          | Module(_)
          | ModuleExp(_) => continue(e)
          },
      d,
    ),
  );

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
    (~env=Builtins.env_init, handler: DHExp.t, payload: DHExp.t)
    : result(DHExp.t, string) =>
  try(
    switch (
      Evaluator.evaluate_and_limit(
        ~step_limit=handler_step_limit,
        ~env,
        Exp.ap(Forward, handler, payload),
      )
    ) {
    | LimitedCompleted((msg, _)) when is_value(msg) => Ok(msg)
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
let with_handler = (dom: t, handler, run) =>
  switch (dom.check_handler(handler)) {
  | Some(reason) => dom.no_msg(handler, reason)
  | None => run()
  };

let dispatch = (dom: t, msg: DHExp.t): Ui_effect.t(unit) =>
  with_handler(dom, msg, () => dom.inject(msg));

/* A root Div can reserve a block in editor units. Both dimensions
   must be explicit so ordinary inline controls keep their normal size. */
let block_size = (html: DHExp.t): option(Util.ProjectorShape.t) => {
  let* (name, payload) = constructor_of(html);
  let* args = payload;
  let* parts = unbox(Tuple(2), args);
  switch (name, parts) {
  | ("Div", [attrs, _]) =>
    let* (items, _) = unbox(ListLit, attrs);
    let dimension = (key, suffix, limit) =>
      List.find_map(
        items,
        ~f=attr => {
          let* (tag, value) = constructor_of(attr);
          let* value = value;
          let* text = str(value);
          let* number = String.chop_suffix(text, ~suffix);
          let* n = Int.of_string_opt(number);
          String.equal(tag, key) && n > 0 && n <= limit ? Some(n) : None;
        },
      );
    let* width = dimension("Width", "ch", 160);
    let+ height = dimension("Height", "lh", 80);
    {
      Util.ProjectorShape.horizontal: width,
      vertical: Block(height - 1),
    };
  /* A non-Div or malformed element has no block request. */
  | _ => None
  };
};

/* A handler that makes no msg dispatches nothing, and hands why to
   no_msg. */
let on_payload = (dom: t, what: string, handler, payload: DHExp.t) =>
  with_handler(dom, handler, () =>
    switch (msg_of(handler, payload)) {
    | Ok(msg) => dom.inject(msg)
    | Error(err) =>
      prerr_endline("HazelDOM: " ++ what ++ " handler error: " ++ err);
      dom.no_msg(handler, err);
    }
  );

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

/* How an attribute's argument is read and drawn. */
type attr =
  | Str(string => Attr.t)
  /* present when true, absent when false */
  | Flag(Attr.t)
  /* A controlled field must also receive false. */
  | BoolProp(string)
  /* an Int, drawn as the named attribute */
  | Num(string)
  | Strs(list(string) => Attr.t)
  | Pair(((string, string)) => Attr.t)
  | Pairs(list((string, string)) => Attr.t)
  /* (name, present) */
  | NamedFlag
  | Surface
  | SurfaceScope
  | OnSurface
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
  ("Surface", Surface),
  ("SurfaceScope", SurfaceScope),
  ("OnSurface", OnSurface),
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

let read_attr = (~compiled, ~scope, dom: t, d: DHExp.t): option(Attr.t) => {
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
  | SurfaceScope =>
    let+ enabled = unbox(Atom(Bool), arg);
    enabled ? HazelEvents.boundary(scope) : Attr.empty;
  | OnSurface =>
    let* parts = unbox(Tuple(2), arg);
    switch (parts) {
    | [kind, route] =>
      let* kind = str(kind);
      let+ route = Result.ok(HazelJitValue.surface_snapshot(route));
      HazelEvents.attr(scope, kind, route);
    | _ => None
    };
  | Surface =>
    let* parts = unbox(Tuple(4), arg);
    switch (parts) {
    | [driver, protocol, snapshot, handler] =>
      let* driver = str(driver);
      let* version = unbox(Atom(Int), protocol);
      let+ protocol = Bigint.to_int(version);
      switch (compiled) {
      | None => Attr.create("data-surface-error", "compiled view required")
      | Some(view) =>
        HazelSurface.attr({
          scope,
          driver,
          protocol,
          view,
          snapshot,
          emit: s =>
            Bonsai.Effect.Expert.handle(
              ~on_exn=raise,
              on_payload(dom, "surface", handler, Exp.string(s)),
            ),
        })
      };
    /* Tuple(4) unboxes only to four parts. */
    | _ => None
    };
  | Handler(mk) => Some(mk(dom, arg))
  };
};

/* An attribute HazelDOM does not draw is left off, and logged. */
let render_attr = (~compiled, ~scope, dom: t, d: DHExp.t): Attr.t =>
  switch (read_attr(~compiled, ~scope, dom, d)) {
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
  | Custom
  /* SpliceRef((id, value)): the splice's code */
  | SpliceCode
  /* SpliceRef((id, value)): the value */
  | SpliceValue;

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
  ("Splice", SpliceCode),
  ("SpliceResult", SpliceValue),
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

/* Where a node is not a value of type HTML: a marked hole, rather than
   the term, which would swamp the widget. */
let error_node = (~reason="Expected a value of type HTML", ()): Node.t =>
  Node.span(
    ~attrs=[Attr.classes(["hazel-dom-error"]), Attr.title(reason)],
    [Node.text("?")],
  );

/* ~parent is the namespace d's parent makes its children in. */
let rec read_elem =
        (dom: t, ~compiled, ~editors, ~scope, ~parent: namespace, d: DHExp.t)
        : option(Node.t) => {
  let scope = ref(scope);
  let attrs_of = d =>
    Option.map(
      unbox(ListLit, d),
      ~f=((attrs, _)) => {
        /* Scope covers every attribute on this element regardless of order. */
        let starts_scope = attr =>
          switch (constructor_of(attr)) {
          | Some(("SurfaceScope", Some(flag))) =>
            Option.value(unbox(Atom(Bool), flag), ~default=false)
          | _ => false
          };
        if (Option.is_some(compiled) && List.exists(attrs, ~f=starts_scope)) {
          scope := HazelEvents.create();
        };
        List.map(attrs, ~f=render_attr(~compiled, ~scope=scope^, dom));
      },
    );
  let kids_of = (~parent, d) =>
    Option.map(unbox(ListLit, d), ~f=((kids, _)) =>
      List.map(
        kids,
        ~f=render_in(dom, ~compiled, ~editors, ~scope=scope^, ~parent),
      )
    );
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
      /* A named element is an HTML one, so its children are HTML. */
      let* a = attrs_of(a);
      let+ k = kids_of(~parent=Html, k);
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
      let* tag = str(tag);
      let ns = namespace_of(~parent, tag);
      let* a = attrs_of(a);
      let+ k = kids_of(~parent=kids_namespace(ns, tag), k);
      switch (ns) {
      | Html => Node.create(tag, ~attrs=a, k)
      | Svg => Node.create_svg(tag, ~attrs=a, k)
      };
    /* Tuple(3) unboxes only to three parts. */
    | _ => None
    };
  /* Keyed, wrapper and all, so a redraw keeps the sub-editor it holds. */
  | (SpliceCode, Some(arg)) =>
    let* (id, _) = UserLivelitEval.of_splice_ref(arg);
    /* Only one interactive editor may own this id in a drawing.
       Share the check across all descendants, but reset it on redraw. */
    if (Hash_set.mem(editors, id)) {
      Some(
        error_node(
          ~reason="This splice already has an editor in this view.",
          (),
        ),
      );
    } else {
      let+ node = dom.splice_view(id, None);
      Hash_set.add(editors, id);
      Node.div(
        ~key="livelit-splice-" ++ id,
        ~attrs=[Attr.classes(["livelit-splice"])],
        [node],
      );
    };
  | (SpliceValue, Some(arg)) =>
    let* (id, value) = UserLivelitEval.of_splice_ref(arg);
    let+ node = dom.splice_view(id, Some(value));
    /* A read-only result may appear several times among siblings. */
    Node.span(~attrs=[Attr.classes(["livelit-splice-result"])], [node]);
  | (SpliceCode | SpliceValue, None)
  | (Text | Leaf(_) | Parent(_) | Labeled(_) | Custom, None)
  | (Break, Some(_)) => None
  };
}
and render_in =
    (dom: t, ~compiled, ~editors, ~scope, ~parent: namespace, d: DHExp.t)
    : Node.t =>
  switch (read_elem(dom, ~compiled, ~editors, ~scope, ~parent, d)) {
  | Some(node) => node
  | None => error_node()
  };

/* What a livelit draws goes in an HTML element, its box. */
let render = (~compiled=?, dom: t, d: DHExp.t): Node.t =>
  render_in(
    dom,
    ~compiled,
    ~editors=Hash_set.create((module String)),
    ~scope=HazelEvents.create(),
    ~parent=Html,
    d,
  );

let read = (dom: t, d: DHExp.t): option(Node.t) =>
  read_elem(
    dom,
    ~compiled=None,
    ~editors=Hash_set.create((module String)),
    ~scope=HazelEvents.create(),
    ~parent=Html,
    d,
  );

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

/* Whether a key event is aimed at a splice's sub-editor, whose keys are
   the editor's own: they go up to the root editor, which acts on them in
   the splice. Keys go to the element with focus, which is asked rather
   than the event, whose target a test's made-up event may not have. */
let in_splice_editor = (_evt): bool =>
  Js_of_ocaml.Js.(
    to_bool(
      Unsafe.js_expr(
        "(typeof document !== 'undefined' && document.activeElement !== null && typeof document.activeElement.closest === 'function' && document.activeElement.closest('.splice-editor') !== null)",
      ),
    )
  );

/* Keys typed into the box around what a livelit or projector draws stay
   out of the editor, but a shortcut (Ctrl or Cmd held) reaches it: after
   a drag a slider keeps focus, and Ctrl+Z must still undo the drag. A
   text field (a textarea, a text input, a contenteditable element) keeps
   its own shortcuts, as its undo. A slider is no text field. Keys typed
   in a splice in the box, shortcuts and all, are the editor's. */
let keep_keys: Attr.t =
  Attr.on_keydown(evt => {
    let shortcut = Key.ctrl_held(evt) || Key.meta_held(evt);
    in_splice_editor(evt) || shortcut && !in_text_field(evt)
      ? Effect.Ignore : Effect.Stop_propagation;
  });
