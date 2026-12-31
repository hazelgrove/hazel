open Alcotest;
open Haz3lcore;
open Language;

module H = Virtual_dom_test_helpers.Node_helpers;

/* What a livelit draws, as a value: small programs, what they mean, and
   what HazelDOM draws for them. */

/* Both constructor tables are the sum bodies before binding m. */
let variant_names = (ty: Typ.t): list(string) =>
  switch (Typ.get_sum_constructors(Ctx.empty, ty)) {
  | Some(sm) =>
    List.filter_map(
      sm,
      ~f=
        fun
        | ConstructorMap.Variant(c, _, _) => Some(c)
        | BadEntry(_) => None,
    )
  /* A different type shape would make the comparison meaningless. */
  | None => fail("expected a sum of constructors")
  };

let sorted = l => List.sort(l, ~compare=String.compare);

let allowed_tests = [
  test_case("the attribute table covers the Attr constructors", `Quick, () =>
    check(
      list(string),
      "attributes",
      sorted(variant_names(BuiltinsADT.HTML.attr)),
      sorted(HazelDOM.attr_names),
    )
  ),
];

/* Programs, and whether they are well typed. */
let typing_table: list((string, bool)) = [
  ({|let greeting : Html(()) = Div([], [Text("hi")]) in greeting|}, true),
  (
    {|type Msg = + Inc + Dec in let greeting : Html(()) = Div([], [Text("hi")]) in Div([], [greeting]) : Html(Msg)|},
    false,
  ),
  ({|OnCheck(fun b -> b) : Attr(Bool)|}, true),
  ({|OnCheck(fun b -> b) : Attr(String)|}, false),
  ({|OnWheel(fun e -> e.deltaY) : Attr(Float)|}, true),
  ({|OnPointerMove(fun e -> e.pressure) : Attr(Int)|}, false),
  ({|On("dragover", fun e -> e.drag.text) : Attr(String)|}, true),
  ({|On("scroll", fun e -> e.scroll.top) : Attr(String)|}, false),
  (
    {|OnCustom("keydown", fun e -> (message=e.keyboard.key, preventDefault=true, stopPropagation=false)) : Attr(String)|},
    true,
  ),
  (
    {|OnCustom("click", fun e -> (message=1, preventDefault=1, stopPropagation=false)) : Attr(Int)|},
    false,
  ),
  ({|Text("hi") : Html(())|}, true),
  (
    {|Div([Class("box"), Style([("color", "red")])], [H1([], [Text("Title")]), Br, Hr([])]) : Html(())|},
    true,
  ),
  (
    {|Input([Type("range"), Value("5"), OnInput(fun s -> int_of_string(s))]) : Html(Int)|},
    true,
  ),
  (
    {|Node("svg", [Create("width", "10")], [Node("circle", [], [])]) : Html(())|},
    true,
  ),
  (
    {|Button([OnClick(1), OnKeyDown(fun e -> e.key)], [Text("go")]) : Html(Int)|},
    false,
  ),
  ({|OnMouseDownAt(fun (x, y) -> x + y) : Attr(Int)|}, true),
  (
    {|type Msg = + Inc + Dec in Div([], [Button([OnClick(Inc)], [Text("+")])]) : Html(Msg)|},
    true,
  ),
  (
    {|type Msg = + Inc + Dec in Div([], [Button([OnClick(5)], [Text("+")])]) : Html(Msg)|},
    false,
  ),
  ({|OnInput(fun s -> s) : Attr(Int)|}, false),
  ({|Button([OnClick(1)], [Text("go")])|}, true),
  ({|Text(1) : Html(())|}, false),
  ({|Div([], [Class("x")]) : Html(())|}, false),
  ({|Input([Text("x")]) : Html(())|}, false),
  ({|Node("div", [], [Button([OnClick("x")], [])]) : Html(Int)|}, false),
  ({|Input([OnChange(fun s -> s)]) : Html(Int)|}, false),
  ({|Img : Html(())|}, false),
];

let typing_tests =
  List.map(typing_table, ~f=((src, ok)) =>
    test_case(src, `Quick, () =>
      check(
        bool,
        "well typed",
        ok,
        List.is_empty(
          Test_Statics_Prelude.errors(
            Test_Statics_Prelude.statics(
              Test_Statics_Prelude.parse_exp(src),
            ),
          ),
        ),
      )
    )
  );

/* Programs over HTML values, and their answers. */
let eval_table: list((string, string)) = [
  (
    {|type Op = + Sub(Int, Int) in case Sub(5, 3) | Sub(a, b) => a - b end|},
    "2",
  ),
  ({|type Clock = + Time(Int) in case Time(6) | Time(h) => h end|}, "6"),
  (
    {|case Div([], [Text("a"), Text("b")]) | Div(_, [Text(x), Text(y)]) => x ++ y | _ => "" end|},
    {|"ab"|},
  ),
  (
    {|let row = fun s -> Li([], [Text(s)]) in case Ul([], [row("x")]) | Ul(_, [Li(_, [Text(s)])]) => s | _ => "?" end|},
    {|"x"|},
  ),
  (
    {|case Input([Value("7")]) | Input([Value(v)]) => int_of_string(v) | _ => 0 end|},
    "7",
  ),
];

let eval_tests =
  List.map(eval_table, ~f=((src, expected)) =>
    test_case(src, `Quick, () =>
      Test_Evaluator_Prelude.parse_and_evaluate_test(expected, src)
    )
  );

/* A drawn node, briefly: tag[attributes]{properties}(children), text in
   quotes. Attributes and properties are sorted: their order is
   virtual_dom's, not the program's. */
let rec shape = (node: H.t): string => {
  let group = (l, open_, close) =>
    switch (List.sort(l, ~compare=String.compare)) {
    | [] => ""
    | l => open_ ++ String.concat(~sep=",", l) ++ close
    };
  switch (node) {
  | Text(s) => "'" ++ s ++ "'"
  | Element({
      tag_name,
      key,
      attributes,
      string_properties,
      bool_properties,
      children,
      _,
    }) =>
    tag_name
    ++ Option.value(key, ~default="")
    ++ group(List.map(attributes, ~f=((k, v)) => k ++ "=" ++ v), "[", "]")
    ++ group(
         List.map(string_properties, ~f=((k, v)) => k ++ "=" ++ v)
         @ List.map(bool_properties, ~f=((k, b)) =>
             k ++ "=" ++ string_of_bool(b)
           ),
         "{",
         "}",
       )
    ++ (
      switch (children) {
      | [] => ""
      | kids =>
        "(" ++ String.concat(~sep=" ", List.map(kids, ~f=shape)) ++ ")"
      }
    )
  | Widget => "widget"
  };
};

let ignore_msgs: HazelDOM.t = {
  HazelDOM.inject: _ => Virtual_dom.Vdom.Effect.Ignore,
};

let draw = (html: DHExp.t): string =>
  HazelDOM.render(ignore_msgs, html) |> H.unsafe_convert_exn |> shape;

/* Programs, and what HazelDOM draws for their values. */
let render_table: list((string, string)) = [
  (
    {|Anchor([Href("blocked:test"), Src("blocked:test"),Create("ACTION","blocked:test"), Create("formAction","blocked:test"), Create("xlink:href","blocked:test"),Create("data","blocked:test"), Create("ping","blocked:test")],[])|},
    "a[ping=blocked:test]",
  ),
  (
    {|Video([Create("poster","blocked:test")],[Source([Create("srcset","blocked:test 2x")])])|},
    "video[poster=blocked:test](source[srcset=blocked:test 2x])",
  ),
  (
    {|Keyed("div",[],[(?,Text("known")),("b",Text("ok"))])|},
    "div(span[class=hazel-dom-error,title=Expected a value of type Html(?)]('?') 'known' 'ok')",
  ),
  (
    {|TextArea([Id("known"),Value("x")],?)|},
    "textarea[data-hazel-dom-error=?,id=known]{value=x}",
  ),
  ({|TextArea([],?)|}, "textarea[data-hazel-dom-error=?]{value=?}"),
  ({|Option([Value("b")],?)|}, "option[data-hazel-dom-error=?,value=b]('?')"),
  (
    {|Div([OnClick(1)] @ ?, [Text("prefix")] @ ?)|},
    "div[data-hazel-dom-error=?]('prefix' span[class=hazel-dom-error,title=Expected a value of type Html(?)]('?'))",
  ),
  (
    {|Input([Type("file"),Type("text"),Value("x")])|},
    "input[type=text]{value=x}",
  ),
  ({|Input([Type("text"),Type("file"),Value("x")])|}, "input[type=file]"),
  (
    {|Div([Style([("color","red")]),Style([("background","pink")])],[])|},
    "div[style=color: red;background: pink]",
  ),
  (
    {|type Foo = + Text in let f : ? = Text in f("oops")|},
    "span[class=hazel-dom-error,title=Expected a value of type Html(?)]('?')",
  ),
  (
    {|type Foo = + Br(Int) in Br|},
    "span[class=hazel-dom-error,title=Expected a value of type Html(?)]('?')",
  ),
  ({|Div(?,[Text("hi")])|}, "div[data-hazel-dom-error=?]('hi')"),
  (
    {|Div([Class("box")],Text("ok") :: ?)|},
    "div[class=box]('ok' span[class=hazel-dom-error,title=Expected a value of type Html(?)]('?'))",
  ),
  (
    {|Div([Classes(["box",?]),Style(("color","red") :: ?)],[])|},
    "div[class=box,data-hazel-dom-error=?,style=color: red]",
  ),
  (
    {|html_map(Div(Class("box") :: ?, Text("ok") :: ?), fun x -> 1)|},
    "div[class=box,data-hazel-dom-error=?]('ok' span[class=hazel-dom-error,title=Expected a value of type Html(?)]('?'))",
  ),
  (
    {|Details([BoolAttr("open", true)], [Summary([], [Strong([], [Text("now")])]), Time([Create("datetime", "12:00")], [Em([], [Text("noon")])])])|},
    "details[open=open](summary(strong('now')) time[datetime=12:00](em('noon')))",
  ),
  (
    {|Div([TabIndex(0)], [Label([For("p")], []), Progress([Id("p"), Max("10"), Value("3")], [])])|},
    "div[tabindex=0](label[for=p] progress[id=p,max=10,value=3])",
  ),
  (
    {|Meter([Value("bad")], [Node("PROGRESS", [Value("Infinity")], [])])|},
    "meter[value=bad](PROGRESS[value=Infinity])",
  ),
  (
    {|Video([BoolAttr("controls", true), Create("poster", "frame.png")], [Source([Src("movie")]), Track([Create("label", "CC")])])|},
    "video[controls=controls,poster=frame.png](source[src=movie] track[label=CC])",
  ),
  ({|Video([BoolAttr("muted", true)], [])|}, "video{muted=true}"),
  ({|Video([BoolAttr("muted", false)], [])|}, "video{muted=false}"),
  (
    {|Div([BoolAttr("draggable", true), BoolAttr("contenteditable", true), BoolAttr("spellcheck", false), BoolAttr("aria-hidden", false)], [])|},
    "div[aria-hidden=false,contenteditable=true,draggable=true,spellcheck=false]",
  ),
  ({|Text("hi")|}, "'hi'"),
  ({|Div([], [Text("a"), Br])|}, "div('a' br)"),
  (
    {|Ul([], [Li([], [Text("x")]), Li([], [Text("y")])])|},
    "ul(li('x') li('y'))",
  ),
  (
    {|let item = fun s -> Li([], [Text(s)]) in Ol([], [item("1"), item("2")])|},
    "ol(li('1') li('2'))",
  ),
  (
    {|Node("svg", [Create("width", "10")], [Node("circle", [Create("r", "2")], [])])|},
    "svg[width=10](circle[r=2])",
  ),
  ({|Input([Min("0"), Max("9")])|}, "input[max=9,min=0]"),
  (
    {|Span([Data("k", "v"), Style([("color", "red"), ("top", "0")])], [])|},
    "span[data-k=v,style=color: red;top: 0]",
  ),
  /* Each kind of attribute. */
  (
    {|Span([Id("i"), Class("c"), Placeholder("p"), Href("h"), Src("s"), Title("t"), Target("_blank"), Type("text"), Name("n"), Min("0"), Max("9"), Step("1"), Pattern("[a-z]"), Width("5"), Height("6")], [])|},
    "span[class=c,height=6,href=h,id=i,max=9,min=0,name=n,pattern=[a-z],placeholder=p,src=s,step=1,target=_blank,title=t,type=text,width=5]",
  ),
  ({|Input([Value("v")])|}, "input{value=v}"),
  (
    {|Input([Disabled(true), Checked(true), Selected(true), ReadOnly(true), Required(true), AutoFocus(true)])|},
    "input[autofocus=,disabled=,readonly=readonly,required=required]{checked=true,selected=true}",
  ),
  (
    {|Input([Disabled(false), Checked(false), Selected(false), ReadOnly(false), Required(false), AutoFocus(false)])|},
    /* Checked and Selected are properties, set false too: once clicked, a
       box no longer follows the attribute, nor does an option once picked. */
    "input{checked=false,selected=false}",
  ),
  (
    {|Td([MaxLength(3), ColSpan(2), RowSpan(4)], [])|},
    "td[colspan=2,maxlength=3,rowspan=4]",
  ),
  ({|Span([Classes(["a", "b"])], [])|}, "span[class=a b]"),
  (
    {|Span([Create("x", "y"), BoolAttr("hidden", true), BoolAttr("open", false)], [])|},
    "span[hidden=hidden,x=y]",
  ),
  /* Each kind of element. */
  (
    {|Div([], [Span([], []), P([], []), Pre([], []), Code([], []), Blockquote([], []), Hr([])])|},
    "div(span p pre code blockquote hr)",
  ),
  (
    {|Div([], [H1([], []), H2([], []), H3([], []), H4([], []), H5([], []), H6([], [])])|},
    "div(h1 h2 h3 h4 h5 h6)",
  ),
  (
    {|Form([], [Label([], [Text("l")]), Input([]), TextArea([], "t"), Button([], []), Select([], [Option([], "o")])])|},
    "form(label('l') input textarea{value=t} button select(option('o')))",
  ),
  (
    {|Div([], [Anchor([], []), Img([]), Table([], [Thead([], [Tr([], [Th([], [])])]), Tbody([], [Tr([], [Td([], [])])])])])|},
    "div(a img table(thead(tr(th)) tbody(tr(td))))",
  ),
  (
    {|Div([], [Header([], []), Footer([], []), Nav([], []), Main([], []), Section([], []), Article([], []), Aside([], [])])|},
    "div(header footer nav main section article aside)",
  ),
  ({|Node("x-widget", [], [Text("w")])|}, "x-widget('w')"),
  ({|Input([Type("file"), Value("x")])|}, "input[type=file]"),
  (
    {|Node("input", [Value("x"), Create("type", "file")], [])|},
    "input[type=file]",
  ),
  (
    {|type Foo = + Text(String) in let x : Foo = Text("else") in let y : ? = x in Div([], [y, Text("ok")]) : Html(Int)|},
    "div(span[class=hazel-dom-error,title=Expected a value of type Html(?)]('?') 'ok')",
  ),
  /* A tag or an attribute name the DOM refuses would make drawing raise:
     the element is a marked hole, the attribute is left off. */
  (
    {|Node("my tag", [], [])|},
    "span[class=hazel-dom-error,title=Expected a value of type Html(?)]('?')",
  ),
  (
    {|Node("", [], [])|},
    "span[class=hazel-dom-error,title=Expected a value of type Html(?)]('?')",
  ),
  (
    {|Node("<b>", [], [])|},
    "span[class=hazel-dom-error,title=Expected a value of type Html(?)]('?')",
  ),
  (
    {|Div([Create("a b", "x"), Create("", "x"), Data("a b", "x"), BoolAttr("1>", true), Create("ok", "y")], [])|},
    "div[ok=y]",
  ),
  (
    {|Div([Create("OnClick", "ignored"), BoolAttr("ONLOAD", true), Create("srcdoc", "ignored"), Data("one", "ok")], [])|},
    "div[data-one=ok]",
  ),
  (
    {|Div([Href("blocked:example"), Create("xlink:href", "Blocked:example"), Src("img/icon.png"), Create("title", "a:b")], [])|},
    "div[src=img/icon.png,title=a:b]",
  ),
  (
    {|Keyed("ScRiPt", [], [])|},
    "span[class=hazel-dom-error,title=Expected a value of type Html(?)]('?')",
  ),
  /* createElementNS, which makes SVG, raises for these. An attribute may
     have a colon. */
  (
    {|Node("svg", [Create("xml:lang", "en")], [Node("a:", [], []), Node("xml:a", [], [])])|},
    "svg[xml:lang=en](text[class=hazel-dom-error,y=1em](title('Expected a value of type Html(?)') '?') text[class=hazel-dom-error,y=1em](title('Expected a value of type Html(?)') '?'))",
  ),
  ({|Math([], [Node("mn", [], [Text("2")])])|}, "math(mn('2'))"),
  ({|Node("math", [], [])|}, "math"),
  /* Inside an svg the mark is SVG text: a span there draws nothing. Its y
     keeps it from standing above the svg's top edge, where it is cut off. */
  (
    {|Node("svg", [], [?])|},
    "svg(text[class=hazel-dom-error,y=1em](title('Expected a value of type Html(?)') '?'))",
  ),
  /* An attribute that is not one is left off; its sibling and the
     children stay. */
  ({|Div([Class("c"), Class(?)], [Text("t")])|}, "div[class=c]('t')"),
  /* Constructors without their argument: marked holes. */
  (
    {|Div|},
    "span[class=hazel-dom-error,title=Expected a value of type Html(?)]('?')",
  ),
  (
    {|Text|},
    "span[class=hazel-dom-error,title=Expected a value of type Html(?)]('?')",
  ),
  /* A constructor that is not an element, and a function: marked holes. */
  (
    "Some(1)",
    "span[class=hazel-dom-error,title=Expected a value of type Html(?)]('?')",
  ),
  (
    "fun x -> x",
    "span[class=hazel-dom-error,title=Expected a value of type Html(?)]('?')",
  ),
  /* Not an HTML value: drawn as a marked hole. */
  (
    "1",
    "span[class=hazel-dom-error,title=Expected a value of type Html(?)]('?')",
  ),
];

let animation_test =
  test_case("SVG animation cannot rewrite addresses", `Quick, () =>
    List.iter(
      ["animate", "set", "animateMotion", "animateTransform"],
      ~f=tag => {
        let src =
          {|Node("svg",[],[Node("|}
          ++ tag
          ++ {|",[Create("attributeName","href")],[])])|};
        check(
          bool,
          tag,
          true,
          String.is_substring(
            draw(Test_Evaluator_Prelude.parse_and_evaluate(src)),
            ~substring="hazel-dom-error",
          ),
        );
      },
    )
  );

let render_tests =
  List.map(render_table, ~f=((src, expected)) =>
    test_case(src, `Quick, () =>
      check(
        string,
        "drawn",
        expected,
        draw(Test_Evaluator_Prelude.parse_and_evaluate(src)),
      )
    )
  );

/* The namespace of the last of a path of tags from the page down, decided
   at each step as the renderer decides it. */
let namespace_at = (path: list(string)): string =>
  switch (
    List.fold(
      path,
      ~init=(HazelDOM.Html, HazelDOM.In(Html)),
      ~f=((_, parent), tag) => {
        let ns = HazelDOM.namespace_of(~parent, tag);
        (ns, HazelDOM.kids_namespace(ns, tag));
      },
    )
  ) {
  | (HazelDOM.Html, _) => "HTML"
  | (HazelDOM.Svg, _) => "SVG"
  | (HazelDOM.MathML, _) => "MathML"
  };

/* Paths of tags, and the namespace the last is made in. Made in the wrong
   one, an element draws nothing. */
let namespace_table: list((list(string), string)) = [
  (["math", "mfrac", "mn"], "MathML"),
  (["math", "mtext", "span"], "HTML"),
  (["svg"], "SVG"),
  (["svg", "filter", "feGaussianBlur"], "SVG"),
  (["svg", "rect", "animate"], "SVG"),
  (["svg", "a"], "SVG"),
  (["a"], "HTML"),
  (["div", "a"], "HTML"),
  (["title"], "HTML"),
  (["svg", "title"], "SVG"),
  (["svg", "title", "b"], "HTML"),
  (["svg", "desc", "div"], "HTML"),
  (["svg", "foreignObject"], "SVG"),
  (["svg", "foreignObject", "div"], "HTML"),
  (["svg", "foreignObject", "svg", "circle"], "SVG"),
];

let namespace_tests =
  List.map(namespace_table, ~f=((path, expected)) =>
    test_case(String.concat(~sep=" > ", path), `Quick, () =>
      check(string, "namespace", expected, namespace_at(path))
    )
  );

/* Handlers, payloads, and the msgs they make. None: the handler makes no
   msg, so its event dispatches nothing. */
let dispatch_table: list((string, DHExp.t, option(string))) =
  IdTagged.FreshGrammar.Exp.[
    ({|fun s -> int_of_string(s) + 1|}, string("41"), Some("42")),
    ({|fun s -> s ++ "!"|}, string("hi"), Some({|"hi!"|})),
    ({|fun (x, y) -> x * y|}, tuple([int(6), int(7)]), Some("42")),
    /* It never returns, and is stopped at the step limit. */
    ({|fun s -> let loop = fun x -> loop(x) in loop(s)|}, string("x"), None),
    /* It fails, which ends not in a raise but in a term that is no value:
       a call that cannot be made, an error hole, a hole. */
    ({|fun s -> int_of_string(s) * 2|}, string("x"), None),
    ({|fun n -> 1 / n|}, int(0), None),
    ({|fun s -> ?|}, string("x"), None),
  ];

/* Whether a handler, given a payload, makes a msg at all: for msgs no
   table above can compare. */
let makes_msg_table: list((string, DHExp.t, bool)) =
  IdTagged.FreshGrammar.Exp.[
    /* A function is a value, though its body is not one. */
    ({|fun s -> fun t -> s ++ t|}, string("a"), true),
    ({|fun s -> (s, fun t -> t)|}, string("a"), true),
    /* A function beside a failure does not hide it. */
    ({|fun n -> (1 / n, fun t -> t)|}, int(0), false),
  ];

let makes_msg_tests =
  List.map(makes_msg_table, ~f=((handler, payload, makes)) =>
    test_case(handler, `Quick, () =>
      check(
        bool,
        "makes a msg",
        makes,
        Result.is_ok(
          HazelDOM.msg_of(
            Test_Evaluator_Prelude.parse_and_evaluate(handler),
            payload,
          ),
        ),
      )
    )
  );

let dispatch_tests =
  List.map(dispatch_table, ~f=((handler, payload, expected)) =>
    test_case(handler, `Quick, () =>
      check(
        option(Test_Evaluator_Prelude.dhexp_typ),
        "msg",
        Option.map(expected, ~f=Test_Evaluator_Prelude.parse_and_evaluate),
        Result.ok(
          HazelDOM.msg_of(
            Test_Evaluator_Prelude.parse_and_evaluate(handler),
            payload,
          ),
        ),
      )
    )
  );

let builtin = (name: string): LivelitCtx.raw_livelit =>
  switch (
    List.find(Livelit.livelits, ~f=(ll: LivelitCtx.raw_livelit) =>
      String.equal(ll.name, name)
    )
  ) {
  | Some(ll) => ll
  | None => fail("no built-in livelit " ++ name)
  };

let html_view = (name: string, model: DHExp.t): DHExp.t =>
  switch (builtin(name).view(model, _ => Virtual_dom.Vdom.Effect.Ignore)) {
  | LivelitCtx.Html(html) => html
  | LivelitCtx.Vdom(_) => fail(name ++ " does not draw an HTML value")
  };

let int_exp = (n: int): DHExp.t => IdTagged.FreshGrammar.Exp.int(n);

/* Draws `html`, fires an event at it, and returns the msgs sent and
   whether the event's propagation was stopped. */
let fire = (html: DHExp.t, act): (list(DHExp.t), bool) => {
  let sent = ref([]);
  let stopped = ref(false);
  let node =
    HazelDOM.render(
      {
        HazelDOM.inject: msg => {
          sent := [msg, ...sent^];
          Virtual_dom.Vdom.Effect.Ignore;
        },
      },
      html,
    )
    |> H.unsafe_convert_exn;
  act(
    node,
    [
      (
        "stopPropagation",
        Js_of_ocaml.Js.Unsafe.inject(
          Js_of_ocaml.Js.wrap_callback(() => stopped := true),
        ),
      ),
    ],
  );
  (List.rev(sent^), stopped^);
};

module Js = Js_of_ocaml.Js;

/* Give virtual_dom the few document operations it needs to create
   elements and patch a tree. The diff and patch themselves are real. As in
   the app, a focus that is lost goes to the root, not to the body: Bonsai
   puts it there within the blur event (incr_dom's Focus_stealer). */
let with_page = f => {
  let make =
    Js.Unsafe.pure_js_expr(
      {|
      (function(namespaceURI, tagName) {
        const el = {
          namespaceURI, tagName, childNodes: [], listeners: new Map(),
          addEventListener(k, f, opts) {
            if (opts === true || opts?.capture) k = "capture:" + k;
            if (!this.listeners.has(k)) this.listeners.set(k, new Set());
            this.listeners.get(k).add(f);
          },
          removeEventListener(k, f, opts) {
            if (opts === true || opts?.capture) k = "capture:" + k;
            if (this.listeners.has(k)) this.listeners.get(k).delete(f);
          },
          value: "", selectionStart: 0, selectionEnd: 0,
          dispatchEvent(e) {
            if (!e.target) Object.defineProperty(e, "target", {value:this});
            e.preventDefault ??= () => {};
            for (let n = this; n; n = e.bubbles && !e.cancelBubble ? n.parentNode : null) {
              if (e.bubbles || !e.currentTarget) Object.defineProperty(e, "currentTarget", {value:n, configurable:true});
              for (const k of ["capture:" + e.type, e.type])
                for (const f of [...(n.listeners.get(k) || [])]) f(e);
            }
          },
          commit() {
            if (this.dirty) {
              this.dirty = false;
              if (this.beforeEdit !== this.value) this.dispatchEvent({type:"change", bubbles:true});
              delete this.beforeEdit;
            }
          },
          blur() {
            if (document.activeElement !== this) return;
            this.commit();
            this.selectionStart = this.selectionEnd;
            document.activeElement = document.body;
            this.dispatchEvent({type:"blur"});
            this.dispatchEvent({type:"focusout", bubbles:true});
          },
          focus() {
            if (document.activeElement === this) return;
            document.activeElement?.blur?.();
            document.activeElement = this;
            this.dispatchEvent({type:"focus"});
          },
          get nextSibling() {
            const kids = this.parentNode?.childNodes;
            return kids?.[kids.indexOf(this)+1] ?? null;
          },
          contains(n) {
            for (; n; n = n.parentNode) if (this === n) return true;
            return false;
          },
          insertBefore(n, next) {
            if (next === n) return;
            n.parentNode?.removeChild(n);
            this.childNodes.splice(next ? this.childNodes.indexOf(next) : this.childNodes.length, 0, n);
            n.parentNode = this;
            if (tagName.toUpperCase() === "SELECT" && this.options.length) {
              const selected = this.options.filter(o => o.selected).pop() ?? this.options[0];
              for (const o of this.options) o.selected = o === selected;
            }
          },
          appendChild(n) { this.insertBefore(n, null); },
          removeChild(n) {
            const field = document.activeElement;
            const s = document.getSelection?.();
            n.detached = true;
            if (s) for (const end of ["anchor","focus"]) {
              if (n.contains(s[end+"Node"])) {
                s[end+"Node"]=this;
                s[end+"Offset"]=this.childNodes.indexOf(n);
              }
            }
            if (field && n.contains(field)) {
              if (field.selectionStart !== field.selectionEnd) field.queuedSelection = true;
              field.blur();
              let root = this;
              while (root.parentNode) root = root.parentNode;
              if (document.activeElement === document.body) root.focus();
            }
            this.childNodes.splice(this.childNodes.indexOf(n), 1);
            n.parentNode = null;
          },
          replaceChild(n, old) {
            const next = old.nextSibling;
            this.removeChild(old);
            this.insertBefore(n, next);
          },
          setAttribute(k,v) {
            this[k] = v;
            if (k === "type" && v === "checkbox") this.dirty = false;
            if (k === "type" && v === "number" && !Number.isFinite(+this.value)) this.value = "";
            if ((k === "type" || k === "max") && this.type === "range") this.value = this.value;
          },
          removeAttribute(k) { delete this[k]; }
        };
        el.childNodes.item = i => el.childNodes[i];
        if (["INPUT", "TEXTAREA"].includes(tagName.toUpperCase())) {
          let value = "";
          el.chooseFile = () => { value = "chosen.txt"; };
          Object.defineProperty(el, "value", {
            get() { return value; },
            set(v) {
              if (this.type === "file" && v) throw Error("nonempty file value");
              this.writes = (this.writes ?? 0) + 1;
              const max = +(this.max ?? 100);
              const next = this.type === "range" ? String(Number.isFinite(+v) ? Math.min(+v, max) : max / 2) : v;
              if (next !== value) this.selectionStart = this.selectionEnd = next.length;
              value = next;
            }
          });
        }
        // A select matches against its populated options. An option's
        // value property reflects the attribute, falling back to its text.
        const descendants = n => [n, ...(n.childNodes || []).flatMap(descendants)];
        if (["OUTPUT", "OPTION"].includes(tagName.toUpperCase())) {
          Object.defineProperty(el, "textContent", {
            get() { return descendants(this).map(n => n.data || "").join(""); }
          });
        }
        if (tagName.toUpperCase() === "OPTION") {
          Object.defineProperty(el, "value", {
            get() { return this.explicit ?? this.textContent.trim().replace(/\s+/g," "); },
            set(v) { this.explicit = String(v); }
          });
          el.removeAttribute = function(k) { delete this[k === "value" ? "explicit" : k]; };
        }
        if (tagName.toUpperCase() === "SELECT") {
          Object.defineProperties(el, {
            options: { get() { return descendants(this).filter(n => n.tagName?.toUpperCase() === "OPTION"); } },
            selectedIndex: { get() { return this.options.findIndex(o => o.selected); } },
            value: {
              get() { return this.options[this.selectedIndex]?.value ?? ""; },
              set(v) {
                const match = this.options.find(o => o.value === v);
                for (const o of this.options) o.selected = o === match;
              }
            }
          });
        }
        // A property listener occupies its slot from the first assignment.
        return new Proxy(el, {
          set(o, k, v) {
            if (typeof k === "string" && k.startsWith("on")) {
              if (v && !o[k]) o.addEventListener(k.slice(2), o[k+"Slot"] = e => o[k](e));
              if (!v && o[k]) o.removeEventListener(k.slice(2), o[k+"Slot"]);
            }
            o[k] = v;
            return true;
          }
        });
      })
    |},
    );
  FakePage.with_props(
    FakePage.document(),
    [
      ("activeElement", Js.Unsafe.inject(Js.null)),
      ("body", Js.Unsafe.inject(Js.Unsafe.obj([||]))),
      ("createElementNS", Js.Unsafe.inject(make)),
      (
        "createTextNode",
        Js.Unsafe.pure_js_expr(
          {|(function(text) { return {
          nodeType: 3, data: text, length: text.length, contains(n) { return n === this; },
          get nextSibling() { const a=this.parentNode?.childNodes; return a?.[a.indexOf(this)+1] ?? null; },
          set nodeValue(t) { this.data=t; this.length=t.length; }
        }; })|},
        ),
      ),
      (
        "createElement",
        Js.Unsafe.inject(
          Js.wrap_callback(tag =>
            Js.Unsafe.fun_call(
              make,
              [|Js.Unsafe.inject(Js.null), Js.Unsafe.inject(tag)|],
            )
          ),
        ),
      ),
    ],
    f,
  );
};

/* Inspect the namespace of each mounted element on the fake page. */
let rec namespaces = (node: Js_of_ocaml.Js.Unsafe.any): string => {
  open Js_of_ocaml;
  let get = (o, field): Js.Unsafe.any => Js.Unsafe.get(o, Js.string(field));
  let is_string = v =>
    String.equal(Js.to_string(Js.typeof(Obj.magic(v))), "string");
  let tag = get(node, "tagName");
  if (is_string(tag)) {
    let kids =
      List.map(
        Array.to_list(Js.to_array(Obj.magic(get(node, "childNodes")))),
        ~f=namespaces,
      );
    String.lowercase(Js.to_string(Obj.magic(tag)))
    ++ (is_string(get(node, "namespaceURI")) ? ":SVG" : ":HTML")
    ++ (
      switch (kids) {
      | [] => ""
      | kids => "(" ++ String.concat(~sep=" ", kids) ++ ")"
      }
    );
  } else {
    "text";
  };
};

/* Programs, and the namespaces of what render draws for them. */
let drawn_namespace_table: list((string, string)) = [
  (
    {|Node("svg",[],[Node("title",[],[Node("b",[],[Text("abc")])]),Node("desc",[],[Node("div",[],[])])])|},
    "svg:SVG(title:SVG(b:HTML(text)) desc:SVG(div:HTML))",
  ),
  ({|Node("svg", [], [Node("circle", [], [])])|}, "svg:SVG(circle:SVG)"),
  (
    {|Node("svg", [], [Node("g", [], [Node("a", [], [Text("t")])])])|},
    "svg:SVG(g:SVG(a:SVG(text)))",
  ),
  (
    {|Node("svg", [], [Node("foreignObject", [], [Div([], [Node("svg", [], [])])])])|},
    "svg:SVG(foreignobject:SVG(div:HTML(svg:SVG)))",
  ),
  (
    {|Node("svg", [], [Node("foreignObject", [], [Node("div", [], [])])])|},
    "svg:SVG(foreignobject:SVG(div:HTML))",
  ),
  ({|Div([], [Node("x-widget", [], [])])|}, "div:HTML(x-widget:HTML)"),
  ({|Div([], [Node("a", [], [])])|}, "div:HTML(a:HTML)"),
];

let drawn_namespace_tests =
  List.map(drawn_namespace_table, ~f=((src, expected)) =>
    test_case("drawn: " ++ src, `Quick, () =>
      with_page(() =>
        check(
          string,
          "namespaces",
          expected,
          namespaces(
            Js_of_ocaml.Js.Unsafe.inject(
              Virtual_dom.Vdom.Node.to_dom_js_of_ocaml(
                HazelDOM.render(
                  ignore_msgs,
                  Test_Evaluator_Prelude.parse_and_evaluate(src),
                ),
              ),
            ),
          ),
        )
      )
    )
  );

/* Selection is a property of the mounted select after insertion. */
let select_tests = {
  module Node = Virtual_dom.Vdom.Node;
  let view = src =>
    HazelDOM.render(
      ignore_msgs,
      Test_Evaluator_Prelude.parse_and_evaluate(src),
    );
  let redraw = (~prop="value", el, previous, current, expected) => {
    let next =
      Node.Patch.apply_js_of_ocaml(
        Node.Patch.create(~previous, ~current),
        el,
      );
    check(bool, "same field", true, phys_equal(el, next));
    check(
      string,
      prop,
      expected,
      Js.to_string(Js.Unsafe.get(next, Js.string(prop))),
    );
    current;
  };
  let selection = (el, index, value) => {
    check(int, "selectedIndex", index, Js.Unsafe.get(el, "selectedIndex"));
    check(string, "value", value, Js.to_string(Js.Unsafe.get(el, "value")));
  };
  List.map(
    [
      ({|Select([Value("b")],[Option([Value("b")],?)])|}, 0, "b"),
      (
        {|Select([Value("b")], [Option([Value("a")], "A"), Option([Value("b")], "B"), Option([], "b")])|},
        1,
        "b",
      ),
      (
        {|Select([Value("b")], [Option([], "a"), Option([Create("value", "b")], "B")])|},
        1,
        "b",
      ),
      (
        {|Select([Value("a b")], [Option([], "a"), Option([], "  a   b  ")])|},
        1,
        "a b",
      ),
      (
        {|Select([Value("b")], [Option([], "a"), Node("option", [], [Text(" b ")])])|},
        1,
        "b",
      ),
      (
        {|Select([Value("a b")], [Option([], "a"), Node("option", [], [Text("a "), Span([], [Text(" b")])])])|},
        1,
        "a b",
      ),
      (
        {|Select([Value("value")], [Option([], "a"), Option([BoolAttr("value", true)], "B")])|},
        1,
        "value",
      ),
      (
        {|Select([Value("B")], [Option([], "a"), Option([BoolAttr("value", false)], "B")])|},
        1,
        "B",
      ),
      (
        {|Select([Value("ab")], [Option([], "a"), Node("option", [], [Text("a"), Node("script", [], [Text("0")]), Text("b")]), Option([], "ab")])|},
        2,
        "ab",
      ),
      (
        {|Select([Value("b")], [Option([], "a"), Node("optgroup", [Create("label", "g")], [Option([], "b")])])|},
        1,
        "b",
      ),
      (
        {|Node("select", [Value("b")], [Option([], "a"), Option([], "b")])|},
        1,
        "b",
      ),
      (
        {|Select([Value("z")], [Option([], "x"), Option([], "y")])|},
        (-1),
        "",
      ),
      (
        {|Select([Value("b")], [Option([], "a"), Option([Value("b"), Value("c")], "x")])|},
        (-1),
        "",
      ),
      (
        {|Select([Value("a"),Value("b")],[Option([],"a"),Option([],"b")])|},
        1,
        "b",
      ),
    ],
    ~f=((src, index, value)) =>
    test_case(src, `Quick, () =>
      with_page(() =>
        selection(Node.to_dom_js_of_ocaml(view(src)), index, value)
      )
    )
  )
  @ [
    test_case(
      "an output displays its value alongside its children", `Quick, () =>
      with_page(() => {
        let initial = view({|Output([Value("42")], [])|});
        let el = Node.to_dom_js_of_ocaml(initial);
        check(
          string,
          "initial",
          "42",
          Js.to_string(Js.Unsafe.get(el, "textContent")),
        );
        let redraw = redraw(~prop="textContent");
        let changed = view({|Node("output", [Value("7")], [Text(" m")])|});
        let previous = redraw(el, initial, changed, "7 m");
        let keyed =
          view({|Keyed("output", [Value("3")], [("", Text(" m"))])|});
        let previous = redraw(el, previous, keyed, "3 m");
        ignore(
          redraw(
            el,
            previous,
            view({|Keyed("output", [], [("", Text(" m"))])|}),
            " m",
          ),
        );
      })
    ),
    test_case(
      "adding, changing and removing an output value preserves an input edit",
      `Quick,
      () =>
      with_page(() => {
        let output = attrs =>
          view({|Output([|} ++ attrs ++ {|], [Input([Value("a")])])|});
        let initial = output("");
        let el = Node.to_dom_js_of_ocaml(initial);
        let input = () => {
          let kids = Js.Unsafe.get(el, "childNodes");
          Js.Unsafe.get(kids, Js.Unsafe.get(kids, "length") - 1);
        };
        let field = input();
        Js.Unsafe.set(field, "value", Js.string("ab"));
        let update = (previous, attrs, text) => {
          let current =
            redraw(~prop="textContent", el, previous, output(attrs), text);
          let next = input();
          check(bool, "same input", true, phys_equal(field, next));
          check(
            string,
            "unsent text",
            "ab",
            Js.to_string(Js.Unsafe.get(next, "value")),
          );
          current;
        };
        let added = update(initial, {|Value("42")|}, "42");
        let changed = update(added, {|Value("7")|}, "7");
        ignore(update(changed, "", ""));
      })
    ),
    test_case(
      "only the last live value and type reach the mounted control", `Quick, () =>
      with_page(() =>
        List.iter(
          [
            (
              {|Input([Type("file"),Create("TYPE","text"),Value("x"),Value("last")])|},
              "last",
            ),
            ({|Input([Type("text"),Create("type","file"),Value("x")])|}, ""),
            (
              {|Node("input",[Type("file"),BoolAttr("type",true),Value("x")],[])|},
              "x",
            ),
            ({|TextArea([Value("x")],"body")|}, "body"),
          ],
          ~f=((src, expected)) => {
            let el = Node.to_dom_js_of_ocaml(view(src));
            check(
              string,
              src,
              expected,
              Js.to_string(Js.Unsafe.get(el, "value")),
            );
          },
        )
      )
    ),
    test_case(
      "a redraw preserves textarea edits and skips redundant writes",
      `Quick,
      () =>
      with_page(() => {
        let area = s => view({|TextArea([],"|} ++ s ++ {|")|});
        let a = area("a");
        let el = Node.to_dom_js_of_ocaml(a);
        Js.Unsafe.set(el, "value", Js.string("ab"));
        let again = redraw(el, a, area("a"), "ab");
        let accepted = redraw(el, again, area("ab"), "ab");
        ignore(redraw(el, accepted, area("ab"), "ab"));
        check(
          int,
          "only the initial value and the edit were written",
          2,
          Js.Unsafe.get(el, "writes"),
        );
      })
    ),
    test_case(
      "a clipped range retries the declared value until edited", `Quick, () =>
      with_page(() => {
        let range = max =>
          view(
            {|Input([Type("range"),Max("|} ++ max ++ {|"),Value("250")])|},
          );
        let previous = range("100");
        let el = Node.to_dom_js_of_ocaml(previous);
        check(
          string,
          "initial clamp",
          "100",
          Js.to_string(Js.Unsafe.get(el, "value")),
        );
        let wide = redraw(el, previous, range("300"), "250");
        /* Lowering max clamps the value during the patch. It was still
           unedited before the patch, so widening must recover 250. */
        let narrow = redraw(el, wide, range("150"), "150");
        let wide = redraw(el, narrow, range("300"), "250");
        Js.Unsafe.set(el, "value", Js.string("140"));
        let again = redraw(el, wide, range("350"), "140");
        ignore(redraw(el, again, range("400"), "140"));
      })
    ),
    test_case("a type change keeps only edits that survive it", `Quick, () =>
      with_page(() => {
        let input = kind =>
          view({|Input([Type("|} ++ kind ++ {|"),Value("10")])|});
        List.iter(["range", "number"], ~f=kind =>
          List.iter(
            [("abc", "10"), ("42", "42")],
            ~f=((edit, expected)) => {
              let previous = input("text");
              let el = Node.to_dom_js_of_ocaml(previous);
              Js.Unsafe.set(el, "value", Js.string(edit));
              let current = redraw(el, previous, input(kind), expected);
              ignore(redraw(el, current, input(kind), expected));
            },
          )
        );
      })
    ),
    test_case("only a new empty Value clears a chosen file", `Quick, () =>
      with_page(() => {
        let file = s =>
          view({|Input([Type("file"),Value("|} ++ s ++ {|")])|});
        let empty = file("");
        let el = Node.to_dom_js_of_ocaml(empty);
        let _: unit = Js.Unsafe.meth_call(el, "chooseFile", [||]);
        let same = redraw(el, empty, file(""), "chosen.txt");
        let ignored = redraw(el, same, file("x"), "chosen.txt");
        ignore(redraw(el, ignored, file(""), ""));
      })
    ),
    test_case("a range uses the new maximum when patched", `Quick, () =>
      with_page(() => {
        let previous = view({|Input([Value("abc")])|});
        let el = Node.to_dom_js_of_ocaml(previous);
        let current =
          view({|Input([Type("range"), Max("300"), Value("250")])|});
        ignore(redraw(el, previous, current, "250"));
      })
    ),
    test_case("an option loses its reflected value on update", `Quick, () =>
      with_page(() => {
        let previous =
          view(
            {|Select([Value("a")],[Option([],"x"), Option([Value("a")],"b")])|},
          );
        let el = Node.to_dom_js_of_ocaml(previous);
        selection(el, 1, "a");
        let current =
          view({|Select([Value("b")],[Option([],"x"), Option([],"b")])|});
        selection(
          Node.Patch.apply_js_of_ocaml(
            Node.Patch.create(~previous, ~current),
            el,
          ),
          1,
          "b",
        );
      })
    ),
  ];
};

let math_tests = [
  test_case("Math and Node mount and update MathML", `Quick, () =>
    with_page(() => {
      module Node = Virtual_dom.Vdom.Node;
      let view = src =>
        HazelDOM.render(
          ignore_msgs,
          Test_Evaluator_Prelude.parse_and_evaluate(src),
        );
      let previous = view({|Math([], [Node("mn", [], [])])|});
      let current = view({|Node("math", [Id("m")], [Node("mi", [], [])])|});
      let el = Node.to_dom_js_of_ocaml(previous);
      let child = e => Js.Unsafe.get(Js.Unsafe.get(e, "childNodes"), 0);
      let field = (e, name) => Js.to_string(Js.Unsafe.get(e, name));
      let math = (tag, el) => {
        check(string, "tag", tag, field(el, "tagName"));
        check(
          string,
          tag,
          "http://www.w3.org/1998/Math/MathML",
          field(el, "namespaceURI"),
        );
      };
      math("math", el);
      math("mn", child(el));
      let next =
        Node.Patch.apply_js_of_ocaml(
          Node.Patch.create(~previous, ~current),
          el,
        );
      check(bool, "same math element", true, phys_equal(el, next));
      check(string, "new id", "m", field(next, "id"));
      math("mi", child(next));
      let graphic =
        Node.to_dom_js_of_ocaml(
          view(
            {|Node("math", [], [Node("annotation-xml", [], [Node("svg", [], [])])])|},
          ),
        );
      check(
        string,
        "svg inside annotation-xml",
        "http://www.w3.org/2000/svg",
        field(child(child(graphic)), "namespaceURI"),
      );
      let annotation = encoding => {
        let src =
          {|Math([], [Node("annotation-xml", [Create("encoding", "|}
          ++ encoding
          ++ {|")], [Node("span", [], [])])])|};
        let root = Node.to_dom_js_of_ocaml(view(src));
        /* The fake page gives createElement nodes a null namespace. */
        Js.Opt.to_option(Js.Unsafe.get(child(child(root)), "namespaceURI"))
        |> Option.map(~f=Js.to_string);
      };
      List.iter(["text/html", "APPLICATION/XHTML+XML"], ~f=encoding =>
        check(option(string), encoding, None, annotation(encoding))
      );
      check(
        option(string),
        "other encodings",
        Some("http://www.w3.org/1998/Math/MathML"),
        annotation("application/xml"),
      );
    })
  ),
];

/* The fields of a fired event that the payloads read. The element's box
   starts at (10, 20), so the pointer at (35, 40) is at (25, 20) on it:
   unequal, so a swap or a dropped y shows. The modifiers differ too. */
let event_fields = [
  ("clientX", Js.Unsafe.inject(35.)),
  ("clientY", Js.Unsafe.inject(40.)),
  ("button", Js.Unsafe.inject(2.)),
  ("ctrlKey", Js.Unsafe.inject(Js._true)),
  ("shiftKey", Js.Unsafe.inject(Js._false)),
  ("altKey", Js.Unsafe.inject(Js._true)),
  ("metaKey", Js.Unsafe.inject(Js._false)),
  ("key", Js.Unsafe.inject(Js.string("a"))),
  ("code", Js.Unsafe.inject(Js.string("KeyA"))),
  ("preventDefault", Js.Unsafe.inject(Js.wrap_callback(() => ()))),
  (
    "currentTarget",
    Js.Unsafe.inject(
      Js.Unsafe.obj([|
        (
          "getBoundingClientRect",
          Js.Unsafe.inject(
            Js.wrap_callback(() =>
              Js.Unsafe.obj([|
                ("left", Js.Unsafe.inject(10.)),
                ("top", Js.Unsafe.inject(20.)),
              |])
            ),
          ),
        ),
      |]),
    ),
  ),
];

let transfer = s =>
  Js.Unsafe.inject(
    Js.Unsafe.obj([|
      (
        "getData",
        Js.Unsafe.inject(
          Js.wrap_callback(kind =>
            Js.string(
              String.equal(Js.to_string(kind), "text/plain") ? s : "",
            )
          ),
        ),
      ),
    |]),
  );

let touch = (id, x, y) =>
  Js.Unsafe.inject(
    Js.array([|
      Js.Unsafe.obj([|
        ("identifier", Js.Unsafe.inject(id)),
        ("clientX", Js.Unsafe.inject(x)),
        ("clientY", Js.Unsafe.inject(y)),
      |]),
    |]),
  );

let sample = (~checked=true, ~key="a", ()) =>
  event_fields
  @ [
    (
      "target",
      Js.Unsafe.inject(
        Js.Unsafe.obj([|
          ("tagName", Js.Unsafe.inject(Js.string("INPUT"))),
          ("value", Js.Unsafe.inject(Js.string("on"))),
          ("checked", Js.Unsafe.inject(Js.bool(checked))),
          ("scrollLeft", Js.Unsafe.inject(12.5)),
          ("scrollTop", Js.Unsafe.inject(34.)),
        |]),
      ),
    ),
    ("key", Js.Unsafe.inject(Js.string(key))),
    ("deltaX", Js.Unsafe.inject(2.5)),
    ("deltaY", Js.Unsafe.inject(-7.)),
    ("deltaZ", Js.Unsafe.inject(0.25)),
    ("deltaMode", Js.Unsafe.inject(1.)),
    ("pointerId", Js.Unsafe.inject(32.)),
    ("pointerType", Js.Unsafe.inject(Js.string("pen"))),
    ("buttons", Js.Unsafe.inject(5.)),
    ("pressure", Js.Unsafe.inject(0.5)),
    ("isPrimary", Js.Unsafe.inject(Js._true)),
    ("width", Js.Unsafe.inject(3.)),
    ("height", Js.Unsafe.inject(6.)),
    ("tiltX", Js.Unsafe.inject(20.)),
    ("tiltY", Js.Unsafe.inject(-30.)),
    ("touches", touch(1., 10., 11.)),
    ("targetTouches", touch(2., 20., 21.)),
    ("changedTouches", touch(3., 30., 31.)),
    ("dataTransfer", transfer("dropped")),
    ("clipboardData", transfer("pasted")),
  ];

/* Send the same event object to the listeners actually installed on the
   element. Observe both effects independently of message dispatch. */
let dispatch = (html, name, fields) =>
  with_page(() => {
    let sent = ref([]);
    let dom: HazelDOM.t = {
      inject: msg => {
        sent := [msg, ...sent^];
        Virtual_dom.Vdom.Effect.Ignore;
      },
    };
    let el =
      HazelDOM.render(dom, html) |> Virtual_dom.Vdom.Node.to_dom_js_of_ocaml;
    let prevent = ref(false);
    let stop = ref(false);
    let set = r => Js.Unsafe.inject(Js.wrap_callback(() => r := true));
    let event =
      Js.Unsafe.obj(
        Array.of_list(
          fields
          @ [
            ("type", Js.Unsafe.inject(Js.string(name))),
            ("preventDefault", set(prevent)),
            ("stopPropagation", set(stop)),
          ],
        ),
      );
    let _: unit =
      Js.Unsafe.meth_call(el, "dispatchEvent", [|Js.Unsafe.inject(event)|]);
    (List.rev(sent^), prevent^, stop^);
  });

/* An independent index of the browser events, including the irregular
   spellings dblclick and change. Neither the names nor the projection
   come from the renderer or the declarations. */
let projections = {
  let group = (field, names) =>
    List.map(String.split(names, ~on=' '), ~f=name =>
      ("On" ++ name, String.lowercase(name), field)
    );
  group("", "Click MouseEnter MouseLeave Focus Blur Submit")
  @ [("OnDoubleClick", "dblclick", ""), ("OnCheck", "change", "checked")]
  @ group("mouse", "MouseDown MouseUp MouseMove")
  @ List.map(["Click", "MouseDown", "MouseUp", "MouseMove"], ~f=name =>
      ("On" ++ name ++ "At", String.lowercase(name), "position")
    )
  @ group("keyboard", "KeyDown KeyUp")
  @ group("value", "Input Change")
  @ group("wheel", "Wheel")
  @ group(
      "pointer",
      "PointerDown PointerUp PointerMove PointerCancel PointerEnter PointerLeave PointerOver PointerOut GotPointerCapture LostPointerCapture",
    )
  @ group("touch", "TouchStart TouchMove TouchEnd TouchCancel")
  @ group("drag", "Drag DragStart DragEnd DragEnter DragLeave DragOver Drop")
  @ group("paste", "Paste")
  @ group("scroll", "Scroll");
};

let view_with = attrs =>
  Test_Evaluator_Prelude.parse_and_evaluate("Input([" ++ attrs ++ "])");

let named_laws =
  [
    test_case("every named event is compared to On", `Quick, () =>
      check(
        list(string),
        "events",
        variant_names(BuiltinsADT.HTML.attr)
        |> List.filter(~f=String.is_prefix(~prefix="On"))
        |> sorted,
        sorted([
          "On",
          "OnCustom",
          ...List.map(projections, ~f=((name, _, _)) => name),
        ]),
      )
    ),
  ]
  @ List.map(projections, ~f=((ctor, name, field)) =>
      test_case(
        ctor ++ " agrees with On(" ++ name ++ ")",
        `Quick,
        () => {
          let (arg, result) =
            String.is_empty(field)
              ? ("\"" ++ name ++ "\"", "e.name")
              : ("fun x -> x", "e." ++ field);
          let view =
            view_with(
              ctor
              ++ "("
              ++ arg
              ++ "), On(\""
              ++ name
              ++ "\", fun e -> "
              ++ result
              ++ ")",
            );
          let (sent, prevented, stopped) = dispatch(view, name, sample());
          switch (sent) {
          | [a, b] => check(Test_Evaluator_Prelude.dhexp_typ, field, a, b)
          | _ =>
            failf(
              "%s sent %d messages, expected two",
              name,
              List.length(sent),
            )
          };
          check(
            bool,
            "default prevented",
            List.mem(["submit", "drop"], name, ~equal=String.equal),
            prevented,
          );
          check(bool, "propagation stopped", false, stopped);
        },
      )
    );

let payload_tests =
  List.map(
    [
      (
        {|OnWheel(fun e -> (e.x, e.deltaX, e.deltaY, e.deltaZ, e.deltaMode, e.ctrl))|},
        "wheel",
        "(35., 2.5, -7., 0.25, 1, true)",
      ),
      (
        {|OnPointerDown(fun p -> (p.pointerId, p.pointerType, p.button, p.buttons, p.pressure, p.isPrimary, p.width, p.height, p.tiltX, p.tiltY))|},
        "pointerdown",
        {|(32, "pen", 2, 5, 0.5, true, 3., 6., 20, -30)|},
      ),
      (
        {|OnTouchEnd(fun t -> (t.touches.id, t.targetTouches.x, t.changedTouches.y, t.alt))|},
        "touchend",
        "([1], [20.], [31.], true)",
      ),
      (
        {|OnDrop(fun d -> (d.x, d.y, d.text))|},
        "drop",
        {|(35., 40., "dropped")|},
      ),
      ({|OnPaste(fun text -> text)|}, "paste", {|"pasted"|}),
      ({|OnScroll(fun s -> (s.left, s.top))|}, "scroll", "(12.5, 34.)"),
      ({|On("My:event", fun e -> e.name)|}, "My:event", {|"My:event"|}),
    ],
    ~f=((attr, name, expected)) =>
    test_case(
      attr,
      `Quick,
      () => {
        let (sent, _, _) = dispatch(view_with(attr), name, sample());
        check(
          list(Test_Evaluator_Prelude.dhexp_typ),
          name,
          [Test_Evaluator_Prelude.parse_and_evaluate(expected)],
          sent,
        );
      },
    )
  )
  @ [
    test_case(
      "OnCheck reads both new states, independently of value",
      `Quick,
      () => {
        let html =
          view_with(
            {|Type("checkbox"), OnCheck(fun b -> b), OnChange(fun v -> v)|},
          );
        List.iter(
          [true, false],
          ~f=checked => {
            let (sent, _, _) =
              dispatch(html, "change", sample(~checked, ()));
            check(
              list(Test_Evaluator_Prelude.dhexp_typ),
              "value and checked",
              IdTagged.FreshGrammar.Exp.[bool(checked), string("on")],
              sent,
            );
          },
        );
      },
    ),
    test_case(
      "On works without mouse, touch, keyboard or target fields",
      `Quick,
      () => {
        let html =
          view_with(
            {|On("ping", fun e -> (e.name, e.keyboard.key, e.wheel.deltaY, e.touch.changedTouches, e.checked, e.paste))|},
          );
        let (sent, _, _) = dispatch(html, "ping", []);
        check(
          list(Test_Evaluator_Prelude.dhexp_typ),
          "empty fields",
          [
            Test_Evaluator_Prelude.parse_and_evaluate(
              {|("ping", "", 0., [], false, "")|},
            ),
          ],
          sent,
        );
      },
    ),
    test_case(
      "On returns simple custom fields as JSON",
      `Quick,
      () => {
        let html = view_with({|On("ping", fun e -> e.fields)|});
        let (sent, _, _) =
          dispatch(
            html,
            "ping",
            [
              ("detail", Js.Unsafe.inject(Js.string("hi"))),
              ("n", Js.Unsafe.inject(2.5)),
              ("ok", Js.Unsafe.inject(Js._true)),
              ("nested", Js.Unsafe.inject(Js.Unsafe.obj([||]))),
            ],
          );
        check(
          list(Test_Evaluator_Prelude.dhexp_typ),
          "primitive fields",
          [
            Test_Evaluator_Prelude.parse_and_evaluate(
              {|Assoc([("detail",String("hi")),("n",Float(2.5)),("ok",Bool(true)),("type",String("ping"))])|},
            ),
          ],
          sent,
        );
      },
    ),
    test_case(
      "OnCustom decides both effects anew on each key",
      `Quick,
      () => {
        let html =
          view_with(
            {|OnCustom("keydown", fun e ->
        (message=e.keyboard.key, preventDefault=e.keyboard.key == "ArrowDown", stopPropagation=e.keyboard.shift))|},
          );
        List.iter(["a", "ArrowDown"], ~f=key =>
          List.iter(
            [true, false],
            ~f=shift => {
              let fields =
                sample(~key, ())
                @ [("shiftKey", Js.Unsafe.inject(Js.bool(shift)))];
              let (sent, prevent, stop) = dispatch(html, "keydown", fields);
              check(
                list(Test_Evaluator_Prelude.dhexp_typ),
                "message",
                [IdTagged.FreshGrammar.Exp.string(key)],
                sent,
              );
              check(
                bool,
                "preventDefault",
                String.equal(key, "ArrowDown"),
                prevent,
              );
              check(bool, "stopPropagation", shift, stop);
            },
          )
        );
      },
    ),
    test_case(
      "OnCustom with a hole changes neither browser action",
      `Quick,
      () => {
        let html =
          view_with(
            {|OnCustom("wheel", fun e -> (message=?, preventDefault=true, stopPropagation=true))|},
          );
        let (sent, prevent, stop) = dispatch(html, "wheel", sample());
        check(
          list(Test_Evaluator_Prelude.dhexp_typ),
          "no message",
          [],
          sent,
        );
        check(bool, "no effects", false, prevent || stop);
      },
    ),
  ];

/* An element with one handler, the event fired at it, and the msg it
   should send. */
let event_table: list((string, string, string)) = [
  ({|OnClick(1)|}, "onclick", "1"),
  ({|OnDoubleClick(2)|}, "ondblclick", "2"),
  ({|OnMouseEnter(3)|}, "onmouseenter", "3"),
  ({|OnMouseLeave(4)|}, "onmouseleave", "4"),
  ({|OnFocus(5)|}, "onfocus", "5"),
  ({|OnBlur(6)|}, "onblur", "6"),
  ({|OnSubmit(7)|}, "onsubmit", "7"),
  ({|OnMouseDown(fun e -> e.x)|}, "onmousedown", "35."),
  ({|OnMouseUp(fun e -> e.y)|}, "onmouseup", "40."),
  (
    {|OnMouseMove(fun e -> (e.button, e.ctrl, e.shift, e.alt, e.meta))|},
    "onmousemove",
    "(2, true, false, true, false)",
  ),
  ({|OnClickAt(fun (x, y) -> x * 100 + y)|}, "onclick", "2520"),
  ({|OnMouseDownAt(fun (x, y) -> x * 100 + y)|}, "onmousedown", "2520"),
  ({|OnMouseMoveAt(fun (x, y) -> x * 100 + y)|}, "onmousemove", "2520"),
  ({|OnMouseUpAt(fun (x, y) -> x * 100 + y)|}, "onmouseup", "2520"),
  ({|OnKeyDown(fun e -> e.key)|}, "onkeydown", {|"a"|}),
  (
    {|OnKeyUp(fun e -> (e.code, e.ctrl, e.alt, e.meta))|},
    "onkeyup",
    {|("KeyA", true, true, false)|},
  ),
];

let trigger = FakePage.trigger_hazel;
let control = FakePage.control_hazel;

let boundary_tests = {
  let evaluate = Test_Evaluator_Prelude.parse_and_evaluate;
  let messages = (src, event_name, fields) =>
    fst(
      fire(evaluate(src), (node, extra) =>
        trigger(node, ~event_name, ~extra_fields=extra @ fields)
      ),
    );
  let check_msgs = check(list(Test_Evaluator_Prelude.dhexp_typ));
  [
    test_case(
      "neither a cast action nor a cast inside one can be sent", `Quick, () =>
      List.iter(
        [
          {|let a = OnClick@<Any>("bad") in Button([a], []) : Html(Int)|},
          {|let a = OnClick@<Any>(("bad", 1)) in Button([a], []) : Html((Int, Int))|},
        ],
        ~f=src =>
        check_msgs(src, [], messages(src, "onclick", event_fields))
      )
    ),
    test_case(
      "a key handler whose result fails its cast sends nothing", `Quick, () =>
      check_msgs(
        "no action",
        [],
        messages(
          {|let a = OnKeyDown@<Any>(fun e -> e.key) in Button([a], []) : Html(Int)|},
          "onkeydown",
          event_fields,
        ),
      )
    ),
    test_case(
      "a failed attribute cast leaves the other listener intact", `Quick, () =>
      check_msgs(
        "only the real action",
        [evaluate("7")],
        messages(
          {|type Foo = + OnClick(String) in let x : Foo = OnClick("x") in let y : ? = x in Button([y, OnClick(7)], []) : Html(Int)|},
          "onclick",
          event_fields,
        ),
      )
    ),
    test_case("a key handler keeps the surrounding binding", `Quick, () =>
      check_msgs(
        "captured",
        [evaluate("42")],
        messages(
          {|let n = 41 in Button([OnKeyDown(fun e -> n + 1)], []) : Html(Int)|},
          "onkeydown",
          event_fields,
        ),
      )
    ),
  ]
  @ List.map(["ctrlKey", "altKey", "metaKey", "shiftKey"], ~f=active =>
      test_case(
        "only " ++ active ++ " is down",
        `Quick,
        () => {
          let is_down = key => String.equal(key, active);
          let fields =
            List.map(event_fields, ~f=((key, v)) =>
              (
                key,
                String.is_suffix(key, ~suffix="Key")
                  ? Js.Unsafe.inject(Js.bool(is_down(key))) : v,
              )
            );
          let expected =
            "("
            ++ String.concat(
                 ~sep=", ",
                 List.map(["ctrlKey", "altKey", "metaKey", "shiftKey"], ~f=k =>
                   string_of_bool(is_down(k))
                 ),
               )
            ++ ")";
          List.iter(
            [("OnKeyDown", "onkeydown"), ("OnMouseDown", "onmousedown")],
            ~f=((ctor, evt)) =>
            check_msgs(
              ctor,
              [evaluate(expected)],
              messages(
                "Div(["
                ++ ctor
                ++ "(fun e -> (e.ctrl,e.alt,e.meta,e.shift))], [])",
                evt,
                fields,
              ),
            )
          );
        },
      )
    );
};

let event_tests =
  List.map(event_table, ~f=((attr, event_name, expected)) =>
    test_case(
      attr ++ " on " ++ event_name,
      `Quick,
      () => {
        let (sent, _) =
          fire(
            Test_Evaluator_Prelude.parse_and_evaluate(
              "Div([" ++ attr ++ "], [])",
            ),
            (node, extra) =>
            trigger(node, ~event_name, ~extra_fields=extra @ event_fields)
          );
        check(
          list(Test_Evaluator_Prelude.dhexp_typ),
          "msgs",
          [Test_Evaluator_Prelude.parse_and_evaluate(expected)],
          sent,
        );
      },
    )
  )
  @ [
    test_case(
      "OnInput reads the editing host's text",
      `Quick,
      () => {
        let html =
          Test_Evaluator_Prelude.parse_and_evaluate(
            {|Div([Create("contenteditable", "true"), OnInput(fun s -> s)], [Text("a")])|},
          );
        let (sent, _) =
          fire(
            html,
            (node, _) => {
              let target =
                Js.Unsafe.obj([|
                  ("isContentEditable", Js.Unsafe.inject(Js._true)),
                  ("textContent", Js.Unsafe.inject(Js.string("qa"))),
                |]);
              H.trigger_hook(
                node,
                ~type_id=HazelDOM.listener_id,
                ~name="hazel-event-input",
                ~f=((_, handle), evt) => handle(evt, ref(false)),
                ~arg=
                  Js.Unsafe.obj([|("target", Js.Unsafe.inject(target))|]),
              );
            },
          );
        check(
          list(Test_Evaluator_Prelude.dhexp_typ),
          "edited text",
          [Test_Evaluator_Prelude.parse_and_evaluate({|"qa"|})],
          sent,
        );
      },
    ),
    test_case(
      "OnInput and OnChange send the text",
      `Quick,
      () => {
        let html =
          Test_Evaluator_Prelude.parse_and_evaluate(
            {|Input([OnInput(fun s -> s ++ "!"), OnChange(fun s -> s ++ "?")])|},
          );
        let (typed, _) =
          fire(html, (node, extra) => control(node, extra, "oninput", "x"));
        let (changed, _) =
          fire(html, (node, extra) => control(node, extra, "onchange", "y"));
        check(
          list(Test_Evaluator_Prelude.dhexp_typ),
          "typed",
          [Test_Evaluator_Prelude.parse_and_evaluate({|"x!"|})],
          typed,
        );
        check(
          list(Test_Evaluator_Prelude.dhexp_typ),
          "changed",
          [Test_Evaluator_Prelude.parse_and_evaluate({|"y?"|})],
          changed,
        );
      },
    ),
    test_case(
      "a handler that fails sends nothing",
      `Quick,
      () => {
        let html =
          Test_Evaluator_Prelude.parse_and_evaluate(
            {|Input([OnInput(fun s -> int_of_string(s) + 1)])|},
          );
        let (typed, _) =
          fire(html, (node, extra) => control(node, extra, "oninput", "x"));
        check(list(Test_Evaluator_Prelude.dhexp_typ), "msgs", [], typed);
      },
    ),
  ];

/* The offsets, rounded. The element is undefined, not null: the event helper
   wraps every object, and to JavaScript null is one. */
let offset_tests = [
  test_case(
    "OnClickAt without a current target reads the offsets",
    `Quick,
    () => {
      let (sent, _) =
        fire(
          Test_Evaluator_Prelude.parse_and_evaluate(
            {|Div([OnClickAt(fun (x, y) -> x * 100 + y)], [])|},
          ),
          (node, extra) =>
          trigger(
            node,
            ~event_name="onclick",
            ~extra_fields=
              extra
              @ [
                ("currentTarget", Js.Unsafe.inject(Js.undefined)),
                ("offsetX", Js.Unsafe.inject(2.6)),
                ("offsetY", Js.Unsafe.inject(7.1)),
              ],
          )
        );
      check(
        list(Test_Evaluator_Prelude.dhexp_typ),
        "msgs",
        [int_exp(307)],
        sent,
      );
    },
  ),
];

/* A property of what html draws, after a redraw over an element where the
   user has set it to `now`. */
let redrawn = (html: string, prop: string, ~now: bool): bool =>
  with_page(() => {
    module Node = Virtual_dom.Vdom.Node;
    let value = Test_Evaluator_Prelude.parse_and_evaluate(html);
    let view = () => HazelDOM.render(ignore_msgs, value);
    let previous = view();
    let el = Node.to_dom_js_of_ocaml(previous);
    Js.Unsafe.set(el, Js.string(prop), Js.bool(now));
    let next =
      Node.Patch.apply_js_of_ocaml(
        Node.Patch.create(~previous, ~current=view()),
        el,
      );
    Js.to_bool(Js.Unsafe.get(next, Js.string(prop)));
  });

/* virtual_dom sets a plain property only when the drawing changes, so these
   would keep what the user did against the model. */
let redraw_tests =
  List.map(
    [
      ({|Input([Checked(false)])|}, "checked", false),
      ({|Input([Checked(true)])|}, "checked", true),
      ({|Option([Selected(false)], "a")|}, "selected", false),
      ({|Option([Selected(true)], "a")|}, "selected", true),
    ],
    ~f=((html, prop, expected)) =>
    test_case("a redraw resets " ++ html, `Quick, () =>
      check(bool, prop, expected, redrawn(html, prop, ~now=!expected))
    )
  );

/* Whether firing event_name at what html draws calls preventDefault. */
let prevented = (html: string, event_name: string): bool => {
  let prevented = ref(false);
  let node =
    HazelDOM.render(
      ignore_msgs,
      Test_Evaluator_Prelude.parse_and_evaluate(html),
    )
    |> H.unsafe_convert_exn;
  trigger(
    node,
    ~event_name,
    ~extra_fields=[
      (
        "preventDefault",
        Js.Unsafe.inject(Js.wrap_callback(() => prevented := true)),
      ),
    ],
  );
  prevented^;
};

/* The browser's own submit reloads the page: it is prevented, by OnSubmit
   wherever it is, and by every Form, which a Button in it submits. */
let prevent_tests = [
  test_case("OnSubmit prevents the browser's submit", `Quick, () =>
    check(
      bool,
      "prevented",
      true,
      prevented({|Div([OnSubmit(1)], [])|}, "onsubmit"),
    )
  ),
  test_case("a Form without OnSubmit prevents it too", `Quick, () =>
    check(
      bool,
      "prevented",
      true,
      prevented(
        {|Form([], [Button([OnClick(1)], [Text("go")])])|},
        "onsubmit",
      ),
    )
  ),
  test_case("a form made by Node prevents it too", `Quick, () =>
    check(
      bool,
      "prevented",
      true,
      prevented({|Node("form", [], [Button([], [])])|}, "onsubmit"),
    )
  ),
  /* A payload-less handler is its msg, and a hole or an error is none. */
  test_case("OnClick with a hole or an error sends nothing", `Quick, () =>
    List.iter(
      [{|Button([OnClick(?)], [])|}, {|Button([OnClick(1 / 0)], [])|}],
      ~f=src => {
        let (sent, _) =
          fire(Test_Evaluator_Prelude.parse_and_evaluate(src), (node, extra) =>
            trigger(node, ~event_name="onclick", ~extra_fields=extra)
          );
        check(list(Test_Evaluator_Prelude.dhexp_typ), src, [], sent);
      },
    )
  ),
  /* A handler that gives a hole is said to, not to have run too long. */
  test_case(
    "a handler that gives a hole is no value, not a timeout", `Quick, () =>
    check(
      result(Test_Evaluator_Prelude.dhexp_typ, string),
      "error",
      Error("its result is not a value: a hole or an error is in it"),
      HazelDOM.msg_of(
        Test_Evaluator_Prelude.parse_and_evaluate("fun x -> ?"),
        int_exp(1),
      ),
    )
  ),
];

/* The built-in livelits that draw with HazelDOM. */
let livelit_tests = [
  test_case("a livelit given a model it cannot read says so", `Quick, () =>
    switch (
      builtin("slider").view(IdTagged.FreshGrammar.Exp.string("x"), _ =>
        Virtual_dom.Vdom.Effect.Ignore
      )
    ) {
    | LivelitCtx.Vdom(node) =>
      check(
        string,
        "message",
        "Error: invalid model",
        H.inner_text(H.unsafe_convert_exn(node)),
      )
    | LivelitCtx.Html(_) => fail("expected the error message")
    }
  ),
  test_case(
    "js keeps its own view, whose input sets the code",
    `Quick,
    () => {
      let sent = ref([]);
      let model =
        IdTagged.FreshGrammar.Exp.(tuple([string("1 + 1"), string("")]));
      switch (
        builtin("js").view(
          model,
          action => {
            sent := [action, ...sent^];
            Virtual_dom.Vdom.Effect.Ignore;
          },
        )
      ) {
      | LivelitCtx.Vdom(node) =>
        let node = H.unsafe_convert_exn(node);
        H.User_actions.input_text(
          H.select_first_exn(node, ~selector="input"),
          ~text="2 + 2",
        );
        switch (sent^) {
        | [action] =>
          /* Built with SetModel's own arrow type, applied it is a value. */
          check(bool, "a value", true, ValueChecker.is_value(action));
          check(
            Test_Evaluator_Prelude.dhexp_typ,
            "new model",
            IdTagged.FreshGrammar.Exp.(
              tuple([string("2 + 2"), string("")])
            ),
            builtin("js").update(action, model),
          );
        /* none, or more than one */
        | _ => fail("expected one action")
        };
      | LivelitCtx.Html(_) => fail("js draws virtual DOM of its own")
      };
    },
  ),
  test_case(
    "slider draws a range input",
    `Quick,
    () => {
      let node =
        HazelDOM.render(ignore_msgs, html_view("slider", int_exp(42)))
        |> H.unsafe_convert_exn;
      check(
        string,
        "drawn",
        /* The value is a property, as dev's slider set it. */
        "input[max=100,min=0,type=range]{value=42}",
        shape(node),
      );
    },
  ),
  test_case(
    "emotion draws a face and a range input",
    `Quick,
    () => {
      let node =
        HazelDOM.render(ignore_msgs, html_view("emotion", int_exp(50)))
        |> H.unsafe_convert_exn;
      check(
        int,
        "circles",
        3,
        List.length(H.select(node, ~selector="circle")),
      );
      check(int, "paths", 1, List.length(H.select(node, ~selector="path")));
      check(
        int,
        "inputs",
        1,
        List.length(H.select(node, ~selector="input")),
      );
    },
  ),
  test_case("emotion's mouth and slider follow the model", `Quick, () =>
    List.iter(
      [
        (0, "M60 130 Q100 105.0 140 130"),
        (100, "M60 130 Q100 155.0 140 130"),
      ],
      ~f=((model, mouth)) => {
        let node =
          HazelDOM.render(ignore_msgs, html_view("emotion", int_exp(model)))
          |> H.unsafe_convert_exn;
        let only = selector =>
          switch (H.select(node, ~selector)) {
          | [Element(e)] => e
          /* Require a single element, excluding text and widgets. */
          | _ => fail("expected one " ++ selector)
          };
        check(
          option(string),
          "the mouth at " ++ string_of_int(model),
          Some(mouth),
          List.Assoc.find(only("path").attributes, ~equal=String.equal, "d"),
        );
        check(
          option(string),
          "the slider at " ++ string_of_int(model),
          Some(string_of_int(model)),
          List.Assoc.find(
            only("input").string_properties,
            ~equal=String.equal,
            "value",
          ),
        );
      },
    )
  ),
  test_case(
    "the slider's input sets its model, and the event bubbles",
    `Quick,
    () => {
      let (sent, stopped) =
        fire(html_view("slider", int_exp(42)), (node, extra) =>
          control(node, extra, "oninput", "7")
        );
      switch (sent) {
      | [action] =>
        check(
          Test_Evaluator_Prelude.dhexp_typ,
          "new model",
          int_exp(7),
          builtin("slider").update(action, int_exp(42)),
        )
      /* none, or more than one */
      | _ => fail("expected one action")
      };
      /* Stopping it broke undo after a drag: the editor listens above. */
      check(bool, "propagation stopped", false, stopped);
    },
  ),
  test_case(
    "a click sends its msg, and the event bubbles",
    `Quick,
    () => {
      let (sent, stopped) =
        fire(
          Test_Evaluator_Prelude.parse_and_evaluate(
            {|Button([OnClick(7)], [Text("go")])|},
          ),
          (node, extra) =>
          trigger(node, ~event_name="onclick", ~extra_fields=extra)
        );
      check(
        list(Test_Evaluator_Prelude.dhexp_typ),
        "msgs",
        [int_exp(7)],
        sent,
      );
      check(bool, "propagation stopped", false, stopped);
    },
  ),
];

let strip_tests = {
  open IdTagged.FreshGrammar;
  let one = Exp.int(1);
  let fold: Grammar.projector_data = {
    kind: Fold,
    model: "",
  };
  let wrappers = [
    ("parentheses", Exp.parens(one)),
    ("a closure", Exp.closure(Environment.empty, one)),
    ("a filter", Exp.filter(Residue(0, (Step, One)), one)),
    ("a cast", Exp.asc(one, Typ.int())),
    ("a projector", Exp.projector(fold, one)),
    (
      "all of them, nested",
      Exp.parens(
        Exp.asc(
          Exp.closure(
            Environment.empty,
            Exp.filter(Residue(0, (Step, One)), Exp.projector(fold, one)),
          ),
          Typ.int(),
        ),
      ),
    ),
  ];
  List.map(wrappers, ~f=((what, wrapped)) =>
    test_case("strips " ++ what, `Quick, () =>
      check(
        bool,
        "the value",
        true,
        phys_equal(DHExp.strip_value_wrappers(wrapped), one),
      )
    )
  );
};

/* The box's own keydown handler, fired with a fake event (no DOM): its
   target answers the selector in_text_field asks as the browser would, a
   slider (a range input) is not read-write and a text input is. So these
   check in_text_field's read of the target and the handler's use of it:
   a key that stays is stopped, one that reaches the editor bubbles. The
   selector is pinned whole, so an edit to it fails here; whether a
   browser classifies it as meant is for a browser run. */
let keep_keys_tests = {
  let stopped = (~ctrl, ~meta, ~text_field) => {
    let stopped = ref(false);
    let target =
      Js.Unsafe.obj([|
        ("tagName", Js.Unsafe.inject(Js.string("INPUT"))),
        ("selectionStart", Js.Unsafe.inject(0)),
        (
          "matches",
          Js.Unsafe.inject(
            Js.wrap_callback(selector =>
              Js.bool(
                text_field
                && String.equal(Js.to_string(selector), ":read-write"),
              )
            ),
          ),
        ),
      |]);
    let node =
      Virtual_dom.Vdom.Node.div(~attrs=[HazelDOM.keep_keys], [])
      |> H.unsafe_convert_exn;
    H.trigger(
      node,
      ~event_name="onkeydown",
      ~extra_fields=[
        ("ctrlKey", Js.Unsafe.inject(Js.bool(ctrl))),
        ("metaKey", Js.Unsafe.inject(Js.bool(meta))),
        ("target", Js.Unsafe.inject(target)),
        (
          "stopPropagation",
          Js.Unsafe.inject(Js.wrap_callback(() => stopped := true)),
        ),
      ],
    );
    stopped^;
  };
  let case = (what, ~ctrl, ~meta, ~text_field, expected) =>
    test_case(what, `Quick, () =>
      check(
        bool,
        "propagation stopped",
        expected,
        stopped(~ctrl, ~meta, ~text_field),
      )
    );
  [
    case(
      "the box lets Ctrl+Z on a slider bubble to the editor",
      ~ctrl=true,
      ~meta=false,
      ~text_field=false,
      false,
    ),
    case(
      "the box lets Cmd+Z on a slider bubble to the editor",
      ~ctrl=false,
      ~meta=true,
      ~text_field=false,
      false,
    ),
    case(
      "the box stops Ctrl+Z in a text input, the field's own undo",
      ~ctrl=true,
      ~meta=false,
      ~text_field=true,
      true,
    ),
    case(
      "the box stops Cmd+Z in a text input, the field's own undo",
      ~ctrl=false,
      ~meta=true,
      ~text_field=true,
      true,
    ),
    case(
      "the box stops a plain key on a slider",
      ~ctrl=false,
      ~meta=false,
      ~text_field=false,
      true,
    ),
    case(
      "the box stops a plain key in a text field",
      ~ctrl=false,
      ~meta=false,
      ~text_field=true,
      true,
    ),
  ];
};

/* A value of type ty, drawn by following the type, so that a constructor
   added to Html or Attr is drawn here too. fuel bounds how deep lists nest,
   and only a list leads from Html back to Html; shortest is the least length
   of a list. A Bool is always true: a flag that is false rightly draws
   nothing, which the attribute law below could not tell from an attribute
   that was not read. */
let rec gen_value =
        (~fuel: int, ~shortest: int, ty: Typ.t): QCheck.Gen.t(DHExp.t) => {
  open QCheck.Gen;
  module Exp = IdTagged.FreshGrammar.Exp;
  module Pat = IdTagged.FreshGrammar.Pat;
  switch (Typ.written_term(ty)) {
  | Parens(ty)
  | Rec(_, ty) => gen_value(~fuel, ~shortest, ty)
  | TypParamAp(head, _) => gen_value(~fuel, ~shortest, head)
  | Var(name) =>
    switch (TyVar.written(name)) {
    | "m" => pure(Exp.int(1))
    | "Html" => gen_value(~fuel, ~shortest, BuiltinsADT.HTML.t)
    | "Attr" => gen_value(~fuel, ~shortest, BuiltinsADT.HTML.attr)
    /* Names are an open set; Html and Attr name no other type outside a
       handler's payload. */
    | name => failwith("gen_value: no values of the type " ++ name)
    }
  | Atom(String) => map(s => Exp.string(s), oneof_list(["a", "b1", "svg"]))
  | Atom(Int) => map(n => Exp.int(n), int_bound(9))
  | Atom(Bool) => pure(Exp.bool(true))
  | List(ty) =>
    map(
      ds =>
        Exp.list_lit(~ty=IdTagged.FreshGrammar.Typ.unknown(Internal), ds),
      list_size(
        int_range(shortest, fuel <= 0 ? shortest : 3),
        gen_value(~fuel=fuel - 1, ~shortest, ty),
      ),
    )
  | Prod(entries) =>
    map(
      ds =>
        Exp.tuple_entries(
          List.map2_exn(entries, ds, ~f=(entry, value) =>
            switch (TupleEntry.known_label_name(entry)) {
            | None => Grammar.Unlabeled(value)
            | Some(label) => Exp.labeled(label, value)
            }
          ),
        ),
      flatten_list(
        List.map(entries, ~f=entry =>
          gen_value(~fuel, ~shortest, TupleEntry.value(entry))
        ),
      ),
    )
  /* Every event produces the same action type, regardless of its payload. */
  | Arrow(_, result) =>
    map(
      body => Exp.fn(Pat.var("x"), body, None, None),
      gen_value(~fuel, ~shortest, result),
    )
  | Sum(variants) =>
    let* (name, arg) =
      oneof_list(
        List.filter_map(
          variants,
          ~f=
            fun
            | ConstructorMap.Variant(name, _, arg) => Some((name, arg))
            | BadEntry(_) => None,
        ),
      );
    let ctr = Exp.constructor(name, None);
    switch (arg) {
    | None => pure(ctr)
    | Some(ty) =>
      map(d => Exp.ap(Forward, ctr, d), gen_value(~fuel, ~shortest, ty))
    };
  /* Html and Attr use no other form of type. One that they come to use
     fails here, and needs a case above. */
  | Unknown(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | TypAbs(_)
  | TypTuple(_)
  | Deferral
  | Label(_)
  | Projector(_)
  | Poly(_)
  | ProdProjection(_)
  | ProdExtension(_)
  | Path(_)
  | TypeMember(_)
  | Sig(_) => failwith("gen_value: no values of the type " ++ Typ.show(ty))
  };
};

/* Generate one shallow witness from each alternative of the actual type.
   Apart from Anchor and custom tags the constructor spells the tag. */
let element_test =
  test_case(
    "each Html constructor draws the expected node",
    `Quick,
    () => {
      let rand = Stdlib.Random.State.make([|42|]);
      let variants =
        Typ.get_sum_constructors(Ctx.empty, BuiltinsADT.HTML.t)
        |> Option.value_exn;
      List.iter(
        variants,
        ~f=
          fun
          | BadEntry(_) => fail("hole in the Html type")
          | ConstructorMap.Variant(name, _, _) as variant => {
              let html =
                gen_value(~fuel=0, ~shortest=0, Typ.temp(Sum([variant])))
                |> QCheck.Gen.generate1(~rand)
                |> Test_Evaluator_Prelude.evaluate;
              let argument = () =>
                Unboxing.read_data(Variant, html)
                |> Option.value_exn
                |> snd
                |> Option.value_exn;
              let text = d =>
                Unboxing.read_data(Atom(String), d) |> Option.value_exn;
              let node =
                HazelDOM.render(ignore_msgs, html) |> H.unsafe_convert_exn;
              switch (name, node) {
              | ("Text", Text(s)) =>
                check(string, name, text(argument()), s)
              | (_, Element(e)) =>
                let tag =
                  switch (name) {
                  | "Node"
                  | "Keyed" =>
                    let (tag, _, _) =
                      Unboxing.read_triple(argument()) |> Option.value_exn;
                    text(tag);
                  | "Anchor" => "a"
                  | name => String.lowercase(name)
                  };
                check(string, name, tag, e.tag_name);
                check(
                  bool,
                  name,
                  false,
                  H.has_class(node, ~cls="hazel-dom-error"),
                );
              /* Widgets must also expose the element they draw. */
              | _ => fail("unexpected node for " ++ name)
              };
            },
      );
    },
  );

let arb_value =
    (~fuel=3, ~shortest: int, ty: Typ.t): QCheck.arbitrary(DHExp.t) =>
  QCheck.make(
    ~print=QCheck_Util.show_core_exp,
    gen_value(~fuel, ~shortest, ty),
  );

/* Send one event to each hook, which runs its handlers in order. */
let event_names = (el: H.element) =>
  List.filter_map(el.hooks, ~f=((name, _)) =>
    String.chop_prefix(name, ~prefix="hazel-event-")
  )
  |> List.dedup_and_sort(~compare=String.compare);

/* Observe each installed handler, including ones deep in the tree and
   multiple listeners for one event. Keep its position and effects so
   mapping cannot silently change any of them. */
type delivery = {
  path: list(int),
  name: string,
  prevent: bool,
  stop: bool,
  messages: list(int),
};
let observe = (~holes=false, html) => {
  let sent = ref([]);
  let inject = msg => {
    switch (Unboxing.unbox(Atom(Int), DHExp.strip_value_wrappers(msg))) {
    | Matches(n) => sent := [Bigint.to_int(n) |> Option.value_exn, ...sent^]
    | DoesNotMatch
    | IndetMatch => fail("expected an Int message")
    };
    Virtual_dom.Vdom.Effect.Ignore;
  };
  let root =
    HazelDOM.render({ HazelDOM.inject: inject }, html)
    |> H.unsafe_convert_exn;
  let rec visit = (path, node: H.t) =>
    switch (node) {
    | Text(_)
    | Widget => []
    | Element(el) =>
      check(
        bool,
        "no marked hole",
        false,
        !holes && H.has_class(node, ~cls="hazel-dom-error"),
      );
      let here =
        List.map(
          event_names(el),
          ~f=name => {
            sent := [];
            let prevent = ref(false);
            let stop = ref(false);
            let set = r =>
              Js.Unsafe.inject(Js.wrap_callback(() => r := true));
            trigger(
              node,
              ~event_name="on" ++ name,
              ~extra_fields=
                sample()
                @ [
                  ("preventDefault", set(prevent)),
                  ("stopPropagation", set(stop)),
                ],
            );
            /* Every form also prevents navigation without sending a message,
               and an element that listens to drop prevents dragover. */
            if (!holes
                && !(
                     String.Caseless.equal(el.tag_name, "form")
                     && String.equal(name, "submit")
                     || String.equal(name, "drop")
                     && List.mem(
                          event_names(el),
                          "dragover",
                          ~equal=String.equal,
                        )
                     || String.equal(name, "dragover")
                     && List.mem(
                          event_names(el),
                          "drop",
                          ~equal=String.equal,
                        )
                   )) {
              check(bool, name, false, List.is_empty(sent^));
            };
            {
              path,
              name,
              prevent: prevent^,
              stop: stop^,
              messages: List.rev(sent^),
            };
          },
        );
      here
      @ List.concat_mapi(el.children, ~f=(i, child) =>
          visit([i, ...path], child)
        );
    };
  (root, visit([], root));
};

let check_tree = html =>
  List.for_all(snd(observe(html)), ~f=d =>
    List.for_all(d.messages, ~f=Int.equal(1))
  );

let span = attr => {
  open IdTagged.FreshGrammar;
  let list = Exp.list_lit(~ty=Typ.unknown(Internal));
  Exp.ap(
    Forward,
    Exp.constructor("Span", None),
    Exp.tuple([list([attr]), list([])]),
  );
};

/* Whether an attribute put anything on a span. A listener receives a
   bubbled event, even if the span isn't a form control. */
let changed = (node: H.t) =>
  switch (node) {
  | Element({
      attributes,
      string_properties,
      bool_properties,
      styles,
      handlers,
      hooks,
      _,
    }) =>
    !(
      List.is_empty(attributes)
      && List.is_empty(string_properties)
      && List.is_empty(bool_properties)
      && List.is_empty(styles)
      && List.is_empty(handlers)
      && List.is_empty(hooks)
    )
  | Text(_)
  | Widget => false
  };

let leaves_a_trace = attr => {
  let (node, deliveries) = observe(span(attr));
  List.iter(deliveries, ~f=d =>
    if (!String.equal(d.name, "dragover")) {
      check(list(int), d.name, [1], d.messages);
    }
  );
  changed(node);
};

/* Try every attribute with the same argument. Malformed parts include a
   hole or an error where the argument itself, a tuple entry or a list
   member should be. A listener may still be installed and check the
   handler when the event arrives. */
let attribute_laws = {
  open IdTagged.FreshGrammar;
  /* The only arguments that can specify absence are a false flag,
     a named false flag and an empty list. */
  let off = d =>
    Option.equal(
      Bool.equal,
      Some(false),
      Unboxing.read_data(Atom(Bool), d),
    );
  let inactive = arg =>
    off(arg)
    || Option.exists(Unboxing.read_data(ListLit, arg), ~f=((items, _)) =>
         List.is_empty(items)
       )
    || (
      switch (Unboxing.read_data(Tuple(2), arg)) {
      | Some([_, b]) => off(b)
      | _ => false
      }
    );
  let try_each = arg =>
    List.for_all(
      variant_names(BuiltinsADT.HTML.attr),
      ~f=name => {
        let d = Exp.ap(Forward, Exp.constructor(name, None), arg);
        let refused = ref(false);
        let log = msg => refused := !String.is_empty(msg);
        let on_page =
          HazelDOM.render(~log, ignore_msgs, span(d))
          |> H.unsafe_convert_exn
          |> changed;
        if (refused^) {
          !on_page;
        } else {
          on_page || inactive(arg);
        };
      },
    );
  [
    test_case("every Attr with a hole or error is drawn or logged", `Quick, () =>
      List.iter(
        ["?", "1 / 0", {|("x" : ?) : Int|}],
        ~f=src => {
          let bad = Test_Evaluator_Prelude.parse_and_evaluate(src);
          let s = Exp.string("x");
          List.iter(
            [
              bad,
              Exp.tuple([bad, s]),
              Exp.tuple([s, bad]),
              Exp.list_lit(~ty=Typ.unknown(Internal), [bad]),
            ],
            ~f=arg =>
            check(bool, src, true, try_each(arg))
          );
        },
      )
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=12,
      ~count=300,
      "every Attr draws or logs a refusal on arbitrary arguments",
      QCheck_Util.arb_exp_full(~size=6, ~fuel=2, ()),
      /* An attribute gets what statics made of a program: a signature in it is
         closed there, and one that is open has no meaning yet. */
      arg =>
      try_each(snd(StandaloneProgram.statics_and_elab(arg)))
    );
};

/* Check the generated arguments independently against the builtin types. */
let well_typed = (name, term) => {
  let expected = Test_Statics_Prelude.parse_typ(name ++ "(Int)");
  let annotated = IdTagged.FreshGrammar.Exp.asc(term, expected);
  List.is_empty(
    Test_Statics_Prelude.errors(
      Test_Statics_Prelude.statics_unchecked(annotated),
    ),
  );
};

let type_laws =
  QuickAndSlow.law(
    ~quick=50,
    ~count=300,
    "every value of type Html(m) is drawn without a marked hole",
    arb_value(~shortest=0, BuiltinsADT.HTML.t),
    check_tree,
  )
  @ QuickAndSlow.law(
      ~quick=100,
      ~count=300,
      "every value of type Attr(m) is read",
      /* No list is empty: Classes([]) rightly draws nothing. */
      arb_value(~shortest=1, BuiltinsADT.HTML.attr),
      leaves_a_trace,
    )
  /* Type checking expands the recursive sum. Check shallow examples
     in quick tests and all 300 full trees and attributes in the full run. */
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=300,
      ~slow_cases=arb_value(~shortest=0, BuiltinsADT.HTML.t),
      "generated trees type check as Html(Int)",
      arb_value(~fuel=1, ~shortest=0, BuiltinsADT.HTML.t),
      well_typed("Html"),
    )
  @ QuickAndSlow.law(
      ~quick=20,
      ~count=300,
      "generated attributes type check as Attr(Int)",
      arb_value(~shortest=1, BuiltinsADT.HTML.attr),
      well_typed("Attr"),
    );

/* Observe equality of views at the page. Functions are compared by
   sending the event to both and observing every message and effect. */
let mapping_laws = {
  open IdTagged.FreshGrammar;
  let eval = Test_Evaluator_Prelude.parse_and_evaluate;
  let case = (name, ty, build, view) => {
    let id = lazy(eval("fun n -> n"));
    let f = lazy(eval("fun n -> n + 3"));
    let g = lazy(eval("fun n -> n * 2"));
    let fg = lazy(eval("fun n -> n * 2 + 3"));
    let map = (d, fn) =>
      Test_Evaluator_Prelude.evaluate(
        Exp.ap(
          Forward,
          Exp.builtin_fun(name),
          Exp.tuple([d, Lazy.force(fn)]),
        ),
      );
    let seen = d => {
      let (node, sent) = observe(view(d));
      (shape(node), sent);
    };
    QuickAndSlow.law(
      ~quick=6,
      ~count=200,
      ~slow_cases=arb_value(~shortest=0, ty),
      name ++ " preserves identity and composition and maps every message",
      arb_value(~fuel=1, ~shortest=0, ty),
      value => {
        let d = build(value);
        let (tree, sent) as before = seen(d);
        let expected = (
          tree,
          List.map(sent, ~f=delivery =>
            {
              ...delivery,
              messages: List.map(delivery.messages, ~f=n => n * 2 + 3),
            }
          ),
        );
        let composed = seen(map(d, fg));
        check(
          bool,
          "identity",
          true,
          Poly.equal(before, seen(map(d, id))),
        );
        check(
          bool,
          "composition",
          true,
          Poly.equal(composed, seen(map(map(d, g), f))),
        );
        check(bool, "messages", true, Poly.equal(expected, composed));
        true;
      },
    );
  };
  /* Always include an event below a child, even on a draw of bare text. */
  let nested = d => {
    let click =
      Exp.ap(Forward, Exp.constructor("OnClick", None), Exp.int(7));
    let list = Exp.list_lit(~ty=Typ.unknown(Internal));
    Exp.ap(
      Forward,
      Exp.constructor("Div", None),
      Exp.tuple([list([]), list([span(click), d])]),
    );
  };
  /* Holes in place of some tails or members of its lists: children, attributes,
     keyed pairs, style pairs and classes, at any depth. */
  let with_holes = (d, seed) => {
    let state = Stdlib.Random.State.make([|seed|]);
    let f_exp = (continue, e: Exp.t) =>
      switch (e.term) {
      | ListLit((items, ty)) =>
        let items =
          List.map(items, ~f=item =>
            Stdlib.Random.State.int(state, 4) == 0 ? Exp.empty_hole() : item
          );
        let choice = Stdlib.Random.State.int(state, 6);
        if (choice == 0) {
          continue(
            List.fold_right(items, ~init=Exp.empty_hole(), ~f=Exp.cons(~ty)),
          );
        } else {
          let list = continue(Exp.list_lit(~ty, items));
          choice == 1 ? Exp.list_concat(~ty, list, Exp.empty_hole()) : list;
        };
      /* Only the members of lists are replaced. */
      | _ => continue(e)
      };
    Language.Exp.map_term(~f_exp, d);
  };
  let around_holes = {
    let plus = lazy(eval("fun n -> n + 3"));
    let arb = arb =>
      QCheck.(
        map(((d, seed)) => with_holes(nested(d), seed), pair(arb, int))
        |> set_print(QCheck_Util.show_core_exp)
      );
    QuickAndSlow.law(
      ~quick=12,
      ~count=200,
      ~slow_cases=arb(arb_value(~shortest=1, BuiltinsADT.HTML.t)),
      "html_map maps all that is drawn around a hole",
      arb(arb_value(~fuel=1, ~shortest=1, BuiltinsADT.HTML.t)),
      d => {
        let seen = d => {
          let (node, sent) = observe(~holes=true, d);
          (shape(node), sent);
        };
        let (tree, sent) = seen(d);
        let mapped =
          Exp.ap(
            Forward,
            Exp.builtin_fun("html_map"),
            Exp.tuple([d, Lazy.force(plus)]),
          )
          |> Test_Evaluator_Prelude.evaluate
          |> seen;
        let expected =
          List.map(sent, ~f=delivery =>
            {
              ...delivery,
              messages: List.map(delivery.messages, ~f=n => n + 3),
            }
          );
        check(string, "drawn alike", tree, fst(mapped));
        check(
          bool,
          "messages around gaps",
          true,
          Poly.equal(expected, snd(mapped)),
        );
        true;
      },
    );
  };
  /* Even a constant mapper must leave failed responses silent, including
     their browser effects. A working sibling witnesses every dispatch. */
  let failures_stay_silent = html => {
    let (tree, sent) = observe(~holes=true, html);
    let mapped =
      Exp.ap(
        Forward,
        Exp.builtin_fun("html_map"),
        Exp.tuple([
          html,
          Exp.fn(Pat.var("ignored"), Exp.int(7), None, None),
        ]),
      )
      |> Test_Evaluator_Prelude.evaluate;
    let (tree', sent') = observe(~holes=true, mapped);
    let expected =
      List.map(sent, ~f=d =>
        {
          ...d,
          messages: List.map(d.messages, ~f=_ => 7),
        }
      );
    check(
      bool,
      "a working sibling sent a message",
      true,
      List.exists(sent, ~f=d => List.mem(d.messages, 2, ~equal=Int.equal)),
    );
    check(string, "same view", shape(tree), shape(tree'));
    check(
      bool,
      "only successes map, with the same effects",
      true,
      Poly.equal(expected, sent'),
    );
    true;
  };
  let failures = {
    let failed =
      lazy(
        List.map(
          [
            "OnClick(?)",
            "OnClick(1 / 0)",
            {|OnClick((("bad" : ?) : Int))|},
            "OnClickAt(fun e -> ?)",
            {|On("click", fun e -> 1 / 0)|},
            {|OnCustom("click", fun e -> (message=?, preventDefault=true, stopPropagation=true))|},
            {|OnCustom("click", fun e -> (message=1, preventDefault=?, stopPropagation=true))|},
          ],
          ~f=a =>
          eval("Button([" ++ a ++ ", OnClick(2)], [])")
        )
        @ [
          eval(
            "type Foo = + Whatever in let f : ? = Whatever in Button([OnClick(f(1)), OnClick(2)], [])",
          ),
        ]
      );
    let cases = {
      open QCheck.Gen;
      let* d = gen_value(~fuel=1, ~shortest=0, BuiltinsADT.HTML.t);
      let* button = oneof_list(Lazy.force(failed));
      let* first = bool;
      let list = Exp.list_lit(~ty=Typ.unknown(Internal));
      pure(
        Exp.ap(
          Forward,
          Exp.constructor("Div", None),
          Exp.tuple([list([]), list(first ? [d, button] : [button, d])]),
        ),
      );
    };
    QuickAndSlow.law(
      ~quick=3,
      ~count=40,
      "html_map leaves failed messages silent under a constant mapper",
      QCheck.make(~print=QCheck_Util.show_core_exp, cases),
      failures_stay_silent,
    );
  };
  failures
  @ case("html_map", BuiltinsADT.HTML.t, nested, Fn.id)
  @ case("attr_map", BuiltinsADT.HTML.attr, Fn.id, span)
  @ around_holes;
};

/* Whether a drag over an element with these attributes may drop there. */
let dragover_tests =
  List.map(
    [
      ({|OnDrop(fun d -> d.text)|}, true, []),
      ({|OnDrop(fun d -> d.text), OnCustom("dragover", ?)|}, true, []),
      (
        {|OnDrop(fun d -> d.text), OnCustom("dragover", fun e -> ?)|},
        true,
        [],
      ),
      ({|On("drop", fun e -> e.drag.text)|}, true, []),
      (
        {|OnDragOver(fun d -> "over"), OnDrop(fun d -> d.text)|},
        true,
        ["over"],
      ),
      ({|OnDragOver(fun d -> "over")|}, false, ["over"]),
      (
        {|OnDrop(fun d -> d.text), OnCustom("dragover", fun e -> (message="no", preventDefault=false, stopPropagation=false))|},
        false,
        ["no"],
      ),
      (
        {|OnDrop(fun d -> d.text), OnCustom("dragover", fun e -> (message="yes", preventDefault=true, stopPropagation=false))|},
        true,
        ["yes"],
      ),
    ],
    ~f=((attrs, prevents, messages)) =>
    test_case(
      "dragover with " ++ attrs,
      `Quick,
      () => {
        let (sent, prevented, stopped) =
          dispatch(view_with(attrs), "dragover", sample());
        check(bool, "prevented", prevents, prevented);
        check(bool, "stopped", false, stopped);
        check(
          list(Test_Evaluator_Prelude.dhexp_typ),
          "messages",
          List.map(messages, ~f=s => IdTagged.FreshGrammar.Exp.string(s)),
          sent,
        );
      },
    )
  );

/* Whether the browser is kept from its own reaction to a drop, as opening a
   dropped link in place of the editor. */
let drop_tests =
  [
    test_case(
      "a dropped link cannot navigate away from a read-only input",
      `Quick,
      () => {
        let (_, prevented, _) =
          dispatch(
            view_with({|OnDrop(fun d -> d.text)|}),
            "drop",
            [
              (
                "target",
                Js.Unsafe.pure_js_expr(
                  "({tagName:'INPUT',selectionStart:0,matches:()=>false})",
                ),
              ),
              (
                "dataTransfer",
                Js.Unsafe.pure_js_expr(
                  "({types:['text/uri-list','text/plain']})",
                ),
              ),
            ],
          );
        check(bool, "prevent navigation", true, prevented);
      },
    ),
  ]
  @ List.map(
      [
        ({|OnDrop(fun d -> d.text)|}, true, ["dropped"]),
        ({|On("drop", fun e -> e.drag.text)|}, true, ["dropped"]),
        /* A handler that fails sends nothing, and the link must not open. */
        ({|OnDrop(fun d -> ?)|}, true, []),
        (
          {|OnDragOver(fun d -> "over"), OnDrop(fun d -> d.text)|},
          true,
          ["dropped"],
        ),
        (
          {|OnCustom("drop", fun e -> (message="own", preventDefault=false, stopPropagation=false))|},
          true,
          ["own"],
        ),
        ({|OnDragOver(fun d -> "over")|}, false, []),
        /* Accepting a drag never gives permission to leave the page. */
        (
          {|OnCustom("dragover", fun e -> (message="ok",preventDefault=true,stopPropagation=false))|},
          true,
          [],
        ),
        (
          {|OnDrop(fun d -> d.text), OnCustom("dragover", fun e -> (message="yes", preventDefault=true, stopPropagation=false))|},
          true,
          ["dropped"],
        ),
      ],
      ~f=((attrs, prevents, messages)) =>
      test_case(
        "drop with " ++ attrs,
        `Quick,
        () => {
          let (sent, prevented, stopped) =
            dispatch(view_with(attrs), "drop", sample());
          check(bool, "prevented", prevents, prevented);
          check(bool, "stopped", false, stopped);
          check(
            list(Test_Evaluator_Prelude.dhexp_typ),
            "messages",
            List.map(messages, ~f=s => IdTagged.FreshGrammar.Exp.string(s)),
            sent,
          );
        },
      )
    );

let drop_in_field_test = (~link) =>
  test_case(
    "only native text targets keep the browser drop of "
    ++ (link ? "a link" : "text"),
    `Quick,
    () => {
      let view =
        Test_Evaluator_Prelude.parse_and_evaluate(
          {|Div([OnDrop(fun d -> d.text), BoolAttr("contenteditable",true)],[Text("drop")])|},
        );
      let text = link ? "https://example.org/" : "dropped";
      let data = transfer(text);
      if (link) {
        Js.Unsafe.set(
          data,
          "types",
          Js.Unsafe.pure_js_expr("['text/uri-list','text/plain']"),
        );
      };
      let check_target = (label, fields, expected) => {
        let target = Js.Unsafe.obj(Array.of_list(fields));
        List.iter(
          ["dragover", "drop"],
          ~f=name => {
            let (sent, prevented, _) =
              dispatch(
                view,
                name,
                [
                  ("target", Js.Unsafe.inject(target)),
                  ("dataTransfer", data),
                ],
              );
            check(bool, label ++ " " ++ name, expected, prevented);
            check(
              list(Test_Evaluator_Prelude.dhexp_typ),
              "one message at drop",
              String.equal(name, "drop")
                ? [IdTagged.FreshGrammar.Exp.string(text)] : [],
              sent,
            );
          },
        );
      };
      check_target(
        "inside editor",
        [("isContentEditable", Js.Unsafe.inject(Js._true))],
        true,
      );
      check_target("beside editor", [], true);
      let input = (kind, selection, expected) =>
        check_target(
          kind,
          [
            ("tagName", Js.Unsafe.inject(Js.string("INPUT"))),
            ("type", Js.Unsafe.inject(Js.string(kind))),
            ("matches", Js.Unsafe.inject(Js.wrap_callback(_ => Js._true))),
            ("selectionStart", selection),
          ],
          expected,
        );
      input("text", Js.Unsafe.inject(0), false);
      input("date", Js.Unsafe.inject(Js.null), true);
      input("time", Js.Unsafe.inject(Js.null), true);
      input("email", Js.Unsafe.inject(Js.null), false);
      input("number", Js.Unsafe.inject(Js.null), false);
    },
  );

let map_examples = {
  let eval = Test_Evaluator_Prelude.parse_and_evaluate;
  let send = (src, event, expected, prevent, stop) =>
    test_case(
      src,
      `Quick,
      () => {
        let (sent, p, s) = dispatch(eval(src), event, sample());
        check(
          list(Test_Evaluator_Prelude.dhexp_typ),
          event,
          [eval(expected)],
          sent,
        );
        check(bool, "preventDefault", prevent, p);
        check(bool, "stopPropagation", stop, s);
      },
    );
  [
    send(
      {|Div([OnClick(1)] @ ?, [Text("prefix")] @ ?)|},
      "click",
      "1",
      false,
      false,
    ),
    send(
      {|html_map(Div([OnClick(1)] @ ?, [Text("prefix")] @ ?),fun n -> 7)|},
      "click",
      "7",
      false,
      false,
    ),
    send(
      {|html_map(TextArea([OnClick(3)],?),fun n -> n+1)|},
      "click",
      "4",
      false,
      false,
    ),
    send({|Option([OnClick(5)],?)|}, "click", "5", false, false),
    test_case(
      "html_map reads wrapped tuples as the renderer does",
      `Quick,
      () => {
        let map =
          List.find_exn(BuiltinsHtml.builtins, ~f=fn =>
            String.equal(fn.name, "html_map")
          );
        let id = eval("fun x -> x");
        List.iter(
          [{|Div([], [Text("ok")])|}, {|Node("div", [], [Text("ok")])|}],
          ~f=src => {
            let view = eval(src);
            let wrapped =
              switch (view.term) {
              | Ap(dir, ctor, args) =>
                DHExp.fresh(Ap(dir, ctor, DHExp.fresh(Parens(args))))
              /* Both examples have a tuple payload. */
              | _ => fail("expected a constructor application")
              };
            check(string, src, "div('ok')", draw(wrapped));
            let result =
              map.imp(IdTagged.FreshGrammar.Exp.tuple([wrapped, id]));
            check(
              option(string),
              src,
              Some(draw(wrapped)),
              Option.map(result, ~f=draw),
            );
          },
        );
      },
    ),
    test_case(
      "a hole for a keyed row stays one hole under html_map",
      `Quick,
      () => {
        let src = {|Keyed("div",[],[?,(?,Text("kept"))])|};
        check(
          string,
          "same gaps",
          draw(eval(src)),
          draw(eval("html_map(" ++ src ++ ",fun n -> 7)")),
        );
      },
    ),
    test_case("html_map stays only around what it cannot read", `Quick, () =>
      List.iter(
        [
          (
            {|html_map(Div@<Any>([?, OnClick@<Any>(1)], [Text@<Any>("a"), ?, Div@<Any>([], [?])]), fun n -> n + 1)|},
            {|Div@<Any>([attr_map(?, fun n -> n + 1), OnClick@<Any>(2)], [Text@<Any>("a"), html_map(?, fun n -> n + 1), Div@<Any>([], [html_map(?, fun n -> n + 1)])])|},
          ),
          (
            {|html_map(Keyed@<Any>("p", [], [("a", ?), ("b", Button@<Any>([OnClick@<Any>(1)], []))]), fun n -> n + 1)|},
            {|Keyed@<Any>("p", [], [("a", html_map(?, fun n -> n + 1)), ("b", Button@<Any>([OnClick@<Any>(2)], []))])|},
          ),
        ],
        ~f=((mapped, expected)) =>
        check(
          testable(
            Fmt.using(QCheck_Util.show_core_exp, Fmt.string),
            Alcotest.equal(Test_Evaluator_Prelude.dhexp_typ),
          ),
          mapped,
          eval(expected),
          eval(mapped),
        )
      )
    ),
    send(
      {|let v : Html(Int) = Button([OnClick(3)], [Br, Text("three")]) in html_map(v, fun n -> n == 3) : Html(Bool)|},
      "click",
      "true",
      false,
      false,
    ),
    send(
      {|let a : Attr(Int) = OnWheel(fun w -> w.deltaMode) in Input([attr_map(a, fun n -> n == 1)]) : Html(Bool)|},
      "wheel",
      "true",
      false,
      false,
    ),
    send(
      {|let prefix = "seen " in let view = Input([On("paste", fun e -> prefix ++ e.paste)]) in html_map(view, fun s -> s ++ "!")|},
      "paste",
      {|"seen pasted!"|},
      false,
      false,
    ),
    send(
      {|let a = OnCustom("keydown", fun e -> (message=e.keyboard.key, preventDefault=e.keyboard.ctrl, stopPropagation=e.keyboard.shift)) in Input([attr_map(a, fun s -> s ++ "!")])|},
      "keydown",
      {|"a!"|},
      true,
      false,
    ),
  ];
};

/* A form with a keyed list and a replaceable field beside it. Key 0
   belongs to the latter. Other numbers are the keys of the list. */
module FormHistory = {
  open IdTagged.FreshGrammar;
  module Node = Virtual_dom.Vdom.Node;
  type step =
    | Focus(int)
    | Click(int)
    | Type
    | Select
    | Enter
    | Blur
    | View(list(int))
    | Redraw
    | SetText(int, string);
  let list = Exp.list_lit(~ty=Typ.unknown(Internal));
  let app = (name, arg) =>
    Exp.ap(Forward, Exp.constructor(name, None), arg);
  let handler = n => Exp.fn(Pat.var("e"), Exp.int(n), None, None);
  let on = (name, n) =>
    app("On", Exp.tuple([Exp.string(name), handler(n)]));
  let view = (dom, ids, version, declared) => {
    let field = i =>
      app(
        "Input",
        list(
          Option.to_list(
            Option.map(declared[i], ~f=s => app("Value", Exp.string(s))),
          )
          @ [
            app("Id", Exp.string(Int.to_string(i))),
            app("OnChange", handler(version + i)),
            app("OnBlur", Exp.int(10 + i)),
            app("OnClick", Exp.int(20 + i)),
            on("selectionchange", 30 + i),
          ],
        ),
      );
    let rows =
      List.filter_map(ids, ~f=i =>
        i == 0
          ? None
          : Some(Exp.tuple([Exp.string(Int.to_string(i)), field(i)]))
      );
    let keyed =
      app("Keyed", Exp.tuple([Exp.string("div"), list([]), list(rows)]));
    let side =
      List.mem(ids, 0, ~equal=Int.equal)
        ? field(0) : Exp.constructor("Br", None);
    let attrs = [
      app("OnSubmit", Exp.int(40)),
      app("OnChange", handler(41)),
      on("focusout", 42),
    ];
    HazelDOM.render(
      dom,
      app("Form", Exp.tuple([list(attrs), list([keyed, side])])),
    );
  };

  type model = {
    mutable ids: list(int),
    mutable version: int,
    mutable focus: option(int),
    declared: array(option(string)),
    live: array(string),
    mutable before_edit: option(string),
    mutable selected: bool,
  };
  let has = (m, i) => List.mem(m.ids, i, ~equal=Int.equal);
  /* Enter and blur commit the current edit before any later message. */
  let commit = (m, i) => {
    let changed =
      Option.exists(m.before_edit, ~f=s => !String.equal(s, m.live[i]));
    let messages = changed ? [m.version + i, 41] : [];
    m.before_edit = None;
    messages;
  };
  let blur = m =>
    switch (m.focus) {
    | None => []
    | Some(i) =>
      m.focus = None;
      m.selected = false;
      commit(m, i) @ [10 + i, 42];
    };
  /* A patch discards deleted fields without a commit. Surviving edits
     belong to the same key and go to the new handler. */
  let update = (m, ids) => {
    m.ids = ids;
    m.version = m.version + 100;
    Array.iteri(m.live, ~f=(i, _) =>
      if (!has(m, i)) {
        m.live[i] = Option.value(m.declared[i], ~default="");
      }
    );
    if (Option.exists(m.focus, ~f=i => !has(m, i))) {
      m.focus = None;
      m.before_edit = None;
      m.selected = false;
    };
    [];
  };
  /* A new declaration replaces the edit. An unchanged one leaves it alone. */
  let set_text = (m, i, s) => {
    if (!Option.equal(String.equal, m.declared[i], Some(s))) {
      m.declared[i] = Some(s);
      m.live[i] = s;
      if (Option.equal(Int.equal, m.focus, Some(i))) {
        m.selected = false;
      };
    };
    update(m, m.ids);
  };
  let predict = (m, step) =>
    switch (step) {
    | View(ids) => update(m, ids)
    | Redraw => update(m, m.ids)
    | SetText(i, s) => set_text(m, i, s)
    | Focus(i)
    | Click(i) when has(m, i) =>
      let before = Option.equal(Int.equal, m.focus, Some(i)) ? [] : blur(m);
      m.focus = Some(i);
      before @ (Poly.equal(step, Click(i)) ? [20 + i] : []);
    | Focus(_)
    | Click(_) => []
    | Blur => blur(m)
    | Type
    | Select
    | Enter =>
      switch (m.focus) {
      | None => []
      | Some(i) =>
        switch (step) {
        | Type =>
          if (Option.is_none(m.before_edit)) {
            m.before_edit = Some(m.live[i]);
          };
          m.live[i] = m.selected ? "x" : m.live[i] ++ "x";
          m.selected = false;
          [];
        | Select =>
          m.selected = true;
          [30 + i];
        | Enter => commit(m, i) @ [40]
        /* The outer match handles every other action. */
        | _ => assert(false)
        }
      }
    };

  let fields = form => {
    let child = (el, i) =>
      Js.Unsafe.get(Js.Unsafe.get(el, "childNodes"), i);
    let rows =
      Js.to_array(Js.Unsafe.get(child(form, 0), "childNodes"))
      |> Array.to_list;
    let side = child(form, 1);
    String.Caseless.equal(
      Js.to_string(Js.Unsafe.get(side, "tagName")),
      "input",
    )
      ? [side, ...rows] : rows;
  };
  let id = el => Int.of_string(Js.to_string(Js.Unsafe.get(el, "id")));
  let active = () => Js.Unsafe.get(FakePage.document(), "activeElement");
  let fire = (el, name) => {
    let _: unit = Js.Unsafe.meth_call(el, name, [||]);
    ();
  };
  let event = (el, name) => {
    let _: unit =
      Js.Unsafe.meth_call(
        el,
        "dispatchEvent",
        [|
          Js.Unsafe.inject(
            Js.Unsafe.obj([|
              ("type", Js.Unsafe.inject(Js.string(name))),
              ("bubbles", Js.Unsafe.inject(Js._true)),
            |]),
          ),
        |],
      );
    ();
  };
  let value = el => Js.to_string(Js.Unsafe.get(el, "value"));
  let act = (form, step) => {
    let inputs = fields(form);
    let current = f =>
      Option.iter(List.find(inputs, ~f=phys_equal(active())), ~f);
    switch (step) {
    | Focus(i)
    | Click(i) =>
      Option.iter(
        List.find(inputs, ~f=el => id(el) == i),
        ~f=el => {
          fire(el, "focus");
          if (Poly.equal(step, Click(i))) {
            event(el, "click");
          };
        },
      )
    | Type =>
      current(el => {
        let start = Js.Unsafe.get(el, "selectionStart");
        if (!Js.to_bool(Js.Unsafe.get(el, "dirty"))) {
          Js.Unsafe.set(el, "beforeEdit", Js.string(value(el)));
        };
        Js.Unsafe.set(
          el,
          "value",
          Js.string(String.prefix(value(el), start) ++ "x"),
        );
        Js.Unsafe.set(el, "dirty", Js._true);
        let n = String.length(value(el));
        Js.Unsafe.set(el, "selectionStart", n);
        Js.Unsafe.set(el, "selectionEnd", n);
        event(el, "input");
      })
    | Select =>
      current(el => {
        Js.Unsafe.set(el, "selectionStart", 0);
        event(el, "selectionchange");
      })
    | Enter =>
      current(el => {
        fire(el, "commit");
        event(form, "submit");
      })
    | Blur => current(el => fire(el, "blur"))
    | View(_)
    | Redraw
    | SetText(_) => assert(false)
    };
  };
  /* Deliver pending selection notifications after the synchronous patch. */
  let drain = form =>
    List.iter(fields(form), ~f=el =>
      if (Js.to_bool(Js.Unsafe.get(el, "queuedSelection"))) {
        Js.Unsafe.set(el, "queuedSelection", Js._false);
        event(el, "selectionchange");
      }
    );
  /* Check the whole order, all live strings and the active selection. */
  let page_agrees = (form, m) => {
    let inputs = fields(form);
    check(Alcotest.list(int), "order", m.ids, List.map(inputs, ~f=id));
    let focused = List.find(inputs, ~f=phys_equal(active()));
    check(option(int), "focus", m.focus, Option.map(focused, ~f=id));
    List.iter(
      inputs,
      ~f=el => {
        let expected = m.live[id(el)];
        let len = String.length(expected);
        check(string, "live text", expected, value(el));
        if (m.selected && phys_equal(active(), el)) {
          check(int, "start", 0, Js.Unsafe.get(el, "selectionStart"));
          check(int, "end", len, Js.Unsafe.get(el, "selectionEnd"));
        };
      },
    );
  };
  /* The program sees exactly the model's messages, in order, after every step. */
  let agrees = steps =>
    with_page(() => {
      let sent = ref([]);
      let dom: HazelDOM.t = {
        inject: msg => {
          sent := [msg, ...sent^];
          Virtual_dom.Vdom.Effect.Ignore;
        },
      };
      let declared = [|Some("a"), None, Some("b"), None, Some("")|];
      let m = {
        ids: [0, 1, 2],
        version: 100,
        focus: None,
        declared,
        live: Array.map(declared, ~f=Option.value(~default="")),
        before_edit: None,
        selected: false,
      };
      let node = ref(view(dom, m.ids, m.version, m.declared));
      let form = ref(Node.to_dom_js_of_ocaml(node^));
      let app = Node.to_dom_js_of_ocaml(Node.div([]));
      let _: unit =
        Js.Unsafe.meth_call(
          app,
          "appendChild",
          [|Js.Unsafe.inject(form^)|],
        );
      List.iter(
        steps,
        ~f=step => {
          sent := [];
          let expected = predict(m, step);
          switch (step) {
          | View(_)
          | Redraw
          | SetText(_) =>
            let current = view(dom, m.ids, m.version, m.declared);
            form :=
              Node.Patch.apply_js_of_ocaml(
                Node.Patch.create(~previous=node^, ~current),
                form^,
              );
            node := current;
          /* Only a view change patches the page. */
          | _ => act(form^, step)
          };
          drain(form^);
          check(
            Alcotest.list(Test_Evaluator_Prelude.dhexp_typ),
            "messages after step",
            List.map(expected, ~f=Exp.int),
            List.rev(sent^),
          );
          page_agrees(form^, m);
        },
      );
      true;
    });
  let show =
    fun
    | Redraw => "redraw"
    | SetText(i, s) => "set " ++ Int.to_string(i) ++ "=" ++ s
    | View(ids) => "view" ++ QCheck.Print.list(Int.to_string, ids)
    | Type => "type"
    | Focus(i) => "focus" ++ Int.to_string(i)
    | Click(i) => "click" ++ Int.to_string(i)
    | Blur => "blur"
    | Enter => "enter"
    | Select => "select";
  let cases = {
    open QCheck.Gen;
    let move = View([0, 2, 1]);
    let* start =
      oneof_list([
        [Focus(2), Type, Redraw, Redraw, move, Enter],
        [Focus(0), Type, SetText(0, "a"), SetText(0, "c"), Blur],
        [Focus(2), Type, Select, move],
        [Focus(0), Type, View([1, 2])],
        [Click(1), Type, View([0, 2, 3])],
      ]);
    let change = {
      let* order = shuffle_list([1, 2, 3, 4]);
      let* n = int_bound(4);
      let* side = bool;
      pure(View((side ? [0] : []) @ List.take(order, n)));
    };
    let step =
      oneof([
        change,
        pure(Redraw),
        map2(
          (i, s) => SetText(i, s),
          oneof_list([0, 2, 4]),
          oneof_list(["a", "b", "c", ""]),
        ),
        map(i => Focus(i), int_bound(4)),
        map(i => Click(i), int_bound(4)),
        oneof_list([Type, Type, Blur, Enter, Select]),
      ]);
    let* rest = list_size(pure(10), step);
    pure(start @ rest);
  };
  let tests =
    QuickAndSlow.law(
      ~quick=8,
      ~count=160,
      "form edits, messages and focus agree after every action",
      QCheck.make(~print=QCheck.Print.list(show), cases),
      agrees,
    );
};

/* Keep references to the actual page objects. The new order, DOM
   identities, out-of-band edits and focus must all agree. */
let keyed_laws = {
  open IdTagged.FreshGrammar;
  module Node = Virtual_dom.Vdom.Node;
  let key = n =>
    switch (n) {
    | 0 => ""
    | 1 => "__proto__"
    | 2 => "constructor"
    | 3 => "hasOwnProperty"
    | n => "k" ++ Int.to_string(n)
    };
  let list = Exp.list_lit(~ty=Typ.unknown(Internal));
  let view = (dom, order, generation) => {
    let on = (event, n) =>
      Exp.ap(Forward, Exp.constructor(event, None), Exp.int(n));
    let row = n =>
      Exp.tuple([
        Exp.string(key(n)),
        Exp.ap(
          Forward,
          Exp.constructor("Input", None),
          list([
            on("OnFocus", n),
            on("OnBlur", n),
            Exp.ap(
              Forward,
              Exp.constructor("OnChange", None),
              Exp.fn(Pat.var("s"), Exp.int(generation + n), None, None),
            ),
          ]),
        ),
      ]);
    HazelDOM.render(
      dom,
      Exp.ap(
        Forward,
        Exp.constructor("Keyed", None),
        Exp.tuple([
          Exp.string("div"),
          list([]),
          list(List.map(order, ~f=row)),
        ]),
      ),
    );
  };
  let child = (el, i) => Js.Unsafe.get(Js.Unsafe.get(el, "childNodes"), i);
  /* Patch a list with a dirty field, changing the surviving handlers. */
  let move = (~size as n, order, focus) => {
    let sent = ref([]);
    let dom: HazelDOM.t = {
      inject: msg => {
        sent := [msg, ...sent^];
        Virtual_dom.Vdom.Effect.Ignore;
      },
    };
    let previous = view(dom, List.range(0, n), 100);
    let app = Node.to_dom_js_of_ocaml(Node.div([]));
    let root = Node.to_dom_js_of_ocaml(previous);
    let _: unit =
      Js.Unsafe.meth_call(app, "appendChild", [|Js.Unsafe.inject(root)|]);
    let old =
      Array.init(
        n,
        ~f=i => {
          let field = child(root, i);
          Js.Unsafe.set(field, "value", Js.string("typed " ++ key(i)));
          field;
        },
      );
    Js.Unsafe.set(FakePage.document(), "activeElement", old[focus]);
    Js.Unsafe.set(old[focus], "dirty", Js._true);
    let patch = Node.Patch.create(~previous, ~current=view(dom, order, 200));
    let next = Node.Patch.apply_js_of_ocaml(patch, root);
    let messages = label =>
      check(
        Alcotest.list(Test_Evaluator_Prelude.dhexp_typ),
        label,
        _,
        List.rev(sent^),
      );
    (next, old, messages);
  };
  /* Each key still owns the same field and its unsent text. */
  let same_fields = (order, next, old) =>
    List.iteri(
      order,
      ~f=(i, k) => {
        let field = child(next, i);
        check(
          bool,
          "same field for " ++ key(k),
          true,
          phys_equal(old[k], field),
        );
        check(
          string,
          "typed text",
          "typed " ++ key(k),
          Js.to_string(Js.Unsafe.get(field, "value")),
        );
      },
    );
  /* Moving a field preserves focus and sends nothing. */
  let silent_move = (field, messages) => {
    messages("none for the move", []);
    check(
      bool,
      "focus",
      true,
      phys_equal(field, Js.Unsafe.get(FakePage.document(), "activeElement")),
    );
  };
  /* The eventual blur commits just once, to the second view. */
  let current_commit = (field, focus, messages) => {
    let _: unit = Js.Unsafe.meth_call(field, "blur", [||]);
    messages(
      "commit once to the current view, then blur",
      [Exp.int(200 + focus), Exp.int(focus)],
    );
  };
  let reordering = ((order, focus)) =>
    with_page(() => {
      let (next, old, messages) =
        move(~size=List.length(order), order, focus);
      silent_move(old[focus], messages);
      same_fields(order, next, old);
      current_commit(old[focus], focus, messages);
      true;
    });
  let cases = {
    open QCheck.Gen;
    let* n = int_range(2, 15);
    pair(shuffle_list(List.range(0, n)), int_bound(n - 1));
  };
  let editable = order => {
    let app = FormHistory.app;
    let row = i => {
      let text = app("Text", Exp.string("abcdef"));
      Exp.tuple([
        Exp.string(key(i)),
        app("Span", Exp.tuple([list([]), list([text])])),
      ]);
    };
    HazelDOM.render(
      ignore_msgs,
      app(
        "Keyed",
        Exp.tuple([
          Exp.string("div"),
          list([]),
          list(List.map(order, ~f=row)),
        ]),
      ),
    );
  };
  let select = (root, a, b, f) => {
    let text = i => child(child(root, i), 0);
    let selection =
      Js.Unsafe.obj([|
        ("anchorNode", text(a)),
        ("anchorOffset", Js.Unsafe.inject(1)),
        ("focusNode", text(b)),
        ("focusOffset", Js.Unsafe.inject(2)),
        (
          "containsNode",
          Js.Unsafe.pure_js_expr(
            {|(function(row, partial) {
        if (!partial || !row.parentNode) return false;
        const rows=row.parentNode.childNodes;
        const a=rows.indexOf(this.anchorNode.parentNode), b=rows.indexOf(this.focusNode.parentNode);
        return Math.min(a,b)<=rows.indexOf(row) && rows.indexOf(row)<=Math.max(a,b);
      })|},
          ),
        ),
      |]);
    let host = Node.to_dom_js_of_ocaml(Node.div([]));
    let _: unit =
      Js.Unsafe.meth_call(host, "appendChild", [|Js.Unsafe.inject(root)|]);
    Js.Unsafe.set(host, "isContentEditable", Js._true);
    Js.Unsafe.set(FakePage.document(), "activeElement", host);
    FakePage.with_props(
      FakePage.document(),
      [
        ("getSelection", Js.Unsafe.inject(Js.wrap_callback(() => selection))),
      ],
      () =>
      f(selection)
    );
  };
  /* In order, the whole selected interval stays attached. Otherwise the anchor stays. */
  let selected_rows = ((order, a, b)) =>
    with_page(() => {
      let n = List.length(order);
      let previous = editable(List.range(0, n));
      let root = Node.to_dom_js_of_ocaml(previous);
      let old = Array.init(n, ~f=child(root, _));
      let interval =
        List.filter(order, ~f=i => min(a, b) <= i && i <= max(a, b));
      let compatible = List.is_sorted(interval, ~compare=Int.compare);
      select(
        root,
        a,
        b,
        selection => {
          let patch = Node.Patch.create(~previous, ~current=editable(order));
          let next = Node.Patch.apply_js_of_ocaml(patch, root);
          List.iteri(order, ~f=(i, k) =>
            check(
              bool,
              "row order",
              true,
              phys_equal(old[k], child(next, i)),
            )
          );
          List.iter(compatible ? interval : [a], ~f=k =>
            check(
              bool,
              "row stayed attached",
              false,
              Js.to_bool(Js.Unsafe.get(old[k], "detached")),
            )
          );
          let endpoint = (name, i, offset) => {
            check(
              bool,
              name,
              true,
              phys_equal(
                child(old[i], 0),
                Js.Unsafe.get(selection, Js.string(name ++ "Node")),
              ),
            );
            check(
              int,
              name,
              offset,
              Js.Unsafe.get(selection, Js.string(name ++ "Offset")),
            );
          };
          endpoint("anchor", a, 1);
          if (compatible) {
            endpoint("focus", b, 2);
          };
          true;
        },
      );
    });
  let selections = {
    open QCheck.Gen;
    let* (order, a) = cases;
    let+ b = int_bound(List.length(order) - 1);
    (order, a, b);
  };
  QuickAndSlow.law(
    ~quick=15,
    ~count=200,
    "a permutation preserving selected row order keeps the whole range, otherwise its anchor",
    QCheck.make(
      ~print=QCheck.Print.(triple(list(int), int, int)),
      selections,
    ),
    selected_rows,
  )
  @ QuickAndSlow.law(
      ~quick=40,
      ~count=300,
      "every permutation keeps identity, text and focus and commits once on blur",
      QCheck.make(~print=QCheck.Print.(pair(list(int), int)), cases),
      reordering,
    )
  @ [
    /* Chromium fires change then blur on removal. Before the listener
       repair only the old OnChange reached Hazel (101 in this view). */
    test_case("removing a dirty row sends neither change nor blur", `Quick, () =>
      with_page(() => {
        let (next, old, messages) = move(~size=2, [0], 1);
        same_fields([0], next, old);
        check(
          bool,
          "row attached",
          false,
          Js.Opt.test(Js.Unsafe.get(old[1], "parentNode")),
        );
        check(
          bool,
          "edit still pending after native change",
          false,
          Js.to_bool(Js.Unsafe.get(old[1], "dirty")),
        );
        messages("no commit or blur for the deleted row", []);
      })
    ),
    test_case("moving c before a and b preserves their selection", `Quick, () =>
      ignore(selected_rows(([2, 0, 1], 0, 1)))
    ),
    test_case("a swap keeps focus on either field", `Quick, () =>
      List.iter([0, 1], ~f=i => ignore(reordering(([1, 0], i))))
    ),
    test_case("a new checkbox cannot commit the previous text", `Quick, () =>
      with_page(() => {
        let sent = ref([]);
        let dom: HazelDOM.t = {
          inject: msg => {
            sent := [msg, ...sent^];
            Virtual_dom.Vdom.Effect.Ignore;
          },
        };
        let start = view(dom, [0, 1], 100);
        let el = Node.to_dom_js_of_ocaml(start);
        let field = child(el, 1);
        Js.Unsafe.set(FakePage.document(), "activeElement", field);
        Js.Unsafe.set(field, "dirty", Js._true);
        let patch = (previous, current, el) =>
          Node.Patch.apply_js_of_ocaml(
            Node.Patch.create(~previous, ~current),
            el,
          );
        let moved = view(dom, [1, 0], 200);
        let next = patch(start, moved, el);
        let checkbox =
          HazelDOM.render(
            dom,
            Test_Evaluator_Prelude.parse_and_evaluate(
              {|Keyed("div",[],[("__proto__",Input([Type("checkbox"), OnCheck(fun b -> 2), OnBlur(1)])),("",Br)])|},
            ),
          );
        let last = patch(moved, checkbox, next);
        check(
          bool,
          "same control",
          true,
          phys_equal(field, child(last, 0)),
        );
        FormHistory.fire(field, "blur");
        check(
          Alcotest.list(Test_Evaluator_Prelude.dhexp_typ),
          "only blur",
          [Exp.int(1)],
          sent^,
        );
      })
    ),
    test_case(
      "html_map changes nested messages in a keyed row",
      `Quick,
      () => {
        let html =
          Test_Evaluator_Prelude.parse_and_evaluate(
            {|html_map(Keyed("div", [], [("a", Button([OnClick(4)], [])), ("b", Br)]), fun x -> x + 1) : Html(Int)|},
          );
        let (root, events) = observe(html);
        check(string, "children", "div(button br)", shape(root));
        check(
          Alcotest.list(int),
          "messages",
          [5],
          List.concat_map(events, ~f=e => e.messages),
        );
      },
    ),
  ];
};

let equal_key_tests =
  List.map(
    [
      ({|Keyed("p", [], [("a", Br), ("b", Br)])|}, []),
      /* The key of one list is free in another. */
      (
        {|Div([], [Keyed("p", [], [("a", Br)]), Keyed("p", [], [("a", Keyed("p", [], [("a", Br)]))])])|},
        [],
      ),
      (
        {|Div([], [Keyed("p", [], [("a", Br), ("a", Br), ("a", Br)]), Keyed("p", [], [("b", Br), ("b", Br)])])|},
        ["a"],
      ),
    ],
    ~f=((src, keys)) =>
    test_case(
      "equal keys in " ++ src,
      `Quick,
      () => {
        let logged = ref([]);
        let html = Test_Evaluator_Prelude.parse_and_evaluate(src);
        let draw = () =>
          ignore(
            HazelDOM.render(
              ~log=line => logged := [line, ...logged^],
              ignore_msgs,
              html,
            ),
          );
        draw();
        check(int, "lines", List.length(keys), List.length(logged^));
        check(
          bool,
          "the key",
          true,
          List.for_all(keys, ~f=key =>
            List.exists(
              logged^,
              ~f=String.is_substring(~substring="\"" ++ key ++ "\""),
            )
          ),
        );
        draw();
        check(
          int,
          "again for the next drawing",
          2 * List.length(keys),
          List.length(logged^),
        );
      },
    )
  );

let other_event_tests = [
  test_case(
    "a key has the same characters in JSON and the keyboard payload",
    `Quick,
    () => {
      let html =
        view_with(
          {|OnKeyDown(fun e -> e.key), On("keydown",fun e ->
      let find = fun xs -> case xs
        | [] => "?"
        | (k, String(v)) :: t => if k == "key" then v else find(t)
        | _ :: t => find(t)
      end in case e.fields | Assoc(xs) => find(xs) | _ => "fail" end)|},
        );
      List.iter(
        ["\\", "\n", "\\n"],
        ~f=key => {
          let (sent, _, _) = dispatch(html, "keydown", sample(~key, ()));
          let value = IdTagged.FreshGrammar.Exp.string(key);
          check(
            list(Test_Evaluator_Prelude.dhexp_typ),
            key,
            [value, value],
            sent,
          );
        },
      );
    },
  ),
  test_case(
    "a mapped handler before an unknown tail stays live",
    `Quick,
    () => {
      let html =
        Test_Evaluator_Prelude.parse_and_evaluate(
          "html_map(Div(OnClick(7) :: ?, ?), fun n -> n + 1)",
        );
      let (sent, _, _) = dispatch(html, "click", []);
      check(
        list(Test_Evaluator_Prelude.dhexp_typ),
        "action",
        [int_exp(8)],
        sent,
      );
    },
  ),
  test_case("a detached control no longer sends clicks", `Quick, () =>
    with_page(() => {
      module Node = Virtual_dom.Vdom.Node;
      let sent = ref([]);
      let dom: HazelDOM.t = {
        inject: msg => {
          sent := [msg, ...sent^];
          Virtual_dom.Vdom.Effect.Ignore;
        },
      };
      let previous =
        HazelDOM.render(
          dom,
          Test_Evaluator_Prelude.parse_and_evaluate("Input([OnClick(1)])"),
        );
      let el = Node.to_dom_js_of_ocaml(previous);
      let click = () => {
        let _: unit =
          Js.Unsafe.meth_call(
            el,
            "dispatchEvent",
            [|Js.Unsafe.pure_js_expr("({type:'click'})")|],
          );
        ();
      };
      click();
      ignore(
        Node.Patch.apply_js_of_ocaml(
          Node.Patch.create(~previous, ~current=Node.div([])),
          el,
        ),
      );
      click();
      check(
        list(Test_Evaluator_Prelude.dhexp_typ),
        "only the mounted click",
        [int_exp(1)],
        sent^,
      );
    })
  ),
  test_case(
    "a control in an editable host sends its value once, in attribute order",
    `Quick,
    () => {
      let html =
        view_with(
          {|OnInput(fun s -> s), On("input", fun e -> "general " ++ e.value)|},
        );
      let target =
        Js.Unsafe.obj([|
          ("tagName", Js.Unsafe.inject(Js.string("INPUT"))),
          ("value", Js.Unsafe.inject(Js.string("ok"))),
          ("isContentEditable", Js.Unsafe.inject(Js._true)),
        |]);
      let (sent, _, _) =
        dispatch(html, "input", [("target", Js.Unsafe.inject(target))]);
      check(
        list(Test_Evaluator_Prelude.dhexp_typ),
        "messages",
        IdTagged.FreshGrammar.Exp.[string("ok"), string("general ok")],
        sent,
      );
    },
  ),
  test_case(
    "A missing client coordinate stays zero",
    `Quick,
    () => {
      let html = view_with({|On("ping", fun e -> e.position)|});
      let target =
        Js.Unsafe.pure_js_expr(
          {|({getBoundingClientRect(){return {left:10,top:20}}})|},
        );
      let axis = (name, expected) => {
        let (sent, _, _) =
          dispatch(
            html,
            "ping",
            [("currentTarget", target), (name, Js.Unsafe.inject(35.))],
          );
        check(
          list(Test_Evaluator_Prelude.dhexp_typ),
          name,
          [Test_Evaluator_Prelude.parse_and_evaluate(expected)],
          sent,
        );
      };
      axis("clientX", "(25, 0)");
      axis("clientY", "(0, 15)");
    },
  ),
  test_case(
    "a custom event can have unrelated and inaccessible fields",
    `Quick,
    () => {
      let unavailable =
        Js.Unsafe.pure_js_expr(
          {|({ get value() { throw new Error(); }, getBoundingClientRect() { throw new Error(); }, getData() { throw new Error(); } })|},
        );
      let html =
        view_with(
          {|On("ping", fun e -> (e.position, e.value, e.touch.touches, e.paste, e.wheel.deltaY))|},
        );
      let (sent, _, _) =
        dispatch(
          html,
          "ping",
          [
            ("target", unavailable),
            ("currentTarget", unavailable),
            ("clientX", Js.Unsafe.inject(2.)),
            ("clipboardData", unavailable),
            ("touches", Js.Unsafe.pure_js_expr("({length: 50})")),
            ("deltaY", Js.Unsafe.inject(Float.nan)),
          ],
        );
      check(
        list(Test_Evaluator_Prelude.dhexp_typ),
        "defaults",
        [
          Test_Evaluator_Prelude.parse_and_evaluate(
            {|((0, 0), "", [], "", 0.)|},
          ),
        ],
        sent,
      );
    },
  ),
  test_case(
    "a patched listener sends only its current messages and detaches",
    `Quick,
    () =>
    with_page(() => {
      module Node = Virtual_dom.Vdom.Node;
      let sent = ref([]);
      let dom: HazelDOM.t = {
        inject: msg => {
          sent := [msg, ...sent^];
          Virtual_dom.Vdom.Effect.Ignore;
        },
      };
      let view = attrs => HazelDOM.render(dom, view_with(attrs));
      let a = view({|On("ping", fun e -> 1)|});
      let b = view({|On("ping", fun e -> 2), On("ping", fun e -> 3)|});
      let c = view("");
      let fire = el => {
        let _: unit =
          Js.Unsafe.meth_call(
            el,
            "dispatchEvent",
            [|Js.Unsafe.pure_js_expr("({type:'ping'})")|],
          );
        ();
      };
      let patch = (previous, current, el) =>
        Node.Patch.apply_js_of_ocaml(
          Node.Patch.create(~previous, ~current),
          el,
        );
      let el = Node.to_dom_js_of_ocaml(a);
      fire(el);
      let el = patch(a, b, el);
      fire(el);
      fire(patch(b, c, el));
      check(
        list(Test_Evaluator_Prelude.dhexp_typ),
        "messages",
        List.map([1, 2, 3], ~f=n => IdTagged.FreshGrammar.Exp.int(n)),
        List.rev(sent^),
      );
    })
  ),
];

let tests = (
  "HazelDOM",
  [element_test]
  @ allowed_tests
  @ typing_tests
  @ eval_tests
  @ [animation_test]
  @ render_tests
  @ namespace_tests
  @ drawn_namespace_tests
  @ select_tests
  @ math_tests
  @ dispatch_tests
  @ makes_msg_tests
  @ boundary_tests
  @ event_tests
  @ offset_tests
  @ redraw_tests
  @ prevent_tests
  @ livelit_tests
  @ strip_tests
  @ keep_keys_tests
  @ named_laws
  @ payload_tests
  @ type_laws
  @ attribute_laws
  @ dragover_tests
  @ drop_tests
  @ [drop_in_field_test(~link=false), drop_in_field_test(~link=true)]
  @ map_examples
  @ mapping_laws
  @ FormHistory.tests
  @ keyed_laws
  @ equal_key_tests
  @ other_event_tests,
);
