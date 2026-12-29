open Alcotest;
open Haz3lcore;
open Language;

module H = Virtual_dom_test_helpers.Node_helpers;

/* What a livelit draws, as a value: small programs, what they mean, and
   what HazelDOM draws for them. */

/* Both constructor tables are the sum bodies before binding m. */
let variant_names = (ty: Typ.t): list(string) =>
  switch (Typ.term_of(ty)) {
  | Sum(sm) =>
    List.filter_map(
      sm,
      ~f=
        fun
        | ConstructorMap.Variant(c, _, _) => Some(c)
        | BadEntry(_) => None,
    )
  /* A different type shape would make the comparison meaningless. */
  | _ => fail("expected a sum of constructors")
  };

let sorted = l => List.sort(l, ~compare=String.compare);

/* The type and the renderer agree on the allowed elements: nothing the
   type allows goes undrawn, and nothing is drawn that the type rules
   out. */
let allowed_tests = [
  test_case("every HTML constructor is drawn, and only those", `Quick, () =>
    check(
      list(string),
      "elements",
      sorted(variant_names(BuiltinsADT.HTML.t)),
      sorted(HazelDOM.element_names),
    )
  ),
  test_case("every Attr constructor is drawn, and only those", `Quick, () =>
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
      attributes,
      string_properties,
      bool_properties,
      children,
      _,
    }) =>
    tag_name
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
    {|Details([BoolAttr("open", true)], [Summary([], [Strong([], [Text("now")])]), Time([Create("datetime", "12:00")], [Em([], [Text("noon")])])])|},
    "details[open=open](summary(strong('now')) time[datetime=12:00](em('noon')))",
  ),
  (
    {|Div([TabIndex(0)], [Label([For("p")], []), Progress([Id("p"), Max("10"), Value("3")], [])])|},
    "div[tabindex=0](label[for=p] progress[id=p,max=10]{value=3})",
  ),
  (
    {|Video([BoolAttr("controls", true), Create("poster", "frame.png")], [Source([Src("movie")]), Track([Create("label", "CC")])])|},
    "video[controls=controls,poster=frame.png](source[src=movie] track[label=CC])",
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
    {|Node("select", [Value("b")], [Option([], "a"), Option([], "b")])|},
    "select(option{selected=false}('a') option{selected=true}('b'))",
  ),
  (
    {|type Foo = + Text(String) in let x : Foo = Text("else") in let y : ? = x in Div([], [y, Text("ok")]) : Html(Int)|},
    "div(span[class=hazel-dom-error,title=Expected a value of type Html(?)]('?') 'ok')",
  ),
  /* A Select's Value picks its option by the option's own property, and is
     not set on the select, where it would come before the options are drawn.
     An option without a Value has its text as its value. */
  (
    {|Select([Value("b")], [Option([Value("a")], "A"), Option([Value("b")], "B"), Option([], "b")])|},
    "select(option{selected=false,value=a}('A') option{selected=true,value=b}('B') option{selected=false}('b'))",
  ),
  (
    {|Select([Value("b")], [Option([], "a"), Option([Create("value", "b")], "B")])|},
    "select(option{selected=false}('a') option[value=b]{selected=true}('B'))",
  ),
  (
    {|Select([Value("a b")], [Option([], "a"), Option([], "  a   b  ")])|},
    "select(option{selected=false}('a') option{selected=true}('  a   b  '))",
  ),
  (
    {|Select([Value("b")], [Option([], "a"), Node("option", [], [Text(" b ")])])|},
    "select(option{selected=false}('a') option{selected=true}(' b '))",
  ),
  (
    {|Select([Value("a b")], [Option([], "a"), Node("option", [], [Text("a "), Span([], [Text(" b")])])])|},
    "select(option{selected=false}('a') option{selected=true}('a ' span(' b')))",
  ),
  (
    {|Select([Value("value")], [Option([], "a"), Option([BoolAttr("value", true)], "B")])|},
    "select(option{selected=false}('a') option[value=value]{selected=true}('B'))",
  ),
  (
    {|Select([Value("B")], [Option([], "a"), Option([BoolAttr("value", false)], "B")])|},
    "select(option{selected=false}('a') option{selected=true}('B'))",
  ),
  /* A script is drawn but contributes no text to the option value. */
  (
    {|Select([Value("ab")], [Option([], "a"), Node("option", [], [Text("a"), Node("script", [], [Text("0")]), Text("b")])])|},
    "select(option{selected=false}('a') option{selected=true}('a' script('0') 'b'))",
  ),
  /* In an optgroup too. */
  (
    {|Select([Value("b")], [Option([], "a"), Node("optgroup", [Create("label", "g")], [Option([], "b")])])|},
    "select(option{selected=false}('a') optgroup[label=g](option{selected=true}('b')))",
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
      ~init=(HazelDOM.Html, HazelDOM.Html),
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

/* The namespace each element of a drawing is made in, as virtual-dom's
   own nodes keep it (render's, not namespace_of's): tag:SVG or tag:HTML,
   with children in parentheses. */
let rec namespaces = (node: Js_of_ocaml.Js.Unsafe.any): string => {
  open Js_of_ocaml;
  let get = (o, field): Js.Unsafe.any => Js.Unsafe.get(o, Js.string(field));
  let is_string = v =>
    String.equal(Js.to_string(Js.typeof(Obj.magic(v))), "string");
  let tag = get(node, "tagName");
  if (is_string(tag)) {
    let kids =
      List.map(
        Array.to_list(Js.to_array(Obj.magic(get(node, "children")))),
        ~f=namespaces,
      );
    String.lowercase(Js.to_string(Obj.magic(tag)))
    ++ (is_string(get(node, "namespace")) ? ":SVG" : ":HTML")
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
      check(
        string,
        "namespaces",
        expected,
        namespaces(
          Js_of_ocaml.Js.Unsafe.inject(
            Virtual_dom.Vdom.Node.to_raw(
              HazelDOM.render(
                ignore_msgs,
                Test_Evaluator_Prelude.parse_and_evaluate(src),
              ),
            ),
          ),
        ),
      )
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
   elements and patch a tree. The diff and patch themselves are real. */
let with_page = f => {
  let make =
    Js.Unsafe.pure_js_expr(
      {|
      (function(namespaceURI, tagName) {
        return {
          namespaceURI, tagName, childNodes: [],
          appendChild(n) { this.childNodes.push(n); n.parentNode = this; },
          removeChild(n) { this.childNodes.splice(this.childNodes.indexOf(n), 1); n.parentNode = null; },
          replaceChild(n, old) { this.childNodes[this.childNodes.indexOf(old)] = n; n.parentNode = this; },
          setAttribute(k,v) { this[k] = v; },
          removeAttribute(k) { delete this[k]; }
        };
      })
    |},
    );
  FakePage.with_props(
    FakePage.document(),
    [
      ("createElementNS", Js.Unsafe.inject(make)),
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

let boundary_tests = {
  let evaluate = Test_Evaluator_Prelude.parse_and_evaluate;
  let messages = (src, event_name, fields) =>
    fst(
      fire(evaluate(src), (node, extra) =>
        H.trigger(node, ~event_name, ~extra_fields=extra @ fields)
      ),
    );
  let check_msgs = check(list(Test_Evaluator_Prelude.dhexp_typ));
  [
    test_case(
      "neither a cast action nor a cast inside one can be sent", `Quick, () =>
      List.iter(
        [
          {|let a = OnClick("bad") in Button([a], []) : Html(Int)|},
          {|let a = OnClick(("bad", 1)) in Button([a], []) : Html((Int, Int))|},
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
          {|let a = OnKeyDown(fun e -> e.key) in Button([a], []) : Html(Int)|},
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
            H.trigger(node, ~event_name, ~extra_fields=extra @ event_fields)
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
                ~type_id=HazelDOM.editable_id,
                ~name="editable-input",
                ~f=((_, handle), evt) => handle(evt),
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
          fire(html, (node, extra) =>
            H.User_actions.input_text(
              node,
              ~text="x",
              ~extra_event_fields=extra,
            )
          );
        let (changed, _) =
          fire(html, (node, extra) =>
            H.User_actions.change(node, ~value="y", ~extra_event_fields=extra)
          );
        check(
          list(Test_Evaluator_Prelude.dhexp_typ),
          /* Typing fires both input and change. */
          "typed",
          [
            Test_Evaluator_Prelude.parse_and_evaluate({|"x!"|}),
            Test_Evaluator_Prelude.parse_and_evaluate({|"x?"|}),
          ],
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
          fire(html, (node, extra) =>
            H.User_actions.input_text(
              node,
              ~text="x",
              ~extra_event_fields=extra,
            )
          );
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
          H.trigger(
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
let redrawn = (html: string, prop: string, ~now: bool): bool => {
  let get = (o, field) => Js.Unsafe.get(o, Js.string(field));
  let drawn =
    Virtual_dom.Vdom.Node.to_raw(
      HazelDOM.render(
        ignore_msgs,
        Test_Evaluator_Prelude.parse_and_evaluate(html),
      ),
    );
  let element = Js.Unsafe.obj([|(prop, Js.Unsafe.inject(Js.bool(now)))|]);
  let hook = get(get(drawn, "properties"), prop);
  let _: Js.Unsafe.any =
    Js.Unsafe.meth_call(
      hook,
      "hook",
      [|Js.Unsafe.inject(element), Js.Unsafe.inject(Js.string(prop))|],
    );
  Js.to_bool(get(element, prop));
};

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
  H.trigger(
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
            H.trigger(node, ~event_name="onclick", ~extra_fields=extra)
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
          H.User_actions.input_text(
            node,
            ~text="7",
            ~extra_event_fields=extra,
          )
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
          H.User_actions.click_on(node, ~extra_event_fields=extra)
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
        (
          "matches",
          Js.Unsafe.inject(
            Js.wrap_callback(selector =>
              Js.bool(
                text_field
                && String.equal(
                     Js.to_string(selector),
                     "textarea:read-write, input:read-write, [contenteditable]:read-write",
                   ),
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

let tests = (
  "HazelDOM",
  allowed_tests
  @ typing_tests
  @ eval_tests
  @ render_tests
  @ namespace_tests
  @ drawn_namespace_tests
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
  @ keep_keys_tests,
);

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
  switch (Typ.term_of(ty)) {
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
      ds => Exp.tuple(ds),
      flatten_list(
        List.map(entries, ~f=entry =>
          gen_value(~fuel, ~shortest, TupleEntry.value(entry))
        ),
      ),
    )
  /* Every event produces the same action type, regardless of its payload. */
  | Arrow(_) => pure(Exp.fn(Pat.var("x"), Exp.int(1), None, None))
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
  | _ => failwith("gen_value: no values of the type " ++ Typ.show(ty))
  };
};

let arb_value = (~shortest: int, ty: Typ.t): QCheck.arbitrary(DHExp.t) =>
  QCheck.make(
    ~print=QCheck_Util.show_core_exp,
    gen_value(~fuel=3, ~shortest, ty),
  );

let drawn = (html: DHExp.t): H.t =>
  HazelDOM.render(ignore_msgs, html) |> H.unsafe_convert_exn;

/* Each generated action is 1 and every generated callback returns 1.
   Exercise the installed handler, including its conversion of the payload. */
let trigger_generated = (node, event_name, extra) =>
  switch (event_name) {
  | "oninput"
  | "onchange" =>
    /* A listener on a container receives a bubbled form event. Use the
       form control as target even when the listener belongs to a div. */
    let target =
      Js.Unsafe.obj([|
        ("tagName", Js.Unsafe.inject(Js.string("INPUT"))),
        ("value", Js.Unsafe.inject(Js.string("x"))),
      |]);
    H.trigger(
      node,
      ~event_name,
      ~extra_fields=[("target", Js.Unsafe.inject(target)), ...extra],
    );
  | _ => H.trigger(node, ~event_name, ~extra_fields=extra @ event_fields)
  };

let check_generated_handler = (element, event_name) => {
  let (sent, _) =
    fire(element, (node, extra) =>
      trigger_generated(node, event_name, extra)
    );
  check(
    list(Test_Evaluator_Prelude.dhexp_typ),
    event_name,
    [int_exp(1)],
    sent,
  );
};

/* Exercise the installed callbacks throughout the actual generated tree.
   Several handlers on the same event can send several messages. */
let check_tree = html => {
  let sent = ref([]);
  let root =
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
  let extra = [
    ("stopPropagation", Js.Unsafe.inject(Js.wrap_callback(() => ()))),
  ];
  let rec visit = (node: H.t) =>
    switch (node) {
    | Text(_)
    | Widget => ()
    | Element({ tag_name, children, handlers, _ }) =>
      List.iter(
        handlers,
        ~f=((event_name, _)) => {
          sent := [];
          trigger_generated(node, event_name, extra);
          /* Every form has an extra submit listener that only prevents
             navigation. The attribute law checks OnSubmit by itself. */
          if (!(
                String.Caseless.equal(tag_name, "form")
                && String.equal(event_name, "onsubmit")
              )) {
            check(bool, event_name, false, List.is_empty(sent^));
          };
          List.iter(sent^, ~f=msg =>
            check(
              Test_Evaluator_Prelude.dhexp_typ,
              event_name,
              int_exp(1),
              msg,
            )
          );
        },
      );
      List.iter(children, ~f=visit);
    };
  visit(root);
  List.is_empty(H.select(root, ~selector=".hazel-dom-error"));
};

/* Whether an attribute put anything on a span: one that is not read is left
   off. */
let leaves_a_trace = (attr: DHExp.t): bool => {
  open IdTagged.FreshGrammar.Exp;
  /* Read by HazelDOM, not typed, so of unknown type. */
  let list_lit = list_lit(~ty=IdTagged.FreshGrammar.Typ.unknown(Internal));
  let span =
    ap(
      Forward,
      constructor("Span", None),
      tuple([list_lit([attr]), list_lit([])]),
    );
  switch (drawn(span)) {
  | Element({
      attributes,
      string_properties,
      bool_properties,
      styles,
      handlers,
      hooks,
      _,
    }) =>
    List.iter(
      handlers,
      ~f=((event_name, _)) => {
        /* virtual_dom reads target.value only from a form control. */
        let element =
          switch (event_name) {
          | "oninput"
          | "onchange" =>
            ap(Forward, constructor("Input", None), list_lit([attr]))
          | _ => span
          };
        check_generated_handler(element, event_name);
      },
    );
    !(
      List.is_empty(attributes)
      && List.is_empty(string_properties)
      && List.is_empty(bool_properties)
      && List.is_empty(styles)
      && List.is_empty(handlers)
      && List.is_empty(hooks)
    );
  | Text(_)
  | Widget => false
  };
};

/* The types and the renderer agree on what each constructor takes, where
   allowed_tests compares only the names. */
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
    ~quick=100,
    ~count=300,
    "every value of type Html(m) is drawn without a marked hole",
    arb_value(~shortest=0, BuiltinsADT.HTML.t),
    html =>
    well_typed("Html", html) && check_tree(html)
  )
  @ QuickAndSlow.law(
      ~quick=100,
      ~count=300,
      "every value of type Attr(m) is read",
      /* No list is empty: Classes([]) rightly draws nothing. */
      arb_value(~shortest=1, BuiltinsADT.HTML.attr),
      attr =>
      well_typed("Attr", attr) && leaves_a_trace(attr)
    );

let tests = (fst(tests), snd(tests) @ type_laws);
