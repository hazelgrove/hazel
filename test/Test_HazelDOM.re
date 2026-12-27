open Alcotest;
open Haz3lcore;
open Language;

module H = Virtual_dom_test_helpers.Node_helpers;

/* What a livelit draws, as a value: small programs, what they mean, and
   what HazelDOM draws for them. */

/* The constructor names of HTML.t (a rec of a sum) or HTML.attr (a sum). */
let variant_names = (ty: Typ.t): list(string) => {
  let of_sum = sm =>
    List.filter_map(
      sm,
      ~f=
        fun
        | ConstructorMap.Variant(c, _, _) => Some(c)
        | BadEntry(_) => None,
    );
  switch (Typ.term_of(ty)) {
  | Sum(sm) => of_sum(sm)
  | Rec(_, body) =>
    switch (Typ.term_of(body)) {
    | Sum(sm) => of_sum(sm)
    /* Not a rec of a sum, so not HTML.t: the test then fails. */
    | _ => []
    }
  /* Neither a sum nor a rec, so neither type read here: the test then
     fails. */
  | _ => []
  };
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
  ({|Text("hi") : HTML|}, true),
  (
    {|Div([Class("box"), Style([("color", "red")])], [H1([], [Text("Title")]), Br, Hr([])]) : HTML|},
    true,
  ),
  (
    {|Input([Type("range"), Value("5"), OnInput(fun s -> int_of_string(s))]) : HTML|},
    true,
  ),
  (
    {|Node("svg", [Create("width", "10")], [Node("circle", [], [])]) : HTML|},
    true,
  ),
  (
    {|Button([OnClick(1), OnKeyDown(fun e -> e.key)], [Text("go")]) : HTML|},
    true,
  ),
  ({|OnMouseDownAt(fun (x, y) -> x + y) : Attr|}, true),
  ({|Text(1) : HTML|}, false),
  ({|Div([], [Class("x")]) : HTML|}, false),
  ({|Input([Text("x")]) : HTML|}, false),
  ({|Img : HTML|}, false),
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
    "input[autofocus=,checked=,disabled=,readonly=readonly,required=required,selected=selected]",
  ),
  (
    {|Input([Disabled(false), Checked(false), Selected(false), ReadOnly(false), Required(false), AutoFocus(false)])|},
    "input",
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
  /* A constructor that is not an element, and a function: marked holes. */
  (
    "Some(1)",
    "span[class=hazel-dom-error,title=Expected a value of type HTML]('?')",
  ),
  (
    "fun x -> x",
    "span[class=hazel-dom-error,title=Expected a value of type HTML]('?')",
  ),
  /* Not an HTML value: drawn as a marked hole. */
  (
    "1",
    "span[class=hazel-dom-error,title=Expected a value of type HTML]('?')",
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
  };

/* Paths of tags, and the namespace the last is made in. Made in the wrong
   one, an element draws nothing. */
let namespace_table: list((list(string), string)) = [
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

/* The fields of a fired event that the payloads read. The element's box
   starts at (10, 20), so the pointer at (30, 40) is at (20, 20) on it. */
let event_fields = [
  ("clientX", Js.Unsafe.inject(30.)),
  ("clientY", Js.Unsafe.inject(40.)),
  ("button", Js.Unsafe.inject(2.)),
  ("ctrlKey", Js.Unsafe.inject(Js._true)),
  ("shiftKey", Js.Unsafe.inject(Js._false)),
  ("altKey", Js.Unsafe.inject(Js._false)),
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
  ({|OnMouseDown(fun e -> e.x)|}, "onmousedown", "30."),
  ({|OnMouseUp(fun e -> e.y)|}, "onmouseup", "40."),
  (
    {|OnMouseMove(fun e -> (e.button, e.ctrl, e.shift))|},
    "onmousemove",
    "(2, true, false)",
  ),
  ({|OnClickAt(fun (x, y) -> x * 100 + y)|}, "onclick", "2020"),
  ({|OnMouseDownAt(fun (x, y) -> x * 100 + y)|}, "onmousedown", "2020"),
  ({|OnMouseMoveAt(fun (x, y) -> x * 100 + y)|}, "onmousemove", "2020"),
  ({|OnMouseUpAt(fun (x, y) -> x * 100 + y)|}, "onmouseup", "2020"),
  ({|OnKeyDown(fun e -> e.key)|}, "onkeydown", {|"a"|}),
  ({|OnKeyUp(fun e -> (e.code, e.ctrl))|}, "onkeyup", {|("KeyA", true)|}),
];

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

/* DHExp.strip_value_wrappers: each wrapper is looked through, and every
   other form of term is left as it is. */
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
  let x = Pat.var("x");
  let others = [
    Exp.invalid("x"),
    Exp.empty_hole(),
    Exp.multi_hole([]),
    Exp.dynamic_error_hole(one, DivideByZero),
    Exp.deferral(InAp),
    Exp.undefined(),
    one,
    Exp.list_lit([one]),
    Exp.constructor("C", None),
    Exp.fn(x, one, None, None),
    Exp.typ_fun(TPat.var("a"), one, None),
    Exp.tuple([one, one]),
    Exp.label_lit("l"),
    Exp.tuple_entries([Exp.labeled("l", one)]),
    Exp.dot(one, Label.label("l")),
    Exp.livelit_name("slider"),
    Exp.var("x"),
    Exp.let_(x, one, one),
    Exp.theorem(x, one, one),
    Exp.proof_object(one),
    Exp.forall(x, one),
    Exp.fix_f(x, one, None),
    Exp.ty_alias(TPat.var("t"), Typ.int(), one),
    Exp.use(Typ.int(), one),
    Exp.ap(Forward, one, one),
    Exp.typ_ap(one, Typ.int()),
    Exp.deferred_ap(one, [one]),
    Exp.if_(one, one, one),
    Exp.seq(one, one),
    Exp.test(one),
    Exp.hinted_test(one, one),
    Exp.cons(one, Exp.list_lit([])),
    Exp.list_concat(Exp.list_lit([]), Exp.list_lit([])),
    Exp.un_op(Int(Minus), one),
    Exp.bin_op(Int(Plus), one, one),
    Exp.builtin_fun("int_of_string"),
    Exp.match(one, [(x, one)]),
    Exp.tuple_extension(one, one),
    Exp.module_([]),
    Exp.module_exp(MPat.var("M"), one, one),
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
  )
  @ [
    test_case("leaves every other form of term alone", `Quick, () =>
      List.iter(others, ~f=d =>
        check(
          bool,
          Language.Exp.show_cls(Language.Exp.cls_of_term(d.term)),
          true,
          phys_equal(DHExp.strip_value_wrappers(d), d),
        )
      )
    ),
  ];
};

/* The box's own keydown handler, fired with a fake event (no DOM): its
   target answers the selector in_text_field asks as the browser would, a
   slider (a range input) is not read-write and a text input is. So these
   check in_text_field's read of the target and the handler's use of it:
   a key that stays is stopped, one that reaches the editor bubbles. */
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
                && String.is_substring(
                     Js.to_string(selector),
                     ~substring="input:read-write",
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
  @ dispatch_tests
  @ makes_msg_tests
  @ event_tests
  @ livelit_tests
  @ strip_tests
  @ keep_keys_tests,
);

/* A value of type ty, drawn by following the type, so that a constructor
   added to HTML or Attr is drawn here too. fuel bounds how deep lists nest,
   and only a list leads from HTML back to HTML; shortest is the least length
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
  | Var(name) =>
    switch (TyVar.written(name)) {
    | "HTML" => gen_value(~fuel, ~shortest, BuiltinsADT.HTML.t)
    | "Attr" => gen_value(~fuel, ~shortest, BuiltinsADT.HTML.attr)
    /* Names are an open set; HTML and Attr name no other type outside a
       handler's payload. */
    | name => failwith("gen_value: no values of the type " ++ name)
    }
  | Atom(String) => map(s => Exp.string(s), oneof_list(["a", "b1", "svg"]))
  | Atom(Int) => map(n => Exp.int(n), int_bound(9))
  | Atom(Bool) => pure(Exp.bool(true))
  | List(ty) =>
    map(
      ds => Exp.list_lit(ds),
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
  /* A handler, and a msg: drawing looks into neither. */
  | Arrow(_) => pure(Exp.fn(Pat.var("x"), Exp.var("x"), None, None))
  | Unknown(_) => pure(Exp.int(1))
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
  /* HTML and Attr use no other form of type. One that they come to use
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

/* Whether an attribute put anything on a span: one that is not read is left
   off. */
let leaves_a_trace = (attr: DHExp.t): bool => {
  open IdTagged.FreshGrammar.Exp;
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
};

/* The types and the renderer agree on what each constructor takes, where
   allowed_tests compares only the names. */
let type_laws =
  QuickAndSlow.law(
    ~quick=100,
    ~count=300,
    "every value of type HTML is drawn without a marked hole",
    arb_value(~shortest=0, BuiltinsADT.HTML.t),
    html =>
    List.is_empty(H.select(drawn(html), ~selector=".hazel-dom-error"))
  )
  @ QuickAndSlow.law(
      ~quick=100,
      ~count=300,
      "every value of type Attr is read",
      /* No list is empty: Classes([]) rightly draws nothing. */
      arb_value(~shortest=1, BuiltinsADT.HTML.attr),
      leaves_a_trace,
    );

let tests = (fst(tests), snd(tests) @ type_laws);
