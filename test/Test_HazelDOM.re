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

/* A drawn node, briefly: tag[attributes](children), text in quotes. */
let rec shape = (node: H.t): string =>
  switch (node) {
  | Text(s) => "'" ++ s ++ "'"
  | Element({ tag_name, attributes, children, _ }) =>
    tag_name
    ++ (
      switch (attributes) {
      | [] => ""
      | attrs =>
        "["
        ++ String.concat(
             ~sep=",",
             List.map(attrs, ~f=((k, v)) => k ++ "=" ++ v),
           )
        ++ "]"
      }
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
  ({|Input([Min("0"), Max("9")])|}, "input[min=0,max=9]"),
  (
    {|Span([Data("k", "v"), Style([("color", "red"), ("top", "0")])], [])|},
    "span[data-k=v,style=color: red;top: 0]",
  ),
  /* Not an HTML value: drawn as a marked hole. */
  (
    "1",
    "span[title=Expected a value of type HTML,class=hazel-dom-error]('?')",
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

/* Handlers, payloads, and the msgs they make. */
let dispatch_table: list((string, DHExp.t, string)) =
  IdTagged.FreshGrammar.Exp.[
    ({|fun s -> int_of_string(s) + 1|}, string("41"), "42"),
    ({|fun s -> s ++ "!"|}, string("hi"), {|"hi!"|}),
    ({|fun (x, y) -> x * y|}, tuple([int(6), int(7)]), "42"),
  ];

let dispatch_tests =
  List.map(dispatch_table, ~f=((handler, payload, expected)) =>
    test_case(handler, `Quick, () =>
      check(
        result(Test_Evaluator_Prelude.dhexp_typ, string),
        "msg",
        Ok(Test_Evaluator_Prelude.parse_and_evaluate(expected)),
        HazelDOM.msg_of(
          Test_Evaluator_Prelude.parse_and_evaluate(handler),
          payload,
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

/* A built-in livelit's OCaml view and update. */
let builtin_view = (name: string) =>
  switch (builtin(name).impl) {
  | LivelitCtx.Builtin({ view, _ }) => view
  | Defined(_) => fail(name ++ " is not built in")
  };
let builtin_update = (name: string) =>
  switch (builtin(name).impl) {
  | LivelitCtx.Builtin({ update, _ }) => update
  | Defined(_) => fail(name ++ " is not built in")
  };

let html_view = (name: string, model: DHExp.t): DHExp.t =>
  switch (builtin_view(name, model, _ => Virtual_dom.Vdom.Effect.Ignore)) {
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

/* The built-in livelits that draw with HazelDOM. */
let livelit_tests = [
  test_case(
    "slider draws a range input",
    `Quick,
    () => {
      let node =
        HazelDOM.render(ignore_msgs, html_view("slider", int_exp(42)))
        |> H.unsafe_convert_exn;
      check(string, "drawn", "input[type=range,min=0,max=100]", shape(node));
      /* The value is a property, as dev's slider set it. */
      let value =
        switch (node) {
        | Element({ string_properties, _ }) =>
          List.Assoc.find(string_properties, ~equal=String.equal, "value")
        | Text(_)
        | Widget => None
        };
      check(option(string), "value", Some("42"), value);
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
          builtin_update("slider", action, int_exp(42)),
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

let tests = (
  "HazelDOM",
  allowed_tests
  @ typing_tests
  @ eval_tests
  @ render_tests
  @ dispatch_tests
  @ livelit_tests,
);
