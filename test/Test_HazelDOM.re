open Alcotest;
open Haz3lcore;
open Language;

module H = Virtual_dom_test_helpers.Node_helpers;

/* What a livelit draws, as a value: small programs, what they mean, and
   what HazelDOM draws for them. */

let variant_names = (ty: Typ.t): list(string) => {
  let of_sum = sm =>
    List.filter_map(
      sm,
      ~f=
        fun
        | ConstructorMap.Variant(c, _, _) => Some(c)
        | _ => None,
    );
  switch (Typ.term_of(ty)) {
  | Sum(sm) => of_sum(sm)
  | Rec(_, body) =>
    switch (Typ.term_of(body)) {
    | Sum(sm) => of_sum(sm)
    | _ => []
    }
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
  ("1", "span[class=hazel-dom-error]('?')"),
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

let html_view = (name: string, model: DHExp.t): DHExp.t =>
  switch (builtin(name).view(model, _ => Virtual_dom.Vdom.Effect.Ignore)) {
  | LivelitCtx.Html(html) => html
  | LivelitCtx.Vdom(_) => fail(name ++ " does not draw an HTML value")
  };

let int_exp = (n: int): DHExp.t => IdTagged.FreshGrammar.Exp.int(n);

/* The built-in livelits that draw with HazelDOM. */
let livelit_tests = [
  test_case("slider draws a range input", `Quick, () => {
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
  }),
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
    "the slider's input sets its model",
    `Quick,
    () => {
      let slider = builtin("slider");
      let handler =
        switch (MvuShape.of_constructor(html_view("slider", int_exp(42)))) {
        | Some(("Input", attrs)) =>
          List.find_map(
            Option.value(MvuShape.of_list(attrs), ~default=[]), ~f=attr =>
            switch (MvuShape.of_constructor(attr)) {
            | Some(("OnInput", h)) => Some(h)
            | _ => None
            }
          )
        | _ => None
        };
      switch (handler) {
      | None => fail("no OnInput handler")
      | Some(h) =>
        switch (HazelDOM.msg_of(h, IdTagged.FreshGrammar.Exp.string("7"))) {
        | Ok(action) =>
          check(
            Test_Evaluator_Prelude.dhexp_typ,
            "new model",
            int_exp(7),
            slider.update(action, int_exp(42)),
          )
        | Error(err) => fail(err)
        }
      };
    },
  ),
];

/* TEMPORARY diagnostic: which programs leave a ctx off the builtin tail. */
let diag_tests = [
  test_case("DIAG ctx tail", `Quick, () => {
    let bad = src => {
      let map =
        Test_Statics_Prelude.statics(Test_Statics_Prelude.parse_exp(src));
      Id.Map.fold(map, ~init=[], ~f=(~key as _, ~data as info, acc) =>
        Ctx.ends_in_indexed_tail(Info.ctx_of(info))
          ? acc : [Cls.show(Info.cls_of(info)), ...acc]
      )
      |> List.dedup_and_sort(~compare=String.compare)
      |> String.concat(~sep="/");
    };
    let progs = [
      "type HTML = Int in 1",
      "let Html = 1 in 1",
      "type Option = +Some(Int) +None in 1",
      "module Attr = { type T = Int } in 1",
      "module Foo = { type T = Int } in 1",
      "let concat = 2 in 1",
    ];
    check(
      string,
      "DIAG",
      "",
      String.concat(
        ~sep=" ; ",
        List.map(progs, ~f=p => p ++ " => " ++ bad(p)),
      ),
    );
  }),
];

let tests = (
  "HazelDOM",
  allowed_tests
  @ typing_tests
  @ eval_tests
  @ render_tests
  @ dispatch_tests
  @ livelit_tests
  @ diag_tests,
);
