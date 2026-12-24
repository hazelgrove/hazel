open Alcotest;
open Haz3lcore;

module H = Virtual_dom_test_helpers.Node_helpers;

/* Livelits defined in the program, drawn by the livelit projector: a use's
   box draws what the definition's view answers for its model, an event in
   the box writes the model update answers into the program, and a new use
   starts from the model init answers (UserLivelitEval). */

/* A definition of ^name with Action = Int and these members, and a body. */
let def =
    (
      ~name,
      ~model="Int",
      ~init="Pure(0)",
      ~update="fun m -> fun a -> Pure(m + a)",
      ~view,
      ~expand="fun m -> m",
      body,
    ) =>
  Printf.sprintf(
    "let ^%s = { type Model = %s; type Action = Int; type Expansion = Int; let init = %s; let update = %s; let view = %s; let expand = %s } in %s",
    name,
    model,
    init,
    update,
    view,
    expand,
    body,
  );

/* A counter: its button adds 1 to the model. */
let counter =
  def(
    ~name="ctr",
    ~view=
      {|fun m -> Pure(Div([], [Text(string_of_int(m)), Button([OnClick(1)], [Text("+")])]))|},
  );

/* A slider, as on the Livelits reference slide. */
let slider =
  def(
    ~name="pct",
    ~init="Pure(50)",
    ~update="fun _ -> fun a -> Pure(a)",
    ~view=
      {|fun m -> Pure(Div([], [Input([Type("range"), Min("0"), Max("100"), Value(string_of_int(m)), OnInput(fun s -> int_of_string(s))]), Text(string_of_int(m) ++ "%")]))|},
  );

/* A pair for a model: the projector gives the definition the model the
   statics elaborated, and writes back a tuple. */
let pair =
  def(
    ~name="pair",
    ~model="(Int, Int)",
    ~init="Pure((0, 0))",
    ~update="fun m -> fun a -> case m | (x, y) => Pure((y, x + a)) end",
    ~view=
      {|fun m -> case m | (x, y) => Pure(Button([OnClick(1)], [Text(string_of_int(x) ++ "," ++ string_of_int(y))])) end|},
    ~expand="fun m -> case m | (x, y) => x + y end",
  );

/* A definition whose update uses k, bound outside it. */
let outside = body =>
  "let k = 2 in "
  ++ def(
       ~name="dbl",
       ~update="fun m -> fun a -> Pure(m + k)",
       ~view={|fun m -> Pure(Text("n"))|},
       body,
     );

/* The first use's box in src, and the program text of each SetSyntax it
   sends, latest first. */
let boxed = (src: string): (ProjectorBase.View.t, ref(list(string))) => {
  let (p, info) = Test_LivelitProj.info_of_first_projector(src);
  let sent = ref([]);
  let view =
    Test_LivelitProj.projector_view(
      ~on_syntax=
        seg => sent := [ProjectorInfo.utility.seg_to_string(seg), ...sent^],
      info,
      p,
    );
  (view, sent);
};

let inline = (src: string): H.t =>
  H.unsafe_convert_exn(fst(boxed(src)).inline);

/* What the box draws inside it. */
let drawn = (src: string): H.t =>
  switch (inline(src)) {
  | Element({ children: [node], _ }) => node
  /* The box holds exactly what HazelDOM draws. */
  | Element(_)
  | Text(_)
  | Widget => fail("expected the livelit's box around one drawing")
  };

/* Uses, and what their boxes draw. */
let draw_table: list((string, string, string)) = [
  (
    "a counter draws its model",
    counter("^^livelit(^ctr(3))"),
    "div('3' button('+'))",
  ),
  (
    "a slider draws a range input and its model",
    slider("^^livelit(^pct(25))"),
    "div(input[type=range,min=0,max=100] '25%')",
  ),
  (
    "a pair draws both parts",
    pair("^^livelit(^pair(1, 2))"),
    "button('1,2')",
  ),
  (
    "a use inside an expression is drawn the same",
    counter("1 + ^^livelit(^ctr(7))"),
    "div('7' button('+'))",
  ),
];

let draw_tests =
  List.map(draw_table, ~f=((name, src, expected)) =>
    test_case(name, `Quick, () =>
      check(string, "drawn", expected, Test_HazelDOM.shape(drawn(src)))
    )
  );

/* Fires an event at the first element `selector` picks in the drawing,
   and returns the program text of each SetSyntax sent, in order. */
let fire = (src: string, selector: string, act: H.t => unit): list(string) => {
  let (view, sent) = boxed(src);
  act(H.select_first_exn(H.unsafe_convert_exn(view.inline), ~selector));
  List.rev(sent^);
};

let click = (src: string): list(string) =>
  fire(src, "button", node => H.User_actions.click_on(node));

/* Uses, an event in their boxes, and the use written back. */
let event_table: list((string, list(string), string)) = [
  (
    "a click adds 1 to the counter",
    click(counter("^^livelit(^ctr(3))")),
    "^ctr(4)",
  ),
  (
    "dragging the slider writes the value it is dragged to",
    fire(slider("^^livelit(^pct(25))"), "input", node =>
      H.User_actions.input_text(node, ~text="60")
    ),
    "^pct(60)",
  ),
  (
    "a click on the pair writes a tuple",
    click(pair("^^livelit(^pair(1, 2))")),
    "^pair(2, 2)",
  ),
];

let event_tests =
  List.map(event_table, ~f=((name, sent, expected)) =>
    test_case(name, `Quick, () =>
      switch (sent) {
      | [after] =>
        check(
          bool,
          expected ++ " in " ++ after,
          true,
          String.is_substring(after, ~substring=expected),
        )
      | _ =>
        fail(
          "expected one rewrite, got " ++ string_of_int(List.length(sent)),
        )
      }
    )
  );

let error_tests = [
  test_case(
    "a definition that uses a variable bound outside it is not drawn",
    `Quick,
    () => {
      let src = outside("^^livelit(^dbl(1))");
      check(bool, "an error box", true, fst(boxed(src)).error);
      check(
        string,
        "what it says",
        "div[title=Variable k is bound outside the livelit's definition, which the editor runs alone,class=livelit-error]('Variable k is bound outside the livelit's definition, which the editor runs alone')",
        Test_HazelDOM.shape(inline(src)),
      );
    },
  ),
  test_case("a drawn use is not an error", `Quick, () =>
    check(
      bool,
      "an error box",
      false,
      fst(boxed(counter("^^livelit(^ctr(3))"))).error,
    )
  ),
];

/* Undo must reach the editor after a drag, while the slider has focus. */
let key_tests =
  List.map(
    [
      ("a plain key stays in the box", false, true),
      ("Ctrl+Z on the slider reaches the editor", true, false),
    ],
    ~f=((name, ctrl, stays)) =>
    test_case(name, `Quick, () =>
      check(
        bool,
        "stays in the box",
        stays,
        Test_HTMLProj.key_stopped_on(
          inline(slider("^^livelit(^pct(25))")),
          ~ctrl,
          ~meta=false,
          ~text_field=false,
        ),
      )
    )
  );

/* Typing `^name` and a space makes a use whose model init answers. */
let init_tests = {
  let started = (program: string, name: string): string => {
    let (_, info) = Test_LivelitProj.info_of_first_projector(program);
    let ctx = Test_LivelitProj.exp_info(info).ctx;
    let typed = Test_Editing.parse_with_caret("^" ++ name ++ " ¦");
    switch (Triggers.expand_livelit(~ctx, typed)) {
    | Some(z) => Printer.of_zipper(~holes="?", z)
    | None => "not expanded"
    };
  };
  [
    test_case(
      "a new slider starts at init's 50",
      `Quick,
      () => {
        let text = started(slider("^^livelit(^pct(25))"), "pct");
        check(
          bool,
          "^pct(50) in " ++ text,
          true,
          String.is_substring(text, ~substring="^pct(50)"),
        );
      },
    ),
    test_case(
      "a new pair starts at init's tuple",
      `Quick,
      () => {
        let text = started(pair("^^livelit(^pair(1, 2))"), "pair");
        check(
          bool,
          "^pair(0, 0) in " ++ text,
          true,
          String.is_substring(text, ~substring="^pair(0, 0)"),
        );
      },
    ),
    test_case("init that can't run here leaves the name as typed", `Quick, () =>
      check(
        string,
        "typed",
        "not expanded",
        started(outside("^^livelit(^dbl(1))"), "dbl"),
      )
    ),
  ];
};

let tests = (
  "UserLivelitProj",
  draw_tests @ event_tests @ error_tests @ key_tests @ init_tests,
);
