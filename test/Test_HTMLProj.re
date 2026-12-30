open Alcotest;
open Haz3lcore;
open Language;

module H = Virtual_dom_test_helpers.Node_helpers;

/* The html projector: which programs it takes, what it draws for them,
   and how its handlers rewrite the program. */

let parse = Test_Statics_Prelude.parse_exp;

let taken = (src: string): bool =>
  Option.is_some(HTMLProj.M.init(Exp(parse(src))));

/* Programs, and whether the projector takes them. */
let init_table: list((string, bool)) = [
  ({|Text("hi")|}, true),
  ("Br", true),
  ({|(Div([], [Text("a")]))|}, true),
  /* An HTML constructor with a mistyped argument: the statics report it,
     as the typing table checks. */
  ("Text(1)", true),
  ("1", false),
  ({|"hi"|}, false),
  ({|Class("x")|}, false),
  ("Some(1)", false),
  ({|f(Text("hi"))|}, false),
  /* A name alone, as Alt+L finds it with the caret on it: not the
     element. Br alone is one. */
  ("Div", false),
  ("Text", false),
];

let init_tests =
  List.map(init_table, ~f=((src, ok)) =>
    test_case(src, `Quick, () => check(bool, "taken", ok, taken(src)))
  );

/* The projector a program puts outermost, under any parentheses. */
let rec projector_kind = (e: Exp.t): option(ProjectorKind.t) =>
  switch (e.term) {
  | Projector({ kind, _ }, _) => Some(kind)
  | Parens(inner) => projector_kind(inner)
  /* Only a Projector term is a projector. */
  | _ => None
  };

/* Programs under the projector, and whether they are well typed: the
   projector hides no type error. */
let typing_table: list((string, bool)) = [
  ({|^^html(Text("hi"))|}, true),
  ({|^^html(Div([], [Button([OnClick(fun h -> h)], [Text("+")])]))|}, true),
  ("^^html(Text(1))", false),
];

let typing_tests =
  List.map(typing_table, ~f=((src, ok)) =>
    test_case(
      src,
      `Quick,
      () => {
        let e = parse(src);
        check(
          option(string),
          "projector",
          Some("html"),
          Option.map(projector_kind(e), ~f=ProjectorKind.name),
        );
        check(
          bool,
          "well typed",
          ok,
          List.is_empty(
            Test_Statics_Prelude.errors(Test_Statics_Prelude.statics(e)),
          ),
        );
      },
    )
  );

let segment = (src: string): Segment.t =>
  switch (Parser.to_segment(src, ~root=Exp)) {
  | Some(seg) => seg
  | None => fail("Failed to parse: " ++ src)
  };

/* Draws src under the projector, holding `holding` (by default the model
   init makes). Returns the view's arguments, the syntax each SetSyntax it
   sends carries, and the projector's own actions, each latest first. */
let view_args =
    (~utility=ProjectorInfo.utility_shown, ~holding=?, src: string)
    : (
        ProjectorBase.View.args(HTMLProj.M.model, HTMLProj.M.action),
        ref(list(Segment.t)),
        ref(list(HTMLProj.M.action)),
      ) => {
  let sent = ref([]);
  let locals = ref([]);
  let model =
    switch (holding) {
    | Some(model) => model
    | None =>
      switch (HTMLProj.M.init(Exp(parse(src)))) {
      | Some(model) => model
      | None => fail("not taken: " ++ src)
      }
    };
  let args =
    ProjectorStubs.syntax_args(
      ~kind=HTML,
      ~model,
      ~info={
        id: Id.mk(),
        syntax: segment(src),
        statics: {
          let term = parse(src);
          Statics.Map.lookup(
            Exp.rep_id(term),
            Test_Statics_Prelude.statics(term),
          );
        },
        dynamics: None,
        elaborated: None,
        utility,
      },
      ~local=action => locals := [action, ...locals^],
      ~on_syntax=seg => sent := [seg, ...sent^],
    );
  (args, sent, locals);
};

let boxed = (src: string): (H.t, bool) => {
  let (args, _, _) = view_args(src);
  let result = HTMLProj.M.view(args);
  (H.unsafe_convert_exn(result.inline), result.error);
};

let drawing = (box: H.t): H.t =>
  switch (box) {
  | Element({ children: [drawn], _ }) => drawn
  /* The box holds exactly what HazelDOM draws. */
  | Element(_)
  | Text(_)
  | Widget => fail("expected the projector's box around one drawing")
  };

let view = src => drawing(fst(boxed(src)));

let hole = "span[class=hazel-dom-error,title=Expected a value of type Html(?)]('?')";

/* What the box holds for syntax it took that is not HTML's. */
let not_html = (name: string): string => {
  let why =
    "This "
    ++ name
    ++ " cannot be drawn: its argument is not written out, or it is not HTML's "
    ++ name;
  "div[class=html-proj-error,title=" ++ why ++ "]('" ++ why ++ "')";
};

/* Programs, and what the projector draws for them. It draws the syntax:
   a part computed rather than written out is a marked hole. */
let draw_table: list((string, string, bool)) = [
  ({|Text("hi")|}, "'hi'", false),
  (
    {|Div([], [Text("0"), Button([OnClick(fun h -> h)], [Text("+")])])|},
    "div('0' button('+'))",
    false,
  ),
  /* Syntax with an HTML constructor's name that is not HTML's, as a
     mistyped Text or a program's own Div(Int) is: the box says so. */
  ("Text(1)", not_html("Text"), true),
  ("Div(5)", not_html("Div"), true),
  ("Div([], [Text(string_of_int(1))])", "div(" ++ hole ++ ")", false),
  /* HTML's Text, well typed, but its argument computed. */
  ("Text(string_of_int(3))", not_html("Text"), true),
];

let draw_tests =
  List.map(draw_table, ~f=((src, expected, error)) =>
    test_case(
      src,
      `Quick,
      () => {
        let (box, marked) = boxed(src);
        check(string, "drawn", expected, Test_HazelDOM.shape(drawing(box)));
        check(bool, "box marked as an error", error, marked);
      },
    )
  );

/* A counter: its model is the number written in the program, and its
   button's msg rewrites it. */
let counter = {|Div([], [Text("0"), Button([OnClick(fun h -> case h | Div(a, [Text(n), b]) => Div(a, [Text(string_of_int(int_of_string(n) + 1)), b]) | _ => h end)], [Text("+")])])|};

/* Fires an event at the first element `selector` picks in src's drawing,
   in a box holding `holding` (by default the model init makes). Returns
   the program text of each rewrite sent, and the model the projector's own
   actions leave. */
let fire_in =
    (~info=?, ~holding=?, ~selector: string, act: H.t => unit, src: string)
    : (list(string), HTMLProj.M.model) => {
  let (args, sent, locals) = view_args(~holding?, src);
  let args = {
    ...args,
    info: Option.value(info, ~default=args.info),
  };
  act(
    H.select_first_exn(
      H.unsafe_convert_exn(HTMLProj.M.view(args).inline),
      ~selector,
    ),
  );
  (
    List.rev_map(sent^, ~f=ProjectorInfo.utility_shown.seg_to_string),
    List.fold(List.rev(locals^), ~init=args.model, ~f=(model, action) =>
      HTMLProj.M.update(model, args.info, action)
    ),
  );
};

let fire = (src: string, selector: string, act: H.t => unit): list(string) =>
  fst(fire_in(~selector, act, src));

let click = src => fire(src, "button", node => H.User_actions.click_on(node));

let only = (what: string, sent: list(string)): string =>
  switch (sent) {
  | [src] => src
  /* none, or more than one */
  | _ => fail(what ++ ": expected one rewrite")
  };

/* The test DOM fires one listener at a time. Both belong to the
   same drawing, just as when the click bubbles in the browser. */
let bubble = src =>
  fire_in(
    ~selector=".html-proj-wrapper",
    box => {
      let parent = drawing(box);
      H.User_actions.click_on(
        H.select_first_exn(parent, ~selector="button"),
      );
      H.User_actions.click_on(parent);
    },
    src,
  );

let commit_tests = [
  test_case(
    "an input keeps a widget carried by its message",
    `Quick,
    () => {
      let write = src =>
        only(
          "input",
          fire(src, "input", node =>
            H.User_actions.input_text(node, ~text="q")
          ),
        );
      let written =
        write(
          {|Input([OnInput(fun s -> fun h -> Div([], [Text(s), Text(^^text("q"))]))])|},
        );
      let captured =
        write(
          {|Input([OnInput(fun s -> let label = ^^text("q") in fun h -> Text(label))])|},
        );
      check(string, "captured widget", {|Text(^^text("q"))|}, captured);
      check(
        string,
        "only source literal projected",
        {|Div([], [Text("q"), Text(^^text("q"))])|},
        written,
      );
    },
  ),
  test_case(
    "an input keeps a widget from the original page",
    `Quick,
    () => {
      let written =
        only(
          "input",
          fire(
            {|Div([], [Text(^^text("q")), Input([OnInput(fun s -> fun h -> h)])])|},
            "input",
            node =>
            H.User_actions.input_text(node, ~text="q")
          ),
        );
      check(
        bool,
        "original widget",
        true,
        String.is_substring(written, ~substring="^^text"),
      );
    },
  ),
  test_case(
    "a moved child keeps its widget and an equal new literal stays plain",
    `Quick,
    () => {
      let after =
        only(
          "click",
          click(
            {|Div([], [Text(^^text("q")), Button([OnClick(fun h -> case h | Div(a, [q, b]) => Div(a, [Text("q"), q]) | _ => h end)], [Text("x")])])|},
          ),
        );
      check(
        string,
        "only the original child has a projector",
        {|Div([], [Text("q"), Text(^^text("q"))])|},
        after,
      );
    },
  ),
  test_case(
    "a bubbling click applies the parent message to the child's rewrite",
    `Quick,
    () => {
      let src = {|Div([OnClick(fun h -> case h | Text("child") => Text("both") | _ => Text("parent") end)], [Button([OnClick(fun h -> Text("child"))], [Text("go")])])|};
      check(
        list(string),
        "writes in order",
        [{|Text("child")|}, {|Text("both")|}],
        fst(bubble(src)),
      );
    },
  ),
  test_case(
    "a payload handler can use a local alias before constructing its message",
    `Quick,
    () => {
      let after =
        only(
          "input",
          fire(
            {|Input([OnInput(fun s -> type N = String in let t: N = s in fun h -> Text(t))])|},
            "input",
            node =>
            H.User_actions.input_text(node, ~text="typed")
          ),
        );
      check(string, "typed value", {|Text("typed")|}, after);
    },
  ),
  test_case(
    "a click keeps the type written on another handler",
    `Quick,
    () => {
      let after =
        only(
          "click",
          click(
            {|Div([], [Button([OnClick(fun h -> h)], [Text("a")]), Button([OnClick(fun (h: Html(?)) -> h)], [Text("b")])])|},
          ),
        );
      check(
        bool,
        "annotation",
        true,
        String.is_substring(after, ~substring="Html("),
      );
      check(
        string,
        "no extra parentheses on the next click",
        after,
        only("repeat", click(after)),
      );
    },
  ),
  test_case(
    "a click keeps the text projector on a returned literal",
    `Quick,
    () => {
      let after =
        only(
          "click",
          click(
            {|Div([], [Text(^^text("q")), Button([OnClick(fun h -> h)], [Text("x")])])|},
          ),
        );
      check(
        bool,
        "nested text",
        true,
        String.is_substring(after, ~substring="^^text"),
      );
    },
  ),
  test_case(
    "a handler can call its own recursive definition",
    `Quick,
    () => {
      let after =
        only(
          "click",
          click(
            {|Button([OnClick(fun h -> let go: Int -> Int = fun n -> if n < 1 then 0 else go(n - 1) in Text(string_of_int(go(3))))], [Text("go")])|},
          ),
        );
      check(string, "result", {|Text("0")|}, after);
    },
  ),
  test_case(
    "a handler can use a local type alias in an annotation",
    `Quick,
    () => {
      let after =
        only(
          "click",
          click(
            {|Button([OnClick(fun h -> type N = Int in let t: N = 1 in Text(string_of_int(t)))], [Text("go")])|},
          ),
        );
      check(string, "result", {|Text("1")|}, after);
    },
  ),
  test_case(
    "a click rewrites the counter's 0 to 1 in the program",
    `Quick,
    () => {
      let after = only("click", click(counter));
      check(bool, "written inline", false, String.contains(after, '\n'));
      check(
        bool,
        {|Text("1") written|},
        true,
        String.is_substring(after, ~substring={|Text("1")|}),
      );
      /* The text it writes is again the projector's, and draws the 1. */
      check(
        string,
        "drawn after",
        "div('1' button('+'))",
        Test_HazelDOM.shape(view(after)),
      );
    },
  ),
  test_case(
    "a second click on the rewritten program counts to 2",
    `Quick,
    () => {
      let twice =
        only("second click", click(only("click", click(counter))));
      check(
        string,
        "drawn",
        "div('2' button('+'))",
        Test_HazelDOM.shape(view(twice)),
      );
    },
  ),
  test_case(
    "an input's text reaches its msg, which rewrites the HTML",
    `Quick,
    () => {
      let after =
        only(
          "input",
          fire(
            {|Div([], [Input([OnInput(fun s -> fun h -> Div([], [Text(s)]))])])|},
            "input",
            node =>
            H.User_actions.input_text(node, ~text="typed")
          ),
        );
      check(
        string,
        "drawn after",
        "div('typed')",
        Test_HazelDOM.shape(view(after)),
      );
    },
  ),
  test_case(
    "a button a msg builds from its payload keeps the text it used",
    `Quick,
    () => {
      /* The new button's msg uses s, which only the input's handler
         binds: written back, it holds what was typed instead. */
      let after =
        only(
          "input",
          fire(
            {|Div([], [Input([OnInput(fun s -> fun h -> Div([], [Button([OnClick(fun g -> Div([], [Text(s)]))], [Text(s)])]))])])|},
            "input",
            node =>
            H.User_actions.input_text(node, ~text="typed")
          ),
        );
      check(
        list(string),
        "unbound names",
        [],
        Exp.free_vars(parse(after)),
      );
      check(
        string,
        "drawn after the new button's click",
        "div('typed')",
        Test_HazelDOM.shape(view(only("click", click(after)))),
      );
    },
  ),
];

let click_in = (~holding=?, src: string) =>
  fire_in(
    ~holding?,
    ~selector="button",
    node => H.User_actions.click_on(node),
    src,
  );

/* The message src's box shows, holding `holding`, and whether the box is
   marked as an error. */
let message_in =
    (~holding: HTMLProj.M.model, src: string): (option(string), bool) => {
  let (args, _, _) = view_args(~holding, src);
  let view = HTMLProj.M.view(args);
  (
    Option.map(
      H.select_first(
        H.unsafe_convert_exn(view.inline),
        ~selector=".html-proj-error",
      ),
      ~f=H.inner_text,
    ),
    view.error,
  );
};

let message_tests = [
  test_case(
    "an undrawable HTML result leaves the button available for another click",
    `Quick,
    () => {
      let src = {|Button([OnClick(fun h -> Text(1))], [Text("go")])|};
      let (writes, refused) = click_in(src);
      check(list(string), "first click", [], writes);
      check(
        pair(option(string), bool),
        "visible refusal",
        (
          Some(
            "The handler put nothing in the program: it made HTML the projector cannot draw",
          ),
          true,
        ),
        message_in(~holding=refused, src),
      );
      let (again, _) = click_in(~holding=refused, src);
      check(list(string), "second click", [], again);
    },
  ),
  test_case(
    "a parent write clears a child refusal from the same click",
    `Quick,
    () => {
      let src = {|Div([OnClick(fun h -> Text("parent"))], [Button([OnClick(fun h -> 1)], [Text("go")])])|};
      let (writes, held) = bubble(src);
      check(
        list(string),
        "only the parent wrote",
        [{|Text("parent")|}],
        writes,
      );
      check(
        pair(option(string), bool),
        "last write cleared the refusal",
        (None, false),
        message_in(~holding=held, src),
      );
    },
  ),
  test_case(
    "a msg that writes nothing says why in the box, until a msg writes",
    `Quick,
    () => {
      let (rewrites, refused) =
        click_in({|Button([OnClick(fun h -> 1)], [Text("x")])|});
      check(list(string), "rewrites", [], rewrites);
      let (said, marked) = message_in(~holding=refused, counter);
      check(bool, "marked as an error", true, marked);
      check(
        option(string),
        "message",
        Some(
          "The handler put nothing in the program: it made something other than HTML",
        ),
        said,
      );
      let (written, cleared) = click_in(~holding=refused, counter);
      check(int, "rewrites", 1, List.length(written));
      check(
        pair(option(string), bool),
        "after a msg writes",
        (None, false),
        message_in(~holding=cleared, counter),
      );
    },
  ),
];

/* What typing src into the first input of its box writes, if anything,
   and the message the box then shows. */
let typed_in = (src: string, text: string) => {
  let (rewrites, model) =
    fire_in(
      ~selector="input",
      node => H.User_actions.input_text(node, ~text),
      src,
    );
  (rewrites, fst(message_in(~holding=model, src)));
};

let echo = {|Div([], [Input([OnInput(fun s -> fun h -> Div([], [Text(s)]))])])|};

let string_tests = [
  test_case(
    "line breaks and literal backslashes stay distinct after redraw",
    `Quick,
    () =>
    List.iter(
      ["a\nb", {|a\nb|}],
      ~f=text => {
        let written = only("input", fst(typed_in(echo, text)));
        check(
          string,
          "redrawn text",
          "div('" ++ text ++ "')",
          Test_HazelDOM.shape(view(written)),
        );
      },
    )
  ),
  test_case(
    "an input that fails before making a message reports the evaluator's reason",
    `Quick,
    () => {
      let src = {|Div([], [Input([OnInput(fun s -> int_of_string(s))])])|};
      let (writes, reason) = typed_in(src, "typed");
      check(list(string), "rewrites", [], writes);
      check(
        option(string),
        "message",
        Some(
          "The handler put nothing in the program: its result is not a value: a hole or an error is in it",
        ),
        reason,
      );
    },
  ),
  test_case(
    "a double quote typed is refused, and the box says so",
    `Quick,
    () => {
      let (rewrites, said) = typed_in(echo, {|say "hi"|});
      check(list(string), "rewrites", [], rewrites);
      check(
        option(string),
        "message",
        Some(
          "The handler put nothing in the program: a string literal cannot hold a double quote, as in say \"hi\"",
        ),
        said,
      );
    },
  ),
  /* The HTML a msg is applied to uses a name only the program defines:
     the box names it. */
  test_case(
    "a program name in the HTML is named",
    `Quick,
    () => {
      let (rewrites, model) =
        click_in(
          {|Div([], [Text(name), Button([OnClick(fun h -> Div([], [h]))], [Text("x")])])|},
        );
      check(list(string), "rewrites", [], rewrites);
      check(
        option(string),
        "message",
        Some(
          "The handler put nothing in the program: handlers can use only builtins and their own parameters for now, not name",
        ),
        fst(message_in(~holding=model, {|Div([], [])|})),
      );
    },
  ),
];

let program_name_tests = [
  test_case(
    "an inactive button cannot replace an input or click error",
    `Quick,
    () => {
      let run = (active, dormant, selector, act) => {
        let src = "Div([], [" ++ active ++ ", " ++ dormant ++ "])";
        let (_, info) =
          Test_LivelitProj.info_of_first_projector(
            "let int_of_string = fun s -> 0 in ^^html(" ++ src ++ ")",
          );
        let (writes, held) = fire_in(~info, ~selector, act, src);
        check(list(string), "no write", [], writes);
        check(
          option(string),
          "evaluator error",
          Some(
            "The handler put nothing in the program: its result is not a value: a hole or an error is in it",
          ),
          fst(message_in(~holding=held, src)),
        );
      };
      run(
        {|Button([OnClick(fun h -> Text(string_of_int(1 / 0)))], [Text("go")])|},
        {|Button([OnClick(fun h -> Text(string_of_int(int_of_string("1"))))], [Text("other")])|},
        "button",
        node =>
        H.User_actions.click_on(node)
      );
      run(
        {|Input([OnInput(fun s -> 1 / 0)])|},
        {|Button([OnClick(fun h -> helper(h))], [Text(name)])|},
        "input",
        node =>
        H.User_actions.input_text(node, ~text="2")
      );
    },
  ),
  test_case(
    "a computed label leaves an independent button usable",
    `Quick,
    () => {
      let src = {|Div([], [Text("a" ++ "b"), Button([OnClick(fun h -> Text("ok"))], [Text("go")]), Button([OnClick(fun h -> Text(string_of_int(1)))], [Text("other")])])|};
      let (_, info) =
        Test_LivelitProj.info_of_first_projector(
          {|let string_of_int = fun n -> "mine" in ^^html(|} ++ src ++ ")",
        );
      let (writes, _) =
        fire_in(
          ~info,
          ~selector="button",
          node => H.User_actions.click_on(node),
          src,
        );
      check(list(string), "independent button", [{|Text("ok")|}], writes);
    },
  ),
  test_case(
    "an identity message cannot evaluate a label under a different binding",
    `Quick,
    () => {
      let src = {|Div([], [Text(string_of_int(1)), Button([OnClick(fun h -> h)], [Text("go")])])|};
      let run = prefix => {
        let (_, info) =
          Test_LivelitProj.info_of_first_projector(
            prefix ++ "^^html(" ++ src ++ ")",
          );
        fire_in(
          ~info,
          ~selector="button",
          node => H.User_actions.click_on(node),
          src,
        );
      };
      let (writes, held) = run({|let string_of_int = fun n -> "mine" in |});
      check(list(string), "no substituted builtin", [], writes);
      let (message, marked) = message_in(~holding=held, src);
      check(bool, "refusal", true, marked);
      check(
        bool,
        "name the hidden builtin",
        true,
        String.is_substring(
          Option.value_exn(message),
          ~substring="string_of_int",
        ),
      );
      let (ok, _) = run("");
      check(int, "ordinary computed label", 1, List.length(ok));
    },
  ),
  test_case(
    "events refuse a program binding that shadows a builtin",
    `Quick,
    () => {
      let shadow = {|let string_of_int = fun n -> "mine" in |};
      let click = node => H.User_actions.click_on(node);
      let input = node => H.User_actions.input_text(node, ~text="2");
      let run = (prefix, src, selector, act) => {
        let (_, info) =
          Test_LivelitProj.info_of_first_projector(
            prefix ++ "^^html(" ++ src ++ ")",
          );
        fire_in(~info, ~selector, act, src);
      };
      let button = {|Button([OnClick(fun h -> Text(string_of_int(1)))], [Text("go")])|};
      let field = {|Input([OnInput(fun s -> let t = string_of_int(1) in fun h -> Text(t))])|};
      let custom = {|Button([OnCustom("click", fun e -> let t = string_of_int(1) in (message=(fun h -> Text(t)), preventDefault=false, stopPropagation=false))], [Text("go")])|};
      List.iter(
        [
          (button, "button", click),
          (field, "input", input),
          (custom, "button", click),
        ],
        ~f=((src, selector, act)) => {
          let (writes, held) = run(shadow, src, selector, act);
          check(list(string), "no wrong write", [], writes);
          let (message, marked) = message_in(~holding=held, src);
          check(bool, "marked", true, marked);
          check(
            bool,
            "names the capture",
            true,
            String.is_substring(
              Option.value_exn(message),
              ~substring="string_of_int",
            ),
          );
          let (normal, _) = run("", src, selector, act);
          check(int, "ordinary builtin", 1, List.length(normal));
        },
      );
      let (_, info) =
        Test_LivelitProj.info_of_first_projector(
          shadow ++ "^^html(" ++ button ++ ")",
        );
      let (unknown, _) =
        fire_in(
          ~info={
            ...info,
            statics: None,
          },
          ~selector="button",
          click,
          button,
        );
      check(list(string), "no guess without statics", [], unknown);
      let independent =
        {|Div([], [Button([OnClick(fun h -> Text("ok"))], [Text("go")]), |}
        ++ field
        ++ "])";
      let (other, _) = run(shadow, independent, "button", click);
      check(int, "unrelated capture", 1, List.length(other));
      let local = {|Button([OnClick(fun h -> let string_of_int = fun n -> "local" in Text(string_of_int(1)))], [Text("go")])|};
      let (writes, _) = run(shadow, local, "button", click);
      check(
        bool,
        "handler-local binding",
        true,
        String.is_substring(only("click", writes), ~substring="local"),
      );
    },
  ),
  test_case(
    "a msg that uses a name only the program defines says so in the box",
    `Quick,
    () => {
      let src = {|Button([OnClick(fun h -> helper(h))], [Text("x")])|};
      let (rewrites, refused) = click_in(src);
      check(list(string), "rewrites", [], rewrites);
      check(
        option(string),
        "message",
        Some(
          "The handler put nothing in the program: handlers can use only builtins and their own parameters for now, not helper",
        ),
        fst(message_in(~holding=refused, src)),
      );
    },
  ),
  test_case(
    "an input whose handler uses a name only the program defines says so",
    `Quick,
    () => {
      /* The handler fails before there is a msg to apply: applied to the
         typed text, under the builtins alone. */
      let src = {|Div([], [Input([OnInput(fun s -> helper(s))])])|};
      let (rewrites, refused) =
        fire_in(
          ~selector="input",
          node => H.User_actions.input_text(node, ~text="typed"),
          src,
        );
      check(list(string), "rewrites", [], rewrites);
      check(
        option(string),
        "message",
        Some(
          "The handler put nothing in the program: handlers can use only builtins and their own parameters for now, not helper",
        ),
        fst(message_in(~holding=refused, src)),
      );
    },
  ),
];

/* Msgs that fail on their own, using no name only the program defines:
   the box says the evaluator's reason. */
let failure_table: list((string, string, string)) = [
  (
    "a msg whose result holds an error says so in the box",
    {|Button([OnClick(fun h -> Text(string_of_int(1 / 0)))], [Text("x")])|},
    "its result is not a value: a hole or an error is in it",
  ),
  (
    "a msg that never returns is stopped, and says so in the box",
    {|Button([OnClick(fun h -> (fun x -> x(x))(fun x -> x(x)))], [Text("x")])|},
    "ran more than 100000 steps, too long to run in the editor",
  ),
];

let failure_tests =
  List.map(failure_table, ~f=((name, src, why)) =>
    test_case(
      name,
      `Quick,
      () => {
        let (rewrites, refused) = click_in(src);
        check(list(string), "rewrites", [], rewrites);
        check(
          option(string),
          "message",
          Some("The handler put nothing in the program: " ++ why),
          fst(message_in(~holding=refused, src)),
        );
      },
    )
  );

/* commit's guard against HTML that uses a name nothing would bind once
   written back. */
let commit_guard_tests = [
  test_case(
    "an unchanged handler keeps its local recursive binding",
    `Quick,
    () => {
      let src = {|Div([], [Button([OnClick(fun h -> h)], [Text("go")]), Button([OnClick(fun h -> let go: Int -> Int = fun n -> if n < 1 then 0 else go(n - 1) in Text(string_of_int(go(3))))], [Text("other")])])|};
      let (_, info) =
        Test_LivelitProj.info_of_first_projector("^^html(" ++ src ++ ")");
      let (writes, _) =
        fire_in(
          ~info,
          ~selector="button",
          node => H.User_actions.click_on(node),
          src,
        );
      let written = only("identity", writes);
      check(
        bool,
        "binding stays in scope",
        true,
        List.is_empty(
          Test_Statics_Prelude.errors(
            Test_Statics_Prelude.statics(parse(written)),
          ),
        ),
      );
    },
  ),
  test_case(
    "a handler cannot leak its local recursive function into the next button",
    `Quick,
    () => {
      let src = {|Div([], [Button([OnClick(fun h -> let go: Int -> Int = fun n -> if n < 1 then 0 else go(n - 1) in Div([], [Button([OnClick(fun g -> Text(string_of_int(go(3))))], [Text("b")])]))], [Text("a")])])|};
      check(
        bool,
        "valid before click",
        true,
        List.is_empty(
          Test_Statics_Prelude.errors(
            Test_Statics_Prelude.statics(parse(src)),
          ),
        ),
      );
      let (_, info) =
        Test_LivelitProj.info_of_first_projector("^^html(" ++ src ++ ")");
      let (writes, held) =
        fire_in(
          ~info,
          ~selector="button",
          node => H.User_actions.click_on(node),
          src,
        );
      check(list(string), "leave the program intact", [], writes);
      check(
        option(string),
        "name the escaped reference",
        Some(
          "The handler put nothing in the program: the HTML it made uses names nothing defines there: go",
        ),
        fst(message_in(~holding=held, src)),
      );
    },
  ),
  /* The nearest case the projector meets: the HTML a msg makes uses a
     name only the program defines, inside a new handler. The name is free
     in the HTML the msg was given too, where the program binds it, so the
     write goes ahead. */
  test_case(
    "a msg's new handler may use a name the program defines",
    `Quick,
    () => {
      let src = {|Button([OnClick(fun h -> Div([], [Button([OnClick(fun g -> helper(g))], [Text("y")])]))], [Text("x")])|};
      let (_, info) =
        Test_LivelitProj.info_of_first_projector(
          "let helper = fun x -> x in ^^html(" ++ src ++ ")",
        );
      let (rewrites, left) =
        fire_in(
          ~info,
          ~selector="button",
          node => H.User_actions.click_on(node),
          src,
        );
      check(
        pair(option(string), bool),
        "no message",
        (None, false),
        message_in(~holding=left, src),
      );
      check(
        bool,
        "helper written",
        true,
        String.is_substring(only("click", rewrites), ~substring="helper"),
      );
    },
  ),
];

let key_stopped = (~ctrl): bool =>
  Test_HazelDOM.stopped(
    ~ctrl,
    ~meta=false,
    ~text_field=false,
    fst(boxed({|Text("hi")|})),
  );

/* Only that the box carries HazelDOM.keep_keys; which keys it keeps is
   tested in Test_HazelDOM. A plain key stays; undo on a control reaches
   the editor. */
let key_table: list((string, bool, bool)) = [
  ("a plain key", false, true),
  ("Ctrl+Z on a control", true, false),
];

let key_tests =
  List.map(key_table, ~f=((name, ctrl, stays)) =>
    test_case(name, `Quick, () =>
      check(bool, "stays in the box", stays, key_stopped(~ctrl))
    )
  );

let sort_tests = [
  test_case("only expressions can attach", `Quick, () =>
    check(
      bool,
      "type",
      true,
      Option.is_none(HTMLProj.M.init(Typ(IdTagged.FreshGrammar.Typ.int()))),
    )
  ),
];

/* The editor's handling of an html projector as syntax. */
let syntax_tests = {
  let src = {|^^html(Text("hi"))|};
  let projector = () =>
    switch (
      List.find_map(
        segment(src),
        ~f=
          fun
          | Base.Projector(pr) => Some(pr)
          | Tile(_)
          | Grout(_)
          | Secondary(_) => None,
      )
    ) {
    | Some(pr) => pr
    | None => fail("no projector in " ++ src)
    };
  [
    test_case(
      "the reference counter type checks without a legacy HTML alias",
      `Quick,
      () =>
      check(
        bool,
        "typed",
        true,
        List.is_empty(
          Test_Statics_Prelude.errors(
            Test_Statics_Prelude.statics(
              parse("let counter = ^^html(" ++ counter ++ ") in counter"),
            ),
          ),
        ),
      )
    ),
    test_case(
      "the HTML projector uses the source even when elaboration is HTML",
      `Quick,
      () => {
        let seg = segment("x");
        let x = MakeTerm.go(seg).term;
        let br = parse("Br");
        let elaborated: Exp.t = {
          ...x,
          term: br.term,
        };
        check(
          bool,
          "x refused",
          true,
          Option.is_none(ProjectorPerform.init(HTML, seg, ~elaborated)),
        );
      },
    ),
    test_case(
      "seven cells reserved for HTML in the code view",
      `Quick,
      () => {
        let pr = projector();
        let { segment, measured, refractor_rows, term_data, _ }: CachedSyntax.t =
          CachedSyntax.init(Zipper.unzip([Base.Projector(pr)]));
        let nodes =
          Web.Code.view(
            ~measured,
            ~settings=Web.Settings.Model.init,
            ~shape_map=
              Id.Map.singleton(pr.id, Util.ProjectorShape.inline(7)),
            ~refractor_rows,
            ~font_metrics=Web.FontMetrics.init,
            ~term_data,
            ~buffer_ids=[],
            segment,
          );
        check(
          string,
          "space",
          "       ",
          switch (List.hd_exn(nodes) |> H.unsafe_convert_exn) {
          | Text(s) => s
          | Widget
          | Element(_) => fail("expected space")
          },
        );
      },
    ),
    test_case(
      "Br offers Add HTML with the livelit shortcut",
      `Quick,
      () => {
        let z = Zipper.unzip(segment("Br"));
        let syntax = CachedSyntax.init(z);
        let exp = MakeTerm.go(syntax.segment).term;
        let (info_map, elaborated) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        let menu =
          Web.ContextMenu.view(
            ~inject=_ => Ui_effect.Ignore,
            ~inject_menu=_ => Ui_effect.Ignore,
            ~syntax,
            ~info_map,
            ~elaborated,
            ~font_metrics=Web.FontMetrics.init,
            ~model=Web.ContextMenu.Model.opened,
            z,
          )
          |> H.unsafe_convert_exn
          |> H.inner_text;
        check(
          bool,
          menu,
          true,
          List.exists(["Alt+L", "⌥L"], ~f=key =>
            String.is_substring(
              String.filter(menu, ~f=c => !Char.is_whitespace(c)),
              ~substring="AddHTML" ++ key,
            )
          ),
        );
      },
    ),
    test_case(
      "the prompt and both projector tools mention html",
      `Quick,
      () => {
        let check_html = (name, text) =>
          check(
            bool,
            name,
            true,
            String.is_substring(text, ~substring="html"),
          );
        check_html(
          "prompt",
          String.concat(
            ~sep=" ",
            ProjectorCatalog.blurb_for_composition_prompt,
          ),
        );
        check_html(
          "place",
          Util.API.Json.to_string(
            SyntaxProjectorTools.place_syntax_projector,
          ),
        );
        check_html(
          "toggle",
          Util.API.Json.to_string(
            SyntaxProjectorTools.toggle_syntax_projector,
          ),
        );
      },
    ),
    test_case("it prints as its invocation", `Quick, () =>
      check(
        string,
        "printed",
        src,
        Printer.of_segment(
          CompositionView.Local.projector_to_segment(projector()),
        ),
      )
    ),
    test_case("deleting back over it leaves its syntax", `Quick, () =>
      switch (Triggers.destruct(Zipper.unzip(segment(src)))) {
      | Some(z) =>
        check(
          string,
          "left",
          {|Text("hi")|},
          Printer.of_segment(Zipper.zip(z)),
        )
      | None => fail("nothing deleted")
      }
    ),
  ];
};

/* Compare the editor's actual SetSyntax with ordinary evaluation of the
   same application. Vary the handler and surrounding page independently.
   Reparse before checking types so lost source annotations are observable. */
let rewrite_laws = {
  let evaluate = src => {
    let term = parse(src);
    let (info, elab) =
      Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
    check(
      bool,
      "well typed: " ++ src,
      true,
      List.is_empty(Test_Statics_Prelude.errors(info)),
    );
    switch (
      Evaluator.evaluate_and_limit(
        ~step_limit=100000,
        ~env=Builtins.env_init,
        elab,
      )
    ) {
    | LimitedCompleted((value, _)) => value
    | StepLimitExceeded => fail("evaluation limit")
    };
  };
  let templates = [
    ("identity", "fun h -> h", false),
    (
      "recursion",
      "fun h -> let go: Int -> Int = fun n -> if n < 1 then 0 else go(n - 1) in Text(string_of_int(go(3)))",
      false,
    ),
    (
      "labels",
      "fun h -> let p = (x = 1, y = 2) in Text(string_of_int(p.y))",
      false,
    ),
    (
      "alias",
      "fun h -> type N = Int in let t: N = 1 in Text(string_of_int(t))",
      false,
    ),
    ("input", "fun s -> fun h -> Text(s)", true),
  ];
  List.concat_map(templates, ~f=((name, handler, input)) =>
    List.map([false, true], ~f=nested =>
      test_case(
        "writeback agrees with evaluation: "
        ++ name
        ++ (nested ? " nested" : " alone"),
        `Quick,
        () => {
          let control =
            input
              ? "Input([OnInput(" ++ handler ++ ")])"
              : "Button([OnClick(" ++ handler ++ ")], [Text(\"go\")])";
          let src =
            nested
              ? "Div([], ["
                ++ control
                ++ ", Button([OnClick(fun h -> let n: Int = 1 in Text(string_of_int(n)))], [Text(\"other\")])])"
              : control;
          let msg = "(" ++ handler ++ ")" ++ (input ? "(\"typed\")" : "");
          let expected = evaluate(msg ++ "(" ++ src ++ ")");
          let writes =
            input
              ? fire(src, "input", node =>
                  H.User_actions.input_text(node, ~text="typed")
                )
              : click(src);
          let written = only(name, writes);
          let actual = evaluate(written);
          check(
            string,
            "same drawing",
            Test_HazelDOM.draw(expected),
            Test_HazelDOM.draw(actual),
          );
          check(
            bool,
            "same value",
            true,
            Equality.equality({
              ...Equality.syntactic_settings,
              ignore_parens: true,
              ignore_constructor_types: true,
              ignore_function_types: true,
              ignore_list_types: true,
              ignore_function_names: true,
              ignore_unknown_provenance: true,
              ignore_explicit_unlabelling: true,
              type_alpha: true,
            }).
              exp(
              expected,
              actual,
            ),
          );
        },
      )
    )
  );
};

let tests = (
  "HTMLProj",
  init_tests
  @ typing_tests
  @ draw_tests
  @ commit_tests
  @ message_tests
  @ string_tests
  @ program_name_tests
  @ failure_tests
  @ commit_guard_tests
  @ key_tests
  @ syntax_tests
  @ rewrite_laws
  @ sort_tests,
);
