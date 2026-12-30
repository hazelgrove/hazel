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
  let parent = (action: ProjectorBase.external_action) =>
    switch (action) {
    | SetSyntax(seg) =>
      sent := [seg, ...sent^];
      Virtual_dom.Vdom.Effect.Ignore;
    | SampleFocus(_)
    | Probe(_)
    | Remove
    | Escape(_)
    | EscapeToLineEnd(_)
    | JoinTextLines(_)
    | FocusById(_) => fail("the projector sent something other than syntax")
    };
  let args: ProjectorBase.View.args(HTMLProj.M.model, HTMLProj.M.action) = {
    model,
    info: {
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
    local: action => {
      locals := [action, ...locals^];
      Virtual_dom.Vdom.Effect.Ignore;
    },
    parent,
    view_seg:
      (
        ~background as _background=?,
        ~classes as _classes=?,
        ~text_only as _text_only=?,
        ~bare as _bare=?,
        _sort,
        _syntax,
      ) => Virtual_dom.Vdom.Node.none,
    view_typ: ProjectorStubs.view_typ,
    status: {
      kind: HTML,
      sort: Exp,
      editor_active: true,
      indication: None,
      selected: false,
      error: false,
      warning: false,
    },
    core_settings: CoreSettings.on,
  };
  (args, sent, locals);
};

let boxed = (src: string): (H.t, ref(list(Segment.t))) => {
  let (args, sent, _) = view_args(src);
  (H.unsafe_convert_exn(HTMLProj.M.view(args).inline), sent);
};

/* What is drawn inside the projector's box, and the rewrites sent. */
let view = (src: string): (H.t, ref(list(Segment.t))) => {
  let (box, sent) = boxed(src);
  switch (box) {
  | Element({ children: [drawn], _ }) => (drawn, sent)
  /* The box holds exactly what HazelDOM draws. */
  | Element(_)
  | Text(_)
  | Widget => fail("expected the projector's box around one drawing")
  };
};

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
let draw_table: list((string, string)) = [
  ({|Text("hi")|}, "'hi'"),
  (
    {|Div([], [Text("0"), Button([OnClick(fun h -> h)], [Text("+")])])|},
    "div('0' button('+'))",
  ),
  /* Syntax with an HTML constructor's name that is not HTML's, as a
     mistyped Text or a program's own Div(Int) is: the box says so. */
  ("Text(1)", not_html("Text")),
  ("Div(5)", not_html("Div")),
  ("Div([], [Text(string_of_int(1))])", "div(" ++ hole ++ ")"),
  /* HTML's Text, well typed, but its argument computed. */
  ("Text(string_of_int(3))", not_html("Text")),
];

let draw_tests =
  List.map(draw_table, ~f=((src, expected)) =>
    test_case(src, `Quick, () =>
      check(string, "drawn", expected, Test_HazelDOM.shape(fst(view(src))))
    )
  );

/* A counter: its model is the number written in the program, and its
   button's msg rewrites it. */
let counter = {|Div([], [Text("0"), Button([OnClick(fun h -> case h | Div(a, [Text(n), b]) => Div(a, [Text(string_of_int(int_of_string(n) + 1)), b]) | _ => h end)], [Text("+")])])|};

/* Fires an event at the first element `selector` picks in src's drawing,
   and returns the program text of each SetSyntax sent. */
let fire = (src: string, selector: string, act: H.t => unit): list(string) => {
  let (drawn, sent) = view(src);
  act(H.select_first_exn(drawn, ~selector));
  List.rev_map(sent^, ~f=ProjectorInfo.utility_shown.seg_to_string);
};

let click = src => fire(src, "button", node => H.User_actions.click_on(node));

let only = (what: string, sent: list(string)): string =>
  switch (sent) {
  | [src] => src
  /* none, or more than one */
  | _ => fail(what ++ ": expected one rewrite")
  };

let commit_tests = [
  test_case(
    "a click rewrites the counter's 0 to 1 in the program",
    `Quick,
    () => {
      let after = only("click", click(counter));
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
        Test_HazelDOM.shape(fst(view(after))),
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
        Test_HazelDOM.shape(fst(view(twice))),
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
        Test_HazelDOM.shape(fst(view(after))),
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
        Test_HazelDOM.shape(fst(view(only("click", click(after))))),
      );
    },
  ),
];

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
  test_case("a line break typed is written as \\n", `Quick, () =>
    check(
      bool,
      "written",
      true,
      String.is_substring(
        only("input", fst(typed_in(echo, "a\nb"))),
        ~substring={|Text("a\nb")|},
      ),
    )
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
  /* A msg not taken from the HTML it is applied to, as no handler in the
     box can be, is refused when what it makes uses a name that HTML does
     not. */
  test_case(
    "commit refuses HTML using a name the given HTML lacks", `Quick, () =>
    switch (
      HTMLProj.commit(
        parse(
          {|fun h -> Div([], [Button([OnClick(fun g -> zzz)], [Text("y")])])|},
        ),
        parse({|Div([], [])|}),
      )
    ) {
    | Error(why) =>
      check(
        string,
        "why",
        "the HTML it made uses names nothing defines there: zzz",
        why,
      )
    | Ok(_) => fail("written")
    }
  ),
];

/* Whether a keydown on the projector's box stops there, by whether Ctrl is
   held. The target is never a text field; keep_keys asks only when Ctrl
   is held, so the target is there for that row. keep_keys reads metaKey
   too, so the event carries it, false. */
let key_stopped = (~ctrl): bool => {
  let (box, _) = boxed({|Text("hi")|});
  let stopped = ref(false);
  let target =
    Js_of_ocaml.Js.Unsafe.obj([|
      (
        "matches",
        Js_of_ocaml.Js.Unsafe.inject(
          Js_of_ocaml.Js.wrap_callback(_ => Js_of_ocaml.Js.bool(false)),
        ),
      ),
    |]);
  /* Fields set directly: the keydown helper puts in a target of its own,
     which has no `matches`. */
  let field = (name, v) => (name, Js_of_ocaml.Js.Unsafe.inject(v));
  H.trigger(
    box,
    ~event_name="onkeydown",
    ~extra_fields=[
      field("ctrlKey", Js_of_ocaml.Js.bool(ctrl)),
      field("metaKey", Js_of_ocaml.Js.bool(false)),
      field("target", target),
      field(
        "stopPropagation",
        Js_of_ocaml.Js.wrap_callback(() => stopped := true),
      ),
    ],
  );
  stopped^;
};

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

/* Terms of every sort but expression. */
let non_expressions: list((string, Any.t)) =
  IdTagged.FreshGrammar.[
    ("a pattern", Pat(Pat.var("x"))),
    ("a type", Typ(Typ.int())),
    ("a type pattern", TPat(TPat.var("a"))),
    ("rules", Rul(Rul.rul_invalid("x"))),
    ("a module item", Mod(Mod.empty_hole())),
    ("a signature item", Sig(Sig.empty_hole())),
    ("a module pattern", MPat(MPat.var("M"))),
    ("a label", Label(Label.label("l"))),
    ("a derivation", Drv(DrvGrammar.placeholder())),
    ("an unsorted term", Any()),
  ];

/* The projector is for expressions: it takes no other sort of term, and
   over syntax that is not an expression it draws nothing. */
let sort_tests =
  List.map(non_expressions, ~f=((what, any)) =>
    test_case("it does not take " ++ what, `Quick, () =>
      check(bool, "taken", false, Option.is_some(HTMLProj.M.init(any)))
    )
  )
  @ List.map(
      [
        ("no term", None),
        ...List.map(non_expressions, ~f=((what, any)) =>
             (what, Some(any))
           ),
      ],
      ~f=((what, term)) =>
      test_case(
        "over " ++ what ++ " it draws nothing",
        `Quick,
        () => {
          let (args, _, _) =
            view_args(
              ~utility={
                ...ProjectorInfo.utility_shown,
                seg_to_term: _ => term,
              },
              {|Text("hi")|},
            );
          check(
            bool,
            "nothing drawn",
            true,
            phys_equal(
              HTMLProj.M.view(args).inline,
              Virtual_dom.Vdom.Node.none,
            ),
          );
        },
      )
    );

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
  @ sort_tests,
);
