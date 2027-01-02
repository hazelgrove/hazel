/* Auto-probe target selection (AutoProbePerform.toplevel_def_body_id). Input
 * carries a `¦` caret marker; each test checks the probed expression's text
 * ("<none>" if no probe is placed). */
open Alcotest;
open Haz3lcore;
open Language;
open Poly;

let probed_str = (z: Zipper.t): string => {
  let root_segment = Zipper.unselect_and_zip(z);
  let MakeTerm.{ term, _ } = MakeTerm.go(root_segment);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  switch (AutoProbePerform.current_toplevel_def(info_map, z)) {
  | None => "<none>"
  | Some(id) =>
    let syntax =
      CachedSyntax.mk(
        ~show_implicit_quantifiers=true,
        ~info_map,
        ~dyn_map=Id.Map.empty,
        z,
      );
    switch (TermData.segment(id, syntax.term_data)) {
    | Some(seg) => Printer.of_segment(~holes=" ", seg)
    | None => "<id not in term_data: " ++ Id.to_string(id) ++ ">"
    };
  };
};

let auto = (~name, ~input, ~probed) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = Test_Indication.(mk(input) |> perform(Zipper.init()));
      check(
        testable(Fmt.string, String.equal),
        probed,
        probed,
        probed_str(z),
      );
    },
  );

let param_anchor_str = (z: Zipper.t): string => {
  let root_segment = Zipper.unselect_and_zip(z);
  let MakeTerm.{ term, _ } = MakeTerm.go(root_segment);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  switch (AutoProbePerform.current_toplevel_def(info_map, z)) {
  | None => "<no def>"
  | Some(def_id) =>
    switch (ProbeTargets.function_sugar_param_anchors(info_map, def_id)) {
    | [] => "<none>"
    | ids =>
      let syntax =
        CachedSyntax.mk(
          ~show_implicit_quantifiers=true,
          ~info_map,
          ~dyn_map=Id.Map.empty,
          z,
        );
      ids
      |> List.map(~f=id =>
           switch (TermData.segment(id, syntax.term_data)) {
           | Some(seg) => Printer.of_segment(~holes=" ", seg)
           | None => "<id not in term_data>"
           }
         )
      |> String.concat(~sep=" | ");
    }
  };
};

let param = (~name, ~input, ~param) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = Test_Indication.(mk(input) |> perform(Zipper.init()));
      check(
        testable(Fmt.string, String.equal),
        param,
        param,
        param_anchor_str(z),
      );
    },
  );

let basic_let_tests = [
  auto(
    ~name="cursor in let body (single line) probes body",
    ~input="let x = 5 in ¦x + 1",
    ~probed="x + 1",
  ),
  auto(
    ~name="cursor in def probes def",
    ~input="let x = ¦5 in x + 1",
    ~probed="5",
  ),
  auto(
    ~name="cursor on pat probes def",
    ~input="let ¦x = 5 in x + 1",
    ~probed="5",
  ),
  auto(
    ~name="cursor on `in` keyword probes def",
    ~input="let x = 5 ¦in x + 1",
    ~probed="5",
  ),
  auto(
    ~name="cursor after `in ` then space then body probes body",
    ~input="let x = 5 in ¦ x + 1",
    ~probed="x + 1",
  ),
];

let nested_let_tests = [
  auto(
    ~name="cursor in innermost body of nested let probes that body",
    ~input="let x = 5 in let y = 2 in ¦x + y",
    ~probed="x + y",
  ),
  auto(
    ~name="cursor in middle let's def probes that def",
    ~input="let x = 5 in let y = ¦2 in x + y",
    ~probed="2",
  ),
  auto(
    ~name="cursor on `let` of second let probes second let's def",
    ~input="let x = 5 in ¦let y = 2 in x + y",
    ~probed="2",
  ),
];

let seq_tests = [
  auto(
    ~name="cursor in e1 of seq probes e1",
    ~input="¦foo(); bar()",
    ~probed="foo()",
  ),
  auto(
    ~name="cursor on `;` probes e1",
    ~input="foo()¦; bar()",
    ~probed="foo()",
  ),
  auto(
    ~name="cursor in e2 of seq probes e2",
    ~input="foo(); ¦bar()",
    ~probed="bar()",
  ),
];

let bare_expression_tests = [
  auto(
    ~name="cursor on bare expression probes it",
    ~input="¦1 + 2",
    ~probed="1 + 2",
  ),
];

/* fn-def sugar reuses the surface Let's id, duplicating it in the ancestor
 * chain — used to mis-target the fn body. Guards the dedup_adjacent workaround
 * in AutoProbePerform.toplevel_def_body_id. */
let function_sugar_tests = [
  auto(
    ~name="a module member probes its definition",
    ~input="module M = { let f(x) = ¦x + 1 } in M.f(2)",
    ~probed="x + 1",
  ),
  auto(
    ~name="the continuation probes the call",
    ~input="module M = { let f(x) = x + 1 } in ¦M.f(2)",
    ~probed="M.f(2)",
  ),
  auto(
    ~name="a type member has no probe",
    ~input="{ type T = ¦Int; let x = 1 }",
    ~probed="<none>",
  ),
  auto(
    ~name="sugar: cursor in let body probes let body (not the function body)",
    ~input="let f(x: Int): Int = x + 1 in ¦f(5)",
    ~probed="f(5)",
  ),
  auto(
    ~name="sugar: cursor in function body probes function body",
    ~input="let f(x: Int): Int = ¦x + 1 in f(5)",
    ~probed="x + 1",
  ),
  auto(
    ~name="sugar inside let-body call probes let body",
    ~input="let f(x: Int): Int = x + 1 in f¦(5)",
    ~probed="f(5)",
  ),
  auto(
    ~name="sugar no return type: cursor in let body probes let body",
    ~input="let f(x: Int) = x + 1 in ¦f(5)",
    ~probed="f(5)",
  ),
  auto(
    ~name="sugar no return type: cursor in function body probes function body",
    ~input="let f(x: Int) = ¦x + 1 in f(5)",
    ~probed="x + 1",
  ),
];

let tyalias_tests = [
  auto(
    ~name="cursor in tyalias body probes body (transparent)",
    ~input="type T = Int in ¦x + 1",
    ~probed="x + 1",
  ),
  auto(
    ~name="cursor in tyalias type does not probe",
    ~input="type T = ¦Int in x + 1",
    ~probed="<none>",
  ),
];

/* fn-def sugar anchors the param pattern separately
 * (function_sugar_param_anchors) so params probe on the header line. */
let param_anchor_tests = [
  param(
    ~name="only value parameters of a mixed header have probe anchors",
    ~input="let f(x : Int)@<a>(y : a) = ¦x in f(1)@<Bool>(true)",
    ~param="x : Int | y : a",
  ),
  param(
    ~name="a module header anchors a module parameter in its definition",
    ~input="module F@<a>(X : { let v : a }) = ¦X.v in F@<Int>({ let v = 1 })",
    ~param="X : { let v : a }",
  ),
  param(
    ~name="an inner module header anchors its parameters",
    ~input="{ module F@<a>(X : { let v : a })(x : a) = ¦X.v }",
    ~param="X : { let v : a } | x : a",
  ),
  param(
    ~name="a module function anchors its parameter",
    ~input="module M = { let f(x) = ¦x + 1 } in M.f(2)",
    ~param="x",
  ),
  param(
    ~name="a parenthesized module bound with let anchors its parameter",
    ~input="let m = ({ let f(x) = ¦x + 1 }) in m.f(2)",
    ~param="x",
  ),
  param(
    ~name="a nested module function anchors each argument group",
    ~input="{ module M = { let f(x: Int)(y: Int): Int = ¦x + y } }",
    ~param="x: Int | y: Int",
  ),
  param(
    ~name="a call in the continuation of a module has no parameter anchor",
    ~input="module M = { let f(x) = x + 1 } in ¦M.f(2)",
    ~param="<none>",
  ),
  param(
    ~name="sugar one-line: param anchor is the param tuple",
    ~input="let f(x: Int, y: Int): Int = ¦x + y in f(1, 2)",
    ~param="x: Int, y: Int",
  ),
  param(
    ~name="sugar no return type: param anchor is the param",
    ~input="let f(x: Int) = ¦x + 1 in f(1)",
    ~param="x: Int",
  ),
  param(
    ~name="curried sugar: one param anchor per argument group",
    ~input="let f(x: Int)(y: Int): Int = ¦x + y in f(1)(2)",
    ~param="x: Int | y: Int",
  ),
  param(
    ~name="sugar: cursor in let body still resolves param anchor",
    ~input="let f(x: Int): Int = x + 1 in ¦f(5)",
    ~param="<none>",
  ),
  param(
    ~name="plain let: no param anchor",
    ~input="let x = ¦5 in x + 1",
    ~param="<none>",
  ),
  param(
    ~name="bare expression: no param anchor",
    ~input="¦1 + 2",
    ~param="<none>",
  ),
];

module H = Virtual_dom_test_helpers.Node_helpers;

/* CallStack.equal compares IDs only. Navigation needs the recorded definition too. */
let recorded_stack = testable(CallStack.pp, Poly.equal);

/* Enter and the sample menu must dispatch the same call and recording. */
let check_step_controls =
    (info: ProjectorBase.info, sample: Sample.t, expected) => {
  let sent = ref([]);
  let parent = (action: ProjectorBase.external_action) => {
    switch (action) {
    | Probe(StepInto(stack, frame)) =>
      sent := CallStack.add_entry(stack, frame)
    /* Observe only StepInto dispatches. Unrelated effects cannot satisfy the frame assertion. */
    | _ => ()
    };
    Ui_effect.Ignore;
  };
  let view =
    Test_ProbeDrawer.with_menu(ProbeProj.sample_menu(info.id, sample), () =>
      Test_ProbeDrawer.view(~parent, info, Test_ProbeDrawer.plain).offside
      |> Option.value_exn
      |> H.unsafe_convert_exn
    );
  let menu = H.select_first_exn(view, ~selector=".sample-context-menu");
  let button = H.select_first(menu, ~selector=".step-into-action");
  check(
    bool,
    "menu offers Step Into",
    Option.is_some(expected),
    Option.is_some(button),
  );
  let check_frame = name =>
    check(recorded_stack, name, Option.to_list(expected), sent^);
  open Js_of_ocaml.Js;
  let ignore_event = Unsafe.inject(wrap_callback(() => ()));
  let events = [
    ("stopPropagation", ignore_event),
    ("preventDefault", ignore_event),
  ];
  Option.iter(button, ~f=b =>
    H.trigger(b, ~event_name="onpointerdown", ~extra_fields=events)
  );
  check_frame("menu action");
  sent := [];
  H.trigger(
    view,
    ~event_name="onkeydown",
    ~extra_fields=[
      ("key", Unsafe.inject(string("Enter"))),
      ("code", Unsafe.inject(string("Enter"))),
      ("ctrlKey", Unsafe.inject(_false)),
      ("altKey", Unsafe.inject(_false)),
      ("metaKey", Unsafe.inject(_false)),
      ("shiftKey", Unsafe.inject(_false)),
      ...events,
    ],
  );
  check_frame("Enter action");
};

let check_menu =
    (~syntax: CachedSyntax.t, ~info_map, sample: Sample.t, expected) => {
  let id = sample.syntax_id;
  let data =
    Web.RefractorView.mk_data(
      ~refractors=Id.Map.singleton(id, Refractors.mk_entry(Probe)),
      ~syntax,
      ~indicated=None,
      ~statics=info_map,
      ~dynamics=Id.Map.singleton(id, [sample]),
      ~sample_focus=Sample.Focus.init,
      ~editor_active=true,
      (),
    );
  let info = List.hd_exn(data).info;
  check_step_controls(info, sample, expected);
};

/* The body button must dispatch a move to the definition, never back to the call. */
let check_breadcrumb = (~measured, ~info_map, refractors, expected) => {
  let target = ref(None);
  let globals = Test_LineNumbers.globals(~line_numbers=false);
  let bar =
    Web.SampleFocusBar.view(
      ~measured,
      ~globals={
        ...globals,
        inject_global: a => {
          switch (a) {
          | ActiveEditor(Move(Goal(TileId(id)))) => target := Some(id)
          /* Only a tile move can satisfy the destination assertion. Ignore unrelated UI effects. */
          | _ => ()
          };
          Ui_effect.Ignore;
        },
      },
      ~refractors,
      ~info_map,
      ~indicated_id=None,
    );
  let button =
    H.unsafe_convert_exn(bar) |> H.select_first(~selector=".breadcrumb-body");
  check(
    bool,
    "body button",
    Option.is_some(expected),
    Option.is_some(button),
  );
  let scheduled = FocusEffect.scheduled^;
  Exn.protect(
    ~finally=() => FocusEffect.scheduled := scheduled,
    ~f=
      () =>
        Option.iter(button, ~f=b =>
          H.trigger(~event_name="onpointerdown", b)
        ),
  );
  check(
    bool,
    "breadcrumb destination",
    true,
    Option.equal(Id.equal, expected, target^),
  );
};

/* Stepping into a sample enters its frame and puts the caret on its first parameter. */
let check_step =
    (~syntax: CachedSyntax.t, ~info_map, zipper, frame, jump, body) => {
  let statics = {
    ...CachedStatics.empty,
    info_map,
  };
  let step = z => ProbePerform.go(~statics, ~syntax, StepInto([], frame), z);
  let scheduled = FocusEffect.scheduled^;
  Exn.protect(
    ~finally=() => FocusEffect.scheduled := scheduled,
    ~f=
      () => {
        let z = step(zipper);
        let point = Zipper.Caret.point(syntax.measured);
        switch (jump) {
        | None =>
          let again = step(z);
          check(
            bool,
            "no new frame",
            true,
            List.is_empty(again.refractors.sample_focus.call_stack),
          );
          check(
            bool,
            "caret unchanged",
            true,
            point(zipper) == point(again),
          );
          check_breadcrumb(
            ~measured=syntax.measured,
            ~info_map,
            again.refractors,
            None,
          );
        | Some(id) =>
          check(
            recorded_stack,
            "stepped into this call",
            [frame],
            z.refractors.sample_focus.call_stack,
          );
          /* These recordings all identify a literal. Its parameter
             must receive a probe as well as the caret. */
          Option.iter(frame.fn_def_id, ~f=_ =>
            check(
              bool,
              "parameter probed",
              true,
              Id.Map.mem(z.refractors.multis.ids, id),
            )
          );
          let expected = Move.jump_to_tile(zipper, id) |> Option.value_exn;
          check(
            bool,
            "caret destination",
            true,
            point(expected) == point(z),
          );
          check_breadcrumb(
            ~measured=syntax.measured,
            ~info_map,
            z.refractors,
            body,
          );
        };
      },
  );
};

/* Regression: sugar defs resolved to "<no body>" because Pat.bindings
   dropped the function name. */
let step_into_resolution =
    (
      ~destination,
      ~written,
      ~recorded,
      ~reachable,
      ~fn: string,
      program: string,
    )
    : (string, list(string)) => {
  let zipper =
    switch (Parser.to_zipper(~root=Exp, program)) {
    | Some(z) => z
    | None => fail("parse: " ++ program)
    };
  let root_segment = Zipper.unselect_and_zip(zipper);
  let MakeTerm.{ term, _ } = MakeTerm.go(root_segment);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let syntax =
    CachedSyntax.mk(
      ~show_implicit_quantifiers=true,
      ~info_map,
      ~dyn_map=Id.Map.empty,
      zipper,
    );
  let render = id =>
    switch (TermData.segment(id, syntax.term_data)) {
    | Some(seg) => Printer.of_segment(~holes=" ", seg)
    | None => "<not-in-syntax>"
    };
  let id =
    Id.Map.to_alist(info_map)
    |> List.find_map(~f=((_, info)) =>
         Option.equal(String.equal, Some(fn), Sample.Focus.call_name(info))
           ? Sample.Focus.cur_var_ap(info) : None
       )
    |> Option.value_exn;
  let fn_def_id =
    Option.map(recorded, ~f=source =>
      Id.Map.keys(info_map)
      |> List.find_exn(~f=id => String.equal(render(id), source))
    );
  let frame = {
    ...Test_SampleSelection.frame(~name=Option.map(recorded, ~f=_ => fn), id),
    fn_def_id,
  };
  let sample = {
    ...Test_SampleSelection.mk_sample([]),
    syntax_id: id,
    frame: Option.map(recorded, ~f=_ => frame),
  };
  let static_id =
    ProbeTargets.static_callee_body_id(
      info_map,
      Id.Map.find_exn(info_map, id),
    );
  let body = Option.first_some(static_id, fn_def_id);
  let offered = reachable && Option.is_some(body);
  check_menu(~syntax, ~info_map, sample, Option.some_if(offered, frame));
  switch (body) {
  | None =>
    check_step(~syntax, ~info_map, zipper, frame, None, None);
    ("<no body>", []);
  | Some(body_id) =>
    /* Find the expected parameter by its written text, independently of
       the anchors chosen by probe expansion and navigation. */
    let pattern = source =>
      Id.Map.keys(info_map)
      |> List.find_exn(~f=id =>
           Option.is_some(Statics.Map.lookup_pat(id, info_map))
           && String.equal(render(id), source)
         );
    let button = Option.value_map(destination, ~default=body_id, ~f=pattern);
    /* Selecting a sample already shows its breadcrumb, before Step Into.
       A fresh recording must also replace an id-only preview. */
    Option.iter(
      sample.frame,
      ~f=_ => {
        let select = (z, sample) =>
          SampleFocusPerform.capture(
            z,
            Sample.capture_of_sample(sample),
            Some(id),
          );
        let preview =
          select(
            zipper,
            {
              ...sample,
              frame: None,
            },
          );
        List.iter(
          [zipper, preview],
          ~f=z => {
            let focused = select(z, sample);
            check_breadcrumb(
              ~measured=syntax.measured,
              ~info_map,
              focused.refractors,
              Option.some_if(reachable, button),
            );
          },
        );
      },
    );
    let jump =
      Option.value_map(List.hd(written), ~default=button, ~f=pattern);
    check_step(
      ~syntax,
      ~info_map,
      zipper,
      frame,
      Option.some_if(reachable, jump),
      Option.some_if(reachable, button),
    );
    let params = ProbeTargets.function_sugar_param_anchors(info_map, body_id);
    (render(body_id), List.map(params, ~f=render));
  };
};

let step_into =
    (
      ~destination=None,
      ~written=[],
      ~recorded=None,
      ~reachable=true,
      ~name,
      ~fn,
      ~program,
      ~body,
      (),
    ) =>
  test_case(
    name,
    `Quick,
    () => {
      let (b, p) =
        step_into_resolution(
          ~destination,
          ~written,
          ~recorded,
          ~reachable,
          ~fn,
          program,
        );
      check(testable(Fmt.string, String.equal), "body", body, b);
      check(list(string), "written parameters", written, p);
    },
  );

/* For a binding that selects a function, both navigation actions must
   reach the recorded parameter through every call-head wrapper. */
let recorded_calls =
  List.concat_map(
    [
      ("let f = fun y -> y in let g = f", "g", "f", "fun y -> y"),
      (
        "let (f, g) = (fun x -> x, fun y -> y)",
        "g",
        "(fun x -> x, fun y -> y)",
        "fun y -> y",
      ),
      (
        "let make(x) = fun y -> x + y in let g = make(1)",
        "g",
        "make(1)",
        "fun y -> x + y",
      ),
      (
        "let make = fun x -> fun y -> x + y in let g = make(1)",
        "g",
        "make(1)",
        "fun y -> x + y",
      ),
      (
        "module M = { let g = if true then (fun y -> y) else (fun x -> x) }",
        "M.g",
        "if true then (fun y -> y) else (fun x -> x)",
        "fun y -> y",
      ),
    ],
    ~f=((binding, name, body, recorded)) =>
    List.map(
      [name, "(" ++ name ++ ")", "^^fold(" ++ name ++ ")"],
      ~f=head => {
        let program = binding ++ " in " ++ head ++ "(2)";
        step_into(
          ~name="recorded parameter in " ++ program,
          ~fn="g",
          ~program,
          ~recorded=Some(recorded),
          ~body,
          ~destination=Some("y"),
          (),
        );
      },
    )
  );

let no_definition = (~name, ~program, ~recording, ()) =>
  test_case(
    name,
    `Quick,
    () => {
      open Test_Evaluator_ProbeFocus;
      let ed = load(program);
      let id = probe_on_row(ed, 1);
      let sample =
        List.find_exn(samples_of(ed, id), ~f=s => s.origin == Probe);
      let sample =
        switch (recording) {
        | `BeforeEval => {
            ...sample,
            frame: None,
          }
        | `Unreachable
        | `NoDefinition => sample
        };
      let frame = CallStack.frame_at(id, sample.frame);
      check(
        bool,
        "recorded definition",
        recording == `Unreachable,
        Option.is_some(frame.fn_def_id),
      );
      let { syntax, info_map, z, _ } = ed;
      check_menu(~syntax, ~info_map, sample, None);
      let selected =
        SampleFocusPerform.capture(
          z,
          Sample.capture_of_sample(sample),
          ap_id_of(ed, id),
        );
      check_breadcrumb(
        ~measured=syntax.measured,
        ~info_map,
        selected.refractors,
        None,
      );
      check_step(~syntax, ~info_map, z, frame, None, None);
    },
  );

let nullary_call = (~name, ~program, ~row) =>
  test_case(
    name,
    `Quick,
    () => {
      open Test_Evaluator_ProbeFocus;
      let ed = load(program);
      let id = probe_on_row(ed, row);
      let sample = List.hd_exn(samples_of(ed, id));
      let frame = Option.value_exn(sample.frame);
      let { syntax, info_map, z, _ } = ed;
      check_menu(~syntax, ~info_map, sample, Some(frame));
      let selected = click(ed, z, row, 0);
      let body = probe_on_row(ed, 0);
      check_breadcrumb(
        ~measured=syntax.measured,
        ~info_map,
        selected.refractors,
        Some(body),
      );
      let scheduled = FocusEffect.scheduled^;
      let stepped =
        Exn.protect(
          ~finally=() => FocusEffect.scheduled := scheduled,
          ~f=
            () =>
              ProbePerform.go(
                ~statics={
                  ...CachedStatics.empty,
                  info_map,
                },
                ~syntax,
                StepInto([], frame),
                z,
              ),
        );
      let point = Zipper.Caret.point(syntax.measured, stepped);
      check(int, "definition row", 0, point.row);
      let indicated = Indicated.for_decoration(stepped) |> Option.value_exn;
      check(
        string,
        "empty argument",
        "()",
        Test_Indication.piece_to_string(indicated.piece),
      );
      /* These calls consume the last group. Earlier groups can also
         read () on the same line. */
      check(
        int,
        "position of the called parameter",
        String.substr_index_exn(program, ~pattern="() ="),
        Measured.find_p(indicated.piece, syntax.measured).origin.col,
      );
    },
  );

let recorded_nullary_calls =
  List.map(
    ["", "()", "()()"],
    ~f=applied => {
      let alias = "let g = f" ++ applied;
      nullary_call(
        ~name=alias ++ " leaves the final empty parameter for g",
        ~program="let f" ++ applied ++ "() = 42 in\n" ++ alias ++ " in\n(g)()",
        ~row=2,
      );
    },
  );

let step_into_tests = [
  nullary_call(
    ~name="a call with no arguments enters the written parentheses",
    ~program="let f() = 42 in\n(f)()",
    ~row=1,
  ),
  nullary_call(
    ~name="a module alias enters the original empty parameter",
    ~program="module M = { let f() = 42;\nlet g = f } in\n(M.g)()",
    ~row=2,
  ),
  no_definition(
    ~name="a recording cannot enter an empty parameter inside a fold",
    ~program="module M = ^^fold({ let f() = 42; let g = f }) in\n(M.g)()",
    ~recording=`Unreachable,
    (),
  ),
  no_definition(
    ~name="a folded function cannot borrow its creator's empty parameter",
    ~program="let f() = ^^fold(fun y -> y) in let g = f() in\n(g)(42)",
    ~recording=`Unreachable,
    (),
  ),
  no_definition(
    ~recording=`NoDefinition,
    ~name="an unresolved conditional has no function to enter",
    ~program="let g = if ? then (fun x -> x) else (fun y -> y) in\n(g)(1)",
    (),
  ),
  no_definition(
    ~recording=`NoDefinition,
    ~name="a builtin alias without a definition has no local body",
    ~program="let g = print in\n(g)(1)",
    (),
  ),
  no_definition(
    ~name="a module alias before evaluation has no recorded target",
    ~program="module M = { let f = fun x -> x; let g = f } in\nM.g(1)",
    ~recording=`BeforeEval,
    (),
  ),
  no_definition(
    ~name="a wrapped alias cannot enter a recorded library body",
    ~program="let g = map in\n(g)([1], fun x -> x)",
    ~recording=`Unreachable,
    (),
  ),
  step_into(
    ~name="the call returning a literal enters its own written parameter",
    ~fn="make",
    ~program="let make(x) = fun y -> x + y in make(1)",
    ~body="fun y -> x + y",
    ~written=["x"],
    (),
  ),
  step_into(
    ~name="a module alias with a recorded literal",
    ~fn="g",
    ~program="module M = { let f = fun x -> x + 1; let g = f } in M.g(1)",
    ~recorded=Some("fun x -> x + 1"),
    ~body="f",
    ~destination=Some("x"),
    (),
  ),
  step_into(
    ~name="the definition is hidden inside a folded module",
    ~fn="f",
    ~program="module M = ^^fold({ let f(x) = x }) in M.f(1)",
    ~body="x",
    ~written=["x"],
    ~reachable=false,
    (),
  ),
  step_into(
    ~name="a parameter shadows a builtin",
    ~fn="map",
    ~program="let f = fun x -> x in (fun map -> (map)(1))(f)",
    ~body="fun x -> x",
    ~destination=Some("x"),
    ~recorded=Some("fun x -> x"),
    (),
  ),
  step_into(
    ~name="the recording identifies a higher-order call",
    ~fn="g",
    ~program="let f = fun x -> x in (fun g -> (g)(1))(f)",
    ~body="fun x -> x",
    ~destination=Some("x"),
    ~recorded=Some("fun x -> x"),
    (),
  ),
  step_into(
    ~name="a call through a module before evaluation",
    ~fn="f",
    ~program="module M = { let f = fun x -> x } in M.f(1)",
    ~body="fun x -> x",
    ~destination=Some("x"),
    (),
  ),
  step_into(
    ~name="a nested member through parens",
    ~fn="f",
    ~program="module M = { module N = { let f(x) = x + 2 } } in (M.N.f)(1)",
    ~body="x + 2",
    ~written=["x"],
    (),
  ),
  step_into(
    ~name="a folded member does not resolve to a same-named local",
    ~fn="f",
    ~program=
      "let f = fun y -> 0 in module M = { let f = fun x -> x } in ^^fold(M.f)(1)",
    ~body="fun x -> x",
    ~destination=Some("x"),
    (),
  ),
  step_into(
    ~name="a builtin is not a static jump target",
    ~fn="map",
    ~program="(map)(1)",
    ~body="<no body>",
    (),
  ),
  step_into(
    ~name="no static body for an unbound name",
    ~fn="missing",
    ~program="(missing)(1)",
    ~body="<no body>",
    (),
  ),
  step_into(
    ~name="a parameter needs a recorded frame",
    ~fn="f",
    ~program="fun f -> f(1)",
    ~body="<no body>",
    (),
  ),
  step_into(
    ~name="a module call resolves the definition through a short header",
    ~fn="f",
    ~program="module f(x: Int) = x + 1 in f(2)",
    ~body="x + 1",
    ~written=["x: Int"],
    (),
  ),
  step_into(
    ~name="a call in a module resolves the definition and parameter",
    ~fn="f",
    ~program="{ let f(x) = x + 1; let y = f(2) }",
    ~body="x + 1",
    ~written=["x"],
    (),
  ),
  step_into(
    ~name="sugar: resolves body + params",
    ~fn="f",
    ~program="let f(x: Int, y: Int): Int = x + y in f(1, 2)",
    ~body="x + y",
    ~written=["x: Int, y: Int"],
    (),
  ),
  step_into(
    ~name="sugar no return type: resolves body + param",
    ~fn="f",
    ~program="let f(x: Int) = x + 1 in f(2)",
    ~body="x + 1",
    ~written=["x: Int"],
    (),
  ),
  step_into(
    ~name="curried sugar: resolves body + every param group",
    ~fn="f",
    ~program="let f(x: Int)(y: Int): Int = x + y in f(1)(2)",
    ~body="x + y",
    ~written=["x: Int", "y: Int"],
    (),
  ),
  step_into(
    ~name="sugar: call nested under another let still resolves",
    ~fn="f",
    ~program="let f(x: Int): Int = x + 1 in let g = 5 in f(g)",
    ~body="x + 1",
    ~written=["x: Int"],
    (),
  ),
  step_into(
    ~name="fun literal: resolves Fun def body, no sugar param anchor",
    ~fn="f",
    ~program="let f = fun (x: Int, y: Int) -> x + y in f(1, 2)",
    ~body="fun (x: Int, y: Int) -> x + y",
    ~destination=Some("(x: Int, y: Int)"),
    (),
  ),
];

/* A visible literal keeps its parameter through any combination of
   head wrappers. Folding the literal hides that same parameter. */
let wrapped_definitions =
  List.concat_map(["M.f", "(M.f)", "^^fold(M.f)"], ~f=head =>
    List.map(
      [("", true), ("^^fold", false)],
      ~f=((wrapper, reachable)) => {
        let body = wrapper ++ "(fun x -> x + 1)";
        step_into(
          ~name=head ++ " bound to " ++ body,
          ~fn="f",
          ~program=
            "module M = { let f = " ++ body ++ " } in " ++ head ++ "(1)",
          ~body,
          ~reachable,
          ~destination=Some("x"),
          (),
        );
      },
    )
  );

let wrapped_calls =
  List.map(["(f)", "^^fold(f)", "(^^fold((f)))"], ~f=head =>
    step_into(
      ~name="no recorded frame for " ++ head,
      ~fn="f",
      ~program="let f = fun (a, b) -> a + b in " ++ head ++ "(1)",
      ~body="fun (a, b) -> a + b",
      ~destination=Some("(a, b)"),
      (),
    )
  );

/* Qualifying the call and wrapping its head preserve the destination
   of Step Into, even in the presence of another f. */
let visible_definition = ((modules, folds, sugar, n)) => {
  let rhs = "x + " ++ Int.to_string(n);
  let body = sugar ? rhs : "fun x -> " ++ rhs;
  let binding = (sugar ? "let f(x) = " : "let f = ") ++ body;
  let definition =
    List.fold_right(modules, ~init=binding, ~f=(name, inner) =>
      "module " ++ name ++ " = { " ++ inner ++ " }"
    );
  let path = String.concat(~sep=".", modules @ ["f"]);
  let head =
    List.fold(folds, ~init=path, ~f=(head, fold) =>
      (fold ? "^^fold(" : "(") ++ head ++ ")"
    );
  let program =
    "let f = fun y -> 0 in " ++ definition ++ " in " ++ head ++ "(1)";
  /* A parameter written after the name is listed. One under `fun` is
     where the step lands. */
  let (destination, written) = sugar ? (None, ["x"]) : (Some("x"), []);
  let target =
    step_into_resolution(
      ~destination,
      ~written,
      ~recorded=None,
      ~reachable=true,
      ~fn="f",
      program,
    );
  check(pair(string, list(string)), program, (body, written), target);
  true;
};

let visible_definitions = {
  let name =
    QCheck.make(
      ~print=Fn.id,
      MenhirParser.AST.gen_constructor_ident(~minimal_idents=true),
    );
  let chain = item => QCheck.list_size(QCheck.Gen.int_bound(3), item);
  QuickAndSlow.law(
    ~quick=3,
    ~count=100,
    "Step Into reaches the visible definition through paths and wrappers",
    QCheck.(quad(chain(name), chain(bool), bool, int_bound(9))),
    visible_definition,
  );
};

/* The syntax that each call in [program] records as the definition of what it
   calls, for all expressions probed. */
let called_definitions = (program: string): list(string) => {
  let zipper =
    switch (Parser.to_zipper(~root=Exp, program)) {
    | Some(z) => z
    | None => fail("parse: " ++ program)
    };
  let syntax = CachedSyntax.init(zipper);
  let MakeTerm.{ term, _ } = MakeTerm.from_zip_for_sem(zipper, ~root=Exp);
  let (info_map, elaborated) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let targets =
    Id.Map.filter_mapi(info_map, ~f=(~key as id, ~data as info) =>
      switch (info) {
      | InfoExp(_) =>
        Some(Sample.{ refs: Statics.Map.refs_in(info_map, id) })
      | InfoPat(_)
      | InfoTyp(_)
      | InfoTPat(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoLabel(_)
      | InfoHyp(_)
      | InfoMPat(_)
      | InfoDrv(_)
      | Secondary(_) => None
      }
    );
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=EvalInfo.of_targets(targets),
      ~env=Builtins.env_init,
      elaborated,
    );
  let ids =
    Id.Map.fold(
      EvaluatorState.get_probes(state),
      ~init=[],
      ~f=(~key as _, ~data as samples, ids) =>
      List.concat_map(samples, ~f=(sample: Sample.t) =>
        List.filter_map(sample.call_stack, ~f=(frame: CallStack.frame) =>
          frame.fn_def_id
        )
      )
      @ ids
    );
  List.map(ids, ~f=id =>
    switch (TermData.segment(id, syntax.term_data)) {
    | Some(seg) => Printer.of_segment(~holes="?", seg)
    | None => "nowhere"
    }
  )
  |> List.dedup_and_sort(~compare=String.compare);
};

let called_definition = (~name, ~program, ~definitions) =>
  test_case(name, `Quick, () =>
    check(list(string), program, definitions, called_definitions(program))
  );

let called_definition_tests = [
  called_definition(
    ~name="a value that is quantified implicitly",
    ~program="let xs : [a] = [] in xs@<Int>",
    ~definitions=["[]"],
  ),
  called_definition(
    ~name="a function that is quantified implicitly",
    ~program="let id : a -> a = fun x -> x in id@<Int>(1)",
    ~definitions=["fun x -> x"],
  ),
  called_definition(
    ~name="a recursive function that is quantified implicitly",
    ~program=
      "let last : [a] -> Int = fun x -> case x | [] => 0 | h :: t => last@<a>(t) end in last@<Int>([1])",
    ~definitions=["fun x -> case x | [] => 0 | h :: t => last@<a>(t) end"],
  ),
  called_definition(
    ~name="a written typfun and what is in it",
    ~program="let id = typfun a -> fun (x : a) -> x in id@<Int>(1)",
    ~definitions=["fun (x : a) -> x", "typfun a -> fun (x : a) -> x"],
  ),
];

/* "All" mode: one root multiprobe expands to a probe per source row across
 * the whole program. Unlike Test_MultiProbe, which narrows via
 * target_subterm_ids (covering only the first definition). */
let all_probed_strs = (program: string): list(string) => {
  let zipper =
    switch (Parser.to_zipper(~root=Exp, program)) {
    | Some(z) => z
    | None => fail("parse: " ++ program)
    };
  let root_segment = Zipper.unselect_and_zip(zipper);
  let MakeTerm.{ term, _ } = MakeTerm.go(root_segment);
  let (info_map, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  let syntax =
    CachedSyntax.mk(
      ~show_implicit_quantifiers=true,
      ~info_map,
      ~dyn_map=Id.Map.empty,
      zipper,
    );
  switch (AutoProbePerform.program_root_id(syntax)) {
  | None => []
  | Some(root_id) =>
    ProbeTargets.ids_from_term(~syntax, ~info_map, root_id)
    |> List.filter_map(~f=id =>
         switch (TermData.segment(id, syntax.term_data)) {
         | Some(seg) => Some(Printer.of_segment(~holes=" ", seg))
         | None => None
         }
       )
  };
};

let all = (~name, ~input, ~probed: list(string)) =>
  test_case(name, `Quick, () =>
    check(list(string), name, probed, all_probed_strs(input))
  );

let all_mode_tests = [
  all(
    ~name="let-chain: one probe per definition + final body",
    ~input="let x = 1 in\nlet y = x + 2 in\nx + y",
    ~probed=["1", "x + 2", "x + y"],
  ),
  all(
    ~name="sequence: each component, function body not the fun value",
    ~input="let f = fun x -> x + 1 in\nf(1);\nf(2)",
    ~probed=["x + 1", "f(1)", "f(2)"],
  ),
  all(
    ~name="a function that is quantified implicitly: its body, too",
    ~input="let f = fun (x : a) -> x in\nlet g : a -> a = fun x -> x in\n1",
    ~probed=["x", "x", "1"],
  ),
  all(
    ~name="a function with a written typfun: its body, too",
    ~input="let f = typfun a -> fun (x : a) -> x in\n1",
    ~probed=["x", "1"],
  ),
  all(
    ~name="bare expression: single probe on the whole expression",
    ~input="1 + 2",
    ~probed=["1 + 2"],
  ),
  all(
    ~name="multi-line def: header pattern, def value, final body",
    ~input="let n =\n  1 + 2 in\nn",
    ~probed=["n", "1 + 2", "n"],
  ),
];

/* What the cell samples with probe_all on (CachedStatics.targets) */
let probe_all_settings = probe_all => {
  let base = Web.Settings.Model.init;
  {
    ...base,
    core: {
      ...base.core,
      probe_all,
    },
  };
};

let calculate_cell =
    (~probe_all=true, ~is_edited, ~statics_mode=Web.StaticsMode.Normal, cell) =>
  Web.CellEditor.Update.calculate(
    ~settings=probe_all_settings(probe_all).core,
    ~is_edited,
    ~statics_mode,
    ~queue_worker=None,
    ~stitch=Fn.id,
    cell,
  );

let cell_of = (input: string): Web.CellEditor.Model.t =>
  Test_Indication.(mk(input) |> perform(Zipper.init()))
  |> Editor.Model.mk(~root=Exp)
  |> Web.CellEditor.Model.mk;

let targets_of = (cell: Web.CellEditor.Model.t): Sample.targets =>
  cell.editor.statics.targets;

let fresh_targets = (~probe_all, cell: Web.CellEditor.Model.t): Sample.targets =>
  CachedStatics.init(
    ~settings=probe_all_settings(probe_all).core,
    ~is_dynamic_term=false,
    ~stitch=Fn.id,
    ~root=Exp,
    cell.editor.editor.state.zipper,
  ).
    targets;

let check_targets = (name, expected, actual) =>
  check(
    bool,
    name,
    true,
    Id.Map.equal(Sample.equal_capture_spec, expected, actual),
  );

let perform_cell = (~probe_all=true, a: Action.t, cell) =>
  Web.CellEditor.Update.update(
    ~settings=probe_all_settings(probe_all),
    MainEditor(Perform(a)),
    cell,
  ).
    model;

/* INPUT analyzed, then KEYS typed before the pause that statics waits for */
let typed_and_waiting = (~probe_all=true, input: string, keys: list(string)) => {
  let loaded = cell_of(input) |> calculate_cell(~probe_all, ~is_edited=true);
  let waiting =
    List.fold(keys, ~init=loaded, ~f=(cell, key) =>
      cell
      |> perform_cell(~probe_all, Insert(key))
      |> calculate_cell(~probe_all, ~is_edited=true, ~statics_mode=Defer)
    );
  (loaded, waiting);
};

/* ⌘E on a term typed since statics last ran: statics catches up first, or
   nothing is known of the term and no probe is placed. A caret move still
   waits. */
let probe_on_new_term = (~probe_all, ()) => {
  let (_, waiting) =
    typed_and_waiting(~probe_all, "let x = 1 in x¦", ["+", "3"]);
  let step = (a, cell) =>
    cell
    |> perform_cell(~probe_all, a)
    |> calculate_cell(
         ~probe_all,
         ~is_edited=Action.is_edit(a),
         ~statics_mode=Defer,
       );
  let moved =
    waiting
    |> step(Move(Local(Left, ByChar)))
    |> step(Move(Local(Right, ByChar)));
  check(
    bool,
    "a caret move does not run statics",
    true,
    phys_equal(
      waiting.editor.statics.info_map,
      moved.editor.statics.info_map,
    ),
  );
  let probed = step(Probe(ToggleManual), moved);
  check(
    int,
    "a probe was placed",
    1,
    List.length(probed.editor.editor.state.zipper.refractors.manuals),
  );
};

/* What the context menu shows */
let menu_view = (~inject_menu, cell: Web.CellEditor.Model.t) => {
  let { editor, statics, context_menu, _ }: Web.CodeWithStatics.Model.t =
    cell.editor;
  Web.ContextMenu.view(
    ~inject=_ => Virtual_dom.Vdom.Effect.Ignore,
    ~inject_menu,
    ~syntax=editor.syntax,
    ~info_map=statics.info_map,
    ~elaborated=statics.elaborated,
    ~font_metrics=Web.FontMetrics.init,
    ~model=context_menu,
    editor.state.zipper,
  );
};

let menu_text = cell =>
  menu_view(~inject_menu=_ => Virtual_dom.Vdom.Effect.Ignore, cell)
  |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn
  |> Virtual_dom_test_helpers.Node_helpers.inner_text;

let toggle_menu = (~probe_all, cell) =>
  Web.CellEditor.Update.update(
    ~settings=probe_all_settings(probe_all),
    MainEditor(ContextMenu(Toggle)),
    cell,
  ).
    model;

/* The right click toggles the menu. Opened on a term typed since statics
   last ran, it offers what it would after the pause. */
let menu_on_new_term = (~probe_all, ()) => {
  let (_, waiting) =
    typed_and_waiting(~probe_all, "let x = 1 in x¦", ["+", "3"]);
  let toggle = toggle_menu(~probe_all);
  let after_pause =
    waiting
    |> calculate_cell(~probe_all, ~is_edited=false, ~statics_mode=Force)
    |> toggle
    |> menu_text;
  check(
    bool,
    "there is a probe to add",
    true,
    String.is_substring(after_pause, ~substring="Add probe"),
  );
  let opened = toggle(waiting);
  check(string, "the same within it", after_pause, menu_text(opened));
  let closed = toggle(opened);
  check(
    bool,
    "toggled again, closed",
    false,
    Web.CodeWithStatics.Model.context_menu_is_open(closed.editor),
  );
};

let pause_tests = [
  test_case(
    "a probe on a term typed before the pause",
    `Quick,
    probe_on_new_term(~probe_all=false),
  ),
  test_case(
    "the same with probe_all on",
    `Quick,
    probe_on_new_term(~probe_all=true),
  ),
  test_case(
    "the context menu on a term typed before the pause",
    `Quick,
    menu_on_new_term(~probe_all=false),
  ),
  test_case(
    "the same menu with probe_all on",
    `Quick,
    menu_on_new_term(~probe_all=true),
  ),
];

let probe_all_tests = [
  test_case(
    "new code is a target after the pause in typing",
    `Quick,
    () => {
      let (loaded, waiting) =
        typed_and_waiting("let x = 1 in x¦", ["+", "3"]);
      check_targets(
        "the same while statics waits",
        targets_of(loaded),
        targets_of(waiting),
      );
      let refreshed =
        calculate_cell(~is_edited=false, ~statics_mode=Force, waiting);
      check(
        bool,
        "more after the pause",
        true,
        Id.Map.length(targets_of(refreshed))
        > Id.Map.length(targets_of(loaded)),
      );
      check_targets(
        "all of the new program",
        fresh_targets(~probe_all=true, refreshed),
        targets_of(refreshed),
      );
    },
  ),
  test_case(
    "a probe placed before the pause does not wait for it",
    `Quick,
    () => {
      let (_, waiting) = typed_and_waiting("let x = 1¦ in x", ["2"]);
      let probed =
        waiting
        |> perform_cell(Probe(ToggleManual))
        |> calculate_cell(~is_edited=true, ~statics_mode=Defer);
      check(
        int,
        "a probe was placed",
        1,
        Id.Map.length(probed.editor.statics.probe_ids),
      );
      check(
        bool,
        "statics ran for it",
        false,
        phys_equal(
          waiting.editor.statics.info_map,
          probed.editor.statics.info_map,
        ),
      );
    },
  ),
  test_case(
    "switching probe_all changes the targets without an edit",
    `Quick,
    () => {
      let off =
        cell_of("let x = 1 in x + 2¦")
        |> calculate_cell(~probe_all=false, ~is_edited=true);
      check(int, "none when off", 0, Id.Map.length(targets_of(off)));
      let on = calculate_cell(~is_edited=false, off);
      check_targets(
        "every term when on",
        fresh_targets(~probe_all=true, on),
        targets_of(on),
      );
      let off = calculate_cell(~probe_all=false, ~is_edited=false, on);
      check(int, "none when off again", 0, Id.Map.length(targets_of(off)));
    },
  ),
];

/* CodeWithStatics records the first pass before cleanup can change the
   probe set and legitimately trigger a second statics calculation. */
let after_edit = (z, edit) => {
  let settings = probe_all_settings(true).core;
  let statics =
    CachedStatics.init(
      ~settings,
      ~is_dynamic_term=false,
      ~stitch=Fn.id,
      ~root=Exp,
      z,
    );
  let cell = Web.CellEditor.Model.mk(Editor.Model.mk(z, ~root=Exp));
  let cell =
    perform_cell(
      edit,
      {
        ...cell,
        editor: {
          ...cell.editor,
          statics,
        },
      },
    );
  module Metrics = Web.PerfMetrics;
  let saved = Metrics.history^;
  Fun.protect(
    ~finally=
      () => {
        Metrics.sync(~enabled=false);
        Metrics.history := saved;
      },
    () => {
      Metrics.sync(~enabled=true);
      let editor =
        Metrics.time_frame(() =>
          Web.CodeEditable.Update.calculate(
            ~settings,
            ~is_edited=true,
            ~statics_mode=Defer,
            ~stitch=Fn.id,
            ~dynamics=Dynamics.Map.empty,
            ~is_dynamic_term=false,
            cell.editor,
          )
        );
      check(
        option(string),
        "first statics pass",
        Some("Deferred"),
        Option.map(
          List.hd_exn(Metrics.history^).statics_outcome,
          ~f=Metrics.show_statics_outcome,
        ),
      );
      editor.editor.state.zipper;
    },
  );
};

let check_fold_roundtrip = (z: Zipper.t) => {
  let (id, entry) = List.hd_exn(z.refractors.manuals);
  let step = (z, edit) => {
    let z = after_edit(Test_Editing.perform(z, [Select(All)]), edit);
    check(
      bool,
      "same probe",
      true,
      Refractors.RefractorList.equal([(id, entry)], z.refractors.manuals),
    );
    z;
  };
  let folded = step(z, Test_Editing.fold);
  check(bool, "folded", true, Test_Editing.has_fold(folded));
  let unfolded = step(folded, Project(RemoveIndicated));
  check(bool, "unfolded", false, Test_Editing.has_fold(unfolded));
};

/* A comment has a measured position but no term. A saved probe on that
   piece still belongs to the program. */
let measured_probe = () => {
  let z = Test_Editing.parse_zipper("1 + # comment # 2¦");
  let comment =
    List.find_exn(
      Zipper.unselect_and_zip(z),
      ~f=
        fun
        | Secondary(w) => Haz3lcore.Secondary.is_comment(w)
        | Tile(_)
        | Grout(_)
        | Projector(_) => false,
    );
  let id = Piece.id(comment);
  let z = Zipper.add_manual(id, Probe, z);
  let syntax = CachedSyntax.init(z);
  check(
    bool,
    "measured",
    true,
    Option.is_some(Measured.find_opt_by_id(id, syntax.measured)),
  );
  check(bool, "no term", false, Id.Map.mem(syntax.term_data, id));
  let z = ProbePerform.remove_colliding_probes(~syntax, z);
  check(bool, "probe still present", true, Zipper.has_manual(z, id));
  check_fold_roundtrip(z);
};

/* The probe inside a fold has no row but still has its original target. */
let folded_probe = () => {
  let z =
    PersistentZipper.parse_text(~source="fold", ~root=Exp, "^^probe(1) + 2")
    |> Option.value_exn;
  check_fold_roundtrip(z);
};

/* Deleting a target removes its probe even while statics waits for a pause. */
let deleted_probes = (name, code, count, select, edit, expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let loaded =
        PersistentZipper.parse_text(~source=name, ~root=Exp, code)
        |> Option.value_exn;
      let selected = Test_Editing.perform(loaded, [select]);
      check(
        int,
        "placed before edit",
        count,
        List.length(selected.refractors.manuals),
      );
      let z = after_edit(selected, edit);
      check(
        string,
        "remaining code",
        expected,
        Printer.of_segment(
          ~holes="",
          ~refractors=[],
          Zipper.unselect_and_zip(z),
        ),
      );
      check(int, "remaining probes", 0, List.length(z.refractors.manuals));
    },
  );

/* A pending request can lose just one of its targets before samples arrive. */
let pending_after_cut = line => {
  let z =
    PersistentZipper.parse_text(
      ~source="pending",
      ~root=Exp,
      "let x = ^^probe(1) in\n^^probe(3)",
    )
    |> Option.value_exn;
  let ids = List.map(z.refractors.manuals, ~f=fst);
  check(int, "two pending probes", 2, List.length(ids));
  let selected =
    Test_Editing.perform(ProbePerform.set_pending_probe(ids, z), [line]);
  let z = Test_Editing.perform(selected, [Cut]);
  let z =
    ProbeFocus.editor_effects(
      ~is_edited=true,
      ~syntax=CachedSyntax.init(z),
      ~info_map=Statics.Map.empty,
      ~dynamics=Dynamics.Map.empty,
      z,
    );
  let live = Piece.id(List.last_exn(Zipper.unselect_and_zip(z)));
  check(bool, "surviving probe", true, Zipper.has_manual(z, live));
  check(
    option(list(string)),
    "only the surviving probe is pending",
    Some([Id.show(live)]),
    Option.map(z.refractors.pending_probe_cursor, ~f=List.map(~f=Id.show)),
  );
};

/* Caret autoprobe must not keep a deleted definition id in autoprobe_target
   when statics is deferred after deleting the definition body. */
let caret_autoprobe_deleted_deferred = () => {
  let at = (row, col) => Util.Point.mk(~row, ~col);
  let settings = probe_all_settings(false).core;
  let z =
    Test_Indication.(mk("let x = ¦1 + 2 in\n3") |> perform(Zipper.init()));
  let editor =
    Web.CodeEditable.Model.mk(Editor.Model.mk(z, ~root=Exp))
    |> Web.CodeEditable.Update.calculate(
         ~settings,
         ~autoprobe_mode=AutoProbe.Caret,
         ~is_edited=true,
         ~statics_mode=Normal,
         ~stitch=Fn.id,
         ~dynamics=Dynamics.Map.empty,
         ~is_dynamic_term=false,
       );
  check(
    int,
    "autoprobe target placed",
    1,
    List.length(editor.editor.state.zipper.refractors.autoprobe_target),
  );
  let cell: Web.CellEditor.Model.t = {
    editor,
    result: Web.EvalResult.Model.init,
  };
  let cell =
    cell
    |> perform_cell(
         ~probe_all=false,
         Select(PointToPoint((at(0, 8), at(0, 13)))),
       )
    |> perform_cell(~probe_all=false, Destruct(Local(Left, ByChar)));
  let after =
    Web.CodeEditable.Update.calculate(
      ~settings,
      ~autoprobe_mode=AutoProbe.Caret,
      ~is_edited=true,
      ~statics_mode=Defer,
      ~stitch=Fn.id,
      ~dynamics=Dynamics.Map.empty,
      ~is_dynamic_term=false,
      cell.editor,
    );
  let r = after.editor.state.zipper.refractors;
  let live_ids =
    Segment.IDs.all(Zipper.unselect_and_zip(after.editor.state.zipper));
  let dead =
    List.filter(r.autoprobe_target, ~f=id =>
      !List.mem(live_ids, id, ~equal=Id.equal)
    );
  check(int, "no dead autoprobe_target", 0, List.length(dead));
  check(int, "no multis.ids", 0, Id.Map.length(r.multis.ids));
};

let deletion_tests = {
  let at = (row, col) => Util.Point.mk(~row, ~col);
  let line = Action.Select(PointToPoint((at(0, 0), at(1, 0))));
  let backspace = Action.Destruct(Local(Left, ByChar));
  [
    test_case(
      "caret autoprobe drops deleted target during deferred statics",
      `Quick,
      caret_autoprobe_deleted_deferred,
    ),
    test_case("cut one of two pending targets", `Quick, () =>
      pending_after_cut(line)
    ),
    test_case("a measured piece survives", `Quick, measured_probe),
    test_case("a folded probe survives", `Quick, folded_probe),
    deleted_probes(
      "delete a probed line",
      "let x = ^^probe(1 + 2) in\n3",
      1,
      line,
      backspace,
      "3",
    ),
    deleted_probes(
      "merge probed shards",
      "xlet ^^probe(=)^^probe(in)",
      2,
      Move(Point(at(0, 1), None)),
      backspace,
      "let =in",
    ),
  ];
};

let tests = [
  ("Autoprobe.Deletion", deletion_tests),
  ("Autoprobe.All", all_mode_tests),
  ("Autoprobe.ProbeAll", probe_all_tests),
  ("Autoprobe.Pause", pause_tests),
  ("Autoprobe.BasicLet", basic_let_tests),
  ("Autoprobe.ParamAnchor", param_anchor_tests),
  (
    "Autoprobe.StepInto",
    step_into_tests
    @ recorded_nullary_calls
    @ recorded_calls
    @ wrapped_calls
    @ wrapped_definitions
    @ visible_definitions,
  ),
  ("Autoprobe.CalledDefinition", called_definition_tests),
  ("Autoprobe.NestedLet", nested_let_tests),
  ("Autoprobe.Seq", seq_tests),
  ("Autoprobe.FunctionSugar", function_sugar_tests),
  ("Autoprobe.BareExpression", bare_expression_tests),
  ("Autoprobe.TyAlias", tyalias_tests),
];
