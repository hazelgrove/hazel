open Alcotest;
open Haz3lcore;
open Language;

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

/* A definition that uses k, bound by the program around it: it starts at
   k, adds k at a click, and draws its model times k. */
let uses_k = (~lets, body) =>
  lets
  ++ " "
  ++ def(
       ~name="dbl",
       ~init="Pure(k)",
       ~update="fun m -> fun a -> Pure(m + k)",
       ~view=
         {|fun m -> Pure(Button([OnClick(1)], [Text(string_of_int(m * k))]))|},
       body,
     );

/* k bound by a let just around the definition. */
let outside = uses_k(~lets="let k = 2 in");

/* A function that loops, for definitions that use it and that don't. */
let loop = "let loop = fun x -> loop(x) in";

/* The first use's box in src, and the program text of each SetSyntax it
   sends, latest first. */
let boxed = (src: string): (ProjectorBase.View.t, ref(list(string))) => {
  let (p, info) = Test_LivelitProj.info_of_first_projector(src);
  let sent = ref([]);
  let to_string = ProjectorInfo.utility_shown.seg_to_string;
  let view =
    Test_LivelitProj.projector_view(
      ~on_syntax=seg => sent := [to_string(seg), ...sent^],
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
    "div(input[max=100,min=0,type=range]{value=25} '25%')",
  ),
  (
    "a pair draws both parts",
    pair("^^livelit(^pair(1, 2))"),
    "button('1,2')",
  ),
  (
    "a definition that uses a let around it draws with its value",
    outside("^^livelit(^dbl(1))"),
    "button('2')",
  ),
  (
    "a let a dependency uses is run too",
    uses_k(~lets="let j = 3 in let k = j + 1 in", "^^livelit(^dbl(1))"),
    "button('4')",
  ),
  (
    "a name is the binding where it stands, not a later one",
    uses_k(
      ~lets="let k = 1 in let j = k in let k = 10 + j in",
      "^^livelit(^dbl(1))",
    ),
    "button('11')",
  ),
  (
    "a pattern that binds two names goes in once",
    uses_k(
      ~lets="let (a, b) = (1, 2) in let k = a + b in",
      "^^livelit(^dbl(1))",
    ),
    "button('3')",
  ),
  (
    "a let that shadows a builtin's name is the program's, not the builtin",
    uses_k(
      ~lets="let string_of_int = fun n -> \"k\" in let k = 2 in",
      "^^livelit(^dbl(1))",
    ),
    "button('k')",
  ),
  (
    "a let the definition doesn't use can loop",
    uses_k(
      ~lets=loop ++ " let bad = loop(1) in let k = 2 in",
      "^^livelit(^dbl(1))",
    ),
    "button('2')",
  ),
  /* The statics write out the types an elaboration uses, so a closed term
     needs no type definition from the program around it. */
  (
    "a definition whose model is a sum type defined outside draws",
    "type Dir = + Up + Down in "
    ++ def(
         ~name="dir",
         ~model="Dir",
         ~init="Pure(Up)",
         ~update="fun m -> fun a -> Pure(m)",
         ~view=
           {|fun m -> Pure(Button([OnClick(1)], [Text(case m | Up => "up" | Down => "down" end)]))|},
         ~expand="fun m -> 0",
         "^^livelit(^dir(Down))",
       ),
    "button('down')",
  ),
  (
    "a definition that uses an alias defined outside draws",
    "type Count = Int in "
    ++ def(
         ~name="ctr",
         ~model="Count",
         ~view={|fun m -> Pure(Button([], [Text(string_of_int(m))]))|},
         "^^livelit(^ctr(3))",
       ),
    "button('3')",
  ),
  (
    "a use inside an expression is drawn the same",
    counter("1 + ^^livelit(^ctr(7))"),
    "div('7' button('+'))",
  ),
];

let draw_tests = {
  let source = {|let x = 1 in
let ^r = {
  type Model = SpliceRef;
  type Action = Int;
  type Expansion = Int;
  let init = new_splice((IntT, Some("1")));
  let update = fun m -> fun a -> Pure(m);
  let view = fun m -> Pure(Splice(m));
  let expand = fun m -> case m | SpliceRef((_, v)) => v end
} in ^^livelit(^r((x + 2)))|};
  [
    test_case(
      "a single SpliceRef draws its editable cell",
      `Quick,
      () => {
        let cells = H.select(inline(source), ~selector=".livelit-splice");
        check(int, "one embedded editor", 1, List.length(cells));
      },
    ),
    test_case(
      "read-only results can repeat alongside one editor",
      `Quick,
      () => {
        let repeated =
          String.substr_replace_first(
            source,
            ~pattern="Pure(Splice(m))",
            ~with_=
              {|Pure(Div([], [Splice(m), SpliceResult(m), SpliceResult(m)]))|},
          );
        let box = inline(repeated);
        let results = H.select(box, ~selector=".livelit-splice-result");
        check(int, "two results", 2, List.length(results));
        List.iter(results, ~f=(node: H.t) =>
          switch (node) {
          | Element({ key, _ }) =>
            check(option(string), "unkeyed result", None, key)
          | Text(_)
          | Widget => fail("expected a result element")
          }
        );
        check(
          int,
          "one editor",
          1,
          List.length(H.select(box, ~selector=".livelit-splice")),
        );
      },
    ),
    test_case(
      "one editor per splice, including nested views",
      `Quick,
      () => {
        let repeated =
          String.substr_replace_first(
            source,
            ~pattern="Pure(Splice(m))",
            ~with_={|Pure(Div([], [Splice(m), Div([], [Splice(m)])]))|},
          );
        let box = inline(repeated);
        check(
          int,
          "one owner",
          1,
          List.length(H.select(box, ~selector=".livelit-splice")),
        );
        check(
          int,
          "the duplicate is marked",
          1,
          List.length(H.select(box, ~selector=".hazel-dom-error")),
        );
      },
    ),
  ]
  @ List.map(draw_table, ~f=((name, src, expected)) =>
      test_case(name, `Quick, () =>
        check(string, "drawn", expected, Test_HazelDOM.shape(drawn(src)))
      )
    );
};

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
  (
    "a click adds the let's k",
    click(outside("^^livelit(^dbl(1))")),
    "^dbl(3)",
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

let parameter_k = "Variable k is a function's parameter, which has a value only when the function is applied";

/* The statics' message at such a definition, as ErrorPrint prints it. */
let not_module = "Expected a module expression: a livelit is defined by { ... }";

let error_tests = [
  test_case(
    "a definition that uses a function's parameter is not drawn",
    `Quick,
    () => {
      let src =
        "let f = fun k -> "
        ++ uses_k(~lets="", "^^livelit(^dbl(1))")
        ++ " in f(2)";
      check(bool, "an error box", true, fst(boxed(src)).error);
      check(
        string,
        "what it says",
        "div[class=livelit-error,title="
        ++ parameter_k
        ++ "]('"
        ++ parameter_k
        ++ "')",
        Test_HazelDOM.shape(inline(src)),
      );
    },
  ),
  test_case(
    "a use of a livelit whose definition is not written out is not drawn",
    `Quick,
    () => {
      let src = "let ^dbl = 1 in ^^livelit(^dbl(1))";
      /* The box says what the statics say at the definition. */
      check(
        bool,
        "the statics' message",
        true,
        List.exists(
          ErrorPrint.all(
            Test_Statics_Prelude.statics(
              Test_Statics_Prelude.parse_exp(src),
            ),
          ),
          ~f=String.is_substring(~substring=not_module),
        ),
      );
      let (view, _) = boxed(src);
      check(bool, "an error box", true, view.error);
      check(
        string,
        "what it says",
        "div[class=livelit-error,title="
        ++ not_module
        ++ "]('"
        ++ not_module
        ++ "')",
        Test_HazelDOM.shape(H.unsafe_convert_exn(view.inline)),
      );
    },
  ),
  test_case(
    "a dependency that loops stops at the step limit, in the box",
    `Quick,
    () => {
      /* Drawn once: the loop runs to the limit each time. */
      let (view, _) =
        boxed(
          uses_k(~lets=loop ++ " let k = loop(1) in", "^^livelit(^dbl(1))"),
        );
      check(bool, "an error box", true, view.error);
      check(
        bool,
        "says so",
        true,
        String.is_substring(
          Test_HazelDOM.shape(H.unsafe_convert_exn(view.inline)),
          ~substring="too long to run in the editor",
        ),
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

/* The box's shape: a use that is drawn keeps its livelit's size, and one
   that can't be drawn is sized to show its whole message. */
let shape = (src: string): ProjectorCore.Shape.t => {
  let (p, info) = Test_LivelitProj.info_of_first_projector(src);
  let (module P) = ProjectorInit.to_module(p.kind);
  P.placeholder(p.model, info, _ => Util.Size.zero);
};

let rows = (shape: ProjectorCore.Shape.t): int =>
  switch (shape.vertical) {
  | Inline => 1
  | Block(n) => n + 1
  | Tab(_) => fail("a livelit's box is never a Tab")
  };

let too_long = "The definition, the lets it uses and the commands it answered took more than 100000 steps, too long to run in the editor";
let too_long_update = "The update (or init) and the commands it answered took more than 1000000 steps, the limit for an update, too long to run in the editor";

/* Uses that can't be drawn, and what their boxes say. */
let error_shape_table: list((string, string, string)) = [
  (
    "a function's parameter",
    "let f = fun k -> "
    ++ uses_k(~lets="", "^^livelit(^dbl(1))")
    ++ " in f(2)",
    parameter_k,
  ),
  (
    "a definition not written out",
    "let ^dbl = 1 in ^^livelit(^dbl(1))",
    not_module,
  ),
  (
    "a dependency that loops",
    uses_k(~lets=loop ++ " let k = loop(1) in", "^^livelit(^dbl(1))"),
    too_long,
  ),
];

let shape_tests =
  List.map(error_shape_table, ~f=((name, src, message)) =>
    test_case(
      "the box holds the whole message: " ++ name,
      `Quick,
      () => {
        let shape = shape(src);
        /* A column of padding each side. */
        let columns = shape.horizontal - 2;
        check(bool, "at most 60 columns of text", true, columns <= 60);
        check(
          bool,
          Printf.sprintf(
            "%d columns by %d rows hold %d characters",
            columns,
            rows(shape),
            String.length(message),
          ),
          true,
          columns * rows(shape) >= String.length(message),
        );
      },
    )
  )
  @ [
    test_case("a drawn use keeps its livelit's size", `Quick, () =>
      List.iter(
        [counter("^^livelit(^ctr(3))"), slider("^^livelit(^pct(25))")],
        ~f=src => {
          let shape = shape(src);
          check(int, "columns", 24, shape.horizontal);
          check(int, "rows", 1, rows(shape));
        },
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
        ),
      )
    )
  );

/* Typing `^name` and a space makes a use whose model init answers. */
let init_tests = {
  let started = (program: string, name: string): string => {
    let (_, info) = Test_LivelitProj.info_of_first_projector(program);
    /* The statics at a use, whose ctx has the livelit. */
    let typed = Test_Editing.parse_with_caret("^" ++ name ++ " ¦");
    Printer.of_zipper(
      ~holes="?",
      Triggers.insert(~ci=info.statics, ~statics_at=info.statics_at, typed),
    );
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
    test_case(
      "a new use starts at init's k, from the let",
      `Quick,
      () => {
        let text = started(outside("^^livelit(^dbl(1))"), "dbl");
        check(
          bool,
          "^dbl(2) in " ++ text,
          true,
          String.is_substring(text, ~substring="^dbl(2)"),
        );
      },
    ),
    test_case(
      "a new use's splices hold the code init's new_splice gives",
      `Quick,
      () => {
        let program =
          Test_UserLivelits.two(
            "let x = 1 in ^^livelit(^two((lo=(x), hi=(2))))",
          );
        let text = started(program, "two");
        check(
          bool,
          "captured lo=(0) in " ++ text,
          true,
          String.is_substring(text, ~substring="lo=(0)"),
        );
        check(
          bool,
          "hi=(9) in " ++ text,
          true,
          String.is_substring(text, ~substring="hi=(9)"),
        );
      },
    ),
    test_case(
      "new_splice, the helper, makes the splices as NewSplice does",
      `Quick,
      () => {
        let program =
          Test_UserLivelits.two_by_calls(
            "let x = 1 in ^^livelit(^two((lo=(x), hi=(2))))",
          );
        let text = started(program, "two");
        check(
          bool,
          "captured lo=(0) in " ++ text,
          true,
          String.is_substring(text, ~substring="lo=(0)"),
        );
        check(
          bool,
          "hi=(9) in " ++ text,
          true,
          String.is_substring(text, ~substring="hi=(9)"),
        );
      },
    ),
    test_case(
      "an initial model containing a hole leaves the name as typed",
      `Quick,
      () => {
        let src =
          def(
            ~name="ctr",
            ~init="Pure(?)",
            ~view={|fun m -> Pure(Text("n"))|},
            "^^livelit(^ctr(3))",
          );
        check(string, "typed", "^ctr", String.strip(started(src, "ctr")));
      },
    ),
    test_case("init that can't run here leaves the name as typed", `Quick, () =>
      check(
        string,
        "typed",
        "^dbl",
        String.strip(
          started(
            uses_k(~lets=loop ++ " let k = loop(1) in", "^^livelit(^dbl(1))"),
            "dbl",
          ),
        ),
      )
    ),
  ];
};

/* The definition's value is kept while the definition and the lets it uses
   read the same, and run again when one changes. */
let cache_tests = {
  /* The statics, the binder's id and def elaborated for the livelit dbl
     in src. */
  let defined = (src: string) => {
    let (_, info) = Test_LivelitProj.info_of_first_projector(src);
    switch (Ctx.lookup_livelit(Test_LivelitProj.exp_info(info).ctx, "dbl")) {
    | Some({ impl: Defined(Some(def)), id, _ }) => (
        info.statics_at,
        id,
        def,
      )
    | Some({ impl: Defined(None) | Builtin(_), _ })
    | None => fail("no defined livelit dbl in " ++ src)
    };
  };
  let value = (~statics_at, ~binder, def) =>
    switch (UserLivelitEval.definition(~statics_at, ~binder, def)) {
    | Ok(value) => value
    | Error(err) => fail(err)
    };
  let started_at = value =>
    switch (UserLivelitEval.init_effects(value)) {
    | Ok((model, _)) =>
      ProjectorInfo.utility_shown.seg_to_string(
        ProjectorInfo.utility_shown.exp_to_seg(~inline=true, model),
      )
    | Error(err) => fail(err)
    };
  [
    test_case(
      "an unchanged definition is not run again",
      `Quick,
      () => {
        let (statics_at, binder, def) =
          defined(outside("^^livelit(^dbl(1))"));
        let first = value(~statics_at, ~binder, def);
        check(
          bool,
          "the same value",
          true,
          phys_equal(first, value(~statics_at, ~binder, def)),
        );
      },
    ),
    test_case(
      "a use's view runs once for a model that reads the same",
      `Quick,
      () => {
        let (statics_at, binder, def) =
          defined(outside("^^livelit(^dbl(1))"));
        let value = value(~statics_at, ~binder, def);
        let use = Id.mk();
        let view = model =>
          UserLivelitEval.view(
            ~use,
            value,
            IdTagged.FreshGrammar.Exp.int(model),
          );
        let first = view(1);
        check(bool, "the same answer", true, phys_equal(first, view(1)));
        check(bool, "another model's", false, phys_equal(first, view(2)));
      },
    ),
    test_case(
      "a changed let the definition uses runs it again",
      `Quick,
      () => {
        let (statics_at, binder, def) =
          defined(outside("^^livelit(^dbl(1))"));
        check(
          string,
          "k is 2",
          "2",
          started_at(value(~statics_at, ~binder, def)),
        );
        /* The same livelit, by its binder's id, with k now 5. */
        let (statics_at5, binder5, def5) =
          defined(uses_k(~lets="let k = 5 in", "^^livelit(^dbl(1))"));
        let statics_at = id =>
          Id.equal(id, binder) ? statics_at5(binder5) : statics_at5(id);
        check(
          string,
          "k is 5",
          "5",
          started_at(value(~statics_at, ~binder, def5)),
        );
      },
    ),
  ];
};

/* The commands init and update answer, run for the splices they make and
   set (UserLivelitEval.init_effects, update_effects): a model that is a
   splice's ref, made and set by the helpers new_splice and set_splice. */
/* The value of the defined livelit ^name in program, as the editor runs
   it. */
let defined_value = (program: string, name: string): Exp.t => {
  let (_, info) = Test_LivelitProj.info_of_first_projector(program);
  switch (Ctx.lookup_livelit(Test_LivelitProj.exp_info(info).ctx, name)) {
  | Some({ impl: Defined(Some(def)), id, _ }) =>
    switch (
      UserLivelitEval.definition(~statics_at=info.statics_at, ~binder=id, def)
    ) {
    | Ok(value) => value
    | Error(err) => fail(err)
    }
  | Some({ impl: Defined(None) | Builtin(_), _ })
  | None => fail("no defined livelit " ++ name ++ " in " ++ program)
  };
};

let effect_tests = {
  let program =
    "let ^r = { type Model = SpliceRef; type Action = Int; type Expansion = Int; "
    ++ "let init = new_splice((IntT, Some(\"1\"))); "
    ++ "let update = fun m -> fun a -> Bind((set_splice((m, \"7\")), fun u -> Pure(m))); "
    ++ "let view = fun m -> Pure(Text(\"n\")); "
    ++ "let expand = fun m -> case m | SpliceRef((_, v)) => v end "
    ++ "} in ^^livelit(^r((1)))";
  let value = () => defined_value(program, "r");
  let splice_program = (~init, ~view, ()) =>
    def(
      ~name="r",
      ~model="SpliceRef",
      ~init,
      ~update="fun m -> fun a -> Pure(m)",
      ~view,
      ~expand="fun m -> 0",
      "^^livelit(^r((1)))",
    );
  /* An init whose continuation answers a command forever. */
  let endless =
    "let k = fun u -> Bind((Pure(u), k)) in "
    ++ def(
         ~name="lp",
         ~init="Bind((Pure(0), k))",
         ~view={|fun m -> Pure(Text("n"))|},
         "^^livelit(^lp(0))",
       );
  [
    test_case(
      "init's new_splice makes a splice, and answers the ref to it",
      `Quick,
      () => {
        let started = UserLivelitEval.init_effects(value());
        switch (started) {
        | Ok((model, [UserLivelitEval.NewSplice(id, code)])) =>
          check(option(string), "the code", Some("1"), code);
          check(
            option(string),
            "the ref's id",
            Some(id),
            Option.map(UserLivelitEval.of_splice_ref(model), ~f=fst),
          );
        | Ok(_) => fail("not one new splice")
        | Error(err) => fail(err)
        };
      },
    ),
    test_case(
      "a continuation keeps the new ref and sets its splice in command order",
      `Quick,
      () => {
        let src =
          splice_program(
            ~init=
              {|Bind((new_splice((IntT, Some("1"))), fun r -> Bind((set_splice((r, "2")), fun u -> Bind((set_splice((r, "3")), fun v -> Pure(r)))))))|},
            ~view={|fun m -> Pure(Text("n"))|},
            (),
          );
        switch (UserLivelitEval.init_effects(defined_value(src, "r"))) {
        | Error(err) => fail(err)
        | Ok((model, effects)) =>
          let (id, _) =
            UserLivelitEval.of_splice_ref(model) |> Option.value_exn;
          let show = List.map(~f=UserLivelitEval.show_splice_effect);
          check(
            list(string),
            "effects",
            show([
              NewSplice(id, Some("1")),
              SetSplice(id, "2"),
              SetSplice(id, "3"),
            ]),
            show(effects),
          );
        };
      },
    ),
    test_case(
      "update's set_splice sets the splice its ref names",
      `Quick,
      () => {
        let model =
          UserLivelitEval.splice_ref("s", IdTagged.FreshGrammar.Exp.int(3));
        let action = IdTagged.FreshGrammar.Exp.int(0);
        switch (UserLivelitEval.update_effects(value(), model, action)) {
        | Ok((_, effects)) =>
          check(
            list(string),
            "the effects",
            [UserLivelitEval.show_splice_effect(SetSplice("s", "7"))],
            List.map(effects, ~f=UserLivelitEval.show_splice_effect),
          )
        | Error(err) => fail(err)
        };
      },
    ),
    test_case(
      "an update's eval_splice says why it fails",
      `Quick,
      () => {
        let reading =
          "let ^rd = { type Model = SpliceRef; type Action = Int; type Expansion = Int; "
          ++ "let init = new_splice((IntT, Some(\"1\"))); "
          ++ "let update = fun m -> fun a -> Bind((eval_splice(m), fun v -> Pure(m))); "
          ++ "let view = fun m -> Pure(Text(\"n\")); "
          ++ "let expand = fun m -> 0 "
          ++ "} in ^^livelit(^rd((1)))";
        let model =
          UserLivelitEval.splice_ref("s", IdTagged.FreshGrammar.Exp.int(3));
        switch (
          UserLivelitEval.update_effects(
            defined_value(reading, "rd"),
            model,
            IdTagged.FreshGrammar.Exp.int(0),
          )
        ) {
        | Ok(_) => fail("the update answered")
        | Error(err) =>
          check(
            string,
            "the message",
            "eval_splice is a view's command: update can't give it",
            err,
          )
        };
      },
    ),
    test_case(
      "a nested init cannot change a view's timeout message",
      `Quick,
      () => {
        let src =
          "let k = fun u -> Bind((Pure(u), k)) in "
          ++ splice_program(
               ~init={|new_splice((IntT, Some("1")))|},
               ~view="fun m -> Bind((eval_splice(m), k))",
               (),
             );
        let value = defined_value(src, "r");
        let handlers: UserLivelitEval.view_handlers = {
          eval_splice: _ =>
            Result.map(UserLivelitEval.init_effects(value), ~f=_ =>
              IdTagged.FreshGrammar.Exp.int(1)
            ),
          editor: (_, _) => fail("unexpected editor"),
          result_view: (_, _) => fail("unexpected result view"),
        };
        let model =
          UserLivelitEval.splice_ref("s", IdTagged.FreshGrammar.Exp.int(1));
        switch (UserLivelitEval.view(~handlers, ~use=Id.mk(), value, model)) {
        | Ok(_) => fail("the endless view answered")
        | Error(err) => check(string, "view limit", too_long, err)
        };
      },
    ),
    test_case("an endless command stops at the step limit", `Quick, () =>
      switch (UserLivelitEval.init_effects(defined_value(endless, "lp"))) {
      | Ok(_) => fail("an endless command answered")
      | Error(err) => check(string, "the message", too_long_update, err)
      }
    ),
  ];
};

/* A model with a splice where Model is SpliceRef is read as the ref to it,
   but only where SpliceRef is the builtin: a program's own type of that
   name is its own (UserLivelit.expose_splice_refs). */
let splice_ref_type_tests = {
  let exposed = (program: string) => {
    let (_, info) = Test_LivelitProj.info_of_first_projector(program);
    UserLivelit.expose_splice_refs(
      ~ctx=Test_LivelitProj.exp_info(info).ctx,
      ~model_t=IdTagged.FreshGrammar.Typ.var("SpliceRef"),
      IdTagged.FreshGrammar.Exp.parens(IdTagged.FreshGrammar.Exp.int(1)),
    )
    |> UserLivelitEval.of_splice_ref
    |> Option.is_some;
  };
  let use = counter("^^livelit(^ctr(3))");
  [
    test_case(
      "only a splice slot accepts client code",
      `Quick,
      () => {
        let (_, info) = Test_LivelitProj.info_of_first_projector(use);
        let ctx = Test_LivelitProj.exp_info(info).ctx;
        let code = IdTagged.FreshGrammar.Exp.parens(AtOnce.exp("x + 1"));
        let allowed = name =>
          UserLivelit.closed_model(
            ~ctx,
            ~model_t=IdTagged.FreshGrammar.Typ.var(name),
            code,
          );
        check(bool, "reference", true, allowed("SpliceRef"));
        check(bool, "ordinary field", false, allowed("Int"));
      },
    ),
    test_case("the builtin SpliceRef makes a ref", `Quick, () =>
      check(bool, "a ref", true, exposed(use))
    ),
    test_case("a program's own SpliceRef makes none", `Quick, () =>
      check(bool, "a ref", false, exposed("type SpliceRef = Int in " ++ use))
    ),
  ];
};

/* (foreign-ref design) Foreign data lives in ForeignStore, not in the
   text: init's foreign_new and update's foreign_set write the store when the
   run reaches its model, the ref in the model keeps the value it started
   from, and foreign_get, in an update or a view, and foreign_query read the
   store. */
let foreign_tests = {
  module P = Test_Evaluator_Prelude;
  let program =
    "let ^f = { type Model = ForeignRef; type Action = Int; type Expansion = Int; "
    ++ "let init = foreign_new(1); "
    ++ "let update = fun m -> fun a -> Bind((foreign_get(m), fun n -> "
    ++ "Bind((foreign_set((m, n + a)), fun u -> Pure(m))))); "
    ++ "let view = fun m -> Bind((foreign_get(m), fun n -> "
    ++ "Pure(Text(string_of_int(n))))); "
    ++ "let expand = fun m -> 0 "
    ++ "} in ^^livelit(^f(ForeignRef((\"f0\", 1))))";
  let value = () => {
    let (_, info) = Test_LivelitProj.info_of_first_projector(program);
    switch (Ctx.lookup_livelit(Test_LivelitProj.exp_info(info).ctx, "f")) {
    | Some({ impl: Defined(Some(def)), id, _ }) =>
      switch (
        UserLivelitEval.definition(
          ~statics_at=info.statics_at,
          ~binder=id,
          def,
        )
      ) {
      | Ok(value) => value
      | Error(err) => fail(err)
      }
    | Some({ impl: Defined(None) | Builtin(_), _ })
    | None => fail("no defined livelit f in " ++ program)
    };
  };
  let int = IdTagged.FreshGrammar.Exp.int;
  /* The store without the entries a test wrote, so the next starts as it
     found it. */
  let forget = (ids: list(string)) =>
    ForeignStore.replace_all(
      List.filter(ForeignStore.snapshot(), ~f=((id, _)) =>
        !List.mem(ids, id, ~equal=String.equal)
      ),
    );
  /* An update that writes, then answers no command: it fails. */
  let failing =
    "let ^g = { type Model = ForeignRef; type Action = Int; type Expansion = Int; "
    ++ "let init = foreign_new(1); "
    ++ "let update = fun m -> fun a -> Bind((foreign_set((m, 9)), fun u -> 5)); "
    ++ "let view = fun m -> Pure(Text(\"g\")); "
    ++ "let expand = fun m -> 0 "
    ++ "} in ^^livelit(^g(ForeignRef((\"g0\", 1))))";
  [
    test_case(
      "init's foreign_new stores its value under a fresh id", `Quick, () =>
      switch (UserLivelitEval.init_effects(value())) {
      | Ok((model, [])) =>
        switch (UserLivelitEval.of_foreign_ref(model)) {
        | Some((id, _)) =>
          check(
            option(P.dhexp_typ),
            "the store",
            Some(int(1)),
            ForeignStore.find(id),
          );
          forget([id]);
        | None => fail("the model is not a ForeignRef")
        }
      | Ok(_) => fail("init made splices")
      | Error(err) => fail(err)
      }
    ),
    test_case(
      "a foreign write refreshes the query without editing the use",
      `Quick,
      () => {
        let counter = update =>
          def(
            ~name="count",
            ~model="ForeignRef",
            ~init="foreign_new(0)",
            ~update,
            ~view={|fun m -> Pure(Button([OnClick(1)], [Text("add")]))|},
            ~expand="fun m -> (foreign_query(m, fun n : Int -> n, 0.) : Int)",
            {|^^livelit(^count(ForeignRef(("live-count", 0))))|},
          );
        let src =
          counter("fun m -> fun a -> foreign_modify(m, fun n -> n + a)");
        check(
          P.dhexp_typ,
          "starting value",
          int(0),
          P.parse_and_evaluate(src),
        );
        let edits = click(src);
        let result = P.parse_and_evaluate(src);
        forget(["live-count"]);
        check(list(string), "unchanged ref", [], edits);
        check(P.dhexp_typ, "updated value", int(1), result);
        List.iter(
          [
            {|ForeignRef(("other-count", 0))|},
            {|ForeignRef(("live-count", 2))|},
          ],
          ~f=replacement =>
          check(
            Alcotest.int,
            "a new ID or initializer edits the use",
            1,
            List.length(
              click(
                counter("fun m -> fun a -> Pure(" ++ replacement ++ ")"),
              ),
            ),
          )
        );
      },
    ),
    test_case(
      "update reads and writes the store, and view reads it",
      `Quick,
      () => {
        let value = value();
        let model = UserLivelitEval.foreign_ref("f-update", int(1));
        switch (UserLivelitEval.update_effects(value, model, int(4))) {
        | Ok((_, [])) => ()
        | Ok(_) => fail("update made splices")
        | Error(err) => fail(err)
        };
        check(
          option(P.dhexp_typ),
          "1 + 4 stored",
          Some(int(5)),
          ForeignStore.find("f-update"),
        );
        switch (UserLivelitEval.view(~use=Id.mk(), value, model)) {
        | Ok(html) =>
          check(
            P.testable_exp(~ignore_constructor_types=true, ()),
            "the view drew the stored value",
            P.parse_and_evaluate("Text(\"5\")"),
            html,
          )
        | Error(err) => fail(err)
        };
        forget(["f-update"]);
      },
    ),
    test_case(
      "redrawing the same use observes a foreign write",
      `Quick,
      () => {
        let (p, info) = Test_LivelitProj.info_of_first_projector(program);
        let draw = () => {
          let view =
            Test_LivelitProj.projector_view(~on_syntax=_ => (), info, p);
          Test_HazelDOM.shape(H.unsafe_convert_exn(view.inline));
        };
        let before = draw();
        ForeignStore.set("f0", int(42));
        let after = draw();
        forget(["f0"]);
        check(
          bool,
          before,
          true,
          String.is_substring(before, ~substring="'1'"),
        );
        check(
          bool,
          after,
          true,
          String.is_substring(after, ~substring="'42'"),
        );
      },
    ),
    test_case(
      "an update that fails writes nothing",
      `Quick,
      () => {
        let model = UserLivelitEval.foreign_ref("f-fail", int(1));
        switch (
          UserLivelitEval.update_effects(
            defined_value(failing, "g"),
            model,
            int(4),
          )
        ) {
        | Ok(_) => fail("the update answered")
        | Error(_) => ()
        };
        check(
          option(P.dhexp_typ),
          "nothing stored",
          None,
          ForeignStore.find("f-fail"),
        );
      },
    ),
    test_case(
      "foreign_modify reads, applies and writes back",
      `Quick,
      () => {
        let modifying =
          "let ^h = { type Model = ForeignRef; type Action = Int; type Expansion = Int; "
          ++ "let init = foreign_new(1); "
          ++ "let update = fun m -> fun a -> foreign_modify(m, fun n -> n + a); "
          ++ "let view = fun m -> Pure(Text(\"h\")); "
          ++ "let expand = fun m -> 0 "
          ++ "} in ^^livelit(^h(ForeignRef((\"h0\", 1))))";
        let model = UserLivelitEval.foreign_ref("f-mod", int(1));
        switch (
          UserLivelitEval.update_effects(
            defined_value(modifying, "h"),
            model,
            int(4),
          )
        ) {
        | Ok(_) => ()
        | Error(err) => fail(err)
        };
        check(
          option(P.dhexp_typ),
          "1 + 4 stored",
          Some(int(5)),
          ForeignStore.find("f-mod"),
        );
        forget(["f-mod"]);
      },
    ),
    test_case(
      "the worker's copy of the store is not a write",
      `Quick,
      () => {
        let before = ForeignStore.version^;
        ForeignStore.replace_all(ForeignStore.snapshot());
        check(Alcotest.int, "the version", before, ForeignStore.version^);
      },
    ),
    test_case(
      "foreign_query reads the store",
      `Quick,
      () => {
        ForeignStore.set("q-store", int(5));
        check(
          P.dhexp_typ,
          "the stored value, projected",
          int(6),
          P.parse_and_evaluate(
            "foreign_query(ForeignRef((\"q-store\", 1)), fun x -> x + 1, 1.)",
          ),
        );
        check(
          P.dhexp_typ,
          "an id with nothing stored reads the ref's own value",
          int(4),
          P.parse_and_evaluate(
            "foreign_query(ForeignRef((\"q-never\", 3)), fun x -> x + 1, 1.)",
          ),
        );
        forget(["q-store"]);
      },
    ),
    test_case(
      "query reads do not reserve the descriptor labels",
      `Quick,
      () => {
        let answer = "(foreign_ref = Int, period = Int, project = Int)";
        let record = {|(foreign_ref = ForeignRef(("q-labels", 3)), period = 1., project = fun x : Int -> (foreign_ref = x, period = x + 1, project = x + 2))|};
        let q = "let q : Query(" ++ answer ++ ") = " ++ record ++ " in ";
        let alias =
          "type Live = Query("
          ++ answer
          ++ ") in let q : Live = "
          ++ record
          ++ " in ";
        let read = (prefix, n) =>
          List.iteri(["foreign_ref", "period", "project"], ~f=(i, name) =>
            check(
              P.dhexp_typ,
              name,
              int(n + i),
              P.parse_and_evaluate(prefix ++ "q." ++ name),
            )
          );
        read(q, 3);
        ForeignStore.set("q-labels", int(10));
        read(q, 10);
        read(alias, 10);
        read(
          "type Live(a) = Query(a) in let q : Live("
          ++ answer
          ++ ") = "
          ++ record
          ++ " in ",
          10,
        );
        read(
          "type A = Query("
          ++ answer
          ++ ") in type B = A in type C = B in type D = C in type E = D in type F = E in type G = F in type H = G in type I = H in let q : I = "
          ++ record
          ++ " in ",
          10,
        );
        check(
          P.dhexp_typ,
          "ordinary record still exposes its own fields",
          int(6),
          P.parse_and_evaluate(
            "let q = " ++ record ++ " in q.project(5).period",
          ),
        );
        forget(["q-labels"]);
      },
    ),
    /* A field of a query whose answer is no tuple is marked, as a field of
       any value that is no tuple is (3445/F11). */
    test_case("a field of a query of an Int is marked", `Quick, () =>
      check(
        bool,
        "marked",
        false,
        List.is_empty(
          Test_Statics_Prelude.errors(
            Test_Statics_Prelude.statics(
              Test_Statics_Prelude.parse_exp(
                "let q : Query(Int) = (foreign_ref = ForeignRef((\"a\", 1)), "
                ++ "period = 1., project = fun x : Int -> x) in q.n",
              ),
            ),
          ),
        ),
      )
    ),
    /* (^ticket(1071)) a field read or a case on a value of type Query(T)
       elaborates to foreign_query, so it reads the store live */
    test_case(
      "a read of a query elaborates to foreign_query",
      `Quick,
      () => {
        let record =
          "(foreign_ref = ForeignRef((\"q-read\", 3)), period = 1., "
          ++ "project = fun x : Int -> (n = x, m = x + 1))";
        let q = "let q : Query((n = Int, m = Int)) = " ++ record ++ " in ";
        let calls_in = (prefix, src) =>
          String.is_substring(
            Exp.show(P.elaborate(P.parse_exp(prefix ++ src))),
            ~substring="foreign_query",
          );
        let calls = calls_in(q);
        check(bool, "a field read", true, calls("q.n"));
        check(
          bool,
          "a record with a query's fields but not its type is no query",
          false,
          calls_in("let q = " ++ record ++ " in ", "q.n"),
        );
        check(
          bool,
          "a case",
          true,
          calls("case q | (n = a, m = b) => a + b end"),
        );
        check(
          P.dhexp_typ,
          "the field, before a write",
          int(3),
          P.parse_and_evaluate(q ++ "q.n"),
        );
        /* Enumerate all eight ways to wrap a query in three aliases. */
        let check_aliases = () =>
          List.iter(
            ["q.n", "case q | (n = a, m = b) => a + b end"],
            ~f=expr => {
              let expected = P.parse_and_evaluate(q ++ expr);
              let rec wrap = (names, defs, ty) =>
                switch (names) {
                | [] =>
                  let src =
                    defs
                    ++ "let q : "
                    ++ ty
                    ++ " = "
                    ++ record
                    ++ " in "
                    ++ expr;
                  check(
                    P.dhexp_typ,
                    src,
                    expected,
                    P.parse_and_evaluate(src),
                  );
                | [name, ...rest] =>
                  let decl = defs ++ "type " ++ name;
                  wrap(rest, decl ++ " = " ++ ty ++ " in ", name);
                  wrap(rest, decl ++ "(a) = a in ", name ++ "(" ++ ty ++ ")");
                };
              wrap(
                ["A", "B", "C"],
                "type Live(a) = Query(a) in ",
                "Live((n = Int, m = Int))",
              );
            },
          );
        check_aliases();
        ForeignStore.set("q-read", int(10));
        check_aliases();
        check(
          P.dhexp_typ,
          "the field, after a write",
          int(11),
          P.parse_and_evaluate(q ++ "q.m"),
        );
        check(
          P.dhexp_typ,
          "the case, after a write",
          int(21),
          P.parse_and_evaluate(q ++ "case q | (n = a, m = b) => a + b end"),
        );
        check(
          P.dhexp_typ,
          "a program's own foreign_query is not the read's",
          int(10),
          P.parse_and_evaluate(q ++ "let foreign_query = fun _ -> 0 in q.n"),
        );
        forget(["q-read"]);
      },
    ),
  ];
};

/* A model an update answers, with the splices it makes or sets, written
   into the use (SpliceStore): a ref becomes the splice it names. */
let splice_store_tests = {
  let ctx =
    lazy({
      let (_, info) =
        Test_LivelitProj.info_of_first_projector(
          counter("^^livelit(^ctr(3))"),
        );
      Test_LivelitProj.exp_info(info).ctx;
    });
  let pair = second =>
    IdTagged.FreshGrammar.Typ.prod([
      IdTagged.FreshGrammar.Typ.var("SpliceRef"),
      IdTagged.FreshGrammar.Typ.var(second),
    ]);
  let id = Id.to_string(Id.mk());
  let model =
    IdTagged.FreshGrammar.Exp.tuple([
      UserLivelitEval.splice_ref(id, IdTagged.FreshGrammar.Exp.empty_hole()),
      IdTagged.FreshGrammar.Exp.int(3),
    ]);
  let written = (~existing, effects) =>
    SpliceStore.write_model(
      ~ctx=Lazy.force(ctx),
      ~model_t=pair("Int"),
      ~parse=SpliceCode.parse,
      ~effects,
      ~existing,
      model,
    )
    |> Result.ok
    |> Option.value_exn
    |> SpliceStore.splice_ids;
  let duplicate = (~existing, effects) => {
    let cell = () =>
      UserLivelitEval.splice_ref(id, IdTagged.FreshGrammar.Exp.empty_hole());
    let answer =
      SpliceStore.write_model(
        ~ctx=Lazy.force(ctx),
        ~model_t=pair("SpliceRef"),
        ~parse=SpliceCode.parse,
        ~effects,
        ~existing,
        IdTagged.FreshGrammar.Exp.tuple([cell(), cell()]),
      );
    check(bool, "reject both cells together", true, Result.is_error(answer));
  };
  [
    test_case(
      "only the labeled SpliceRef field owns an editor",
      `Quick,
      () => {
        module F = IdTagged.FreshGrammar;
        let ctx = Lazy.force(ctx);
        let model_t =
          F.Typ.prod_entries([
            F.Typ.labeled("code", F.Typ.var("SpliceRef")),
            F.Typ.labeled("n", F.Typ.int()),
          ]);
        let fields = (n, code) =>
          F.Exp.tuple_entries([
            F.Exp.labeled("n", n),
            F.Exp.labeled("code", code),
          ]);
        let client = F.Exp.parens(AtOnce.exp("x + 2"));
        let syntax = fields(F.Exp.parens(F.Exp.int(1)), client);
        check(
          list(string),
          "only code is editable",
          [Id.to_string(Exp.rep_id(client))],
          UserLivelit.model_splice_ids(~ctx, ~model_t, syntax),
        );
        let ref_value = () =>
          UserLivelitEval.splice_ref(id, F.Exp.empty_hole());
        let answer =
          SpliceStore.write_model(
            ~ctx,
            ~model_t,
            ~parse=SpliceCode.parse,
            ~effects=[],
            ~existing=[id],
            fields(ref_value(), ref_value()),
          );
        check(
          list(string),
          "the ordinary slot cannot duplicate an editor",
          [id],
          answer |> Result.ok |> Option.value_exn |> SpliceStore.splice_ids,
        );
      },
    ),
    test_case("one new splice cannot occupy two cells", `Quick, () =>
      duplicate(~existing=[], [UserLivelitEval.NewSplice(id, Some("1"))])
    ),
    test_case("an existing splice cannot occupy two cells", `Quick, () =>
      duplicate(~existing=[id], [])
    ),
    test_case("a new splice is written by its id", `Quick, () =>
      check(
        list(string),
        "ids",
        [id],
        written(
          ~existing=[],
          [UserLivelitEval.NewSplice(id, Some("1 + 2"))],
        ),
      )
    ),
    test_case("a splice the use holds is written by its id", `Quick, () =>
      check(list(string), "ids", [id], written(~existing=[id], []))
    ),
    test_case("a set splice is written with a fresh id", `Quick, () =>
      check(
        bool,
        "a fresh id",
        true,
        switch (
          written(~existing=[id], [UserLivelitEval.SetSplice(id, "7")])
        ) {
        | [other] => !String.equal(other, id)
        | _ => false
        },
      )
    ),
    test_case("a ref to no splice of the use is left a value", `Quick, () =>
      check(list(string), "ids", [], written(~existing=[], []))
    ),
    test_case("setting a splice the use lacks writes none", `Quick, () =>
      check(
        list(string),
        "ids",
        [],
        written(~existing=[], [UserLivelitEval.SetSplice(id, "7")]),
      )
    ),
  ];
};

/* hazel-jit's compile (HazelJit.try_compile): what the interpreter leaves
   undefined, or computes as the compiled code can't, compiles to a stop,
   so a compiled run that reaches it falls back to the interpreter. */
let jit_tests = {
  let compiled = (e: Exp.t): string =>
    switch (HazelJit.try_compile(~env=Builtins.env_init, e)) {
    | Ok(src) => src
    | Error(why) => fail("not compiled: " ++ why)
    };
  let has = (e: Exp.t, s: string): bool =>
    String.is_substring(compiled(e), ~substring=s);
  let nat = n => Exp.fresh(Atom(Nat(Bigint.of_int(n))));
  let an_int = n => Exp.fresh(Atom(Int(Bigint.of_int(n))));
  let sint = n => Exp.fresh(Atom(SInt(n)));
  let nat_minus: Operators.op_bin = Nat(Minus);
  let int_minus: Operators.op_bin = Int(Minus);
  let sint_plus: Operators.op_bin = SInt(Plus);
  let require_ok = result =>
    switch (result) {
    | Ok(x) => x
    | Error(why) => fail(why)
    };
  let try_compile_definition = (program, name) => {
    let (_, info) = Test_LivelitProj.info_of_first_projector(program);
    switch (Ctx.lookup_livelit(Test_LivelitProj.exp_info(info).ctx, name)) {
    | Some({ impl: Defined(Some(def)), id, _ }) =>
      UserLivelitEval.closed_definition(
        ~statics_at=info.statics_at,
        ~binder=id,
        def,
      )
      |> require_ok
      |> HazelJitValue.view_of_def(~env=Builtins.env_init)
    | Some({ impl: Defined(None) | Builtin(_), _ })
    | None => fail("expected a defined livelit")
    };
  };
  let compile_definition = (program, name) =>
    require_ok(try_compile_definition(program, name));
  let compiled_view_command = (compiled, model) =>
    switch (HazelJitValue.call_view_why(compiled, model)) {
    | Ok(js) => require_ok(HazelJitValue.answer_of(compiled, js))
    | Error(Model(why) | Call(why)) => fail(why)
    };
  let compare_step = (value, v, testable, label, (expected, actual), a) => {
    let action = an_int(a);
    let next =
      fst(
        require_ok(UserLivelitEval.update_effects(value, expected, action)),
      );
    let decoded = require_ok(HazelJitValue.call_update(v, actual, action));
    check(testable, label, next, decoded);
    (next, decoded);
  };
  let check_trace = (~encode, src, name, actions) => {
    let value = defined_value(src, name);
    let compiled = compile_definition(src, name);
    let (initial, effects) =
      require_ok(UserLivelitEval.init_effects(value));
    check(int, "pure init", 0, List.length(effects));
    let rec trace = (expected, actual, actions) => {
      let drawing =
        require_ok(UserLivelitEval.view(~use=Id.mk(), value, expected));
      let command = compiled_view_command(compiled, actual);
      check(
        Test_Evaluator_Prelude.testable_exp(
          ~ignore_constructor_types=true,
          (),
        ),
        "view",
        drawing,
        require_ok(UserLivelitEval.view_of_command(command)),
      );
      switch (actions) {
      | [] => true
      | [a, ...rest] =>
        let action = encode(a);
        let (next, effects) =
          require_ok(
            UserLivelitEval.update_effects(value, expected, action),
          );
        check(int, "pure update", 0, List.length(effects));
        let decoded =
          require_ok(HazelJitValue.call_update(compiled, actual, action));
        check(Test_Evaluator_Prelude.dhexp_typ, "model", next, decoded);
        trace(next, decoded, rest);
      };
    };
    trace(initial, initial, actions);
  };
  let boundary = (ty, before, after) => {
    let decoded = HazelJitValue.For_tests.round_trip(ty, after);
    check(Test_Evaluator_Prelude.dhexp_typ, "round trip", after, decoded);
    check(
      Test_Evaluator_Prelude.dhexp_typ,
      "patch agrees with full decoding",
      decoded,
      HazelJitValue.For_tests.patched(ty, before, after),
    );
  };
  QuickAndSlow.law(
    ~quick=20,
    ~count=200,
    "typed JS round trips and list patches agree with full decoding",
    QCheck.(pair(list_small(int_small), int_small)),
    ((xs, n)) => {
      let elt = Typ.fresh(Atom(Int));
      let ty = Typ.fresh(List(elt));
      let values = l =>
        IdTagged.FreshGrammar.Exp.list_lit(~ty=elt, List.map(l, ~f=an_int));
      let original = values(xs);
      let inserted = values([n, ...xs]);
      boundary(ty, original, inserted);
      boundary(ty, inserted, original);
      boundary(ty, inserted, values(xs @ [n]));
      boundary(ty, inserted, values([n + 1, ...xs]));
      true;
    },
  )
  /* Run both routes in every case. An unrelated refusal must not conceal
     a regression in a supported program, or pass for the expected refusal. */
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=40,
      "a Boolean helper agrees with Hazel or refuses the unsupported builtin",
      QCheck.(triple(bool, int_bound(50), int_bound(2))),
      ((truth, n, wrapper)) => {
        let exercise = unsupported => {
          let text =
            unsupported
              ? "string_of_float(1.5)"
              : "string_of_int(" ++ Int.to_string(n) ++ ")";
          let comparison = text ++ (truth ? " == " ++ text : {| == "never"|});
          let expression =
            wrapper == 0
              ? comparison
              : wrapper == 1
                  ? "(" ++ comparison ++ " : Bool)"
                  : "(let b = " ++ comparison ++ " in b)";
          let src =
            Printf.sprintf(
              {|let ^flagtest = {
            type Model = Int; type Action = Int; type Expansion = Int;
            let flag = %s;
            let init = Pure(0);
            let update = fun m -> fun a -> Pure(m + a);
            let view = fun m -> Pure(Text(if flag then "yes" else "no"));
            let expand = fun m -> m
          } in ^^livelit(^flagtest(0))|},
              expression,
            );
          let value = defined_value(src, "flagtest");
          let expected =
            require_ok(
              UserLivelitEval.view(~use=Id.mk(), value, an_int(n)),
            );
          let observe =
            Test_Evaluator_Prelude.testable_exp(
              ~ignore_constructor_types=true,
              (),
            );
          switch (try_compile_definition(src, "flagtest")) {
          | Error(why) =>
            check(
              bool,
              why,
              true,
              unsupported
              && String.is_substring(why, ~substring="string_of_float"),
            )
          | Ok(v) =>
            let command = compiled_view_command(v, an_int(n));
            check(
              observe,
              src,
              expected,
              require_ok(UserLivelitEval.view_of_command(command)),
            );
          };
        };
        exercise(false);
        exercise(true);
        true;
      },
    )
  /* Compare each decoded answer with the interpreter's Hazel value.
     Direct calls make an unexpected fallback fail the law. Each engine
     consumes its own last model, including a whole-valued Float field. */
  @ QuickAndSlow.law(
      ~quick=8,
      ~count=80,
      "compiled views and consecutive updates agree with Hazel",
      QCheck.(quad(bool, int_bound(100), int_bound(100), int_bound(100))),
      ((subtract, start, first, second)) => {
        let op = subtract ? "-" : "+";
        let src =
          def(
            ~name="stepper",
            ~model="(Int, Float)",
            ~init=Printf.sprintf("Pure((%d, 1.0))", start),
            ~update=
              "fun m -> fun a -> case m | (n, x) => Pure((n "
              ++ op
              ++ " a, x +. 0.5)) end",
            ~view=
              {|fun m -> case m | (n, x) => Pure(Text(if x == 2.0 then "whole" ++ string_of_int(n) else string_of_int(n))) end|},
            ~expand="fun m -> case m | (n, x) => n end",
            "^^livelit(^stepper(0, 1.0))",
          );
        check_trace(~encode=an_int, src, "stepper", [first, second]);
      },
    )
  @ QuickAndSlow.law(
      ~quick=5,
      ~count=50,
      "compiled list models agree with Hazel through empty and nonempty states",
      QCheck.(pair(int_bound(99), list_small(pair(bool, int_bound(99))))),
      ((first, edits)) => {
        let src =
          def(
            ~name="stack",
            ~model="[Int]",
            ~init="Pure([])",
            ~update=
              "fun m -> fun a -> if a == 0 then (case m | _ :: tail => Pure(tail) | [] => Pure(m) end) else Pure(a :: m)",
            ~view=
              {|fun m -> case m | n :: _ => Pure(Text(string_of_int(n))) | [] => Pure(Text("empty")) end|},
            ~expand="fun m -> 0",
            "^^livelit(^stack([]))",
          );
        /* Zero pops. Exercise an empty pop and a return to empty even
           when the generated suffix shrinks away. */
        let actions =
          List.map(List.take(edits, 10), ~f=((push, n)) =>
            push ? n + 1 : 0
          );
        check_trace(
          ~encode=an_int,
          src,
          "stack",
          [0, first + 1, 0, ...actions],
        );
      },
    )
  @ QuickAndSlow.law(
      ~quick=6,
      ~count=60,
      "compiled tuple actions agree with Hazel across undo, redo and branching edits",
      QCheck.(
        pair(int_bound(99), list_small(triple(bool, bool, int_bound(99))))
      ),
      ((n, edits)) => {
        let src = {|let ^history = {
          type Model = ([Int], Int, [Int]); type Action = (Bool, Int); type Expansion = Int;
          let init = Pure(([], 0, []));
          let update = fun m -> fun a -> case m | (past, now, future) =>
            case a
            | (true, x) => Pure((now :: past, x, []))
            | (false, 0) => case past
              | [] => Pure(m)
              | x :: xs => Pure((xs, x, now :: future))
              end
            | (false, _) => case future
              | [] => Pure(m)
              | x :: xs => Pure((now :: past, x, xs))
              end
            end
          end;
          let view = fun m -> case m | (_, now, _) => Pure(Text(string_of_int(now))) end;
          let expand = fun m -> case m | (_, now, _) => now end
        } in ^^livelit(^history([], 0, []))|};
        let encode = ((write, x)) =>
          IdTagged.FreshGrammar.Exp.tuple([
            IdTagged.FreshGrammar.Exp.bool(write),
            an_int(x),
          ]);
        let undo = (false, 0);
        let redo = (false, 1);
        let suffix =
          List.map(List.take(edits, 8), ~f=((write, back, x)) =>
            write ? (true, x) : back ? undo : redo
          );
        /* Keep both stacks populated at once, then discard a redo on edit. */
        check_trace(
          ~encode,
          src,
          "history",
          [
            undo,
            (true, n),
            (true, n + 1),
            undo,
            redo,
            undo,
            (true, n + 2),
            redo,
            ...suffix,
          ],
        );
      },
    )
  @ [
    test_case(
      "compiled closures keep distinct captures across updates and shadowing",
      `Quick,
      () => {
        let src =
          "let shift = fun k -> fun n -> n + k in "
          ++ "let move = shift(3) in let display = shift(7) in "
          ++ def(
               ~name="offset",
               ~update="fun m -> fun k -> Pure(move(m) - k)",
               ~view={|fun m -> Pure(Text(string_of_int(display(m))))|},
               "let shift = 0 in ^^livelit(^offset(0))",
             );
        ignore(check_trace(~encode=an_int, src, "offset", [3, 10, 0, 1]));
      },
    ),
    /* Encoding the two lists independently cannot exercise diff's
       shared-tail branches. Let compiled Hazel keep the tail itself. */
    test_case(
      "compiled prepend and removal reuse the original elements",
      `Quick,
      () => {
        let src =
          def(
            ~name="stack",
            ~model="[Int]",
            ~init="Pure([1, 2])",
            ~update=
              "fun m -> fun a -> if a == 0 then (case m | _ :: tail => Pure(tail) | [] => Pure(m) end) else Pure(a :: m)",
            ~view={|fun m -> Pure(Text("stack"))|},
            ~expand="fun m -> 0",
            "^^livelit(^stack([1, 2]))",
          );
        let value = defined_value(src, "stack");
        let v = compile_definition(src, "stack");
        let initial = fst(require_ok(UserLivelitEval.init_effects(value)));
        let step =
          compare_step(
            value,
            v,
            Test_Evaluator_Prelude.dhexp_typ,
            "list model",
          );
        let after_push = step((initial, initial), 7);
        let (_, popped) = step(after_push, 0);
        switch (
          Exp.term_of(initial),
          Exp.term_of(snd(after_push)),
          Exp.term_of(popped),
        ) {
        | (
            ListLit(([first, _], _)),
            ListLit(([_, kept, _], _)),
            ListLit(([back, _], _)),
          ) =>
          check(
            bool,
            "insert keeps the head of the tail",
            true,
            phys_equal(first, kept),
          );
          check(
            bool,
            "remove keeps the head of the tail",
            true,
            phys_equal(first, back),
          );
        /* The operations above require exactly these three lengths. */
        | _ => fail("expected two, three and two list elements")
        };
      },
    ),
    test_case(
      "JIT profiling counts nodes only when requested",
      `Quick,
      () => {
        module Js = Js_of_ocaml.Js;
        let global = Js.Unsafe.global;
        let flag = "hazelJitMeasureNodes";
        let previous: Js.Unsafe.any = Js.Unsafe.get(global, flag);
        let profile: Js.Unsafe.any = Js.Unsafe.get(global, "hazelJit");
        let check_profile = (name, enabled) => {
          Js.Unsafe.set(global, flag, Js.bool(enabled));
          let src =
            def(
              ~name,
              ~update="fun m -> fun a -> Pure(m + a)",
              /* Distinct bodies prevent a hit in the definition cache. */
              ~view={|fun m -> Pure(Text("|} ++ name ++ {|"))|},
              "^^livelit(^" ++ name ++ "(4))",
            );
          ignore(compile_definition(src, name));
          let compiles: Js.Unsafe.any =
            Js.Unsafe.get(Js.Unsafe.get(global, "hazelJit"), "compiles");
          let n: int = Js.Unsafe.get(compiles, "length");
          check(int, "recorded compilation", enabled ? 2 : 1, n);
          let count: Js.Unsafe.any =
            Js.Unsafe.get(Js.Unsafe.get(compiles, n - 1), "nodes");
          if (enabled) {
            let nodes: int =
              Js.Unsafe.get(Js.Unsafe.get(compiles, n - 1), "nodes");
            check(bool, "counted nodes", true, nodes > 0);
          } else {
            check(
              bool,
              "skipped traversal",
              true,
              Js.Unsafe.strict_equals(count, Js.Unsafe.inject(Js.null)),
            );
          };
        };
        Exn.protect(
          ~finally=
            () => {
              Js.Unsafe.set(global, flag, previous);
              Js.Unsafe.set(global, "hazelJit", profile);
            },
          ~f=
            () => {
              Js.Unsafe.set(global, "hazelJit", Js.null);
              check_profile("quietprofile", false);
              check_profile("verboseprofile", true);
            },
        );
      },
    ),
    test_case(
      "a stuck update cannot produce a compiled answer",
      `Quick,
      () => {
        let src =
          def(
            ~name="divide",
            ~update="fun m -> fun a -> Pure(m / a)",
            ~view={|fun m -> Pure(Text("divide"))|},
            "^^livelit(^divide(4))",
          );
        let value = defined_value(src, "divide");
        let v = compile_definition(src, "divide");
        let run = a => (
          UserLivelitEval.update_effects(value, an_int(4), an_int(a)),
          HazelJitValue.call_update(v, an_int(4), an_int(a)),
        );
        let (normal, compiled) = run(2);
        check(
          Test_Evaluator_Prelude.dhexp_typ,
          "supported division",
          fst(require_ok(normal)),
          require_ok(compiled),
        );
        let (stuck, compiled) = run(0);
        check(
          Test_Evaluator_Prelude.dhexp_typ,
          "division leaves a dynamic error hole",
          IdTagged.FreshGrammar.Exp.(
            dynamic_error_hole(
              bin_op(Int(Divide), int(4), int(0)),
              DivideByZero,
            )
          ),
          fst(require_ok(stuck)),
        );
        switch (compiled) {
        | Error(_) => ()
        | Ok(_) => fail("compiled division by zero returned a model")
        };
      },
    ),
    test_case(
      "variant changes preserve distinct instantiations of the same constructor",
      `Quick,
      () => {
        let exercise = (model, initial, updated) => {
          let src =
            Printf.sprintf(
              {|let ^choice = {
            type Choice(a) = + Empty + Full(a);
            type Model = %s; type Action = Int; type Expansion = Int;
            let init = Pure(%s);
            let update = fun m -> fun a -> Pure(%s);
            let view = fun m -> Pure(Text("choice"));
            let expand = fun m -> 0
          } in ^^livelit(^choice(%s))|},
              model,
              initial,
              updated,
              initial,
            );
          let value = defined_value(src, "choice");
          let v = compile_definition(src, "choice");
          let initial =
            fst(require_ok(UserLivelitEval.init_effects(value)));
          let step =
            compare_step(
              value,
              v,
              Test_Evaluator_Prelude.testable_exp(
                ~ignore_constructor_types=true,
                (),
              ),
              "variant payload",
            );
          ignore(step(step((initial, initial), 1), 2));
        };
        exercise("Choice(Float)", "Empty", "Full(float_of_int(a))");
        exercise(
          "(Choice(Int), Choice(Float))",
          "(Empty, Empty)",
          "(Full(a), Full(float_of_int(a)))",
        );
      },
    ),
    test_case(
      "untyped whole Float button actions require fallback",
      `Quick,
      () => {
        let src = {|let ^button = {
        type Model = Int; type Action = Float; type Expansion = Int;
        let init = Pure(0);
        let update = fun m -> fun a -> Pure(int_of_float(a));
        let view = fun m -> Pure(Button([OnClick(2.0)], [Text("go")]));
        let expand = fun m -> m
      } in ^^livelit(^button(0))|};
        let value = defined_value(src, "button");
        ignore(
          require_ok(UserLivelitEval.view(~use=Id.mk(), value, an_int(0))),
        );
        let v = compile_definition(src, "button");
        switch (HazelJitValue.call_view_why(v, an_int(0))) {
        | Error(Model(why) | Call(why)) => fail(why)
        | Ok(js) =>
          switch (HazelJitValue.answer_of(v, js)) {
          | Ok(_) => fail("untyped button action decoded")
          | Error(why) =>
            check(
              bool,
              why,
              true,
              String.is_substring(why, ~substring="no numeric type"),
            )
          }
        };
        let old = HazelJitValue.enabled^;
        Exn.protect(
          ~finally=() => HazelJitValue.enabled := old,
          ~f=
            () => {
              HazelJitValue.enabled := true;
              check(
                list(string),
                "Float action writeback",
                ["^button(2)"],
                click(src),
              );
              check(
                list(string),
                "Int action writeback",
                ["^ctr(4)"],
                click(counter("^^livelit(^ctr(3))")),
              );
            },
        );
      },
    ),
    test_case(
      "whole numbers with unresolved payload types agree or refuse",
      `Quick,
      () => {
        let exercise = declarations => {
          let src =
            Printf.sprintf(
              {|let ^floats = {
          %s
          type Action = Int; type Expansion = Int;
          let init = Pure([]);
          let update = fun m -> fun a -> Pure([float_of_int(a)]);
          let view = fun m -> Pure(Text("floats"));
          let expand = fun m -> 0
        } in ^^livelit(^floats([]))|},
              declarations,
            );
          let value = defined_value(src, "floats");
          let initial =
            fst(require_ok(UserLivelitEval.init_effects(value)));
          let expected =
            fst(
              require_ok(
                UserLivelitEval.update_effects(value, initial, an_int(2)),
              ),
            );
          let v = compile_definition(src, "floats");
          switch (HazelJitValue.call_update(v, initial, an_int(2))) {
          | Ok(decoded) =>
            check(
              Test_Evaluator_Prelude.dhexp_typ,
              declarations,
              expected,
              decoded,
            )
          | Error(why) =>
            check(
              bool,
              why,
              true,
              String.is_substring(why, ~substring="no numeric type"),
            )
          };
        };
        exercise(
          "type T0 = Float; type T1 = T0; type T2 = T1; type T3 = T2; type T4 = T3; type T5 = T4; type T6 = T5; type T7 = T6; type T8 = T7; type Model = [T8];",
        );
        exercise("module H = { type T = Float }; type Model = [H.T];");
      },
    ),
    test_case(
      "a nested Model cannot change the decoded type of an update", `Quick, () => {
      List.iter(
        [
          "type Model = Int; module Inner = { type Model = Float };",
          "module Inner = { type Model = Float }; type Model = Int;",
          "type T = Int; type Model = T; module Inner = { type T = Float };",
        ],
        ~f=members => {
          let src =
            Printf.sprintf(
              {|let ^outer = {
        %s
        type Action = Int; type Expansion = Int;
        let init = Pure(0);
        let update = fun m -> fun a -> Pure(m + a);
        let view = fun m -> Pure(Text(string_of_int(m)));
        let expand = fun m -> m
      } in ^^livelit(^outer(0))|},
              members,
            );
          let value = defined_value(src, "outer");
          let expected =
            fst(
              require_ok(
                UserLivelitEval.update_effects(value, an_int(0), an_int(1)),
              ),
            );
          let v = compile_definition(src, "outer");
          check(
            Test_Evaluator_Prelude.dhexp_typ,
            "outer Model",
            expected,
            require_ok(HazelJitValue.call_update(v, an_int(0), an_int(1))),
          );
        },
      )
    }),
    test_case(
      "unsupported Boolean helpers cannot turn false into a truthy function",
      `Quick,
      () => {
        let src = {|let ^flagtest = {
        type Model = Int; type Action = Int; type Expansion = Int;
        let flag = string_of_float(1.5) == "never";
        let init = Pure(0);
        let update = fun m -> fun a -> Pure(m + a);
        let view = fun m -> Pure(Text(if flag then "wrong" else "correct"));
        let expand = fun m -> m
      } in ^^livelit(^flagtest(0))|};
        let value = defined_value(src, "flagtest");
        let expected =
          require_ok(UserLivelitEval.view(~use=Id.mk(), value, an_int(0)));
        switch (try_compile_definition(src, "flagtest")) {
        | Error(why) =>
          check(
            bool,
            why,
            true,
            String.is_substring(why, ~substring="string_of_float"),
          )
        | Ok(v) =>
          let command = compiled_view_command(v, an_int(0));
          check(
            Test_Evaluator_Prelude.testable_exp(
              ~ignore_constructor_types=true,
              (),
            ),
            "same branch",
            expected,
            require_ok(UserLivelitEval.view_of_command(command)),
          );
        };
      },
    ),
    test_case(
      "an unused unsupported function leaves the view compilable",
      `Quick,
      () => {
        let src = {|let ^helpertest = {
        type Model = Int; type Action = Int; type Expansion = Int;
        let print = fun f -> string_of_float(f);
        let init = Pure(0);
        let update = fun m -> fun a -> Pure(m + a);
        let view = fun m -> Pure(Text(string_of_int(m)));
        let expand = fun m -> m
      } in ^^livelit(^helpertest(0))|};
        let v = compile_definition(src, "helpertest");
        ignore(compiled_view_command(v, an_int(0)));
      },
    ),
    test_case(
      "printing a Float takes the interpreter path",
      `Quick,
      () => {
        let src =
          def(
            ~name="printfloat",
            ~view={|fun m -> Pure(Text(string_of_float(1.5)))|},
            "^^livelit(^printfloat(0))",
          );
        let value = defined_value(src, "printfloat");
        ignore(
          require_ok(UserLivelitEval.view(~use=Id.mk(), value, an_int(0))),
        );
        switch (try_compile_definition(src, "printfloat")) {
        | Error(why) =>
          check(
            bool,
            why,
            true,
            String.is_substring(why, ~substring="string_of_float"),
          )
        | Ok(_) =>
          fail("Float printing now compiles; check agreement instead")
        };
      },
    ),
    test_case(
      "numeric boundary cases retain their Hazel types",
      `Quick,
      () => {
        let float = x => Exp.fresh(Atom(Float(x)));
        List.iter(
          [
            0.0,
            (-0.0),
            1.0,
            1.5,
            Float.nan,
            Float.infinity,
            Float.neg_infinity,
          ],
          ~f=x =>
          boundary(Typ.fresh(Atom(Float)), float(0.0), float(x))
        );
        List.iter(
          [
            "9007199254740991",
            "9007199254740992",
            "9007199254740993",
            "-9007199254740993",
          ],
          ~f=s =>
          boundary(
            Typ.fresh(Atom(Int)),
            an_int(0),
            Exp.fresh(Atom(Int(Bigint.of_string(s)))),
          )
        );
      },
    ),
    test_case(
      "compiled text counter constructs Pure and updates without fallback",
      `Quick,
      () => {
        let v =
          compile_definition(
            def(
              ~name="ctr",
              ~view={|fun m -> Pure(Text(string_of_int(m)))|},
              "^^livelit(^ctr(3))",
            ),
            "ctr",
          );
        let m = an_int(3);
        HazelJitValue.with_budget(() => {
          ignore(compiled_view_command(v, m));
          let updated =
            require_ok(HazelJitValue.call_update(v, m, an_int(1)));
          switch (Exp.term_of(updated)) {
          | Atom(Int(n)) =>
            check(string, "updated", "4", Bigint.to_string(n))
          /* Only an Int atom is the specified counter result. */
          | _ => fail("expected Int")
          };
        });
      },
    ),
    test_case(
      "compiled update preserves signed zero",
      `Quick,
      () => {
        let program = {|let ^zero = {
        type Model = Float; type Action = Float; type Expansion = Float;
        let init = Pure(0.0);
        let update = fun m -> fun a -> Pure(a);
        let view = fun m -> Pure(Text("zero"));
        let expand = fun m -> m
      } in ^^livelit(^zero(0.0))|};
        let v = compile_definition(program, "zero");
        let zero = f => Exp.fresh(Atom(Float(f)));
        let updated =
          HazelJitValue.with_budget(() =>
            require_ok(HazelJitValue.call_update(v, zero(0.0), zero(-0.0)))
          );
        switch (Exp.term_of(updated)) {
        | Atom(Float(f)) =>
          check(
            bool,
            "negative reciprocal",
            true,
            Float.equal(1.0 /. f, Float.neg_infinity),
          )
        /* A non-Float cannot preserve the sign of zero. */
        | _ => fail("expected Float")
        };
      },
    ),
    test_case(
      "compiler and runtime expose the same builtins",
      `Quick,
      () => {
        module Js = Js_of_ocaml.Js;
        let keys = functions => {
          let actual =
            Js.Unsafe.eval_string(
              "Object.entries(("
              ++ HazelJit.Runtime.source
              ++ ").b).filter(([k,v]) => (typeof v === 'function') === "
              ++ Bool.to_string(functions)
              ++ ").map(([k])=>k).sort().join(',')",
            );
          Js.to_string(actual);
        };
        let names = xs =>
          List.sort(xs, ~compare=String.compare) |> String.concat(~sep=",");
        check(
          string,
          "functions",
          names(HazelJit.Runtime.builtins),
          keys(true),
        );
        check(
          string,
          "constants",
          names(HazelJit.Runtime.constants),
          keys(false),
        );
      },
    ),
    test_case(
      "runtime and compiler agree on reserved label keys",
      `Quick,
      () => {
        module Js = Js_of_ocaml.Js;
        let round_trip =
          Js.Unsafe.eval_string(
            {|(r => label => {
          const tuple = r.b.from_lvs({h: {label, value: 7}, t: null});
          return [tuple.$l[0], r.b.to_lvs(tuple).h.label];
        })(|}
            ++ HazelJit.Runtime.source
            ++ ")",
          );
        List.iter(
          ["name", "1", "0", "length", "__proto__", "$l", "$length", "$"],
          ~f=label => {
            let answer =
              Js.Unsafe.fun_call(
                round_trip,
                [|Js.Unsafe.inject(Js.string(label))|],
              );
            let key = Js.to_string(Js.Unsafe.get(answer, 0));
            check(string, "encoded", HazelJit.label_key(label), key);
            check(
              string,
              "decoded",
              HazelJit.label_of_key(key),
              Js.to_string(Js.Unsafe.get(answer, 1)),
            );
          },
        );
      },
    ),
    test_case(
      "numeric labels keep tuple positions and integer zero converts to positive zero",
      `Quick,
      () => {
        module Js = Js_of_ocaml.Js;
        let run =
          Js.Unsafe.eval_string(
            {|(r => {
        const t = r.b.from_lvs({h:{label:"1", value:7}, t:{h:{label:"b", value:8}, t:null}});
        const l = r.b.to_lvs(t);
        return t[0] === 7 && t[1] === 8 && l.h.label === "1" && l.h.value === 7 && l.t.h.value === 8
          && 1 / r.b.float_of_int(-1 * 0) === Infinity;
      })(|}
            ++ HazelJit.Runtime.source
            ++ ")",
          );
        check(bool, "array indices and zero", true, Js.to_bool(run));
      },
    ),
    test_case(
      "a captured whole Float requests interpretation",
      `Quick,
      () => {
        let src =
          def(
            ~name="capture",
            ~model="Float",
            ~init="Pure(2.0)",
            ~update="fun m -> fun a -> Pure(m)",
            ~expand="fun m -> int_of_float(m)",
            ~view=
              {|fun m -> Pure(Input([OnInput(fun s -> int_of_float(m))]))|},
            "^^livelit(^capture(2.0))",
          );
        let v = compile_definition(src, "capture");
        let m = Exp.fresh(Atom(Float(2.0)));
        switch (
          HazelJitValue.with_budget(() => HazelJitValue.call_view_why(v, m))
        ) {
        | Error(Model(why) | Call(why)) => fail(why)
        | Ok(js) =>
          switch (HazelJitValue.answer_of(v, js)) {
          | Error(why) =>
            check(
              bool,
              "ambiguous capture",
              true,
              String.is_substring(why, ~substring="captured whole number"),
            )
          | Ok(_) => fail("handler silently accepted an untyped number")
          }
        };
      },
    ),
    test_case(
      "float identity, IEEE comparisons and integer zeros",
      `Quick,
      () => {
        module Js = Js_of_ocaml.Js;
        module F = IdTagged.FreshGrammar;
        let evaluate = term =>
          Js.Unsafe.eval_string(
            "(function($R) {"
            ++ compiled(term)
            ++ "})("
            ++ HazelJit.Runtime.source
            ++ ")",
          );
        let compare = (op, x, y) =>
          Js.to_bool(
            evaluate(
              Exp.fresh(BinOp(op, F.Exp.float(x), F.Exp.float(y))),
            ),
          );
        let matches = (x, y) => {
          let fn =
            evaluate(
              F.Exp.fn(F.Pat.float(x), F.Exp.bool(true), None, None),
            );
          let accepts =
            Js.Unsafe.eval_string(
              "(f => n => {try {return f(n)} catch (e) {if (!String(e).includes('no pattern matched')) throw e; return false}})",
            );
          let test = Js.Unsafe.fun_call(accepts, [|Js.Unsafe.inject(fn)|]);
          Js.to_bool(
            Js.Unsafe.fun_call(
              test,
              [|Js.Unsafe.inject(Js.number_of_float(y))|],
            ),
          );
        };
        List.iter(
          [
            (Float.nan, Float.nan, false),
            (0.0, (-0.0), true),
            ((-0.0), (-0.0), true),
            (1.5, 1.5, true),
          ],
          ~f=((x, y, ieee)) => {
            let same = Atom.equal(Float(x), Float(y));
            check(bool, "polymorphic", same, compare(Poly(Equals), x, y));
            check(bool, "pattern", same, matches(x, y));
            check(bool, "IEEE", ieee, compare(Float(Equals), x, y));
          },
        );
        check(
          bool,
          "nested floats and canonical integer zero",
          true,
          Js.to_bool(
            Js.Unsafe.eval_string(
              {|(r => !r.eq([0], [-0]) && r.eq([NaN], [NaN])
          && [r.imul(-1,0), r.idiv(1,-2), r.b.int_mod([-4,2]), r.b.int_of_float(-0.5)].every(n=>Object.is(n,0)))(|}
              ++ HazelJit.Runtime.source
              ++ ")",
            ),
          ),
        );
      },
    ),
    test_case(
      "to_lvs pairs replace a labeled field on extension",
      `Quick,
      () => {
        module Js = Js_of_ocaml.Js;
        let result =
          Js.Unsafe.eval_string(
            {|(r => {
  const pair = r.b.to_lvs(r.tup([1, 2], ["a", "b"])).h;
  const updated = r.ext(pair, r.tup([3], ["value"]));
  return updated.length === 2 && updated[0] === "a" && updated[1] === 3
    && updated.label === "a" && updated.value === 3;
})(|}
            ++ HazelJit.Runtime.source
            ++ ")",
          );
        check(bool, "value replaced in place", true, Js.to_bool(result));
      },
    ),
    test_case("Nat subtraction stops the run", `Quick, () =>
      check(
        bool,
        "an indet",
        true,
        has(Exp.fresh(BinOp(nat_minus, nat(1), nat(3))), "$R.indet("),
      )
    ),
    test_case("Int subtraction is compiled", `Quick, () =>
      check(
        bool,
        "isub",
        true,
        has(
          Exp.fresh(BinOp(int_minus, an_int(1), an_int(3))),
          "$R.isub(",
        ),
      )
    ),
    test_case("SInt arithmetic stops the run", `Quick, () =>
      check(
        bool,
        "a reach",
        true,
        has(Exp.fresh(BinOp(sint_plus, sint(1), sint(3))), "$R.reach("),
      )
    ),
  ];
};

/* A refusal is an action on the box. Redraw the same use after the click
   to check both the editor messages and what the student sees. */
let write_tests = {
  let page = (binding, handler) =>
    {|let ^page = { type Model = HTML; type Action = HTML -> HTML; type Expansion = HTML; let init = Pure(Text("hi")); let update = fun m -> fun f -> Pure(f(m)); let view = fun m -> Pure(m); let expand = fun m -> m } in |}
    ++ binding
    ++ {| ^^livelit(^page(Div([], [Text("0"), Button([OnClick(|}
    ++ handler
    ++ {|)], [Text("+")])])))|};
  /* The model is checked before any view or handler can run. */
  let invalid_model = src => {
    let (view, sent) = boxed(src);
    check(bool, "error before a click", true, view.error);
    check(list(string), "no edit", [], sent^);
    let message = H.unsafe_convert_exn(view.inline) |> Test_HazelDOM.shape;
    check(
      bool,
      message,
      true,
      String.is_substring(message, ~substring="closed model value"),
    );
  };
  let refused = (~broken=false, src, reason) => {
    let (p, info) = Test_LivelitProj.info_of_first_projector(src);
    let state =
      ref(
        LivelitProj.M.init(
          Exp(Test_LivelitProj.exp_info(info).user_term),
          p.syntax,
        )
        |> Option.value_exn
        |> fst,
      );
    let sent = ref(0);
    let draw = info =>
      Test_LivelitProj.projector_view(
        ~state,
        ~on_syntax=_ => incr(sent),
        info,
        p,
      );
    let click_button = (v: ProjectorBase.View.t) =>
      H.User_actions.click_on(
        H.select_first_exn(
          H.unsafe_convert_exn(v.inline),
          ~selector="button",
        ),
      );
    let info' =
      broken
        ? {
          ...info,
          utility: {
            ...info.utility,
            lift_syntax: (~inline as _, _, _) => None,
          },
        }
        : info;
    click_button(draw(info'));
    check(int, "no SetSyntax", 0, sent^);
    let view = draw(info);
    check(bool, "error on redraw", true, view.error);
    let message =
      H.select_first_exn(
        H.unsafe_convert_exn(view.inline),
        ~selector=".livelit-error",
      )
      |> Test_HazelDOM.shape;
    check(
      bool,
      message,
      true,
      String.is_substring(message, ~substring=reason),
    );
    if (broken) {
      click_button(view);
      check(int, "retry writes once", 1, sent^);
      check(bool, "retry clears message", false, draw(info).error);
    };
  };
  let closed = shadow => {
    let source = use =>
      "let helper = fun n -> n + 10 in "
      ++ def(
           ~name="page",
           ~model="Int -> Int",
           ~init="Pure(fun n -> n)",
           ~update="fun m -> fun a -> Pure(fun n -> helper(n))",
           ~view=
             {|fun m -> Pure(Button([OnClick(1)], [Text(string_of_int(m(1)))]))|},
           ~expand="fun m -> m(1)",
           shadow ++ " ^^livelit(" ++ use ++ ")",
         );
    let after = List.hd_exn(click(source("^page(fun n -> n)")));
    check(
      bool,
      "capture written in",
      false,
      String.is_substring(after, ~substring="helper"),
    );
    check(
      string,
      "redraw runs the closed function",
      "button('11')",
      Test_HazelDOM.shape(drawn(source(after))),
    );
  };
  [
    test_case("model with free x", `Quick, () =>
      invalid_model(page({|let x = "hello" in|}, "fun h -> Text(x)"))
    ),
    test_case("model handler captures an outer livelit", `Quick, () =>
      invalid_model(counter(page("", "fun h -> let _ = ^ctr(3) in h")))
    ),
    test_case("model with free greet", `Quick, () =>
      invalid_model(page({|let greet = fun h -> Text("hello") in|}, "greet"))
    ),
    test_case("closed helper", `Quick, () => closed("")),
    test_case("shadowed helper", `Quick, () =>
      closed("let helper = fun n -> n + 100 in")
    ),
    test_case("failed conversion and retry", `Quick, () =>
      refused(
        ~broken=true,
        counter("^^livelit(^ctr(3))"),
        "converted to code",
      )
    ),
    test_case("failed update", `Quick, () =>
      refused(
        loop
        ++ " "
        ++ def(
             ~name="bad",
             ~update="fun m -> fun a -> Pure(loop(a))",
             ~view={|fun m -> Pure(Button([OnClick(1)], [Text("go")]))|},
             "^^livelit(^bad(0))",
           ),
        "too long",
      )
    ),
  ];
};

/* Replay the actual SetSyntax output as the next input. Shadow k only
   at the use, so a lookup in the wrong environment changes the result. */
let event_laws = {
  Test_Evaluator_Prelude.(
    QuickAndSlow.law(
      ~quick=3,
      ~count=15,
      "slider writes closed values and respects definition scope across events",
      QCheck.(
        quad(int_bound(8), int_bound(80), int_bound(80), int_bound(80))
      ),
      ((offset, start, a, b)) => {
        let k = offset + 1;
        let source = (shadow, body) =>
          Printf.sprintf("let k = %d in ", k)
          ++ def(
               ~name="pct",
               ~update="fun m -> fun a -> Pure(a + k)",
               ~expand="fun m -> m + k",
               ~view=
                 {|fun m -> Pure(Div([], [Input([Type("range"), Min("0"), Max("100"), Value(string_of_int(m)), OnInput(fun s -> int_of_string(s))]), Text(string_of_int(m + k))]))|},
               (shadow ? "let k = 99 in " : "") ++ body,
             );
        let inspect = (use, value) => {
          let model =
            Test_LivelitProj.model_of(Exp(AtOnce.exp(use)))
            |> Option.value_exn;
          check(bool, use, true, UserLivelit.runtime_model_value(model));
          check(list(string), "closed", [], Exp.free_vars(model));
          let result = shadow =>
            evaluate(elaborate(AtOnce.exp(source(shadow, use))));
          let view = shadow =>
            Test_HazelDOM.shape(
              drawn(source(shadow, "^^livelit(" ++ use ++ ")")),
            );
          check(
            dhexp_typ,
            use,
            parse_exp(Int.to_string(value + k)),
            result(false),
          );
          check(
            dhexp_typ,
            "shadowed expansion",
            result(false),
            result(true),
          );
          check(string, "shadowed view", view(false), view(true));
        };
        let initial = Printf.sprintf("^pct(%d)", start);
        inspect(initial, start);
        let _ =
          List.fold(
            [a, b],
            ~init=initial,
            ~f=(use, input) => {
              let src = source(true, "^^livelit(" ++ use ++ ")");
              module Js = Js_of_ocaml.Js;
              let count = member =>
                Js.float_of_number(
                  Js.Unsafe.eval_string(
                    "globalThis.hazelJit?.counts['"
                    ++ member
                    ++ " compiled'] || 0",
                  ),
                );
              let run = enabled => {
                let old = HazelJitValue.enabled^;
                Exn.protect(
                  ~finally=() => HazelJitValue.enabled := old,
                  ~f=
                    () => {
                      HazelJitValue.enabled := enabled;
                      fire(src, "input", node =>
                        H.User_actions.input_text(
                          node,
                          ~text=Int.to_string(input),
                        )
                      );
                    },
                );
              };
              let interpreted = run(false);
              let views = count("view");
              let before = count("update");
              let compiled = run(true);
              check(
                bool,
                "compiled view ran",
                true,
                Float.(count("view") > views),
              );
              check(
                bool,
                "compiled update ran",
                true,
                Float.(count("update") > before),
              );
              check(
                list(string),
                "same handler writeback",
                interpreted,
                compiled,
              );
              switch (compiled) {
              | [written] =>
                check(
                  string,
                  "writeback",
                  Printf.sprintf("^pct(%d)", input + k),
                  written,
                );
                inspect(written, input + k);
                written;
              | _ => fail(src)
              };
            },
          );
        true;
      },
    )
  );
};

let tests = (
  "UserLivelitProj",
  draw_tests
  @ event_tests
  @ event_laws
  @ write_tests
  @ error_tests
  @ shape_tests
  @ key_tests
  @ init_tests
  @ cache_tests
  @ effect_tests
  @ foreign_tests
  @ splice_ref_type_tests
  @ splice_store_tests
  @ jit_tests,
);
