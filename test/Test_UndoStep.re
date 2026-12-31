open Alcotest;
open Haz3lcore;
open Web;

/* The rule for which edits share an undo step (UndoStep), through History with
   real actions and a clock the test sets. */

[@deriving show({ with_path: false })]
type event =
  | Do(Page.Update.t)
  | Wait(float);

let act = (a: Action.t): event => Do(Globals(ActiveEditor(a)));
let insert = (s: string): event => act(Insert(s));
let typed = (s: string): list(event) =>
  List.map(Token.to_list(s), ~f=insert);
let backspace = act(Destruct(Local(Left, ByChar)));
let delete = act(Destruct(Local(Right, ByChar)));
let left = act(Move(Local(Left, ByChar)));
let right = act(Move(Local(Right, ByChar)));
let times = (n: int, e: event): list(event) => List.init(n, ~f=_ => e);
let pause = Wait(UndoStep.pause_ms);

let calculate = (~is_edited=true, m: History.Model.t): History.Model.t =>
  History.Update.calculate(
    ~schedule_action=_ => (),
    ~is_edited,
    ~dynamics=false,
    m,
  );

/* Events come 100 ms apart, each calculated as in the app. */
let run = (~start=?, events: list(event)): History.Model.t => {
  let m =
    switch (start) {
    | Some(m) => m
    | None => Test_Undo.mk_model()
    };
  List.fold(
    events,
    ~init=(m, 0.),
    ~f=((m, now), event) => {
      let now = now +. 100.;
      switch (event) {
      | Wait(ms) => (m, now +. ms)
      | Do(a) => (calculate(Test_Undo.apply_at(~now, m, a)), now)
      };
    },
  )
  |> fst;
};

let state = (m: History.Model.t): Editor.Model.state =>
  Page.Update.get_editor(m.current).editor.state;

/* The program with its caret, without holes. */
let shown = (m: History.Model.t): string =>
  Printer.of_zipper(
    ~holes="",
    ~concave_holes="",
    ~caret="|",
    Zipper.clear_unparsed_buffer(state(m).zipper),
  );

let rec unwind = (m: History.Model.t): list(History.Model.t) =>
  List.is_empty(m.undo_stack)
    ? []
    : {
      let m = Test_Undo.apply(m, Test_Undo.undo);
      [m, ...unwind(m)];
    };
let rec rewind = (m: History.Model.t): list(History.Model.t) =>
  List.is_empty(m.redo_stack)
    ? []
    : {
      let m = Test_Undo.apply(m, Test_Undo.redo);
      [m, ...rewind(m)];
    };

/* What each undo in turn shows. */
let undos = (name: string, events: list(event), expected: list(string)) =>
  test_case(name, `Quick, () =>
    check(
      list(string),
      "each undo",
      expected,
      List.map(unwind(run(events)), ~f=shown),
    )
  );

let text_area = (text: string): Segment.t =>
  Parser.to_segment(
    ~root=Exp,
    "\"" ++ Util.StringUtil.escape_linebreaks(text) ++ "\"",
  )
  |> Option.value_exn;
/* The text area projector's whole new text, as a key press in it commits. */
let commit = (text: string): event =>
  act(Project(SetSyntax(0, TextArea, text_area(text))));
/* "ab" and an empty line in a text area, with nothing to undo. */
let with_text_area = (): History.Model.t => {
  ...run(typed("\"ab") @ [act(Project(NewlineInString))]),
  undo_stack: [],
  tail: None,
};
/* "5" shown as a slider, with nothing to undo. */
let with_slider = (): History.Model.t => {
  CodeWithStatics.StaticsDebounce.force_on_next := true;
  let m = run(typed("5"));
  CodeWithStatics.StaticsDebounce.force_on_next := true;
  let m = calculate(m);
  {
    ...run(~start=m, [act(Project(SetIndicated(Specific(Slider))))]),
    undo_stack: [],
    tail: None,
  };
};
/* Pressing the mouse on it, and the ticks of a drag to these values. */
let press = act(Project(Focus(0, Slider, None)));
let drag = (values: list(int)): list(event) =>
  List.map(values, ~f=n =>
    act(
      Project(
        SetSyntax(
          0,
          Slider,
          Option.value_exn(Parser.to_segment(~root=Exp, Int.to_string(n))),
        ),
      ),
    )
  );
let switch_to = (i: int): event => Do(Editors(Scratch(SwitchSlide(i))));

/* What the slider stands for. */
let shown_value = (m: History.Model.t): string =>
  Printer.of_segment(
    ~holes="",
    ~refractors=[],
    Zipper.zip(state(m).zipper),
  );

let steps = (m: History.Model.t): list(UndoStep.t) =>
  List.map(m.undo_stack, ~f=e => e.model.step);

/* Edit sequences supply tokens and damaged programs. Here each character
   has a time and a pause can separate any two runs. */
let events = {
  open QCheck.Gen;
  let block =
    oneof_weighted([
      (4, map(typed, oneof_list(Test_EditSequence.fragments))),
      (1, map(s => [act(Paste(s))], Test_EditSequence.source())),
      (2, map(n => times(n, backspace), int_range(1, 6))),
      (
        3,
        map(
          e => [e],
          oneof_list([
            left,
            right,
            delete,
            pause,
            act(Select(Resize(Local(Left, ByChar)))),
            act(Format(Pretty)),
            act(Cut),
          ]),
        ),
      ),
    ]);
  QCheck.make(
    ~print=QCheck.Print.list(show_event),
    ~shrink=QCheck.Shrink.list,
    map(List.concat, list_size(int_range(4, 60), block)),
  );
};

/* Begin with an edit so the first undoable state is known. */
let visit = events => {
  let step = ((m, now, seen), e) => {
    let now = now +. 100.;
    switch (e) {
    | Wait(ms) => (m, now +. ms, seen)
    | Do(a) =>
      switch (Test_Undo.apply_at(~now, m, a)) {
      | next =>
        let next = calculate(next);
        (next, now, [state(next), ...seen]);
      | exception (Action.Failure.Exception(_)) => (m, now, seen)
      }
    };
  };
  let m = Test_Undo.mk_model();
  let (last, _, seen) =
    List.fold(
      [insert("1"), ...events],
      ~init=(m, 0., [state(m)]),
      ~f=step,
    );
  (m, last, seen);
};

/* Undo returns to the first editor state, and redo to the last. */
let endpoints = (first, last, back, forth) =>
  phys_equal(state(List.last_exn(back)), state(first))
  && phys_equal(state(List.last_exn(forth)), state(last));

/* Every stop in either direction was visited by the actual edits. */
let visited = (seen, stops) =>
  List.for_all(stops, ~f=m => List.mem(seen, state(m), ~equal=phys_equal));

let round_trip = events => {
  let (first, last, seen) = visit(events);
  let back = unwind(last);
  let forth = rewind(List.last_exn(back));
  if (!endpoints(first, last, back, forth)) {
    QCheck.Test.fail_report("endpoints");
  };
  if (List.length(back) != List.length(forth)) {
    QCheck.Test.fail_report("as many redos as undos");
  };
  if (!visited(seen, back @ forth)) {
    QCheck.Test.fail_report("visited");
  };
  true;
};

/* Every word starts with the next letter in the field. Its second
   letter distinguishes a genuine insertion before it from one after it. */
let words =
  QCheck.(
    make(
      ~print=Print.string,
      Gen.(
        map(
          s => "ac" ++ s,
          string_size(~gen=char_range('a', 'c'), int_range(0, 8)),
        )
      ),
    )
  );

/* Typing a word before an identical letter and backspacing over it takes two steps. */
let two_steps = (word, m) =>
  Poly.equal(steps(m), [UndoStep.Erased(Left), Typed(word)]);

let field_round_trip = word => {
  let at = i => commit(String.prefix(word, i) ++ "ab\n");
  let n = String.length(word);
  let typing = List.init(n, ~f=i => at(i + 1));
  let erasing = List.init(n, ~f=i => at(n - 1 - i));
  let m = run(~start=with_text_area(), typing @ erasing);
  if (!two_steps(word, m)) {
    QCheck.Test.fail_report("two_steps");
  };
  true;
};

let tests = (
  "UndoStep",
  Test_Undo.with_stores(
    [
      undos(
        "typing is undone a word at a time",
        typed("let x = 12 in x+1"),
        ["let x = 12 in|", "let x = 12|", "let x =|", "let x|", "let|", "|"],
      ),
      undos(
        "a word that passes through a keyword is one step",
        typed("letter"),
        ["|"],
      ),
      undos(
        "a pause ends a step, also inside a word",
        typed("wo") @ [pause] @ typed("rd"),
        ["wo|", "|"],
      ),
      undos(
        "a line break begins a step, and the next word joins it",
        typed("1 +\n\n23"),
        ["1 +\n|", "1 +|", "1|", "|"],
      ),
      undos(
        "erasing is one step, apart from the typing on either side",
        typed("abcd") @ times(3, backspace) @ typed("xy"),
        ["a|", "abcd|", "|"],
      ),
      undos(
        "erasing back over a form is one step",
        typed("let x = 1 in x") @ times(6, backspace),
        [
          "let x = 1 in x|",
          "let x = 1 in|",
          "let x = 1|",
          "let x =|",
          "let x|",
          "let|",
          "|",
        ],
      ),
      undos(
        "erasing the other way is another step",
        typed("abcd") @ times(2, left) @ [backspace, delete, delete],
        ["a|cd", "ab|cd", "|"],
      ),
      undos(
        "erasing by word is a step each time",
        typed("ab cd") @ times(2, act(Destruct(Local(Left, ByToken)))),
        ["ab |", "ab cd|", "ab|", "|"],
      ),
      undos(
        "a focus change ends a step even when the same cell regains focus",
        typed("ab")
        @ [
          Do(MakeActive(Assistant)),
          Do(MakeActive(Scratch(Cell(MainEditor)))),
        ]
        @ typed("c"),
        ["ab|", "|"],
      ),
      undos(
        "a caret move ends a step, even one that returns",
        typed("ab") @ [left, right] @ typed("c"),
        ["ab|", "|"],
      ),
      undos(
        "a caret move inside a word ends a step too",
        typed("abcd")
        @ times(2, left)
        @ typed("x")
        @ [left, right]
        @ typed("y"),
        ["abx|cd", "ab|cd", "|"],
      ),
      undos(
        "so does a click where the caret is",
        typed("ab")
        @ [
          act(
            Move(
              Point(
                {
                  row: 0,
                  col: 2,
                },
                None,
              ),
            ),
          ),
        ]
        @ typed("c"),
        ["ab|", "|"],
      ),
      undos(
        "typing over a selection is a step",
        typed("ab")
        @ [act(Select(Resize(Local(Left, ByChar))))]
        @ typed("cd"),
        /* back to the selected b */
        ["a|b", "|"],
      ),
      undos(
        "words in a string are steps, and its closing quote comes with the first",
        typed("\"one two\""),
        ["\"one|\"", "|"],
      ),
      undos(
        "paste and formatting are steps, and the typing around them too",
        typed("1+")
        @ [act(Paste("2")), act(Paste("3")), act(Format(Pretty))]
        @ typed("4"),
        ["1 + 23|", "1+23|", "1+2|", "1+|", "|"],
      ),
      test_case(
        "accepting a completion is a step",
        `Quick,
        () => {
          CodeWithStatics.StaticsDebounce.force_on_next := true;
          let m = run(typed("th"));
          CodeWithStatics.StaticsDebounce.force_on_next := true;
          let m = calculate(m);
          check(
            bool,
            "a completion is suggested",
            true,
            Selection.is_buffer(state(m).zipper.selection),
          );
          let accepted = run(~start=m, [act(Buffer(Accept))]);
          check(string, "accepted", "theorem |", shown(accepted));
          check(
            list(string),
            "undone on its own",
            ["th|", "|"],
            List.take(List.map(unwind(accepted), ~f=shown), 2),
          );
          let m = run(~start=m, typed("e"));
          check(
            string,
            "a suggestion that is typed past does not end the step",
            "|",
            shown(Test_Undo.apply(m, Test_Undo.undo)),
          );
        },
      ),
      test_case(
        "an update that is no edit does not end a step",
        `Quick,
        () => {
          let quiet = [
            Do(Globals(SetMetaDown(true))),
            Do(Globals(SetMetaDown(false))),
            Do(Refresh),
          ];
          let m = run(typed("ab") @ quiet @ typed("cd"));
          check(int, "one step", 1, Test_Undo.undo_len(m));
        },
      ),
      test_case(
        "typing after an undo begins a step and clears redo",
        `Quick,
        () => {
          let m = run(typed("ab cd") @ [Do(Test_Undo.undo)] @ typed("e"));
          check(int, "no redo", 0, Test_Undo.redo_len(m));
          check(
            list(string),
            "each undo",
            ["ab|", "|"],
            List.map(unwind(m), ~f=shown),
          );
        },
      ),
      test_case(
        "leaving the slide ends a word even after returning",
        `Quick,
        () => {
          let two = run([Do(Editors(Scratch(AddSlide)))]);
          let m =
            run(
              ~start={
                ...two,
                undo_stack: [],
                tail: None,
              },
              typed("a") @ [switch_to(0), switch_to(1)] @ typed("b"),
            );
          check(int, "two words", 2, Test_Undo.undo_len(m));
        },
      ),
      test_case(
        "typing on another slide begins a step",
        `Quick,
        () => {
          let start = run(typed("1") @ [Do(Editors(Scratch(AddSlide)))]);
          let start = {
            ...start,
            undo_stack: [],
            tail: None,
          };
          let m =
            run(
              ~start,
              typed("a") @ [switch_to(0)] @ typed("2") @ typed("3"),
            );
          check(int, "a step on each slide", 2, Test_Undo.undo_len(m));
        },
      ),
      test_case(
        "typing in every kind of exercise follows the same rule",
        `Slow,
        () => {
          let one_step = (name, current: Page.Model.t) => {
            let start: History.Model.t = {
              current,
              undo_stack: [],
              redo_stack: [],
              tail: None,
            };
            let m = run(~start=calculate(start), typed("ab"));
            check(int, name, 1, Test_Undo.undo_len(m));
          };
          one_step("code", Test_UndoLaw.exercise(`Code));
          one_step("theorem", Test_UndoLaw.exercise(`Theorem));
          one_step("derivation", Test_UndoLaw.exercise(`Derivation));
          one_step(
            "tutorial",
            {
              ...OneLessonPage.first(),
              selection: Tutorial(Cell(YourImpl, MainEditor)),
            },
          );
        },
      ),
      test_case(
        "typing in a text area follows the same rule",
        `Quick,
        () => {
          let m =
            run(
              ~start=with_text_area(),
              List.map(
                [
                  "ab\nc",
                  "ab\ncd",
                  "ab\ncd ",
                  "ab\ncd e",
                  "ab\ncd e\n",
                  /* back at the start: the field's caret has moved */
                  "xab\ncd e\n",
                  "xyab\ncd e\n",
                  /* erased */
                  "xab\ncd e\n",
                  "ab\ncd e\n",
                  /* pasted */
                  "paste ab\ncd e\n",
                ],
                ~f=commit,
              ),
            );
          check(
            list(string),
            "steps, newest first",
            [
              "Other",
              "(Erased Left)",
              "(Typed xy)",
              "(Typed\"\\n\")",
              "(Typed\" e\")",
              "(Typed cd)",
            ],
            List.map(steps(m), ~f=s =>
              Sexp.to_string(UndoStep.sexp_of_t(s))
            ),
          );
        },
      ),
      test_case("one drag of a slider is one step", `Quick, () =>
        check(
          list(string),
          "each undo",
          ["^^slider(5)"],
          List.map(
            unwind(
              run(
                ~start=with_slider(),
                [press, ...drag(List.init(30, ~f=i => 6 + i))],
              ),
            ),
            ~f=shown_value,
          ),
        )
      ),
      test_case(
        "each drag is a step, however soon the next begins", `Quick, () =>
        check(
          list(string),
          "each undo",
          ["^^slider(7)", "^^slider(5)"],
          List.map(
            unwind(
              run(
                ~start=with_slider(),
                [press, ...drag([6, 7])] @ [press, ...drag([8, 9])],
              ),
            ),
            ~f=shown_value,
          ),
        )
      ),
      test_case("a pause in a drag ends the step", `Quick, () =>
        check(
          list(string),
          "each undo",
          ["^^slider(7)", "^^slider(5)"],
          List.map(
            unwind(
              run(
                ~start=with_slider(),
                [press, ...drag([6, 7])] @ [pause, ...drag([8, 9])],
              ),
            ),
            ~f=shown_value,
          ),
        )
      ),
      test_case(
        "the cap counts steps",
        `Slow,
        () => {
          let words = History.capped_undo_stack_size + 5;
          let m =
            List.fold(
              List.init(words, ~f=Fn.id),
              ~init=Test_Undo.mk_model(),
              ~f=(m, i) => {
                let now = Float.of_int(i) *. 2. *. UndoStep.pause_ms;
                Test_Undo.apply_at(~now, m, Test_Undo.insert("1"))
                |> Test_Undo.apply_at(~now, _, Test_Undo.insert("2"));
              },
            );
          check(
            int,
            "a full stack",
            History.capped_undo_stack_size,
            Test_Undo.undo_len(m),
          );
          let oldest = List.last_exn(m.undo_stack).model.step;
          check(
            bool,
            "of whole steps",
            true,
            Poly.equal(oldest, Typed("12")),
          );
        },
      ),
      test_case(
        "a replayed log makes the steps it was recorded with",
        `Quick,
        () => {
          let next = (m: Logged.Model.t) =>
            Logged.Update.update(
              ~import_log=_ => (),
              ~get_log_and=_ => (),
              ~schedule_action=_ => (),
              Globals(Log(NextLog)),
              m,
            ).
              model;
          let m: Logged.Model.t = {
            current: Test_Undo.mk_model(),
            future_log: [
              (0., Test_Undo.insert("a")),
              (100., Test_Undo.insert("b")),
              (5000., Test_Undo.insert("c")),
            ],
            past_log: [],
            replay_messages: [],
            replay_toggle: false,
          };
          let m = m |> next |> next |> next;
          check(
            list(string),
            "each undo",
            ["ab|", "|"],
            List.map(unwind(m.current), ~f=shown),
          );
        },
      ),
      /* #2986 */
      test_case(
        "opening another mode is not a step",
        `Slow,
        () => {
          let m =
            Test_Undo.apply(
              Test_Undo.mk_model(),
              Editors(SwitchMode(Documentation)),
            );
          check(int, "nothing to undo", 0, Test_Undo.undo_len(m));
          let m = Test_Undo.apply(m, Editors(ShowConfig(ColorScheme)));
          check(
            int,
            "nor after opening a setting",
            0,
            Test_Undo.undo_len(m),
          );
        },
      ),
    ]
    @ QuickAndSlow.law(
        ~quick=2,
        ~count=40,
        "a word before an equal letter and its erasure take two steps",
        words,
        field_round_trip,
      )
    @ QuickAndSlow.law(
        ~quick=1,
        ~count=60,
        "undo and redo visit only actual states and return to both endpoints",
        events,
        round_trip,
      ),
  ),
);
