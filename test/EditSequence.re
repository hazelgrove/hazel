/* Drive the same update and calculation as the scratch editor. In particular
   a Tab consults the current offer, a paste can reuse a copied segment, and
   a key after undo sees the restored editor. Keep the input independent of
   the interpreter so a failure can be replayed and shortened. */
open Haz3lcore;
open Web;

type key =
  | Edit(Action.t)
  | Tab
  | Undo
  | Redo
  | PasteClipboard;

let show_key =
  fun
  | Edit(a) => Action.show(a)
  | Tab => "Tab"
  | Undo => "Undo"
  | Redo => "Redo"
  | PasteClipboard => "Paste clipboard";

let show = keys => String.concat(~sep="; ", List.map(keys, ~f=show_key));
let zipper = (m: History.Model.t) =>
  Page.Update.get_editor(m.current).editor.state.zipper;

/* A crash in the editor and a mismatch observed after a key are
   different failures. Never run another key after either one. */
exception Mismatch(string, string, string);
let wrong = (kind, what, details) => raise(Mismatch(kind, what, details));

/* Check the state that each key leaves, before the next one can use
   a stale offset. A selection can reassemble the form at either end,
   so the offset belongs to the shard at that end. */
let check_caret = (z: Zipper.t) => {
  let check = (side, n, token) =>
    switch (token) {
    | Some(t) when n >= 0 && n + 2 <= Token.length(t) => ()
    | Some(_)
    | None =>
      wrong(
        "caret",
        side,
        Printf.sprintf(
          "Inner(%d) in %s after editing %S",
          n,
          Option.value_map(
            token,
            ~default="no token",
            ~f=Printf.sprintf("%S"),
          ),
          Printer.of_zipper(~holes="?", z),
        ),
      )
    };
  switch (z.selection.content, z.caret) {
  | ([], Outer) => ()
  | ([], Inner(n)) => check("inside token", n, Zipper.caret_token(z))
  | ([first, ..._] as content, _) =>
    let (left, right) = Zipper.char_selection_offsets(z);
    Option.iter(left, ~f=n =>
      check("left boundary", n, Piece.token_of(Piece.l_shard_of(first)))
    );
    Option.iter(right, ~f=n =>
      check(
        "right boundary",
        n,
        Piece.token_of(Piece.r_shard_of(List.last_exn(content))),
      )
    );
  };
};

/* Every stored probe target still occurs in the code, including under folds. */
let check_probe_targets = (~deferred_probes=?, seen, r: Refractors.t) => {
  let live = (kind, id) =>
    if (!Hashtbl.mem(seen, id)) {
      wrong("ids", "deleted " ++ kind ++ " target", Util.Id.to_string(id));
    };
  List.iter(r.manuals, ~f=((id, _)) => live("manual", id));
  Util.Id.Map.iter_keys(r.multis.ids, ~f=id => live("multi", id));
  /* Until statics catches up, the program drawer still belongs to the
     checked program. Only its checked tail may outlive the piece. */
  Util.Id.Map.iter_keys(r.multis.ephemerals, ~f=id =>
    if (!(
          Option.equal(Util.Id.equal, r.tail_target, Some(id))
          && Option.exists(deferred_probes, ~f=ids =>
               Util.Id.Map.mem(ids, id)
             )
        )) {
      live("ephemeral", id);
    }
  );
  Util.Id.Map.iter_keys(r.multis.suppressed, ~f=id => live("suppressed", id));
  List.iter(r.autoprobe_target, ~f=id => live("autoprobe", id));
  Option.iter(
    r.pending_probe_cursor,
    ~f=List.iter(~f=id => live("pending", id)),
  );
};

let iter_duplicate_ids = (~result=false, segment, ~f) =>
  ignore(PieceIds.pieces_by_id(~result, ~on_duplicate=f, segment));

let check_segment_ids = (~result=false, segment) =>
  PieceIds.pieces_by_id(
    ~result,
    segment,
    ~on_duplicate=(id, pieces) => {
      let show = p =>
        Printf.sprintf("%S", Printer.of_segment(~holes="?", [p]));
      wrong(
        "ids",
        "one id twice",
        Printf.sprintf(
          "%s on %s in %s",
          Util.Id.to_string(id),
          String.concat(~sep=" and ", List.map(pieces, ~f=show)),
          Printer.of_segment(~holes="?", segment),
        ),
      );
    },
  );

let check_ids = (~deferred_probes=?, ~result=false, z: Zipper.t) =>
  check_probe_targets(
    ~deferred_probes?,
    check_segment_ids(~result, Zipper.unselect_and_zip(z)),
    z.refractors,
  );

let empty_log_model: LogSidebar.Model.t = {
  messages: [],
  is_playing: false,
  current_step: 0,
  total_steps: 0,
  show_details: false,
};

let with_fake_dom = f => {
  module Js = Js_of_ocaml.Js;
  FakePage.with_props(
    FakePage.document(),
    [
      (
        "getElementById",
        Js.Unsafe.inject(
          Js.wrap_callback(id =>
            if (String.equal(Js.to_string(id), "ninja-keys")) {
              Js.Unsafe.obj([||]);
            } else {
              Js.Unsafe.inject(Js.null);
            }
          ),
        ),
      ),
    ],
    f,
  );
};

let page = (~inject=_ => Virtual_dom.Vdom.Effect.Ignore, m: History.Model.t) =>
  Page.View.view(
    ~log_model=empty_log_model,
    ~get_log_and=_ => (),
    ~inject,
    m.current,
  );

let page_node = m => with_fake_dom(() => page(m));
let view_page = m => ignore(page_node(m));

let scratch_cell = (m: History.Model.t): option(CellEditor.Model.t) =>
  switch (m.current.editors) {
  | Scratch(sm)
  | Documentation(sm) =>
    switch (List.nth(sm.scratchpads, sm.current)) {
    | Some({ kind: Code({ editor: cell, _ }), _ }) => Some(cell)
    | Some({ kind: Drv(_), _ })
    | None => None
    }
  | Exercises(_)
  | Config(_)
  | Tutorial(_) => None
  };

/* The value that the cell holds and shows, not a new evaluation */
let shown_value = (m: History.Model.t): option(Language.Exp.t) =>
  Option.bind(scratch_cell(m), ~f=cell =>
    EvalResult.Model.get_value(cell.result)
  );

/* Scratch no longer keeps a second editor. Give its value to the
   exercise result row, with only that display left to calculate. */
let selectable_result = ({ editor, result }: CellEditor.Model.t) => {
  let refractors = editor.editor.state.zipper.refractors;
  let row =
    EvalResult.Update.calculate(
      ~settings=Util.Calc.get_saved_exc(result.cached_settings),
      ~result_row=true,
      ~last_expression=editor.editor.syntax.last_expression,
      ~tail=refractors.tail_target,
      ~stepping=refractors.stepping,
      ~queue_worker=
        Some(
          _ => Alcotest.fail("printing a value started another evaluation"),
        ),
      ~is_edited=false,
      CodeEditable.Model.get_statics(editor),
      {
        ...result,
        display: Evaluation(Pending),
      },
    );
  switch (row.display) {
  | Evaluation(Calculated(Some(display))) => display
  | _ => Alcotest.fail("no selectable text for the evaluated result")
  };
};

/* The text has distinct ids and its marks can be drawn, even on a fold. */
let check_result = (m: History.Model.t) =>
  switch (scratch_cell(m)) {
  | Some(cell) when Option.is_some(EvalResult.Model.get_value(cell.result)) =>
    let (_, editor) as display = selectable_result(cell);
    check_ids(~result=true, editor.editor.state.zipper);
    with_fake_dom(() =>
      ignore(
        EvalResult.View.live_eval(
          ~globals=m.current.globals,
          ~signal=_ => Ui_effect.Ignore,
          ~inject=_ => Ui_effect.Ignore,
          ~selected=false,
          ~locked=true,
          Util.Calc.get_value(cell.result.result),
          Some(display),
        ),
      )
    );
  | _ => ()
  };

/* These one-paste examples can run synchronously. Enable the actual
   final probe here. The random player limits steps with dynamics off. */
let evaluate_drawer = m => {
  let editor = Test_ResultLine.run(Option.value_exn(scratch_cell(m)));
  let pad = ScratchMode.Scratchpad.mk_code(~name="result", ~editor, ());
  Test_Undo.mk_model(
    ~scratch={
      current: 0,
      scratchpads: [pad],
    },
    (),
  );
};

/* The value or the point where evaluation stopped is actually on the page. */
let check_drawer = (text, m) => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  Alcotest.(check(bool))(
    "has a value for " ++ text,
    true,
    Option.is_some(shown_value(m)),
  );
  let node = with_fake_dom(() => H.unsafe_convert_exn(page(m)));
  /* Each selector indexes its whole input. Find the wrapper once, then
     check its contents, including the separate stopped message. */
  let drawers = H.select(node, ~selector=".below-wrapper.program-value");
  Alcotest.(check(int))("one drawer for " ++ text, 1, List.length(drawers));
  let drawer = List.hd_exn(drawers);
  let count = selector => List.length(H.select(drawer, ~selector));
  Alcotest.(check(int))(
    "one answer for " ++ text,
    1,
    count(".sample") + count(".value-stopped-code"),
  );
};

let eval_result_of_scratch =
    (m: History.Model.t)
    : option(Language.ProgramResult.t(Language.ProgramResult.inner)) =>
  Option.map(
    scratch_cell(m),
    ~f=(cell): Language.ProgramResult.t(Language.ProgramResult.inner) => {
      let settings = m.current.globals.settings.core;
      let statics = CodeEditable.Model.get_statics(cell.editor);
      let prev =
        cell.result.incr_eval |> Util.Calc.get_saved(Language.IncrEval.empty);
      let eval_info_map =
        Language.EvalInfo.of_info_map(
          ~targets=statics.targets,
          ~probe_all=settings.probe_all,
          statics.info_map,
        );
      switch (
        Language.Evaluator.evaluate_and_limit(
          ~step_limit=20_000,
          ~prev,
          ~eval_info=eval_info_map,
          ~env=Language.Builtins.env_init,
          statics.elaborated,
        )
      ) {
      | LimitedCompleted((result, state)) =>
        ResultOk({
          result,
          state: Language.EvaluatorState.clear_transient(state),
        })
      | StepLimitExceeded => ResultFail(Timeout)
      | exception (Language.EvaluatorError.Exception(reason)) =>
        ResultFail(EvaulatorError(reason))
      };
    },
  );

let calculate = (~is_edited, m) =>
  History.Update.calculate(
    ~schedule_action=_ => (),
    ~is_edited,
    ~dynamics=false,
    m,
  );

let evaluate_scratch = (m: History.Model.t): History.Model.t =>
  switch (eval_result_of_scratch(m)) {
  | Some(res) =>
    let action =
      Page.Update.Editors(
        Scratch(CellAction(ResultAction(UpdateResult(res)))),
      );
    let u =
      History.Update.update(
        ~import_log=_ => (),
        ~get_log_and=_ => (),
        ~schedule_action=_ => (),
        action,
        m,
      );
    calculate(~is_edited=false, u.model);
  | None => m
  };

/* The player calculates without dynamics, so that nothing is sent to a worker.
   Statics then elaborates a program only if it is asked to. */
let elaborating = (m: History.Model.t): History.Model.t => {
  let globals = m.current.globals;
  let settings = globals.settings;
  {
    ...m,
    current: {
      ...m.current,
      globals: {
        ...globals,
        settings: {
          ...settings,
          core: {
            ...settings.core,
            elaborate: true,
          },
        },
      },
    },
  };
};

/* A strict step leaves a refused action visible to its caller. */
let update = (m: History.Model.t, action: Page.Update.t) =>
  History.Update.update(
    ~import_log=_ => (),
    ~get_log_and=_ => (),
    ~schedule_action=_ => (),
    action,
    m,
  );

let finish = (~evaluate=?, u: Updated.t(History.Model.t)) =>
  if (u.recalculate) {
    CodeWithStatics.StaticsDebounce.force_on_next := true;
    calculate(~is_edited=u.is_edit, u.model)
    |> Option.value(evaluate, ~default=Fn.id);
  } else {
    u.model;
  };

let perform = (~evaluate=?, m: History.Model.t, action: Page.Update.t) => {
  let after =
    switch (update(m, action)) {
    /* The UI's two ways of declining an action (e.g. no undo left). */
    | exception (Action.Failure.Exception(_) | Updated.InvalidAction) => m
    | u => finish(~evaluate?, u)
    };
  check_caret(zipper(after));
  check_ids(zipper(after));
  check_result(after);
  after;
};

let action = (clipboard, m: History.Model.t, key): Page.Update.t => {
  let paste = text =>
    Action.Paste(Parser.prepare_clipboard(zipper(m), text));
  let active = a => Page.Update.Globals(ActiveEditor(a));
  switch (key) {
  | Undo => Globals(Undo)
  | Redo => Globals(Redo)
  | Tab => Editors(Scratch(CellAction(MainEditor(TAB))))
  | PasteClipboard => active(paste(clipboard^))
  | Edit(Paste(text)) => active(paste(text))
  | Edit((Copy | Cut) as a) =>
    clipboard := Test_Editing.copy_selection(zipper(m));
    active(a);
  | Edit(a) => active(a)
  };
};

let step = (~evaluate=?, clipboard, m: History.Model.t, key) => {
  let action = action(clipboard, m, key);
  perform(~evaluate?, m, action);
};

let run = (~evaluate=?, ~observe, ~attempt, keys) => {
  let cache = Parser.segment_cache^;
  let force = CodeWithStatics.StaticsDebounce.force_on_next^;
  Exn.protect(
    ~finally=
      () => {
        Parser.segment_cache := cache;
        CodeWithStatics.StaticsDebounce.force_on_next := force;
      },
    ~f=
      () => {
        Parser.segment_cache := None;
        let clipboard = ref("");
        let edit = (before, key) => {
          attempt(key);
          let text = clipboard^;
          let after = step(~evaluate?, clipboard, before, key);
          observe(before, key, text, after);
          after;
        };
        let start = Test_Undo.mk_model();
        /* As at startup in Main, prepare the page for its first view.
           A refused first key (such as an empty paste) leaves it as is. */
        let init =
          calculate(
            ~is_edited=false,
            Option.is_some(evaluate) ? elaborating(start) : start,
          );
        ignore(List.fold(keys, ~init, ~f=edit));
      },
  );
};

let type_keys = s => Token.to_list(s) |> List.map(~f=c => Edit(Insert(c)));
let at = col => Util.Point.mk(~row=0, ~col);
let backspace = Edit(Destruct(Local(Left, ByChar)));
let left = Edit(Move(Local(Left, ByChar)));
let shift = move => Edit(Select(Resize(move)));
let click = p => Edit(Move(Point(p, None)));

let starts = [
  "if true then else 1",
  "let x = 1 in f((?)",
  "[a",
  "if a",
  "f(",
  "case|(=",
  "^^fold(1 + 2",
  "1 + 2",
  "foo(bar)",
  "1 :: [2, 3]",
  "let x = 1 in\n  x + x",
  "if true then 1 else 0",
  "fun (x : Int) -> x",
  "case x | A => 1 | B => 2 end",
  "type T = + A + B in A",
  "let (a, b) = (3, 4) in a",
  "([1], [2])",
  "{a = 1, b = 2}",
  "1 #note# + 2",
  "\"hello world\"",
  "fun x ->\n  (x, x)",
  "",
];

let projector_starts = [
  "^^fold(1 + 2)",
  "let f = fun x -> ^^statics(x + 1) in f(^^slider(3))",
  "let p = (name=\"Ada\", age=36) in\n^^probe(p).name",
  "let ^^probe(pow) = ^^slider(54) ** 2 in pow",
  "let (a, b) = (^^check(true), ^^slider(28)) in (a, b)",
  "^^text(\"hello\")",
  /* A pattern inside a type (#3264) */
  "fun (m : [{ let x : Int } 1]) -> m",
];

let slide_texts: list(string) =
  Docslides.Slides.all_slides
  |> List.map(~f=((_, pz: PersistentZipper.t)) => pz.backup_text);

let fragments = [
  "x",
  "a",
  "1",
  "12",
  " ",
  "\n",
  "(",
  ")",
  "[",
  "]",
  "{",
  "}",
  ",",
  "|",
  ":",
  ";",
  "->",
  ".",
  "+",
  "-",
  "=",
  "=>",
  "?",
  "!",
  "\"",
  "#",
  "if",
  "then",
  "else",
  "let",
  "in",
  "type",
  "case",
  "end",
  "fun",
];

let projector_fragments =
  fragments
  @ ["::", "-.", "+.", "*.", "<.", "^slider "]
  @ ["^^probe(1)", "^^statics(1)", "^^slider(3)", "^^fold(1)"];

let slide_slice = (~max_lines) => {
  open QCheck.Gen;
  let* text = oneof_list(slide_texts);
  let lines = String.split(text, ~on='\n');
  let n = List.length(lines);
  let* start = int_bound(max(0, n - 1));
  let* len = int_range(1, min(max_lines, max(1, n - start)));
  return(lines |> List.sub(~pos=start, ~len) |> String.concat(~sep="\n"));
};

let slide_source =
  QCheck.Gen.(
    oneof_weighted([
      (2, oneof_list(slide_texts)),
      (3, slide_slice(~max_lines=25)),
    ])
  );

let source = (~slide=?, ()) => {
  open QCheck.Gen;
  let (starts, fragments) =
    switch (slide) {
    | None => (starts, fragments)
    | Some(_) => (starts @ projector_starts, projector_fragments)
    };
  let intact = oneof_list(starts);
  let damaged = {
    let* s = intact;
    let* i = int_bound(String.length(s));
    let* n = int_range(0, String.length(s) - i);
    let+ t = oneof_list(["", "", "(", "[", "|", "#", "a", " "]);
    String.prefix(s, i) ++ t ++ String.drop_prefix(s, i + n);
  };
  let pieces =
    list_size(int_range(1, 10), oneof_list(fragments))
    >|= String.concat(~sep="");
  switch (slide) {
  | None => oneof_weighted([(5, intact), (3, damaged), (2, pieces)])
  | Some(slide) =>
    oneof_weighted([(4, intact), (3, slide), (2, damaged), (2, pieces)])
  };
};

/* A point anywhere in a row, including inside a token. It can also
   end up past the new end of a line the user just shortened. */
let point = s => {
  open QCheck.Gen;
  let rows = String.split(s, ~on='\n');
  let* row = int_bound(List.length(rows) - 1);
  let+ col = int_bound(String.length(List.nth_exn(rows, row)));
  Util.Point.mk(~row, ~col);
};

/* Texts of one form each, to paste one after the other: what is made for a
   form without looking at anything of its own is the same in both. */
let same_forms = [
  ["type A(x, y, z) = (x, y) in ", "type B(x, y, z) = (y, x) in "],
  ["type A(x, y) = (x, y) in 0", "type B(x, y) = [A(x, y)] in 0"],
  ["(1, 2, 3)", "(a, b, c)"],
  ["[1, 2, 3]", "[a, b]"],
  ["(a=1, b=2)", "(c=3, d=4)"],
  ["fun (x, y, z) -> x", "fun (a, b, c) -> (a, b)"],
  ["let f(x, y, z) = x in ", "let g(a, b, c) = f(a, b, c) in "],
  ["f(1, 2, 3)", "f(_, 2, _)"],
  ["type S = + A(Int, Bool) + B in ", "type T = + C(Int, Bool) + D in "],
  ["type S = A + B + C in 0", "type T = D + E + F in 0"],
  [
    "module M = { let x = 1; let y = 2; type T = Int } in ",
    "module N = { let x = 3; let y = 4; type T = Int } in ",
  ],
  [
    "let m : { let x : Int; let y : Int } = ? in ",
    "let n : { let x : Int; let y : Int } = ? in ",
  ],
  ["case x | 1 => a | 2 => b end", "case y | A => 1 | B => 2 end"],
  ["poly a -> (a, a)", "typfun a -> fun (x : a, y : a) -> x"],
  ["let (a, b) : (Int, Int) = (1, 2) in ", "let [a, b] : [Int] = [1] in "],
  ["1 2 3", "1 2 3 4"],
  ["f(1, 2)\n  # note #\n", "\"a\\nb\" ++ `c d`"],
];

/* Copying and cutting go with the segment that the page keeps, too, which it
   puts back without reading the text anew. */
let pastes = (~selection) => {
  open QCheck.Gen;
  let away =
    oneof_list([
      [],
      [Edit(Move(Start))],
      [Edit(Move(End))],
      [Edit(Move(Local(Left, ByToken)))],
    ]);
  let paste = t => [Edit(Paste(t))];
  let* m = away;
  oneof_weighted([
    (
      5,
      {
        let* form = oneof_list(same_forms);
        let* a = oneof_list(form);
        let+ b = oneof_list(form);
        paste(a) @ m @ paste(b);
      },
    ),
    (
      2,
      {
        let* sel = selection;
        let+ a = oneof_list([Edit(Cut), Edit(Copy)]);
        sel @ [a, PasteClipboard] @ m @ [PasteClipboard];
      },
    ),
    (
      2,
      {
        let+ t =
          oneof_list([
            "^^slider(3)",
            "^^fold((1, 2))",
            "^^fold(fun (x, y) -> x)",
            "^^text(\"a\")",
            "[^^check(true), ^^slider(4)]",
          ]);
        paste(t)
        @ [Edit(Select(Term(Current))), Edit(Copy)]
        @ [Edit(Unselect), Edit(Move(End)), PasteClipboard]
        @ m
        @ [PasteClipboard];
      },
    ),
  ]);
};

let moves: list(Action.move) = [
  Start,
  End,
  Local(Left, ByChar),
  Local(Right, ByChar),
  Local(Left, ByToken),
  Local(Right, ByToken),
  Vertical(Up, ByChar),
  Vertical(Down, ByChar),
  Line(Left),
  Line(Right),
];

let block = (~slides, s) => {
  let fragments = slides ? projector_fragments : fragments;
  open QCheck.Gen;
  let move = oneof_list(moves);
  let selection =
    oneof_weighted([
      (3, move >|= (m => [shift(m)])),
      (
        2,
        oneof_list([
          [Edit(Select(All))],
          [Edit(Select(Term(Current)))],
          [Edit(Select(Smart(2, Right)))],
        ]),
      ),
      (
        3,
        {
          let* p = point(s);
          let* q = point(s);
          let+ style = oneof_list(Action.[ByChar, BySmart, ByToken]);
          [click(p), shift(Point(q, Some(style)))];
        },
      ),
      (
        2,
        {
          let* p = point(s);
          let+ q = point(s);
          [Edit(Select(PointToPoint((p, q))))];
        },
      ),
    ]);
  let one = options => oneof_list(options) >|= (a => [a]);
  let delete =
    one([
      backspace,
      Edit(Destruct(Local(Right, ByChar))),
      Edit(Destruct(Local(Left, ByToken))),
      Edit(Destruct(Local(Right, ByToken))),
      Edit(Destruct(Line(Left))),
      Edit(Cut),
    ]);
  let wrap = oneof_list(["(", "[", "{", "\"", "#"]);
  oneof_weighted([
    (9, oneof_list(fragments) >|= type_keys),
    (
      5,
      one([
        backspace,
        Edit(Destruct(Local(Right, ByChar))),
        Edit(Insert("\n")),
        Edit(Insert(" ")),
      ]),
    ),
    (4, delete),
    (6, one([Tab, Tab, Edit(ApplyCompletion(All))])),
    (6, move >|= (m => [Edit(Move(m))])),
    (4, point(s) >|= (p => [click(p)])),
    (6, selection),
    (
      3,
      {
        let* sel = selection;
        let+ c = wrap;
        sel @ [Edit(Insert(c))];
      },
    ),
    (
      2,
      {
        let* sel = selection;
        let* a = oneof_list([Edit(Cut), Edit(Copy)]);
        let+ m = move;
        sel @ [a, Edit(Move(m)), PasteClipboard];
      },
    ),
    (2, oneof_list(fragments) >|= (t => [Edit(Paste(t))])),
    (6, pastes(~selection)),
    (5, oneof_list([[Undo], [Redo], [Undo, Redo], [Undo, Undo]])),
    (
      3,
      one([
        Edit(Project(SetIndicated(Specific(Fold)))),
        Edit(Project(RemoveIndicated)),
        ...slides
             ? [
               Edit(Project(SetIndicated(Specific(Slider)))),
               Edit(Project(SetIndicated(Specific(Checkbox)))),
               Edit(Project(SetIndicated(Specific(TextArea)))),
               Edit(Project(NewlineInString)),
               Edit(Project(Focus(0, TextArea, Some(Left)))),
               Edit(Project(Focus(0, TextArea, Some(Right)))),
             ]
             : [],
      ]),
    ),
    (
      3,
      one([
        Edit(Probe(ToggleManual)),
        Edit(Probe(ToggleAuto)),
        Edit(Probe(ToggleStatics)),
        Edit(Probe(RemoveAll)),
      ]),
    ),
    (
      2,
      one([
        Edit(Format(Spacing)),
        Edit(Format(Pretty)),
        Edit(Format(Indent)),
        Edit(AdjustIndent(Left, Always)),
        Edit(AdjustIndent(Right, Always)),
        Edit(ToggleLineComment),
        ...slides
             ? [
               Edit(AdjustIndent(Left, AtBoundary)),
               Edit(Buffer(Set(TyDi))),
               Edit(Move(Goal(NextProblem(Left)))),
               Edit(Move(Goal(NextProblem(Right)))),
               Edit(Introduce),
             ]
             : [],
      ]),
    ),
    (
      2,
      {
        let* p = point(s);
        let* m = move;
        let+ tail = delete;
        [
          click(p),
          shift(m),
          shift(Line(Left)),
          shift(Line(Right)),
          ...tail,
        ];
      },
    ),
  ]);
};
