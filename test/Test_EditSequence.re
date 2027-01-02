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
  | PasteInTextArea(string)
  | PasteClipboard;

let show_key =
  fun
  | Edit(a) => Action.show(a)
  | Tab => "Tab"
  | Undo => "Undo"
  | Redo => "Redo"
  | PasteInTextArea(s) => Printf.sprintf("Paste in text area %S", s)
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
let check_probe_targets = (seen, r: Refractors.t) => {
  let live = (kind, id) =>
    if (!Hashtbl.mem(seen, id)) {
      wrong("ids", "deleted " ++ kind ++ " target", Util.Id.to_string(id));
    };
  List.iter(r.manuals, ~f=((id, _)) => live("manual", id));
  Util.Id.Map.iter_keys(r.multis.ids, ~f=id => live("multi", id));
  Util.Id.Map.iter_keys(r.multis.ephemerals, ~f=id => live("ephemeral", id));
  Util.Id.Map.iter_keys(r.multis.suppressed, ~f=id => live("suppressed", id));
  List.iter(r.autoprobe_target, ~f=id => live("autoprobe", id));
  Option.iter(
    r.pending_probe_cursor,
    ~f=List.iter(~f=id => live("pending", id)),
  );
};

/* No id stands twice in a program: ids are what statics, results, decorations
   and reassembly go by. The pieces are those of the whole program, with what is
   in projectors, blanks and comments. One id may stand on several pieces only
   if they are shards of one tile that is not whole, and each shard once:
   `let x = 1` and an `in` further on are two pieces of the one form that
   they will be. In a result, the fold of a function has the function's id, so
   that a mark on the function is drawn on the fold. */
let pieces_by_id = (~on_duplicate, segment) => {
  let seen: Hashtbl.t(Util.Id.t, list(Piece.t)) =
    Hashtbl.create((module Util.Id.Key));
  let are_apart = (p: Piece.t, q: Piece.t) =>
    switch (p, q) {
    | (Tile(t), Tile(u)) =>
      Form.equal(t.form, u.form)
      && !
           List.exists(t.shards, ~f=i =>
             List.mem(u.shards, i, ~equal=Int.equal)
           )
    | (Tile(_) | Grout(_) | Secondary(_) | Projector(_), _) => false
    };
  let rec visit = (~folds, p: Piece.t) => {
    let id = Piece.id(p);
    let others =
      Hashtbl.find_multi(seen, id)
      |> List.filter(~f=q => !List.mem(folds, q, ~equal=phys_equal));
    if (!List.for_all(others, ~f=are_apart(p))) {
      on_duplicate(id, [p, ...others]);
    };
    Hashtbl.add_multi(seen, ~key=id, ~data=p);
    switch (p) {
    | Tile(t) => List.iter(t.children, ~f=List.iter(~f=visit(~folds)))
    | Projector({ kind: Fold, syntax, _ }) =>
      visit(~folds=[p, ...folds], syntax)
    | Projector({ syntax, _ }) => visit(~folds, syntax)
    | Grout(_)
    | Secondary(_) => ()
    };
  };
  List.iter(segment, ~f=visit(~folds=[]));
  seen;
};

let iter_duplicate_ids = (segment, ~f) =>
  ignore(pieces_by_id(~on_duplicate=f, segment));

let check_segment_ids = segment =>
  pieces_by_id(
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

let check_ids = (z: Zipper.t) =>
  check_probe_targets(
    check_segment_ids(Zipper.unselect_and_zip(z)),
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

let render_page = (~inject, m: History.Model.t) =>
  with_fake_dom(() =>
    Page.View.view(
      ~log_model=empty_log_model,
      ~get_log_and=_ => (),
      ~inject,
      m.current,
    )
  );

/* Drawing the whole page must not raise. */
let view_page = m => ignore(render_page(~inject=_ => Ui_effect.Ignore, m));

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

/* The text of that value, which can be copied into the program */
let shown_result = (m: History.Model.t): option(Zipper.t) =>
  switch (scratch_cell(m)) {
  | Some({ result: { display: Evaluation(display), _ }, _ }) =>
    Util.Calc.get_saved_opt(display)
    |> Option.join
    |> Option.map(~f=((_, result: CodeSelectable.Model.t)) =>
         result.editor.state.zipper
       )
  | Some({ result: { display: Stepper(_), _ }, _ })
  | None => None
  };

let evaluate_program =
    (~settings: Language.CoreSettings.t, ~prev, statics: CachedStatics.t)
    : Language.ProgramResult.t(Language.ProgramResult.inner) => {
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
      evaluate_program(~settings, ~prev, statics);
    },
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
    History.Update.calculate(
      ~schedule_action=_ => (),
      ~is_edited=false,
      ~dynamics=false,
      u.model,
    );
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

/* Native paste reaches the text area's input handler with the new value.
   Send its actual SetSyntax through the page. */
let textarea_input = (m, inserted) => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  module Js = Js_of_ocaml.Js;
  let sent = ref([]);
  let inject = action =>
    Ui_effect.of_sync_fun(() => sent := [action, ...sent^], ());
  let node =
    render_page(~inject, m)
    |> H.unsafe_convert_exn
    |> H.select_first_exn(~selector="textarea.text-projector-input");
  let (id, before) =
    switch (node) {
    | Element({ attributes, string_properties, _ }) => (
        List.Assoc.find_exn(attributes, "id", ~equal=String.equal),
        List.Assoc.find_exn(string_properties, "value", ~equal=String.equal),
      )
    | Text(_)
    | Widget => Alcotest.fail("expected a text area before native paste")
    };
  let text = before ++ inserted;
  let caret = Js.Unsafe.inject(Util.HazelString.utf16_length(text));
  let area =
    Js.Unsafe.obj([|
      ("id", Js.Unsafe.inject(Js.string(id))),
      ("tagName", Js.Unsafe.inject(Js.string("TEXTAREA"))),
      ("value", Js.Unsafe.inject(Js.string(text))),
      ("selectionStart", caret),
      ("selectionEnd", caret),
      ("selectionDirection", Js.Unsafe.inject(Js.string("none"))),
    |]);
  FakePage.with_props(
    FakePage.document(), [("activeElement", Js.Unsafe.inject(area))], () =>
    H.User_actions.input_text(node, ~text)
  );
  switch (sent^) {
  | [action] => action
  | _ => Alcotest.fail("expected one native text edit")
  };
};

let action = (clipboard, m: History.Model.t, key): Page.Update.t => {
  let paste = text =>
    Action.Paste(Parser.prepare_clipboard(zipper(m), text));
  let active = a => Page.Update.Globals(ActiveEditor(a));
  switch (key) {
  | Undo => Globals(Undo)
  | Redo => Globals(Redo)
  | Tab => Editors(Scratch(CellAction(MainEditor(TAB))))
  | PasteInTextArea(s) => textarea_input(m, s)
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
  let after =
    switch (
      History.Update.update(
        ~import_log=_ => (),
        ~get_log_and=_ => (),
        ~schedule_action=_ => (),
        action,
        m,
      )
    ) {
    /* The UI's two ways of declining an action (e.g. no undo left). */
    | exception (Action.Failure.Exception(_) | Updated.InvalidAction) => m
    | u when u.recalculate =>
      CodeWithStatics.StaticsDebounce.force_on_next := true;
      History.Update.calculate(
        ~schedule_action=_ => (),
        ~is_edited=u.is_edit,
        ~dynamics=false,
        u.model,
      )
      |> Option.value(evaluate, ~default=Fn.id);
    | u => u.model
    };
  check_caret(zipper(after));
  check_ids(zipper(after));
  Option.iter(shown_result(after), ~f=check_ids);
  after;
};

let run = (~evaluate=?, ~observe, ~attempt, keys) => {
  let cache = Parser.segment_cache^;
  let force = CodeWithStatics.StaticsDebounce.force_on_next^;
  let focus = FocusEffect.scheduled^;
  Exn.protect(
    ~finally=
      () => {
        FocusEffect.scheduled := focus;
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
        let init = Option.is_some(evaluate) ? elaborating(start) : start;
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
  fragments @ ["::", "^^probe(1)", "^^statics(1)", "^^slider(3)", "^^fold(1)"];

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

/* A probe survives as the surrounding program changes sort and its
   binder becomes incomplete. Check every prefix while the alias has
   no name, including the click after the list is closed. */
let unfinished_alias = {
  open QCheck.Gen;
  let+ head = oneof_list(["type else", "type in", "type else type in"]);
  [
    Edit(Paste({|let rows = [(a=1, b="x"), (a=2, b="y")] in
^^probe(rows)|})),
    Edit(Move(Start)),
  ]
  @ type_keys(head ++ " [)=>")
  @ [
    Edit(Move(Local(Right, ByToken))),
    Edit(Insert("]")),
    Edit(Move(Local(Right, ByChar))),
    Edit(Unselect),
    Edit(Move(Vertical(Down, ByChar))),
    Edit(Move(Local(Left, ByToken))),
    click(Util.Point.mk(~row=1, ~col=4)),
    Edit(Select(Smart(3, Right))),
  ];
};

let delete_probe = (probe, edit) => [
  Edit(Paste("1 + 2")),
  click(at(0)),
  Edit(Probe(probe)),
  Edit(Select(All)),
  Edit(edit),
  Undo,
  Redo,
];

/* Include structured gestures as well as the keys independently. Follow
   them with further edits, so the next key can expose a latent error. */
let gestures = {
  let across = col => [
    Edit(Paste("if true then else 1")),
    click(at(col)),
    shift(Local(Left, ByChar)),
    shift(Line(Left)),
    shift(Line(Right)),
    backspace,
  ];
  QCheck.Gen.oneof_list([
    type_keys("[a")
    @ [left, backspace, Undo, Edit(Move(Start))]
    @ type_keys("f("),
    [
      Edit(Paste("let x = 1 in f((?)")),
      Edit(Select(PointToPoint((at(8), at(16))))),
      Edit(Insert("(")),
    ],
    type_keys("if a") @ [Edit(Select(All)), Edit(Insert("(")), Tab],
    delete_probe(ToggleManual, Insert("3")),
    delete_probe(ToggleAuto, Cut),
    across(10),
    across(11),
  ]);
};

/* Delete within a quoted token, across two, or in the fragment left
   when wrapping some of its text in the same delimiters. */
let quotes = ["#", "\"", "`"];
let quoted_deletion = {
  open QCheck.Gen;
  let* q = oneof_list(quotes);
  let* text = oneof_list(["abcd", "else,=", "a.b12", "x + y", "x=>y"]);
  let prefix = q ++ text;
  let len = Token.length(prefix);
  let* lo = int_range(1, len - 2);
  let* hi = int_range(lo + 1, len - 1);
  let* backwards = bool;
  let select = (a, b) =>
    Edit(
      Select(
        PointToPoint(backwards ? (at(b), at(a)) : (at(a), at(b))),
      ),
    );
  let* (start, stop) =
    oneof_list([
      ([Edit(Paste(prefix ++ q))], hi),
      ([Edit(Paste(prefix ++ q ++ " " ++ prefix ++ q))], len + 2 + hi),
      (
        [
          Edit(Paste(prefix ++ ">=]")),
          select(len, len + 2),
          Edit(Insert(q)),
        ],
        hi,
      ),
    ]);
  let+ delete =
    oneof_list([
      backspace,
      Edit(Destruct(Local(Right, ByChar))),
      Edit(Cut),
    ]);
  start @ [select(lo, stop), delete, Edit(Destruct(Line(Left)))];
};

/* The native field consumes paste itself, so code-editor Paste never
   exercises this path. Start with one text area and append at its end. */
let textarea_pastes = paste => {
  open QCheck.Gen;
  let* body =
    oneof_list(List.filter(fragments, ~f=s => !String.equal(s, "\"")));
  let+ text = paste;
  let source =
    "^^text("
    ++ Token.string_quote(Util.StringUtil.escape_linebreaks(body))
    ++ ")";
  [Edit(Select(All)), Edit(Paste(source)), PasteInTextArea(text)];
};

let histories_of = (~min_blocks=6, ~max_blocks=21, ~slide=?, ()) => {
  open QCheck.Gen;
  let* s = source(~slide?, ());
  let* initial =
    if (String.length(s) > 100) {
      return([Edit(Paste(s))]);
    } else {
      oneof_weighted([
        (9, return(type_keys(s))),
        (9, return([Edit(Paste(s))])),
        (1, gestures),
        (1, unfinished_alias),
        (2, quoted_deletion),
        (
          3,
          textarea_pastes(
            oneof_weighted([
              (3, return("\"")),
              (2, return("\n")),
              (2, oneof_list(fragments)),
            ]),
          ),
        ),
      ]);
    };
  let* p = point(s);
  let+ steps =
    list_size(
      int_range(min_blocks, max_blocks),
      block(~slides=Option.is_some(slide), s),
    );
  initial @ [click(p), ...List.concat(steps)];
};

let histories = histories_of();

let stack = exn =>
  Js_of_ocaml.Js_error.of_exn(exn)
  |> Option.bind(~f=Js_of_ocaml.Js_error.stack)
  |> Option.value(~default="");

/* With edit-traces.cjs the first project frame is the caller of e.g.
   invalid_arg. Otherwise keep the JS location or the exception itself. */
let location = exn => {
  let frames = String.split_lines(stack(exn));
  switch (
    List.find(frames, ~f=line =>
      String.is_prefix(line, ~prefix="    at src/")
    )
  ) {
  | Some(line) => String.strip(line)
  | None =>
    List.find(frames, ~f=line =>
      String.is_substring(line, ~substring=".js:")
      && !
           List.exists(
             ["caml_", "at failwith ", "at invalid_arg "], ~f=substring =>
             String.is_substring(line, ~substring)
           )
    )
    |> Option.map(~f=String.strip)
    |> Option.value(~default=Exn.to_string(exn))
  };
};

/* Stop a history on its first exception. Keep drawing independent histories
   so a common failure does not hide a second one in the same seed. */
let check = (~start, ~evaluate=?, ~attempt, keys) => {
  let prefix = ref([]);
  let record = key => {
    attempt();
    prefix := [key, ...prefix^];
  };
  switch (run(~evaluate?, ~observe=start(), ~attempt=record, keys)) {
  | () => None
  | exception (Mismatch(kind, what, details)) =>
    Some(((kind, what), List.rev(prefix^), details))
  | exception e =>
    Some((
      ("crashes", location(e)),
      List.rev(prefix^),
      Exn.to_string(e) ++ "\n" ++ stack(e),
    ))
  };
};

/* Drop chunks anywhere, down to individual keys. Do the same inside
   pasted text so an entire source file need not be a single step. */
let deletions = (xs, yield) => {
  let rec chunks = width =>
    if (width > 0) {
      let rec drop = (before, after) =>
        if (!List.is_empty(after)) {
          let (chunk, rest) = List.split_n(after, width);
          yield(List.rev_append(before, rest));
          drop(List.rev_append(chunk, before), rest);
        };
      drop([], xs);
      chunks(width / 2);
    };
  chunks(List.length(xs));
};

let shrink = (keys, yield) => {
  deletions(keys, yield);
  let pasted = (key, give) =>
    switch (key) {
    | Edit(Paste(s)) =>
      let lines = String.split(s, ~on='\n');
      if (List.length(lines) > 1) {
        deletions(lines, ls =>
          give(Edit(Paste(String.concat(~sep="\n", ls))))
        );
      };
      if (String.length(s) <= 200) {
        deletions(Token.to_list(s), cs =>
          give(Edit(Paste(String.concat(cs))))
        );
      };
    | PasteInTextArea(s) =>
      if (String.length(s) <= 200) {
        deletions(Token.to_list(s), cs =>
          give(PasteInTextArea(String.concat(cs)))
        );
      }
    /* Only pasted strings carry a payload to shrink inside a single key. */
    | Edit(_)
    | Tab
    | Undo
    | Redo
    | PasteClipboard => ()
    };
  QCheck.Shrink.list_elems(pasted, keys, yield);
};

/* Replaying a whole slide can be expensive. Stop shrinking when the
   replay budget runs out and keep the shortest prefix found so far. */
let shorten = (~check, ~max_shrinks, fault) => {
  let remaining = ref(max_shrinks);
  let rec go = ((where, keys, _) as fault) => {
    let same = smaller => {
      decr(remaining);
      check(~attempt=() => (), smaller)
      |> Option.filter(~f=((line, _, _)) => Poly.equal(where, line));
    };
    switch (
      shrink(keys)
      |> QCheck.Iter.map(same)
      |> QCheck.Iter.find(result =>
           remaining^ == 0 || Option.is_some(result)
         )
      |> Option.join
    ) {
    | None => fault
    | Some(found) => remaining^ == 0 ? found : go(found)
    };
  };
  go(fault);
};

let law =
    (
      ~quick=5,
      ~count=500,
      ~cases=histories,
      ~slow_cases=?,
      ~parts=?,
      ~max_shrinks=Int.max_value,
      ~evaluate=?,
      ~kinds=[],
      ~start=((), _, _, _, _) => (),
      name,
    ) => {
  let check = check(~start, ~evaluate?);
  let actions = QuickAndSlow.aim("actions tried");
  let counts =
    List.map(["crashes", "caret", "ids", ...kinds], ~f=k =>
      (k, QuickAndSlow.aim(k))
    );
  let aims = [actions, ...List.map(counts, ~f=snd)];
  let faults = ref([]);
  let trial = keys => {
    switch (check(~attempt=() => QuickAndSlow.reach(actions), keys)) {
    | None => ()
    | Some((where, prefix, _) as found) =>
      QuickAndSlow.reach(
        List.Assoc.find_exn(counts, fst(where), ~equal=String.equal),
      );
      let is_shorter = ((line, keys, _)) =>
        Poly.equal(line, where) && List.length(keys) <= List.length(prefix);
      if (!List.exists(faults^, ~f=is_shorter)) {
        faults :=
          [
            found,
            ...List.filter(faults^, ~f=((line, _, _)) =>
                 !Poly.equal(line, where)
               ),
          ];
      };
    };
    true;
  };
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~aims,
    ~parts?,
    ~slow_cases=?
      Option.map(slow_cases, ~f=cases => QCheck.make(~print=show, cases)),
    name,
    QCheck.make(~print=show, cases),
    trial,
  )
  |> List.map(~f=((name, speed, draw)) => {
       let report = () => {
         faults := [];
         draw();
         if (!List.is_empty(faults^)) {
           let example = fault => {
             let ((kind, what), keys, details) =
               shorten(~check, ~max_shrinks, fault);
             let label = String.equal(kind, "crashes") ? "CRASH" : kind;
             let summary =
               Printf.sprintf("%s %s\n%s", label, what, show(keys));
             (summary, summary ++ "\n" ++ details);
           };
           let by_line = ((a, _, _), (b, _, _)) => Poly.compare(a, b);
           let (summaries, examples) =
             List.sort(faults^, ~compare=by_line)
             |> List.map(~f=example)
             |> List.unzip;
           let counts =
             List.map(aims, ~f=(aim: QuickAndSlow.aim) =>
               Printf.sprintf("%d %s", aim.reached, aim.what)
             )
             |> String.concat(~sep=", ");
           raise(
             QuickAndSlow.Counterexample(
               String.concat(~sep="\n", summaries),
               counts ++ "\n" ++ String.concat(~sep="\n\n", examples),
             ),
           );
         };
       };
       (name, speed, report);
     });
};

/* When an unfinished case stands in the wrong sort, the scrutinee
   can reach statics without a single rule delimiter. */
let no_rules =
  Alcotest.test_case(
    "statics for a stranded case with no rules",
    `Quick,
    () => {
      let replay = keys =>
        run(~observe=(_, _, _, _) => (), ~attempt=_ => (), keys);
      List.iter(
        [":{case", ":{case x", ":{case x end", "type case;T="],
        ~f=text => {
          replay([Edit(Paste(text))]);
          replay(type_keys(text));
        },
      );
    },
  );

let across_forms =
  Alcotest.test_case(
    "edit across delimiters and inside a module",
    `Quick,
    () => {
      let select = (a, b) => Edit(Select(PointToPoint((at(a), at(b)))));
      let paste = text => Edit(Paste(text));
      let play = keys =>
        run(~attempt=_ => (), ~observe=(_, _, _, _) => (), keys);
      play([
        paste("let m = {\n  let a = 1;\n\n} in m"),
        click(Util.Point.mk(~row=2, ~col=0)),
        ...type_keys("case a |"),
      ]);
      play([paste("type t = Int in "), select(13, 16), paste("")]);
      play([
        paste("xe y"),
        select(0, 1),
        Edit(Insert("(")),
        select(0, 5),
        Edit(Insert("(")),
      ]);
      play([
        paste("x y"),
        select(1, 2),
        Edit(Copy),
        select(2, 3),
        PasteClipboard,
        click(at(0)),
        PasteClipboard,
      ]);
      List.iter(
        [
          ("let x = 1 in 2", 2, 3),
          ("type t = Int in 1", 0, 1),
          ("if a then b else c", 6, 8),
          ("let x = 1 in 2", 10, 11),
          ("let x = 1 in f((?)", 8, 16),
        ],
        ~f=((s, a, b)) =>
        List.iter(["(", "[", "{"], ~f=c =>
          play([
            paste(s),
            select(a, b),
            Edit(Insert(c)),
            Edit(Unselect),
            Edit(Insert("a")),
            Undo,
            Undo,
          ])
        )
      );
    },
  );

let multiline =
  Alcotest.test_case(
    "a probe can read every row of a pasted multiline token", `Quick, () =>
    List.iter(
      ["\"\n", "\"a\nb\"", "#abc\ndef#", "\"a\n\nb\""],
      ~f=text => {
        let pasted = Edit(Paste(text));
        let rows = String.split(text, ~on='\n') |> List.length;
        run(
          ~attempt=_ => (),
          ~observe=
            (_, key, _, m) =>
              switch (key) {
              | Edit(Paste(_)) =>
                let measured =
                  Page.Update.get_editor(m.current).editor.syntax.measured;
                Alcotest.(check(int))(
                  text,
                  rows,
                  Measured.total_rows(measured),
                );
              | _ => ()
              },
          [pasted, Edit(Probe(ToggleAuto)), Undo, Redo],
        );
      },
    )
  );

let split_comment =
  Alcotest.test_case(
    "delete a lone # after wrapping part of a comment",
    `Quick,
    () => {
      let play = (start, a, b, fragment, edge, delete, expected) =>
        run(
          ~attempt=_ => (),
          ~observe=
            (_, key, _, m) =>
              switch (key) {
              | Edit(Destruct(_)) =>
                Alcotest.(check(string))(
                  "only the outer # on that side is removed",
                  expected,
                  Printer.of_zipper(~holes="", ~concave_holes="", zipper(m)),
                )
              | _ => ()
              },
          start
          @ [
            click(at(a)),
            shift(Point(at(b), Some(ByChar))),
            /* Insert the whole fragment to leave the outer hashes loose.
               Typing just # now reads two closed comments. */
            Edit(Insert(fragment)),
            Edit(Move(Line(edge))),
            delete,
          ],
        );
      play(
        [Edit(Paste("#f((!  ) f((! )#"))],
        12,
        7,
        "#) f((#",
        Left,
        Edit(Destruct(Local(Right, ByChar))),
        "f((!  #) f((#! )#",
      );
      play(type_keys("#abc#"), 2, 3, "#b#", Right, backspace, "#a#b#c");
    },
  );

/* Splitting the comment exposes three spaces, the distance from
   the first opening parenthesis to the next. */
let recut_ids =
  Alcotest.test_case(
    "wrapping the end of a comment preserves the following pairs",
    `Quick,
    () => {
      let pairs = m =>
        zipper(m)
        |> Zipper.zip
        |> Segment.tiles
        |> List.filter_map(~f=t =>
             List.equal(String.equal, Tile.effective_label(t), ["(", ")"])
               ? Some(Util.Id.show(t.id)) : None
           );
      let play = selection =>
        run(
          ~attempt=_ => (),
          ~observe=
            (before, key, _, after) =>
              switch (key) {
              | Edit(Insert(_)) =>
                let ids = pairs(before);
                Alcotest.(check(int))("pairs", 2, List.length(ids));
                Alcotest.(check(list(string)))(
                  "same pairs",
                  ids,
                  pairs(after),
                );
              | _ => ()
              },
          [Edit(Paste("#   b#\n(1)(2)"))]
          @ selection
          @ [Edit(Insert("\""))],
        );
      play([click(at(4)), shift(Line(Right))]);
      play([Edit(Select(PointToPoint((at(6), at(4)))))]);
    },
  );

/* After accepting a case around a bare rule, break the new end.
   Pretty puts the remaining case on a line of its own. The rule
   needs another wrapper while the first case still owns its ID. */
let wrap_again =
  Alcotest.test_case(
    "a rule separated from its accepted case",
    `Quick,
    () => {
      let check_wrap = z => {
        let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
        let wrapper = () =>
          switch (
            CanonicalCompletion.for_make_term(seg).shard_records
            |> List.filter(~f=(r: CanonicalCompletion.shard_record) =>
                 List.is_empty(r.original_shards)
               )
          ) {
          | [r] => r.tile_id
          | _ => Alcotest.fail("expected a new case around the rules")
          };
        let id = wrapper();
        Alcotest.(check(bool))(
          "wrapper is fresh",
          false,
          List.mem(Segment.IDs.all(seg), id, ~equal=Util.Id.equal),
        );
        Alcotest.(check(bool))(
          "wrapper is stable",
          true,
          Util.Id.equal(id, wrapper()),
        );
      };
      let delete = Edit(Destruct(Local(Right, ByChar)));
      let play = (start, opener, closer) =>
        run(
          ~attempt=_ => (),
          ~observe=
            (_, key, _, m) =>
              switch (key) {
              | Edit(Move(Line(Left))) => check_wrap(zipper(m))
              | _ => ()
              },
          start
          @ [
            click(at(4)),
            opener,
            Edit(ApplyCompletion(All)),
            Edit(Move(Line(Right))),
            closer,
            /* A line break after the `case`, and no indentation */
            click(at(4)),
            Edit(Insert("\n")),
            click(Util.Point.mk(~row=1, ~col=0)),
            delete,
            delete,
            delete,
            Edit(Move(Line(Left))),
            Edit(ApplyCompletion(All)),
            Undo,
            Redo,
          ],
        );
      play(type_keys("case|(="), Edit(Insert("x")), Edit(Paste("f")));
      play([Edit(Paste("case|x=>"))], backspace, backspace);
      play(
        [Edit(Paste("case|1=>0|2=>1"))],
        backspace,
        Edit(Insert("f")),
      );
    },
  );

let recut_caret =
  Alcotest.test_case(
    "A deletion keeps the caret at the cut when the fragment splits into tokens",
    `Quick,
    () => {
      let select = (a, b) => Edit(Select(PointToPoint((at(a), at(b)))));
      let caret = Alcotest.testable(Zipper.pp_caret, Zipper.equal_caret);
      let play = (q, a, b, expected) =>
        run(
          ~attempt=_ => (),
          ~observe=
            (_, key, _, m) => {
              let z = zipper(m);
              switch (key) {
              | Edit(Destruct(Local(_))) =>
                Alcotest.(check(pair(caret, option(string))))(
                  "cut",
                  expected,
                  (z.caret, Zipper.caret_token(z)),
                )
              | Edit(Destruct(Line(_))) =>
                Alcotest.(check(string))(
                  "delete to start",
                  "e,=" ++ q ++ ">=" ++ q ++ "]" ++ q,
                  Printer.of_zipper(~holes="", ~concave_holes="", z),
                )
              | _ => ()
              };
            },
          [
            Edit(Paste(q ++ "else,=>=]")),
            select(9, 7),
            /* Keep the unfinished halves on either side of the fragment. */
            Edit(Insert(q ++ ">=" ++ q)),
            select(a, b),
            backspace,
            Edit(Destruct(Line(Left))),
          ],
        );
      List.iter(
        quotes,
        ~f=q => {
          play(q, 4, 2, (Inner(0), Some("ee")));
          play(q, 1, 4, (Outer, Some("e")));
        },
      );
    },
  );

let put_down_over_partial_string =
  Alcotest.test_case(
    "Tab putting down a delimiter after a partial string selection stays Outer",
    `Quick,
    () => {
      let check_seq = (sel_dir: Util.Direction.t, next_dir: Util.Direction.t) =>
        run(
          ~attempt=_ => (),
          ~observe=
            (_, key, _, m) => {
              view_page(m);
              switch (key) {
              | Tab =>
                Alcotest.(check(bool))(
                  "caret stays Outer after Put_down",
                  true,
                  Zipper.equal_caret(Outer, zipper(m).caret),
                )
              | _ => ()
              };
            },
          [
            Edit(Paste("type ")),
            Edit(Paste("\"")),
            Edit(Select(Resize(Local(sel_dir, ByChar)))),
            Tab,
            Edit(Select(Resize(Local(next_dir, ByChar)))),
          ],
        );
      check_seq(Right, Left);
      check_seq(Left, Right);
    },
  );

let visible_ids = source => Util.Id.Set.of_list(Segment.IDs.all(source));

/* Each annotation must still refer to the same visible pieces.
   Two independently completed holes may have different synthetic ids. */
let same_sites = (visible, a, b) => {
  let sites = (ann: Language.IdTagged.IdTag.t) =>
    List.map(ann.ids, ~f=id =>
      Option.some_if(Util.Id.Set.mem(visible, id), id)
    );
  Language.Grammar.equal_exp_t(
    (x, y) => List.equal(Option.equal(Util.Id.equal), sites(x), sites(y)),
    a,
    b,
  );
};

let same_program = (visible, a, b) =>
  same_sites(visible, a, b)
  && Language.Equality.syntactic_with_annotations.exp(a, b);

/* Rebuild from the visible pieces, bypassing both semantic parse caches. */
let rebuild = source => {
  let (masks, completed) = Test_RoundtripFuzz.complete(source);
  MakeTerm.go_impl(~masks, completed).term;
};

/* Recheck the verified term with its own ids. A second completion of
   `:[2`, for instance, gives its missing pieces different ids. */
let recheck = (~settings, z, term) =>
  CachedStatics.init_from_term(
    ~settings,
    ~is_dynamic_term=false,
    /* Statics.mk keys its memo table on the expected type too. Give the
       same SynSwitch expectation a fresh id so this check always misses. */
    ~ana=Language.Typ.fresh(Unknown(SynSwitch)),
    ~probe_ids=CachedStatics.probe_ids_of_zipper(z),
    term,
  );

let same_marks = (cached: CachedStatics.t, fresh: CachedStatics.t) => {
  let marks = Test_Statics_Prelude.collect_errors;
  Language.Id.Map.equal(
    List.equal(Test_Statics_Prelude.equal_mark),
    marks(cached.info_map),
    marks(fresh.info_map),
  );
};

/* Even a site with no marks supplies types to the inspector. Only compare
   entries for written pieces, since statics also creates its own sites. */
let same_source_info = (visible, cached, fresh) => {
  open Language;
  let types = (info: Info.t) =>
    switch (info) {
    | InfoExp({ syn_ty, elab_syn_ty, _ }) => [syn_ty, elab_syn_ty]
    | InfoPat({ syn_ty, ty, _ }) => [syn_ty, ty]
    | InfoTyp({ ty, _ }) => [ty]
    | InfoMod({ ty, _ }) => Option.to_list(ty)
    | InfoTPat(_)
    | InfoSig(_)
    | InfoHyp(_)
    | InfoMPat(_)
    | InfoLabel(_)
    | InfoDrv(_)
    | Secondary(_) => []
    };
  let same = (a, b) =>
    Sort.equal(Info.sort_of(a), Info.sort_of(b))
    && List.equal(Typ.equal, types(a), types(b));
  List.for_all(Util.Id.Set.to_list(visible), ~f=id =>
    Option.equal(same, Id.Map.find(cached, id), Id.Map.find(fresh, id))
  );
};

let same_statics = (~visible, cached: CachedStatics.t, fresh: CachedStatics.t) => {
  if (!same_source_info(visible, cached.info_map, fresh.info_map)) {
    wrong("fresh", "source info", "different entries or inferred types");
  };
  if (!same_marks(cached, fresh)) {
    wrong("fresh", "marks", "different marks or sites");
  };
  if (!List.equal(Util.Id.equal, cached.warning_ids, fresh.warning_ids)) {
    wrong("fresh", "warnings", "different warning sites");
  };
  if (!same_program(visible, cached.elaborated, fresh.elaborated)) {
    wrong("fresh", "elaboration", "different from fresh statics");
  };
};

/* Stuck values must retain their operands as well as any captured environment. */
let same_value = (a, b) =>
  Test_Evaluator_Prelude.value_comparison(
    ~ignore_unknown_provenance=false,
    (),
  ).
    equal(
    a,
    b,
  );

/* A result delivered to the cell must agree with evaluation without reuse. */
let same_result = (cached, fresh) => {
  Language.ProgramResult.(
    switch (cached, fresh) {
    | (ResultOk(a), ResultOk(b)) when same_value(a.result, b.result) => ()
    /* An edit may introduce divergence. Exhausting the same step budget
       on both sides agrees only on that bounded observation. */
    | (ResultFail(Timeout), ResultFail(Timeout)) => ()
    /* A pending result or even a shared evaluator error gives no value.
       Any new outcome must fail until we define how to compare it. */
    | _ =>
      wrong("fresh", "evaluation", "the cell and a new evaluation disagree")
    }
  );
};

let timeout_agreement =
  Alcotest.test_case(
    "a timeout agrees only with another timeout",
    `Quick,
    () => {
      open Language;
      let timeout = ProgramResult.ResultFail(Timeout);
      let value =
        ProgramResult.ResultOk({
          ProgramResult.result: IdTagged.FreshGrammar.Exp.int(1),
          state: EvaluatorState.empty,
        });
      same_result(timeout, timeout);
      let rejects = (a, b) =>
        switch (same_result(a, b)) {
        | exception (Mismatch("fresh", "evaluation", _)) => ()
        | () => Alcotest.fail("a one-sided timeout passed")
        };
      rejects(timeout, value);
      rejects(value, timeout);
    },
  );

let agrees_after_key = (m: History.Model.t) => {
  let cell = Option.value_exn(scratch_cell(m));
  let settings = m.current.globals.settings.core;
  let z = zipper(m);
  let syntax = cell.editor.editor.syntax;
  if (!Poly.equal(syntax.segment, Zipper.unselect_and_zip(z))
      || !
           List.equal(
             Util.Id.equal,
             syntax.selection_ids,
             Selection.selection_ids(z.selection),
           )) {
    wrong("fresh", "syntax", Test_Editing.printer(z));
  };
  let cached = CodeEditable.Model.get_statics(cell.editor);
  let source = MakeTerm.semantic_source(z);
  let visible = visible_ids(source);
  if (!same_program(visible, cached.term, rebuild(source))) {
    wrong("fresh", "semantic term", Test_Editing.printer(z));
  };
  let fresh = recheck(~settings, z, cached.term);
  same_statics(~visible, cached, fresh);
  same_result(
    Util.Calc.get_value(cell.result.result),
    evaluate_program(~settings, ~prev=Language.IncrEval.empty, fresh),
  );
};

/* Retyping identical text changes the sites. Dropping its errors
   alone must also be observable. */
let different_observations =
  Alcotest.test_case(
    "fresh checks distinguish hole operands, visible sites and marks",
    `Quick,
    () => {
      let hole = n => {
        open Language;
        let int = IdTagged.FreshGrammar.Exp.int;
        Exp.fresh(MultiHole([Exp(int(1)), Exp(int(n))]));
      };
      Alcotest.(check(bool))(
        "same operands",
        true,
        same_value(hole(2), hole(2)),
      );
      Alcotest.(check(bool))(
        "stale operand",
        false,
        same_value(hole(2), hole(3)),
      );
      let parse = () =>
        Option.value_exn(Parser.to_zipper(~root=Exp, "1 + true"));
      let z = parse();
      let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
      let other = MakeTerm.from_zip_for_sem(parse(), ~root=Exp).term;
      let source = MakeTerm.semantic_source(z);
      let fresh = recheck(~settings=Language.CoreSettings.on, z, term);
      let again = recheck(~settings=Language.CoreSettings.on, z, term);
      Alcotest.(check(bool))(
        "independent statics maps",
        false,
        phys_equal(fresh.info_map, again.info_map),
      );
      Alcotest.(check(bool))(
        "different ids",
        false,
        same_sites(visible_ids(source), term, other),
      );
      let folded =
        Option.value_exn(Parser.to_zipper(~root=Exp, "^^fold((1, 2))"));
      let folded_term = MakeTerm.from_zip_for_sem(folded, ~root=Exp).term;
      let folded_source = MakeTerm.semantic_source(folded);
      let stale_inner =
        Language.Exp.map_term(
          ~f_exp=
            (continue, e) =>
              switch (e.term) {
              | Atom(Int(n)) when Util.Bigint.(equal(n, of_int(1))) =>
                Language.Exp.fresh(e.term)
              /* Only the inner literal changes id in this negative control. */
              | _ => continue(e)
              },
          folded_term,
        );
      Alcotest.(check(bool))(
        "different inner projector id",
        false,
        same_sites(visible_ids(folded_source), folded_term, stale_inner),
      );
      Alcotest.(check(bool))(
        "missing marks",
        false,
        same_marks(
          fresh,
          {
            ...fresh,
            info_map: CachedStatics.empty.info_map,
          },
        ),
      );
    },
  );

let different_source_info =
  Alcotest.test_case(
    "a correct value can hide stale statics at a source site",
    `Quick,
    () => {
      open Language;
      let z = Option.value_exn(Parser.to_zipper(~root=Exp, "1 + 2"));
      let visible = visible_ids(MakeTerm.semantic_source(z));
      let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
      let fresh = recheck(~settings=CoreSettings.on, z, term);
      let rejects =
          (~info_map=fresh.info_map, ~elaborated=fresh.elaborated, what) => {
        let cached = {
          ...fresh,
          info_map,
          elaborated,
        };
        switch (same_statics(~visible, cached, fresh)) {
        | exception (Mismatch("fresh", part, _)) =>
          Alcotest.(check(string))("detected difference", what, part)
        | () => Alcotest.fail("missed stale " ++ what)
        };
      };
      rejects(~info_map=Statics.Map.empty, "source info");
      let info_map =
        Statics.Map.update_exp(
          Exp.rep_id(term),
          info =>
            {
              ...info,
              syn_ty: IdTagged.FreshGrammar.Typ.bool(),
            },
          fresh.info_map,
        );
      rejects(~info_map, "source info");
      let e = fresh.elaborated;
      let elaborated = {
        ...e,
        annotation: {
          ...e.annotation,
          ids: [Id.mk()],
        },
      };
      rejects(~elaborated, "elaboration");
    },
  );

let evaluates =
  Alcotest.test_case(
    "an edit after a move agrees with a fresh check",
    `Quick,
    () => {
      let expected = ref(["3", "3", "33"]);
      run(
        ~evaluate=evaluate_scratch,
        ~attempt=_ => (),
        ~observe=
          (_, _, _, after) => {
            agrees_after_key(after);
            switch (shown_value(after)) {
            | Some({ term: Atom(Int(n)), _ }) =>
              Alcotest.(check(string))(
                "shown value",
                List.hd_exn(expected^),
                Util.Bigint.to_string(n),
              );
              expected := List.tl_exn(expected^);
            | Some(_)
            | None => Alcotest.fail("the cell should show an integer")
            };
          },
        [
          Edit(Paste("1 + 2")),
          Edit(Move(Line(Left))),
          Edit(Insert("3")),
        ],
      );
      Alcotest.(check(int))("all steps", 0, List.length(expected^));
    },
  );

/* The function stands where the point's label should be, so the point's error
   mark is drawn at both. The result shows the function as a fold, which has
   the same id as the hidden `fun`: the mark must not look for the latter.
   What is drawn at the end must be that result, else nothing is tested. */
let point_before_function =
  Alcotest.test_case("a point before a function, evaluated", `Quick, () =>
    List.iter(
      [
        type_keys(".fun"),
        type_keys("fun x -> x") @ [Edit(Move(Start)), Edit(Insert("."))],
      ],
      ~f=keys => {
        let value = ref(None);
        run(
          ~evaluate=evaluate_scratch,
          ~attempt=_ => (),
          ~observe=
            (_, _, _, m) => {
              view_page(m);
              value := shown_value(m);
            },
          keys,
        );
        switch (value^) {
        | Some({
            term:
              Dot(_, { term: MultiHole([Exp({ term: Fun(_), _ })]), _ }),
            _,
          }) =>
          ()
        | Some(_)
        | None => Alcotest.fail("the result is not a point before a function")
        };
      },
    )
  );

/* A result can show one thing of the program several times. */
let shown_twice =
  Alcotest.test_case("a result that shows one thing twice", `Quick, () =>
    List.iter(
      [
        "let f = fun x -> x in (f, f)",
        "let x = ? in (x, x)",
        "let x = 1 2 3 in (x, x)",
        "let t = (1, 2, 3) in (t, t)",
      ],
      ~f=text =>
      run(
        ~evaluate=evaluate_scratch,
        ~attempt=_ => (),
        ~observe=
          (_, _, _, m) =>
            Alcotest.(check(bool))(
              "has a result",
              true,
              Option.is_some(shown_result(m)),
            ),
        [Edit(Paste(text))],
      )
    )
  );

/* The paste both expands a livelit and opens a comment after it.
   The inner offset belongs to the comment. */
let livelit_comment =
  Alcotest.test_case(
    "expanding a pasted livelit leaves the caret in the following comment",
    `Quick,
    () => {
      let play = keys =>
        run(
          ~attempt=_ => (),
          ~observe=
            (_, key, _, after) =>
              switch (key) {
              | Redo
              | Edit(Insert("x")) =>
                let z = zipper(after);
                let (left, _) = z.relatives.siblings;
                Alcotest.(check(bool))(
                  "livelit",
                  true,
                  switch (List.last(left)) {
                  | Some(Projector({ kind: Livelit, _ })) => true
                  | _ => false
                  },
                );
                Alcotest.(check(option(string)))(
                  "inside comment",
                  Some(Poly.equal(key, Redo) ? "##" : "#x#"),
                  Zipper.caret_token(z),
                );
              | _ => ()
              },
          keys @ [Undo, Redo, Edit(Insert("x"))],
        );
      List.iter(["^slider", "^emotion"], ~f=name =>
        play([Edit(Paste("=")), Edit(Paste(name ++ " #"))])
      );
      let stop = Util.Point.mk(~row=1, ~col=10);
      play([
        Edit(Paste("#ab#\n#^slider #\n#c#")),
        Edit(Select(PointToPoint((at(2), stop)))),
        Edit(Copy),
        PasteClipboard,
      ]);
    },
  );

let select_across_pastes =
  Alcotest.test_case(
    "select across two type declarations pasted one after the other",
    `Quick,
    () =>
    run(
      ~attempt=_ => (),
      ~observe=(_, _, _, m) => view_page(m),
      [
        Edit(Paste("type A(x, y) = (x, y) in ")),
        Edit(Paste("type B(x, y) = (y, x) in 0")),
        Edit(Select(All)),
      ],
    )
  );

/* A result writes the declaration of a constructor around it where that has
   ended. A card reads its constructors as text, and the declaration is new
   syntax, which has ids of its own. */
let shows_ended_constructors =
  Alcotest.test_case(
    "a result with constructors whose declarations have ended", `Quick, () =>
    List.iter(
      [
        /* Both the fold and B are printed from the ended declaration. */
        "(type T=B+^^fold(1) in B)",
        ")) in\nlet card: (+Spades, +Jack) = ^^card((Spades, Jack)) in",
        "let (bad, Result) = (type t = Error(?) + Ok(?) in Ok)(1) in ?",
      ],
      ~f=text =>
      run(
        ~evaluate=evaluate_scratch,
        ~attempt=_ => (),
        ~observe=
          (_, _, _, m) => {
            Alcotest.(check(bool))(
              "shows a result",
              true,
              Option.is_some(shown_result(m)),
            );
            view_page(m);
          },
        [Edit(Paste(text))],
      )
    )
  );

/* Every projector, including one hidden in a fold, accepts what the
   page will give it to display (or explicitly reports an error). */
let projectors_fit = (m: History.Model.t) => {
  let syntax = Page.Update.get_editor(m.current).editor.syntax;
  let elaborated =
    Option.value(
      syntax.shape_elaborated,
      ~default=CachedStatics.empty.elaborated,
    );
  Util.Id.Map.iter(
    syntax.projectors,
    ~f=(p: Base.projector) => {
      let (module P) = ProjectorInit.to_module(p.kind);
      let info =
        ProjectorInfo.mk_info(
          ~show_implicit_quantifiers=syntax.shape_show_implicit_quantifiers,
          p,
          ~sample_focus=Language.Sample.Focus.init,
          ~statics=syntax.shape_info_map,
          ~dynamics=syntax.shape_dyn_map,
          ~elaborated=syntax.shape_elaborated,
        );
      let accepted =
        Option.is_some(P.error(p.model, info))
        || ProjectorPerform.can_show(p.kind, info.syntax, ~elaborated);
      if (!accepted) {
        wrong(
          "projector",
          ProjectorCore.Kind.name(p.kind),
          Printer.of_segment(info.syntax),
        );
      };
    },
  );
};

/* The page can be drawn after each key. */
let drawable = ((), _, _, _, after) => {
  projectors_fit(after);
  view_page(after);
};

let quote_in_textarea =
  Alcotest.test_case(
    "paste a quote after Enter in a string (#4203)",
    `Quick,
    () => {
      let exposed = m =>
        Alcotest.(check(string))(
          "the edited characters are visible as code",
          "\"1\\n\"\"",
          Test_Undo.text_of(m)
          |> String.filter(~f=c => !Char.is_whitespace(c)),
        );
      run(
        ~attempt=_ => (),
        ~observe=
          (_, key, _, m) => {
            view_page(m);
            switch (key) {
            | Edit(Project(NewlineInString))
            | Undo =>
              Alcotest.(check(string))(
                "projected text",
                "1\n",
                Test_StringEnterProjector.content(zipper(m)),
              )
            | PasteInTextArea(_)
            | Redo => exposed(m)
            | Edit(Insert("2")) =>
              Alcotest.(check(bool))(
                "next key edits the source",
                true,
                String.is_substring(Test_Undo.text_of(m), ~substring="2"),
              )
            | Edit(Select(All) | Paste(_) | Move(_) | Insert("1")) => ()
            | Tab
            | PasteClipboard
            | Edit(_) =>
              /* quote_in_textarea only emits the setup, paste, undo, redo and insert steps below. */
              Alcotest.fail("unexpected step in quote_in_textarea")
            };
          },
        [
          Edit(Select(All)),
          Edit(Paste("\"")),
          click(at(1)),
          Edit(Insert("1")),
          Edit(Project(NewlineInString)),
          PasteInTextArea("\""),
          Undo,
          Redo,
          Edit(Insert("2")),
        ],
      );
    },
  );

/* The distinct shards of a partly assembled let share one tile id. */
let shared_shards = () => {
  switch (Test_CanonicalCompletion.must_parse("let x = 1 in 0")) {
  | [Tile(t), ..._] =>
    let seen = check_segment_ids(Tile.disassemble(t));
    Alcotest.(check(int))(
      "three shards",
      3,
      List.length(Hashtbl.find_multi(seen, t.id)),
    );
  | _ => Alcotest.fail("expected a let tile")
  };
};

let probe_history = (name, probe, edit, has_probe: Refractors.t => bool) =>
  Alcotest.test_case(name, `Quick, () =>
    run(
      ~attempt=_ => (),
      ~observe=
        (_, key, _, m) => {
          let present = has_probe(zipper(m).refractors);
          switch (key) {
          | Edit(Select(All))
          | Undo => Alcotest.(check(bool))("probe present", true, present)
          | Redo => Alcotest.(check(bool))("probe gone", false, present)
          | Edit(a) when Poly.equal(a, edit) =>
            Alcotest.(check(bool))("probe gone", false, present)
          | Edit(Paste(_) | Move(_) | Probe(_)) => ()
          | Tab
          | PasteClipboard
          | PasteInTextArea(_)
          | Edit(_) =>
            /* delete_probe only emits the setup, edit, undo and redo steps above. */
            Alcotest.fail("unexpected step in probe_history")
          };
        },
      delete_probe(probe, edit),
    )
  );

let tests = (
  "Edit Sequence",
  [
    Alcotest.test_case("a let split into shards", `Quick, shared_shards),
    probe_history("type over a manual probe", ToggleManual, Insert("3"), r =>
      !List.is_empty(r.manuals)
    ),
    probe_history("cut an automatic probe", ToggleAuto, Cut, r =>
      !Util.Id.Map.is_empty(r.multis.ids)
    ),
    no_rules,
    across_forms,
    multiline,
    split_comment,
    recut_ids,
    wrap_again,
    put_down_over_partial_string,
    select_across_pastes,
    evaluates,
    timeout_agreement,
    different_observations,
    different_source_info,
    point_before_function,
    shown_twice,
    recut_caret,
    livelit_comment,
    shows_ended_constructors,
    quote_in_textarea,
  ]
  @ law(
      ~quick=0,
      ~count=75,
      ~parts=5,
      ~max_shrinks=20,
      ~kinds=["fresh"],
      ~evaluate=evaluate_scratch,
      ~start=((), _, _, _, after) => agrees_after_key(after),
      "every key agrees with a fresh check and evaluation",
    )
  @ law(
      ~quick=2,
      ~parts=20,
      /* Short histories: a native quote paste with follow-up edits, or a few keys on a slide. */
      ~cases=
        QCheck.Gen.(
          oneof([
            {
              let* paste = textarea_pastes(return("\""));
              let+ steps =
                list_size(int_range(2, 4), block(~slides=true, "\"\""));
              paste @ List.concat(steps);
            },
            histories_of(
              ~min_blocks=2,
              ~max_blocks=4,
              ~slide=slide_slice(~max_lines=4),
              (),
            ),
          ])
        ),
      ~slow_cases=histories_of(~slide=slide_source, ()),
      ~max_shrinks=60,
      ~evaluate=evaluate_scratch,
      ~kinds=["projector"],
      ~start=drawable,
      "after each edit every projector fits its operand and the page draws",
    ),
);
