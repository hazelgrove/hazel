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
  | PasteClipboard
  | SetAutoprobe(AutoProbe.t);

let show_key =
  fun
  | Edit(a) => Action.show(a)
  | Tab => "Tab"
  | Undo => "Undo"
  | Redo => "Redo"
  | PasteClipboard => "Paste clipboard"
  | SetAutoprobe(m) => "SetAutoprobe(" ++ AutoProbe.show(m) ++ ")";

let show = keys => String.concat(~sep="; ", List.map(keys, ~f=show_key));
let zipper = (m: History.Model.t) =>
  Page.Update.get_editor(m.current).editor.state.zipper;

let step = (clipboard, m: History.Model.t, key) => {
  let paste = text =>
    Action.Paste(Parser.prepare_clipboard(zipper(m), text));
  let active = a => Page.Update.Globals(ActiveEditor(a));
  let action: Page.Update.t =
    switch (key) {
    | Undo => Globals(Undo)
    | Redo => Globals(Redo)
    | Tab => Editors(Scratch(CellAction(MainEditor(TAB))))
    | SetAutoprobe(mode) => Globals(Set(SetAutoprobe(mode)))
    | PasteClipboard => active(paste(clipboard^))
    | Edit(Paste(text)) => active(paste(text))
    | Edit((Copy | Cut) as a) =>
      clipboard := Test_Editing.copy_selection(zipper(m));
      active(a);
    | Edit(a) => active(a)
    };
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
    );
  | u => u.model
  };
};

let run = (~observe, ~attempt, keys) => {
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
          let after = step(clipboard, before, key);
          observe(before, key, text, after);
          after;
        };
        ignore(List.fold(keys, ~init=Test_Undo.mk_model(), ~f=edit));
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

let source = {
  open QCheck.Gen;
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
  oneof_weighted([(5, intact), (3, damaged), (2, pieces)]);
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

let block = s => {
  open QCheck.Gen;
  let move =
    oneof_list(
      Action.[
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
      ],
    );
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
    (5, oneof_list([[Undo], [Redo], [Undo, Redo], [Undo, Undo]])),
    (
      3,
      one([
        Edit(Project(SetIndicated(Specific(Fold)))),
        Edit(Project(RemoveIndicated)),
      ]),
    ),
    (
      3,
      one([
        Edit(Probe(ToggleManual)),
        Edit(Probe(ToggleAuto)),
        Edit(Probe(ToggleStatics)),
        Edit(Probe(RemoveAll)),
        SetAutoprobe(Off),
        SetAutoprobe(Caret),
        SetAutoprobe(All),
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
    across(10),
    across(11),
  ]);
};

let histories = {
  open QCheck.Gen;
  let* s = source;
  let* initial =
    oneof_weighted([
      (9, return(type_keys(s))),
      (9, return([Edit(Paste(s))])),
      (1, gestures),
    ]);
  let* p = point(s);
  let+ steps = list_size(int_range(6, 21), block(s));
  initial @ [click(p), ...List.concat(steps)];
};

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
let check = (~attempt, keys) => {
  let prefix = ref([]);
  let record = key => {
    attempt();
    prefix := [key, ...prefix^];
  };
  switch (run(~observe=(_, _, _, _) => (), ~attempt=record, keys)) {
  | () => None
  | exception e => Some((location(e), List.rev(prefix^), e))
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
      deletions(Token.to_list(s), cs =>
        give(Edit(Paste(String.concat(cs))))
      )
    | _ => ()
    };
  QCheck.Shrink.list_elems(pasted, keys, yield);
};

let rec shorten = ((where, keys, _) as fault) => {
  let same = smaller =>
    check(~attempt=() => (), smaller)
    |> Option.filter(~f=((line, _, _)) => String.equal(where, line));
  switch (
    shrink(keys)
    |> QCheck.Iter.map(same)
    |> QCheck.Iter.find(Option.is_some)
    |> Option.join
  ) {
  | None => fault
  | Some(found) => shorten(found)
  };
};

let law = {
  let actions = QuickAndSlow.aim("actions tried");
  let crashes = QuickAndSlow.aim("crashes");
  let faults = ref([]);
  let trial = keys => {
    switch (check(~attempt=() => QuickAndSlow.reach(actions), keys)) {
    | None => ()
    | Some((where, prefix, _) as found) =>
      QuickAndSlow.reach(crashes);
      let is_shorter = ((line, keys, _)) =>
        String.equal(line, where)
        && List.length(keys) <= List.length(prefix);
      if (!List.exists(faults^, ~f=is_shorter)) {
        faults :=
          [
            found,
            ...List.filter(faults^, ~f=((line, _, _)) =>
                 !String.equal(line, where)
               ),
          ];
      };
    };
    true;
  };
  QuickAndSlow.law(
    ~quick=5,
    ~count=500,
    ~aims=[actions, crashes],
    "No sequence of edits raises",
    QCheck.make(~print=show, histories),
    trial,
  )
  |> List.map(~f=((name, speed, draw)) => {
       let report = () => {
         faults := [];
         draw();
         if (!List.is_empty(faults^)) {
           let example = fault => {
             let (line, keys, e) = shorten(fault);
             Printf.sprintf(
               "CRASH %s\n%s\n%s\n%s",
               line,
               show(keys),
               Exn.to_string(e),
               stack(e),
             );
           };
           let by_line = ((a, _, _), (b, _, _)) => String.compare(a, b);
           let examples =
             List.sort(faults^, ~compare=by_line) |> List.map(~f=example);
           Alcotest.failf(
             "%d actions tried, %d crashes\n%s",
             actions.reached,
             crashes.reached,
             String.concat(~sep="\n\n", examples),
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
      let play = (start, a, b, edge, delete, expected) =>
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
            Edit(Insert("#")),
            Edit(Move(Line(edge))),
            delete,
          ],
        );
      play(
        [Edit(Paste("#f((!  ) f((! )#"))],
        12,
        7,
        Left,
        Edit(Destruct(Local(Right, ByChar))),
        "f((!  #) f((#! )#",
      );
      play(type_keys("#abc#"), 2, 3, Right, backspace, "#a#b#c");
    },
  );

/* Every manual probe and multi-probe anchor belongs to a live piece in the
   segment or term map. */
let no_orphan_probes = (m: History.Model.t): bool => {
  let ed = Page.Update.get_editor(m.current).editor;
  let z = ed.state.zipper;
  let term_data = ed.syntax.term_data;
  let seg_ids =
    lazy(
      Zipper.unselect_and_zip(~erase_buffer=true, z)
      |> Segment.IDs.all
      |> Language.Id.Set.of_list
    );
  let live = id =>
    Language.Id.Map.mem(term_data, id)
    || Language.Id.Set.mem(Lazy.force(seg_ids), id);
  List.for_all(z.refractors.manuals, ~f=((id, _)) => live(id))
  && List.for_all(Language.Id.Map.keys(z.refractors.multis.ids), ~f=live);
};

/* When autoprobe is off and no multi-probe anchors exist, no ephemeral probes
   remain. */
let no_stale_ephemerals = (m: History.Model.t): bool => {
  let z = zipper(m);
  !(
    Poly.equal(m.current.globals.settings.autoprobe_mode, AutoProbe.Off)
    && Language.Id.Map.is_empty(z.refractors.multis.ids)
    && !Language.Id.Map.is_empty(z.refractors.multis.ephemerals)
  );
};

/* Cursor motion leaves no completion buffer open, and undo/redo holds a buffer
   only if it matches a fresh TyDi completion at the restored caret. */
let no_stale_completion_buffer = (key: key, m: History.Model.t): bool => {
  let ed = Page.Update.get_editor(m.current);
  let z = ed.editor.state.zipper;
  if (!Selection.is_buffer(z.selection)) {
    true;
  } else {
    switch (key) {
    | Edit(Move(_) | Unselect) => false
    | Undo
    | Redo =>
      let clean = Buffer.buffer_clear(z);
      let expected =
        m.current.globals.settings.core.assist
        && m.current.globals.settings.core.statics
          ? Buffer.set_tydi_buffer(
              Indicated.ci_for_completion(clean, ed.statics.info_map),
              clean,
            )
          : clean;
      Selection.is_buffer(expected.selection)
      && String.equal(
           Printer.of_segment(~holes="?", z.selection.content),
           Printer.of_segment(~holes="?", expected.selection.content),
         );
    | _ => true
    };
  };
};

/* Whenever no call stack is pinned, no pinned span remains. */
let pinned_span_matches_pinned_stack = (m: History.Model.t): bool => {
  let sf = zipper(m).refractors.sample_focus;
  Option.is_some(sf.pinned_stack) || Option.is_none(sf.pinned_span);
};

/* The measured caret point lies within the document's measured row range. */
let caret_within_measured_rows = (m: History.Model.t): bool => {
  let ed = Page.Update.get_editor(m.current).editor;
  let pt = Zipper.Caret.point(ed.syntax.measured, ed.state.zipper);
  pt.row >= 0
  && pt.row <= Measured.total_rows(ed.syntax.measured)
  && pt.col >= 0;
};

/* Tab has a completion action if and only if the caret owns a quiver chip. */
let tab_matches_owned_quiver = (m: History.Model.t): bool => {
  let z = zipper(m);
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  Bool.equal(
    Option.is_some(CompletionQuery.tab_action(z)),
    !List.is_empty(CompletionQuery.chips_at_caret(~seg, z)),
  );
};

/* First violated session invariant at the current step, if any. */
let first_invariant_violation =
    (key: key, m: History.Model.t): option(string) =>
  List.find_map(
    [
      ("no_orphan_probes", () => no_orphan_probes(m)),
      ("no_stale_ephemerals", () => no_stale_ephemerals(m)),
      (
        "no_stale_completion_buffer",
        () => no_stale_completion_buffer(key, m),
      ),
      (
        "pinned_span_matches_pinned_stack",
        () => pinned_span_matches_pinned_stack(m),
      ),
      ("caret_within_measured_rows", () => caret_within_measured_rows(m)),
      ("tab_matches_owned_quiver", () => tab_matches_owned_quiver(m)),
    ],
    ~f=((name, holds)) =>
    holds() ? None : Some(name)
  );

let check_invariants = (~attempt, keys): option((string, list(key))) => {
  let prefix = ref([]);
  let failed = ref(None);
  let record = key => {
    attempt();
    prefix := [key, ...prefix^];
  };
  let observe = (_, key, _, after) =>
    if (Option.is_none(failed^)) {
      switch (first_invariant_violation(key, after)) {
      | Some(prop) => failed := Some((prop, List.rev(prefix^)))
      | None => ()
      };
    };
  run(~observe, ~attempt=record, keys);
  failed^;
};

let rec shorten_invariant = ((prop, keys) as fault) => {
  let same = smaller =>
    check_invariants(~attempt=() => (), smaller)
    |> Option.filter(~f=((p, _)) => String.equal(prop, p));
  switch (
    shrink(keys)
    |> QCheck.Iter.map(same)
    |> QCheck.Iter.find(Option.is_some)
    |> Option.join
  ) {
  | None => fault
  | Some(found) => shorten_invariant(found)
  };
};

let session_invariants_law = {
  let actions = QuickAndSlow.aim("actions checked");
  QuickAndSlow.law(
    ~quick=5,
    ~count=250,
    ~aims=[actions],
    "Edit sequences preserve session invariants",
    QCheck.make(~print=show, histories),
    keys =>
    switch (
      check_invariants(~attempt=() => QuickAndSlow.reach(actions), keys)
    ) {
    | None => true
    | Some(fault) =>
      let (prop, minimal) = shorten_invariant(fault);
      QCheck.Test.fail_reportf(
        "Property `%s` failed after:\n%s",
        prop,
        show(minimal),
      );
    }
  );
};

let tests = (
  "Edit Sequence",
  [no_rules, across_forms, multiline, split_comment]
  @ law
  @ session_invariants_law,
);
