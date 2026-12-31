open Haz3lcore;
open Language;
open Web;

/* Random sessions on programs with splices, the regions of client code inside
 * a projector (a livelit's fields, a table's cells). A splice's editor is a
 * window on the program's one zipper, so every action goes through the page's
 * own update (History.Update, as in Test_Undo): keys through the editor's own
 * key handler, clicks as the views send them, in the splice's coordinates in
 * a splice and in the program's outside.
 *
 * After each step the laws below are checked. A step is written so that it
 * means something in any state, which lets QCheck drop steps when shrinking.
 *
 *   SPLICE_HUNT=2000 QCHECK_SEED=7 bash test/run_node.sh test 'SpliceHunt'
 *
 * runs that many sessions against every law and prints the smallest session
 * found for each different failure (SPLICE_LAWS=undo,caret for some laws), to
 * the file SPLICE_OUT. SPLICE_SESSION='((0 ((Click 0 0 1) (Key y))))' plays the
 * sessions given, by a program's number and steps, and prints each state.
 *
 * Ported from core2, with its livelits written as Part 3 defines them,
 * commands with continuations (no do, no Macro). Set aside: the program
 * "livelit, syntax shown", the step Eye, which toggles a livelit's syntax,
 * and the read-only law for a livelit's shown model, as this branch shows
 * no livelit's syntax; and the faults "Down leaves a cell in which a livelit
 * shows its syntax" and "a shown syntax is read with a stray token in the
 * program". Up and Down here leave a cell for the projector's edge and go on
 * in the frame around it, not to the next cell, so the faults about them
 * check the laws only. */

/* PROGRAMS */

/* A livelit with two splices (Test_UserLivelits.two), and one with a list
   of them. */
let two = Test_UserLivelits.two;
let many = (body: string): string =>
  "let ^many = { type Model = (refs=[SpliceRef], n=Int); type Action = Int; type Expansion = Int; "
  ++ "let init = NewSplice(((IntT, Some(\"1\")), fun a -> Pure((refs=[a], n=1)))); "
  ++ "let update = fun m -> fun a -> Pure(m); "
  ++ "let view = fun m -> Pure(Text(\"n\")); "
  ++ "let expand = fun m -> 1 "
  ++ "} in\n"
  ++ body;

let programs = [|
  ("table", "let x = 1 in\n^^table([(a=x, b=2), (a=3, b=4)])"),
  ("table in code", "let t = ^^table([(a=1, b=2)]) in\nt"),
  (
    "table in a table",
    "let x = 1 in\n^^table([(a=^^table([(c=x), (c=2)]), b=3)])",
  ),
  (
    "two tables",
    "let x = 1 in\n(^^table([(a=x, b=2)]), ^^table([(a=3, b=4)]))",
  ),
  ("livelit", two("let x = 1 in\n^^livelit(^two((lo=(x), hi=(2)))) + x")),
  (
    "livelit in a livelit",
    two(
      "let x = 1 in\n^^livelit(^two((lo=(0), hi=(^^livelit(^two((lo=(x), hi=(2))))))))",
    ),
  ),
  (
    "livelit's list",
    many("let x = 1 in\n^^livelit(^many((refs=[(x), (2), (3)], n=1)))"),
  ),
  (
    "livelit in a table",
    two(
      "let x = 1 in\n^^table([(a=^^livelit(^two((lo=(x), hi=(2)))), b=3)])",
    ),
  ),
  (
    "table in a livelit",
    two(
      "let x = 1 in\n^^livelit(^two((lo=(^^table([(a=x, b=2)])), hi=(2))))",
    ),
  ),
  /* no splice: what fails here too is not the splices' */
  ("plain", "let x = 1 in\n[(a=x, b=2), (a=3, b=4)]"),
  ("plain in code", "let t = [(a=1, b=2)] in\nt"),
  ("plain livelit", two("let x = 1 in\nx")),
  ("plain braces", "let y = {let z = 5} in\nlet x = 1 in\nx"),
  ("a fold", "let t = ^^fold([(a=1, b=2)]) in\nt"),
  ("a fold in a body", "let t = 1 in\n^^fold(t) + 2"),
|];

/* STEPS */

[@deriving sexp]
type step =
  | Key(string)
  | Shift(string)
  | Ctrl(string)
  /* the n-th splice, and a place in it */
  | Click(int, int, int)
  | Drag(int, int, int)
  | Click_out(int, int)
  | Drag_out(int, int)
  | Undo
  | Redo
  | Copy
  | Cut
  | Paste
  /* text copied elsewhere */
  | Paste_text(string)
  | Probe
  | Escape
  | Format(int)
  | Project(int);

let show_step =
  fun
  | Key(k) => String.equal(k, " ") ? "Space" : k
  | Shift(k) => "Shift+" ++ k
  | Ctrl(k) => "Ctrl+" ++ k
  | Click(n, r, c) => Printf.sprintf("click(splice %d, %d:%d)", n, r, c)
  | Drag(n, r, c) => Printf.sprintf("drag(splice %d, %d:%d)", n, r, c)
  | Click_out(r, c) => Printf.sprintf("click(%d:%d)", r, c)
  | Drag_out(r, c) => Printf.sprintf("drag(%d:%d)", r, c)
  | Undo => "Undo"
  | Redo => "Redo"
  | Copy => "Copy"
  | Cut => "Cut"
  | Paste => "Paste"
  | Paste_text(s) => Printf.sprintf("paste %S", s)
  | Probe => "Probe"
  | Escape => "Escape"
  | Format(0) => "Format(Indent)"
  | Format(1) => "Format(Spacing)"
  | Format(_) => "Format(Pretty)"
  | Project(0) => "Project(Table)"
  | Project(1) => "Project(Fold)"
  | Project(_) => "Project(remove)";

/* SESSIONS */

type session = {
  mutable now: History.Model.t,
  mutable clipboard: string,
  /* what each undo and each redo should give back, latest first */
  mutable undo: list(string),
  mutable redo: list(string),
};

exception Broken(string, string);
let broken = (law, how) => raise(Broken(law, how));

let editor = (m: History.Model.t): CodeEditable.Model.t =>
  Page.Update.get_editor(m.current);
let zipper = (m): Zipper.t => editor(m).editor.state.zipper;
let segment = (z: Zipper.t): Segment.t =>
  Zipper.unselect_and_zip(~erase_buffer=true, z);
let text = (z: Zipper.t): string => MarkerParse.to_text(z);
/* everything undo restores of an editor: text, ids, caret, selection, probes */
let whole = (z: Zipper.t): string =>
  Zipper.sexp_of_t(z) |> Sexplib.Sexp.to_string;

let editors_of = (scratchpad): Editors.Model.t =>
  Scratch({
    current: 0,
    scratchpads: [scratchpad],
  });

let base: Lazy.t(History.Model.t) =
  lazy({
    let editors = editors_of(ScratchMode.Scratchpad.blank_code("Splices"));
    {
      current: {
        globals: Globals.Model.init(),
        editors,
        explain_this: ExplainThisModel.init,
        selection: Editors.Selection.default_selection(editors),
      },
      undo_stack: [],
      redo_stack: [],
    };
  });

let calculate = (~is_edited, m) => {
  CodeWithStatics.StaticsDebounce.force_on_next := is_edited;
  History.Update.calculate(
    ~schedule_action=_ => (),
    ~is_edited,
    ~dynamics=false,
    m,
  );
};

let parse = (text): Zipper.t =>
  switch (PersistentZipper.parse_text(~source="splices", ~root=Exp, text)) {
  | Some(z) => z
  | None => Alcotest.fail("does not parse: " ++ text)
  };

let parsed = Array.map(programs, ~f=((_, program)) => lazy(parse(program)));

let open_program = z => {
  let m = Lazy.force(base);
  let cell = CellEditor.Model.mk(Editor.Model.mk(z, ~root=Exp));
  let editors =
    editors_of(
      ScratchMode.Scratchpad.mk_code(~name="Splices", ~editor=cell, ()),
    );
  let m = {
    ...m,
    current: {
      ...m.current,
      editors,
    },
  };
  calculate(~is_edited=true, m);
};

let start = (program: int): session => {
  {
    now: open_program(Lazy.force(parsed[program])),
    clipboard: "",
    undo: [],
    redo: [],
  };
};

let update = (m, action: Page.Update.t) =>
  History.Update.update(
    ~import_log=_ => (),
    ~get_log_and=_ => (),
    ~schedule_action=_ => (),
    action,
    m,
  );

/* Nothing happens if the editor refuses, as for a caret already at the end. */
let act = (s: session, a: CodeEditable.Update.t): unit => {
  let action: Page.Update.t = Editors(Scratch(CellAction(MainEditor(a))));
  switch (update(s.now, action)) {
  | exception (Action.Failure.Exception(_)) => ()
  | exception Updated.InvalidAction => ()
  | u =>
    if (u.historic) {
      s.undo = [whole(zipper(s.now)), ...s.undo];
      s.redo = [];
    };
    s.now =
      u.recalculate ? calculate(~is_edited=u.is_edit, u.model) : u.model;
  };
};
let perform = (s, a: Action.t) => act(s, Perform(a));

let key = (~shift=Util.Key.Up, ~ctrl=Util.Key.Up, k): Util.Key.t => {
  key: D(k),
  code: "",
  sys: PC,
  shift,
  meta: Up,
  ctrl,
  alt: Up,
};
let press = (s, k: Util.Key.t) =>
  CodeEditable.Selection.handle_key_event(~selection=(), editor(s.now), k)
  |> Option.iter(~f=act(s));

/* As CodeEditable's copy_selection. */
let copy = (s: session) => {
  let z = zipper(s.now);
  let Printer.{ segment, text, is_whole } = Printer.copied(~shown=false, z);
  let probed =
    List.exists(Segment.ids(segment), ~f=id =>
      List.exists(z.refractors.manuals, ~f=((id', _)) => Id.equal(id, id'))
    );
  if (is_whole && !probed) {
    Parser.set_segment_cache(Some(segment), text);
  };
  s.clipboard = text;
};
let paste = (s: session, str) =>
  perform(s, Paste(Parser.prepare_clipboard(zipper(s.now), str)));

let nth = (xs, n) =>
  List.is_empty(xs) ? None : List.nth(xs, n mod List.length(xs));

let travel = (s: session, back: bool) => {
  let (from, action: Page.Update.t) =
    back ? (s.undo, Globals(Undo)) : (s.redo, Globals(Redo));
  let was = whole(zipper(s.now));
  switch (update(s.now, action)) {
  | exception Updated.InvalidAction =>
    if (!List.is_empty(from)) {
      broken("undo", "nothing to go back to after an edit");
    }
  | u =>
    switch (from) {
    | [] => broken("undo", "went back with nothing to go back to")
    | [expected, ...rest] =>
      let got = zipper(u.model);
      if (!String.equal(whole(got), expected)) {
        broken("undo", (back ? "undo gives " : "redo gives ") ++ text(got));
      };
      if (back) {
        s.undo = rest;
        s.redo = [was, ...s.redo];
      } else {
        s.redo = rest;
        s.undo = [was, ...s.undo];
      };
      s.now = calculate(~is_edited=true, u.model);
    }
  };
};

let run = (s: session, step: step): unit => {
  let splice = n =>
    nth(
      List.map(
        Segment.splices(segment(zipper(s.now))), ~f=(sp: Base.splice) =>
        sp.id
      ),
      n,
    );
  let point = (row, col): Util.Point.t => {
    row,
    col,
  };
  switch (step) {
  | Key(k) => press(s, key(k))
  | Shift(k) => press(s, key(~shift=Down, k))
  | Ctrl(k) => press(s, key(~ctrl=Down, k))
  | Click(n, r, c) =>
    Option.iter(splice(n), ~f=id =>
      perform(s, Move(SplicePoint(id, point(r, c))))
    )
  | Drag(n, r, c) =>
    Option.iter(splice(n), ~f=id =>
      perform(s, Select(Resize(SplicePoint(id, point(r, c)))))
    )
  | Click_out(r, c) => perform(s, Move(Point(point(r, c), None)))
  | Drag_out(r, c) =>
    perform(s, Select(Resize(Point(point(r, c), None))))
  | Undo => travel(s, true)
  | Redo => travel(s, false)
  | Copy => copy(s)
  | Cut =>
    copy(s);
    perform(s, Cut);
  | Paste => paste(s, s.clipboard)
  | Paste_text(str) => paste(s, str)
  | Probe => perform(s, Probe(ToggleManual))
  /* by the action: the key asks the page for an open command palette */
  | Escape => perform(s, Unselect)
  | Format(0) => perform(s, Format(Indent))
  | Format(1) => perform(s, Format(Spacing))
  | Format(_) => perform(s, Format(Pretty))
  | Project(0) => perform(s, Project(SetIndicated(Specific(Table))))
  | Project(1) => perform(s, Project(SetIndicated(Specific(Fold))))
  | Project(_) => perform(s, Project(RemoveIndicated))
  };
};

/* THE LAWS */

/* All pieces of a segment in the order of the text, with their ids; a splice
   that is `hidden` without what is in it. */
let rec pieces = (~hidden=_ => false, seg: Segment.t): list((Id.t, string)) =>
  List.concat_map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) => [
        (
          t.id,
          String.concat(~sep="_", Tile.label(t))
          ++ "/"
          ++ String.concat(List.map(t.shards, ~f=string_of_int)),
        ),
        ...List.concat_map(t.children, ~f=pieces(~hidden)),
      ]
    | Grout({ id, shape: Convex, _ }) => [(id, "?")]
    | Grout({ id, shape: Concave, _ }) => [(id, "~")]
    | Secondary(w) => [(w.id, Haz3lcore.Secondary.get_string(w.content))]
    | Projector(p) => [
        (p.id, ProjectorCore.Kind.name(p.kind)),
        ...pieces(~hidden, p.syntax),
      ]
    | Splice(s) => [
        (s.id, "splice"),
        ...hidden(s.id) ? [] : pieces(~hidden, s.content),
      ]
    }
  );
let show_pieces = ps => String.concat(~sep=" ", List.map(ps, ~f=snd));
let equal_pieces =
  List.equal(((i, a), (j, b)) => Id.equal(i, j) && String.equal(a, b));

/* Two lists of pieces without what they begin and end with alike. */
let differing = (x, y) => {
  let same = ((i, a), (j, b)) => Id.equal(i, j) && String.equal(a, b);
  let rec skip = (x, y) =>
    switch (x, y) {
    | ([p, ...x], [q, ...y]) when same(p, q) => skip(x, y)
    | _ => (x, y)
    };
  let (x, y) = skip(x, y);
  let (x, y) = skip(List.rev(x), List.rev(y));
  (List.rev(x), List.rev(y));
};

let rec projectors = (seg: Segment.t): list(Base.projector) =>
  List.concat_map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Projector(p) => [p, ...projectors(p.syntax)]
    | Splice(s) => projectors(s.content)
    | Tile(t) => List.concat_map(t.children, ~f=projectors)
    | Grout(_)
    | Secondary(_) => []
    }
  );

let around_caret = (z: Zipper.t): list(Id.t) =>
  List.map(z.relatives.ancestors, ~f=((a, _)) => Ancestor.id(a));

/* Typing, deleting, pasting and cutting change the program at the caret
   only. */
let is_local_edit =
  fun
  | Key(_)
  | Shift(_)
  | Ctrl(_)
  | Cut
  | Paste
  | Paste_text(_) => true
  | Click(_)
  | Drag(_)
  | Click_out(_)
  | Drag_out(_)
  | Undo
  | Redo
  | Copy
  | Probe
  | Escape
  | Format(_)
  | Project(_) => false;
/* Format works on the whole program, but may change spaces only. */
let is_format =
  fun
  | Format(_) => true
  | _ => false;

let law_apart = (step, before: Zipper.t, after: Zipper.t) => {
  let (b, a) = (segment(before), segment(after));
  let solid = ps =>
    List.filter(ps, ~f=((_, s)) =>
      !List.mem([" ", "\n", "", "?", "~"], s, ~equal=String.equal)
    );
  let same = (what, x, y) =>
    if (!equal_pieces(x, y)) {
      let texts = List.map(~f=snd);
      let same_text = List.equal(String.equal, texts(x), texts(y));
      let (x, y) = differing(x, y);
      broken(
        "apart",
        what
        ++ (same_text ? " (ids only): " : ": ")
        ++ show_pieces(x)
        ++ " BECOMES "
        ++ show_pieces(y),
      );
    };
  if (is_format(step)) {
    same("format changes code", solid(pieces(b)), solid(pieces(a)));
  } else if (is_local_edit(step)) {
    switch (Zipper.splice_context(before)) {
    | Some(id) =>
      let hidden = Id.equal(id);
      same(
        "edit in a splice changes the outside",
        pieces(~hidden, b),
        pieces(~hidden, a),
      );
    | None => ()
    };
    /* what the caret was not in is as it was, if it is still there */
    let ours = around_caret(before);
    let now = projectors(a);
    List.iter(projectors(b), ~f=p =>
      if (!List.mem(ours, p.id, ~equal=Id.equal)) {
        switch (List.find(now, ~f=q => Id.equal(q.id, p.id))) {
        | None => ()
        | Some(q) =>
          same(
            "edit elsewhere changes a projector",
            pieces(p.syntax),
            pieces(q.syntax),
          )
        };
      }
    );
  };
};

let sorted = ids => List.sort(ids, ~compare=Id.compare);

let law_statics = (m: History.Model.t) => {
  let st = editor(m).statics;
  let settings = {
    ...m.current.globals.settings.core,
    dynamics: false,
  };
  let fresh =
    CachedStatics.init(
      ~settings,
      ~is_dynamic_term=false,
      ~stitch=Fn.id,
      ~root=Exp,
      zipper(m),
    );
  let same = (what, x, y) =>
    if (!List.equal(Id.equal, sorted(x), sorted(y))) {
      broken(
        "statics",
        Printf.sprintf(
          "%s: %d in the editor, %d in the program",
          what,
          List.length(x),
          List.length(y),
        ),
      );
    };
  same("errors", st.error_ids, fresh.error_ids);
  same("warnings", st.warning_ids, fresh.warning_ids);
  same("terms", Id.Map.keys(st.info_map), Id.Map.keys(fresh.info_map));
};

/* One key of the editor, without the page. */
let step_with = (m: History.Model.t) => {
  let ed = editor(m);
  let settings = m.current.globals.settings.core;
  let syntax = CachedSyntax.init(zipper(m));
  (a, z: Zipper.t) =>
    Perform.go(
      ~settings,
      ~statics=ed.statics,
      ~syntax,
      ~root=Exp,
      a,
      {
        zipper: z,
        col_target: None,
      },
    )
    |> Result.ok;
};
let without_buffer = m => Buffer.buffer_clear(zipper(m));
let same_place = (a: Zipper.t, b: Zipper.t) =>
  Zipper.equal_caret(a.caret, b.caret)
  && Relatives.equal(a.relatives, b.relatives);
let place = (z: Zipper.t) =>
  Option.is_some(Zipper.splice_context(z))
    ? "in a splice" : "outside the splices";

/* Each arrow leads on from the caret: out of the splice it is in, and of those
   it meets in the next steps, up to an end of the program; and a letter can be
   typed where the caret is. */
let walk = (~law, m: History.Model.t, z0, name, a: Action.t) => {
  let go = step_with(m);
  let most = 4 * String.length(text(z0)) + 50;
  let rec next = (n, z: Zipper.t) => {
    let inside = Option.is_some(Zipper.splice_context(z));
    if (n > most) {
      broken(law, name ++ " never leads out of the splices");
    } else if (inside || n < 25) {
      switch (go(a, z)) {
      | Some(z') when !same_place(z, z') => next(n + 1, z')
      | _ =>
        if (inside) {
          broken(law, name ++ " stops in a splice");
        }
      };
    };
  };
  next(0, z0);
};
let law_caret = (m: History.Model.t) => {
  let z0 = without_buffer(m);
  walk(~law="caret", m, z0, "Left", Move(Local(Left, ByChar)));
  walk(~law="caret", m, z0, "Right", Move(Local(Right, ByChar)));
  if (Option.is_none(step_with(m, Insert("x"), z0))) {
    broken("caret", "nothing can be typed " ++ place(z0));
  };
};
let law_vertical = (m: History.Model.t) => {
  let z0 = without_buffer(m);
  walk(~law="vertical", m, z0, "Up", Move(Vertical(Up, ByChar)));
  walk(~law="vertical", m, z0, "Down", Move(Vertical(Down, ByChar)));
};

/* What each splice holds, without comments and blanks at its edges: those stay
   outside a table's cell when it is read. */
let splice_texts = (z: Zipper.t): list(string) => {
  let trim = List.drop_while(~f=Piece.is_secondary);
  Segment.splices(segment(z))
  |> List.map(~f=(s: Base.splice) =>
       s.content
       |> trim
       |> List.rev
       |> trim
       |> List.rev
       |> MarkerParse.seg_to_text
       |> String.strip
     );
};

/* Not for unfinished code: the text has no mark for a splice's borders, and
   what is missing a delimiter in a splice takes one from outside it. */
let rec finished = (seg: Segment.t): bool =>
  List.for_all(
    seg,
    ~f=
      fun
      | Tile(t) =>
        Tile.is_complete(t) && List.for_all(t.children, ~f=finished)
      | Splice(s) => finished(s.content)
      | Projector(p) => finished(p.syntax)
      | Grout(_)
      | Secondary(_) => true,
  );

let law_reread = (m: History.Model.t) =>
  if (finished(segment(zipper(m)))) {
    let z = zipper(m);
    /* Livelit splices are chosen by the model type. Reopen the printed
       text in a fresh editor, just as we opened the original program. */
    let reopened = text(z) |> parse |> open_program |> zipper;
    let (x, y) = (splice_texts(z), splice_texts(reopened));
    /* code that would run into what is beside it comes back in parentheses */
    let same = (x, y) =>
      String.equal(x, y) || String.equal("(" ++ x ++ ")", y);
    if (!List.equal(same, x, y)) {
      let show = String.concat(~sep=" | ");
      broken(
        "reread",
        "[" ++ show(x) ++ "] comes back as [" ++ show(y) ++ "]",
      );
    };
  };

/* No id twice, but for the parts of one unfinished form. */
let law_ids = (m: History.Model.t) => {
  let seen = Stdlib.Hashtbl.create(100);
  List.iter(
    pieces(segment(zipper(m))),
    ~f=((id, what)) => {
      if (List.mem(
            Stdlib.Hashtbl.find_all(seen, id),
            what,
            ~equal=String.equal,
          )) {
        broken("ids", "two pieces have one id: " ++ what);
      };
      Stdlib.Hashtbl.add(seen, id, what);
    },
  );
};

let all_laws = [
  "apart",
  "undo",
  "statics",
  "caret",
  "vertical",
  "reread",
  "ids",
  "raise",
];

/* The first law that a session breaks, how, and after how many steps. */
let first_broken =
    (~laws, (program, steps): (int, list(step)))
    : option((string, string, int)) => {
  let on = law => List.mem(laws, law, ~equal=String.equal);
  let count = ref(0);
  Parser.segment_cache := None;
  let checked = f =>
    switch (f()) {
    | () => None
    | exception (Broken(law, how)) =>
      on(law) ? Some((law, how, count^)) : None
    | exception exn => Some(("raise", Exn.to_string(exn), count^))
    };
  let s = start(program);
  let check = (law, f) =>
    if (on(law)) {
      f(s.now);
    };
  /* the laws of the program alone, when it is another than before */
  let last = ref([]);
  let laws_now = () => {
    let now = pieces(segment(zipper(s.now)));
    if (!equal_pieces(now, last^)) {
      last := now;
      check("ids", law_ids);
      check("statics", law_statics);
      check("reread", law_reread);
    };
    check("caret", law_caret);
    check("vertical", law_vertical);
  };
  let rec go = steps =>
    switch (steps) {
    | [] => None
    | [step, ...rest] =>
      incr(count);
      let result =
        checked(() => {
          let before = zipper(s.now);
          run(s, step);
          check("apart", now => law_apart(step, before, zipper(now)));
          laws_now();
        });
      switch (result) {
      | Some(_) => result
      | None => go(rest)
      };
    };
  switch (checked(laws_now)) {
  | Some(_) as result => result
  | None => go(steps)
  };
};

/* GENERATORS */

let chars = [
  "x",
  "1",
  "2",
  "y",
  "+",
  "*",
  ",",
  "(",
  ")",
  "[",
  "]",
  " ",
  "\"",
  "=",
  "?",
  "|",
  "-",
  ">",
  ":",
  "#",
];
let texts = [
  "1 + 2",
  "(1, 2)",
  "x",
  "let y = 2 in y",
  "let y = ",
  "case x | 1 => 2 end",
  "(",
  "1\n+ 2",
  "[(a=1, b=2)]",
  "^^table([(a=x, b=2)])",
  "",
];
let arrows = ["ArrowLeft", "ArrowRight", "ArrowUp", "ArrowDown"];
let plain =
  arrows
  @ ["ArrowLeft", "ArrowRight", "Home", "End", "Backspace", "Backspace"]
  @ ["Backspace", "Delete", "Delete", "Enter", "Tab", "F12"];
let shifted = arrows @ ["Home", "End", "Tab", "Backspace"];
let controlled = [
  "ArrowLeft",
  "ArrowRight",
  "Backspace",
  "Delete",
  "Home",
  "End",
  "a",
  "d",
  "/",
  "]",
  "[",
];

let gen_step: QCheck.Gen.t(step) =
  QCheck.Gen.(
    oneof_weighted([
      (14, map(c => Key(c), oneof_list(chars))),
      (14, map(k => Key(k), oneof_list(plain))),
      (8, map(k => Shift(k), oneof_list(shifted))),
      (5, map(k => Ctrl(k), oneof_list(controlled))),
      (9, map3((n, r, c) => Click(n, r, c), 0 -- 7, 0 -- 1, 0 -- 8)),
      (4, map3((n, r, c) => Drag(n, r, c), 0 -- 7, 0 -- 1, 0 -- 8)),
      (3, map2((r, c) => Click_out(r, c), 0 -- 16, 0 -- 40)),
      (1, map2((r, c) => Drag_out(r, c), 0 -- 16, 0 -- 40)),
      (5, return(Undo)),
      (3, return(Redo)),
      (2, return(Copy)),
      (2, return(Cut)),
      (4, return(Paste)),
      (3, map(t => Paste_text(t), oneof_list(texts))),
      (2, return(Probe)),
      (1, return(Escape)),
      (2, map(n => Format(n), 0 -- 2)),
      (2, map(n => Project(n), 0 -- 2)),
    ])
  );

let show_session = ((program, steps)) =>
  fst(programs[program])
  ++ ": "
  ++ String.concat(~sep=", ", List.map(steps, ~f=show_step));

let arb_session: QCheck.arbitrary((int, list(step))) =
  QCheck.make(
    ~print=show_session,
    ~shrink=
      ((p, steps), yield) =>
        QCheck.Shrink.list(steps, steps => yield((p, steps))),
    QCheck.Gen.(
      pair(0 -- (Array.length(programs) - 1), list_size(1 -- 25, gen_step))
    ),
  );

/* HUNTING */

/* What tells one failure from another: the law, and how it is broken without
   the program's own text. */
let kind_of = (law, how) =>
  law
  ++ ": "
  ++ (
    switch (law) {
    | "raise" => String.prefix(how, 120)
    | "statics"
    | "apart"
    | "ids" => List.hd_exn(String.split(how, ~on=':'))
    | "reread"
    | "undo" => ""
    | _ => how
    }
  );

/* Fewer steps, as long as the failure is of the same kind. */
let smallest = (~laws, ~kind, (program, steps)) => {
  let fails = steps =>
    switch (first_broken(~laws, (program, steps))) {
    | Some((law, how, n)) when String.equal(kind_of(law, how), kind) =>
      Some(List.take(steps, n))
    | _ => None
    };
  let rec drop = (size, at, steps) =>
    if (at >= List.length(steps)) {
      size <= 1 ? steps : drop(size / 2, 0, steps);
    } else {
      let fewer = List.take(steps, at) @ List.drop(steps, at + size);
      switch (fails(fewer)) {
      | Some(steps) => drop(size, at, steps)
      | None => drop(size, at + size, steps)
      };
    };
  drop(max(1, List.length(steps) / 2), 0, steps);
};

let env = name => Stdlib.Sys.getenv_opt(name);

/* Alcotest keeps what a test prints, so the findings go to a file. */
let hunt = (count: int) => {
  let out =
    Stdlib.open_out(
      Option.value(env("SPLICE_OUT"), ~default="splice-hunt.txt"),
    );
  let say = fmt =>
    Printf.ksprintf(
      line => {
        Stdlib.output_string(out, line ++ "\n");
        Stdlib.flush(out);
      },
      fmt,
    );
  let laws =
    switch (env("SPLICE_LAWS")) {
    | Some(l) => String.split(l, ~on=',')
    | None => all_laws
    };
  let seed =
    Option.value_map(env("QCHECK_SEED"), ~default=42, ~f=int_of_string);
  let rand = Stdlib.Random.State.make([|seed|]);
  /* how often each kind was met, and the length of its smallest session */
  let found = Stdlib.Hashtbl.create(20);
  let steps_run = ref(0);
  for (i in 1 to count) {
    let (p, steps) =
      QCheck.Gen.generate1(~rand, QCheck.get_gen(arb_session));
    steps_run := steps_run^ + List.length(steps);
    let began = Stdlib.Sys.time();
    switch (first_broken(~laws, (p, steps))) {
    | None => ()
    | Some((law, how, n)) =>
      let kind = kind_of(law, how);
      let (times, best) =
        Option.value(
          Stdlib.Hashtbl.find_opt(found, kind),
          ~default=(0, Int.max_value),
        );
      /* shrinking a few of each kind is enough */
      let best =
        if (times >= 3) {
          best;
        } else {
          let steps = smallest(~laws, ~kind, (p, List.take(steps, n)));
          let size = List.length(steps);
          if (size < best) {
            let how =
              switch (first_broken(~laws, (p, steps))) {
              | Some((_, how, _)) => how
              | None => "?"
              };
            say(
              "FOUND [%s] %s\n      %s",
              law,
              String.tr(how, ~target='\n', ~replacement='/'),
              show_session((p, steps)),
            );
          };
          min(size, best);
        };
      Stdlib.Hashtbl.replace(found, kind, (times + 1, best));
    };
    let took = Stdlib.Sys.time() -. began;
    if (Float.(took > 10.)) {
      say("SLOW %.0f s: %s", took, show_session((p, steps)));
    };
    if (i mod 50 == 0) {
      say("... %d sessions, %.0f s", i, Stdlib.Sys.time());
    };
  };
  say("DONE seed %d: %d sessions, %d steps", seed, count, steps_run^);
  Stdlib.Hashtbl.iter(
    (kind, (times, _)) => say("KIND %5d x %s", times, kind),
    found,
  );
  Stdlib.close_out(out);
};

/* One session, given as text: what the program is after each step (the caret
   as `¦`, a splice as ⟨⟩), and which laws it breaks there. */
let rec shown = (seg: Segment.t): Segment.t =>
  List.concat_map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Splice(s) =>
      let mark = m => Piece.mk_tile((Form.Tok(m), Sort.Any), []);
      [mark("⟨"), ...shown(s.content)] @ [mark("⟩")];
    | Tile(t) => [
        Piece.Tile({
          ...t,
          children: List.map(t.children, ~f=shown),
        }),
      ]
    | Projector(p) => [
        Projector({
          ...p,
          syntax: shown(p.syntax),
        }),
      ]
    | Grout(_)
    | Secondary(_) => [p]
    }
  );
let show_state = (s: session): string => {
  let z = zipper(s.now);
  let caret =
    switch (Printer.of_zipper(~holes="¿", ~caret="¦", z)) {
    | str => str
    | exception _ => "(no caret in the text without projectors)"
    };
  let last_lines = str => {
    let lines = String.split_lines(str);
    String.concat(
      ~sep="/",
      List.drop(lines, max(0, List.length(lines) - 4)),
    );
  };
  "        "
  ++ last_lines(MarkerParse.seg_to_text(shown(segment(z))))
  ++ "\n        "
  ++ last_lines(caret)
  ++ "    "
  ++ place(z)
  ++ (
    Selection.is_empty(z.selection)
      ? "" : ", selected " ++ Printer.of_segment(z.selection.content)
  );
};
let replay = (text: string) => {
  let out =
    Stdlib.open_out(
      Option.value(env("SPLICE_OUT"), ~default="splice-hunt.txt"),
    );
  let say = line => {
    Stdlib.output_string(out, line ++ "\n");
    Stdlib.flush(out);
  };
  let sessions =
    Sexplib.Sexp.of_string(text)
    |> list_of_sexp(pair_of_sexp(int_of_sexp, list_of_sexp(step_of_sexp)));
  List.iter(
    sessions,
    ~f=((program, steps)) => {
      say("SESSION " ++ show_session((program, steps)));
      Parser.segment_cache := None;
      let s = start(program);
      say(show_state(s));
      let broken_now = (before, step) =>
        List.iter(
          [
            ("apart", () => law_apart(step, before, zipper(s.now))),
            ("ids", () => law_ids(s.now)),
            ("statics", () => law_statics(s.now)),
            ("caret", () => law_caret(s.now)),
            ("vertical", () => law_vertical(s.now)),
            ("reread", () => law_reread(s.now)),
          ],
          ~f=((law, f)) =>
          switch (f()) {
          | () => ()
          | exception (Broken(_, how)) =>
            say("     !! " ++ law ++ ": " ++ how)
          | exception exn =>
            say("     !! " ++ law ++ ": " ++ Exn.to_string(exn))
          }
        );
      let rec go = steps =>
        switch (steps) {
        | [] => ()
        | [step, ...rest] =>
          let before = zipper(s.now);
          say("   -> " ++ show_step(step));
          switch (run(s, step)) {
          | () =>
            say(show_state(s));
            broken_now(before, step);
            go(rest);
          | exception (Broken(law, how)) =>
            say("     !! " ++ law ++ ": " ++ how)
          | exception exn =>
            say(
              "     !! raise: "
              ++ Exn.to_string(exn)
              ++ "\n"
              ++ Stdlib.Printexc.get_backtrace(),
            )
          };
        };
      go(steps);
    },
  );
  Stdlib.close_out(out);
};

/* EACH FAULT FOUND, AS A SESSION */

/* The last lines of the program after the steps, splices between ⟨ and ⟩,
   if expected; every law is checked after every step. */
let session_case = (name, program, steps, expected: option(string)) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let program =
        fst(
          Option.value_exn(
            Array.findi(programs, ~f=(_, (n, _)) =>
              String.equal(n, program)
            ),
          ),
        );
      switch (first_broken(~laws=all_laws, (program, steps))) {
      | Some((law, how, n)) =>
        Alcotest.failf("law %s after step %d: %s", law, n, how)
      | None => ()
      };
      switch (expected) {
      | None => ()
      | Some(expected) =>
        let s = start(program);
        List.iter(steps, ~f=run(s));
        let lines =
          String.split_lines(
            MarkerParse.seg_to_text(shown(segment(zipper(s.now)))),
          );
        Alcotest.(check(string))(
          "the last lines",
          expected,
          List.drop(
            lines,
            List.length(lines) - List.length(String.split_lines(expected)),
          )
          |> String.concat(~sep="\n"),
        );
      };
    },
  );

let faults = [
  Alcotest.test_case(
    "the inner cell belongs to both tables until its projector is removed",
    `Quick,
    () => {
      let s = start(2); /* table in a table */
      let tables = () => projectors(segment(zipper(s.now)));
      let (outer, inner) =
        switch (tables()) {
        | [outer, inner] => (outer.id, inner.id)
        | _ => Alcotest.fail("expected two nested tables")
        };
      run(s, Click(1, 0, 0));
      let inside = id => Zipper.inside_projector(id, zipper(s.now));
      Alcotest.(check(bool))("outer", true, inside(outer));
      Alcotest.(check(bool))("inner", true, inside(inner));
      run(s, Project(2));
      Alcotest.(check(bool))(
        "only the outer table remains",
        true,
        List.equal(
          Id.equal,
          [outer],
          List.map(tables(), ~f=(p: Base.projector) => p.id),
        ),
      );
    },
  ),
  Alcotest.test_case(
    "a rewrite can keep just the inner cell of a nested table",
    `Quick,
    () => {
      let original_syntax = segment(zipper(start(2).now));
      /* The first splice holds a table. The next is that table's x. */
      let cell = List.nth_exn(Segment.splices(original_syntax), 1);
      let exp: Exp.t =
        IdTagged.mk_internal(
          [cell.id],
          Splice(IdTagged.FreshGrammar.Exp.int(7)): Exp.term,
        );
      let printed = preserve_splices => {
        let result =
          ExpToSegment.any_to_projector_segment(
            ~settings=ExpToSegment.Settings.editable(~inline=true),
            ~original_syntax,
            ~preserve_splices,
            Exp(exp),
          );
        switch (Segment.splices(result)) {
        | [splice] => MarkerParse.seg_to_text(splice.content)
        | _ => Alcotest.fail("expected one splice")
        };
      };
      Alcotest.(check(string))("rebuilt", "7", printed(false));
      Alcotest.(check(string))("preserved", "x", printed(true));
    },
  ),
  session_case(
    "a letter in a livelit's splice puts no hole after its name",
    "livelit",
    [Click(0, 0, 1), Key("y")],
    Some("^^livelit(^two((lo=(⟨xy⟩), hi=(⟨2⟩)))) + x"),
  ),
  session_case(
    "Up with a selection leaves it in its cell",
    "table",
    [Click(1, 0, 0), Shift("ArrowRight"), Key("ArrowUp")],
    Some("^^table([(a=⟨x⟩, b=⟨2⟩), (a=⟨3⟩, b=⟨4⟩)])"),
  ),
  session_case(
    "Down with a selection leaves the cell without it",
    "table",
    [Click(0, 0, 0), Shift("ArrowRight"), Key("ArrowDown"), Key("7")],
    None,
  ),
  session_case(
    "Down leaves a cell from inside brackets",
    "table",
    [
      Click(0, 0, 0),
      Paste_text("(1, 2) + "),
      Key("ArrowLeft"),
      Key("ArrowLeft"),
      Key("ArrowLeft"),
      Key("ArrowLeft"),
      Key("ArrowDown"),
      Key("7"),
    ],
    None,
  ),
  session_case(
    "a tuple in a cell stays one cell in the text",
    "table",
    [Click(0, 0, 1), Key(","), Key(" "), Key("5")],
    Some("^^table([(a=⟨x, 5⟩, b=⟨2⟩), (a=⟨3⟩, b=⟨4⟩)])"),
  ),
  session_case(
    "Format keeps the caret in its cell",
    "table",
    [Click(0, 0, 1), Format(1), Key("7"), Format(2), Key("8")],
    Some("^^table([(a=⟨x78⟩, b=⟨2⟩), (a=⟨3⟩, b=⟨4⟩)])"),
  ),
  session_case(
    "Indenting acts on the cell's own line",
    "table",
    [Click(0, 0, 1), Ctrl("]"), Key("5"), Ctrl("["), Key("6")],
    Some("^^table([(a=⟨x56⟩, b=⟨2⟩), (a=⟨3⟩, b=⟨4⟩)])"),
  ),
  session_case(
    "Cut beside a table",
    "table in code",
    [
      Click_out(9, 9),
      Shift("ArrowLeft"),
      Shift("ArrowLeft"),
      Shift("ArrowLeft"),
      Shift("ArrowLeft"),
      Shift("ArrowLeft"),
      Cut,
    ],
    None,
  ),
  session_case(
    "Escape after selecting part of a word",
    "plain",
    [
      Click_out(0, 4),
      Key("a"),
      Key("b"),
      Key("ArrowLeft"),
      Shift("ArrowRight"),
      Escape,
      Key("7"),
    ],
    Some("let ab7x = 1 in\n[(a=x, b=2), (a=3, b=4)]"),
  ),
  session_case(
    "a probe on part of a word",
    "plain",
    [
      Click_out(0, 4),
      Key("a"),
      Key("b"),
      Key("ArrowLeft"),
      Shift("ArrowRight"),
      Probe,
      Key("7"),
    ],
    Some("let ab7x = 1 in\n[(a=x, b=2), (a=3, b=4)]"),
  ),
  session_case(
    "removing a table from its cell leaves the cell's code",
    "table",
    [Click(1, 0, 1), Key("2"), Project(2)],
    Some("[(a=x, b=22), (a=3, b=4)]"),
  ),
  Alcotest.test_case(
    "Go to definition finds what is bound outside the cell",
    `Quick,
    () => {
      let s = start(0);
      List.iter(~f=run(s), [Click(0, 0, 0), Key("F12")]);
      Alcotest.(check(bool))(
        "out of the cell",
        true,
        Option.is_none(Zipper.splice_context(zipper(s.now))),
      );
      run(s, Key("q"));
      Alcotest.(check(string))(
        "the binding is renamed",
        "let qx = 1 in",
        List.hd_exn(String.split_lines(text(zipper(s.now)))),
      );
    },
  ),
];

/* THE LAWS ON RANDOM SESSIONS */

/* Broken still: deleting the closers of two forms one of which has lost its
   opener, on any program (not so on dev after the branch point). */
let known = (law, how) =>
  String.equal(law, "raise")
  && String.is_substring(how, ~substring="Tile.re");

let random_sessions =
  QCheck_alcotest.to_alcotest(
    QCheck.Test.make(
      ~name="random sessions keep the laws", ~count=12, arb_session, session =>
      switch (first_broken(~laws=all_laws, session)) {
      | Some((law, how, n)) when !known(law, how) =>
        QCheck.Test.fail_reportf("law %s after step %d: %s", law, n, how)
      | _ => true
      }
    ),
  );

let tests = [("SpliceSessions", faults @ [random_sessions])];

let hunt_tests = (
  "SpliceHunt",
  [
    Alcotest.test_case("hunt", `Quick, () =>
      Option.iter(env("SPLICE_HUNT"), ~f=n => hunt(int_of_string(n)))
    ),
    Alcotest.test_case("replay", `Quick, () =>
      Option.iter(env("SPLICE_SESSION"), ~f=replay)
    ),
  ],
);
