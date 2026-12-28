open Haz3lcore;
module F = Test_RoundtripFuzz;
module Broken = Test_CompletionLaw.Broken;

let check = (z, program) => {
  let source = Zipper.zip(z);
  let copies =
    List.concat(
      List.mapi(
        Program.cells(program),
        ~f=(i, c) => {
          let first = i == 0;
          let local = Program.for_editor(~first, c);
          if (!Poly.equal(local.refractors, z.refractors)) {
            QCheck.Test.fail_report("probes differ in a copy");
          };
          Zipper.zip(Program.from_editor(~first, c, local).zipper);
        },
      ),
    );
  if (!Segment.same_pieces(source, copies)) {
    QCheck.Test.fail_report(
      "lost or repeated pieces in " ++ Printer.of_segment(source),
    );
  };
  /* Rejoining alone can hide a caret left outside its cell. */
  switch (z.caret, Program.active(program)) {
  | (Inner(_), Some(cell))
      when
        !
          Option.equal(
            String.equal,
            Zipper.caret_token(z),
            Zipper.caret_token(cell.zipper),
          ) =>
    QCheck.Test.fail_report(
      "caret token outside the active cell in " ++ Printer.of_segment(source),
    )
  | _ => ()
  };
  if (!Poly.equal(z, Program.join(program))) {
    QCheck.Test.fail_report(
      "changed caret or pieces in " ++ Printer.of_segment(source),
    );
  };
};

let partition =
  Test_CompletionLaw.holds(
    ~quick=1,
    ~count=120,
    ~differs=
      (~root, seed) => {
        let (tokens, gone) = Broken.source(~root, seed);
        List.iter(
          [
            Test_CompletionLaw.typed(
              ~root,
              Broken.text(~without=gone, tokens),
            ),
            Broken.deleted(~root, tokens, gone),
          ],
          ~f=seg => {
            let z = F.position(Zipper.unzip(seg), seed mod 18);
            check(z, Program.divide(~root, Program.whole(z)));
          },
        );
        None;
      },
    "a cut owns each piece once, even with missing delimiters",
  );

/* The outside text is fixed before applying the key. Recutting afterwards
   can give the edited definition a different set of neighbours. A deletion
   past the edge and edits of an indicated term (projection, completion)
   can intentionally reach outside this selection. */
let outside = (protected, p, cell: Program.cell, a: Action.t, result) => {
  let can_delete = d =>
    !Selection.is_empty(cell.zipper.selection)
    || Option.is_some(Move.by_char(d, cell.zipper));
  let local =
    switch (a) {
    | Insert(_)
    | Paste(_) => true
    /* Perform treats Cut without a selection as Backspace. */
    | Cut => can_delete(Left)
    | Destruct(Local(d, ByChar)) => can_delete(d)
    /* Only direct text edits with a local range have this property. */
    | _ => false
    };
  if (local) {
    QuickAndSlow.reach(protected);
    let (before, rest) =
      List.split_while(Program.cells(p), ~f=c => !Id.equal(c.id, cell.id));
    let text = Printer.of_segment(~holes="", ~concave_holes="");
    let print = cs =>
      text(
        List.concat_map(cs, ~f=(c: Program.cell) => Zipper.zip(c.zipper)),
      );
    let prefix = print(before);
    let suffix = print(List.tl_exn(rest));
    let edited = text(Zipper.zip(Program.join(result)));
    if (String.length(edited) < String.length(prefix)
        + String.length(suffix)
        || !String.is_prefix(edited, ~prefix)
        || !String.is_suffix(edited, ~suffix)) {
      QCheck.Test.fail_reportf(
        "%s changed outside [%s] [%s] [%s] to [%s]",
        Action.show(a),
        prefix,
        text(Zipper.zip(cell.zipper)),
        suffix,
        edited,
      );
    };
  };
};

/* The whole edit must be called exactly once at the original zipper.
   An inapplicable action still has to rejoin to the same state. */
let editing = {
  let changed = QuickAndSlow.aim(~minimum=1, "different states");
  let refused = QuickAndSlow.aim("inapplicable actions");
  let calls = QuickAndSlow.aim("whole edit calls");
  let protected = QuickAndSlow.aim(~minimum=1, "local ranges checked");
  let apply = (~root, z, a) =>
    switch (Test_Editing.perform_one(~root, ~settings=F.settings, a, z)) {
    | Ok(after) =>
      if (!Poly.equal(z, after)) {
        QuickAndSlow.reach(changed);
      };
      after;
    | Error(e) =>
      /* Projecting without a target, moving past an edge, etc. are
         possible in these histories. Only the key's own refusal fits. */
      switch (a, e) {
      | (Paste(text), CantPaste)
      | (Insert(text), Cant_insert)
          when
            String.contains(text, '\n')
            && Zipper.within_string_or_label(z)
            && !ProjectorPerform.can_newline_in_string(z) =>
        /* A multiline insertion needs a text projector. A label or a
           non-expression literal cannot take one. */
        QuickAndSlow.reach(refused);
        z;
      | (Project(_), Cant_project)
      | (Select(_), Cant_select)
      | (Move(_), Cant_move)
      | (Destruct(_) | Cut | ToggleLineComment, Cant_destruct)
      | (Put_down | ApplyCompletion(_), Cant_put_down)
      | (Format(Pretty), CantFormat)
      | (Reparse, CantReparse)
      | (Buffer(Accept), CantAccept) =>
        QuickAndSlow.reach(refused);
        z;
      | _ =>
        QCheck.Test.fail_reportf(
          "%s: %s in %s",
          Action.show(a),
          Action.Failure.show(e),
          Test_Editing.printer(z),
        )
      }
    };
  QuickAndSlow.law(
    ~aims=[calls, changed, refused, protected],
    ~quick=1,
    ~count=300,
    "cell edits commute with join",
    QCheck.(pair(bool, F.edits_of(F.item_programs(~root=Exp)))),
    ((mod_root, (start, left, ns))) => {
      let root = mod_root ? Sort.Mod : Exp;
      let programs = F.item_programs(~root);
      let src = programs[start mod Array.length(programs)];
      let z = F.position(F.load(~root, src), left);
      let rec steps = (z, p, actions) => {
        check(z, p);
        switch (actions, Program.active(p)) {
        | ([], _) => ()
        | ([_, ..._], None) => QCheck.Test.fail_report("no active cell")
        | ([a, ...rest], Some(cell)) =>
          if (!Sort.equal(cell.root, root)) {
            QCheck.Test.fail_report("wrong cell root");
          };
          /* Compare the input to the whole edit exactly, then run it once:
             two executions would give the inserted pieces unrelated ids. */
          let expected = ref(None);
          let next =
            Program.edit(
              cell,
              joined => {
                if (!Poly.equal(z, joined)) {
                  QCheck.Test.fail_report("different edit site");
                };
                if (Option.is_some(expected^)) {
                  QCheck.Test.fail_report("applied key twice");
                };
                QuickAndSlow.reach(calls);
                let result = apply(~root, joined, a);
                expected := Some(result);
                result;
              },
              p,
            );
          outside(protected, p, cell, a, next);
          switch (expected^) {
          | Some(z) => steps(z, next, rest)
          | None => QCheck.Test.fail_report("did not apply key")
          };
        };
      };
      steps(
        z,
        Program.divide(~root, Program.whole(z)),
        List.concat_map(ns, ~f=F.wide_edit),
      );
      true;
    },
  );
};

/* The site includes both ends of the selection. New pieces get fresh
   ids in each run, so compare just the ids present before the edit. */
let observation = (root, original, z) => {
  let syntax = CachedSyntax.init(~root, z);
  (
    Test_Editing.printer(z),
    Zipper.Caret.point(syntax.measured, z),
    Zipper.selection_anchor_point(syntax.measured, z),
    List.filter(Segment.ids(Zipper.zip(z)), ~f=Id.Set.mem(original)),
    z.refractors,
  );
};

let perform = (~root, z, a) =>
  switch (Test_Editing.perform_one(~root, ~settings=F.settings, a, z)) {
  | Ok(out) => out
  | Error(e) =>
    QCheck.Test.fail_reportf(
      "%s: %s",
      Action.show(a),
      Action.Failure.show(e),
    )
  };

/* Anchor and focus are offsets in the four digits of the value. */
let at_value = (anchor, focus, z) => {
  let dir = anchor < focus ? Util.Direction.Right : Left;
  let rec grow = (n, z) =>
    n == 0
      ? z : grow(n - 1, Option.value_exn(Select.local_by_char(dir, z)));
  grow(abs(focus - anchor), z);
};

/* Locate the same range from the start of the cell and of the slide. */
let value_sites = (c: Program.cell, initial, index, anchor, focus) => {
  let at = at_value(anchor, focus);
  let point = row => Util.Point.mk(~row, ~col=9 + anchor);
  let local = Zipper.caret_to_start(Program.for_editor(~first=false, c));
  let measured = CachedSyntax.init(~root=c.root, local).measured;
  let local =
    at(Option.value_exn(Move.to_point(~measured, ~goal=point(0), local)));
  let whole =
    at(perform(~root=c.root, initial, Move(Point(point(index), None))));
  (Program.from_editor(~first=false, c, local), whole);
};

/* Edit an inactive copy. The independent whole edit starts on the
   same line and column, with the same directed selection. */
let elsewhere = {
  let selected = QuickAndSlow.aim(~minimum=1, "selected ranges");
  let offered = QuickAndSlow.aim(~minimum=1, "pending suggestions");
  QuickAndSlow.law(
    ~quick=1,
    ~count=100,
    ~aims=[selected, offered],
    "an edit in another cell has the whole editor's site and surviving ids",
    QCheck.(
      pair(
        triple(bool, int_bound(8), int_bound(8)),
        triple(int_bound(4), int_bound(4), int_bound(3)),
      )
    ),
    (((mod_root, above, below), (anchor, focus, op))) => {
      let root = mod_root ? Sort.Mod : Exp;
      let sep = mod_root ? ";\n" : " in\n";
      let line = i => "let x" ++ Int.to_string(i) ++ " = 1234" ++ sep;
      let index = above + 1;
      let source =
        String.concat(List.init(index + below + 1, ~f=line)) ++ "0";
      let seg = CorpusUtil.seg_of(~root, source);
      let initial = Zipper.unzip(seg);
      let observe = observation(root, Id.Set.of_list(Segment.ids(seg)));
      /* A suggestion left in the old pane is not written text.
         The whole control starts with just the original source. */
      let shown =
        if (below mod 2 == 0) {
          let z = perform(~root, initial, Buffer(Set(LLM("7"))));
          if (!Selection.non_empty_parsed_buffer(z.selection)) {
            QCheck.Test.fail_report("no pending suggestion");
          };
          QuickAndSlow.reach(offered);
          z;
        } else {
          initial;
        };
      let p = Program.divide(~root, Program.whole(shown));
      check(shown, p);
      let c = List.nth_exn(Program.cells(p), index);
      if (Id.equal(c.id, Option.value_exn(Program.active(p)).id)) {
        QCheck.Test.fail_report("trial starts in active cell");
      };
      let (here, whole) = value_sites(c, initial, index, anchor, focus);
      if (anchor != focus) {
        QuickAndSlow.reach(selected);
        if (Selection.is_empty(whole.selection)) {
          QCheck.Test.fail_report("no selection in value");
        };
      };
      let action: Action.t =
        switch (op) {
        | 0 => Insert("8")
        | 1 => Paste("56")
        | 2 => Destruct(Local(focus == 0 ? Right : Left, ByChar))
        | _ => Destruct(Local(focus == 4 ? Left : Right, ByChar))
        };
      let next =
        Program.edit(
          here,
          joined => {
            if (!Poly.equal(observe(joined), observe(whole))) {
              QCheck.Test.fail_reportf(
                "cell at %s, whole at %s",
                Test_Editing.printer(joined),
                Test_Editing.printer(whole),
              );
            };
            perform(~root, joined, action);
          },
          p,
        );
      let expected = perform(~root, whole, action);
      let actual = Program.join(next);
      check(actual, next);
      Poly.equal(observe(actual), observe(expected))
      && !
           String.equal(
             Printer.of_segment(Zipper.zip(expected)),
             Printer.of_segment(seg),
           );
    },
  );
};

/* The selection must join exactly the cells containing selected
   pieces. Read their ids before selecting, including nested pieces. */
let selected_cells = (~root, before, z: Zipper.t) => {
  let cut = Program.divide(~root, Program.whole(z));
  check(z, cut);
  let selected = Id.Set.of_list(Segment.ids(z.selection.content));
  let reached =
    List.filter(before, ~f=(c: Program.cell) =>
      List.exists(
        Segment.ids(Zipper.zip(c.zipper)),
        ~f=Id.Set.mem(selected),
      )
    );
  let pieces = cs =>
    List.concat_map(cs, ~f=(c: Program.cell) =>
      Zipper.unselect_and_zip(c.zipper)
    );
  let same =
    !List.is_empty(reached)
    && Segment.same_pieces(
         pieces(reached),
         pieces(Option.to_list(Program.active(cut))),
       );
  if (!same) {
    QCheck.Test.fail_reportf(
      "selection %s reached %d cells: expected [%s], got [%s]",
      Test_Editing.printer(z),
      List.length(reached),
      Printer.of_segment(pieces(reached)),
      Printer.of_segment(pieces(Option.to_list(Program.active(cut)))),
    );
  };
  List.length(reached);
};

/* Growing in either direction, by piece or by character, reaches
   the same original cells as the written selection. */
let selecting = {
  let joined = QuickAndSlow.aim(~minimum=1, "multi-cell selections");
  let nonempty = QuickAndSlow.aim(~minimum=1, "nonempty selections");
  QuickAndSlow.law(
    ~aims=[joined, nonempty],
    /* Four selections per starting position, twenty in quick. */
    ~quick=5,
    ~count=300,
    "a selection joins exactly the definitions it reaches",
    QCheck.(quad(bool, int_bound(100), int_bound(24), int_range(1, 24))),
    ((mod_root, start, left, n)) => {
      let root = mod_root ? Sort.Mod : Exp;
      let programs = F.item_programs(~root);
      let src = programs[start mod Array.length(programs)];
      let seg = CorpusUtil.seg_of(~root, src);
      let initial = F.position(Zipper.unzip(seg), left);
      let before =
        Program.cells(Program.divide(~root, Program.whole(initial)));
      let rec grow = (select, z, n) =>
        switch (n == 0 ? None : select(z)) {
        | None => z
        | Some(z) => grow(select, z, n - 1)
        };
      List.iter([Util.Direction.Left, Right], ~f=d =>
        List.iter(
          [Zipper.select(d), Select.local_by_char(d)],
          ~f=select => {
            let z = grow(select, initial, n);
            if (Selection.is_empty(z.selection)) {
              check(z, Program.divide(~root, Program.whole(z)));
            } else {
              QuickAndSlow.reach(nonempty);
              if (selected_cells(~root, before, z) > 1) {
                QuickAndSlow.reach(joined);
              };
            };
          },
        )
      );
      true;
    },
  );
};

/* [join] gives the same program whichever cell has the caret, so the laws
   above say nothing about which one it is. */
let at_boundary = () => {
  let seg = CorpusUtil.seg_of("let a = 1 in\nlet b = 2 in\na + b");
  let ids = z =>
    List.map(
      Program.cells(Program.divide(~root=Exp, Program.whole(z))), ~f=c =>
      c.id
    );
  let (first, second) =
    switch (ids(Zipper.unzip(seg))) {
    | [first, second, _] => (first, second)
    | cells =>
      Alcotest.failf("expected three cells, got %d", List.length(cells))
    };
  /* after the first definition's "in" */
  let z = Zipper.add_manual(first, Probe, Zipper.unzip(seg));
  let z =
    switch (Move.jump_to_side_of_id(Right, z, first)) {
    | Some(z) => z
    | None => Alcotest.fail("no such definition")
    };
  let active = (~prefer=?, ()) =>
    Option.map(
      Program.active(Program.divide(~root=Exp, ~prefer?, Program.whole(z))),
      ~f=c =>
      Id.to_string(c.id)
    );
  let owner = Alcotest.(check(option(string)));
  owner("the cell before", Some(Id.to_string(first)), active());
  owner(
    "the cell asked for",
    Some(Id.to_string(second)),
    active(~prefer=second, ()),
  );
  let p = Program.divide(~root=Exp, Program.whole(z));
  List.iter(Program.cells(p), ~f=c =>
    Alcotest.(check(bool))(
      "an edit in any cell keeps the probes",
      true,
      Poly.equal(
        Option.map(Program.place(c, p), ~f=z => z.refractors),
        Some(z.refractors),
      ),
    )
  );
};
let boundary = [
  Alcotest.test_case("two member cells across a missing separator", `Quick, () =>
    Array.iter(
      F.member_boundaries,
      ~f=gap => {
        let src = "let x = 1" ++ gap ++ "let y = x";
        let z = Zipper.unzip(Test_CompletionLaw.typed(~root=Mod, src));
        let p = Program.divide(~root=Mod, Program.whole(z));
        check(z, p);
        Alcotest.(check(int))(src, 2, List.length(Program.cells(p)));
      },
    )
  ),
  Alcotest.test_case(
    "the caret between two cells, and probes in every cell",
    `Quick,
    at_boundary,
  ),
];

/* A comment at a cut accepts the next letter in its own cell. */
let comment_at_cut = () => {
  let z = Test_Editing.parse_with_caret("a + b¦");
  let p = Program.divide(~root=Exp, Program.whole(z));
  let typed =
    List.fold(
      [";", "#", "l"],
      ~init=p,
      ~f=(p, key) => {
        let c = Option.value_exn(Program.active(p));
        let p = Program.edit(c, z => perform(~root=Exp, z, Insert(key)), p);
        check(Program.join(p), p);
        p;
      },
    );
  Alcotest.(check(string))(
    "typed in the comment",
    "a + b;#l¦#?",
    Test_Editing.printer(Program.join(typed)),
  );
};

/* A line break in a string can open a text projector only when the
   literal is an expression. Check both sides of the refusal guard. */
let multiline = () => {
  let insert = (src, action) => {
    let z = Test_Editing.parse_with_caret(src);
    let p = Program.divide(~root=Exp, Program.whole(z));
    let c = Option.value_exn(Program.active(p));
    let run = Test_Editing.perform_one(~settings=F.settings, action, _);
    let result = ref(None);
    let edited =
      Program.edit(
        c,
        at => {
          let answer = run(at);
          result := Some(answer);
          Result.ok(answer) |> Option.value(~default=at);
        },
        p,
      );
    switch (action, run(z), result^) {
    | (_, Ok(w), Some(Ok(actual))) =>
      check(actual, edited);
      Alcotest.(check(string))(
        "the new literal",
        Test_Editing.printer(w),
        Test_Editing.printer(actual),
      );
      !String.equal(Test_Editing.printer(z), Test_Editing.printer(w));
    | (Paste(_), Error(CantPaste), Some(Error(CantPaste)))
    | (Insert(_), Error(Cant_insert), Some(Error(Cant_insert))) =>
      check(z, edited);
      false;
    | _ => Alcotest.fail(src)
    };
  };
  List.iter(
    [Action.Paste("#note#\n\n"), Insert("\n")],
    ~f=a => {
      Alcotest.(check(bool))(
        "pattern",
        false,
        insert("let \"¦\" = 1 in 0", a),
      );
      Alcotest.(check(bool))(
        "expression",
        true,
        insert("let x = \"¦\" in x", a),
      );
    },
  );
};

/* Clicking the first cell never accepts an assistant suggestion
   at the end of the result. */
let leave_offer = () => {
  let src = "let x = 1 in 0";
  let initial = CorpusUtil.seg_of(~root=Exp, src) |> Zipper.unzip;
  let shown = perform(~root=Exp, initial, Buffer(Set(LLM("7"))));
  let p = Program.divide(~root=Exp, Program.whole(shown));
  let other = List.hd_exn(Program.cells(p));
  let at = Option.value_exn(Program.place(other, p));
  Alcotest.(check(string))(
    "shown",
    src ++ "7",
    Printer.of_segment(Zipper.zip(shown)),
  );
  Alcotest.(check(string))(
    "written",
    src,
    Printer.of_segment(Zipper.zip(at)),
  );
};

/* A proposed binding at a cell cut changes no cell id. Joining keeps
   the offer selected and leaving the active cell dismisses it. */
let offer_no_split = () => {
  let src = "let x = 1 in 0";
  let divide = z => Program.divide(~root=Exp, Program.whole(z));
  let initial = Zipper.unzip(CorpusUtil.seg_of(src));
  let first = List.hd_exn(Program.cells(divide(initial)));
  let at =
    Option.value_exn(Move.jump_to_side_of_id(Right, initial, first.id));
  let ids = p => List.map(Program.cells(p), ~f=c => Id.to_string(c.id));
  let shown = perform(~root=Exp, at, Buffer(Set(LLM("let y = 2 in "))));
  let p = divide(shown);
  Alcotest.(check(bool))(
    "parsed offer",
    true,
    Selection.non_empty_parsed_buffer(shown.selection),
  );
  Alcotest.(check(list(string)))("same ids", ids(divide(at)), ids(p));
  Alcotest.(check(bool))(
    "same offer after joining",
    true,
    Poly.equal(shown, Program.join(p)),
  );
  let other = List.last_exn(Program.cells(p));
  let away = Option.value_exn(Program.place(other, p));
  Alcotest.(check(string))(
    "no acceptance on leaving",
    src,
    Printer.of_segment(Zipper.zip(away)),
  );
};

/* The cell and the outline must agree on which row edits a whole item. */
let test_as_operand = () =>
  List.iter([Sort.Exp, Mod], ~f=root =>
    List.iter(
      [
        "test true end + 1; 2",
        "hint \"a\" test true end + 1; 2",
        "1 + test true end; 2",
        "test true end; 2",
      ],
      ~f=src => {
        let seg = CorpusUtil.seg_of(~root, src);
        let rows = Outline.build(~root, Outline.create(), seg);
        let p = Program.divide(~root, Program.whole(Zipper.unzip(seg)));
        Alcotest.(check(list(string)))(
          "cell ids match outline entries in " ++ src,
          List.map(rows, ~f=r => Id.to_string(r.id)),
          List.map(Program.cells(p), ~f=c => Id.to_string(c.id)),
        );
      },
    )
  );

let tests = (
  "Program cells",
  partition
  @ selecting
  @ boundary
  @ editing
  @ elsewhere
  @ [
    Alcotest.test_case(
      "a suggestion stays out of the other cell",
      `Quick,
      leave_offer,
    ),
    Alcotest.test_case(
      "a suggested binding leaves the cell ids alone",
      `Quick,
      offer_no_split,
    ),
    Alcotest.test_case(
      "statement starting with a test shares its outline id",
      `Quick,
      test_as_operand,
    ),
    Alcotest.test_case("newline in a literal", `Quick, multiline),
    Alcotest.test_case("type in a comment at a cut", `Quick, comment_at_cut),
  ],
);
