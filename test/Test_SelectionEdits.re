open Haz3lcore;

/* Each syntax projector kind carries an operand it must accept. Driven from
   ProjectorKind.all so new syntax projector kinds cannot be skipped. The same
   operands are used for random neighboring edits and for projection followed
   by removal. */
let projector_input =
    (n: int, kind: Language.ProjectorKind.t): option(string) => {
  let number = Int.to_string(n);
  let deck = List.concat(CardView.Chooser.grid(Exp));
  let (suit, rank) = List.nth_exn(deck, n mod List.length(deck));
  let card =
    "("
    ++ CardTypes.show_suit(suit)
    ++ ", "
    ++ CardTypes.show_rank(rank)
    ++ ")";
  switch (kind) {
  | Probe
  | Statics => None
  | Fold => Some(number ++ " + ?")
  | Slider => Some(number)
  | SliderF => Some(number ++ ".5")
  | Checkbox => Some(Bool.to_string(n mod 2 == 0))
  | TextArea => Some("\"中\\n" ++ number ++ "\"")
  | Table => Some("[(a=" ++ number ++ ", b=?), (a=101, b=2)]")
  | Card => Some("[" ++ card ++ ", (Clubs, Ace)]")
  | Livelit => Some("^slider(" ++ number ++ ")")
  | Csv => Some("[]")
  | Keybinding => Some(n mod 2 == 0 ? "Unbound" : "Bound([Meta], \"z\")")
  | Color =>
    Some(
      n mod 2 == 0
        ? "Rgb(" ++ number ++ ", 64, 32)"
        : "Oklch(0.5, 0.1, " ++ number ++ ".0)",
    )
  };
};

let projector_inputs = (n: int): list((Language.ProjectorKind.t, string)) =>
  List.filter_map(Language.ProjectorKind.all, ~f=kind =>
    Option.map(projector_input(n, kind), ~f=source => (kind, source))
  );

let programs =
  Array.append(
    [|
      "case x | 1 => 1 end",
      "if x then 1 else 2",
      "let abx = 1 in 22 + abx",
      "1 + 23 + 4",
      "let b = \"red\nblue\" in b",
      "^^fold(tu) + 25",
      "^^fold(t)&&uv",
      "f(abc, \"st\")",
      "let a =",
      "f(α, #( β )# é)",
      "x #abc# + #a #3#b\ny",
      "^^fold(t)",
      "let y = ^^fold(ab) in\n(y, 12)",
      "fun xy -> [xy, 10]",
      "module M = {let x = 1; let y = 2} in M.y",
    |],
    projector_inputs(3)
    |> List.map(~f=((kind, source)) =>
         "^^"
         ++ Language.ProjectorKind.name(kind)
         ++ "("
         ++ source
         ++ ") + 25"
       )
    |> Array.of_list,
  );

let inner_caret = (z: Zipper.t): option(int) =>
  switch (z.caret) {
  | Outer => None
  | Inner(n) => Some(n)
  };

/* An inner caret must have a character on either side in its token. */
let caret_is_in_a_token = z =>
  switch (inner_caret(z), Zipper.caret_token(z)) {
  | (None, _) => true
  | (Some(n), Some(token)) => n >= 0 && n + 1 < Token.length(token)
  | (Some(_), None) => false
  };

let print = (~refractors=[], seg) =>
  Printer.of_segment(~holes="", ~concave_holes="", ~refractors, seg);
let text = z => print(Zipper.zip(z));

/* Splice the unselected characters into the original text. A partially
   selected string or quoted label keeps its enclosing delimiters. */
let without_selection = (z: Zipper.t) => {
  let (left, right) = Zipper.char_selection_offsets(z);
  let content = z.selection.content;
  let outside = (edge, shard, offset, keep, close) => {
    let token =
      Option.bind(edge(content), ~f=p => Piece.token_of(shard(p)));
    switch (token, offset) {
    | (Some(tok), Some(i)) =>
      let chars = keep(Token.split_nth(tok, i + 1));
      Token.is_quoted(tok) ? close(chars, Token.delims(tok)) : chars;
    | _ => ""
    };
  };
  let shared = List.length(content) == 1;
  let head =
    outside(List.hd, Piece.l_shard_of, left, fst, (s, (_, end_)) =>
      shared && Option.is_some(right) ? s : s ++ end_
    );
  let tail =
    outside(List.last, Piece.r_shard_of, right, snd, (s, (start, _)) =>
      shared && Option.is_some(left) ? s : start ++ s
    );
  /* The remaining characters are text. A dummy operand here would
     change the term that the neighbouring probe belongs to. */
  let sel = [Piece.secondary(Secondary.mk(Id.mk(), head ++ tail))];
  Relatives.zip(~sel, z.relatives);
};

let deletions = [
  Action.Cut,
  ...EditorKeys.(local_deletes(Left) @ local_deletes(Right)),
];
/* With something selected, Cut and every deletion delete just that. */
let selection_deletions = [Action.Destruct(Line(Left)), ...deletions];
let unselecting: list(Action.t) = [
  Unselect,
  Project(SetIndicated(Specific(Fold))),
  Probe(ToggleManual),
];

/* A comment can cover a live probe or release a written one. Write
   those invocations on both sides. A probe that stays live on the
   same operator can have a new extent when an operand changes. */
let deletion_texts = (before: Zipper.t, remaining) => {
  let comment =
    Option.exists(List.hd(before.selection.content), ~f=Piece.is_linebreak)
    && Option.exists(
         List.last(fst(before.relatives.siblings)),
         ~f=Piece.ends_line,
       )
    || Segment.exists_deep(
         before.selection.content,
         ~f=
           fun
           | Secondary(s) => Secondary.is_comment(s)
           | Tile(_)
           | Grout(_)
           | Projector(_) => false,
       );
  let changed = (z: Zipper.t, other) =>
    comment
      ? List.filter(z.refractors.manuals, ~f=((id, _)) =>
          !Zipper.has_manual(other, id)
        )
      : [];
  after => (
    print(~refractors=changed(before, after), remaining),
    print(~refractors=changed(after, before), Zipper.zip(after)),
  );
};

/* Each deletion must leave exactly the text outside the selected range. */
let deletes_the_selection = ((expected, actual)) =>
  String.equal(actual, expected);

let complete_cases = z =>
  EditingPrelude.find_tiles(
    t => Tile.is_case(t) && Tile.is_complete(t),
    Zipper.zip(z),
  )
  |> List.length;

/* In this corpus, removing a leading delimiter can restore
   the block indent. Compare just that row with Format and every other
   character with the splice, independently of the delimiter lookup. */
let restores_block_indent = (before, splice, after) => {
  let row = Zipper.Caret.point(CachedSyntax.init(after).measured, after).row;
  let lines = String.split(~on='\n');
  let at = s => List.nth(lines(s), row);
  let formatted = Perform.reindent_zipper(after);
  switch (at(text(before)), at(splice), at(text(formatted))) {
  | (Some(old), Some(raw), Some(goal)) =>
    let left = String.lstrip;
    let first = line => List.hd(Form.tokens_of_run(left(line)));
    let was = first(old);
    row > 0
    && !Option.equal(String.equal, was, first(raw))
    && Option.exists(was, ~f=token =>
         List.mem(
           [
             "|",
             "=>",
             ",",
             "in",
             "end",
             "then",
             "else",
             "=",
             "->",
             ")",
             "]",
             "}",
           ],
           token,
           ~equal=String.equal,
         )
       )
    && String.equal(left(raw), left(goal))
    && String.equal(
         List.mapi(lines(splice), ~f=(i, line) => i == row ? goal : line)
         |> String.concat(~sep="\n"),
         text(after),
       );
  | _ => false
  };
};

/* A deletion that completes a `case` (the last `d` of
   `endd`) indents the lines in it, as typing its `end` does. */
let indents_the_completed_case = (before, (expected, actual), after) => {
  let flush = EditingPrelude.unindent;
  complete_cases(after) > complete_cases(before)
  && String.equal(flush(actual), flush(expected));
};
let completed_case =
  QuickAndSlow.aim("deletions that completed and indented a case");

let neighbors = QuickAndSlow.aim("neighboring projectors checked");
let compared =
  QuickAndSlow.aim(~minimum=10, "histories checking a neighboring projector");

/* A deletion away from a projector keeps its identity, model and exact syntax. */
let projector_is_kept = (before: Base.projector, z) =>
  Id.Map.find(MakeTerm.from_zip_for_sem(z, ~root=Exp).projectors, before.id)
  |> Option.exists(~f=Poly.equal(before));

/* Only deletion towards an adjacent projector can reach it, and a
   selection limits deletion to its own contents. */
let keeps_neighbors = (z: Zipper.t, a, after) => {
  let kept = (piece, away) =>
    switch (piece) {
    | Some(Base.Projector(pr))
        when
          !Selection.is_empty(z.selection)
          || Option.is_some(inner_caret(z))
          || List.mem(EditorKeys.local_deletes(away), a, ~equal=Poly.equal) =>
      QuickAndSlow.reach(neighbors);
      projector_is_kept(pr, after);
    | Some(Base.Projector(_) | Tile(_) | Grout(_) | Secondary(_))
    | None => true
    };
  let (left, right) = z.relatives.siblings;
  kept(List.last(left), Right) && kept(List.hd(right), Left);
};

let faults = (z: Zipper.t) => {
  let selected = !Selection.is_empty(z.selection);
  let apply = Test_RoundtripFuzz.apply_from(z);
  let compare =
    selected ? Some(deletion_texts(z, without_selection(z))) : None;
  let keys = selected ? selection_deletions : deletions;
  let check = a => {
    let after = apply(a);
    let fault = msg => Some(Action.show(a) ++ ": " ++ msg);
    if (!caret_is_in_a_token(after)) {
      fault("caret_is_in_a_token");
    } else if (List.mem(unselecting, a, ~equal=Poly.equal)) {
      None;
    } else if (!keeps_neighbors(z, a, after)) {
      fault("projector_is_kept");
    } else {
      switch (Option.map(compare, ~f=f => f(after))) {
      | Some(t) when deletes_the_selection(t) => None
      | Some((splice, _)) when restores_block_indent(z, splice, after) =>
        None
      | Some(t) when indents_the_completed_case(z, t, after) =>
        QuickAndSlow.reach(completed_case);
        None;
      | Some((expected, actual)) =>
        fault(
          Printf.sprintf(
            "deletes_the_selection: expected %S, got %S",
            expected,
            actual,
          ),
        )
      | None => None
      };
    };
  };
  (caret_is_in_a_token(z) ? [] : ["caret_is_in_a_token"])
  @ List.filter_map(unselecting @ keys, ~f=check);
};

/* Check carets, deletion and projectors before and after extending the selection. */
let selection_edits = (((start, _, _) as case, select)) => {
  let (actions, z) = Test_RoundtripFuzz.edited(programs, case);
  let check = (actions, z) =>
    switch (faults(z)) {
    | [] => true
    | [fault, ..._] =>
      QCheck.Test.fail_reportf(
        "%s, after %s: %s in %S",
        programs[start],
        Test_RoundtripFuzz.show_actions(actions),
        fault,
        text(z),
      )
    };
  let before = neighbors.reached;
  let ok =
    check(actions, z)
    && check(actions @ [select], Test_RoundtripFuzz.apply(z, select));
  if (neighbors.reached > before) {
    QuickAndSlow.reach(compared);
  };
  ok;
};

let law =
  QuickAndSlow.law(
    ~quick=3,
    ~parts=34,
    ~count=1000,
    ~aims=[completed_case, neighbors, compared],
    "inner carets stay in tokens and deletions remove the selection, keeping literal delimiters and adjacent projectors",
    QCheck.pair(
      Test_RoundtripFuzz.edits_of(programs),
      QCheck.make(~print=Action.show, EditorKeys.selection),
    ),
    selection_edits,
  );

/* Random edits can change a projector and toggle a probe, but seldom
   do both on the same term. The probe must stay on the visible piece. */
let probe_follows_projector = () => {
  let step = (z, action) => {
    let z = Test_Editing.perform(z, [Select(All), action]);
    switch (Zipper.zip(z), z.refractors.manuals) {
    | ([piece], [(id, _)]) =>
      Alcotest.check(
        Alcotest.bool,
        Action.show(action),
        true,
        Id.equal(id, Piece.id(piece)),
      )
    | _ =>
      Alcotest.fail(
        "expected one piece with one probe after " ++ Action.show(action),
      )
    };
    z;
  };
  let start = AtOnce.zipper({|"a"|});
  let projected =
    List.fold_left(
      [
        Action.Probe(ToggleManual),
        Project(SetIndicated(Specific(TextArea))),
        Project(SetIndicated(Specific(Fold))),
      ],
      ~init=start,
      ~f=step,
    );
  ignore(step(projected, Project(RemoveIndicated)));
};

/* Splitting a word with a space leaves a hole that owes that space.
   Deleting the selected suffix has to settle it on the same side as Cut. */
let delete_suffix =
  Alcotest.test_case(
    "Delete a selected suffix by a space",
    `Quick,
    () => {
      let z = Option.value_exn(Parser.to_zipper(~root=Exp, "let x"));
      let actions: list(Action.t) = [
        Move(Local(Left, ByToken)),
        Move(Local(Left, ByToken)),
        Move(Local(Left, ByToken)),
        Move(Local(Right, ByChar)),
        Insert(" "),
        Select(Resize(Local(Right, ByToken))),
      ];
      let z = List.fold_left(actions, ~init=z, ~f=Test_RoundtripFuzz.apply);
      Alcotest.(check(bool))(
        "suffix selected",
        true,
        !Selection.is_empty(z.selection),
      );
      Alcotest.(check(list(string)))("deletions agree", [], faults(z));
    },
  );

/* Only failure in the requested direction ends the reference walk. */
let rec walk = (step, z) =>
  switch (step(z)) {
  | None => z
  | Some(next) => walk(step, next)
  };

/* Select All must reach the same end with every piece of a walked selection
   (ids, holes, spaces and projector contents) and cover the original source. */
let select_all_matches_walked_and_covers_source = (z: Zipper.t): bool => {
  let all = Select.all(z);
  let walked =
    z
    |> Zipper.unselect
    |> walk(Move.local(ByToken, Left))
    |> walk(Select.local(ByToken, Right));
  Poly.equal(all, walked)
  && String.equal(print(all.selection.content), text(z));
};

let select_all_law =
  QuickAndSlow.law(
    ~quick=6,
    ~count=1000,
    "Select All covers the source and keeps every piece of a walked selection",
    Test_RoundtripFuzz.edits_of(programs),
    ((start, _, _) as case) => {
      let (actions, z) = Test_RoundtripFuzz.(edited(programs, case));
      select_all_matches_walked_and_covers_source(z)
      || QCheck.Test.fail_reportf(
           "select_all_matches_walked_and_covers_source failed on %s, after %s: `%s`",
           programs[start],
           Test_RoundtripFuzz.show_actions(actions),
           Test_Editing.printer(z),
         );
    },
  );

/* `{let }y = 1 in y`: the braces cut the `let` off from its `=` and `in`. */
let select_all_crossing = () => {
  let z =
    List.fold(
      [
        Action.Select(Resize(Local(Left, ByToken))),
        Select(Resize(Local(Left, ByToken))),
        Insert("{"),
      ],
      ~init=
        Test_Editing.perform(
          Zipper.init(),
          Test_Editing.mk("let ¦y = 1 in y"),
        ),
      ~f=Test_RoundtripFuzz.apply,
    );
  Alcotest.(check(string))("program", "{let }y = 1 in y", text(z));
  Alcotest.(check(bool))(
    "as walked",
    true,
    select_all_matches_walked_and_covers_source(z),
  );
};

/* A selection that already reaches the start, made by going left. */
let select_all_from_start = (): unit =>
  List.iter(
    [
      "fun x -> x¦",
      "1 + 2¦",
      "let x = 1 in x¦",
      "1 + ¦23 + 4",
      "let abx = 1 in ¦22 + abx",
      "(1, 2)¦",
    ],
    ~f=prog => {
      let z =
        Test_Editing.parse_zipper(prog)
        |> Test_Editing.perform(_, [Select(Resize(Start))]);
      Alcotest.(check(bool))(
        prog,
        true,
        select_all_matches_walked_and_covers_source(z),
      );
    },
  );

let tests = (
  "Editing.Selections",
  [
    Alcotest.test_case(
      "a probe follows a selected term into, between and out of projectors",
      `Quick,
      probe_follows_projector,
    ),
    delete_suffix,
    Alcotest.test_case(
      "a selected hash beside a probe",
      `Quick,
      () => {
        let left = Action.Move(Local(Left, ByChar));
        let right = Action.Move(Local(Right, ByChar));
        let probe = Action.Probe(ToggleManual);
        let extend = (d, unit) => Action.Select(Resize(Local(d, unit)));
        let check = (input, actions, selection, expected, live) => {
          let z = Test_Editing.perform(AtOnce.zipper(input), actions);
          Alcotest.(check(string))(
            "selection",
            selection,
            Printer.copied(~shown=false, z).text,
          );
          let (id, _) = List.hd_exn(z.refractors.manuals);
          let after = Test_RoundtripFuzz.apply(z, Cut);
          Alcotest.(check(string))(
            "invocation",
            expected,
            print(~refractors=after.refractors.manuals, Zipper.zip(after)),
          );
          Alcotest.(check(bool))(
            "same live probe",
            live,
            Zipper.has_manual(after, id),
          );
          Alcotest.(check(int))(
            "live probes",
            live ? 1 : 0,
            List.length(after.refractors.manuals),
          );
          Alcotest.(check(list(string)))("all deletions", [], faults(z));
        };
        check(
          "# c\n1",
          [Move(End), probe, left, extend(Left, ByChar)],
          "\n",
          "# c^^probe(1)",
          false,
        );
        check(
          "#(a)#l",
          [
            Move(End),
            probe,
            left,
            extend(Left, ByToken),
            extend(Right, ByChar),
          ],
          "(a)#",
          "#^^probe(l)",
          false,
        );
        check(
          "3#b",
          [Move(Start), right, probe, extend(Right, ByChar)],
          "#",
          "^^probe(3)b",
          true,
        );
        check(
          "a#(b)#3",
          [Move(End), probe, left, left, extend(Left, ByToken)],
          "#(b)#",
          "a^^probe(3)",
          true,
        );
      },
    ),
    Alcotest.test_case(
      "Deleting part of a name cannot justify a change in indentation",
      `Quick,
      () => {
        let before = Test_Editing.parse_zipper("f(\n§i¦nabc, \"st\")");
        let splice = print(without_selection(before));
        let after = Test_Editing.parse_with_caret("f(\n  ¦nabc, \"st\")");
        Alcotest.check(
          Alcotest.bool,
          "inabc is a name",
          false,
          restores_block_indent(before, splice, after),
        );
      },
    ),
    ...law,
  ]
  @ select_all_law
  @ [
    Alcotest.test_case(
      "Select All preserves focus when there are no pieces", `Quick, () =>
      Alcotest.(check(bool))(
        "as walked",
        true,
        select_all_matches_walked_and_covers_source(Zipper.unzip([])),
      )
    ),
    Alcotest.test_case(
      "Select All from a selection that reaches the start",
      `Quick,
      select_all_from_start,
    ),
    Alcotest.test_case(
      "Select All with a form that crosses another",
      `Quick,
      select_all_crossing,
    ),
    Alcotest.test_case("select by token past an inner anchor", `Quick, () =>
      List.iter(
        [
          ("ab§c¦def + g", Util.Direction.Left, "ab"),
          ("foo ¦b§ar", Right, "ar"),
        ],
        ~f=((text, d, expected)) => {
          let z =
            Test_Editing.parse_zipper(text)
            |> Test_Editing.perform(
                 _,
                 [Select(Resize(Local(d, ByToken)))],
               );
          Alcotest.(check(string))(
            text,
            expected,
            Printer.copied(~shown=false, z).text,
          );
        },
      )
    ),
    /* From seed 18, where Delete raised then */
    Alcotest.test_case(
      "spacing leaves the caret in its token",
      `Quick,
      () => {
        let z =
          Test_Editing.parse_zipper("case x | 1=¦> 1 end")
          |> Test_Editing.perform(_, [Format(Spacing)]);
        Alcotest.(check(list(string)))("faults", [], faults(z));
      },
    ),
    /* From seeds 67 and 81 */
    Alcotest.test_case(
      "a deletion that completes a case indents it", `Quick, () =>
      List.iter(
        ["d", "1"],
        ~f=last => {
          let z =
            Test_Editing.parse_zipper(
              "case\nx\n| 1 => 1 end§" ++ last ++ "¦",
            );
          Alcotest.(check(string))(
            "text",
            "case\n  x\n| 1 => 1 end",
            text(
              Test_RoundtripFuzz.apply(z, Destruct(Local(Left, ByChar))),
            ),
          );
          Alcotest.(check(list(string)))("faults", [], faults(z));
        },
      )
    ),
    Alcotest.test_case(
      "switch to tokens inside a comment",
      `Quick,
      () => {
        let z =
          Test_Editing.parse_zipper("#(ab¦c§)#")
          |> Test_Editing.perform(
               _,
               [Select(Resize(Local(Left, ByToken)))],
             );
        Alcotest.(check(string))(
          "range",
          "#(abc",
          Printer.copied(~shown=false, z).text,
        );
        Alcotest.(check(list(string)))("caret", [], faults(z));
      },
    ),
  ],
);
