open Haz3lcore;

let programs = [|
  "case x | 1 => 1 end",
  "if x then 1 else 2",
  "let abx = 1 in 22 + abx",
  "1 + 23 + 4",
  "^^fold(tu) + 25",
  "^^fold(t)&&uv",
  "f(abc, \"st\")",
  "let a =",
  "f(α, # β # é)",
  "^^fold(t)",
  "let y = ^^fold(ab) in\n(y, 12)",
  "fun xy -> [xy, 10]",
  "module M = {let x = 1; let y = 2} in M.y",
  "#abc#",
|];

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

let print = Printer.of_segment(~holes="", ~concave_holes="", ~refractors=[]);
let text = z => print(Zipper.zip(z));

/* Splice the unselected characters into the original text. A partially
   selected string or comment keeps its enclosing delimiters. */
let without_selection = (z: Zipper.t) => {
  let (left, right) = Zipper.char_selection_offsets(z);
  let content = z.selection.content;
  let outside = (edge, shard, offset, keep, close) => {
    let token =
      Option.bind(edge(content), ~f=p => Piece.token_of(shard(p)));
    switch (token, offset) {
    | (Some(tok), Some(i)) =>
      let chars = keep(Token.split_nth(tok, i + 1));
      Token.is_string_or_comment(tok)
        ? close(chars, Token.delims(tok)) : chars;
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
  let sel = [Piece.mk_tile((Tok(head ++ tail), Exp), [])];
  Relatives.zip(~sel, z.relatives);
};

let deletions = [
  Action.Cut,
  ...Test_RoundtripFuzz.(deletions(Left) @ deletions(Right)),
];
/* With something selected, Cut and every deletion delete just that. */
let selection_deletions = [Action.Destruct(Line(Left)), ...deletions];
let unselecting: list(Action.t) = [
  Unselect,
  Project(SetIndicated(Specific(Fold))),
  Probe(ToggleManual),
];

/* Each deletion must leave exactly the text outside the selected range. */
let deletes_the_selection = (expected, z) =>
  String.equal(text(z), expected);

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
let indents_the_completed_case = (before, expected, after) => {
  let flush = Util.StringUtil.(replace(regexp("\n *"), _, "\n"));
  complete_cases(after) > complete_cases(before)
  && String.equal(flush(text(after)), flush(expected));
};
let completed_case =
  QuickAndSlow.aim("deletions that completed and indented a case");

/* A deletion away from a projector must keep its id in the term. */
let projector_is_kept = (id, z) =>
  Id.Map.mem(MakeTerm.from_zip_for_sem(z, ~root=Exp).projectors, id);

/* A deletion can reach the preceding projector only by going left from its edge. */
let preceding_projector = (z: Zipper.t, a) =>
  switch (List.last(fst(z.relatives.siblings))) {
  | Some(Projector({ id, _ }))
      when
        !Selection.is_empty(z.selection)
        || Option.is_some(inner_caret(z))
        || List.mem(
             Test_RoundtripFuzz.deletions(Right),
             a,
             ~equal=Poly.equal,
           ) =>
    Some(id)
  | _ => None
  };

let faults = (z: Zipper.t) => {
  let selected = !Selection.is_empty(z.selection);
  let apply = Test_RoundtripFuzz.apply_from(z);
  let expected = selected ? Some(print(without_selection(z))) : None;
  let keys = selected ? selection_deletions : deletions;
  let check = a => {
    let after = apply(a);
    let fault = msg => Some(Action.show(a) ++ ": " ++ msg);
    if (!caret_is_in_a_token(after)) {
      fault("caret_is_in_a_token");
    } else if (List.mem(unselecting, a, ~equal=Poly.equal)) {
      None;
    } else if (Option.exists(preceding_projector(z, a), ~f=id =>
                 !projector_is_kept(id, after)
               )) {
      fault("projector_is_kept");
    } else {
      switch (expected) {
      | Some(t) when deletes_the_selection(t, after) => None
      | Some(splice) when restores_block_indent(z, splice, after) => None
      | Some(t) when indents_the_completed_case(z, t, after) =>
        QuickAndSlow.reach(completed_case);
        None;
      | Some(t) =>
        fault(
          Printf.sprintf(
            "deletes_the_selection: expected %S, got %S",
            t,
            text(after),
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
let selection_edits = (((start, _, _) as case, last)) => {
  let (actions, z) =
    Test_RoundtripFuzz.(
      edited(programs, ~edit=n => [wide_action_of(n)], case)
    );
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
  let select = Test_RoundtripFuzz.select_of(last);
  check(actions, z)
  && check(actions @ [select], Test_RoundtripFuzz.apply(z, select));
};

let law =
  QuickAndSlow.law(
    ~quick=7,
    ~parts=12,
    ~count=1000,
    ~aims=[completed_case],
    "inner carets stay in tokens and deletions remove the selection, keeping literal delimiters",
    QCheck.pair(
      Test_RoundtripFuzz.edits_of(programs),
      QCheck.int_bound(1000),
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
    |> walk(Select.local(Right));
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
      let (actions, z) =
        Test_RoundtripFuzz.(
          edited(programs, ~edit=n => [wide_action_of(n)], case)
        );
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

let select_digit = (z, col, d) => {
  let point: Util.Point.t = {
    row: 0,
    col,
  };
  Test_Editing.perform(
    z,
    [
      Select(All),
      Probe(ToggleManual),
      Move(Point(point, None)),
      Select(Resize(Local(d, ByChar))),
    ],
  );
};

/* Editing part of a probed number keeps the probe on the remaining number. */
let keeps_probe = ((n, left)) => {
  let z =
    select_digit(
      AtOnce.zipper(string_of_int(11 + n)),
      1,
      left ? Left : Right,
    );
  let id = Piece.id(List.hd_exn(Zipper.zip(z)));
  let probed = z =>
    Zipper.has_manual(z, id)
    && Id.equal(Piece.id(List.hd_exn(Zipper.zip(z))), id);
  !Selection.is_empty(z.selection)
  && Zipper.has_char_selection(z)
  && probed(z)
  && List.for_all(
       [
         (Action.Cut, ""),
         (Destruct(Local(Left, ByChar)), ""),
         (Insert("3"), "3"),
         (Paste("4"), "4"),
       ],
       ~f=((a, replacement)) => {
         let after = Test_Editing.perform(z, [a]);
         let kept = print(without_selection(z));
         let expected = left ? replacement ++ kept : kept ++ replacement;
         probed(after)
         && String.equal(text(after), expected)
         || QCheck.Test.fail_reportf(
              "keeps_probe: %s gave %S",
              Action.show(a),
              text(after),
            );
       },
     );
};

let probe_law =
  QuickAndSlow.law(
    ~quick=4,
    ~count=20,
    "keeps_probe",
    QCheck.pair(QCheck.int_bound(88), QCheck.bool),
    keeps_probe,
  );

let sum_probe =
  Alcotest.test_case(
    "retyping a selected digit preserves the sum probe",
    `Quick,
    () => {
      let start = select_digit(AtOnce.zipper("1.+.1.2"), 5, Left);
      let (id, _) = List.hd_exn(start.refractors.manuals);
      let cut =
        Test_Editing.perform(start, [Destruct(Local(Left, ByChar))]);
      Alcotest.(check(string))("cut", "1.+..2", text(cut));
      let after = Test_Editing.perform(cut, [Insert("1")]);
      Alcotest.(check(bool))("probe", true, Zipper.has_manual(after, id));
      Alcotest.(check(option(string)))(
        "probed term",
        Some("1.+.1.2"),
        Option.map(
          TermData.segment(id, CachedSyntax.init(after).term_data),
          ~f=print,
        ),
      );
    },
  );

let literal_edits = {
  open Test_EditSequence;
  open QCheck.Gen;
  let* comment = bool;
  let delim = comment ? "#" : "\"";
  let* prefix = oneof_list(["", "a", "12"]);
  let* suffix = oneof_list(["", "d", "34"]);
  /* A tab keeps the accent separate. On x it stays attached, even
     after NFC normalization when pasting a comment. */
  let* (prefix, middle) =
    oneof_list([
      (prefix, "bc"),
      (prefix, "x"),
      (prefix, " "),
      (prefix, " \t"),
      (prefix, "'"),
      (prefix, "`"),
      ("\t", "́b"),
      ("\t", "̈b"),
      (prefix, "x́b"),
      ("a", "b\t"),
      ("\t", "̈b\t"),
      (prefix, comment ? "b\nc" : "23"),
    ]);
  /* The final tab keeps an unselected accent separate until replacement. */
  let trailing_mark = String.is_suffix(middle, ~suffix="\t");
  let suffix = trailing_mark ? "́" ++ suffix : suffix;
  let* backwards = bool;
  /* The literal's own delimiter can split it. Test that separately. */
  let other = comment ? "\"" : "#";
  let* key = oneof_list([other, ...Token.to_list("()[]{}'`<$x")]);
  let+ twice = bool;
  let left = at(1 + String.length(prefix));
  let right =
    switch (String.split(middle, ~on='\n')) {
    | [_, line] => Util.Point.mk(~row=1, ~col=String.length(line))
    | _ => at(left.col + Token.length(middle))
    };
  let span = backwards ? (right, left) : (left, right);
  /* Only a successful wrap leaves a selection for the second key. */
  let keys =
    twice
    && !trailing_mark
    && !String.equal(prefix, "\t")
    && !String.is_empty(String.strip(middle))
      ? ["(", key] : [key];
  Test_TextField.literal_history(
    delim ++ prefix ++ middle ++ suffix ++ delim,
    span,
    keys,
  );
};

/* Text and both selection ends agree with a text field after each edit, undo and redo. */
let wraps_inside = keys =>
  switch (
    Test_EditSequence.check(
      ~start=Test_TextField.start,
      ~attempt=_ => (),
      keys,
    )
  ) {
  | None => true
  | Some(((kind, key), _, details)) =>
    QCheck.Test.fail_reportf("wraps_inside: %s at %s, %s", kind, key, details)
  };

let wrap_law =
  QuickAndSlow.law(
    ~quick=4,
    ~count=60,
    "wraps_inside",
    QCheck.make(~print=Test_EditSequence.show, literal_edits),
    wraps_inside,
  );

/* Cross every directed selection with the same keys and clipboards. */
let literal_actions =
  List.map(Token.to_list("\"#`'()[]{}x\n"), ~f=c => Action.Insert(c))
  @ [
    Action.Destruct(Local(Left, ByChar)),
    Destruct(Local(Right, ByChar)),
  ]
  @ List.map(
      [
        "x",
        "é",
        "́",
        "\"",
        "#",
        "`",
        "\"x\"",
        "# x #",
        "x\ny",
        "\nx",
        "x\n",
        "x\n\ny",
        "é\ny",
        "x\n#",
        "x\n\"",
      ],
      ~f=s =>
      Action.Paste(s)
    );

let literal_cases = ["#abc#", "\"abc\"", "`abc`"];

let edge = (src, i) => i == 0 || i == String.length(src);
let partial = (src, a, b) =>
  Token.is_string_or_comment(src) && !(edge(src, a) && edge(src, b));

/* A label cannot become a text area, nor can an outer string anchor
   or a clipboard with a quote inside a multiline string. */
let refuses_lines = (src, a, b, action) =>
  partial(src, a, b)
  && (
    switch (action) {
    | Action.Insert("\n") =>
      Token.is_quoted_label(src)
      && !edge(src, b)
      || Token.is_string(src)
      && edge(src, a)
    | Paste(s) when String.contains(s, '\n') =>
      Token.is_quoted_label(src)
      || Token.is_string(src)
      && (edge(src, a) || String.contains(s, '"'))
    /* This predicate only models line breaks in typed or pasted text.
       All other edits use the ordinary selection checks. */
    | _ => false
    }
  );

/* Compare a text area's contents with the string it replaced. */
let literal_text = z =>
  switch (Zipper.generalized_neighbor(Right, z)) {
  | Some(Projector(_)) =>
    Token.string_quote(Test_StringEnterProjector.content(z))
  | None
  | Some(Tile(_) | Secondary(_) | Grout(_)) => text(z)
  };

let marked_literal =
  Printer.of_zipper(
    ~holes="",
    ~concave_holes="",
    ~caret="¦",
    ~selection_anchor="§",
  );

/* Both sides survive, including a suffix that typing an unmatched quote closes again. */
let outside_unchanged = (src, l, r, action, z) => {
  let prefix = String.prefix(src, l);
  let suffix = String.drop_prefix(src, r);
  let got = literal_text(z);
  let left = String.prefix(src, max(1, l));
  let right = String.drop_prefix(src, min(String.length(src) - 1, r));
  let same = (expected, actual) =>
    Alcotest.(check(string))("outside_unchanged", expected, actual);
  switch (action) {
  | Action.Insert(c)
      when
        partial(src, l, r)
        && (edge(src, l) || edge(src, r))
        && Token.is_string_or_comment_delim(c)
        && !Char.equal(src.[0], c.[0]) =>
    same(left ++ c ++ "¦" ++ right, marked_literal(z))
  | Insert("x") when partial(src, l, r) => same(left ++ "x" ++ right, got)
  | Destruct(_) when partial(src, l, r) => same(left ++ right, got)
  | Paste(s) when partial(src, l, r) =>
    let input = Token.is_string(src) ? s : Token.nfc_outside_strings(s);
    let source = left ++ input ++ right;
    same(
      String.contains(s, src.[0])
        ? text(Test_Editing.parse_text(source)) : source,
      got,
    );
  /* Every edit must preserve the unselected sides, even when its
     replacement text depends on pairing or the surrounding code. */
  | _ =>
    if (!(
          String.is_prefix(got, ~prefix)
          && String.is_suffix(got, ~suffix)
          && String.length(got) >= String.length(prefix)
          + String.length(suffix)
        )) {
      Alcotest.failf(
        "outside_unchanged: expected %S ... %S, got %S",
        prefix,
        suffix,
        got,
      );
    }
  };
};

/* Typing the printed characters reconstructs both the text and the term. */
let reads_back = z => {
  let source = text(z);
  Alcotest.(check(string))(
    "reads_back",
    source,
    text(Test_Editing.parse_text(source)),
  );
  Test_Editing.check_reads_as(source, z);
};

/* Undo restores the source and both ends of the directed selection. */
let restores_selection = (before, after) => {
  Test_EditSequence.(
    Alcotest.(check(string))(
      "restores_selection",
      before,
      Test_Editing.printer(zipper(step(ref(""), after, Undo))),
    )
  );
};

/* A refused edit preserves the selection. An accepted one preserves the
   outside characters, reads back as typed, and undoes in one step. */
let literal_edit = (src, a, b, model, change) => {
  open Test_EditSequence;
  let selected = Test_Editing.printer(zipper(model));
  let edited = step(ref(""), model, Edit(change));
  let z = zipper(edited);
  if (refuses_lines(src, a, b, change)) {
    Alcotest.(check(string))(
      "refuses_lines",
      selected,
      Test_Editing.printer(z),
    );
  } else {
    outside_unchanged(src, min(a, b), max(a, b), change, z);
    reads_back(z);
    restores_selection(selected, edited);
  };
};

let literal_row = (src, a, b, actions) => {
  open Test_EditSequence;
  let observe = (_, key, _, model) =>
    switch (key) {
    | Edit(Select(_)) =>
      let z = zipper(model);
      let mark = (s, i, c) =>
        String.prefix(s, i) ++ c ++ String.drop_prefix(s, i);
      let expected =
        a < b
          ? mark(mark(src, b, "¦"), a, "§")
          : mark(mark(src, a, "§"), b, "¦");
      Alcotest.(check(string))(
        "directed selection",
        expected,
        marked_literal(z),
      );
      List.iter(
        actions,
        ~f=action => {
          Printf.printf("%S %d to %d %s\n", src, a, b, Action.show(action));
          literal_edit(src, a, b, model, action);
        },
      );
    /* Only the selection supplies the model used for each edit.
       Other keys build the source before that snapshot. */
    | _ => ()
    };
  run(
    ~observe,
    ~attempt=_ => (),
    [Edit(Paste(src)), Edit(Select(PointToPoint((at(a), at(b)))))],
  );
};

let literal_law =
  List.concat_map(literal_cases, ~f=literal =>
    List.map(
      [false, true],
      ~f=cross => {
        let src =
          !cross
            ? literal
            : Token.is_comment(literal)
                ? "1 " ++ literal ++ " 2" : "1+" ++ literal ++ "+2";
        let inside = i => i >= 2 && i <= 2 + String.length(literal);
        Alcotest.test_case("literal " ++ src, `Slow, () => {
          for (a in 0 to String.length(src)) {
            for (b in 0 to String.length(src)) {
              if (a != b && (!cross || !Bool.equal(inside(a), inside(b)))) {
                literal_row(src, a, b, literal_actions);
              };
            };
          }
        });
      },
    )
  );

let literal_examples =
  Alcotest.test_case(
    "literal boundary replacements",
    `Quick,
    () => {
      literal_row("#abc#", 0, 2, [Insert("\""), Paste("́")]);
      literal_row("\"abc\"", 2, 0, [Insert("#"), Paste("x\ny")]);
      literal_row("`abc`", 4, 5, [Insert("\"")]);
      literal_row("\"azb\"", 2, 3, [Paste("é"), Insert("\"")]);
    },
  );

let literal_span = {
  open QCheck.Gen;
  let* delim = oneof_list(["#", "\""]);
  let* body = oneof_list(["ab\t́c", "ẍb\t́c", "\ẗb\t́c"]);
  let source = delim ++ body ++ delim;
  let n = Token.length(source);
  let* l = int_range(0, n - 1);
  let* r = int_range(l + 1, l == 0 ? n - 1 : n);
  let* (l, r) = oneof_list([(0, 4), (2, 4), (l, r)]);
  let+ backwards = bool;
  (source, l, r, backwards);
};

let replacements = {
  open QCheck.Gen;
  let* (source, l, r, backwards) = literal_span;
  let delim = String.prefix(source, 1);
  let* paste = bool;
  let key = oneof_array(Test_RoundtripFuzz.chars);
  /* A clipboard that exposes the suffix as code can reformat it.
     paste_in_order below checks that case against the parser. */
  let gen =
    map(c => Char.equal(c, delim.[0]) ? 'x' : c, char_range(' ', '~'));
  let clip = string_size(~gen, int_range(1, 6));
  let+ input =
    paste
      ? oneof([return("x"), return(delim ++ "x" ++ delim), clip])
      : oneof([return(delim), return("("), key]);
  (source, l, r, backwards, paste, input);
};

/* Unselected text stays on its original side of the typed or pasted text. */
let keeps_both_sides = ((source, l, r, backwards, paste, input)) => {
  let at = Test_EditSequence.at;
  let span = backwards ? (at(r), at(l)) : (at(l), at(r));
  let edit = paste ? Action.Paste(input) : Insert(input);
  let z =
    Test_Editing.perform(
      Test_Editing.parse_text(source),
      [Select(PointToPoint(span))],
    );
  let before = fst(Token.split_nth(source, l));
  let after = snd(Token.split_nth(source, r));
  let got = text(Test_Editing.perform(z, [edit]));
  let rest = String.drop_prefix(got, String.length(before));
  let middle = String.drop_suffix(rest, String.length(after));
  Zipper.has_char_selection(z)
  && String.equal(text(z), source)
  && String.is_prefix(got, ~prefix=before)
  && String.is_suffix(got, ~suffix=after)
  && String.is_substring(middle, ~substring=input)
  || QCheck.Test.fail_reportf(
       "keeps_both_sides: %S [%d,%d] backwards=%b %s gave %S",
       source,
       l,
       r,
       backwards,
       Action.show(edit),
       got,
     );
};

let multiline_replacements = {
  open QCheck.Gen;
  let* (source, l, r, backwards) = literal_span;
  let+ clip =
    oneof_list([
      "x\ny",
      "\n",
      "\nx",
      "x\n",
      "x\ny\nz",
      "\nx\n\n",
      "  x\n    y",
    ]);
  (source, l, r, backwards, clip);
};

let observe_multiline = (clip, expected, refused) => {
  open Test_EditSequence;
  let selected = ref("");
  (_, key, _, model) => {
    let z = zipper(model);
    switch (key) {
    | Edit(Select(_)) =>
      Alcotest.(check(bool))(
        "partial selection",
        true,
        Zipper.has_char_selection(z),
      );
      selected := Test_Editing.printer(z);
    | Edit(Paste(s)) when refused && String.equal(s, clip) =>
      Alcotest.(check(string))(
        "refused paste",
        selected^,
        Test_Editing.printer(z),
      )
    | Edit(Paste(s)) when String.equal(s, clip) =>
      let got =
        Char.equal(expected.[0], '#')
          ? text(z)
          : Token.string_quote(Test_StringEnterProjector.content(z));
      Alcotest.(check(string))("multiline_in_order", expected, got);
    | Undo =>
      Alcotest.(check(string))(
        "undo multiline paste",
        selected^,
        Test_Editing.printer(z),
      )
    /* Only the selection, target paste and Undo define this law. Any
       other key sets up the source, which we snapshot at selection. */
    | _ => ()
    };
  };
};

/* A multiline paste replaces exactly the selected body. Undo restores the range. */
let multiline_in_order = ((src, l, r, backwards, clip)) => {
  open Test_EditSequence;
  let src = Token.nfc_outside_strings(src);
  let span = backwards ? (at(r), at(l)) : (at(l), at(r));
  let prefix = fst(Token.split_nth(src, max(1, l)));
  let suffix = snd(Token.split_nth(src, min(Token.length(src) - 1, r)));
  /* As on dev, a string selection anchored outside refuses the paste. */
  let refused =
    Char.equal(src.[0], '"') && (backwards ? r == Token.length(src) : l == 0);
  let observe = observe_multiline(clip, prefix ++ clip ++ suffix, refused);
  let keys = [
    Edit(Paste(src)),
    Edit(Select(PointToPoint(span))),
    Edit(Paste(clip)),
  ];
  run(~observe, ~attempt=_ => (), refused ? keys : keys @ [Undo]);
  true;
};

let multiline_law =
  QuickAndSlow.law(
    ~quick=4,
    ~count=60,
    "multiline_in_order",
    QCheck.make(multiline_replacements),
    multiline_in_order,
  );

let multiline_example =
  Alcotest.test_case("Multiline paste up to the opening quote", `Quick, () =>
    Alcotest.(check(bool))(
      "multiline_in_order",
      true,
      multiline_in_order(("\"abc\"", 0, 3, true, "x\ny")),
    )
  );

let replacement_examples =
  Alcotest.test_case(
    "A following accent stays after a bracket, paste or quote split",
    `Quick,
    () => {
      let comment = "#ab\t́c#";
      let string = "\"ab\t́c\"";
      List.iter(
        [
          (comment, 0, 4, false, false, "("),
          (comment, 2, 4, false, true, "x"),
          (string, 2, 4, false, false, "\""),
        ],
        ~f=example =>
        Alcotest.(check(bool))(
          "keeps_both_sides",
          true,
          keeps_both_sides(example),
        )
      );
    },
  );

let replacement_law =
  QuickAndSlow.law(
    ~quick=8,
    ~count=120,
    "keeps_both_sides",
    QCheck.make(replacements),
    keeps_both_sides,
  );

let paste_suffix = (clip, n, trigger) =>
  switch (clip) {
  | {|"(|} => ")\""
  | {|"^^probe(|}
  | {|"^^statics(|} => string_of_int(n) ++ ")\""
  | _ => (trigger ? " ^^probe(1)" : n == 0 ? "b" : string_of_int(n)) ++ "\""
  };

/* Pasting in a string keeps the suffix immediately to the right of the caret. */
let paste_in_order = ((n, clip, selected, trigger)) => {
  let rest = paste_suffix(clip, n, trigger);
  let start = "\"a" ++ (selected ? "§z¦" : "¦") ++ rest;
  let after =
    Test_Editing.perform(Test_Editing.parse_zipper(start), [Paste(clip)]);
  /* An unmatched quote exposes code, including triggers and auto-pairs. */
  let read = s =>
    String.is_suffix(clip, ~suffix="(") || String.equal(clip, "\"")
      ? text(Test_Editing.parse_text(s)) : s;
  let expected = read("\"a" ++ clip ++ "!" ++ rest);
  let got = text(Test_Editing.perform(after, [Insert("!")]));
  String.equal(text(after), read("\"a" ++ clip ++ rest))
  && String.equal(got, expected)
  || QCheck.Test.fail_reportf(
       "paste_in_order: %S gave %S instead of %S",
       start,
       got,
       expected,
     );
};

let paste_law =
  QuickAndSlow.law(
    ~quick=4,
    ~count=30,
    "paste_in_order",
    QCheck.quad(
      QCheck.int_bound(89),
      QCheck.oneof_list([
        {|"(|},
        {|"^^probe(|},
        {|"^^statics(|},
        "\"",
        {|"x"|},
        {|#"x"#|},
        "#x#",
      ]),
      QCheck.bool,
      QCheck.bool,
    ),
    paste_in_order,
  );

let paste_before_probe =
  Alcotest.test_case(
    "paste a quote before a probe",
    `Quick,
    () => {
      let z = Test_Editing.parse_zipper({|"a¦ ^^probe(1)"|});
      let after = Test_Editing.perform(z, [Paste("\"")]);
      Alcotest.(check(int))(
        "one probe",
        1,
        List.length(after.refractors.manuals),
      );
      Alcotest.(check(option(string)))(
        "after the closed string",
        Some({|"a"|}),
        Zipper.neighbor_token(Left, after),
      );
      Alcotest.(check(bool))(
        "outside",
        true,
        Option.is_none(inner_caret(after)),
      );
    },
  );

let paste_opens_probe =
  Alcotest.test_case(
    "paste opens a probe closed by the suffix",
    `Quick,
    () => {
      let z = Test_Editing.parse_zipper({|"a¦1)"|});
      let after = Test_Editing.perform(z, [Paste({|"^^probe(|})]);
      Alcotest.(check(option(string)))(
        "before the argument",
        Some("1"),
        Zipper.neighbor_token(Right, after),
      );
      let (id, _) = List.hd_exn(after.refractors.manuals);
      Alcotest.(check(bool))(
        "probe on argument",
        true,
        Id.equal(
          id,
          Piece.id(
            Option.value_exn(Zipper.generalized_neighbor(Right, after)),
          ),
        ),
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
    sum_probe,
    paste_before_probe,
    paste_opens_probe,
    Alcotest.test_case(
      "Typing a quote across the edge of a comment replaces the selection",
      `Quick,
      () => {
        let at = Test_EditSequence.at;
        let check = (a, b, expected) => {
          let after =
            Test_Editing.perform(
              Test_Editing.parse_text("1 #abc# 2"),
              [Select(PointToPoint((at(a), at(b)))), Insert("\"")],
            );
          Alcotest.(check(string))("replacement", expected, text(after));
        };
        check(1, 4, {|1""#bc# 2|});
        check(8, 5, {|1 #ab#""2|});
      },
    ),
    Alcotest.test_case(
      "A paste starting in a string normalizes only the code",
      `Quick,
      () => {
        let accent = "e\xcc\x81";
        let paste = (source, clip, expected) => {
          let z = Test_Editing.parse_zipper(source);
          let after = Test_Editing.perform(z, [Paste(clip)]);
          Alcotest.(check(string))(source, expected, text(after));
        };
        let expected = Token.string_quote("a" ++ accent ++ "b");
        paste({|"a§z¦b"|}, accent, expected);
        paste({|"a¦b"|}, accent, expected);
        let trailing_slash = {|" ++ "a\" ++ "|};
        paste(
          {|"a§z¦b"|},
          trailing_slash ++ accent,
          {|"a|} ++ trailing_slash ++ accent ++ {|b"|},
        );
        let keycap = {|" ++ #️⃣ ++ "|};
        paste(
          {|"a§z¦b"|},
          keycap ++ accent,
          {|"a|} ++ keycap ++ accent ++ {|b"|},
        );
        let accented_vs16 = "\" ++ #\xcc\x81\xef\xb8\x8f ++ \"";
        paste(
          {|"a§z¦b"|},
          accented_vs16 ++ accent,
          {|"a|} ++ accented_vs16 ++ accent ++ {|b"|},
        );
        let quoted_comment = {|" ++ # " # "|};
        paste(
          {|"a§z¦b"|},
          quoted_comment ++ accent,
          {|"a|} ++ quoted_comment ++ accent ++ {|b"|},
        );
        paste(
          {|"a§z¦b"|},
          {|" ++ # " # |} ++ accent ++ {| ++ "|},
          {|"a" ++ # " # é ++ "b"|},
        );
        paste(
          "#a§z¦b#",
          {|"#"|} ++ accent ++ {|"#|},
          {|#a"#"|} ++ accent ++ {|"#b#|},
        );
        paste(
          {|"a§z¦b"|},
          accent ++ Token.string_quote(accent) ++ accent,
          Token.string_quote("a" ++ accent)
          ++ "é"
          ++ Token.string_quote(accent ++ "b"),
        );
      },
    ),
    replacement_examples,
    multiline_example,
    Alcotest.test_case(
      "Multiline paste through a quote snaps a cut inside a newline escape",
      `Quick,
      () => {
        let check = (source, expected) => {
          let z = Test_Editing.parse_zipper(source);
          let after = Test_Editing.perform(z, [Paste("x\ny")]);
          Alcotest.(check(string))(
            source,
            expected,
            Test_StringEnterProjector.content(after),
          );
        };
        check({|"a\§nb"¦|}, "a\nx\ny");
        check({|¦"a\§nb"|}, "x\nyb");
      },
    ),
    Alcotest.test_case(
      "Multiline paste after an accented opening quote",
      `Quick,
      () => {
        open Test_EditSequence;
        /* Deleting the tab joins the accent to the opening quote. */
        let clip = "x\ny";
        let observe = observe_multiline(clip, "\"́x\nyc\"", false);
        run(
          ~observe,
          ~attempt=_ => (),
          [
            Edit(Paste("\"\t́abc\"")),
            Edit(Select(PointToPoint((at(1), at(2))))),
            backspace,
            Edit(Select(PointToPoint((at(1), at(3))))),
            Edit(Paste(clip)),
            Undo,
          ],
        );
      },
    ),
    Alcotest.test_case(
      "Pasting through a delimiter keeps indentation",
      `Quick,
      () => {
        let clip = "  x\n    y";
        List.iter(
          [
            ("\"abc\"", 0, 3, true, clip),
            ("\"abc\"", 2, 5, false, clip),
            ("#abc#", 0, 3, true, clip),
          ],
          ~f=example =>
          ignore(multiline_in_order(example))
        );
      },
    ),
    ...literal_law
       @ [literal_examples]
       @ multiline_law
       @ probe_law
       @ replacement_law
       @ wrap_law
       @ paste_law
       @ law,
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
          Test_Editing.parse_zipper("#ab¦c§#")
          |> Test_Editing.perform(
               _,
               [Select(Resize(Local(Left, ByToken)))],
             );
        Alcotest.(check(string))(
          "range",
          "#abc",
          Printer.copied(~shown=false, z).text,
        );
        Alcotest.(check(list(string)))("caret", [], faults(z));
      },
    ),
  ],
);
