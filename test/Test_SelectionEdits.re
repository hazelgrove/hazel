open Haz3lcore;

let programs = [|
  "case x | 1 => 1 end",
  "if x then 1 else 2",
  "let abx = 1 in 22 + abx",
  "1 + 23 + 4",
  "^^fold(tu) + 25",
  "^^fold(t)&&uv",
  "f(abc, \"st\")",
  "let y = ^^fold(ab) in\n(y, 12)",
  "fun xy -> [xy, 10]",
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
  print(Relatives.zip(~sel, z.relatives));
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

/* The one exception: a deletion that completes a `case` (the last `d` of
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
  let expected = selected ? Some(without_selection(z)) : None;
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
    ~quick=18,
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
         let kept = without_selection(z);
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
    sum_probe,
    paste_before_probe,
    paste_opens_probe,
    ...probe_law @ wrap_law @ paste_law @ law,
  ]
  @ [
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
