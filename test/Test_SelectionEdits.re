open Haz3lcore;

/* What holds after any edits, with projectors and selections among them:
   - a caret inside a token lies inside one that is there;
   - deleting a selection leaves its two sides at the caret, by every key;
   - backspace can open only the projector immediately before the caret.
     Word Backspace starts at the left edge of the token, even from inside. */

let programs = [|
  "let abx = 1 in 22 + abx",
  "1 + 23 + 4",
  "case x end",
  "if x then y else z",
  "^^fold(tu) + 25",
  "^^fold(t)&&uv",
  "f(abc, \"st\")",
  "let a =",
  "f(α, # β # é)",
  "^^fold(t)",
  "let y = ^^fold(ab) in\n(y, 12)",
  "fun xy -> [xy, 10]",
  "module M = {let x = 1; let y = 2} in M.y",
  "module M : {let x : Int} = {let x = 2} in M.x",
|];

let inner_caret = (z: Zipper.t): option(int) =>
  switch (z.caret) {
  | Outer => None
  | Inner(n) => Some(n)
  };

/* Both ends must address their own token, including when the anchor
   is rounded for display and can reappear on the next Shift key. */
let caret_fault = (z: Zipper.t): option(string) => {
  let at = (name, caret: CaretBase.t, token) =>
    switch (caret, token) {
    | (Outer, _) => None
    | (Inner(n), Some(t)) when n >= 0 && n + 1 < Token.length(t) => None
    | (Inner(n), Some(t)) =>
      Some(Printf.sprintf("%s after character %d of `%s`", name, n + 1, t))
    | (Inner(_), None) => Some(name ++ " inside a token that is not there")
    };
  switch (at("caret", z.caret, Zipper.caret_token(z))) {
  | Some(_) as problem => problem
  | None =>
    let piece = Selection.anchor_piece(z.selection);
    at(
      "anchor",
      z.selection.anchor_caret,
      Option.bind(piece, ~f=Piece.token_of),
    );
  };
};

/* Without holes: the side of a space that a new one is on differs by the
   direction. */
let text = z => Test_RoundtripFuzz.print_g(Zipper.unselect_and_zip(z));

/* Printing a hole as nothing restores exactly the spaces the user typed. */
let source_text = seg =>
  Printer.of_segment(~holes="", ~concave_holes="", seg);

/* The visible source on the two sides of the selected pieces, including
   outer delimiters. Mark the gap before printing to keep owed spaces. */
let outside = (z: Zipper.t) => {
  let mark = Test_Editing.caret_char;
  let sel = [Piece.mk_secondary(Id.mk(), mark)];
  let marked = source_text(Relatives.zip(~sel, z.relatives));
  switch (Util.StringUtil.plain_split(marked, mark)) {
  | [before, after] => (before, after)
  | _ => QCheck.Test.fail_reportf("cannot locate the gap in %s", marked)
  };
};

/* A surviving part of a quoted token must still have both delimiters. */
let complete_quotes = ((left, right), (low, high), pieces) => {
  let delims = p =>
    Piece.token_of(p)
    |> Option.filter(~f=Token.is_string_or_comment)
    |> Option.map(~f=Token.delims);
  switch (pieces) {
  | [p] =>
    switch (low, high, delims(p)) {
    | (None, Some(_), Some((open_, _))) => (open_, right)
    | (Some(_), None, Some((_, close))) => (left, close)
    | _ => (left, right)
    }
  | [first, ...rest] => (
      switch (low, delims(first)) {
      | (Some(_), Some((_, close))) => left ++ close
      | _ => left
      },
      switch (high, delims(List.last_exn(rest))) {
      | (Some(_), Some((open_, _))) => open_ ++ right
      | _ => right
      },
    )
  | [] => QCheck.Test.fail_report("missing selection")
  };
};

/* Remove the copied characters from the source. Nothing else can disappear. */
let outside_selection = (z: Zipper.t) => {
  let (prefix, suffix) = outside(z);
  let pieces = z.selection.content;
  let whole = source_text(pieces);
  let offsets = Zipper.char_selection_offsets(z);
  let len = Option.value_map(fst(offsets), ~default=0, ~f=succ);
  let (left, rest) = Token.split_nth(whole, len);
  let copied = Zipper.trim_selected_text(z, whole);
  let (cut, right) = Token.split_nth(rest, Token.length(copied));
  if (!String.equal(cut, copied)) {
    QCheck.Test.fail_reportf("copied %s, range contains %s", copied, cut);
  };
  let (left, right) = complete_quotes((left, right), offsets, pieces);
  (prefix ++ left, right ++ suffix);
};

/* With an inner caret the right sibling includes the token's prefix. */
let sides_of_caret = (z: Zipper.t) => {
  let (prefix, suffix) = outside(z);
  let n = Option.value_map(inner_caret(z), ~default=0, ~f=succ);
  let (head, rest) = Token.split_nth(suffix, n);
  (prefix ++ head, rest);
};

/* After deletion the caret separates exactly the two surviving fragments. */
let deletion_fault = ((left, right), z: Zipper.t) => {
  let (actual, rest) = sides_of_caret(z);
  if (!Selection.is_empty(z.selection)) {
    Some("selection remains");
  } else if (String.equal(left, actual) && String.equal(right, rest)) {
    None;
  } else {
    Some(
      Printf.sprintf(
        "expected `%s¦%s`, got `%s¦%s`",
        left,
        right,
        actual,
        rest,
      ),
    );
  };
};

let deletions = [
  Action.Cut,
  ...Test_RoundtripFuzz.(deletions(Left) @ deletions(Right)),
];
/* With something selected, Cut and every deletion delete just that. */
let selection_deletions = [
  Action.Destruct(Line(Left)),
  Destruct(Line(Right)),
  ...deletions,
];
let caret_edits: list(Action.t) = [
  Unselect,
  Format(Pretty),
  Format(Spacing),
  Project(SetIndicated(Specific(Fold))),
  Probe(ToggleManual),
];

let after = (a, fault) => Action.show(a) ++ ": " ++ fault;

/* A move past the end, a projection or a format can be unavailable.
   Every deletion of a selection is required to finish. */
let run = (~required, z, a) =>
  switch (
    Test_Editing.perform_one(~settings=Test_RoundtripFuzz.settings, a, z)
  ) {
  | Ok(next) => Some((a, next))
  | Error(e) when required =>
    QCheck.Test.fail_report(after(a, Action.Failure.show(e)))
  | Error(_) => None
  };

/* Every successful action leaves a caret at an addressable position. */
let caret_faults = (z, results) =>
  Option.to_list(caret_fault(z))
  @ List.filter_map(
      results @ List.filter_map(caret_edits, ~f=run(~required=false, z)),
      ~f=((a, z)) =>
      Option.map(caret_fault(z), ~f=after(a))
    );

/* A selected range has the same complement for Cut and all eight deletions. */
let selection_faults = (z: Zipper.t, results) =>
  if (Selection.is_empty(z.selection)) {
    [];
  } else {
    let expected = outside_selection(z);
    List.filter_map(results, ~f=((a, z)) =>
      Option.map(deletion_fault(expected, z), ~f=after(a))
    );
  };

/* Word Backspace targets the piece before the token. A character key
   inside that token takes a character of the token itself. */
let opens_previous = (z: Zipper.t, key: Action.t) =>
  Selection.is_empty(z.selection)
  && (
    switch (key) {
    | Destruct(Local(Left, ByToken)) => true
    | Cut
    | Destruct(Local(Left, BySmart | ByChar)) =>
      Option.is_none(inner_caret(z))
    | _ => false
    }
  );

/* The preceding projector either stays or gives way to its contents.
   In the latter case check the entire source, including the current token. */
let projector_faults = (z: Zipper.t, results) => {
  let (left, right) = z.relatives.siblings;
  switch (Util.ListUtil.split_last_opt(left)) {
  | Some((pre, Projector({ id, syntax, _ }))) =>
    /* Only an empty selection can open the fold. An inner caret on
       selected text addresses a selected token, outside the suffix. */
    let opened = () =>
      sides_of_caret({
        ...z,
        relatives: {
          ...z.relatives,
          siblings: (pre @ Piece.unparenthesize(syntax), right),
        },
      });
    List.filter_map(
      results,
      ~f=((key, next)) => {
        let remains =
          Id.Map.mem(
            MakeTerm.from_zip_for_sem(next, ~root=Exp).projectors,
            id,
          );
        switch (opens_previous(z, key), remains) {
        | (true, true) => Some(after(key, "left the projector closed"))
        | (true, false) =>
          Option.map(deletion_fault(opened(), next), ~f=after(key))
        | (false, true) => None
        | (false, false) =>
          Some(after(key, "took the projector before the caret"))
        };
      },
    );
  | Some((_, Tile(_) | Grout(_) | Secondary(_)))
  | None => []
  };
};

/* Check each outcome once against the state before the key. */
let faults = (offered: Zipper.t): list(string) => {
  /* Deletion dismisses a suggestion before acting on the actual code.
     Send the key with the suggestion still present in the editor. */
  let z = Buffer.buffer_clear(offered);
  let selected = !Selection.is_empty(z.selection);
  let results =
    List.filter_map(
      selected ? selection_deletions : deletions,
      ~f=key => {
        let required =
          selected
          || (
            opens_previous(z, key)
              ? !List.is_empty(fst(z.relatives.siblings))
              : Option.is_some(inner_caret(z))
          );
        run(~required, offered, key);
      },
    );
  caret_faults(offered, results)
  @ selection_faults(z, results)
  @ projector_faults(z, results);
};

/* A random selection can shrink to nothing. In that case also select one
   character towards the interior, so every history tests a marked range. */
let select_one = (offered: Zipper.t) => {
  let z = Zipper.clear_unparsed_buffer(offered);
  let d =
    Option.is_some(Zipper.generalized_neighbor(Right, z))
      ? Util.Direction.Right : Left;
  let key = Action.Select(Resize(Local(d, ByChar)));
  let (_, next) = Option.value_exn(run(~required=true, offered, key));
  if (Selection.is_empty(Buffer.buffer_clear(next).selection)) {
    QCheck.Test.fail_reportf(
      "empty selection after %s in %s",
      Action.show(key),
      Test_Editing.printer(z),
    );
  };
  (key, next);
};

let law =
  QuickAndSlow.law(
    ~quick=3,
    ~count=1000,
    "every deletion leaves the unselected text on each side of the caret",
    QCheck.pair(
      Test_RoundtripFuzz.edits_of(programs),
      QCheck.int_bound(1000),
    ),
    (((start, _, _) as case, last)) => {
      let (actions, z) =
        Test_RoundtripFuzz.(
          edited(programs, ~edit=n => [wide_action_of(n)], case)
        );
      let select = Test_RoundtripFuzz.select_of(last);
      let check = (actions, z) =>
        switch (faults(z)) {
        | [] => ()
        | [fault, ..._] =>
          QCheck.Test.fail_reportf(
            "%s, after %s: %s in `%s`",
            programs[start],
            String.concat(~sep=", ", List.map(actions, ~f=Action.show)),
            fault,
            Test_Editing.printer(Zipper.clear_unparsed_buffer(z)),
          )
        };
      check(actions, z);
      let next = Test_RoundtripFuzz.apply(z, select);
      check(actions @ [select], next);
      let unmarked = z =>
        Selection.is_empty(Buffer.buffer_clear(z).selection);
      if (unmarked(next) && unmarked(z)) {
        let (one, marked) = select_one(next);
        check(actions @ [select, one], marked);
      };
      true;
    },
  );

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

/* Select All must reach the same end with the same pieces as a selection
   extended from the start, also from a selection across delimiters.
   Selection must preserve the holes, their spaces and projector contents. */
let all_is_walked = (offered: Zipper.t): bool => {
  let z = Buffer.buffer_clear(offered);
  let (_, all) =
    Option.value_exn(run(~required=true, offered, Select(All)));
  let walked = z |> Zipper.unselect |> Move.to_start |> Select.to_end;
  List.equal(Piece.identical, all.selection.content, walked.selection.content)
  && Zipper.equal(all, walked)
  && String.equal(
       source_text(all.selection.content),
       source_text(Zipper.zip(z)),
     );
};

/* Changing leading spaces preserves the selected character of a delimiter,
   including its end in the middle of an unfinished form. */
let indent_delimiter = () => {
  let apply = (z, a) => Option.value_exn(run(~required=true, z, a)) |> snd;
  let check = (source, keys, d) => {
    let z = List.fold(keys, ~init=CorpusUtil.typed_zipper(source), ~f=apply);
    let print = Test_Editing.printer;
    Alcotest.(check(bool))(
      "a partial selection",
      true,
      Zipper.has_char_selection(z),
    );
    let next = apply(z, Action.AdjustIndent(d, Always));
    Alcotest.(check(option(string)))(
      "both ends still have their token",
      None,
      caret_fault(next),
    );
    Alcotest.(check(string))(
      "same selected character",
      (Util.Direction.equal(d, Right) ? "  " : "") ++ print(z),
      print(next),
    );
    Alcotest.(check(bool))(
      "Select All starts afresh",
      true,
      all_is_walked(next),
    );
  };
  let start = [Action.Move(Start), Select(Resize(Local(Right, ByChar)))];
  let last = [
    Action.Select(Resize(Line(Right))),
    ApplyCompletion(All),
    Move(Local(Right, ByChar)),
    Select(Resize(Local(Left, ByChar))),
  ];
  check("let a =", last, Right);
  check("let a =", start, Left);
  check("if x then y else z", start, Right);
};

let select_all_law =
  QuickAndSlow.law(
    /* Computing statics for the real command adds a read. Keep the
       complete histories for full runs. */

      ~quick=3,
      ~count=1000,
      ~slow_cases=Test_RoundtripFuzz.edits_of(programs),
      "Select All covers the source and keeps every piece of a walked selection",
      Test_RoundtripFuzz.edits_of(~steps=3, programs),
      ((start, _, _) as case) => {
        let (actions, z) =
          Test_RoundtripFuzz.(
            edited(programs, ~edit=n => [wide_action_of(n)], case)
          );
        all_is_walked(z)
        || QCheck.Test.fail_reportf(
             "%s, after %s: `%s`",
             programs[start],
             String.concat(~sep=", ", List.map(actions, ~f=Action.show)),
             text(z),
           );
      },
    );

/* Wrapping a keyword leaves its other delimiters outside the wrapper.
   Each edit, including Select All, must still yield a term. */
let select_all_crossing = () => {
  let wrap = (keyword, rest, left, right) => {
    let z =
      Test_Editing.perform(
        CorpusUtil.typed_zipper(keyword ++ " " ++ rest),
        [
          Test_Editing.move_point(~col=String.length(keyword) + 1, ()),
          Action.Select(Resize(Local(Left, ByToken))),
          Select(Resize(Local(Left, ByToken))),
          Insert(left),
        ],
      );
    let whole = left ++ keyword ++ " " ++ right ++ rest;
    Alcotest.(check(string))("wrapped", whole, text(z));
    Alcotest.(check(bool))("as walked", true, all_is_walked(z));
    let selected = Test_Editing.perform(z, [Select(All)]);
    Alcotest.(check(string))("after Select All", whole, text(selected));
  };
  wrap("let", "y = 1 in y", "{", "}");
  wrap("let", "x = 0 in x", "(", ")");
  wrap("if", "x then 1 else 0", "[", "]");
  wrap("type", "t = Int in 0", "{", "}");
  wrap("module", "M = {} in 0", "(", ")");
};

/* A selection that already reaches the start, made by going left. */
let select_all_from_start = (): unit =>
  List.iter(
    ["fun x -> x¦", "1 + ¦23 + 4", "let abx = 1 in ¦22 + abx", "(1, 2)¦"],
    ~f=program => {
      let z = Test_Editing.perform(Zipper.init(), Test_Editing.mk(program));
      let whole = text(z);
      let z =
        Test_Editing.perform(z, [Select(Resize(Start)), Select(All)]);
      Alcotest.(check(string))(
        program,
        whole,
        Test_RoundtripFuzz.print_g(z.selection.content),
      );
    },
  );

/* Replacing the space before "in" gives i|in. Deleting the second i
   restores the delimiter and the hole before it. The caret stays at i|n. */
let delete_inside_joined_token = () => {
  let start =
    Option.value_exn(Parser.to_zipper(~root=Exp, "let abx = 1 in 22 + abx"));
  let moves = List.init(9, ~f=_ => Action.Move(Local(Left, ByToken)));
  let actions: list(Action.t) = [
    Destruct(Local(Right, ByToken)),
    Select(Resize(Local(Right, ByChar))),
    Insert("i"),
    Select(Resize(Local(Right, ByChar))),
    Destruct(Line(Left)),
  ];
  let z =
    List.fold(moves @ actions, ~init=start, ~f=Test_RoundtripFuzz.apply);
  Alcotest.(check(string))("program", "let abx = in 22 + abx", text(z));
  Alcotest.(check(option(string)))(
    "token",
    Some("in"),
    Zipper.caret_token(z),
  );
  Alcotest.(check(option(int)))(
    "between i and n",
    Some(0),
    inner_caret(z),
  );
};

/* The anchor is just before the closing #. Extending the selection of x
   to the left edge includes the opening # and leaves that anchor alone. */
let extend_inside_comment = () => {
  let z =
    Test_Editing.perform(
      Option.value_exn(Parser.to_zipper(~root=Exp, "x")),
      [
        Select(All),
        Insert("#"),
        Move(Local(Left, ByChar)),
        Select(Resize(Local(Left, ByChar))),
      ],
    );
  /* Extending to the start of the line also takes the leading hole. */
  let selected = (z: Zipper.t) =>
    Zipper.trim_selected_text(
      z,
      Test_RoundtripFuzz.print_g(z.selection.content),
    );
  Alcotest.(check(string))("selected character", "x", selected(z));
  List.iter(
    [
      Action.Select(Resize(Local(Left, ByToken))),
      Select(Resize(Line(Left))),
    ],
    ~f=action => {
      let z = Test_Editing.perform(z, [action]);
      Alcotest.(check(string))(Action.show(action), "#x", selected(z));
      Alcotest.(check(option(int)))(
        "at the left edge",
        None,
        inner_caret(z),
      );
    },
  );
};

/* Formatting a word leaves the selected characters alone, in either
   direction. The next edit must replace only those characters. */
let format_word = () =>
  List.iter(
    ["s§f¦1", "s¦f§1"],
    ~f=marked => {
      let z = Test_Editing.mk_zipper(marked);
      List.iter(
        [Action.Format(Pretty), Format(Spacing)],
        ~f=format => {
          let formatted = Test_Editing.perform(z, [format]);
          Alcotest.(check(string))(
            Action.show(format),
            marked,
            Test_Editing.printer(formatted),
          );
          let edited = Test_Editing.perform(formatted, [Insert("=")]);
          Alcotest.(check(string))("replace f", "s=1", text(edited));
        },
      );
    },
  );

/* Breaking a keyword keeps the caret between the surviving letters. */
let delete_in_keyword = () =>
  List.iter(
    [
      ("case x e¦nd", "ed"),
      ("if x t¦hen y else z", "ten"),
      ("if x then y e¦lse z", "ese"),
    ],
    ~f=((src, rest)) => {
      let before = Test_Editing.parse_with_caret(src);
      let z =
        Test_Editing.perform(
          before,
          [Select(Resize(Local(Right, ByChar)))],
        );
      Alcotest.(check(bool, src, true, !Selection.is_empty(z.selection)));
      List.iter(
        [
          Action.Destruct(Local(Left, ByChar)),
          Destruct(Local(Right, ByChar)),
        ],
        ~f=action => {
          let after = Test_Editing.perform(z, [action]);
          let name = src ++ " " ++ Action.show(action);
          Alcotest.(
            check(
              option(string),
              name,
              Some(rest),
              Zipper.caret_token(after),
            )
          );
          Alcotest.(check(option(int), name, Some(0), inner_caret(after)));
        },
      );
    },
  );

/* Both directions select the 2. All deletions must leave 1 + |3. */
let delete_marked_digit = () =>
  List.iter(
    ["1 + §2¦3", "1 + ¦2§3"],
    ~f=src => {
      let z = Test_Editing.parse_zipper(src);
      Alcotest.(check(bool, src, true, !Selection.is_empty(z.selection)));
      List.iter(
        selection_deletions,
        ~f=key => {
          let edited = Test_Editing.perform(z, [key]);
          Alcotest.(
            check(
              string,
              Action.show(key),
              "1 + ¦3",
              Test_Editing.printer(edited),
            )
          );
        },
      );
    },
  );

/* Removing a piece leaves the caret at the gap. Opening a fold instead
   preserves the position inside the following token. */
let word_backspace = () => {
  let back = Action.Destruct(Local(Left, ByToken));
  let check_key = (marked, expected) => {
    let before = Test_Editing.parse_with_caret(marked);
    Alcotest.(
      check(bool, marked, true, Option.is_some(inner_caret(before)))
    );
    let after = Test_Editing.perform(before, [back]);
    Alcotest.(
      check(option(string), marked ++ " caret", None, caret_fault(after))
    );
    Alcotest.(
      check(option(string), marked, None, deletion_fault(expected, after))
    );
  };
  check_key("x+a¦b", ("x", "ab"));
  check_key("^^fold(t)&¦&", ("t&", "&"));
  check_key("q+^^fold(t)&¦&u", ("q+t&", "&u"));
  check_key("let x = ^^fold(3)i¦n x", ("let x = 3i", "n x"));
  check_key("let x = ^^fold(34)i¦n x", ("let x = 34i", "n x"));
  check_key("if ^^fold(true)th¦en 1 else 2", ("if trueth", "en 1 else 2"));
  check_key("if 0 then ^^fold(42)el¦se 2", ("if 0 then 42el", "se 2"));
  let z = Test_Editing.parse_with_caret("^^fold(t)&¦&");
  List.iter([Action.ByChar, BySmart], ~f=chunk =>
    List.iter(
      [Util.Direction.Left, Right],
      ~f=d => {
        let key = Action.Destruct(Local(d, chunk));
        let moved = Test_Editing.perform(z, [key]);
        Alcotest.(
          check(
            string,
            Action.show(key),
            "^^fold(t)&",
            source_text(Zipper.zip(moved)),
          )
        );
      },
    )
  );
};

/* A suggestion is outside the program. Extending the selection must leave
   exactly the same editable range as if the suggestion had been dismissed. */
let select_over_hint = () => {
  let perform = Test_Editing.perform(~settings=Test_RoundtripFuzz.settings);
  let z = Test_Editing.parse_with_caret("ab¦");
  let offered = perform(z, [Buffer(Set(TyDi))]);
  Alcotest.(check(bool))(
    "TyDi offered a completion",
    true,
    !Selection.is_empty(offered.selection),
  );
  let mark: Action.t = Select(Resize(Local(Left, ByChar)));
  let edited = perform(offered, [mark, Insert("s")]);
  Alcotest.(check(string))("replace b", "as", text(edited));
};

/* A provisional suggestion can use the selection field but neither
   Select All nor a deletion should treat it as part of the program. */
let dismissal = (hint, source) => {
  let perform = Test_Editing.perform(~settings=Test_RoundtripFuzz.settings);
  let z = Test_Editing.parse_with_caret(source ++ "¦");
  let offered = perform(z, [Buffer(Set(hint))]);
  Alcotest.(check(bool))(
    "has an offer after " ++ source,
    true,
    Selection.is_buffer(offered.selection)
    && !Selection.is_empty(offered.selection),
  );
  Alcotest.(check(string))(
    "select the program",
    source,
    source_text(perform(offered, [Select(All)]).selection.content),
  );
  Alcotest.(check(bool))("same walked range", true, all_is_walked(offered));
  let back = Action.Destruct(Local(Left, ByChar));
  Alcotest.(check(string))(
    "Backspace acts on the source",
    String.drop_suffix(source, 1),
    source_text(Zipper.zip(perform(offered, [back]))),
  );
  Alcotest.(check(list(string)))(
    "delete with an offer",
    [],
    faults(offered),
  );
  /* Extending into a parsed suggestion can accept it one token at a
     time. Only a TyDi suggestion is always cleared on Shift+Left. */
  switch (hint) {
  | TyDi =>
    let mark = Action.Select(Resize(Local(Left, ByChar)));
    let marked = perform(offered, [mark]);
    let control = perform(z, [mark]);
    Alcotest.(check(bool))(
      "same marked character",
      true,
      Zipper.equal(control, marked),
    );
    let probe = Action.Probe(ToggleManual);
    let next = perform(marked, [probe]);
    Alcotest.(check(string))("probe keeps the code", source, text(next));
  | LLM(suffix) =>
    let accepted = perform(offered, [Buffer(Accept)]);
    Alcotest.(check(string))(
      "accepted suggestion joins the source",
      source ++ suffix,
      source_text(Zipper.zip(accepted)),
    );
    Alcotest.(check(bool))(
      "Select All after acceptance",
      true,
      all_is_walked(accepted),
    );
  };
};

/* Selecting part of a token to the right of a fold never opens the fold. */
let partial_after_fold = () => {
  let folded =
    Test_Editing.perform(
      CorpusUtil.typed_zipper("a"),
      [Insert("#"), Project(SetIndicated(Specific(Fold)))],
    );
  Alcotest.(check(string))("before", "^^fold(a)##", text(folded));
  let marked =
    Test_Editing.perform(folded, [Select(Resize(Local(Right, ByChar)))]);
  Alcotest.(check(option(int)))(
    "between the #s",
    Some(0),
    inner_caret(marked),
  );
  Alcotest.(check(string))(
    "selected",
    "#",
    Zipper.trim_selected_text(marked, source_text(marked.selection.content)),
  );
  Alcotest.(check(list(string)))("keep the fold", [], faults(marked));
};

/* With the caret inside the first and last word, Shift+Home stays put
   and Shift+End takes the whole word. #3693 owns changing both anchors. */
let line_endpoints = () =>
  List.iter(
    [
      ("a¦b", "§ab¦"),
      ("x+\na¦b\n+x", "x+\n§ab¦\n+x"),
      ("x\n#te¦xt#", "x\n§#text#¦"),
    ],
    ~f=((start, right)) => {
      let z = Test_Editing.parse_with_caret(start);
      let extend = d =>
        Test_Editing.perform(z, [Select(Resize(Line(d)))])
        |> Test_Editing.printer;
      Alcotest.(check(string))("Shift+Home " ++ start, start, extend(Left));
      Alcotest.(check(string))("Shift+End " ++ start, right, extend(Right));
    },
  );

let tests = (
  "Editing.Selections",
  [
    delete_suffix,
    Alcotest.test_case(
      "format a selected part of a word",
      `Quick,
      format_word,
    ),
    Alcotest.test_case(
      "Select All after selecting back to the start",
      `Quick,
      select_all_from_start,
    ),
    Alcotest.test_case(
      "Select All with a form that crosses another",
      `Quick,
      select_all_crossing,
    ),
    Alcotest.test_case(
      "delete inside a joined token (#3574)",
      `Quick,
      delete_inside_joined_token,
    ),
    Alcotest.test_case(
      "extend a character selection to the start of a comment (#3574)",
      `Quick,
      extend_inside_comment,
    ),
  ]
  @ law
  @ select_all_law
  @ [
    Alcotest.test_case(
      "Shift+Home and Shift+End inside a word (#3693)",
      `Quick,
      line_endpoints,
    ),
  ]
  @ [
    Alcotest.test_case(
      "partial selection after a fold",
      `Quick,
      partial_after_fold,
    ),
  ]
  @ [
    Alcotest.test_case(
      "indent a selection inside a delimiter",
      `Quick,
      indent_delimiter,
    ),
    Alcotest.test_case("select with a completion", `Quick, select_over_hint),
    Alcotest.test_case("dismiss a TyDi hint on ab", `Quick, () =>
      dismissal(TyDi, "ab")
    ),
    Alcotest.test_case("dismiss a TyDi hint on le", `Quick, () =>
      dismissal(TyDi, "le")
    ),
    Alcotest.test_case("dismiss a TyDi hint on in", `Quick, () =>
      dismissal(TyDi, "in")
    ),
    Alcotest.test_case("dismiss a parsed suggestion", `Quick, () =>
      dismissal(LLM("+ 2"), "1")
    ),
  ]
  @ [
    Alcotest.test_case(
      "word Backspace targets just the preceding piece",
      `Quick,
      word_backspace,
    ),
    Alcotest.test_case(
      "delete a selected digit in either direction",
      `Quick,
      delete_marked_digit,
    ),
    Alcotest.test_case(
      "delete a selected letter of a keyword",
      `Quick,
      delete_in_keyword,
    ),
    Alcotest.test_case(
      "format before an inner caret in a delimiter", `Quick, () =>
      List.iter(
        [
          ("test()e¦nd", "end"),
          ("let x = ()i¦n x", "in"),
          ("if ()t¦hen b else c", "then"),
        ],
        ~f=((marked, token)) => {
          let z = Test_Editing.mk_zipper(marked);
          List.iter(
            [Action.Format(Pretty), Format(Spacing)],
            ~f=format => {
              let after = Test_Editing.perform(z, [format]);
              Alcotest.(check(option(string)))(
                marked,
                Some(token),
                Zipper.caret_token(after),
              );
              Alcotest.(check(option(int)))(
                marked,
                Some(0),
                inner_caret(after),
              );
            },
          );
        },
      )
    ),
    Alcotest.test_case(
      "format a selection from a delimiter into a word", `Quick, () =>
      List.iter(
        ["f§(a¦b)", "§(a¦b, c)", "f¦(a§b, c)", "§[a¦b, c]"],
        ~f=marked => {
          let z = Test_Editing.mk_zipper(marked);
          List.iter(
            [Action.Format(Pretty), Format(Spacing), Format(Indent)],
            ~f=format =>
            Alcotest.(check(string))(
              Action.show(format),
              marked,
              Test_Editing.printer(Test_Editing.perform(z, [format])),
            )
          );
        },
      )
    ),
  ],
);
