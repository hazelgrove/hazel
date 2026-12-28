open Haz3lcore;

/* What holds after any edits, with projectors and selections among them:
   - a caret inside a token lies inside one that is there;
   - deleting a selection gives the same text by every key, as it deletes
     exactly the selection;
   - only backspace right after a projector takes it away. */

let programs = [|
  "let abx = 1 in 22 + abx",
  "1 + 23 + 4",
  "case x end",
  "if x then y else z",
  "^^fold(tu) + 25",
  "^^fold(t)&&uv",
  "f(abc, \"st\")",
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

let caret_fault = (z: Zipper.t): option(string) =>
  switch (inner_caret(z), Zipper.caret_token(z)) {
  | (None, _) => None
  | (Some(n), Some(token)) when n >= 0 && n + 1 < Token.length(token) =>
    None
  | (Some(n), Some(token)) =>
    Some(Printf.sprintf("caret after character %d of `%s`", n + 1, token))
  | (Some(_), None) => Some("caret inside a token that is not there")
  };

/* Without holes: the side of a space that a new one is on differs by the
   direction. */
let text = z => Test_RoundtripFuzz.print_g(Zipper.unselect_and_zip(z));

let deletions = [
  Action.Cut,
  ...Test_RoundtripFuzz.(deletions(Left) @ deletions(Right)),
];
/* With something selected, Cut and every deletion delete just that. */
let selection_deletions = [Action.Destruct(Line(Left)), ...deletions];
let caret_edits: list(Action.t) = [
  Unselect,
  Format(Pretty),
  Format(Spacing),
  Project(SetIndicated(Specific(Fold))),
  Probe(ToggleManual),
];

let faults = (z: Zipper.t): list(string) => {
  let selected = !Selection.is_empty(z.selection);
  let next = List.map(~f=a => (a, Test_RoundtripFuzz.apply(z, a)));
  let after = (a, fault) => Action.show(a) ++ ": " ++ fault;
  let caret_faults =
    List.filter_map(
      next(caret_edits @ (selected ? selection_deletions : deletions)),
      ~f=((a, z)) =>
      Option.map(caret_fault(z), ~f=after(a))
    );
  let selection_faults =
    if (selected) {
      let texts =
        List.map(next(selection_deletions), ~f=((a, z)) => (a, text(z)));
      let (_, expected) = List.hd_exn(texts);
      List.filter(texts, ~f=((_, t)) => !String.equal(t, expected))
      |> List.map(~f=((a, t)) =>
           after(a, Printf.sprintf("`%s`, not `%s`", t, expected))
         );
    } else {
      [];
    };
  /* Only a caret at the left edge can be immediately after a projector. */
  let keeps_projector: list(Action.t) =
    if (selected) {
      selection_deletions;
    } else if (Option.is_some(inner_caret(z))) {
      Test_RoundtripFuzz.(deletions(Left) @ deletions(Right));
    } else {
      Test_RoundtripFuzz.deletions(Right);
    };
  let projector_faults =
    switch (List.last(fst(z.relatives.siblings))) {
    | Some(Projector({ id, _ })) =>
      List.filter(next(keeps_projector), ~f=((_, z)) =>
        !Id.Map.mem(MakeTerm.from_zip_for_sem(z, ~root=Exp).projectors, id)
      )
      |> List.map(~f=((a, _)) => after(a, "takes the projector before"))
    | Some(Tile(_) | Grout(_) | Secondary(_))
    | None => []
    };
  Option.to_list(caret_fault(z))
  @ caret_faults
  @ selection_faults
  @ projector_faults;
};

let law =
  QuickAndSlow.law(
    ~quick=3,
    ~count=1000,
    "edits keep the caret in a token, and delete what is selected or next",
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
      let fail = (actions, fault) =>
        QCheck.Test.fail_reportf(
          "%s, after %s: %s in `%s`",
          programs[start],
          String.concat(~sep=", ", List.map(actions, ~f=Action.show)),
          fault,
          text(z),
        );
      switch (faults(z)) {
      | [fault, ..._] => fail(actions, fault)
      | [] =>
        switch (faults(Test_RoundtripFuzz.apply(z, select))) {
        | [fault, ..._] => fail(actions @ [select], fault)
        | [] => true
        }
      };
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
let all_is_walked = (z: Zipper.t): bool => {
  let all = Select.all(z);
  let walked = z |> Zipper.unselect |> Move.to_start |> Select.to_end;
  let without_content = (z: Zipper.t) => {
    ...z,
    selection: {
      ...z.selection,
      content: [],
    },
  };
  List.equal(Piece.identical, all.selection.content, walked.selection.content)
  && Zipper.equal(without_content(all), without_content(walked));
};

let select_all_law =
  QuickAndSlow.law(
    ~quick=4,
    ~count=1000,
    "Select All gives what extending from the start does",
    Test_RoundtripFuzz.edits_of(programs),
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

/* `{let }y = 1 in y`: the braces cut the `let` off from its `=` and `in`. Not
   by Test_Editing.perform, which makes the term: that fails for this program. */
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
  Alcotest.(check(bool))("as walked", true, all_is_walked(z));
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

/* Both deletion keys leave the caret between the surviving letters. */
let delete_in_keyword = () =>
  List.iter(
    [
      ("case x e¦nd", "ed"),
      ("if x t¦hen y else z", "ten"),
      ("if x then y e¦lse z", "ese"),
    ],
    ~f=((src, rest)) => {
      let z = Test_Editing.parse_with_caret(src);
      let z =
        Test_Editing.perform(z, [Select(Resize(Local(Right, ByChar)))]);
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

/* Backspace by word inside an operator must leave the preceding fold intact. */
let word_after_fold = () => {
  let z = Test_Editing.parse_with_caret("^^fold(t)&¦&");
  let projectors = z => MakeTerm.from_zip_for_sem(z, ~root=Exp).projectors;
  let id = List.hd_exn(Id.Map.keys(projectors(z)));
  Alcotest.(check(option(int), "inside &&", Some(0), inner_caret(z)));
  let after = Test_Editing.perform(z, [Destruct(Local(Left, ByToken))]);
  Alcotest.(
    check(bool, "keep the fold", true, Id.Map.mem(projectors(after), id))
  );
};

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
    ...law
       @ select_all_law
       @ [
         Alcotest.test_case(
           "word Backspace inside the token after a fold",
           `Quick,
           word_after_fold,
         ),
         Alcotest.test_case(
           "delete a selected letter of a keyword",
           `Quick,
           delete_in_keyword,
         ),
       ],
  ],
);
