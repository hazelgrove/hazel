open Haz3lcore;

/* What holds after any edits, with projectors and selections among them:
   - a caret inside a token lies inside one that is there;
   - deleting a selection gives the same text by every key, as it deletes
     exactly the selection;
   - only backspace right after a projector takes it away.

   Known faults that this leaves out:
   - Deleting the middle of `end`, `then` or `else` leaves the caret in a token
     that is gone: no program here has `case` or `if`. */

let programs = [|
  "let abx = 1 in 22 + abx",
  "1 + 23 + 4",
  "^^fold(tu) + 25",
  "^^fold(t)&&uv",
  "f(abc, \"st\")",
  "let y = ^^fold(ab) in\n(y, 12)",
  "fun xy -> [xy, 10]",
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
let unselecting: list(Action.t) = [
  Unselect,
  Project(SetIndicated(Specific(Fold))),
  Probe(ToggleManual),
];

let faults = (z: Zipper.t): list(string) => {
  let selected = !Selection.is_empty(z.selection);
  let next = List.map(~f=a => (a, Test_RoundtripFuzz.apply(z, a)));
  let after = (a, fault) => Action.show(a) ++ ": " ++ fault;
  let caret_faults =
    List.filter_map(
      next(unselecting @ (selected ? selection_deletions : deletions)),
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
  /* Only backspace directly after the projector can remove it. */
  let keeps_projector: list(Action.t) =
    if (selected) {
      selection_deletions;
    } else {
      Option.is_some(inner_caret(z))
        ? deletions : Test_RoundtripFuzz.deletions(Right);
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
    ~quick=20,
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

let tests = (
  "Editing.Selections",
  [delete_suffix, ...law]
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
