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
  let outside = (edge, offset, keep, close) =>
    switch (Option.bind(edge(content), ~f=Piece.token_of), offset) {
    | (Some(tok), Some(i)) =>
      let chars = keep(Token.split_nth(tok, i + 1));
      Token.is_string_or_comment(tok)
        ? close(chars, Token.delims(tok)) : chars;
    | _ => ""
    };
  let shared = List.length(content) == 1;
  let head =
    outside(List.hd, left, fst, (s, (_, end_)) =>
      shared && Option.is_some(right) ? s : s ++ end_
    );
  let tail =
    outside(List.last, right, snd, (s, (start, _)) =>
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

/* A fault, on dev too: `Format(Spacing)` with the caret inside a token can
   leave that caret in the new space before the token, where Delete raises.
   The walk goes on with the caret beside the space. */
let caret_left_in_a_space =
  QuickAndSlow.aim("known fault: spacing left the caret inside a space");
let apply_with_caret = (z, a: Action.t) => {
  let after = Test_RoundtripFuzz.apply(z, a);
  switch (a) {
  | Format(Spacing)
      when caret_is_in_a_token(z) && !caret_is_in_a_token(after) =>
    QuickAndSlow.reach(caret_left_in_a_space);
    {
      ...after,
      caret: Outer,
    };
  | _ => after
  };
};

let faults = (z: Zipper.t) => {
  let selected = !Selection.is_empty(z.selection);
  let expected = selected ? Some(without_selection(z)) : None;
  let keys = selected ? selection_deletions : deletions;
  let check = a => {
    let after = Test_RoundtripFuzz.apply(z, a);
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
      edited(
        ~apply=apply_with_caret,
        programs,
        ~edit=n => [wide_action_of(n)],
        case,
      )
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
    ~quick=20,
    ~count=1000,
    ~aims=[completed_case, caret_left_in_a_space],
    "inner carets stay in tokens and deletions remove the selection, keeping literal delimiters",
    QCheck.pair(
      Test_RoundtripFuzz.edits_of(programs),
      QCheck.int_bound(1000),
    ),
    selection_edits,
  );

let tests = (
  "Editing.Selections",
  law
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
    /* From seed 18. Once this fails, the fault is repaired: turn both checks
       around and let the law use Test_RoundtripFuzz.apply again. */
    Alcotest.test_case(
      "known fault: spacing leaves the caret inside a space",
      `Quick,
      () => {
        let z =
          Test_Editing.parse_zipper("case x | 1=¦> 1 end")
          |> Test_Editing.perform(_, [Format(Spacing)]);
        Alcotest.(check(bool))(
          "caret in a token",
          false,
          caret_is_in_a_token(z),
        );
        Alcotest.check_raises(
          "Delete raises", Invalid_argument("Grapheme.remove_nth"), () =>
          Test_Editing.perform(z, [Destruct(Local(Right, ByChar))])
          |> ignore
        );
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
