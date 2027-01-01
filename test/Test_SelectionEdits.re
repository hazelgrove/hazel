open Haz3lcore;

let programs = [|
  "case x | 1 => 1 end",
  "if x then 1 else 2",
  "let abx = 1 in 22 + abx",
  "1 + 23 + 4",
  "let b = \"red\nblue\" in b",
  "^^fold(tu) + 25",
  "^^fold(t)&&uv",
  "f(abc, \"st\")",
  "x #abc# + #a #3#b\ny",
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
  ...Test_RoundtripFuzz.(deletions(Left) @ deletions(Right)),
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

/* The one exception: a deletion that completes a `case` (the last `d` of
   `endd`) indents the lines in it, as typing its `end` does. */
let indents_the_completed_case = (before, (expected, actual), after) => {
  let flush = Util.StringUtil.(replace(regexp("\n *"), _, "\n"));
  complete_cases(after) > complete_cases(before)
  && String.equal(flush(actual), flush(expected));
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
    } else if (Option.exists(preceding_projector(z, a), ~f=id =>
                 !projector_is_kept(id, after)
               )) {
      fault("projector_is_kept");
    } else {
      switch (Option.map(compare, ~f=f => f(after))) {
      | Some(t) when deletes_the_selection(t) => None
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
    ~quick=6,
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
    ...law,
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
