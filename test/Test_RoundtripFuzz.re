open Haz3lcore;
open Language;

/* Editor-action fuzzer: random action sequences from Zipper.init sample
   the actual editor-reachable segment domain — the only generator that
   does. Typed and edit-derived states genuinely differ (rule tiles only
   form inside cases; deleted openers, standalone |/=> tokens, dangling
   boundary grout are edit-reachable only), so parser-canonical renders
   and whitespace perturbation (the P2 generators) under-sample the
   domain this suite exists to cover.

   Property, on the final state's visible segment: the canonical-
   completion roundtrip is the identity — completed segment is deeply
   complete, and print∘parse recovers the visible segment (text with
   grout hidden, plus the strict Segment.equiv_mod_grout quotient:
   tile ids, labels, molds, shards, secondary).

   Failed or inapplicable actions are skipped: fuzzing explores the
   action space, not the success space. */

let settings = CoreSettings.on;

let apply = (z: Zipper.t, a: Action.t): Zipper.t =>
  switch (Test_Editing.perform_one(~settings, a, z)) {
  | Ok(z) => z
  | Error(_) => z
  | exception _ => z
  };

let apply_all_exn = (name: string, actions: list(Action.t)): Zipper.t =>
  List.foldi(actions, ~init=Zipper.init(), ~f=(i, z, a) =>
    switch (Test_Editing.perform_one(~settings, a, z)) {
    | Ok(z) => z
    | Error(err) =>
      Alcotest.failf(
        "%s: setup action %d (%s) failed: %s",
        name,
        i,
        Action.show(a),
        Action.Failure.show(err),
      )
    }
  );

/* Character alphabet: enough to glom keywords (let/in/fun/case/end),
   operators (incl. unknown-op fodder), delimiters, holes, literals.
   No ^ (projectors) or drv keywords: declared property-domain
   exclusions. */
let chars = [|
  "l",
  "e",
  "t",
  "i",
  "n",
  "f",
  "u",
  "c",
  "a",
  "s",
  "d",
  "x",
  "y",
  "1",
  "2",
  "+",
  "*",
  "=",
  ">",
  "|",
  "-",
  ",",
  "(",
  ")",
  "[",
  "]",
  "\"",
  ":",
  "?",
|];

let action_of = (n: int): Action.t => {
  let n = n land 0x3fffffff;
  switch (n mod 10) {
  | 0
  | 1
  | 2
  | 3
  | 4 => Insert(chars[n / 10 mod Array.length(chars)])
  | 5 => Insert(" ")
  | 6 => Insert("\n")
  | 7 => Move(Local(Left, ByChar))
  | 8 => Move(Local(Right, ByChar))
  | _ => Destruct(Local(Left, ByChar))
  };
};

let select_of = (k: int): Action.t => {
  let d: Util.Direction.t = k mod 2 == 0 ? Left : Right;
  switch (k / 2 mod 5) {
  | 0 => Select(All)
  | 1 => Select(Resize(Local(d, ByToken)))
  | 2 => Select(Resize(Line(d)))
  /* often, as this one ends inside tokens */
  | _ => Select(Resize(Local(d, ByChar)))
  };
};
let deletions = (d: Util.Direction.t): list(Action.t) =>
  List.map([Action.ByChar, ByToken, BySmart], ~f=chunk =>
    Action.Destruct(Local(d, chunk))
  );
/* action_of's edits, and selecting, unselecting, deleting both ways and by
   word, projecting and probing: for laws whose domain includes projectors. */
let wide_action_of = (n: int): Action.t => {
  let k = n / 10;
  switch (n mod 10) {
  | 5 => select_of(k)
  | 6 =>
    List.nth_exn(
      [
        Action.Insert("("),
        Insert("["),
        Insert("{"),
        Insert("x"),
        Insert("="),
      ],
      k mod 5,
    )
  | 7 =>
    List.nth_exn(
      [
        Action.Put_down,
        ApplyCompletion(Next),
        Paste("1"),
        Paste("^^probe()"),
        Probe(ToggleManual),
        Probe(RemoveAll),
      ],
      k mod 6,
    )
  | 8 =>
    List.nth_exn(
      [
        Action.Format(Indent),
        Format(Spacing),
        Format(Pretty),
        AdjustIndent(Right, Always),
        AdjustIndent(Left, Always),
        ToggleLineComment,
      ],
      k mod 6,
    )
  | 0 => select_of(k)
  | 1 =>
    switch (k mod 6) {
    | 0 => Project(SetIndicated(Specific(Fold)))
    | 1 => Project(SetIndicated(Specific(TextArea)))
    | 2 => Project(RemoveIndicated)
    | 3 => Probe(ToggleManual)
    | 4 => Probe(ToggleAuto)
    | _ => Move(Local(k / 6 mod 2 == 0 ? Left : Right, ByToken))
    }
  | 2 =>
    let edits = [
      Action.Unselect,
      Cut,
      ...deletions(Left) @ deletions(Right),
    ];
    List.nth_exn(edits, k mod List.length(edits));
  | _ => action_of(k)
  };
};

/* Edits of one of these programs: which, how many tokens from its end the
   caret starts, and what each edit is drawn from. */
let edits_of = (programs: array(string)) =>
  QCheck.(
    triple(
      int_bound(Array.length(programs) - 1),
      int_bound(24),
      list_size(Gen.int_range(1, 8), int_bound(1000000)),
    )
  );
let edited =
    (programs, ~edit: int => list(Action.t), (start, left, ns))
    : (list(Action.t), Zipper.t) => {
  let actions =
    List.init(left, ~f=_ => Action.Move(Local(Left, ByToken)))
    @ List.concat_map(ns, ~f=edit);
  let z = Option.value_exn(Parser.to_zipper(~root=Exp, programs[start]));
  (actions, List.fold_left(~f=apply, ~init=z, actions));
};

/* The text without the spaces that holes owe (Grout.spaces). Those are what the
   user typed where a hole stands now, for the editor to give back when the hole
   goes: no part of the program, so a term has none, nor its print. */
let print_g = (seg: Segment.t): string =>
  Segment.without_owed_spaces(seg)
  |> Printer.of_segment(~holes="", ~concave_holes="", ~refractors=[]);

/* An edit state as the semantic parse reads it: completed, and which of its
   tiles were unfinished */
let complete = (seg: Segment.t) => {
  let result = CanonicalCompletion.for_make_term(seg);
  (
    CanonicalCompletion.masks_of_records(result.shard_records),
    result.completed_seg,
  );
};

let roundtrips = (seg: Segment.t): bool => {
  let (masks, completed) = complete(seg);
  let term = MakeTerm.go_impl(~masks, completed).term;
  let seg2 = Test_ExpToSegment.exp_to_segment_roundtrip(term);
  let ok =
    Segment.deep_tile_complete(completed)
    && String.equal(print_g(seg), print_g(seg2))
    && Segment.equiv_mod_grout(~mold_sorts=false, seg, seg2);
  if (!ok) {
    /* surface the state for shrinking/debugging */
    let show = s =>
      "\""
      ++ String.escaped(Printer.of_segment(~holes="?", ~refractors=[], s))
      ++ "\"";
    let why =
      (Segment.deep_tile_complete(completed) ? "" : " INCOMPLETE")
      ++ (String.equal(print_g(seg), print_g(seg2)) ? "" : " TEXT")
      ++ (
        Segment.equiv_mod_grout(~mold_sorts=false, seg, seg2) ? "" : " EQUIV"
      );
    print_endline(
      "FUZZ FAIL [" ++ why ++ " ]: " ++ show(seg) ++ " -> " ++ show(seg2),
    );
  };
  ok;
};

/* Programs with labels */
let label_programs = [|
  "(a=1, b=2)",
  "e.a",
  "f(a=x).b",
  "a=1",
  "let t : T.a = ? in t",
  "let (a=x, b=y) : (a=Int, b=T) = e in x",
  "case x | (a=y) => y | A => 1 end",
  "{ let a = 1; .b }",
  "let t : { let a : (b=Int); type T = (c=Int) } = ? in t",
  "type T = (a=Int) in module M = { let (b=x) = ? } in ?",
|];
/* Those that make or unmake a label come often. */
let label_chars =
  Array.of_list(
    List.concat_map(["=", ".", "(", ")"], ~f=c => [c, c, c])
    @ ["a", "b", "[", "]", "{", "}", ",", "+", ":", "?", "_", "|", ">", ";"],
  );
/* Edits for [edited]: text is typed and deleted around the caret, and parts are
   selected and wrapped. */
let label_edit = (n: int): list(Action.t) => {
  let k = n / 14;
  let d: Util.Direction.t = k mod 2 == 0 ? Left : Right;
  switch (n mod 14) {
  | 0
  | 1
  | 2
  | 3 => [Insert(label_chars[k mod Array.length(label_chars)])]
  | 4 => [Insert(" ")]
  | 5
  | 6 => [Move(Local(d, ByToken))]
  | 7 => [Move(Local(d, ByChar))]
  | 8 => [Select(Resize(Local(d, ByToken)))]
  | 9
  | 10
  | 11
  | 12 =>
    let opener = List.nth_exn(["(", "{", "["], k / 2 mod 3);
    [Select(Resize(Local(d, ByToken))), Insert(opener)];
  | _ => [Destruct(Local(d, ByChar))]
  };
};

let show_actions = actions =>
  String.concat(~sep=", ", List.map(actions, ~f=Action.show));

let fuzz_labels =
  QCheck.Test.make(
    ~name="editor-action fuzz: a tile molded as a label is read as one",
    ~count=800,
    edits_of(label_programs),
    ((start, _, _) as case) => {
      let (actions, final) = edited(label_programs, ~edit=label_edit, case);
      /* After an unmatched closing delimiter the zipper takes a parent's sort
         from what is before it, and a program molded as a whole does not:
         `1 : ?)(e.b)` is a call there. */
      let has_unmatched_closer =
        EditingPrelude.find_tiles(
          t => !List.mem(t.shards, 0, ~equal=Int.equal),
          Zipper.zip(final),
        )
        |> (closers => !List.is_empty(closers));
      switch (
        has_unmatched_closer ? [] : EditingPrelude.misread_label_tiles(final)
      ) {
      | [] => true
      | tiles =>
        QCheck.Test.fail_reportf(
          "%s, after %s: `%s` has %s",
          label_programs[start],
          show_actions(actions),
          EditingPrelude.print_seg(Zipper.zip(final)),
          String.concat(~sep="; ", tiles),
        )
      };
    },
  );

let fuzz_roundtrip =
  QCheck.Test.make(
    ~name="editor-action fuzz: completion roundtrip on reachable states",
    ~count=40,
    QCheck.(list_size(Gen.int_range(10, 60), int_bound(1000000))),
    ns => {
      let z =
        List.fold_left(
          ~f=(z, n) => apply(z, action_of(n)),
          ~init=Zipper.init(),
          ns,
        );
      let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
      roundtrips(seg);
    },
  );

/* Repro helper: rebuild an edit-derived state from typed text (for
   promoting shrunk fuzz counterexamples to targeted tests). For
   counterexamples that need moves/destructs, fold action_of over the
   shrunk int list instead. */
let type_string = (name: string, s: string): Zipper.t =>
  s
  |> String.to_list
  |> List.map(~f=c => Action.Insert(String.make(1, c)))
  |> apply_all_exn(name);

/* The property runs un-gated; suite runs are seeded (run_node.sh
   defaults QCHECK_SEED) so only explicit seed sweeps hunt new
   counterexamples. A failure is a FINDING — shrink it (the reported
   int list decodes via action_of), fix or file it, promote the shrunk
   case to a regression below. KNOWN OPEN FAMILIES (rare, from random
   sweeps 2026-07-03):
   - adjacent operator tokens where one is `:`-like drop one token
     (`ce:(?+:u ...)` -> `ce:(? u ...)`): two ops in one Bin middle
     share a single lexeme slot.
   - an EQUIV-only case with identical display (`s  s  ld: [l ...`) —
     piece-level diff needed to attribute. */

/* Edit-derived regression cases (typed via the action harness, so they
   exercise editor molding/glomming, not parser-canonical states). These
   run unconditionally, unlike the gated property. */
let typed_case = (name, str) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let seg =
        Zipper.unselect_and_zip(~erase_buffer=true, type_string(name, str));
      Alcotest.(check(bool))(name, true, roundtrips(seg));
    },
  );

let typed_regressions = (
  "Round-Trip: Edit-Derived",
  [
    typed_case("adjacent op run after ascription", "?: ?+=>+f"),
    typed_case("a hole that owes a space", "1 x"),
    typed_case("adjacent op run infix", "1 +=>+ 2"),
    typed_case("adjacent op run stars", "1 ***** 2"),
    typed_case("stranded prefix minus on typ side", ": -"),
    typed_case("keyword prefix in op position", "?]l"),
    typed_case("singleton labeled list element", "=]"),
    typed_case("infix op left of a lone =", "?+?=?"),
    typed_case("orphan closer left of a lone =", "?]=?"),
    typed_case("unit in list", "[()"),
    typed_case("cross-sort list closer at typ", "?:?]"),
    typed_case("typ-side postfix parens", "?:1("),
    /* From fuzz seed 4: it was printed with a second `(` */
    typed_case("unclosed argument in a sum", "type t = + A(b"),
    typed_case("line-initial prefix minus", "(\n\n-?"),
    /* From fuzz seeds 108, 110 and 116: a hole's pieces after a `:` */
    typed_case("stranded paren and operator at typ", ":? ?(>"),
    typed_case("stranded bar in a list at typ", ":[|l["),
    /* From fuzz seed 331. In an expression the arrow has no form. */
    typed_case("arrow between types beside an operator", ":(>->"),
    typed_case("arrow between expressions", "1 -> 2"),
    typed_case("unit applied at typ", ":1()l"),
    typed_case("typ-side incomplete paren", "?:?("),
    typed_case("orphan closer under incomplete parens", "(?\n(]"),
    typed_case("prefix witness: i completes to in", "let x = 1 i 2"),
    typed_case("prefix witness: e completes to else", "if true then 1 e 2"),
    /* An expression where a type or pattern belongs is kept whole inside a
       hole; the spaces around it must be recorded once, not on both (#3354) */
    typed_case("projected string at typ", "1 : ^^text(\"a\")"),
    typed_case("projected number at typ, spaced", "1 : [ ^^fold(2) ]"),
    typed_case("projected sum at pat", "fun ^^fold(1 + 2) -> 3"),
    typed_case("if at typ", "1 : if a then b else c"),
    typed_case("case at typ", "1 : case x | y => z end"),
    typed_case("if at pat", "fun if a then b else c -> 1"),
    typed_case(
      "a list of three type parameters that is a hole",
      "typfun (B w(x, ?, y)) -> z",
    ),
    typed_case(
      "rules in the pattern of a rule",
      "case 1 | _ | _ => m => 1 end",
    ),
  ],
);

/* Action sequences for shrunk counterexamples that pure typing cannot
   reproduce. */
let actions_case = (name, actions: list(Action.t)) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let z = apply_all_exn(name, actions);
      let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
      Alcotest.(check(bool))(name, true, roundtrips(seg));
    },
  );

/* The same, from the int list the fuzzer reports. */
let replay_case = (name, ns) =>
  actions_case(name, List.map(~f=action_of, ns));

/* A missing delimiter implies a hole, which is not printed; the whitespace
   and comments the user typed beside it are. The caret first steps past the
   empty program's hole, so the text lands between that hole and the closer. */
let beside_implied_hole = (name, text) =>
  actions_case(
    name,
    [
      Move(Local(Right, ByChar)),
      ...String.to_list(text)
         |> List.map(~f=c => Action.Insert(String.make(1, c))),
    ],
  );

/* A text whose characters are typed in the order given by their places in it,
   for what depends on the order. */
let in_order_case = (name, text, order) =>
  actions_case(
    name,
    List.folding_map(
      order,
      ~init=([], 0),
      ~f=((typed, caret), i) => {
        let place = List.count(typed, ~f=j => j < i);
        let d: Util.Direction.t = place < caret ? Left : Right;
        let moves =
          List.init(Int.abs(place - caret), ~f=_ =>
            Action.Move(Local(d, ByChar))
          );
        (
          ([i, ...typed], place + 1),
          moves @ [Action.Insert(String.make(1, text.[i]))],
        );
      },
    )
    |> List.concat,
  );

/* Typing `inserted` in the middle, between `before` and `after`, holds the
   same segment as reading the text it makes. What follows a delimiter the
   insertion completes is remolded, also outside the tile the caret is in. */
/* Deleting the parens makes both `in`s delimiters at once, with a hole between
   them, and what follows is typed without raising. */
let hole_between_delimiters =
  Alcotest.test_case(
    "a hole between two operands that become delimiters",
    `Quick,
    () => {
      let type_ = (s, z) =>
        String.to_list(s)
        |> List.fold_left(
             ~f=(z, c) => apply(z, Insert(String.make(1, c))),
             ~init=z,
           );
      let times = (n, a, z) =>
        List.fold_left(
          ~f=(z, _) => apply(z, a),
          ~init=z,
          List.range(0, n),
        );
      let left = n => times(n, Action.Move(Local(Left, ByChar)));
      let delete = times(1, Action.Destruct(Local(Left, ByChar)));
      /* The caret also stops at each hole. */
      let z =
        type_string("a hole in an operand", "of_alfa_exp  (1 in in 2) end")
        |> left(String.length("(1 in in 2) end") + 1)
        |> type_("let x = let y =")
        |> times(1, Action.Move(End))
        |> left(String.length(" end"))
        |> delete
        |> left(String.length("1 in in 2") + 1)
        |> delete
        |> times(1, Action.Move(End))
        |> type_(" ");
      Alcotest.(check(string))(
        "an operand's hole, and the last space typed",
        "of_alfa_exp  let x = let y =1 in? in 2 end ",
        Printer.of_segment(
          ~holes="?",
          ~concave_holes="~",
          ~refractors=[],
          Zipper.unselect_and_zip(~erase_buffer=true, z),
        ),
      );
    },
  );

/* Deleting the first of two like letters at the start of a keyword makes the
   form again, beside the caret. */
/* Once raised in Tile.reassemble: pieces of two forms had one id. */
let deleted_in_an_unfinished_form =
  Alcotest.test_case(
    "a letter deleted in an unfinished form that holds another",
    `Quick,
    () => {
      let text = "hint of_alfa_pat x end test a end";
      let z =
        List.range(0, String.length(text) - 9)
        |> List.fold_left(
             ~f=(z, _) => apply(z, Move(Local(Left, ByChar))),
             ~init=type_string(text, text),
           )
        |> apply(_, Destruct(Local(Left, ByChar)));
      Alcotest.(check(string))(
        "text",
        "hint of_lfa_pat x end test a end",
        print_g(Zipper.unselect_and_zip(~erase_buffer=true, z)),
      );
    },
  );

/* One edit that turns the shapes on both sides of a hole turns the hole. */
let hole_turned =
  Alcotest.test_case(
    "a hole whose two sides turn",
    `Quick,
    () => {
      let hole = (shape): Segment.t => [
        Grout(Grout.mk(~id=Id.invalid, shape)),
      ];
      let concave = Nib.Shape.concave();
      Alcotest.(check(EditingPrelude.segment))(
        "an operator's, between two operators",
        hole(Convex),
        Segment.regrout((concave, concave), hole(Concave)),
      );
    },
  );

let replay_regressions = (
  "Round-Trip: Edit-Derived Replays",
  [
    /* From fuzz seeds 1, 19 and 7, and one of CI's: operators beside the holes
       of a type were lost */
    typed_case("| between the pieces of a type", "type t = l e?|? in 1"),
    in_order_case("| after a type's hole", ": |ll=]", [2, 0, 1, 6, 5, 3, 4]),
    in_order_case(
      "two operators in a type's parentheses",
      ":(+*l [",
      [2, 0, 1, 6, 5, 3, 4],
    ),
    in_order_case(
      ", and + after a : in a type's parentheses",
      ":(| :+,l",
      [4, 5, 7, 6, 0, 2, 1, 3],
    ),
    replay_case("glom () over stray grout", [637940, 260237, 440440, 0]),
    replay_case("nested orphan closers", [637940, 260237, 440490, 242670]),
    replay_case(
      "parens-vs-ap mold drift",
      [661140, 29276, 402716, 596180, 0],
    ),
    replay_case(
      "orphan ] between : and *",
      [65520, 12340, 726577, 750450, 84640],
    ),
    replay_case(
      "crossed synthesized delimiters",
      [991440, 65530, 6, 750450, 84640],
    ),
    beside_implied_hole("space before an orphan closer", " )"),
    beside_implied_hole("line before an orphan closer", "\n]"),
    beside_implied_hole("comment before an orphan closer", "# c #\n)"),
    replay_case(
      "prefix witness right after an orphan closer",
      [20610, 432277, 412340, 177, 0, 34830, 91097, 15, 245648, 17160],
    ),
    /* From fuzz seeds 123 and 208 */
    replay_case(
      "> typed into a type's brackets",
      [655090, 12720, 557837, 107540, 115310],
    ),
    replay_case(
      "* typed into a type's brackets",
      [128430, 607117, 4040, 0, 0, 0, 14450, 1320],
    ),
    deleted_in_an_unfinished_form,
    hole_between_delimiters,
    hole_turned,
    replay_case(
      "complete non-ctor post-parens at typ",
      [850550, 320, 390390],
    ),
    /* #3354, shrunk to [520530, 55585, 710760, 0, 0, 1896, 0, 618769]. The
       newline turns the string into a text projector, leaving
       `?: ^^text("ll\n")`: a string where the type belongs. */
    actions_case(
      "newline in a string at typ",
      [
        Insert(":"),
        Insert(" "),
        Insert("\""),
        Insert("l"),
        Insert("l"),
        Insert("\n"),
        Insert("l"),
        Destruct(Local(Left, ByChar)),
      ],
    ),
    /* The other way around: deleting the `:` leaves a projected type, with
       spaces around it, where an expression belongs. */
    actions_case(
      "projected type at exp",
      List.map(
        ~f=c => Action.Insert(String.make(1, c)),
        String.to_list(": ^^fold(Int -> Int) "),
      )
      @ [
        /* past the space, the projector and the other space */
        Move(Local(Left, ByChar)),
        Move(Local(Left, ByChar)),
        Move(Local(Left, ByChar)),
        Destruct(Local(Left, ByChar)),
      ],
    ),
    actions_case(
      "a space that a hole owes, in a completion without the hole",
      [
        Insert(":"),
        Insert("-"),
        Move(Local(Left, ByChar)),
        Insert("("),
        Insert("*"),
        Insert(" "),
      ],
    ),
  ],
);

/* A program written with its delimiters complete, where any operator may stand
   between any two operands and an operand may follow another with nothing
   between: what the reader makes holes of. */
module Written = {
  type node =
    | Token(string)
    /* the delimiters, with a run of nodes after each but the last */
    | Form(list(string), list(list(node)));

  let rec text = (nodes: list(node)): string =>
    nodes
    |> List.map(~f=node =>
         switch (node) {
         | Token(s) => s
         | Form(delims, children) =>
           let rec go = (delims, children) =>
             switch (delims, children) {
             | ([d, ...delims], [c, ...children]) => [
                 d,
                 text(c),
                 ...go(delims, children),
               ]
             | (delims, []) => delims
             | ([], [_, ..._]) => []
             };
           String.concat(~sep=" ", go(delims, children));
         }
       )
    |> String.concat(~sep=" ");

  /* Left out: `.` and `...`, whose left operand Menhir needs parentheses
     around, which after a hole read as a call. */
  let operators = [|
    "-",
    "+",
    "*",
    "**",
    "::",
    "@",
    "->",
    "=",
    ">",
    "==",
    "&&",
    ",",
    ";",
    ":",
    "|>",
    "|",
    "!:",
    "!!!",
  |];

  let atoms = (sort: Sort.t) =>
    switch (sort) {
    | Pat => [|"x", "_", "1", "?", "A"|]
    | Typ => [|"Int", "a", "?", "a.b"|]
    | TPat => [|"t", "u"|]
    /* the generator asks for these four sorts only */
    | _ => [|"x", "1", "2.5", "?", "A", "x.a", "x.`a b`"|]
    };

  /* Forms that end with a delimiter, and those that go on with an operand. */
  let closed = (sort: Sort.t): array((list(string), list(Sort.t))) =>
    switch (sort) {
    | Pat => [|(["(", ")"], [Pat]), (["A (", ")"], [Pat])|]
    | Typ => [|
        (["(", ")"], [Typ]),
        (["[", "]"], [Typ]),
        (["A(", ")"], [Typ]),
        (["( + A(", ") + a )"], [Typ]),
      |]
    | TPat => [|(["(", ")"], [TPat])|]
    /* as above */
    | _ => [|
        (["(", ")"], [Exp]),
        (["[", "]"], [Exp]),
        (["f (", ")"], [Exp]),
        (["f @<", ">"], [Typ]),
        (["test", "end"], [Exp]),
        (["case", "|", "=>", "end"], [Exp, Pat, Exp]),
        /* Two terms side by side are two items here, and print with a `;`. */
        (
          ["{ let (", ") = (", ") ; type", "= (", ") ; x }"],
          [Pat, Exp, TPat, Typ],
        ),
      |]
    };
  /* A tuple or an argument with labels: a name, one in quotes, none, and one
     still to be written. */
  let labeled = (sort: Sort.t): array((list(string), list(Sort.t))) => {
    let after = opened => [|
      ([opened ++ " a =", ")"], [sort]),
      ([opened ++ " `a b` =", ", b =", ")"], [sort, sort]),
      ([opened, ", _ =", ", ? =", ")"], [sort, sort, sort]),
    |];
    switch (sort) {
    | Pat => Array.append(after("("), after("A ("))
    | Typ =>
      Array.append(after("("), [|(["( + A( a =", ") + a )"], [Typ])|])
    /* the others with labels are expressions */
    | _ =>
      Array.concat([
        after("("),
        after("f ("),
        [|(["[ a =", ", b =", "]"], [Exp, Exp])|],
      ])
    };
  };
  let prefix = (sort: Sort.t): array((list(string), list(Sort.t))) =>
    switch (sort) {
    /* a rule outside of a `case` */
    | Pat => [|(["-"], []), (["_ |", "=>"], [Pat])|]
    | Typ => [|(["poly", "->"], [TPat]), (["rec", "->"], [TPat])|]
    /* as above */
    | _ => [|
        (["-"], []),
        (["!"], []),
        (["fun", "->"], [Pat]),
        (["typfun", "->"], [TPat]),
        (["let", "=", "in"], [Pat, Exp]),
        (["type", "=", "in"], [TPat, Typ]),
        (["module M =", "in"], [Exp]),
        (["if", "then", "else"], [Exp, Exp]),
      |]
    };

  /* Draw the boundary as well as the operands: arbitrary combinations
     seldom put a stray piece at the end of a type or module item. */
  let boundary = {
    open QCheck.Gen;
    let* name = oneof_list(["x", "y", "z"]);
    let* op = oneof_list(["!!!", "!:", "@@@"]);
    let+ words =
      oneof_list([
        ["1", op, "-2"],
        [name ++ ".a", op, "-1"],
        ["fun", name, ":", "a", "==", "x", "->", name],
        [name, ":a", "b(c)", op, "1"],
        [name, ":a", "()", "+", "1"],
        ["fun", name, op, "-2", "->", name],
        ["{", "type", "t", "=", "(a", name ++ ")", "}"],
        ["{", "let", name, "=", "(x", "y)", ";", "1", "}"],
        ["1", ":", "(a", ">", name, "->", "c)"],
        ["type", "t", "=", "?", "**", "Int", "+", "a", "in", name],
      ]);
    List.map(words, ~f=t => Token(t));
  };
  let gen: QCheck.Gen.t(list(node)) = {
    open QCheck.Gen;
    let rec run = (sort: Sort.t, depth) => {
      let* n = int_range(1, max(1, 5 - 2 * depth));
      let* first = operand(sort, depth);
      let+ rest = rest(sort, depth, n - 1);
      first @ rest;
    }
    and rest = (sort, depth, n) =>
      if (n <= 0) {
        return([]);
      } else {
        let operators =
          switch (sort) {
          /* An `=` ends a binder. */
          | TPat => Array.filter(operators, ~f=op => !String.equal(op, "="))
          | _ => operators
          };
        let* operator =
          oneof_weighted([
            (3, map(Option.some, oneof_array(operators))),
            (2, return(None)),
          ]);
        let* next =
          switch (operator, sort) {
          | (Some(":"), Exp | Pat) => operand(Typ, depth)
          /* any other operator, or none, has another operand of the sort */
          | _ => operand(sort, depth)
          };
        let+ rest = rest(sort, depth, n - 1);
        List.map(Option.to_list(operator), ~f=o => Token(o)) @ next @ rest;
      }
    and operand = (sort, depth) => {
      let atom = map(s => [Token(s)], oneof_array(atoms(sort)));
      let form = ((delims, sorts)) =>
        map(
          children => Form(delims, children),
          flatten_list(List.map(sorts, ~f=sort => run(sort, depth + 1))),
        );
      let closed = map(f => [f], oneof_array(closed(sort)) >>= form);
      let labeled = map(f => [f], oneof_array(labeled(sort)) >>= form);
      let prefixed = {
        let* f = oneof_array(prefix(sort)) >>= form;
        let+ operand = run(sort, depth + 1);
        [f, ...operand];
      };
      switch (sort) {
      | _ when depth >= 3 => atom
      | TPat => oneof_weighted([(3, atom), (1, closed)])
      /* the others have prefix forms */
      | _ =>
        oneof_weighted([
          (3, atom),
          (1, closed),
          (1, labeled),
          (1, prefixed),
        ])
      };
    };
    oneof_weighted([(3, run(Exp, 0)), (2, boundary)]);
  };

  /* Without one node, with a form's children in its place, or with a smaller
     child. */
  let rec shrink = (nodes: list(node)): QCheck.Iter.t(list(node)) => {
    open QCheck.Iter;
    let at = (i, by) =>
      List.concat_mapi(nodes, ~f=(j, node) => i == j ? by : [node]);
    let shrink_node = (i, node) =>
      switch (node) {
      | Token(_) => empty
      | Form(delims, children) =>
        append(
          map(at(i), of_list(children)),
          of_list(List.mapi(children, ~f=(k, child) => (k, child)))
          >>= (
            ((k, child)) =>
              map(
                child =>
                  at(
                    i,
                    [
                      Form(
                        delims,
                        List.mapi(children, ~f=(l, c) => l == k ? child : c),
                      ),
                    ],
                  ),
                shrink(child),
              )
          ),
        )
      };
    of_list(List.mapi(nodes, ~f=(i, node) => (i, node)))
    >>= (((i, node)) => append(return(at(i, [])), shrink_node(i, node)));
  };

  let arb = QCheck.make(~print=text, ~shrink, gen);
  let small = QCheck.make(~print=text, ~shrink, boundary);
};

let rec has_implied_operand = (seg: Segment.t): bool =>
  List.exists(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Grout({ shape: Convex, _ }) => true
    | Tile(t) => List.exists(t.children, ~f=has_implied_operand)
    | Grout({ shape: Concave, _ })
    | Secondary(_)
    | Projector(_) => false
    }
  );

/* The same program without the parentheses that only group expressions: not
   those that apply a hole (IdTag.hole_parens), nor those of a label, which
   is a name without them, nor those around code of another sort, which are what
   is read at that sort, nor those around a tuple with a `_`, which without them
   makes a call a partial one (`f((_, 1))`). Other sorts keep theirs: without them some terms have no
   spelling (`-(1)` in a pattern, `(1  x)` in a type). */
let without_parens = (seg: Segment.t, e: Language.Exp.t): Language.Exp.t => {
  open Language;
  let grouping = ref(Id.Set.empty);
  let _: Segment.t =
    Segment.map_deep(
      List.map(~f=(p: Piece.t) => {
        grouping := Id.Set.add(grouping^, Piece.id(p));
        p;
      }),
      seg,
    );
  let kept = ref(Id.Set.empty);
  let keep = id => kept := Id.Set.add(kept^, id);
  let groups = id => Id.Set.mem(grouping^, id) && !Id.Set.mem(kept^, id);
  Exp.map_term(
    /* what stands where a label should be shares its ids */
    ~f_label=
      (continue, l) => {
        keep(Label.rep_id(l));
        continue(l);
      },
    ~f_exp=
      (continue, e) =>
        switch (continue(e)) {
        | { term: Parens({ term: MultiHole([_]), _ }), _ } as e => e
        | { term: Parens({ term: Tuple(es), _ }), _ } as e
            when
              List.exists(es, ~f=entry =>
                Exp.is_deferral(TupleEntry.value(entry))
              ) => e
        | { term: Parens(inner), _ } as e when groups(Exp.rep_id(e)) => inner
        | e => e
        },
    e,
  );
};

/* Whether there are braces where a type belongs. A module's items in them,
   `1 : ({ let x = 1; x } && x)`, are a hole that does not print the `{` and the
   `;`, or that prints parentheses around an item. */
let rec has_signature = (seg: Segment.t): bool =>
  List.exists(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile({ form: Compound(ModBody), sort: Typ, _ }) => true
    | Tile(t) => List.exists(t.children, ~f=has_signature)
    | Grout(_)
    | Secondary(_)
    | Projector(_) => false
    }
  );

/* Other programs whose term does not say all of their text, or whose print
   takes parentheses that make it another program:
   - the space in a sum's `A (Int)`;
   - an `=` after an ascription that is not in parentheses takes all before it
     for a type's label, as in `x == y !: fun z -> z : A = 1`. In parentheses,
     which `==` gives its operand, the ascription ends before the `=`. */
let rec is_exception = (seg: Segment.t): bool => {
  let has = (family, sort) =>
    List.exists(seg, ~f=(p: Piece.t) =>
      switch (p) {
      | Tile({ form: Compound(f), sort: s, _ }) =>
        Poly.equal(f, family) && Sort.equal(s, sort)
      | Tile(_)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => false
      }
    );
  let rec has_spaced_argument = (seg: Segment.t) =>
    switch (seg) {
    | [Secondary(_), Tile({ form: Compound(Ap), sort: Typ, _ }), ..._] =>
      true
    | [_, ...rest] => has_spaced_argument(rest)
    | [] => false
    };
  has(TypeAsc, Exp)
  && has(TupleLabeled, Typ)
  || has_spaced_argument(seg)
  || List.exists(seg, ~f=(p: Piece.t) =>
       switch (p) {
       | Tile(t) => List.exists(t.children, ~f=is_exception)
       | Grout(_)
       | Secondary(_)
       | Projector(_) => false
       }
     );
};

/* Whether a hole has a piece of another sort: a term that has left a type, as
   in `1 : rec t -> t + Int`, or a type after one that has. */
let has_stray_piece = (e: Language.Exp.t): bool => {
  open Language;
  let found = ref(false);
  let note = (is_own, pieces) =>
    if (!List.for_all(pieces, ~f=piece => Option.is_some(is_own(piece)))) {
      found := true;
    };
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (e.term) {
          /* A field and an operand in x.a !!! -1 are not a type crossing
             an ascription. Grouping them must preserve both sorts. */
          | MultiHole([Label(_), Exp(_)]) => ()
          | MultiHole(pieces) => note(Any.is_exp, pieces)
          /* only a hole has pieces */
          | _ => ()
          };
          continue(e);
        },
      ~f_typ=
        (continue, t) => {
          switch (t.term) {
          | Unknown(Hole(MultiHole(pieces))) => note(Any.is_typ, pieces)
          /* as in an expression */
          | _ => ()
          };
          continue(t);
        },
      e,
    );
  found^;
};

/* Whether one of a hole's pieces opens with a parenthesis, which after a space
   would read as a call. The unit token () must still survive ordinary text readback. */
let rec has_marked_hole = (seg: Segment.t): bool =>
  switch (seg) {
  | [Grout({ shape: Concave, _ }), ...rest]
      when String.equal(Segment.first_string(rest), "(") =>
    true
  | [Tile(t), ...rest] =>
    List.exists(t.children, ~f=has_marked_hole) || has_marked_hole(rest)
  | [Grout(_) | Secondary(_) | Projector(_), ...rest] =>
    has_marked_hole(rest)
  | [] => false
  };

/* What the printer makes of a program is the same program, for MakeTerm and
   as a text, and a second print changes nothing. For editing it adds
   parentheses by what binds tighter, and may add none that make a piece read
   differently. An exact print is the text itself.

   Parentheses that the print adds in a program with a stray piece can change
   what sort that is read at: in `A : poly u -> Int : 2.5 ?`, those around
   `Int : 2.5` make it a type. Allow a hole to regroup its own tokens in this case.
   Check the surrounding term and require both readings to agree. */
let printed_programs =
  QuickAndSlow.law(
    ~quick=4,
    ~count=150,
    ~slow_cases=Written.arb,
    "a program reads back as itself",
    Written.small,
    program => {
      let zip = z =>
        Zipper.unselect_and_zip(~erase_buffer=true, Option.value_exn(z));
      /* Not Parser.to_segment, which starts anew within a long text, also
         before a `-`: a subtraction there reads as a negation. */
      let read = text => zip(Parser.to_zipper(text, ~root=Exp));
      let term = seg => MakeTerm.go(seg).term;
      let text = (~concave_holes, seg) =>
        Printer.of_segment(~holes="?", ~concave_holes, ~refractors=[], seg);
      let seg = read(Written.text(program));
      /* A dropped operand leaves a hole that prints as an explicit one.
         Unfinished programs have the laws of Unfinished. */
      QCheck.assume(
        Segment.deep_tile_complete(seg)
        && !has_implied_operand(seg)
        && !has_signature(seg)
        && !is_exception(seg),
      );
      let e = term(seg);
      let exact = Test_ExpToSegment.exp_to_segment_roundtrip(e);
      let same = Test_Printed.Law.same_reading;
      let reads_back = (~inline, e) => {
        let print =
          ExpToSegment.exp_to_segment(
            ~settings=ExpToSegment.Settings.editable(~inline),
          );
        let printed = print(e);
        let direct = term(printed);
        let reads =
          same(e, direct)
          || {
            let parens = seg =>
              String.count(print_g(seg), ~f=Char.equal('('));
            has_stray_piece(e)
            && parens(printed)
            > parens(Test_ExpToSegment.exp_to_segment_roundtrip(e))
            && same(
                 PrintedHoles.holes_as_text(e),
                 PrintedHoles.holes_as_text(direct),
               );
          };
        let again = () =>
          term(
            has_marked_hole(printed)
              ? zip(
                  MarkerParse.of_text(
                    ~root=Exp,
                    MarkerParse.seg_to_text(printed),
                  ),
                )
              : read(text(~concave_holes=" ", printed)),
          );
        reads
        && {
          let again = again();
          same(direct, again)
          && String.equal(print_g(printed), print_g(print(again)));
        };
      };
      String.equal(print_g(seg), print_g(exact))
      && Segment.equiv_mod_grout(~mold_sorts=false, seg, exact)
      && List.for_all([true, false], ~f=inline =>
           List.for_all(
             [e, without_parens(seg, e)],
             ~f=reads_back(~inline),
           )
         );
    },
  );

/* The laws of UnfinishedPrints: the properties are there, the programs here. */
module Unfinished = {
  /* Those of [Written], but no projection: where code is read as a name, its `.`
     goes to what stands before (known_changes). */
  let atoms = (sort: Sort.t): array(string) =>
    Array.filter(Written.atoms(sort), ~f=atom =>
      !(Sort.equal(sort, Exp) && String.is_prefix(atom, ~prefix="x."))
    );

  /* One of the forms of [Written] up to some delimiter and perhaps without one
     in the middle, with its operands: names and numbers, two of them with an
     operator, or, [depth] deep, such forms again.
     A module has names and numbers only. Neither it nor a `case` is drawn
     without one in the middle: IncompleteLayout has some, and known_changes
     what goes wrong there. */
  let rec form = (depth: int): QCheck.Gen.t(string) => {
    open QCheck.Gen;
    let* (delims, sorts) =
      oneof_array(Array.append(Written.closed(Exp), Written.prefix(Exp)));
    let starts = prefix => String.is_prefix(List.hd_exn(delims), ~prefix);
    let depth = starts("{") ? 0 : depth;
    let* last = int_bound(List.length(delims) - 1);
    let* missing =
      starts("{") || starts("case") || last < 2
        ? return(None)
        : oneof_weighted([
            (2, return(None)),
            (1, map(Option.some, int_range(1, last - 1))),
          ]);
    let closes = last > 0 && last >= List.length(sorts);
    let* ends = oneof_weighted([(3, return(closes)), (1, bool)]);
    let+ words =
      flatten_list(
        List.map(
          List.range(0, last + 1),
          ~f=i => {
            let delim =
              Option.exists(missing, ~f=Int.equal(i))
                ? [] : [List.nth_exn(delims, i)];
            /* after the last delimiter, an expression */
            let sort = Option.value(List.nth(sorts, i), ~default=Sort.Exp);
            i == last && ends
              ? return(delim) : map(x => delim @ [x], operand(sort, depth));
          },
        ),
      );
    String.concat(~sep=" ", List.concat(words));
  }
  and operand = (sort: Sort.t, depth: int): QCheck.Gen.t(string) => {
    open QCheck.Gen;
    let atom = oneof_array(atoms(sort));
    switch (sort) {
    | Exp when depth > 0 =>
      let infix = oneof_list([" + ", " * ", ", "]);
      oneof_weighted([
        (3, atom),
        (1, map3((l, op, r) => l ++ op ++ r, atom, infix, atom)),
        (2, form(depth - 1)),
      ]);
    /* patterns and types are names here */
    | _ => atom
    };
  };

  let line_break = QCheck.Gen.oneof_list(["\n", "\n\n"]);

  /* An unfinished form, and below it up to two more, or expressions. */
  let lacks_end = {
    open QCheck.Gen;
    let line = oneof_weighted([(3, form(1)), (1, operand(Exp, 1))]);
    let+ first = form(1)
    and+ below = list_size(int_bound(2), map2((++), line_break, line));
    first ++ String.concat(below);
  };

  /* An operator below an unclosed list, which it takes for its operand. */
  let operator_below = {
    open QCheck.Gen;
    let atom = oneof_array(atoms(Exp));
    let+ inside = atom
    and+ operator = oneof_list(["+", "*", "=="])
    and+ operand = atom;
    String.concat(["[", inside, "\n\n", operator, " ", operand]);
  };

  /* A bracket that lacks its opening one, alone or below another unfinished
     form, and perhaps with an operator after it. Other forms cannot lack their
     start: an `else` alone is a word like any other. No `}` stands below a
     module, which it would close (known_changes has what goes wrong there). */
  let lacks_start = {
    open QCheck.Gen;
    let closer = brackets =>
      map3(
        (inside, bracket, after) => inside ++ bracket ++ after,
        oneof([return(""), operand(Exp, 0)]),
        oneof_list(brackets),
        oneof_weighted([(3, return("")), (1, return(" + 1"))]),
      );
    let any = closer([" )", " ]", " }"]);
    let two = {
      let* above = oneof([form(0), any]);
      let* n = line_break;
      let+ below = String.contains(above, '{') ? closer([" )", " ]"]) : any;
      above ++ n ++ below;
    };
    oneof_weighted([(1, any), (3, two)]);
  };

  /* KNOWN FAULT, excused in the laws: where a type's name belongs, code prints
     without its delimiters (known_changes). */
  let has_code_for_name = (e: Language.Exp.t): bool => {
    let found = ref(false);
    let _: Language.Exp.t =
      Language.Exp.map_term(
        ~f_tpat=
          (continue, name) => {
            switch (name.term) {
            | MultiHole(_) => found := true
            | Invalid(_)
            | EmptyHole
            | Var(_)
            | Param(_)
            | Tuple(_)
            | Parens(_) => ()
            };
            continue(name);
          },
        e,
      );
    found^;
  };

  let law = (name, ~quick, ~count, ~settles, programs) => {
    let compared = QuickAndSlow.aim(~minimum=count / 4, "compared");
    let signature = QuickAndSlow.aim("excused for a signature");
    let code_for_name = QuickAndSlow.aim("for code as a type's name");
    QuickAndSlow.law(
      ~quick,
      ~count,
      ~aims=[compared, signature, code_for_name],
      name,
      QCheck.make(~print=Fn.id, programs),
      typed => {
        let seg = UnfinishedPrints.pieces(typed);
        /* a cut may take nothing */
        QCheck.assume(!Segment.deep_tile_complete(seg));
        if (has_signature(seg)) {
          QuickAndSlow.reach(signature);
          true;
        } else if (has_code_for_name(UnfinishedPrints.read(typed))) {
          QuickAndSlow.reach(code_for_name);
          true;
        } else {
          QuickAndSlow.reach(compared);
          switch (UnfinishedPrints.broken(~settles, typed)) {
          | None => true
          | Some((property, printed)) =>
            QCheck.Test.fail_reportf(
              "%s: %S printed as %S",
              property,
              typed,
              printed,
            )
          };
        };
      },
    );
  };

  /* KNOWN TO CHANGE: programs whose print still breaks a property, and that
     print. Once one is repaired its test fails: then it belongs in
     IncompleteLayout. */
  let known_changes = [
    (
      "a module's item where a type belongs, below another type",
      "f @< a\n{ let (x) = 1",
      ("reads_back", "f @< a \n{ (let (x)=1)"),
    ),
    (
      "a line that starts with `-` in an unclosed bracket of a type's definition",
      "{ type t = (\n- 1, 2",
      ("reads_back", "{ type t = (\n- 1, 2"),
    ),
    (
      "an item below an unclosed bracket in a type's definition",
      "{ type u = ( a\nx }",
      ("reads_back", "{ type u = (a\n\n; x }"),
    ),
    (
      "a projection where a pattern belongs",
      "{ let ( _\n( x.a , x",
      ("reads_back", "{ let (_(x (? .a, x)"),
    ),
    (
      "a projection in a rule that lacks its `case`",
      "f @< a\nx.a | x => x.a",
      ("reads_back", "f @< a \n(x.a | x => x).a"),
    ),
    (
      "parentheses below the last operand of an unfinished definition",
      "{ let x = ( fun ? ->\n( 1\n\n2",
      ("reads_back", "{ let x = (fun ? -> ? (1 \n2"),
    ),
    (
      "code where a type's name belongs",
      "typfun t (let A = 1 in 2)",
      ("reads_back", "typfun t(A  1  2)"),
    ),
    (
      "a stray brace in a type's name",
      "type ( } )",
      ("reads_back", "type ())"),
    ),
    (
      "a projection where a type's name belongs",
      "typfun x.a, ) let",
      ("reads_back", "typfun x\n\n? .\na, ?)  let"),
    ),
    (
      "a line after an `=` in an unclosed pattern",
      "let (w =\n1 in 2",
      ("reads_back", "let (w=? 1 in 2"),
    ),
    (
      "a line that starts with `=` in an unclosed pattern",
      "let (\n= 1",
      ("reads_back", "let ( =1"),
    ),
    (
      "parentheses on the line after an operator, in a case",
      "case x | A => f ( 1\n-\n( 1 * A )",
      ("reads_back", "case x | A => f(1 - ? (1 * A)"),
    ),
    (
      "an operand on the line after an operator, in a list",
      "module M = [ 2\n- x\n\nx )",
      ("reads_back", "module M = [2 - x x)"),
    ),
    (
      "a projection in a list after a rule that lacks its arrow",
      "case | A [ x.a end",
      ("reads_back", "case ? | A\n[x.a end"),
    ),
    (
      "a closer below an unclosed list, in a test",
      "test [\n\n)",
      ("reads_back", "test [\n\n)"),
    ),
    (
      "a closer after an operator without operand",
      "type ! ) (",
      ("reads_back", "type\n!\n)("),
    ),
    (
      "a list right after a stray bracket",
      "type = ] [ 1",
      ("reads_back", "type ? =]\n[1"),
    ),
    (
      "an `=` on the line between two closers",
      ")\n\n= )",
      ("reads_back", ")\n?=?)"),
    ),
    (
      "a keyword after a stray closer",
      "+ type ) in",
      ("reads_back", "? + (type) in ?)"),
    ),
    (
      "an unclosed type argument that a closer follows",
      "@< 1 ) module",
      ("reads_back", "? @< \n1\n)  module"),
    ),
    (
      "a definition on a line below a finished form",
      "( x )\n\nlet t = 1 in\nx )",
      ("stays", "(x)  let t = 1 in\nx)"),
    ),
  ];

  let tests =
    law(
      "an unfinished program prints as itself",
      ~quick=4,
      ~count=400,
      ~settles=true,
      lacks_end,
    )
    @ law(
        "so does one with an operator below it",
        ~quick=2,
        ~count=24,
        ~settles=true,
        operator_below,
      )
    /* It may not settle at once: a line that starts with a definition is
       printed after the one above, and a closer below then takes both. */
    @ law(
        "so does one with a closing bracket that lacks its opening one",
        ~quick=4,
        ~count=400,
        ~settles=false,
        lacks_start,
      )
    @ List.map(known_changes, ~f=((name, typed, broken)) =>
        Alcotest.test_case("known to change: " ++ name, `Quick, () =>
          Alcotest.(
            check(
              option(pair(string, string)),
              typed,
              Some(broken),
              UnfinishedPrints.broken(typed),
            )
          )
        )
      );
};

/* A missing closer must not borrow a parenthesis added by the printer.
   Remove grouping from the input term, so printing has to put back the
   parentheses for the arithmetic even when a later type is unfinished. */
let unfinished =
  QuickAndSlow.law(
    ~quick=3,
    ~count=36,
    "unfinished delimiters preserve grouping",
    {
      open QCheck.Gen;
      let gen = {
        let* op = oneof_list(["+", "-", "=="]);
        let* outer = oneof_list(["*", "**", "/"]);
        let+ tail =
          oneof_list([
            "(a > b, c",
            "[a > b, c",
            "(a > b -> c",
            "(a > b !!! c",
          ]);
        "(x " ++ op ++ " y) " ++ outer ++ " 1 : " ++ tail;
      };
      QCheck.make(~print=Fn.id, gen);
    },
    text => {
      let read = text => Option.value_exn(Parser.to_term(text, ~root=Exp));
      let e = read(text);
      let bare =
        Exp.map_term(
          ~f_exp=
            (continue, e) =>
              switch (continue(e)) {
              | { term: Parens({ term: BinOp(_), _ } as inner), _ } => inner
              | e => e
              },
          e,
        );
      let printed = Test_ExpToSegment.exp_to_segment(bare);
      let same = Test_Printed.Law.same_reading(e);
      same(MakeTerm.from_zip_for_sem(Zipper.unzip(printed), ~root=Exp).term)
      && same(read(print_g(printed)));
    },
  );

/* An operator no form has a place for is printed as the tile the reader makes
   of it, so what binds tighter is the same for both. */
let stray_operators =
  Alcotest.test_case(
    "a stray operator prints as the tile it was read as",
    `Quick,
    () => {
      let rec find = (op, seg: Segment.t): option(Tile.t) =>
        List.find_map(seg, ~f=(p: Piece.t) =>
          switch (p) {
          | Tile({ children: [], _ } as t)
              when String.equal(Tile.token(t, 0), op) =>
            Some(t)
          | Tile(t) => List.find_map(t.children, ~f=find(op))
          | Grout(_)
          | Secondary(_)
          | Projector(_) => None
          }
        );
      List.iter(
        ["+", "*", "**", "::", "@", "->", ">", "&&", "|>", "|", "!!!"], ~f=op =>
        List.iter(
          [("(a ", " b)"), ("fun (a ", " b) -> 1"), ("1 : (a ", " b)")],
          ~f=((before, after)) => {
            let text = before ++ op ++ after;
            let seg = Option.value_exn(Parser.to_segment(text, ~root=Exp));
            let printed =
              Test_ExpToSegment.exp_to_segment(MakeTerm.go(seg).term);
            let nibs = seg =>
              Option.map(find(op, seg), ~f=t => Tile.mold(t).nibs);
            Alcotest.(check(bool))(
              text,
              true,
              Option.is_some(nibs(seg))
              && Option.equal(Poly.equal, nibs(seg), nibs(printed)),
            );
          },
        )
      );
    },
  );

let tests = [
  typed_regressions,
  replay_regressions,
  (
    "Round-Trip: Printed Programs",
    [stray_operators, ...unfinished] @ Unfinished.tests @ printed_programs,
  ),
  (
    "Round-Trip: Fuzz",
    [
      QCheck_alcotest.to_alcotest(~speed_level=`Slow, fuzz_roundtrip),
      QCheck_alcotest.to_alcotest(~speed_level=`Slow, fuzz_labels),
    ],
  ),
];
