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
     piece-level diff needed to attribute.
   And from a sweep of 50 seeds on 2026-12-22, by QCHECK_SEED (the arrows
   are caret moves):
   - 7: `t` <- `]` <- `l` `i` <- space -> `f` gains a space and a `?`.
   - 25: `(`, and `e le` on the next line: completion closes the `(` at once
     and reads `e` as an operator (so it did before 2888).
   - 1: `?:l e?|?+?` loses `|`, as `type t = l e?|? in 1` did before 2888,
     which reads the `?` after the `|` as a type here too.
   - 108: `:? ?(>` loses `(`.
   - 110: `:[|l[` loses `|`.
   - 116: `:1()l` loses `()`.
   - 123: `:]` <- `[>` prints the same text with a different structure. */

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
    /* From fuzz seeds 108 and 116: a hole's pieces after a `:` */
    typed_case("stranded paren and operator at typ", ":? ?(>"),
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

/* Typing `inserted` in the middle, between `before` and `after`, holds the
   same segment as reading the text it makes. What follows a delimiter the
   insertion completes is remolded, also outside the tile the caret is in. */
let typed_between_case = (before, inserted, after) => {
  let text = before ++ inserted ++ after;
  Alcotest.test_case(
    "typed out of order: " ++ text,
    `Slow,
    () => {
      let z =
        List.range(0, String.length(after))
        |> List.fold_left(
             ~f=(z, _) => apply(z, Move(Local(Left, ByChar))),
             ~init=type_string(text, before ++ after),
           );
      let z =
        String.to_list(inserted)
        |> List.map(~f=c => Action.Insert(String.make(1, c)))
        |> List.fold_left(~f=apply, ~init=z);
      let typed = Zipper.unselect_and_zip(~erase_buffer=true, z);
      let read = Option.value_exn(Parser.to_segment(text, ~root=Exp));
      Alcotest.(check(string))("text", text, print_g(typed));
      Alcotest.(check(EditingPrelude.segment))("segment", read, typed);
    },
  );
};

/* Typing `inserted` before the last character of `before`. An operator typed
   into a type's or pattern's brackets, which has no form there, used to keep a
   mold of its own; read from left to right it is an expression's. */
let typing_order_case = (before, inserted) =>
  typed_between_case(
    String.drop_suffix(before, 1),
    inserted,
    String.suffix(before, 1),
  );

/* Deleting any one character of `text` and typing it again, with the caret
   still there, holds the same segment as before. The caret is inside a token
   when the character is, as at the `n` of `end`. */
let retyped_case = text =>
  Alcotest.test_case(
    "each character retyped: " ++ text,
    `Slow,
    () => {
      let typed = type_string(text, text);
      let segment = Zipper.unselect_and_zip(~erase_buffer=true);
      let read = segment(typed);
      let _: Zipper.t =
        List.fold_right(
          String.to_list(text),
          ~init=typed,
          ~f=(c, z) => {
            let retyped =
              z
              |> apply(_, Destruct(Local(Left, ByChar)))
              |> apply(_, Insert(String.make(1, c)));
            Alcotest.(check(string))(
              "text",
              text,
              print_g(segment(retyped)),
            );
            Alcotest.(check(EditingPrelude.segment))(
              "segment",
              read,
              segment(retyped),
            );
            apply(z, Move(Local(Left, ByChar)));
          },
        );
      ();
    },
  );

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
let letter_deleted_case = (before, extra, after) => {
  let text = before ++ after;
  Alcotest.test_case(
    "a letter deleted: " ++ before ++ extra ++ after,
    `Slow,
    () => {
      let z =
        List.range(0, String.length(after))
        |> List.fold_left(
             ~f=(z, _) => apply(z, Move(Local(Left, ByChar))),
             ~init=type_string(text, before ++ extra ++ after),
           )
        |> apply(_, Destruct(Local(Left, ByChar)));
      let edited = Zipper.unselect_and_zip(~erase_buffer=true, z);
      let read = Option.value_exn(Parser.to_segment(text, ~root=Exp));
      Alcotest.(check(string))("text", text, print_g(edited));
      Alcotest.(check(EditingPrelude.segment))("segment", read, edited);
    },
  );
};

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

let retyped_regressions = (
  "Round-Trip: Characters Retyped",
  [
    letter_deleted_case("1 + ", "l", "let x = f(1) in x"),
    deleted_in_an_unfinished_form,
  ]
  @ List.map(
      ~f=retyped_case,
      [
        "let m = {let a = 1; case a | b => c end; let d = 2} in m",
        "let m = {let f = if a then b else c; type t = Int} in m",
        "let m = {let f = fun x -> x; test f end; let d = 2} in m",
        "let m = {let u = typfun t -> fix f -> a; type u = Int} in m",
        "let m = {module M = {let x = 1}; let f = (a; let x = 1 in x)} in m",
        "let m : {let (a, c) : t; type t = Int -> t} = c in m",
        "case x | (a, b) => {let y = a; b} | c => d end",
        "type t = + A(Int) + B in let (a, b) : (t, t) = c in [a, b]",
      ],
    )
  @ [
    retyped_case("of_alfa_exp let x = 1 in x end"),
    retyped_case("of_alfa_exp if a then b else c end"),
    retyped_case("of_alfa_typ a end"),
    retyped_case("of_alfa_pat x end"),
    /* long, and every character is an edit of all of it */
    retyped_case(
      "let f = fun x -> case x | (a, b) => {let y = a; b} | c => d end in f",
    ),
  ],
);

let replay_regressions = (
  "Round-Trip: Edit-Derived Replays",
  [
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
    /* From fuzz seeds 123 and 208 */
    replay_case(
      "> typed into a type's brackets",
      [655090, 12720, 557837, 107540, 115310],
    ),
    replay_case(
      "* typed into a type's brackets",
      [128430, 607117, 4040, 0, 0, 0, 14450, 1320],
    ),
    typing_order_case("1 : [a]", " > b"),
    typing_order_case("1 : (a)", " : b"),
    typing_order_case("fun (a)", " + b"),
    typed_between_case("", "typfun (a > b) ", "-> 1"),
    /* Only modules have these two sorts: a binder and a signature. */
    typed_between_case("", "module M > ", "N = 1 in 2"),
    typed_between_case("", "1 : { x >", " y }"),
    typed_between_case("{ ", "let ", "x = 1; x }"),
    typed_between_case("1 : { ", "type ", "T = Int; type U = Int }"),
    typed_between_case("case 1 ", "| ", "x => f(x) end"),
    typed_between_case("", "let ", "x = f(1) in x"),
    typed_between_case("(1 : a", ")", " -> (b)"),
    typed_between_case("case (1 : a", ")", " -> (b) end"),
    /* The run of a derivation's type goes on past an unknown token. */
    typed_between_case("", "of_alfa_exp", " x : ^w^ -> b end"),
    /* A form typed where another's delimiter is still missing. */
    typed_between_case("fun x ", "-> ", "if x > 1 then x - 1 else 2"),
    typed_between_case("typfun a ", "-> ", "fun x : a -> x"),
    typed_between_case("let x ", "= 5 in ", "let y = - 2 in y"),
    typed_between_case("type T ", "= Int in ", "let y : T = 2 in y"),
    /* The insertion itself completes the tile around the caret. */
    typed_between_case("let x : ", "[", "Int, a] = 1 in x"),
    typed_between_case("case 1 | x => ", "f(", "x) end"),
    typed_between_case("f @< Int >", " (", "1)"),
    typed_between_case("of_alfa_typ ", "rec ", "a -> a + 1 end"),
    /* A form typed where a derivation's `end` is still missing. */
    typed_between_case("of_alfa_typ a ", "end ", "; let y = - 2 in y"),
    typed_between_case("of_alfa_exp a ", "end ", "; type t = Int in 1"),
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

let tests = [
  typed_regressions,
  replay_regressions,
  retyped_regressions,
  (
    "Round-Trip: Fuzz",
    [
      QCheck_alcotest.to_alcotest(~speed_level=`Slow, fuzz_roundtrip),
      QCheck_alcotest.to_alcotest(~speed_level=`Slow, fuzz_labels),
    ],
  ),
];
