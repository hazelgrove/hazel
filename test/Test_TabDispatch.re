open Alcotest;
open Haz3lcore;
open Web;
open Poly;

/* What Tab does, and that the quiver shows it.

   Ownership — which completion records the caret's Tab acts on — is
   computed ONCE (CompletionQuery.chips_at_caret) and handed to the
   quiver as the bubble drawn at the caret, so "the bubble's first
   delimiter is what Tab types" holds by construction. What remains
   to test:
   - CURATED Tab expectations: the ownership definition itself (the
     caret's inter-content run, engine order). Andrew, 2026-09-02:
     under `then 4` on a fresh line the bubble read "else ? end in ?"
     but Tab dropped `end` — the engine had glued `else` to `4` and
     appended `end in` past the linebreak, and the old query took the
     NEAREST anchor (the indentation space) over the engine-first
     record.
   - TAB FAITHFULNESS (property, every caret of random edit-derived
     states): typing Tab's text does not change the completed program
     (modulo whitespace) — Tab realizes the completion it shows rather
     than steering it elsewhere. A failure prints the state; shrink
     via the int list (Test_RoundtripFuzz.action_of), promote below.
   - DISPLAY PLUMBING (same sweep): the caret's bubble exists iff the
     caret owns records, sits at the caret, leads with them; bubbles
     never overlap. */

let font_metrics: FontMetrics.t = {
  row_height: 20.0,
  col_width: 10.0,
};

/* char-exact movement (indentation_ux skips leading whitespace on
   arrow moves, hiding the mouse-reachable mid-indentation carets the
   sweep must visit) */
let settings = {
  ...Language.CoreSettings.on,
  indentation_ux: false,
};

let go = (z: Zipper.t, a: Action.t): Action.Result.t(Zipper.t) =>
  Test_Editing.perform_one(~settings, a, z);

/* fuzzing explores the action space: failed actions are skipped */
let apply = (z: Zipper.t, a: Action.t): Zipper.t =>
  switch (go(z, a)) {
  | Ok(z) => z
  | Error(_) => z
  };

let type_string = (z: Zipper.t, s: string): Zipper.t =>
  s
  |> Token.to_list
  |> List.map(~f=c => Action.Insert(c))
  |> List.fold_left(~f=apply, ~init=z);

let state_string = (z: Zipper.t): string =>
  Printer.of_zipper(~holes="?", ~caret="|", z);

let show_delims = (ds: list(CanonicalCompletion.delimiter_info)) =>
  "["
  ++ (
    ds
    |> List.map(~f=(d: CanonicalCompletion.delimiter_info) => d.text)
    |> String.concat(~sep=" ")
  )
  ++ "]";

/* The actual keys supplied to the editor for this chip. */
let tab_head = (z: Zipper.t): option(string) =>
  switch (CompletionQuery.next_input(z)) {
  | None => None
  | Some((_, `Plain(text))) => Some(text)
  | Some((_, `ProtectHoles(text, after))) => Some(text ++ after)
  };

/* the completed program, whitespace and holes erased */
let completed_text = (z: Zipper.t): string => {
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  CanonicalCompletion.for_editor(seg).completed_seg
  |> Printer.of_segment(~holes="", ~concave_holes="", ~refractors=[])
  |> String.filter(~f=c =>
       !List.mem([' ', '\n', '\t'], c, ~equal=Char.equal)
     );
};

let incomplete_shards_of_seg = (seg: Segment.t): int =>
  Segment.incomplete_tiles_deep(seg)
  |> List.sum((module Int), ~f=t =>
       List.length(Tile.missing_shard_indices(t))
     );

let incomplete_shards = (z: Zipper.t): int =>
  Zipper.unselect_and_zip(~erase_buffer=true, z) |> incomplete_shards_of_seg;

let missing_shards = (z: Zipper.t): int => {
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  /* A wholly synthesized wrapper (e.g. case ... end around an orphaned rule)
     has no original tile in seg, so include its two planned shards. */
  let wrappers =
    CanonicalCompletion.for_editor(seg).shard_records
    |> List.count(~f=(r: CanonicalCompletion.shard_record) =>
         List.is_empty(r.original_shards)
       );
  incomplete_shards_of_seg(seg) + 2 * wrappers;
};

let show_action = (a: Action.t) =>
  switch (a) {
  | ApplyCompletion(One(_)) => "ApplyCompletion(One)"
  | ApplyCompletion(Next) => "ApplyCompletion(Next)"
  | _ => "?"
  };

/* TAB FAITHFULNESS, two strengths:
   - LOCAL (default): Tab discharges the promised obligation and
     nothing else — Next completes exactly one missing shard (the
     text became a delimiter: not glommed into a neighbor, not a new
     stranded tile), a materialization completes at least one.
   - GLOBAL (~strict): the completed program is unchanged, i.e. the
     engine's plan is reachable by accepting THIS chip first.

   GLOBAL does not hold in general and is NOT a display/Tab defect —
   the quiver is a forecast of a heuristic completion and Tab is an
   edit, so the rest of the forecast may re-derive. Left as a KNOWN
   HOLE (andrew, 2026-09-03). What a 60-state × every-caret sweep
   found (17 strict violations), two separate causes:
   - stranded-closer pairing (9): with two or more stranded closers,
     completing one changes which span another closer's opener wraps
     (`?) x ⏎ a) ?` -> `(?) x ⏎ (a) ?`, but after the first opener
     lands the second hoists: `((?) x ⏎ a) ?`). Genuine order
     sensitivity in opener placement.
   - hole-only differences (8): the engine synthesizes a hole inside
     an empty pair (`[?]`) where typing the closer yields the empty
     literal (`[]`). Cosmetic.
   The first pin below tracks stranded closers. The re-indent pin
   now requires the flush sibling to stay outside the unfinished paren. */
let unfaithful = (~strict=false, z: Zipper.t): option(string) =>
  switch (CompletionQuery.tab_action(z)) {
  | None => None
  | Some(a) =>
    switch (go(z, a)) {
    | Error(_) =>
      Some(
        Printf.sprintf(
          "%s FAILED in:\n%s",
          show_action(a),
          state_string(z),
        ),
      )
    | Ok(z') =>
      /* Next only ever types a missing shard of an existing incomplete tile;
         a change in how many wholly synthesized wrappers the forecast plans
         is a global re-plan, not a failure of the local edit. */
      let (m, m', discharged) =
        switch (a) {
        | ApplyCompletion(Next) =>
          let (m, m') = (incomplete_shards(z), incomplete_shards(z'));
          (m, m', m' == m - 1);
        | ApplyCompletion(One(_)) =>
          let (m, m') = (missing_shards(z), missing_shards(z'));
          (m, m', m' < m);
        /* CompletionQuery.tab_action only dispatches Next or One; reject
           any other action rather than silently treating it as discharged. */
        | _ =>
          let (m, m') = (missing_shards(z), missing_shards(z'));
          (m, m', false);
        };
      let (before, after) = (completed_text(z), completed_text(z'));
      if (!discharged) {
        Some(
          Printf.sprintf(
            "%s did not discharge exactly the promised shard (missing %d -> %d) in:\n%s",
            show_action(a),
            m,
            m',
            state_string(z),
          ),
        );
      } else if (strict && before != after) {
        Some(
          Printf.sprintf(
            "%s re-planned the completion:\n%s\n  before: %s\n  after:  %s",
            show_action(a),
            state_string(z),
            before,
            after,
          ),
        );
      } else {
        None;
      };
    }
  };

/* DISPLAY PLUMBING: the quiver draws the owned list at the caret */
let display_broken = (z: Zipper.t): option(string) => {
  let syntax = CachedSyntax.init(z);
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  let caret = Zipper.Caret.point(syntax.measured, z);
  let caret_pos = Some((caret.row, caret.col));
  let owned = CompletionQuery.chips_at_caret(~seg, z);
  let bs =
    QuiverDec.bubbles(
      ~measured=syntax.measured,
      ~font_metrics,
      ~caret_pos,
      ~owned,
      seg,
    );
  let owned_delims =
    List.concat_map(
      ~f=(ins: CanonicalCompletion.insertion) => ins.delimiters,
      owned,
    );
  let leads_with = (ds: list(CanonicalCompletion.delimiter_info)) =>
    List.length(ds) >= List.length(owned_delims)
    && Util.ListUtil.split_n(List.length(owned_delims), ds)
    |> fst
    |> List.map(~f=(d: CanonicalCompletion.delimiter_info) =>
         (d.text, d.of_shard)
       )
    == List.map(
         ~f=(d: CanonicalCompletion.delimiter_info) => (d.text, d.of_shard),
         owned_delims,
       );
  let caret_bubbles =
    List.filter(~f=(c: QuiverDec.positioned_insertion) => c.owned, bs);
  let fail = msg => Some(msg ++ " in:\n" ++ state_string(z));
  switch (owned, caret_bubbles) {
  | ([], []) => None
  | ([], _) => fail("bubble marked owned with nothing owned")
  | (_, [c]) when caret_pos != Some((c.row, c.col)) =>
    fail("owned bubble not at the caret")
  | (_, [c]) when !leads_with(c.delimiters) =>
    fail(
      "owned bubble "
      ++ show_delims(c.delimiters)
      ++ " does not lead with "
      ++ show_delims(owned_delims),
    )
  | (_, [_]) =>
    /* no two bubbles overlap on a row */
    let w = (c: QuiverDec.positioned_insertion) =>
      float_of_int(QuiverDec.delimiters_len(c.delimiters) + 2)
      *. font_metrics.col_width
      *. QuiverDec.chip_font_scale;
    let sorted =
      List.sort(
        ~compare=
          (
            a: QuiverDec.positioned_insertion,
            b: QuiverDec.positioned_insertion,
          ) =>
            compare((a.row, a.col), (b.row, b.col)),
        bs,
      );
    let rec overlaps = l =>
      switch (l) {
      | [a, b, ...tl] =>
        a.QuiverDec.row == b.QuiverDec.row
        && float_of_int(b.col)
        *. font_metrics.col_width < float_of_int(a.col)
        *. font_metrics.col_width
        +. w(a)
          ? true : overlaps([b, ...tl])
      | _ => false
      };
    overlaps(sorted) ? fail("bubbles overlap") : None;
  | (_, _) => fail("several owned bubbles")
  };
};

/* every caret position of a state: home, then step right until stuck
   (ByChar enters token interiors, so Inner carets are covered) */
let positions = (z: Zipper.t): list(Zipper.t) => {
  let step = (z, d) =>
    switch (go(z, Move(Local(d, ByChar)))) {
    | Ok(z') => Some(z')
    | Error(_) => None
    };
  let rec home = z =>
    switch (step(z, Left)) {
    | Some(z') => home(z')
    | None => z
    };
  let rec walk = (z, acc) =>
    switch (step(z, Right)) {
    | Some(z') => walk(z', [z', ...acc])
    | None => List.rev(acc)
    };
  let z0 = home(z);
  walk(z0, [z0]);
};

let sweep = (z: Zipper.t): list(string) =>
  positions(z)
  |> List.concat_map(~f=z =>
       List.filter_opt([unfaithful(z), display_broken(z)])
     );

let check_sweep = (name, z: Lazy.t(Zipper.t)) =>
  test_case(name ++ ": faithful + drawn at every caret", `Quick, () =>
    check(list(string), name, [], sweep(Lazy.force(z)))
  );

let check_tab = (name, ~expected, z: Lazy.t(Zipper.t)) =>
  test_case(name ++ ": tab types " ++ String.escaped(expected), `Quick, () =>
    check(option(string), name, Some(expected), tab_head(Lazy.force(z)))
  );

/* strip the auto-indent of the caret's line (Enter indents; fuzz
   states reach col 0) */
let rec dedent = (z: Zipper.t): Zipper.t =>
  switch (List.rev(fst(z.relatives.siblings))) {
  | [Secondary(w), ..._] when Secondary.is_space(w) =>
    dedent(apply(z, Destruct(Local(Left, ByChar))))
  | _ => z
  };

/* andrew's program: a let over a case over an if, mid-entry after
   `then 4` */
let stack =
  lazy(
    type_string(
      Zipper.init(),
      "let foo(bar: Int, baz: Bool) =\ncase baz\n| true =>\nif bar < 1000\nthen 4",
    )
  );
let stack_enter = lazy(apply(Lazy.force(stack), Insert("\n")));
let stack_blank = lazy(apply(Lazy.force(stack_enter), Insert("\n")));
let stack_col0 =
  lazy(
    apply(
      apply(Lazy.force(stack_enter), Destruct(Local(Left, ByChar))),
      Destruct(Local(Left, ByChar)),
    )
  );
let stack_mid_indent =
  lazy(apply(Lazy.force(stack_enter), Move(Local(Left, ByChar))));
let stack_witness = lazy(type_string(Lazy.force(stack_enter), "e"));

/* A state typed into an empty editor, when first asked for */
let typed = (s: string) => lazy(type_string(Zipper.init(), s));

/* The program after deleting, in the editor, the delimiters at these places
   in the list of Test_CompletionScoreboard.targets */
let without_targets = (program: string, places: list(int)): Zipper.t => {
  let z = Test_CompletionScoreboard.build(program);
  Test_CompletionScoreboard.targets(z)
  |> List.filteri(~f=(i, _) => List.mem(places, i, ~equal=Int.equal))
  |> List.sort(~compare=((_, p), (_, q)) => Util.Point.compare(q, p))
  |> List.fold(~init=z, ~f=(z, target) =>
       List.fold(
         Test_CompletionScoreboard.delete_target(target),
         ~init=z,
         ~f=apply,
       )
     );
};

/* Without the first delimiter that reads as each of these words */
let without = (program: string, words: list(string)): Zipper.t => {
  let targets = Test_CompletionScoreboard.(targets(build(program)));
  words
  |> List.filter_map(~f=word =>
       List.findi(targets, ~f=(_, (token, _)) => String.equal(token, word))
       |> Option.map(~f=fst)
     )
  |> without_targets(program);
};

let curated = [
  check_tab("stack after 4", ~expected=" else ", stack),
  /* the reported case: engine splits [else] | [end in] across the
     linebreak; the caret owns both, else leads */
  check_tab("stack, Enter", ~expected="else ", stack_enter),
  check_tab(
    "stack, Enter, caret inside indentation",
    ~expected="else ",
    stack_mid_indent,
  ),
  check_tab(
    "stack, Enter, backspaced to col 0",
    ~expected="else ",
    stack_col0,
  ),
  check_tab("stack, blank line", ~expected="else ", stack_blank),
  /* After e, type the remainder of the offered word. */
  check_tab("stack, Enter, typed e", ~expected="lse", stack_witness),
  /* the caret owns the ] (anchored on the stranded `)`); the ( rests
     by the `[` and must not lead */
  check_tab(
    "stranded ) inside [: tab closes the list",
    ~expected="]",
    typed("[?)"),
  ),
  check_sweep("stack after 4", stack),
  check_sweep("stack, Enter", stack_enter),
  check_sweep("stack, blank line", stack_blank),
  check_sweep("stack, Enter, typed e", stack_witness),
  check_sweep("stranded ) inside [", typed("[?)")),
  check_sweep("stranded ] inside (", typed("(?]")),
  check_sweep("stranded closer 1]", typed("1]")),
  check_sweep("incomplete let inside a closed list", typed("[let x = 1]")),
  check_sweep("junction drop: = at the grout", typed("let x 1 in x")),
  check_sweep(
    "nested case under let, rule body",
    typed("let x = case true\n| false => case false\n| true => 1"),
  ),
  check_sweep(
    "if under rule with content below",
    typed("let f =\ncase 0\n| 0 =>\nif \n\n1"),
  ),
  /* two stranded closers: a TYPED ( pairs with the most recently
     stranded ) (backpack order), the bubble pairs positionally — so
     an opener chip materializes instead of pasting ... */
  test_case(
    "two stranded closers: opener materializes",
    `Quick,
    () => {
      let z =
        type_string(Zipper.init(), "?) x\na) ?") |> positions |> List.hd_exn;
      check(
        bool,
        "ApplyCompletion(One)",
        true,
        switch (CompletionQuery.tab_action(z)) {
        | Some(ApplyCompletion(One(_))) => true
        | _ => false
        },
      );
    },
  ),
  /* The stranded-closer example still changes the plan. */
  test_case("KNOWN HOLE: stranded-closer pairing re-plans", `Quick, () =>
    check(
      bool,
      "strict sweep still finds it",
      true,
      type_string(Zipper.init(), "?) x\na) ?")
      |> positions
      |> List.exists(~f=z => unfaithful(~strict=true, z) != None),
    )
  ),
  test_case(
    "closing the list keeps the flush sibling outside the paren",
    `Quick,
    () => {
      let z =
        type_string(dedent(type_string(Zipper.init(), " [ (\n")), "i");
      check(option(string), "list closer", Some("]"), tab_head(z));
      check(
        list(string),
        "same completion at every caret",
        [],
        positions(z) |> List.filter_map(~f=unfaithful(~strict=true)),
      );
    },
  ),
  /* coalescing geometry (fuzz-found): the merged bubble is drawn at
     the owned member's pin, not the group's leftmost — overlap must
     be judged there, or the redrawn bubble lands on a neighbor */
  check_sweep("overlap judged at the drawn pin", typed("(?:(?] 1")),
  check_tab(
    "witness flush against preceding closer: tab finishes witness",
    ~expected="n",
    typed("let x = ((1)i"),
  ),
  check_tab(
    "if witness flush against closer",
    ~expected="en",
    typed("if ((true)th"),
  ),
  test_case(
    "Tab on orphaned-rule chips wraps the rule chain from either end",
    `Quick,
    () => {
      let z =
        Test_Editing.perform(
          ~settings,
          Test_Editing.parse_zipper("case x | 1 => 2 end¦"),
          List.init(3, ~f=_ => Action.Destruct(Local(Left, ByChar)))
          @ [Action.Move(Start)]
          @ List.init(4, ~f=_ => Action.Destruct(Local(Right, ByChar))),
        );
      check(
        string,
        "only the rule remains",
        "¦ x | 1 => 2 ",
        Test_Editing.printer(z),
      );
      let check_wrap = (label, z) => {
        let action =
          switch (CompletionQuery.tab_action(z)) {
          | Some(a) => a
          | None => fail("Expected wrapper chip action at " ++ label)
          };
        switch (go(z, action)) {
        | Error(e) =>
          fail("Tab failed at " ++ label ++ ": " ++ Action.Failure.show(e))
        | Ok(z') =>
          check(
            string,
            "wrapped in case ... end (" ++ label ++ ")",
            " case x | 1 => 2 end ",
            Printer.of_zipper(~holes="?", ~caret="", z'),
          );
          check(
            option(string),
            "no pending chip after wrap (" ++ label ++ ")",
            None,
            tab_head(z'),
          );
        };
      };
      /* Opener (case) chip at start */
      check_wrap("case chip", z);
      /* Closer (end) chip on either side of the trailing space */
      let z_end = Test_Editing.perform(~settings, z, [Action.Move(End)]);
      check_wrap("end chip after space", z_end);
      let z_before_space =
        Test_Editing.perform(
          ~settings,
          z_end,
          [Action.Move(Local(Left, ByChar))],
        );
      check_wrap("end chip before space", z_before_space);
      /* Full caret sweep covers every position, including both wrapper ends. */
      check(list(string), "orphaned rule sweep", [], sweep(z));
      /* Ordinary closing chips stay local (Next, not One). */
      let ordinary_end = type_string(Zipper.init(), "case x | 1 => 2");
      check(
        option(testable(Action.pp, Action.equal)),
        "ordinary end chip dispatches Next",
        Some(ApplyCompletion(Next)),
        CompletionQuery.tab_action(ordinary_end),
      );
    },
  ),
  test_case(
    "Tab on a missing case also completes what it encloses", `Quick, () =>
    List.iter(
      [
        (
          "case x | 1 => 2 end",
          ["case", "=>", "end"],
          " case x | 1 => 2 end ",
        ),
        (
          "case x | 1 => 2 | 3 => 4 end",
          ["case", "=>", "end"],
          " case x | 1 => 2 | 3 => 4 end ",
        ),
        /* Before the `=>` is back, the case would start at the 1. */
        (
          "test case x | 1 => true end end",
          ["case", "=>"],
          "test  case x | 1 => true end end",
        ),
      ],
      ~f=((program, words, expected)) => {
        let z = without(program, words);
        check(list(string), program, [], sweep(z));
        let at_case = z =>
          switch (CompletionQuery.chip_at_caret(z)) {
          | Some({ delimiters: [{ text: "case", _ }, ..._], _ }) => true
          | Some(_)
          | None => false
          };
        let z = List.find_exn(positions(z), ~f=at_case);
        let z' =
          go(z, Option.value_exn(CompletionQuery.tab_action(z)))
          |> Result.ok
          |> Option.value_exn;
        check(
          string,
          program,
          expected,
          Printer.of_zipper(~holes="?", ~caret="", z'),
        );
      },
    )
  ),
  test_case(
    "Tab on a nested parenthesized missing case pulls in its enclosing repair",
    `Quick,
    () => {
      let program = "case x | 1 => (case y | 2 => 3 end) end";
      let by_source =
        Test_CompletionScoreboard.(targets(build(program)))
        |> List.mapi(~f=(i, (_, p)) => (i, p))
        |> List.sort(~compare=((_, p), (_, q)) =>
             Util.Point.compare(p, q)
           )
        |> List.map(~f=fst);
      let without_source_indices = (indices: list(int)): Zipper.t =>
        List.filteri(by_source, ~f=(i, _) =>
          List.mem(indices, i, ~equal=Int.equal)
        )
        |> without_targets(program);
      /* Source-order targets:
         0:case 1:| 2:=> 3:( 4:case 5:| 6:=> 7:end 8:) 9:end
         Deleting outer case (0), outer => (2), inner case (4), inner end (7)
         leaves the parenthesized rule in pattern sort until outer end is
         repaired too. */
      let z = without_source_indices([0, 2, 4, 7]);
      check(
        string,
        "deleted nested parenthesized case",
        " x | 1  ( y | 2 => 3 ) end",
        Printer.of_zipper(~holes="?", ~caret="", z),
      );
      check(list(string), "nested parenthesized case sweep", [], sweep(z));
      /* When outer => stays intact, the inner wrapper materializes alone
         without pulling in the outer case. */
      let z_alone = without_source_indices([0, 4, 7]);
      check(
        list(string),
        "nested parenthesized case without outer => deleted",
        [],
        sweep(z_alone),
      );
      let inner_case_pos =
        List.find_exn(positions(z_alone), ~f=zp =>
          String.is_substring(state_string(zp), ~substring="(| y")
        );
      let inner_after =
        go(
          inner_case_pos,
          Option.value_exn(CompletionQuery.tab_action(inner_case_pos)),
        )
        |> Result.ok
        |> Option.value_exn;
      check(
        string,
        "inner wrapper alone leaves outer case incomplete",
        " x | 1 => ( case y | 2 => 3 end ) end",
        Printer.of_zipper(~holes="?", ~caret="", inner_after),
      );
    },
  ),
  test_case(
    "ApplyCompletion(All) on a witness keeps the caret at the completion site",
    `Quick,
    () => {
      let z = type_string(Zipper.init(), "let x = 1 i");
      switch (go(z, ApplyCompletion(All))) {
      | Error(e) =>
        fail("ApplyCompletion(All) failed: " ++ Action.Failure.show(e))
      | Ok(z') =>
        check(
          string,
          "caret reaches the body after in",
          "let x = 1 in¦?",
          Test_Editing.printer(z'),
        )
      };
    },
  ),
];

/* Random editor-reachable states (the roundtrip fuzzer's action
   space) x every caret position. */
let fuzz_tab =
  QCheck.Test.make(
    ~name="editor-action fuzz: Tab is faithful and drawn, at every caret",
    ~count=30,
    QCheck.(list_size(Gen.int_range(10, 40), int_bound(1000000))),
    ns => {
      let z =
        List.fold_left(
          ~f=(z, n) => apply(z, Test_RoundtripFuzz.action_of(n)),
          ~init=Zipper.init(),
          ns,
        );
      switch (sweep(z)) {
      | [] => true
      | ms =>
        List.iter(~f=m => print_endline("TAB FAIL: " ++ m), ms);
        false;
      };
    },
  );

let case_programs = [
  "case x | 1 => 2 | 3 => 4 end",
  "(case x | 1 => 2 end) + 1",
  "let y = case x | 1 => 2 end in y",
  "let f = fun x -> case x | (1, 2) => (3) | [a] => 4 end in f",
  "test case x | 1 => true end end",
  "case x | 1 => case y | 2 => 3 end end",
  "case x | 1 => (case y | 2 => 3 end) end",
  "let y =\ncase x\n| 1 => 2\n| 3 => 4\nend in\ny",
];

/* Where Tab is to add a missing opener, such as a `case`, it can. */
let tab_adds_each_missing_opener = (z: Zipper.t): bool =>
  List.for_all(positions(z), ~f=z =>
    switch (CompletionQuery.tab_action(z)) {
    | Some(ApplyCompletion(One(_)) as tab) => Result.is_ok(go(z, tab))
    | Some(ApplyCompletion(Next))
    | None => true
    /* Only a local edit or a single-tile plan can accept a chip. Any
       other dispatch would bypass the promise this law checks. */
    | Some(_) => false
    }
  );

/* Each program is without a `case`, an `end` and up to two more delimiters. */
let missing_case_law =
  QuickAndSlow.law(
    ~quick=5,
    ~count=150,
    "Tab adds each missing opener that is offered",
    QCheck.make(
      ~print=
        ((program, places)) =>
          state_string(without_targets(program, places)),
      QCheck.Gen.(
        oneof_list(case_programs)
        >>= (
          program => {
            let targets =
              Test_CompletionScoreboard.(targets(build(program)));
            let places = word =>
              List.filter_mapi(targets, ~f=(i, (token, _)) =>
                String.equal(token, word) ? Some(i) : None
              );
            let any = int_bound(List.length(targets) - 1);
            map(
              places => (program, places),
              flatten_list([
                oneof_list(places("case")),
                oneof_list(places("end")),
                any,
                any,
              ]),
            );
          }
        )
      ),
    ),
    ((program, places)) =>
    tab_adds_each_missing_opener(without_targets(program, places))
  );

/* Concrete text, chip payload, and result. Point placement avoids counting
   parser-created grout as a character when locating a multiline caret. */
let padding_zipper = input => {
  switch (Util.StringUtil.plain_split(input, "¦")) {
  | [before, after] =>
    let lines = String.split(before, ~on='\n');
    let point =
      Util.Point.{
        row: List.length(lines) - 1,
        col: List.length(Token.to_list(List.last_exn(lines))),
      };
    switch (MarkerParse.of_text(~root=Exp, before ++ after)) {
    | None => fail("Cannot parse " ++ input)
    | Some(z) => Test_Editing.perform(z, [Move(Point(point, None))])
    };
  | _ => fail("Expected a caret in " ++ input)
  };
};

let padding_case = (input, preview, expected) =>
  test_case(
    String.escaped(input),
    `Quick,
    () => {
      let z = padding_zipper(input);
      let chip =
        switch (CompletionQuery.chip_at_caret(z)) {
        | Some(i) => i
        | None => fail("No completion at " ++ input)
        };
      let d = List.hd_exn(chip.delimiters);
      let (before, after) = CompletionQuery.padding(z, d);
      let text =
        before
        ++ d.text
        ++ after
        ++ (
          switch (d.trailing_hole) {
          | Some(Convex) => "?"
          | Some(Concave) => "~"
          | None => ""
          }
        );
      let text =
        Token.to_list(text)
        |> List.map(~f=c => c == Token.implicit_hole_marker ? "?" : c)
        |> String.concat;
      check(string, "preview (including spaces and holes)", preview, text);
      let action =
        switch (CompletionQuery.tab_action(z)) {
        | Some(a) => a
        | None => fail("No Tab action")
        };
      let result = Test_Editing.perform(~settings, z, [action]);
      check(string, "Tab result", expected, Test_Editing.printer(result));
      /* Converting the marker must leave actual implicit grout: filling the
         hole later is an ordinary edit, never a literal ¿ token. */
      check(
        bool,
        "no marker tile",
        false,
        List.mem(
          Token.to_list(Printer.of_zipper(~holes="", result)),
          Token.implicit_hole_marker,
          ~equal=String.equal,
        ),
      );
    },
  );

let padding_tests =
  [
    /* The next token can be a delimiter of the enclosing form. */
    padding_case("let x = case(0)¦in x", "end ", "let x = case(0)end ¦in x"),
    padding_case(
      "if case[0]¦then 2 else 3",
      "end ",
      "if case[0]end ¦then 2 else 3",
    ),
    padding_case(
      "if x then case(0)¦else 3",
      "end ",
      "if x then case(0)end ¦else 3",
    ),
    padding_case("let x = case(0)¦ in x", "end", "let x = case(0)end¦ in x"),
    padding_case("(case(0)¦)", "end", "(case(0)end¦)"),
    /* End's convex right edge needs concave grout before the next
       expression; the missing scrutinee remains a convex hole. */
    padding_case(
      "case¦\nlet y = 2 in 2",
      " ? end~",
      "case ? end¦~\nlet y = 2 in 2",
    ),
    /* With a scrutinee, concave grout already separates the expressions.
       Tab retains it, so it must not be repeated in the preview. */
    padding_case(
      "case 0¦\nlet y = 2 in 2",
      " end",
      "case 0 end¦~\nlet y = 2 in 2",
    ),
    padding_case("case¦", " ? end", "case ? end¦"),
    padding_case("if true then¦", " ? else ", "if true then ? else ¦?"),
    padding_case("if true then  ¦", "? else ", "if true then  ? else ¦?"),
    padding_case("let x = 1¦", " in ?", "let x = 1 in ¦?"),
    padding_case("let x = 1  ¦", "in ?", "let x = 1  in ¦?"),
    padding_case("let x = 1¦  ", " in ?", "let x = 1 in ¦?  "),
    padding_case("(¦", ")", "()¦"),
    padding_case("[¦", "]", "[]¦"),
    padding_case("if true then 1¦", " else ?", "if true then 1 else ¦?"),
    padding_case("fun x¦", " -> ?", "fun x -> ¦?"),
    padding_case("if true then ? ¦", "else ?", "if true then ? else ¦?"),
    padding_case(
      "let x = 1¦\nlet y = 2 in y",
      " in",
      "let x = 1 in¦\nlet y = 2 in y",
    ),
    padding_case("let x =  ¦  ", "? in", "let x =  ? in¦  ?"),
    /* ¿ is an existing implicit hole; ? is an explicit hole. Both sides
       must agree even when the right hole is on the next line. */
    padding_case("if true then¦\n", " ? else", "if true then ? else¦\n?"),
    padding_case("if true then ¿ ¦\n¿", "else", "if true then ? else¦\n?"),
    padding_case("if true then ¿¦\n", " else ?", "if true then ? else ¦?\n"),
    padding_case("let x = 1¦\n¿", " in", "let x = 1 in¦\n?"),
    padding_case("let x = 1¦\n?", " in", "let x = 1 in¦\n?"),
    padding_case("let x = 1¦ ?", " in", "let x = 1 in¦ ?"),
    padding_case("if true then ¦\n?", "? else", "if true then ? else¦\n?"),
    padding_case(
      "let x = ¿ ¦\nlet y = 2 in y",
      "in",
      "let x = ? in¦\nlet y = 2 in y",
    ),
  ]
  @ List.concat_map(
      ~f=
        n => {
          let spaces = String.make(n, ' ');
          let pad = n == 0 ? " " : "";
          [
            padding_case(
              "let x =" ++ spaces ++ "¦\nlet y = 2 in y",
              pad ++ "? in",
              "let x =" ++ (n == 0 ? " " : spaces) ++ "? in¦\nlet y = 2 in y",
            ),
            padding_case(
              "if true then" ++ spaces ++ "¦\nlet y = 2 in y",
              pad ++ "? else",
              "if true then"
              ++ (n == 0 ? " " : spaces)
              ++ "? else¦\nlet y = 2 in y",
            ),
          ];
        },
      [0, 1, 2, 4],
    );

let put_down_tests = [
  test_case(
    "Completing a binding keeps the space before the newline", `Quick, () => {
    Test_EditSequence.(
      run(
        ~attempt=_ => (),
        ~observe=
          (_, key, _, after) =>
            if (key == Tab) {
              Alcotest.check(
                string,
                "only the next line changes",
                "let= \nin^^fold()",
                Test_TextField.read(zipper(after)).text,
              );
            },
        type_keys("let= \n")
        @ [Edit(Project(SetIndicated(Specific(Fold)))), Tab],
      )
    )
  }),
  test_case(
    "With no chip, Tab inserts the missing word beside selected code",
    `Quick,
    () => {
      open Test_EditSequence;
      let keys =
        type_keys("if a + b") @ [shift(Local(Left, ByToken)), Tab];
      run(
        ~attempt=_ => (),
        ~observe=
          (before, key, _, after) =>
            if (key == Tab) {
              Alcotest.check(
                Alcotest.bool,
                "fallback",
                true,
                Option.is_none(CompletionQuery.tab_action(zipper(before))),
              );
              Alcotest.check(
                Alcotest.string,
                "kept b",
                "if a +? then¦ b",
                Test_Editing.printer(Zipper.clear_buffer(zipper(after))),
              );
            },
        keys,
      );
    },
  ),
];
let tests = [
  ("TabDispatch: selection", put_down_tests),
  ("TabDispatch: padding", padding_tests),
  ("TabDispatch: curated", curated),
  ("TabDispatch: missing case", missing_case_law),
  (
    "TabDispatch: fuzz",
    [QCheck_alcotest.to_alcotest(~speed_level=`Slow, fuzz_tab)],
  ),
];
