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
  | exception _ => z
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

/* What Tab puts in at this caret, if the caret owns a chip: the whole
   delimiter, also where a prefix of it is typed */
let tab_head = (z: Zipper.t): option(string) =>
  switch (CompletionQuery.next_input(z)) {
  | None => None
  | Some((_, `Extend(text) | `ProtectHoles(text) | `Plain(text))) =>
    Some(text)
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

let missing_shards = (z: Zipper.t): int =>
  Zipper.unselect_and_zip(~erase_buffer=true, z)
  |> Segment.incomplete_tiles_deep
  |> List.sum((module Int), ~f=t =>
       List.length(Tile.missing_shard_indices(t))
     );

let show_action = (a: Action.t) =>
  switch (a) {
  | Paste(text) => Printf.sprintf("Paste %S", text)
  | ApplyCompletion(One(_)) => "ApplyCompletion(One)"
  | ApplyCompletion(Next) => "ApplyCompletion(Next)"
  | _ => "?"
  };

/* TAB FAITHFULNESS, two strengths:
   - LOCAL (default): Tab discharges the promised obligation and
     nothing else — a Paste completes exactly one missing shard (the
     text became a delimiter: not glommed into a neighbor, not a new
     stranded tile), a materialization completes at least one.
   - GLOBAL (~strict): the completed program is unchanged, i.e. the
     engine's plan is reachable by accepting THIS chip first.

   GLOBAL does not hold in general and is NOT a display/Tab defect —
   the quiver is a forecast of a heuristic completion and Tab is an
   edit, so the rest of the forecast may re-derive. Left as a KNOWN
   HOLE (andrew, 2026-09-03). What a 60-state × every-caret sweep
   found (17 strict violations), three separate causes:
   - stranded-closer pairing (9): with two or more stranded closers,
     completing one changes which span another closer's opener wraps
     (`?) x ⏎ a) ?` -> `(?) x ⏎ (a) ?`, but after the first opener
     lands the second hoists: `((?) x ⏎ a) ?`). Genuine order
     sensitivity in opener placement.
   - hole-only differences (8): the engine synthesizes a hole inside
     an empty pair (`[?]`) where typing the closer yields the empty
     literal (`[]`). Cosmetic.
   - completion-time re-indent × child-relative indentation (the
     `[ ( ⏎ i¦` pin): typing `]` closes the list, auto re-indent
     moves `i` in two spaces, and inside the list's child the
     partition heuristic counts the `(`'s indent from the child's
     start (1), not its screen column (2), so the indented `i` now
     reads as the paren's continuation: `[ (?) ⏎ i?]` becomes
     `[ ( ⏎ i)]`. Holds with re-indent off. Candidate fix: compare
     screen columns in nested partitions (untested).
   The pins below keep the first and third visible; when either
   changes, flip the pin. */
let unfaithful = (~strict=false, z: Zipper.t): option(string) =>
  switch (CompletionQuery.tab_action(z)) {
  | None => None
  | Some(a) =>
    switch (go(z, a)) {
    | Error(_)
    | exception _ =>
      Some(
        Printf.sprintf(
          "%s FAILED in:\n%s",
          show_action(a),
          state_string(z),
        ),
      )
    | Ok(z') =>
      let (m, m') = (missing_shards(z), missing_shards(z'));
      let discharged =
        switch (a) {
        | Paste(_)
        | ApplyCompletion(Next) => m' == m - 1
        | _ => m' < m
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
    | Error(_)
    | exception _ => None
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
  /* typed e: the witness grows to its delimiter */
  check_tab("stack, Enter, typed e", ~expected="else", stack_witness),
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
  /* KNOWN HOLE pins (see unfaithful): these assert the re-planning
     is still present so a change surfaces here */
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
    "KNOWN HOLE: re-indent after closing the list re-plans the paren",
    `Quick,
    () =>
    check(
      bool,
      "strict sweep still finds it",
      true,
      type_string(dedent(type_string(Zipper.init(), " [ (\n")), "i")
      |> positions
      |> List.exists(~f=z => unfaithful(~strict=true, z) != None),
    )
  ),
  /* coalescing geometry (fuzz-found): the merged bubble is drawn at
     the owned member's pin, not the group's leftmost — overlap must
     be judged there, or the redrawn bubble lands on a neighbor */
  check_sweep("overlap judged at the drawn pin", typed("(?:(?] 1")),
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
    padding_case("case ?¦", " end", "case ? end¦"),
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

/* Accepting an offer keeps every token in order. A typed delimiter prefix
   can grow to its offered spelling, and an empty pair can become one token.
   Omit whitespace (including comment indentation), implicit grout and
   probe decorations. */
let tokens = (z: Zipper.t) =>
  Zipper.unselect_and_zip(z)
  |> Test_CompletionScoreboard.tokens(~include_comments_and_projectors=true)
  |> List.concat_map(~f=t =>
       if (Token.is_comment(t)) {
         [Token.map_continuation_indents(~f=(_, _) => 0, t)];
       } else if (Token.is_empty_tuple(t)
                  || Token.is_empty_list(t)
                  || Token.is_empty_module(t)) {
         Token.to_list(t);
       } else {
         [t];
       }
     );

let rec kept_in_order = (extends, before, after) =>
  switch (before, after) {
  | ([], _) => true
  | (_, []) => false
  | ([x, ...xs], [y, ...ys]) =>
    kept_in_order(extends, x == y || extends(x, y) ? xs : before, ys)
  };

/* A prefix can only grow into a delimiter offered for that prefix. */
let extends_prefix = z => {
  let offers =
    CanonicalCompletion.for_editor(Zipper.unselect_and_zip(z)).insertions
    |> List.concat_map(~f=(i: CanonicalCompletion.insertion) => i.delimiters);
  (x, y) =>
    String.is_prefix(y, ~prefix=x)
    && List.exists(offers, ~f=(d: CanonicalCompletion.delimiter_info) =>
         d.text == y && d.typed_len == Some(String.length(x))
       );
};

/* Every token before the action still occurs in order afterwards. */
let keeps_tokens = (z, a) => {
  let result = Test_Editing.perform(~settings, z, [a]);
  let before = tokens(z);
  let after = tokens(result);
  if (a != ApplyCompletion(All) && before == after) {
    QCheck.Test.fail_reportf("Tab did nothing in %s", state_string(z));
  };
  kept_in_order(extends_prefix(z), before, after)
  || QCheck.Test.fail_reportf(
       "%s lost tokens: %s [%s] became %s [%s]",
       Action.show(a),
       state_string(z),
       String.concat(~sep=";", before),
       state_string(result),
       String.concat(~sep=";", after),
     );
};

let selected_tabs = QuickAndSlow.aim(~minimum=100, "Tabs with a selection");
let accept_offers = z => {
  let tab = CompletionQuery.tab_action(z);
  if (Option.is_some(tab) && !Selection.is_empty(z.selection)) {
    QuickAndSlow.reach(selected_tabs);
  };
  /* With no offer at the caret, the editor's Tab puts down a delimiter that
     is missing elsewhere. */
  let tab =
    Option.first_some(
      tab,
      Zipper.can_put_down(z) ? Some(Action.Put_down) : None,
    );
  keeps_tokens(z, ApplyCompletion(All))
  && Option.value_map(tab, ~default=true, ~f=keeps_tokens(z));
};

let incomplete = [|
  "if a",
  "let x = 1",
  "let x = 1 i",
  "hint",
  "(",
  "case a",
  "fun x",
  "if a th",
|];

let completion_states = ((ts, (start, left, ns))) => {
  let z = Option.value_exn(Parser.to_zipper(~root=Exp, incomplete[start]));
  let edit = (z, a) =>
    switch (go(z, a)) {
    | Ok(z) => z
    | Error(_) => z
    };
  let wrap = z =>
    edit(edit(z, Select(All)), Insert(left mod 2 == 0 ? "(" : "["));
  let program =
    left mod 2 == 0
      ? z
      : Test_Editing.perform(
          ~settings,
          Zipper.init(),
          [Paste(Test_ParserPieces.tokens_text(ts))],
        );
  let edited =
    List.fold_left(ns, ~init=program, ~f=(z, n) =>
      edit(z, Test_RoundtripFuzz.wide_action_of(n))
    );
  [wrap(z), edited, wrap(edited)];
};

let preservation =
  QuickAndSlow.law(
    ~quick=4,
    ~count=500,
    ~aims=[selected_tabs],
    "Tab and accept all keep every existing token in order",
    QCheck.pair(
      Test_ParserPieces.arb_tokens,
      Test_RoundtripFuzz.edits_of(incomplete),
    ),
    case =>
    List.for_all(completion_states(case), ~f=accept_offers)
  );

let put_down_tests = [
  test_case(
    "a delimiter put down beside selected code keeps that code",
    `Quick,
    () => {
      let z = Option.value_exn(Parser.to_zipper(~root=Exp, "if a + b"));
      let select_b = Action.Select(Resize(Local(Left, ByToken)));
      let z = Test_Editing.perform(~settings, z, [select_b, Put_down]);
      check(string, "code", "if a +? then¦ b", Test_Editing.printer(z));
    },
  ),
];

let tests = [
  ("TabDispatch: preservation", preservation),
  ("TabDispatch: put down", put_down_tests),
  ("TabDispatch: padding", padding_tests),
  ("TabDispatch: curated", curated),
  (
    "TabDispatch: fuzz",
    [QCheck_alcotest.to_alcotest(~speed_level=`Slow, fuzz_tab)],
  ),
];
