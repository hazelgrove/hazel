open Alcotest;
open Haz3lcore;
open Poly;

/* Test helpers */

/* Fmt.string, not Alcotest.string: failures print multi-line printer
   output as-is instead of as one escaped line. */
let string_testable = testable(Fmt.string, String.equal);

/* Parse a string to a segment */
let parse_segment = (s: string): option(Segment.t) => {
  /* Parser.to_segment (not bare to_zipper) strips Zipper.init's trailing
     grout, matching what the editor's sem path actually feeds completion. */
  switch (Parser.to_segment(~root=Exp, s)) {
  | exception _ => None
  | seg => seg
  };
};

let must_parse = (s: string): Segment.t => {
  switch (parse_segment(s)) {
  | Some(seg) => seg
  | None => fail("Failed to parse: " ++ s)
  };
};

/* Print segment to string with holes shown as ? */
let print_seg = (seg: Segment.t): string =>
  Printer.of_segment(~holes="?", ~concave_holes="~", seg);

/* Count incomplete tiles recursively */
let count_incomplete_deep = (seg: Segment.t): int =>
  Segment.incomplete_tiles_deep(seg) |> List.length;

/* === BUILDING BLOCK TESTS ===
 *
 * Before testing completion, let's verify Segment.reassemble and
 * Segment.regrout behave as expected.
 */

/* Create a single-shard tile from a parsed complete tile */
let make_shard = (t: Tile.t, shard_index: int): Tile.t => {
  {
    ...t,
    shards: [shard_index],
    children: [],
  };
};

/* Test Segment.reassemble: given scattered same-ID shards, combines them */
let reassemble_tests = [
  test_case(
    "reassemble: already complete",
    `Quick,
    () => {
      /* A complete tile should be unchanged */
      let seg = must_parse("let x = 1 in x");
      let result = Segment.reassemble(seg);
      let output = print_seg(result);
      check(string_testable, "unchanged", "let x = 1 in x", output);
    },
  ),
  test_case(
    "reassemble: scattered let shards",
    `Quick,
    () => {
      /* Test: parse an incomplete let, manually scatter its shard, then reassemble.
       * This simulates what our completion does: insert shards then reassemble. */

      /* Start with incomplete let: "let x = 1" (missing "in") */
      let incomplete_seg = must_parse("let x = 1");
      print_endline("Incomplete seg: " ++ print_seg(incomplete_seg));

      /* Find the incomplete let tile */
      let incomplete_tiles = Segment.incomplete_tiles(incomplete_seg);
      print_endline(
        "Incomplete tile count: "
        ++ string_of_int(List.length(incomplete_tiles)),
      );

      switch (incomplete_tiles) {
      | [] => fail("Expected incomplete tile")
      | [let_tile, ..._] =>
        print_endline(
          "Let tile shards: "
          ++ String.concat(
               ~sep=",",
               List.map(~f=string_of_int, let_tile.shards),
             ),
        );
        print_endline(
          "Let tile label: " ++ String.concat(~sep=",", Tile.label(let_tile)),
        );

        /* Create the missing shard (index 2 = "in") */
        let shard_2 = make_shard(let_tile, 2);

        /* Insert it at the end of the segment */
        let seg_with_shard = incomplete_seg @ [Piece.Tile(shard_2)];
        print_endline("Seg with shard: " ++ print_seg(seg_with_shard));

        /* Now reassemble - should combine the shards */
        let result = Segment.reassemble(seg_with_shard);
        print_endline("Reassembled: " ++ print_seg(result));

        /* Should have no incomplete tiles now */
        let incomplete_count =
          Segment.incomplete_tiles(result) |> List.length;
        check(Alcotest.int, "no incomplete tiles", 0, incomplete_count);
      };
    },
  ),
];

/* Debug test: try regrout on scattered shards */
let regrout_debug_tests = [
  test_case(
    "regrout: scattered shards",
    `Quick,
    () => {
      /* Parse incomplete let */
      let incomplete_seg = must_parse("let x = 1");
      print_endline("=== Debug: regrout on scattered shards ===");
      print_endline("Incomplete seg: " ++ print_seg(incomplete_seg));

      let incomplete_tiles = Segment.incomplete_tiles(incomplete_seg);
      switch (incomplete_tiles) {
      | [] => fail("Expected incomplete tile")
      | [let_tile, ..._] =>
        /* Create the missing shard */
        let shard_2 = make_shard(let_tile, 2);
        let seg_with_shard = incomplete_seg @ [Piece.Tile(shard_2)];
        print_endline(
          "Seg with shard (before regrout): " ++ print_seg(seg_with_shard),
        );

        /* Try regrout */
        print_endline("Calling regrout((Convex, Convex), seg_with_shard)...");
        let regrouted = Segment.regrout((Convex, Convex), seg_with_shard);
        print_endline("After regrout: " ++ print_seg(regrouted));

        check(Alcotest.bool, "regrout succeeded", true, true);
      };
    },
  ),
  test_case(
    "regrout: linebreak case debug",
    `Quick,
    () => {
      /* Parse the linebreak case */
      let seg = must_parse("let a = 1\na");
      print_endline("=== Debug: linebreak case ===");
      print_endline("Parsed seg: " ++ print_seg(seg));
      print_endline("Piece count: " ++ string_of_int(List.length(seg)));

      /* Show each piece */
      List.iteri(
        ~f=
          (i, p) => {
            let desc =
              switch (p) {
              | Piece.Tile(t) =>
                "Tile(" ++ String.concat(~sep=",", Tile.label(t)) ++ ")"
              | Piece.Grout(g) =>
                "Grout(" ++ (g.shape == Convex ? "Convex" : "Concave") ++ ")"
              | Piece.Secondary(s) =>
                "Secondary("
                ++ (Secondary.is_linebreak(s) ? "linebreak" : "other")
                ++ ")"
              | Piece.Projector(_) => "Projector"
              };
            print_endline("  [" ++ string_of_int(i) ++ "]: " ++ desc);
          },
        seg,
      );

      /* Run completion and show result */
      let result =
        CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp, seg);
      print_endline("Completed: " ++ print_seg(result.completed_seg));

      check(Alcotest.bool, "debug", true, true);
    },
  ),
  test_case(
    "debug: nested let case",
    `Quick,
    () => {
      /* Parse the nested let case */
      let seg = must_parse("let a = 1 in\nlet b = 1\na + b");
      print_endline("=== Debug: nested let case ===");
      print_endline("Full segment: " ++ print_seg(seg));
      print_endline(
        "Top-level piece count: " ++ string_of_int(List.length(seg)),
      );

      /* Look at the structure */
      List.iteri(
        ~f=
          (i, p) => {
            switch (p) {
            | Piece.Tile(t) =>
              print_endline(
                "  ["
                ++ Int.to_string(i)
                ++ "]: Tile("
                ++ String.concat(~sep=",", Tile.label(t))
                ++ ") shards=["
                ++ String.concat(
                     ~sep=",",
                     List.map(~f=string_of_int, t.shards),
                   )
                ++ "] children="
                ++ string_of_int(List.length(t.children))
                ++ " is_complete="
                ++ string_of_bool(Tile.is_complete(t)),
              );
              /* Print each child */
              List.iteri(
                ~f=
                  (ci, child) => {
                    print_endline(
                      "    child["
                      ++ Int.to_string(ci)
                      ++ "]: "
                      ++ print_seg(child),
                    )
                  },
                t.children,
              );
            | Piece.Secondary(s) =>
              print_endline(
                "  ["
                ++ Int.to_string(i)
                ++ "]: Secondary("
                ++ (Secondary.is_linebreak(s) ? "linebreak" : "space/other")
                ++ ")",
              )
            | _ => print_endline("  [" ++ string_of_int(i) ++ "]: other")
            }
          },
        seg,
      );

      /* Test partition_segment on the TOP-LEVEL segment */
      print_endline("\n=== Testing partition_segment on top-level ===");
      let partitions = CanonicalCompletion.partition_segment(seg);
      print_endline(
        "Partition count: " ++ string_of_int(List.length(partitions)),
      );
      List.iteri(
        ~f=
          (i, (subseg, incomplete)) => {
            print_endline("  Partition " ++ string_of_int(i) ++ ":");
            print_endline("    content: " ++ print_seg(subseg));
            print_endline(
              "    incomplete: " ++ string_of_int(List.length(incomplete)),
            );
            List.iter(
              ~f=
                (t: Tile.t) => {
                  print_endline(
                    "      - "
                    ++ String.concat(~sep=",", Tile.label(t))
                    ++ " shards=["
                    ++ String.concat(
                         ~sep=",",
                         List.map(~f=string_of_int, t.shards),
                       )
                    ++ "]",
                  )
                },
              incomplete,
            );
          },
        partitions,
      );

      /* Run full completion */
      let result =
        CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp, seg);
      print_endline("\n=== Final result ===");
      print_endline("Completed: " ++ print_seg(result.completed_seg));

      check(Alcotest.bool, "debug", true, true);
    },
  ),
];

/* Test Segment.regrout: explore its behavior */
let regrout_tests = [
  test_case(
    "regrout: explore behavior",
    `Quick,
    () => {
      let concave = Nib.Shape.concave();

      /* Test 1: Incomplete binary op with different outer shapes */
      let seg1 = must_parse("1 +");
      print_endline("=== Test 1: 1 + with different contexts ===");
      print_endline("Before: " ++ print_seg(seg1));
      print_endline(
        "  regrout(Convex,Convex): "
        ++ print_seg(Segment.regrout((Convex, Convex), seg1)),
      );
      print_endline(
        "  regrout(Convex,Concave): "
        ++ print_seg(Segment.regrout((Convex, concave), seg1)),
      );
      print_endline(
        "  regrout(Concave,Convex): "
        ++ print_seg(Segment.regrout((concave, Convex), seg1)),
      );
      print_endline(
        "  regrout(Concave,Concave): "
        ++ print_seg(Segment.regrout((concave, concave), seg1)),
      );

      /* Test 2: Empty segment */
      print_endline("=== Test 2: empty segment ===");
      print_endline(
        "  regrout(Convex,Convex): "
        ++ print_seg(Segment.regrout((Convex, Convex), [])),
      );
      print_endline(
        "  regrout(Concave,Concave): "
        ++ print_seg(Segment.regrout((concave, concave), [])),
      );

      /* Test 3: What if we manually add grout then reassemble? */
      let incomplete_let = must_parse("let x = 1");
      let let_tile = List.hd_exn(Segment.incomplete_tiles(incomplete_let));
      let shard_2 = make_shard(let_tile, 2);
      let grout: Piece.t = Grout(Grout.mk(Convex));

      /* Try: incomplete_let @ [shard_2, grout] */
      let with_shard_and_grout =
        incomplete_let @ [Piece.Tile(shard_2), grout];
      print_endline("=== Test 3: let x = 1 + in shard + grout ===");
      print_endline(
        "Before reassemble: " ++ print_seg(with_shard_and_grout),
      );
      let reassembled = Segment.reassemble(with_shard_and_grout);
      print_endline("After reassemble: " ++ print_seg(reassembled));

      check(Alcotest.bool, "completed", true, true);
    },
  ),
];

/* === TEST INFRASTRUCTURE ===
 *
 * We test completion with two modes:
 * - insert_separators=true: Adds spaces where tokens would jam together (readable)
 * - insert_separators=false: No added whitespace (minimal, for semantics)
 *
 * Most tests use the readable version. A few tests verify both versions
 * produce structurally equivalent results.
 */

type completion_test = {
  name: string,
  input: string,
  expected: string, /* Expected output with insert_separators=true */
  expected_no_sep: option(string) /* Expected without separators, if different */
};

/* Helper to create test that doesn't differ with/without separators */
let test = (~name, ~input, ~expected): completion_test => {
  name,
  input,
  expected,
  expected_no_sep: None,
};

/* Helper for tests where the no-separator version differs */
let test_sep = (~name, ~input, ~expected, ~expected_no_sep): completion_test => {
  name,
  input,
  expected,
  expected_no_sep: Some(expected_no_sep),
};

/* === PHASE 1 TESTS: Current Behavior / Baseline ===
 *
 * These verify our test infrastructure works with already-complete syntax.
 */

let baseline_tests = [
  test(
    ~name="complete let unchanged",
    ~input="let x = 1 in x",
    ~expected="let x = 1 in x",
  ),
  test(~name="variable unchanged", ~input="x", ~expected="x"),
  test(~name="binary op unchanged", ~input="1 + 2", ~expected="1 + 2"),
  test(
    ~name="complete fun unchanged",
    ~input="fun x -> x",
    ~expected="fun x -> x",
  ),
  test(
    ~name="complete parens unchanged",
    ~input="(1 + 2)",
    ~expected="(1 + 2)",
  ),
];

/* === PHASE 2 TESTS: Single Incomplete Tile (Trailing) ===
 *
 * Each test has one incomplete tile missing trailing delimiter(s).
 * The completion should:
 * 1. Add the missing delimiter(s)
 * 2. Add holes where the delimiter expects content
 * 3. Optionally add separator whitespace for readability
 */

let trailing_single_tests = [
  /* Let expressions */
  test_sep(
    ~name="let missing in",
    ~input="let x = 1",
    ~expected="let x = 1 in ?",
    ~expected_no_sep="let x = 1in?",
  ),
  test_sep(
    ~name="let missing = and in",
    ~input="let x",
    ~expected="let x = ? in ?",
    ~expected_no_sep="let x=?in?",
  ),
  /* Functions */
  test_sep(
    ~name="fun missing arrow",
    ~input="fun x",
    ~expected="fun x -> ?",
    ~expected_no_sep="fun x->?",
  ),
  /* Parentheses - no hole needed, convex-convex */
  test(~name="open paren", ~input="(1", ~expected="(1)"),
  test(~name="open paren with expr", ~input="(1 + 2", ~expected="(1 + 2)"),
  /* List literals - no hole needed */
  test(~name="open bracket", ~input="[1", ~expected="[1]"),
  test(~name="open bracket multi", ~input="[1, 2", ~expected="[1, 2]"),
  /* If expressions */
  test_sep(
    ~name="if missing else",
    ~input="if true then 1",
    ~expected="if true then 1 else ?",
    ~expected_no_sep="if true then 1else?",
  ),
  test_sep(
    ~name="if missing then and else",
    ~input="if true",
    ~expected="if true then ? else ?",
    ~expected_no_sep="if truethen?else?",
  ),
  /* Case expressions - end is convex, no hole */
  test_sep(
    ~name="case missing end",
    ~input="case x | A => 1",
    ~expected="case x | A => 1 end",
    ~expected_no_sep="case x | A => 1end",
  ),
  /* Type alias */
  test_sep(
    ~name="type missing in",
    ~input="type t = Int",
    ~expected="type t = Int in ?",
    ~expected_no_sep="type t = Intin?",
  ),
];

/* === PHASE 3 TESTS: Multiple Incomplete Tiles ===
 *
 * When multiple tiles are incomplete, we complete from the outside in
 * (or left to right at the same level), then recurse into children.
 */

let multi_incomplete_tests = [
  /* Nested: let containing incomplete fun */
  test_sep(
    ~name="let with incomplete fun inside",
    ~input="let f = fun x",
    ~expected="let f = fun x -> ? in ?",
    ~expected_no_sep="let f = fun x->?in?",
  ),
  /* Nested: incomplete fun and let, column-0 content on next line.
   * The fun is completed in the let's child (gets hole for fun body).
   * f(1) becomes the let body since shapes fit (no hole needed). */
  test(
    ~name="let with incomplete fun followed by application on next line",
    ~input={|let f = fun x
f(1)|},
    ~expected={|let f = fun x->?in
f(1)|},
  ),
  /* Sibling: inner let inside outer let's definition */
  test_sep(
    ~name="nested lets",
    ~input="let x = let y = 1",
    ~expected="let x = let y = 1 in ? in ?",
    ~expected_no_sep="let x = let y = 1in?in?",
  ),
  /* Parens containing incomplete let */
  test_sep(
    ~name="let inside open paren",
    ~input="(let x = 1",
    ~expected="(let x = 1 in ?)",
    ~expected_no_sep="(let x = 1in?)",
  ),
  /* Fun inside fun - outer is complete if arrow is there */
  test_sep(
    ~name="incomplete fun inside complete fun",
    ~input="fun x -> fun y",
    ~expected="fun x -> fun y -> ?",
    ~expected_no_sep="fun x -> fun y->?",
  ),
  /* Deeply nested */
  test_sep(
    ~name="three levels deep",
    ~input="let x = (let y = fun z",
    ~expected="let x = (let y = fun z -> ? in ?) in ?",
    ~expected_no_sep="let x = (let y = fun z->?in?)in?",
  ),
  /* Multiple at same level - two open parens */
  test(~name="two open parens", ~input="((1", ~expected="((1))"),
];

/* === PHASE 4 TESTS: Linebreak Sensitivity ===
 *
 * Partition heuristics:
 * 1. BLANK LINE: Two consecutive linebreaks always partition (if incomplete before)
 * 2. RELATIVE INDENT: After a linebreak, if content's indent is ≤ the incomplete
 *    tile's indent, partition there (if incomplete before)
 *
 * The relative indent heuristic interprets same-or-lesser indented content
 * after incomplete syntax as user intent to start something new.
 * This subsumes the old "zero indent" case: incomplete at col 0, content at
 * col 0 means 0 ≤ 0 → partition.
 */

let linebreak_tests = [
  /* === Zero-indent: column-0 content triggers partition === */
  /* Single linebreak followed by var at column 0 - partition.
   * The body is empty (no hole printed) because content is separate. */
  test(
    ~name="let then linebreak then var at column 0 - partition",
    ~input={|let a = 1
a|},
    ~expected={|let a = 1in
a|},
  ),
  /* Same with different names */
  test(
    ~name="let then linebreak then var at column 0",
    ~input={|let x = 1
y|},
    ~expected={|let x = 1in
y|},
  ),
  /* fun followed by column-0 content */
  test(
    ~name="fun then linebreak then var at column 0",
    ~input={|fun x
y|},
    ~expected={|fun x->
y|},
  ),
  /* === Zero-indent: indented content does NOT partition === */
  /* Linebreak followed by spaces then content - no partition. The
   * missing delimiter junction-drops at the unique concave-grout
   * junction (def=1, body=y) instead of absorbing y as a multihole. */
  test(
    ~name="let then linebreak then indented var - no partition",
    ~input={|let x = 1
  y|},
    ~expected={|let x = 1
  iny|},
  ),
  /* fun with indented body - arrow junction-drops before it */
  test(
    ~name="fun then linebreak then indented var - no partition",
    ~input={|fun x
  y|},
    ~expected={|fun x
  ->y|},
  ),
  /* Mixed: some indented, some at column 0.
   * body is indented (no partition there), next is at col 0 (partition) */
  test(
    ~name="fun with indented body then column-0 content",
    ~input={|let f = fun x
  body
next|},
    ~expected={|let f = fun x
  ->bodyin
next|},
  ),
  /* === Blank line tests (existing behavior preserved) === */
  /* Blank line (two consecutive linebreaks) - always partitions */
  test(
    ~name="let then blank line then var",
    ~input={|let x = 1

y|},
    ~expected={|let x = 1in

y|},
  ),
  /* Two lets with single linebreak: second let at column 0 triggers partition.
   * Each let is completed independently with empty body (no hole printed). */
  test(
    ~name="two lets on separate lines",
    ~input={|let x = 1
let y = 2|},
    ~expected={|let x = 1in
let y = 2in?|},
  ),
  /* Two lets separated by blank line: both get completed */
  test(
    ~name="two lets separated by blank line",
    ~input={|let x = 1

let y = 2|},
    ~expected={|let x = 1in

let y = 2in?|},
  ),
  /* Four segments separated by blank lines: all should get completed.
   * Tests recursive handling of multiple blank-line splits.
   * Each let becomes nested in the previous one's body. */
  test(
    ~name="four lets separated by blank lines",
    ~input={|let a = 1

let b = 2

let c = 3

let d = 4|},
    ~expected={|let a = 1in

let b = 2in

let c = 3in

let d = 4in?|},
  ),
  /* Mix of complete and incomplete segments separated by blank lines.
   * Grout (~) inserted between complete `let a` and incomplete `let b`
   * because both are Convex and need Concave grout between them. */
  test(
    ~name="mixed complete and incomplete with blank lines",
    ~input={|let a = 1 in a

let b = 2

let c = 3 in c|},
    ~expected={|let a = 1 in a

~let b = 2in

let c = 3 in c|},
  ),
  /* Complete let followed by incomplete let, then column-0 content.
   * The incomplete let is INSIDE the body of the complete let.
   * Should partition at `a + b` and complete `let b = 1` with `in`. */
  test(
    ~name="complete let with nested incomplete let then column-0",
    ~input={|let a = 1 in
let b = 1
a + b|},
    ~expected={|let a = 1 in
let b = 1in
a + b|},
  ),
  /* === RELATIVE INDENT: Same indent triggers partition ===
   * When an incomplete tile is at some positive column, content at the
   * same indentation level should partition (not be absorbed). */
  /* Incomplete let at col 4, followed by let at col 4 → partition.
   * This is the key case for typing a new let inside a function body.
   * The pattern hole ? is needed because `let` has no pattern. */
  test(
    ~name="indented incomplete let then same-indent let - partition",
    ~input={|fun x ->
    let
    let a = 1 in a|},
    ~expected={|fun x ->
    let?=?in
    let a = 1 in a|},
  ),
  /* Incomplete let at col 4, followed by var at col 4 → partition */
  test(
    ~name="indented incomplete let then same-indent var - partition",
    ~input={|fun x ->
    let
    y|},
    ~expected={|fun x ->
    let?=?in
    y|},
  ),
  /* Incomplete let at col 4, followed by MORE indented content → NO partition.
   * The more-indented content becomes the pattern of the let. */
  test(
    ~name="indented incomplete let then more-indented var - no partition",
    ~input={|fun x ->
    let
      y|},
    ~expected={|fun x ->
    let
      y=?in?|},
  ),
  /* Inside complete fun, incomplete fun, then same-indent content.
   * Uses fun (not let) to avoid the inner form stealing the outer "in".
   * Tests that partitioning works inside children of complete tiles.
   * The partitioned content becomes a sibling, not absorbed into the fun body. */
  test(
    ~name="complete fun body with incomplete fun then same-indent",
    ~input={|let f = fun x ->
  fun y
  body
in f(1)|},
    ~expected={|let f = fun x ->
  fun y->
  body
in f(1)|},
  ),
  /* Incomplete fun at col 4, content also at col 4 → partition.
   * The inner fun can't steal "->" from outer let.
   * Content at same indent is partitioned as sibling. */
  test(
    ~name="indented incomplete fun then same-indent content - partition",
    ~input={|let x =
    fun y
    z
in x|},
    ~expected={|let x =
    fun y->
    z
in x|},
  ),
];

/* === TEST RUNNERS ===
 *
 * For now, we only run baseline tests until completion is implemented.
 * The test cases above serve as documentation and specification.
 */

let run_baseline_tests =
  baseline_tests
  |> List.map(~f=({ name, input, expected, _ }) =>
       test_case(
         name,
         `Quick,
         () => {
           let seg = must_parse(input);
           let output = print_seg(seg);
           check(string_testable, name, expected, output);
         },
       )
     );

let run_completion_tests = (tests: list(completion_test)) =>
  tests
  |> List.map(~f=({ name, input, expected, expected_no_sep }) => {
       /* Use expected_no_sep if available, otherwise expected */
       let expected_output = Option.value(expected_no_sep, ~default=expected);
       test_case(
         name,
         `Quick,
         () => {
           let seg = must_parse(input);
           let result =
             CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp, seg);
           let output = print_seg(result.completed_seg);
           check(string_testable, name, expected_output, output);

           /* Verify no incomplete tiles remain */
           check(
             Alcotest.int,
             "no incomplete",
             0,
             count_incomplete_deep(result.completed_seg),
           );
         },
       );
     });

/* === Phase 5 golden tests: leading, middle, wraps, interplay ===
 * These document the completion heuristics:
 * - leading openers insert at the start of the closer's left-operand
 *   span in the partition skel (maximal absorption, bounded by
 *   enclosing structure); same-position ties open later-closers
 *   outermost.
 * - middle gaps fill in place: content keeps its opening-shard slot,
 *   new slots get holes.
 * - orphaned rule chains wrap in a synthesized case/end. */
let leading_tests = [
  test(~name="unopened paren", ~input="1, 2)", ~expected="(1, 2)"),
  test(~name="unopened bracket", ~input="1, 2]", ~expected="[1, 2]"),
  test(
    ~name="two unopened parens: later closer opens outermost",
    ~input="1) + 2)",
    ~expected="((1) + 2)",
  ),
  test_sep(
    ~name="opener bounded by enclosing prefix form",
    ~input="let a = 1,2]",
    ~expected="let a = [1,2] in ?",
    ~expected_no_sep="let a = [1,2]in?",
  ),
  /* Partitioning at the unindented x leaves the juxtaposition's concave
     grout dangling at the first partition's edge; it must be dropped or
     the non-convex partition degrades opener placement to line start
     (and x stays unbound) */
  test_sep(
    ~name="opener placement across partition boundary",
    ~input="let a = 1,2]\na",
    ~expected="let a = [1,2] in\na",
    ~expected_no_sep="let a = [1,2]in\na",
  ),
  test(
    ~name="leading and trailing interplay",
    ~input="(1, 2]",
    ~expected="([1, 2])",
  ),
  /* #2820: the maximal span `map : Int, Int -> Int` crosses the `:`,
     and a paren there would make the pattern `(map : ...)` with the
     trailing `-> Int` dangling. The largest WELL-FORMED placement is
     after the `:`. */
  test(
    ~name="deleted annotation paren restores after the colon",
    ~input="let map : Int, Int -> Int) -> Int = 1 in map",
    ~expected="let map : (Int, Int -> Int) -> Int = 1 in map",
  ),
  /* The annotation ends at this closer, so the maximal span wins. */
  test(
    ~name="deleted pattern paren still wraps the annotation",
    ~input="let map : Int, Int -> Int) = 1 in map",
    ~expected="let (map : Int, Int -> Int) = 1 in map",
  ),
  /* the clamp is not `)`-specific: a `]` closer restores after the `:` */
  test(
    ~name="deleted annotation bracket restores after the colon",
    ~input="let map : Int, Int -> Int] -> Int = 1 in map",
    ~expected="let map : [Int, Int -> Int] -> Int = 1 in map",
  ),
  /* ...and in a case-rule pattern annotation */
  test(
    ~name="deleted annotation paren restores after the colon in case rule",
    ~input="case 1 | x : Int, Int -> Int) -> Int => 1 end",
    ~expected="case 1 | x : (Int, Int -> Int) -> Int => 1 end",
  ),
  test(
    ~name="second annotated pattern",
    ~input="let x:?,?)->?,y:?=? in x",
    ~expected="let x:(?,?)->?,y:?=? in x",
  ),
  test(
    ~name="cons pattern",
    ~input="case [] | x:Int,Int)->Int::xs => 1 | _ => 0 end",
    ~expected="case [] | x:(Int,Int)->Int::xs => 1 | _ => 0 end",
  ),
  test(
    ~name="folded binder",
    ~input="let ^^fold(x):A,B)->C=0 in x",
    ~expected="let ^^fold(x):(A,B)->C=0 in x",
  ),
  test(
    ~name="folded type",
    ~input="let x:^^fold(A),B)->C=0 in x",
    ~expected="let x:(^^fold(A),B)->C=0 in x",
  ),
  test(
    ~name="implicit type hole",
    ~input="let x:,B)->C=0 in x",
    ~expected="let x:(?,B)->C=0 in x",
  ),
  test(
    ~name="arrow before a literal pattern",
    ~input="case ? | x:Int,Int)->Int,0 => 1 | _ => 0 end",
    ~expected="case ? | x:(Int,Int)->Int,0 => 1 | _ => 0 end",
  ),
  test(
    ~name="list domain before a boolean pattern",
    ~input="case ? | x:Int,Int]->Int,true => 1 | _ => 0 end",
    ~expected="case ? | x:[Int,Int]->Int,true => 1 | _ => 0 end",
  ),
  test(
    ~name="second annotation keeps its binder",
    ~input="let x:Int,y:Int,Int)->Int=? in x",
    ~expected="let x:Int,y:(Int,Int)->Int=? in x",
  ),
  /* negative: no inner start makes the tail well-formed, so the maximal
     placement is kept */
  test(
    ~name="deleted annotation paren keeps maximal span when none fits",
    ~input="let map : Int, Int) + 1 = 1 in map",
    ~expected="let (map : Int, Int) + 1 = 1 in map",
  ),
];

let middle_tests = [
  test_sep(
    ~name="let missing equals",
    ~input="let x in 2",
    ~expected="let x = ? in 2",
    ~expected_no_sep="let x =?in 2",
  ),
  test_sep(
    ~name="if missing then",
    ~input="if true else 2",
    ~expected="if true then ? else 2",
    ~expected_no_sep="if true then?else 2",
  ),
];

/* Orphaned rule chains only exist with REAL ["|","=>"] rule tiles,
 * which typing cannot produce outside a case (sort-driven expansion):
 * typed bare `1 | A => 2` is standalone |, => token tiles — an
 * unknown-operator juxtaposition handled by the op-lexeme machinery
 * (stuck application), NOT wrappable without fusing two tiles into one
 * (open design: two-id provenance). The wrappable state arises from
 * edits: cutting case/end off a complete match. Construct it here by
 * extracting the case tile's child from a complete parse. */
let orphan_rules_seg = (src: string): Segment.t => {
  let seg = must_parse(src);
  switch (
    seg
    |> List.find(~f=(p: Piece.t) =>
         switch (p) {
         | Tile(t) => Tile.is_case(t)
         | _ => false
         }
       )
  ) {
  | Some(Tile(t)) => List.hd_exn(t.children)
  | _ => fail("no case tile in: " ++ src)
  };
};

let wrap_seg_tests = [
  (
    "orphaned rule (edit-derived)",
    "case 1 | A => 2 end",
    " case1 | A => 2end ",
  ),
  (
    "orphaned rule chain (edit-derived)",
    "case 1 | A => 2 | B => 3 end",
    " case1 | A => 2 | B => 3end ",
  ),
];

let run_wrap_seg_tests =
  wrap_seg_tests
  |> List.map(~f=((name, src, expected)) =>
       test_case(
         name,
         `Quick,
         () => {
           let seg = orphan_rules_seg(src);
           let result =
             CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp, seg);
           let output = print_seg(result.completed_seg);
           check(string_testable, name, expected, output);
           check(
             Alcotest.int,
             "no incomplete",
             0,
             count_incomplete_deep(result.completed_seg),
           );
         },
       )
     );

/* Typed bare rules: standalone token tiles; completion is a no-op and
 * the chain lives on as a stuck unknown-op application. Documented. */
let wrap_tests = [
  test(
    ~name="typed bare rules: no wrap",
    ~input="1 | A => 2",
    ~expected="1 | A => 2",
  ),
];

/* === Junction drops (middle shards) + sort-frontier clipping === */
let junction_tests = [
  test_sep(
    ~name="let missing equals drops at junction",
    ~input="let x 1 in 2",
    ~expected="let x = 1 in 2",
    ~expected_no_sep="let x =1 in 2",
  ),
  test_sep(
    ~name="if missing then drops at junction",
    ~input="if true 1 else 2",
    ~expected="if true then 1 else 2",
    ~expected_no_sep="if true then1 else 2",
  ),
  test_sep(
    ~name="ambiguous junctions fall back to everything-left",
    ~input="let x y 1 in 2",
    ~expected="let x y 1 = ? in 2",
    ~expected_no_sep="let x ~y ~1 =?in 2",
  ),
];

let frontier_tests = [
  test_sep(
    ~name="fun arrow clips before let (inline)",
    ~input="fun x let y = 1 in y",
    ~expected="fun x -> let y = 1 in y",
    ~expected_no_sep="fun x-> let y = 1 in y",
  ),
  test_sep(
    ~name="fun arrow clips before indented let line",
    ~input="fun x\n  let y = 1 in y",
    ~expected="fun x ->\n  let y = 1 in y",
    ~expected_no_sep="fun x->\n  let y = 1 in y",
  ),
  test_sep(
    ~name="type in clips at typ frontier",
    ~input="type T = Int\n  2",
    ~expected="type T = Int in\n  2",
    ~expected_no_sep="type T = Intin\n  2",
  ),
  test_sep(
    ~name="exp slots never clip; junction drop still applies",
    ~input="let x = 1\n  2",
    ~expected="let x = 1\n  in 2",
    ~expected_no_sep="let x = 1\n  in2",
  ),
];

/* === Trailing junction drops (concave-right shards fill unique
   sort-legal junctions; closers excluded; ambiguity falls back) === */
let trailing_junction_tests = [
  test_sep(
    ~name="deleted else restored at junction",
    ~input="if true then 1 2",
    ~expected="if true then 1 else 2",
    ~expected_no_sep="if true then 1 else2",
  ),
  test_sep(
    ~name="deleted in restored at junction",
    ~input="let x = 1 2",
    ~expected="let x = 1 in 2",
    ~expected_no_sep="let x = 1 in2",
  ),
  test_sep(
    ~name="then drops at unique junction, else still appends",
    ~input="if true 1",
    ~expected="if true then 1 else ?",
    ~expected_no_sep="if true then1else?",
  ),
  test_sep(
    ~name="ambiguous junctions: no drop",
    ~input="if true then 1 2 3",
    ~expected="if true then 1 2 3 else ?",
    ~expected_no_sep="if true then 1 ~2 ~3else?",
  ),
  test_sep(
    ~name="closers never junction-drop",
    ~input="[1 2",
    ~expected="[1 2]",
    ~expected_no_sep="[1 ~2]",
  ),
  test_sep(
    ~name="junction drop across linebreak",
    ~input="let x = 1\n2",
    ~expected="let x = 1 in\n2",
    ~expected_no_sep="let x = 1in\n2",
  ),
];

/* === Prefix-token witnesses (backspaced delimiters) === */
let prefix_witness_tests = [
  test_sep(
    ~name="i in operator position completes to in",
    ~input="let x = 1 i 2",
    ~expected="let x = 1 in 2",
    ~expected_no_sep="let x = 1 in 2",
  ),
  test_sep(
    ~name="e in operator position completes to else",
    ~input="if true then 1 e 2",
    ~expected="if true then 1 else 2",
    ~expected_no_sep="if true then 1 else 2",
  ),
  test_sep(
    ~name="non-matching prefix is not a witness",
    ~input="let x = 1 e 2",
    ~expected="let x = 1 e 2 in ?",
    ~expected_no_sep="let x = 1 e 2in?",
  ),
];

/* === Case arbitration + rule walls ===
   Edit-derived states (deleting delimiter chars in the editor differs
   from text-parse: an unclosed paren ABSORBS following rules at parse
   time, while editor deletion leaves them as siblings). */
let destruct_l = Action.Destruct(Local(Left, ByChar));
let edit_complete = (acts: list(Action.t)): string => {
  let z = Test_Editing.perform(Zipper.init(), acts);
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  let result = CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp, seg);
  print_seg(result.completed_seg);
};
let edit_case = (~name, ~acts, ~expected) =>
  test_case(name, `Quick, () =>
    check(string_testable, name, expected, edit_complete(acts))
  );

/* `case fun in |` leaves an orphan `|` at a sort where Rule has no row.
   With a childless mold there, completion's remold and MakeTerm indexed
   past its inner sorts: Invalid_argument("List.nth_exn ...") (formerly
   Failure("nth")). */
let nth_crash_acts = () =>
  Test_Editing.string_to_ltr_actions("case fun in ")
  @ Test_Editing.string_to_ltr_actions("|");
let nth_crash_tests = [
  test_case(
    "case fun in bar: completion does not crash",
    `Quick,
    () => {
      let z = Test_Editing.perform(Zipper.init(), nth_crash_acts());
      let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
      let result =
        CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp, seg);
      let out = print_seg(result.completed_seg);
      /* concrete: the orphan `|` materializes a full case (fun body,
         one rule), instead of crashing in remold. */
      check(
        string_testable,
        "completed segment",
        "case fun in->? |?=>?end",
        out,
      );
    },
  ),
  test_case(
    "case fun in bar: sem term (statics path) does not crash",
    `Quick,
    () => {
      let z = Test_Editing.perform(Zipper.init(), nth_crash_acts());
      /* the exact crash site: live statics calls MakeTerm.from_zip_for_sem
         unguarded; before the fix this raised
         Invalid_argument("List.nth_exn ...") (formerly Failure("nth")) */
      let term = MakeTerm.from_zip_for_sem(z, ~root=Sort.Exp).term;
      let shown = Language.Exp.show(term);
      /* pin the shape: a Match, not some other bad parse */
      check(
        Alcotest.bool,
        "sem term is a Match",
        true,
        String.is_substring(shown, ~substring="Match"),
      );
    },
  ),
  test_case(
    "case fun in bar: typing on through the rule does not crash",
    `Quick,
    () => {
      let z =
        Test_Editing.perform(
          Zipper.init(),
          Test_Editing.string_to_ltr_actions("case fun in | x => 1 end"),
        );
      check(
        string_testable,
        "buffer",
        "case fun in | x => 1 end¦",
        Test_Editing.printer(z),
      );
    },
  ),
  test_case(
    "stray rule at non-Exp sort: completion ignores it",
    `Quick,
    () => {
      /* A misplaced Compound(Rule) tile carries stored sort Any while its
         fallback mold has out = Rul. At a non-Exp sort (e.g. Mod),
         completion leaves the stray rule untouched rather than wrapping
         or crashing on it. */
      let stray_rule =
        Piece.mk_tile(
          Form.classify_label(Sort.Mod, ["|", "=>"]),
          [[Piece.mk_tile(Form.classify_label(Sort.Pat, ["x"]), [])]],
        );
      let seg = [
        Piece.mk_tile(Form.classify_label(Sort.Exp, ["1"]), []),
        stray_rule,
        Piece.mk_tile(Form.classify_label(Sort.Exp, ["2"]), []),
      ];
      let result =
        CanonicalCompletion.complete_segment_deep(~sort=Sort.Mod, seg);
      check(
        Alcotest.int,
        "no insertions",
        0,
        List.length(result.insertions),
      );
      check(
        Alcotest.int,
        "no shard records",
        0,
        List.length(result.shard_records),
      );
      check(
        string_testable,
        "segment unchanged (no case wrap)",
        "1|x=>2",
        print_seg(result.completed_seg),
      );
    },
  ),
  test_case(
    "stray rule walls off an incomplete opener (Tile.is_case_rule)",
    `Quick,
    () => {
      /* A misplaced rule tile (form = Compound(Rule), stored sort = Any)
         is recognized by Tile.is_case_rule, so completion of a preceding
         incomplete opener stops before the stray rule instead of
         swallowing it. */
      let stray_rule =
        Piece.mk_tile(
          Form.classify_label(Sort.Exp, ["|", "=>"]),
          [[Piece.mk_tile(Form.classify_label(Sort.Pat, ["x"]), [])]],
        );
      let open_paren =
        Piece.Tile({
          id: Id.mk(),
          form: Form.Compound(Parens),
          sort: Sort.Exp,
          shards: [0],
          children: [],
        });
      let seg = [
        open_paren,
        Piece.mk_tile(Form.classify_label(Sort.Exp, ["1"]), []),
        stray_rule,
        Piece.mk_tile(Form.classify_label(Sort.Exp, ["2"]), []),
      ];
      let result =
        CanonicalCompletion.complete_segment_deep(~sort=Sort.Rul, seg);
      check(
        string_testable,
        "paren closes before stray rule",
        "(1)|x=>2",
        print_seg(result.completed_seg),
      );
    },
  ),
  test_case(
    "stray rule inside if-without-else: else stops before rule",
    `Quick,
    () => {
      let seg = must_parse("case 1 | 1 => if true then 2  3 | _ => 4 end");
      let result =
        CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp, seg);
      check(
        string_testable,
        "if completes before stray rule",
        "case 1 | 1 => if true then 2  ~3else? | _ => 4 end",
        print_seg(result.completed_seg),
      );
    },
  ),
  test_case(
    "a middle hole avoids IDs held outside the incomplete tile",
    `Quick,
    () => {
      /* A materialized hole can outlive the delimiter that introduced it.
         Give its ID to the enclosing piece, outside this recursive call. */
      let play = text => {
        let child = must_parse(text);
        let tile = List.hd_exn(Segment.incomplete_tiles_deep(child));
        let taken = Id.next(tile.id);
        let seg = [
          Piece.Tile({
            id: taken,
            form: Form.Compound(Parens),
            sort: Sort.Exp,
            shards: [0, 1],
            children: [child],
          }),
        ];
        let ids = () =>
          CanonicalCompletion.complete_segment_deep(~sort=Exp, seg).
            completed_seg
          |> Segment.IDs.all;
        let completed = ids();
        check(int, text, 1, List.count(completed, ~f=Id.equal(taken)));
        check(
          bool,
          "fresh hole",
          true,
          List.mem(completed, Id.next(taken), ~equal=Id.equal),
        );
        check(
          bool,
          "stable hole",
          true,
          List.equal(Id.equal, completed, ids()),
        );
      };
      play("let x in 2");
      play("if true else 2");
    },
  ),
  test_case(
    "case wrap avoids colliding with an existing materialized case ID",
    `Quick,
    () => {
      /* Regression: Materialize.all keeps the synthetic case wrap ID
         Id.next(rule.id). If a later edit separates the case opener from
         its rule across a blank line and breaks `end`, partition 1 completes
         the original case while partition 2 wraps the rule — reusing
         Id.next(rule.id) caused Segment.reassemble -> Tile.reassemble to
         fail with shards=[0;1;0;1]. */
      let rule_id = Id.mk();
      let wrap_id = Id.next(rule_id);
      let rule_tile =
        Piece.Tile({
          id: rule_id,
          form: Form.Compound(Rule),
          sort: Sort.Rul,
          shards: [0, 1],
          children: [
            [Piece.mk_tile(Form.classify_label(Sort.Pat, ["1"]), [])],
          ],
        });
      let broken_case =
        Piece.Tile({
          id: wrap_id,
          form: Form.Compound(Case),
          sort: Sort.Exp,
          shards: [0],
          children: [],
        });
      let nl = () => Piece.mk_secondary(Id.mk(), Token.linebreak);
      let seg = [
        broken_case,
        Piece.mk_tile(Form.classify_label(Sort.Exp, ["x"]), []),
        nl(),
        nl(),
        Piece.mk_tile(Form.classify_label(Sort.Exp, ["y"]), []),
        rule_tile,
        Piece.mk_tile(Form.classify_label(Sort.Exp, ["2"]), []),
      ];
      let result =
        CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp, seg);
      /* A case that was not there before has no shards of its own. */
      check(
        list(bool),
        "one new case, with an ID of its own",
        [true],
        List.filter(
          result.shard_records, ~f=(r: CanonicalCompletion.shard_record) =>
          List.is_empty(r.original_shards)
        )
        |> List.map(~f=(r: CanonicalCompletion.shard_record) =>
             !Id.equal(r.tile_id, wrap_id)
           ),
      );
      check(
        Alcotest.bool,
        "no incomplete tiles remain",
        true,
        List.is_empty(Segment.incomplete_tiles_deep(result.completed_seg)),
      );
      let result2 =
        CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp, seg);
      check(
        bool,
        "the same cases in a second completion",
        true,
        List.equal(
          Id.equal,
          List.map(result.shard_records, ~f=r => r.tile_id),
          List.map(result2.shard_records, ~f=r => r.tile_id),
        ),
      );
    },
  ),
];

let case_repair_tests = [
  test_sep(
    ~name="deleted end: single case, no wrap double-fire",
    ~input="case x | 1 => 2",
    ~expected="case x | 1 => 2 end",
    ~expected_no_sep="case x | 1 => 2end",
  ),
];

let case_repair_edit_tests = [
  edit_case(
    ~name="broken case head: cas witnesses case, exact restore",
    ~acts=Test_Editing.mk("case¦ x | 1 => 2 end") @ [destruct_l],
    ~expected="case x | 1 => 2 end",
  ),
  edit_case(
    ~name="deleted closer stops at rule wall",
    ~acts=Test_Editing.mk("case go(e1)¦ | 1 => 2 end") @ [destruct_l],
    ~expected="case go(e1) | 1 => 2 end",
  ),
  edit_case(
    ~name="deleted second bar restored at its junction",
    ~acts=Test_Editing.mk("case x | 1 => 2 |¦ 3 => 4 end") @ [destruct_l],
    ~expected="case x | 1 => 2 | 3 => 4 end",
  ),
  edit_case(
    ~name="deleted first bar restored at scrutinee junction",
    ~acts=Test_Editing.mk("case x |¦ 1 => 2 end") @ [destruct_l],
    ~expected="case x | 1 => 2 end",
  ),
];

/* === Entry experience (typed through the edit pipeline) ===
   The motivating flows for trailing completion: adding a new let
   between existing definitions, and starting a definition inside a
   function body. Guards the entry experience against heuristic
   additions.

   RE-JUDGED 2026-07-27 (indentation consumes the completion's
   partitioner): a flush-written following definition is a SIBLING —
   the new let's `in` junction-drops at the chain boundary and the
   rest of the program does NOT shift right. The old expectation
   (`let b` re-indented to 2) was the wrapping read of the retired
   absorb-everything walk; inserting a definition mid-program should
   not re-indent everything below it. */
let entry_experience_tests = [
  edit_case(
    ~name="new let typed between existing definitions",
    ~acts=
      Test_Editing.mk("let a = 1 in\n¦let b = 2 in\nb")
      @ Test_Editing.string_to_ltr_actions("let x = 3\n"),
    ~expected="let a = 1 in\nlet x = 3in\nlet b = 2 in\nb",
  ),
  edit_case(
    ~name="new let typed at start of fun body",
    /* mk types the newline with auto-indent. The new binding and the
       expression below it are siblings at that same body indent. */
    ~acts=
      Test_Editing.mk("let f = fun q ->\n¦q * 2 in\nf(1)")
      @ Test_Editing.string_to_ltr_actions("let y = 1\n"),
    ~expected="let f = fun q ->\n  let y = 1in\n  q * 2 in\nf(1)",
  ),
];

/* === Leading witnesses: a >=2-char token at the opener position of
   a tile expecting that opener completes in place (the tile's
   surviving shards carry the expectation; no mold gate exists in
   operand position, so length >= 2 is the residual protection) === */
/* Sort- and position-aware symbolic witnesses: `-`/`=` have no
   legitimate non-label mold at the slot's sort AND position, so they
   can only be broken `->`/`=>` prefixes there. (`-` does out at Pat
   since #2419, but only as a prefix, so it stays illegitimate after
   a complete pattern.) */
let symbolic_witness_tests = [
  edit_case(
    ~name="deleted > of ->: dash witnesses arrow in Pat slot",
    ~acts=Test_Editing.mk("let f = fun x ->¦ x * 2 in f(3)") @ [destruct_l],
    ~expected="let f = fun x -> x * 2 in f(3)",
  ),
  edit_case(
    ~name="deleted > of =>: equals witnesses rule arrow",
    ~acts=Test_Editing.mk("case x | 1 =>¦ 2 end") @ [destruct_l],
    ~expected="case x | 1 => 2 end",
  ),
  edit_case(
    ~name="genuine minus beyond the frontier is not eaten",
    /* both dashes now sit in the witness region (the Pat frontier no
       longer clips at the first one), so the leftmost rule is what
       keeps the body's real minus */
    ~acts=Test_Editing.mk("let f = fun x ->¦ x - 2 in f(1)") @ [destruct_l],
    ~expected="let f = fun x -> x - 2 in f(1)",
  ),
  /* OUT OF SCOPE: the Typ arrow `->` is a single-token operator
     form, not a shard of a multi-token tile — no remnant exists to
     EXPECT it, and witnesses are expectation-gated by design.
     Broken operators are TyDi/backpack territory. */
];

/* Opener line-walls: deleted form heads stay on their line.
   Expecteds are raw prints (spliced openers glue: ` letb`). */
let opener_wall_tests = [
  edit_case(
    ~name="fully-deleted second let stays on its line",
    ~acts=
      Test_Editing.mk("let a = 1 in\nlet¦ b = a + 2 in\na + b")
      @ [destruct_l, destruct_l, destruct_l],
    ~expected="let a = 1 in\n letb = a + 2 in\na + b",
  ),
  edit_case(
    ~name="fully-deleted if below a let stays on its line",
    ~acts=
      Test_Editing.mk("let a = 1 in\nif¦ a < 2 then a else a + 1")
      @ [destruct_l, destruct_l],
    ~expected="let a = 1 in\n ifa < 2 then a else a + 1",
  ),
  edit_case(
    ~name="fully-deleted case below a let stays on its line",
    ~acts=
      Test_Editing.mk("let t = 1 in\ncase¦ t\n| 1 => 2\n| _ => 3\nend")
      @ [destruct_l, destruct_l, destruct_l, destruct_l],
    ~expected="let t = 1 in\n caset\n| 1 => 2\n| _ => 3\nend",
  ),
  edit_case(
    ~name="multiline bracket absorption is not walled",
    /* line 2 starts with an operand, not a prefix form: the opener
       keeps its maximal-left span across the linebreak */
    ~acts=Test_Editing.mk("[¦1 +\n2]") @ [destruct_l],
    ~expected="[1+\n  2]",
  ),
  edit_case(
    ~name="inline paren around a let keeps its maximal reading",
    /* no linebreak between the let and the broken paren: no wall */
    ~acts=Test_Editing.mk("(¦let a = 1 in a)") @ [destruct_l],
    ~expected="(let a = 1 in a)",
  ),
];

let leading_witness_tests = [
  edit_case(
    ~name="typ witnesses type",
    ~acts=Test_Editing.mk("type¦ T = Int in 2") @ [destruct_l],
    ~expected="type T = Int in 2",
  ),
  /* REGRESSION GUARD (andrew report): the witness must fire with
     complete definitions ABOVE the broken one — the opener span is
     maximal-left, so a first-piece-only check missed the witness and
     spliced the opener at program start, absorbing everything */
  edit_case(
    ~name="second let's witness fires past the first definition",
    ~acts=
      Test_Editing.mk("let a = 1 in\nlet¦ b = a + 2 in\na + b")
      @ [destruct_l],
    ~expected="let a = 1 in\nlet b = a + 2 in\na + b",
  ),
  edit_case(
    ~name="type below a let witnesses in place",
    ~acts=
      Test_Editing.mk("let a = 1 in\ntype¦ T = Int in\na") @ [destruct_l],
    ~expected="let a = 1 in\ntype T = Int in\na",
  ),
  edit_case(
    ~name="le witnesses let",
    ~acts=Test_Editing.mk("let¦ x = 1 in x") @ [destruct_l],
    ~expected="let x = 1 in x",
  ),
  edit_case(
    ~name="fu witnesses fun",
    ~acts=Test_Editing.mk("fun¦ q -> q") @ [destruct_l],
    ~expected="fun q -> q",
  ),
  /* REGRESSION GUARD: a condition variable named i must not be eaten
     as an if-witness when the whole `if` is deleted (length gate) */
  edit_case(
    ~name="single-char var i survives a deleted if",
    ~acts=Test_Editing.mk("if¦ i then 1 else 2") @ [destruct_l, destruct_l],
    ~expected=" ifi then 1 else 2",
  ),
  /* REGRESSION GUARD: the witness is the broken keyword, never the
     following content, even when both share letters. Exact since the
     prefix-mold table was restricted to non-leading delimiters (`c`
     no longer molds as an operator in the broken buffer). */
  edit_case(
    ~name="scrutinee starting with same letters is preserved",
    ~acts=Test_Editing.mk("case¦ c | 1 => 2 end") @ [destruct_l],
    ~expected="case c | 1 => 2 end",
  ),
  /* (A) corroborated single-char witness: deleting the f of if
     leaves i AGAINST JUNCTION DEBRIS — absorbed, exact restore */
  edit_case(
    ~name="corroborated i witnesses if",
    ~acts=Test_Editing.mk("if¦ x < 3 then 1 else 2") @ [destruct_l],
    ~expected="if x < 3 then 1 else 2",
  ),
  /* fresh prefix with NO expecting tile: completion stays silent
     (materializing a whole form from a token is TyDi's job) */
  edit_case(
    ~name="fresh cas conjures nothing",
    ~acts=Test_Editing.string_to_ltr_actions("cas 1"),
    ~expected="cas ~1",
  ),
];

/* Provenance: leading-prefix masks reprint the typed prefix token and
   its junction debris just as the buffer has them. */
let leading_witness_roundtrip_tests = [
  Alcotest.test_case(
    "broken type head: reprint text",
    `Quick,
    () => {
      let z =
        Test_Editing.perform(
          Zipper.init(),
          Test_Editing.mk("type¦ T = Int in 2") @ [destruct_l],
        );
      let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
      let result =
        CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp, seg);
      let masks = CanonicalCompletion.masks_of_records(result.shard_records);
      let term = MakeTerm.go_impl(~masks, result.completed_seg).term;
      let seg2 = Test_ExpToSegment.exp_to_segment_roundtrip(term);
      check(string_testable, "buffer", "typ~ T = Int in 2", print_seg(seg));
      check(
        string_testable,
        "reprint",
        "typ~ T = Int in 2",
        print_seg(seg2),
      );
    },
  ),
];

/* === Continuation lines + closer witnesses (multiline case/if) === */
let continuation_tests = [
  edit_case(
    ~name="deleted d of multiline end: en witnesses past the rules",
    ~acts=
      Test_Editing.mk("let t = 1 in\ncase t\n| 1 => 2\n| _ => 3\nend¦")
      @ [destruct_l],
    ~expected="let t = 1 in\ncase t\n| 1 => 2\n| _ => 3\nend",
  ),
  /* no witness left: end appends after the rules (the emptied last
     line's linebreak partitions off; splice-glue cosmetics) */
  edit_case(
    ~name="fully deleted multiline end appends after the rules",
    ~acts=
      Test_Editing.mk("let t = 1 in\ncase t\n| 1 => 2\n| _ => 3\nend¦")
      @ [destruct_l, destruct_l, destruct_l],
    ~expected="let t = 1 in\ncase t\n| 1 => 2\n| _ => 3end\n",
  ),
  edit_case(
    ~name="multiline els witnesses else",
    ~acts=
      Test_Editing.mk("let a = 1 in\nif a < 2 then a\nelse¦ a + 1")
      @ [destruct_l],
    ~expected="let a = 1 in\nif a < 2 then a\nelse a + 1",
  ),
  edit_case(
    ~name="inline en witnesses end",
    ~acts=Test_Editing.mk("case t | 1 => 2 end¦") @ [destruct_l],
    ~expected="case t | 1 => 2 end",
  ),
];

/* Joint satisfiability: end+in double deletion restores exactly
   (endin adjacency is print glue). */
let dbl_del_inline =
  Test_Editing.mk("let f = case x | 1 => 2 | 3 => 4 end in¦ f")
  @ [destruct_l, destruct_l]
  @ Test_Editing.mv_l(1)
  @ [destruct_l, destruct_l, destruct_l];
let probe_raw = (acts: list(Action.t)): string => {
  let z = Test_Editing.perform(Zipper.init(), acts);
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  let inc = Segment.incomplete_tiles_deep(seg);
  let tiles =
    List.filter_map(
      ~f=
        (pc: Piece.t) =>
          switch (pc) {
          | Tile(t) =>
            Some(
              Printf.sprintf(
                "%s[%s]",
                String.concat(Tile.effective_label(t)),
                String.concat(
                  ~sep=",",
                  List.map(~f=string_of_int, t.shards),
                ),
              ),
            )
          | Grout(g) => Some(g.shape == Convex ? "?" : "~")
          | _ => None
          },
      seg,
    );
  Printf.sprintf(
    "%s | top: %s | inc: %d",
    print_seg(seg),
    String.concat(~sep=" ", tiles),
    List.length(inc),
  );
};
let probe_case = (~name, ~acts, ~expected) =>
  test_case(name, `Quick, () =>
    check(string_testable, name, expected, probe_raw(acts))
  );
/* Reassociation guards: delete + retype the l of a NON-FIRST let
   must re-pair with its orphaned =/in (rescan matches singletons
   only; the fallback must try the sibling scope). */
let probe_tests = [
  probe_case(
    ~name="second-let delete+retype l reassociates",
    ~acts=
      Test_Editing.mk("let f = 1 in\nl¦et g = 2 in\nf + g")
      @ [destruct_l, Action.Insert("l")],
    ~expected=
      "let f = 1 in\nlet g = 2 in\nf + g | top: let=in[0,1,2] let=in[0,1,2] f[0] +[0] g[0] | inc: 0",
  ),
  probe_case(
    ~name="first-let delete+retype l reassociates (control)",
    ~acts=
      Test_Editing.mk("l¦et f = 1 in\nf + 1")
      @ [destruct_l, Action.Insert("l")],
    ~expected=
      "let f = 1 in\nf + 1 | top: let=in[0,1,2] f[0] +[0] 1[0] | inc: 0",
  ),
];
/* Hole-minimizing append, semi-only (2026-09 round): a closer stops
   before a span-final trailing SEQUENCE SEPARATOR when content
   follows — the semi legitimately binds across the boundary. */
let probe2_tests = [
  edit_case(
    ~name="deleted test-end stops before the semicolon",
    ~acts=
      Test_Editing.mk("test 1 == 1 end¦;\ntest 2 == 2 end;\n3")
      @ [destruct_l, destruct_l, destruct_l],
    ~expected="test 1 == 1end ;\ntest 2 == 2 end;\n3",
  ),
];
/* Print the insertion list: delimiters per record (+-joined) in list
   order, |-separated across records — coalescing and ordering are
   what these pin */
let probe_ins = (acts: list(Action.t)): string => {
  let z = Test_Editing.perform(Zipper.init(), acts);
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  let r = CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp, seg);
  r.insertions
  |> List.map(~f=(i: CanonicalCompletion.insertion) =>
       i.delimiters
       |> List.map(~f=(d: CanonicalCompletion.delimiter_info) => d.text)
       |> String.concat(~sep="+")
     )
  |> String.concat(~sep=" | ");
};
let ins_case = (~name, ~acts, ~expected) =>
  test_case(name, `Quick, () =>
    check(string_testable, name, expected, probe_ins(acts))
  );
let delete_keyword = (keyword, rest) => [
  Action.Paste(keyword ++ rest),
  Move(Start),
  Destruct(Local(Right, ByToken)),
];

let seek_keyword = (keyword: string, z: Zipper.t): Zipper.t => {
  let rec seek = (z: Zipper.t) =>
    switch (snd(z.relatives.siblings)) {
    | [Piece.Tile(t), ..._]
        when
          Tile.is_definition_form(t)
          && Tile.has_end(Left, t)
          && String.equal(Tile.token(t, 0), keyword) => z
    | _ =>
      seek(Test_Editing.perform(z, [Action.Move(Local(Right, ByToken))]))
    };
  seek(z);
};

let delete_next_keyword = (keyword: string, z: Zipper.t): Zipper.t =>
  Test_Editing.perform(
    seek_keyword(keyword, z),
    [Action.Destruct(Local(Right, ByToken))],
  );

let complete_zipper = (z: Zipper.t) =>
  z
  |> Zipper.unselect_and_zip(~erase_buffer=true)
  |> CanonicalCompletion.for_editor;

let delete_keyword_in = (~prefix="", keyword, rest): Zipper.t => {
  let z =
    Test_Editing.perform(
      Zipper.init(),
      [Action.Paste(prefix ++ keyword ++ rest), Move(Start)],
    );
  delete_next_keyword(keyword, z);
};

let insertion_texts =
    (r: CanonicalCompletion.completion_result): list(string) =>
  List.map(r.insertions, ~f=(i: CanonicalCompletion.insertion) =>
    i.delimiters
    |> List.map(~f=(d: CanonicalCompletion.delimiter_info) => d.text)
    |> String.concat(~sep="+")
  );

/* Tile labels, shards, and sorts outside folded syntax, so completion
   checks catch sort drift without penalizing a fold's preserved sort. */
let rec sorts_outside_folds = (seg: Segment.t): string =>
  List.filter_map(
    seg,
    ~f=
      fun
      | Piece.Secondary(_)
      | Grout(_) => None
      | Projector({ kind, syntax, _ }) =>
        Some(
          ProjectorCore.Kind.name(kind)
          ++ "("
          ++ print_seg(
               EditingPrelude.holes_first(Piece.unparenthesize(syntax)),
             )
          ++ ")",
        )
      | Tile(t) => {
          let label = String.concat(~sep="", Tile.label(t));
          let shards =
            t.shards |> List.map(~f=string_of_int) |> String.concat(~sep=",");
          let children =
            List.map(t.children, ~f=sorts_outside_folds)
            |> String.concat(~sep=";");
          Some(
            label
            ++ ":"
            ++ Language.Sort.show(t.sort)
            ++ "["
            ++ shards
            ++ "]"
            ++ (String.equal(children, "") ? "" : "{" ++ children ++ "}"),
          );
        },
  )
  |> String.concat(~sep=" ");

let complete_acts = (acts: list(Action.t)) =>
  Test_Editing.perform(Zipper.init(), acts) |> complete_zipper;

/* Without an operand, deleting the keyword must offer exactly what
   typing the remaining text offers. Neither reading revives a definition. */
let deleted_opener_in = (~prefix="", keyword, rest) => {
  let fresh =
    complete_acts(Test_Editing.string_to_ltr_actions(prefix ++ rest));
  let deleted = complete_zipper(delete_keyword_in(~prefix, keyword, rest));
  check(
    list(string),
    "same insertions as fresh text",
    insertion_texts(fresh),
    insertion_texts(deleted),
  );
  /* A fold retains the sort of its hidden syntax when its enclosing
     definition disappears. Compare the visible completion, holes, and
     tile sorts outside folds. */
  let visible = seg => print_seg(EditingPrelude.holes_first(seg));
  check(
    string_testable,
    "same completion",
    visible(fresh.completed_seg),
    visible(deleted.completed_seg),
  );
  check(
    string_testable,
    "same sorts outside folds",
    sorts_outside_folds(fresh.completed_seg),
    sorts_outside_folds(deleted.completed_seg),
  );
};

let deleted_opener = (keyword, rest) => deleted_opener_in(keyword, rest);

let definition_openers = {
  let per_keyword =
    List.concat_map(
      ["let", "type", "module", "theorem"],
      ~f=keyword => {
        let empty = [
          "=in",
          "= in",
          " = #comment# in ",
          " ? = ? in ?",
          " = ^^fold(?) in",
          " = in; 1",
        ];
        let occupied = [
          " x = in",
          " = 1 in",
          " = in x",
          " = ^^probe(1) in",
          " = ^^fold(1) in",
        ];
        let speed = rest => keyword == "let" || rest == "=in" ? `Quick : `Slow;
        List.map(empty, ~f=rest =>
          test_case("delete empty " ++ keyword ++ rest, speed(rest), () =>
            deleted_opener(keyword, rest)
          )
        )
        @ List.map(occupied, ~f=rest =>
            test_case("restore " ++ keyword ++ rest, speed(rest), () =>
              check(
                string_testable,
                "offer the deleted keyword",
                keyword,
                probe_ins(delete_keyword(keyword, rest)),
              )
            )
          );
      },
    );
  let targeted =
    [
      test_case(
        "delete empty let in module preserves following declaration sorts",
        `Quick,
        () =>
        deleted_opener_in(~prefix="{ ", "let", " = in; let y = 1 }")
      ),
      test_case("delete empty let after binary plus matches fresh", `Quick, () =>
        deleted_opener_in(~prefix="1 + ", "let", " = in")
      ),
      test_case(
        "delete empty let after binary minus matches fresh", `Quick, () =>
        deleted_opener_in(~prefix="1 - ", "let", " = in")
      ),
      test_case("delete empty let after fun matches fresh", `Quick, () =>
        deleted_opener_in(~prefix="fun x -> ", "let", " = in")
      ),
      test_case("delete empty let after if-then matches fresh", `Quick, () =>
        deleted_opener_in(~prefix="if a then ", "let", " = in")
      ),
      test_case("delete empty let after if-else matches fresh", `Quick, () =>
        deleted_opener_in(~prefix="if a then 1 else ", "let", " = in")
      ),
      test_case("delete empty let before case rule matches fresh", `Quick, () =>
        deleted_opener_in(
          ~prefix="case x | 1 => ",
          "let",
          " = in | 2 => 2 end",
        )
      ),
      test_case("delete empty let without equals matches fresh", `Quick, () =>
        deleted_opener("let", " in")
      ),
      test_case(
        "delete empty let without equals after binary plus matches fresh",
        `Quick,
        () =>
        deleted_opener_in(~prefix="1 + ", "let", " in")
      ),
      test_case("restore occupied let without equals", `Quick, () =>
        check(
          string_testable,
          "offer let and equals",
          "let+=",
          probe_ins(delete_keyword("let", " x in")),
        )
      ),
      test_case(
        "delete empty let in labeled tuple entry matches fresh", `Quick, () =>
        deleted_opener_in(~prefix="(a = ", "let", " = in)")
      ),
      test_case(
        "delete empty type after non-tpat tuple element matches fresh",
        `Quick,
        () =>
        deleted_opener_in(~prefix="1, ", "type", " = in")
      ),
      test_case(
        "delete empty let after binder-compatible comma element matches fresh",
        `Quick,
        () =>
        deleted_opener_in(~prefix="a, ", "let", " = in")
      ),
      test_case(
        "delete empty let after binder-compatible cons element matches fresh",
        `Quick,
        () =>
        deleted_opener_in(~prefix="1 :: ", "let", " = in")
      ),
      test_case("delete empty let in derivation matches fresh", `Quick, () =>
        deleted_opener_in(~prefix="of_prop ", "let", " = in end")
      ),
      test_case(
        "delete empty let without in in derivation matches fresh", `Quick, () =>
        deleted_opener_in(~prefix="of_prop ", "let", " = end")
      ),
      test_case(
        "delete empty let before judgment arrow in derivation matches fresh",
        `Quick,
        () =>
        deleted_opener_in(~prefix="of_jdmt ", "let", " = in => Int end")
      ),
      test_case("restore occupied let in derivation", `Quick, () => {
        List.iter(
          [
            " x = in end",
            " = 1 in end",
            " = in x end",
            " x : Int -> ? = in end",
          ],
          ~f=rest => {
            let deleted =
              complete_zipper(
                delete_keyword_in(~prefix="of_prop ", "let", rest),
              );
            check(
              list(string),
              "offer let for of_prop let" ++ rest,
              ["let"],
              insertion_texts(deleted),
            );
          },
        )
      }),
      test_case(
        "delete empty let char-by-char matches fresh",
        `Quick,
        () => {
          let fresh =
            complete_acts(Test_Editing.string_to_ltr_actions(" = in"));
          let deleted =
            complete_acts([
              Action.Paste("let = in"),
              Move(Start),
              Move(Local(Right, ByToken)),
              destruct_l,
              destruct_l,
              destruct_l,
            ]);
          check(
            list(string),
            "same insertions as fresh text",
            insertion_texts(fresh),
            insertion_texts(deleted),
          );
          check(
            string_testable,
            "same sorts outside folds",
            sorts_outside_folds(fresh.completed_seg),
            sorts_outside_folds(deleted.completed_seg),
          );
        },
      ),
      test_case("delete occupied let char-by-char restores let", `Quick, () =>
        check(
          string_testable,
          "offer let",
          "let",
          probe_ins(
            Test_Editing.mk("let¦ x = 1 in x")
            @ [destruct_l, destruct_l, destruct_l],
          ),
        )
      ),
      test_case(
        "select and delete enclosing opener with empty definition matches fresh",
        `Quick,
        () => {
          let check_sel_del = (text, n_chars, remaining) => {
            let fresh =
              complete_acts(Test_Editing.string_to_ltr_actions(remaining));
            let deleted =
              complete_acts(
                [Action.Paste(text), Move(Start)]
                @ List.init(n_chars, ~f=_ =>
                    Action.Select(Resize(Local(Right, ByChar)))
                  )
                @ [Destruct(Local(Left, ByChar))],
              );
            check(
              list(string),
              text ++ " -> same insertions as fresh",
              insertion_texts(fresh),
              insertion_texts(deleted),
            );
            check(
              string_testable,
              text ++ " -> same sorts outside folds",
              sorts_outside_folds(fresh.completed_seg),
              sorts_outside_folds(deleted.completed_seg),
            );
          };
          check_sel_del("(let = in)", 4, " = in)");
          check_sel_del("{ let = in }", 5, " = in }");
          /* Enclosing `if ... then ... else 1` keeps its own `if+then`
             recovery, but the empty `let` inside must not offer `let`. */
          let del_if_let =
            complete_acts(
              [Action.Paste("if a then let = in else 1"), Move(Start)]
              @ List.init(13, ~f=_ =>
                  Action.Select(Resize(Local(Right, ByChar)))
                )
              @ [Destruct(Local(Left, ByChar))],
            );
          check(
            list(string),
            "if a then let = in else 1 offers only if+then",
            ["if+then"],
            insertion_texts(del_if_let),
          );
          /* Nested `let = let = in in`: selecting outer `let =` and inner `let` */
          let del_nested_let =
            complete_acts(
              [Action.Paste("let = let = in in"), Move(Start)]
              @ List.init(7, ~f=_ =>
                  Action.Select(Resize(Local(Right, ByToken)))
                )
              @ [Destruct(Local(Left, ByChar))],
            );
          let fresh_nested =
            complete_acts(Test_Editing.string_to_ltr_actions(" = in in"));
          check(
            list(string),
            "let = let = in in -> same insertions as fresh",
            insertion_texts(fresh_nested),
            insertion_texts(del_nested_let),
          );
          check(
            string_testable,
            "let = let = in in -> same sorts outside folds",
            sorts_outside_folds(fresh_nested.completed_seg),
            sorts_outside_folds(del_nested_let.completed_seg),
          );
        },
      ),
      test_case(
        "select and delete opener with partial binder or value restores opener",
        `Quick,
        () => {
          let del_partial_binder =
            complete_acts(
              [Action.Paste("let xy = in"), Move(Start)]
              @ List.init(5, ~f=_ =>
                  Action.Select(Resize(Local(Right, ByChar)))
                )
              @ [Destruct(Local(Left, ByChar))],
            );
          let del_opener_only =
            complete_zipper(delete_keyword_in("let", " y = in"));
          check(
            list(string),
            "let xy = in deleting 'let x' offers let",
            ["let"],
            insertion_texts(del_partial_binder),
          );
          check(
            list(string),
            "matches opener-only deletion on let y = in",
            insertion_texts(del_opener_only),
            insertion_texts(del_partial_binder),
          );
          let del_partial_val =
            complete_acts(
              [Action.Paste("let = 12 in"), Move(Start)]
              @ List.init(5, ~f=_ =>
                  Action.Select(Resize(Local(Right, ByToken)))
                )
              @ [
                Action.Select(Resize(Local(Right, ByChar))),
                Destruct(Local(Left, ByChar)),
              ],
            );
          check(
            list(string),
            "let = 12 in deleting 'let = 1' offers let and =",
            ["let+="],
            insertion_texts(del_partial_val),
          );
          /* Manually probed partial operands still restore the opener
             without carrying the probe onto the cut remainder. */
          let del_probed_binder =
            Test_Editing.perform(
              Zipper.init(),
              [
                Action.Paste("let xy = in"),
                Move(Start),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
                Probe(ToggleManual),
                Move(Start),
              ]
              @ List.init(5, ~f=_ =>
                  Action.Select(Resize(Local(Right, ByChar)))
                )
              @ [Destruct(Local(Left, ByChar))],
            );
          check(
            list(string),
            "probed let xy = in deleting 'let x' offers let",
            ["let"],
            insertion_texts(complete_zipper(del_probed_binder)),
          );
          check(
            bool,
            "probed remainder y does not inherit the manual probe",
            false,
            List.exists(
              Segment.ids(Zipper.unselect_and_zip(del_probed_binder)),
              ~f=Zipper.has_manual(del_probed_binder),
            ),
          );
          let del_probed_val =
            Test_Editing.perform(
              Zipper.init(),
              [
                Action.Paste("let = 12 in"),
                Move(Start),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
                Probe(ToggleManual),
                Move(Start),
              ]
              @ List.init(5, ~f=_ =>
                  Action.Select(Resize(Local(Right, ByToken)))
                )
              @ [
                Action.Select(Resize(Local(Right, ByChar))),
                Destruct(Local(Left, ByChar)),
              ],
            );
          check(
            list(string),
            "probed let = 12 in deleting 'let = 1' offers let and =",
            ["let+="],
            insertion_texts(complete_zipper(del_probed_val)),
          );
          let del_probed_str =
            Test_Editing.perform(
              Zipper.init(),
              [
                Action.Paste("let = \"ab\" in"),
                Move(Start),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
                Probe(ToggleManual),
                Move(Start),
              ]
              @ List.init(8, ~f=_ =>
                  Action.Select(Resize(Local(Right, ByChar)))
                )
              @ [Destruct(Local(Left, ByChar))],
            );
          check(
            list(string),
            "probed let = \"ab\" in deleting 'let = \"a' offers let and =",
            ["let+="],
            insertion_texts(complete_zipper(del_probed_str)),
          );
        },
      ),
      test_case(
        "partial boundary cut classifies surviving post-edit text",
        `Quick,
        () => {
          let cut_prefix = (src, n_chars) =>
            Test_Editing.perform(
              Zipper.init(),
              [Action.Paste(src), Move(Start)]
              @ List.init(n_chars, ~f=_ =>
                  Action.Select(Resize(Local(Right, ByChar)))
                )
              @ [Destruct(Local(Left, ByChar))],
            );
          /* Cutting a hole token (?a) down to an identifier (a) offers the
             definition opener, including when ?a carried a manual probe. */
          check(
            list(string),
            "let ?a = in deleting 5 chars offers let",
            ["let"],
            insertion_texts(complete_zipper(cut_prefix("let ?a = in", 5))),
          );
          check(
            list(string),
            "let = ?a in deleting 'let = ?' offers let and =",
            ["let+="],
            insertion_texts(complete_zipper(cut_prefix("let = ?a in", 8))),
          );
          check(
            list(string),
            "let = ??? in deleting 'let =' offers let and =",
            ["let+="],
            insertion_texts(complete_zipper(cut_prefix("let = ??? in", 6))),
          );
          let del_probed_hole =
            Test_Editing.perform(
              Zipper.init(),
              [
                Action.Paste("let ?a = in"),
                Move(Start),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
                Probe(ToggleManual),
                Move(Start),
              ]
              @ List.init(5, ~f=_ =>
                  Action.Select(Resize(Local(Right, ByChar)))
                )
              @ [Destruct(Local(Left, ByChar))],
            );
          check(
            list(string),
            "probed let ?a = in deleting 'let ?' offers let",
            ["let"],
            insertion_texts(complete_zipper(del_probed_hole)),
          );
          check(
            bool,
            "probed ?a remainder a does not inherit the manual probe",
            false,
            List.exists(
              Segment.ids(Zipper.unselect_and_zip(del_probed_hole)),
              ~f=Zipper.has_manual(del_probed_hole),
            ),
          );
          /* Cutting an occupied token down to 'in', '=', '??', or '?' leaves
             no content and matches typing the remaining text fresh. */
          List.iter(
            [
              ("let xin = in", 5, "in = in"),
              ("let = xin in", 8, "in in"),
              ("let = == in", 9, "= in"),
              ("let = != in", 9, "= in"),
              ("let = <= in", 9, "= in"),
              ("let = >= in", 9, "= in"),
              ("let = ??? in", 8, "?? in"),
              ("let = ??? in", 9, "? in"),
            ],
            ~f=((src, n_chars, fresh_src)) => {
              let deleted = complete_zipper(cut_prefix(src, n_chars));
              let fresh =
                complete_acts(Test_Editing.string_to_ltr_actions(fresh_src));
              check(
                list(string),
                src ++ " -> offers nothing",
                [],
                insertion_texts(deleted),
              );
              check(
                list(string),
                src ++ " -> same insertions as fresh " ++ fresh_src,
                insertion_texts(fresh),
                insertion_texts(deleted),
              );
              check(
                string_testable,
                src ++ " -> same sorts outside folds as fresh " ++ fresh_src,
                sorts_outside_folds(fresh.completed_seg),
                sorts_outside_folds(deleted.completed_seg),
              );
            },
          );
        },
      ),
      test_case(
        "deleting opener then last operand in a second edit releases definition (F15)",
        `Quick,
        () => {
          let check_two_step = (src, prefix_moves, del_rest) => {
            let z1 =
              Test_Editing.perform(
                Zipper.init(),
                [Action.Paste(src), Move(Start)],
              )
              |> delete_next_keyword("let");
            let z2 = Test_Editing.perform(z1, prefix_moves @ del_rest);
            check(
              list(string),
              src ++ " -> offers nothing after second edit",
              [],
              insertion_texts(complete_zipper(z2)),
            );
          };
          check_two_step(
            "let x = in",
            [Action.Move(Local(Right, ByChar))],
            [Action.Destruct(Local(Right, ByToken))],
          );
          check_two_step(
            "let = 1 in",
            [
              Action.Move(Local(Right, ByToken)),
              Move(Local(Right, ByToken)),
              Move(Local(Right, ByToken)),
              Move(Local(Right, ByToken)),
            ],
            [Action.Destruct(Local(Right, ByToken))],
          );
          check_two_step(
            "let = in x",
            [Action.Move(End)],
            [Action.Destruct(Local(Left, ByToken))],
          );
          check_two_step(
            "a, let x = in",
            [Action.Move(Local(Right, ByChar))],
            [Action.Destruct(Local(Right, ByToken))],
          );
        },
      ),
      test_case(
        "select and delete opener together with sole binder matches fresh",
        `Quick,
        () => {
          let fresh =
            complete_acts(Test_Editing.string_to_ltr_actions(" = in"));
          let deleted =
            complete_acts([
              Action.Paste("let x = in"),
              Move(Start),
              Select(Resize(Local(Right, ByToken))),
              Select(Resize(Local(Right, ByToken))),
              Select(Resize(Local(Right, ByToken))),
              Destruct(Local(Left, ByChar)),
            ]);
          check(
            list(string),
            "same insertions as fresh text",
            insertion_texts(fresh),
            insertion_texts(deleted),
          );
        },
      ),
      test_case(
        "delete both lets when outer has only body and inner is empty",
        `Quick,
        () => {
          let deleted =
            Test_Editing.perform(
              Zipper.init(),
              [Action.Paste("let = let = in in x"), Move(Start)],
            )
            |> delete_next_keyword("let")
            |> delete_next_keyword("let")
            |> complete_zipper;
          check(
            list(string),
            "only the outer occupied let is offered",
            ["let"],
            insertion_texts(deleted),
          );
        },
      ),
      test_case(
        "delete both lets when outer is occupied and inner is empty",
        `Quick,
        () => {
          let deleted =
            Test_Editing.perform(
              Zipper.init(),
              [Action.Paste("let x = let = in in"), Move(Start)],
            )
            |> delete_next_keyword("let")
            |> delete_next_keyword("let")
            |> complete_zipper;
          check(
            list(string),
            "only the outer occupied let is offered",
            ["let"],
            insertion_texts(deleted),
          );
        },
      ),
      test_case(
        "delete two nested empty lets matches fresh",
        `Quick,
        () => {
          let fresh =
            complete_acts(Test_Editing.string_to_ltr_actions(" =  = in in"));
          let deleted =
            Test_Editing.perform(
              Zipper.init(),
              [Action.Paste("let = let = in in"), Move(Start)],
            )
            |> delete_next_keyword("let")
            |> delete_next_keyword("let")
            |> complete_zipper;
          check(
            list(string),
            "same insertions as fresh text",
            insertion_texts(fresh),
            insertion_texts(deleted),
          );
          check(
            string_testable,
            "same sorts outside folds",
            sorts_outside_folds(fresh.completed_seg),
            sorts_outside_folds(deleted.completed_seg),
          );
        },
      ),
      test_case(
        "delete two nested empty lets inner-then-outer matches fresh",
        `Quick,
        () => {
          let fresh =
            complete_acts(Test_Editing.string_to_ltr_actions(" =  = in in"));
          let z =
            Test_Editing.perform(
              Zipper.init(),
              [
                Action.Paste("let = let = in in"),
                Move(Start),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
              ],
            )
            |> delete_next_keyword("let");
          let deleted =
            Test_Editing.perform(z, [Move(Start)])
            |> delete_next_keyword("let")
            |> complete_zipper;
          check(
            list(string),
            "same insertions as fresh text",
            insertion_texts(fresh),
            insertion_texts(deleted),
          );
          check(
            string_testable,
            "same sorts outside folds",
            sorts_outside_folds(fresh.completed_seg),
            sorts_outside_folds(deleted.completed_seg),
          );
        },
      ),
      test_case(
        "delete two adjacent empty lets second-then-first matches fresh",
        `Quick,
        () => {
          let fresh =
            complete_acts(Test_Editing.string_to_ltr_actions(" = in  = in"));
          let z =
            Test_Editing.perform(
              Zipper.init(),
              [
                Action.Paste("let = in let = in"),
                Move(Start),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
              ],
            )
            |> delete_next_keyword("let");
          let deleted =
            Test_Editing.perform(z, [Move(Start)])
            |> delete_next_keyword("let")
            |> complete_zipper;
          check(
            list(string),
            "same insertions as fresh text",
            insertion_texts(fresh),
            insertion_texts(deleted),
          );
          check(
            string_testable,
            "same sorts outside folds",
            sorts_outside_folds(fresh.completed_seg),
            sorts_outside_folds(deleted.completed_seg),
          );
        },
      ),
      test_case(
        "delete two nested empty lets in derivation inner-then-outer matches fresh",
        `Quick,
        () => {
          let fresh =
            complete_acts(
              Test_Editing.string_to_ltr_actions("of_prop  =  = in in end"),
            );
          let z =
            Test_Editing.perform(
              Zipper.init(),
              [
                Action.Paste("of_prop let = let = in in end"),
                Move(Start),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
              ],
            )
            |> delete_next_keyword("let");
          let deleted =
            Test_Editing.perform(z, [Move(Start)])
            |> delete_next_keyword("let")
            |> complete_zipper;
          check(
            list(string),
            "same insertions as fresh text",
            insertion_texts(fresh),
            insertion_texts(deleted),
          );
          check(
            string_testable,
            "same sorts outside folds",
            sorts_outside_folds(fresh.completed_seg),
            sorts_outside_folds(deleted.completed_seg),
          );
        },
      ),
      test_case(
        "delete two adjacent empty lets in derivation second-then-first matches fresh",
        `Quick,
        () => {
          let fresh =
            complete_acts(
              Test_Editing.string_to_ltr_actions("of_prop  = in  = in end"),
            );
          let z =
            Test_Editing.perform(
              Zipper.init(),
              [
                Action.Paste("of_prop let = in let = in end"),
                Move(Start),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
                Move(Local(Right, ByToken)),
              ],
            )
            |> delete_next_keyword("let");
          let deleted =
            Test_Editing.perform(z, [Move(Start)])
            |> delete_next_keyword("let")
            |> complete_zipper;
          check(
            list(string),
            "same insertions as fresh text",
            insertion_texts(fresh),
            insertion_texts(deleted),
          );
          check(
            string_testable,
            "same sorts outside folds",
            sorts_outside_folds(fresh.completed_seg),
            sorts_outside_folds(deleted.completed_seg),
          );
        },
      ),
      test_case(
        "delete two adjacent empty lets matches fresh",
        `Quick,
        () => {
          let fresh =
            complete_acts(Test_Editing.string_to_ltr_actions(" = in  = in"));
          let deleted =
            Test_Editing.perform(
              Zipper.init(),
              [Action.Paste("let = in let = in"), Move(Start)],
            )
            |> delete_next_keyword("let")
            |> delete_next_keyword("let")
            |> complete_zipper;
          check(
            list(string),
            "same insertions as fresh text",
            insertion_texts(fresh),
            insertion_texts(deleted),
          );
          check(
            string_testable,
            "same sorts outside folds",
            sorts_outside_folds(fresh.completed_seg),
            sorts_outside_folds(deleted.completed_seg),
          );
        },
      ),
    ]
    @ List.map(
        [
          ("let", " = fun x -> ? in"),
          ("let", " = fun x -> x in"),
          ("let", " = fun x -> in"),
          ("let", " = if a then ? else ? in"),
          ("let", " = if ? then 1 else ? in"),
          ("let", " = ?(x) in"),
          ("let", " = ?(1) in"),
          ("let", " = ?@<Int> in"),
          ("type", " = rec t -> ? in"),
          ("type", " = poly t -> ? in"),
          ("let", " = ^^fold(?; 1) in"),
          ("let", " = ^^fold(let x = 1 in x) in"),
          ("let", " = ^^fold(fun x -> ?) in"),
          ("let", " ^^fold(1) = in"),
          ("let", " = let a = 1 in ? in"),
          ("let", " = in let a = 1 in a"),
          ("let", " x : ? = in"),
          ("let", " x : Int -> ? = in"),
          ("let", " x : ? -> ? = in"),
          ("let", " a, = in"),
          ("let", " 1 :: = in"),
          ("let", " (a = ?) = in"),
          ("type", " T, ? = in"),
          ("let", " = fun ? -> ? in"),
          ("let", " = if ? then ? else ? in"),
          ("let", " = ?() in"),
          ("let", " = ?(?) in"),
          ("let", " = ?@<?> in"),
          ("let", " = ? + ? in"),
          ("let", " = ! ? in"),
          ("let", " = in fun ? -> ?"),
          ("let", " = ^^fold(fun ? -> ?) in"),
          ("let", " ?() = in"),
          ("type", " = ? -> ? in"),
          ("type", " = rec ? -> ? in"),
          ("type", " = poly ? -> ? in"),
        ],
        ~f=((keyword, rest)) =>
        test_case("restore " ++ keyword ++ rest, `Quick, () =>
          check(
            string_testable,
            "offer the deleted keyword",
            keyword,
            probe_ins(delete_keyword(keyword, rest)),
          )
        )
      );
  /* Shared definition-program generators for both opener laws. */
  let kw_gen = QCheck.Gen.oneof_list(["let", "type", "module", "theorem"]);
  let exp_ctx_gen =
    QCheck.Gen.oneof_list([
      ("", ""),
      ("1 + ", ""),
      ("1 - ", ""),
      ("1, ", ""),
      ("a, ", ""),
      ("1 :: ", ""),
      ("(a = ", ")"),
      ("fun x -> ", ""),
      ("if a then ", ""),
      ("if a then 1 else ", ""),
      ("case x | 1 => ", " | 2 => 2 end"),
      ("", "; 1"),
      ("{ ", "; let y = 1 }"),
    ]);
  let drv_ctx_gen =
    QCheck.Gen.oneof_list([
      ("of_prop ", " end"),
      ("of_jdmt ", " => Int end"),
    ]);
  let empty_slot =
    QCheck.Gen.oneof_list(["", " ", " ? ", " #c# ", " ^^fold(?) "]);
  let drv_empty_slot = QCheck.Gen.oneof_list(["", " ", " ? ", " #c# "]);
  let occupied_slot = (kw, slot_idx) =>
    switch (kw, slot_idx) {
    | ("type", 0) => QCheck.Gen.oneof_list([" T ", " T(a) ", " T, ? "])
    | ("type", 1) =>
      QCheck.Gen.oneof_list([
        " Int ",
        " ? -> ? ",
        " rec ? -> ? ",
        " poly ? -> ? ",
        " rec t -> ? ",
        " poly t -> ? ",
      ])
    | ("module", 0) => QCheck.Gen.oneof_list([" M ", " M : ? "])
    | ("let", 0) =>
      QCheck.Gen.oneof_list([
        " x ",
        " x : ? ",
        " x : Int -> ? ",
        " (a = ?) ",
        " a, ",
        " 1 :: ",
        " ?() ",
        " ^^fold(1) ",
      ])
    | (_, 0) => QCheck.Gen.return(" x ")
    | (_, 1) =>
      QCheck.Gen.oneof_list([
        " 1 ",
        " fun ? -> ? ",
        " fun x -> ? ",
        " if ? then ? else ? ",
        " if a then ? else ? ",
        " ?() ",
        " ?(?) ",
        " ?@<?> ",
        " ? + ? ",
        " ! ? ",
        " ^^fold(?; 1) ",
        " ^^fold(fun ? -> ?) ",
        " let a = 1 in ? ",
      ])
    | (_, _) =>
      QCheck.Gen.oneof_list([
        " x ",
        " fun ? -> ? ",
        " ? + ? ",
        " ^^fold(1) ",
        " let a = 1 in a ",
      ])
    };
  let drv_occupied_slot = slot_idx =>
    switch (slot_idx) {
    | 0 => QCheck.Gen.oneof_list([" x ", " x : Int -> ? ", " ?() "])
    | 1 => QCheck.Gen.oneof_list([" 1 ", " fun ? -> ? ", " ? + ? ", " ?() "])
    | _ => QCheck.Gen.oneof_list([" x ", " fun ? -> ? ", " ? + ? "])
    };
  /* Property: deleting the opener of an empty definition matches typing
     the remaining text fresh (insertions, visible text, and tile sorts
     outside folds), while deleting the opener of an occupied definition
     still offers that keyword. */
  let def_case_gen = {
    open QCheck.Gen;
    let* in_drv = oneof_list([false, false, false, true]);
    let* occupied = bool;
    if (in_drv) {
      let* (prefix, suffix) = drv_ctx_gen;
      let* has_in = occupied ? return(true) : bool;
      let* (b, v, body) =
        if (!occupied) {
          triple(drv_empty_slot, drv_empty_slot, drv_empty_slot);
        } else {
          let* slot = int_bound(2);
          let* b = slot == 0 ? drv_occupied_slot(0) : drv_empty_slot;
          let* v = slot == 1 ? drv_occupied_slot(1) : drv_empty_slot;
          let* body = slot == 2 ? drv_occupied_slot(2) : drv_empty_slot;
          return((b, v, body));
        };
      let rest =
        has_in
          ? b ++ "=" ++ v ++ "in" ++ body ++ suffix : b ++ "=" ++ v ++ suffix;
      return((occupied, prefix, "let", rest));
    } else {
      let* kw = kw_gen;
      let* (prefix, suffix) = exp_ctx_gen;
      let* has_eq = oneof_list([true, true, true, false]);
      let* (b, v, body) =
        if (!occupied) {
          triple(empty_slot, empty_slot, empty_slot);
        } else if (has_eq) {
          let* slot = int_bound(2);
          let* b = slot == 0 ? occupied_slot(kw, 0) : empty_slot;
          let* v = slot == 1 ? occupied_slot(kw, 1) : empty_slot;
          let* body = slot == 2 ? occupied_slot(kw, 2) : empty_slot;
          return((b, v, body));
        } else {
          let* slot = oneof_list([0, 2]);
          let* b = slot == 0 ? occupied_slot(kw, 0) : empty_slot;
          let* body = slot == 2 ? occupied_slot(kw, 2) : empty_slot;
          return((b, "", body));
        };
      let rest =
        has_eq
          ? b ++ "=" ++ v ++ "in" ++ body ++ suffix
          : (String.equal(b, "") ? " " : b) ++ "in" ++ body ++ suffix;
      return((occupied, prefix, kw, rest));
    };
  };
  let def_case_arb =
    QCheck.make(
      ~print=
        ((occ, prefix, kw, rest)) =>
          Printf.sprintf(
            "%s: %s[%s]%s",
            occ ? "occupied" : "empty",
            prefix,
            kw,
            rest,
          ),
      def_case_gen,
    );
  /* Strip secondary notation recursively so implicit-grout placement beside
     comments or trailing whitespace does not mask completion equivalence. */
  let rec strip_secondary = (seg: Segment.t): Segment.t =>
    List.filter_map(
      seg,
      ~f=
        fun
        | Piece.Secondary(_) => None
        | (Grout(_) | Projector(_)) as p => Some(p)
        | Tile(t) =>
          Some(
            Piece.Tile({
              ...t,
              children: List.map(t.children, ~f=strip_secondary),
            }),
          ),
    );
  /* Deleting the opener of an empty definition matches typing the remaining
     text fresh (insertions, visible non-secondary text, and tile sorts
     outside folds). */
  let empty_definition_matches_fresh = (prefix, kw, rest) => {
    let fresh =
      complete_acts(Test_Editing.string_to_ltr_actions(prefix ++ rest));
    let deleted = complete_zipper(delete_keyword_in(~prefix, kw, rest));
    let visible = seg => print_seg(strip_secondary(seg));
    let ok =
      List.equal(
        String.equal,
        insertion_texts(fresh),
        insertion_texts(deleted),
      )
      && String.equal(
           visible(fresh.completed_seg),
           visible(deleted.completed_seg),
         )
      && String.equal(
           sorts_outside_folds(fresh.completed_seg),
           sorts_outside_folds(deleted.completed_seg),
         );
    if (!ok) {
      QCheck.Test.fail_reportf(
        "empty_definition_matches_fresh:\nfresh ins=%s vis=%S sorts=%s\ndeleted ins=%s vis=%S sorts=%s",
        String.concat(~sep=",", insertion_texts(fresh)),
        visible(fresh.completed_seg),
        sorts_outside_folds(fresh.completed_seg),
        String.concat(~sep=",", insertion_texts(deleted)),
        visible(deleted.completed_seg),
        sorts_outside_folds(deleted.completed_seg),
      );
    };
    ok;
  };
  /* Deleting the opener of a definition with a surviving operand still offers
     that opening keyword. */
  let occupied_definition_restores_opener = (prefix, kw, rest) => {
    let deleted = complete_zipper(delete_keyword_in(~prefix, kw, rest));
    let ok =
      List.exists(deleted.insertions, ~f=(i: CanonicalCompletion.insertion) =>
        List.exists(i.delimiters, ~f=(d: CanonicalCompletion.delimiter_info) =>
          String.equal(d.text, kw)
        )
      );
    if (!ok) {
      QCheck.Test.fail_reportf(
        "occupied_definition_restores_opener: expected %S in [%s]",
        kw,
        String.concat(~sep=",", insertion_texts(deleted)),
      );
    };
    ok;
  };
  let definition_opener_law = ((occupied, prefix, kw, rest)) =>
    occupied
      ? occupied_definition_restores_opener(prefix, kw, rest)
      : empty_definition_matches_fresh(prefix, kw, rest);
  let property_tests =
    QuickAndSlow.law(
      ~quick=20,
      ~count=200,
      "empty vs occupied definition opener deletion",
      def_case_arb,
      definition_opener_law,
    );
  /* Law: cutting a definition's opening keyword together with a following
     span offers the same completions as deleting the keyword first and
     then deleting the rest in a second edit, provided Step 1 kept the
     definition (excludes initially empty cases like `let ?a = in` cut by
     `let ?`, where Step 1 already releases `=`/`in`) and the binder is
     not a trailing Exp-compatible infix operator (`let a, = in`,
     `let 1 :: = in`, `type T, ? = in`, whose binder sort is overwritten
     by Step 1's settle). */
  let cut_case_gen = {
    open QCheck.Gen;
    let cut_tokens =
      oneof_list([
        " xin ",
        " xy ",
        " 12 ",
        " == ",
        " != ",
        " <= ",
        " >= ",
        " ??? ",
        " \"ab\" ",
      ]);
    let cut_hole = oneof_list([" ?? ", " ?a "]);
    let cut_empty = oneof([drv_empty_slot, cut_hole]);
    let cut_binder = kw =>
      switch (kw) {
      | "type" => oneof([oneof_list([" T ", " T(a) "]), cut_tokens])
      | "module" => oneof([occupied_slot("module", 0), cut_tokens])
      | _ =>
        oneof([
          oneof_list([" x ", " x : ? ", " x : Int -> ? ", " (a = ?) "]),
          cut_tokens,
        ])
      };
    let cut_val = kw =>
      oneof([
        kw == "type"
          ? oneof_list([" Int ", " ? -> ? "])
          : oneof_list([" 1 ", " ? + ? ", " fun x -> ? "]),
        cut_tokens,
      ]);
    let cut_body =
      oneof([oneof_list([" x ", " 1 ", " ? + ? "]), cut_tokens]);
    let* in_drv = oneof_list([false, false, false, true]);
    let* (prefix, suffix) = in_drv ? drv_ctx_gen : exp_ctx_gen;
    let* kw = in_drv ? return("let") : kw_gen;
    let* has_eq = oneof_list([true, true, true, false]);
    let* occupied_idx = has_eq ? int_bound(2) : oneof_list([0, 2]);
    let* b =
      occupied_idx == 0
        ? cut_binder(kw)
        : oneof([cut_empty, cut_empty, cut_empty, cut_binder(kw)]);
    let* v =
      !has_eq
        ? return("")
        : occupied_idx == 1
            ? cut_val(kw)
            : oneof([cut_empty, cut_empty, cut_empty, cut_val(kw)]);
    let* body =
      occupied_idx == 2
        ? cut_body : oneof([cut_empty, cut_empty, cut_empty, cut_body]);
    let def_rest =
      has_eq
        ? b ++ "=" ++ v ++ "in" ++ body
        : (String.equal(b, "") ? " " : b) ++ "in" ++ body;
    let* extra_chars = int_bound(String.length(def_rest));
    return((prefix, kw, def_rest ++ suffix, extra_chars));
  };
  let cut_case_arb =
    QCheck.make(
      ~print=
        ((prefix, kw, rest, extra)) =>
          Printf.sprintf("%s[%s]%s (extra=%d)", prefix, kw, rest, extra),
      cut_case_gen,
    );
  /* Select [n] visible (non-grout) characters to the right, then delete. */
  let select_visible_and_delete = (n: int, z: Zipper.t): Zipper.t =>
    if (n <= 0) {
      z;
    } else {
      let selected_len = (z: Zipper.t) =>
        Printer.of_segment(~holes="", ~concave_holes="", z.selection.content)
        |> Zipper.trim_selected_text(z)
        |> String.length;
      let rec grow = (z: Zipper.t, fuel: int) =>
        if (fuel <= 0 || selected_len(z) >= n) {
          z;
        } else {
          let z' =
            Test_Editing.perform(
              z,
              [Action.Select(Resize(Local(Right, ByChar)))],
            );
          phys_equal(z', z) ? z : grow(z', fuel - 1);
        };
      Test_Editing.perform(
        grow(z, n * 3 + 4),
        [Destruct(Local(Left, ByChar))],
      );
    };
  let offers_keyword = (kw: string, r: CanonicalCompletion.completion_result) =>
    List.exists(r.insertions, ~f=(i: CanonicalCompletion.insertion) =>
      List.exists(i.delimiters, ~f=(d: CanonicalCompletion.delimiter_info) =>
        String.equal(d.text, kw)
      )
    );
  /* Cutting the opener and [extra] following visible characters in one edit
     offers the same completions as deleting the opener first and then
     deleting those [extra] characters in a second edit. */
  let one_step_matches_two_step = ((prefix, kw, rest, extra)) => {
    let start =
      Test_Editing.perform(
        Zipper.init(),
        [Action.Paste(prefix ++ kw ++ rest), Move(Start)],
      )
      |> seek_keyword(kw);
    let after_kw =
      Test_Editing.perform(
        start,
        [Action.Destruct(Local(Right, ByToken))],
      );
    QCheck.assume(offers_keyword(kw, complete_zipper(after_kw)));
    let one_step =
      select_visible_and_delete(String.length(kw) + extra, start)
      |> complete_zipper;
    let two_step =
      select_visible_and_delete(extra, after_kw) |> complete_zipper;
    let ins1 = insertion_texts(one_step);
    let ins2 = insertion_texts(two_step);
    let ok = List.equal(String.equal, ins1, ins2);
    if (!ok) {
      QCheck.Test.fail_reportf(
        "one_step_matches_two_step:\none_step ins=[%s] seg=%S\ntwo_step ins=[%s] seg=%S",
        String.concat(~sep=",", ins1),
        print_seg(one_step.completed_seg),
        String.concat(~sep=",", ins2),
        print_seg(two_step.completed_seg),
      );
    };
    ok;
  };
  let two_step_property_tests =
    QuickAndSlow.law(
      ~quick=8,
      ~count=300,
      "one-step vs two-step definition cut",
      cut_case_arb,
      one_step_matches_two_step,
    );
  per_keyword @ targeted @ property_tests @ two_step_property_tests;
};

let ordering_tests = [
  test_case(
    "a declaration moved out of a signature keeps its equals sign",
    `Quick,
    () => {
      let check_insertions = (text, expected) => {
        let source = must_parse(text);
        let r = CanonicalCompletion.for_editor(source);
        let inserted =
          List.concat_map(r.insertions, ~f=(i: CanonicalCompletion.insertion) =>
            List.map(i.delimiters, ~f=(d: CanonicalCompletion.delimiter_info) =>
              d.text
            )
          );
        check(list(string), text, expected, inserted);
        switch (List.last(Segment.tiles(source)), List.last(r.insertions)) {
        | (Some(t), Some(i)) when Tile.label(t) == ["="] =>
          check(
            bool,
            "the brace follows the written =",
            true,
            Util.Id.equal(t.id, i.adjacent_id),
          )
        | _ => ()
        };
      };
      check_insertions("use Int\n{ let x = 1; module N = {}", ["in", "}"]);
      check_insertions("use Int\n{ let x; module N =", ["in", "=", "}"]);
      check_insertions("use Int\n{ let x =", ["in", "}"]);
      check_insertions("use Int\n{ module N", ["in", "=", "}"]);
    },
  ),
  ins_case(
    ~name="end witness + in coalesce in nesting order",
    /* backspace the in, then the d of end: the en witness completes
       first and the in must anchor AT the en (alias), coalescing
       into one record reading end-then-in (andrew: it displayed
       'in end') */
    ~acts=
      Test_Editing.mk("let arm_adt = case c | Red => 1 end in¦ 2")
      @ [destruct_l, destruct_l, destruct_l, destruct_l],
    ~expected="end | in",
  ),
  ins_case(
    ~name="line-final: end witness + in coalesce (andrew repro)",
    ~acts=
      Test_Editing.mk("let arm_adt = case c | Red => 1 end in¦")
      @ [destruct_l, destruct_l, destruct_l, destruct_l],
    ~expected="end+in",
  ),
];
/* TyDi delimiter-suffix gates (the e/el/els matrix): ci is None on
   these states (completion consumed the prefix token) — suggestions
   must survive via the ci-free witness route. Probes replicate
   Editor.calculate's exact call. */
let probe_tydi = (acts: list(Action.t)): string => {
  let z = Test_Editing.perform(Zipper.init(), acts);
  let statics =
    Test_Editing.statics_of(~settings=Test_Editing.default_settings, z);
  let ci = Indicated.ci_for_completion(z, statics.info_map);
  let tok = "tok:" ++ Option.value(TyDi.token_to_left(z), ~default="NONE");
  let ci_s =
    switch (ci) {
    | None => "ci:NONE"
    | Some(i) => "ci:" ++ (Language.Info.cls_of(i) |> Language.Cls.show)
    };
  let buf =
    switch (TyDi.set_buffer(~ci, z)) {
    | None => "buf:NONE"
    | Some(z') =>
      "buf:" ++ Option.value(TyDi.get_unparsed_buffer(z'), ~default="???")
    };
  String.concat(~sep=" | ", [tok, ci_s, buf]);
};
let tydi_case = (~name, ~acts, ~expected) =>
  test_case(name, `Quick, () =>
    check(string_testable, name, expected, probe_tydi(acts))
  );
let tydi_probe_tests = [
  tydi_case(
    ~name="els suggests remainder e",
    ~acts=Test_Editing.mk("if 1 < 2 then 3 else¦ 4") @ [destruct_l],
    ~expected="tok:els | ci:NONE | buf:e",
  ),
  tydi_case(
    ~name="el suggests remainder se",
    ~acts=
      Test_Editing.mk("if 1 < 2 then 3 else¦ 4") @ [destruct_l, destruct_l],
    ~expected="tok:el | ci:NONE | buf:se",
  ),
  tydi_case(
    ~name="e suggests remainder lse (expectation bypasses length gate)",
    ~acts=
      Test_Editing.mk("if 1 < 2 then 3 else¦ 4")
      @ [destruct_l, destruct_l, destruct_l],
    ~expected="tok:e | ci:NONE | buf:lse",
  ),
  tydi_case(
    ~name="dash suggests arrow remainder",
    ~acts=Test_Editing.mk("fun x ->¦ x * 2") @ [destruct_l],
    ~expected="tok:- | ci:NONE | buf:>",
  ),
  tydi_case(
    ~name="non-head obligation suggests (en inside open paren)",
    /* the old head-only path could never suggest this: the paren's )
       is the nearest obligation, the case's end is deeper — the
       witness route matches by anchor, not stack position */
    ~acts=Test_Editing.mk("(case x | 1 => 2 en¦"),
    ~expected="tok:en | ci:NONE | buf:d",
  ),
  tydi_case(
    ~name="1-char ctx prefix stays gated (noise guard)",
    /* no expectation in play: the length gate still blocks 1-char
       context-variable suggestions */
    ~acts=Test_Editing.mk("let ee = 7 in e¦"),
    ~expected="tok:e | ci:Variable reference | buf:NONE",
  ),
  tydi_case(
    ~name="equals suggests rule-arrow remainder",
    ~acts=Test_Editing.mk("case x | 1 =>¦ 2 end") @ [destruct_l],
    ~expected="tok:= | ci:NONE | buf:>",
  ),
];
/* Mid-entry case rules: the end sits AFTER the growing rule from
   the first bar onward and never retreats. Raw-print pins. */
/* Triple-click a rule: selection stops at the body's last content
   piece — no trailing linebreak or indentation. */
let sel_case = (~name, ~acts, ~expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = Test_Editing.perform(Zipper.init(), acts);
      check(string_testable, name, expected, print_seg(z.selection.content));
    },
  );
let rule_selection_tests = [
  sel_case(
    ~name="triple-click mid rule selects rule sans trailing whitespace",
    ~acts=
      Test_Editing.mk("case x\n| 1 =>¦ 2\n| 3 => 4\nend")
      @ [Select(Smart(2, Right)), Select(Smart(3, Right))],
    ~expected="| 1 => 2",
  ),
  sel_case(
    ~name="triple-click last rule stops at body end",
    ~acts=
      Test_Editing.mk("case x\n| 1 => 2\n| 3 =>¦ 4\nend")
      @ [Select(Smart(2, Right)), Select(Smart(3, Right))],
    ~expected="| 3 => 4",
  ),
];

/* The chip stays available after a move, even without an inline buffer. */
let move_l = Action.Move(Local(Left, ByChar));
let move_r = Action.Move(Local(Right, ByChar));
/* Dispatch through the same query as the editor. The printer marks the
   caret (¦), so these pin text, spacing and caret together. */
let tab_once = (z: Zipper.t): option(Zipper.t) =>
  CompletionQuery.tab_action(z)
  |> Option.map(~f=a => Test_Editing.perform(z, [a]));

let tab_dispatch = (~tabs=1, acts: list(Action.t)): string => {
  let z = Test_Editing.perform(Zipper.init(), acts);
  let rec go = (z, k) =>
    k <= 0 ? Some(z) : Option.bind(tab_once(z), ~f=z => go(z, k - 1));
  go(z, tabs) |> Option.value_map(~default="NONE", ~f=Test_Editing.printer);
};

let tab_case = (~name, ~acts, ~tabs=1, ~expected, ()) =>
  test_case(name, `Quick, () =>
    check(string_testable, name, expected, tab_dispatch(~tabs, acts))
  );

let tab_dispatch_tests = [
  tab_case(
    ~name="Tab puts then at the focus of the wrapped selection",
    ~acts=Test_Editing.mk("if a¦") @ [Action.Select(All), Insert("(")],
    ~expected="(if a then ¦?)",
    (),
  ),
  tab_case(
    /* the left neighbor is a case TILE whose effective last token is
       `end`: the junction predicate must see it (Tab once inserted "in " and
       produced endin) */
    ~name="chip after a multi-token tile spaces the junction",
    ~acts=Test_Editing.mk("let x = case y | _ => 1 end¦"),
    ~expected="let x = case y | _ => 1 end in ¦?",
    (),
  ),
  tab_case(
    ~name="tab after 4: space, in, caret past",
    ~acts=Test_Editing.mk("let a = 4¦"),
    ~expected="let a = 4 in ¦?",
    (),
  ),
  tab_case(
    ~name="tab after 4 and a space: no double space, caret past",
    ~acts=Test_Editing.mk("let a = 4 ¦"),
    ~expected="let a = 4 in ¦?",
    (),
  ),
  tab_case(
    ~name="multi-delimiter chip: one delimiter per tab",
    ~acts=Test_Editing.mk("let _: (Int, Bool) ¦"),
    ~expected="let _: (Int, Bool) = ¦?",
    (),
  ),
  tab_case(
    ~name="multi-delimiter chip: second tab takes the next",
    ~acts=Test_Editing.mk("let _: (Int, Bool) ¦"),
    ~tabs=2,
    ~expected="let _: (Int, Bool) = ? in ¦?",
    (),
  ),
  tab_case(
    ~name="witness: tab completes the arrow like typing",
    ~acts=
      Test_Editing.mk("case x | 1 =¦") @ [move_l, move_l, move_r, move_r],
    ~expected="case x | 1 =>¦?",
    (),
  ),
  tab_case(
    ~name="tab away from any chip dispatches nothing",
    ~acts=Test_Editing.mk("1 + 2¦"),
    ~expected="NONE",
    (),
  ),
  tab_case(
    ~name="coalesced end+paren: innermost only, symbolic spacing",
    ~acts=Test_Editing.mk("(case x | 1 => 2¦"),
    ~expected="(case x | 1 => 2 end¦",
    (),
  ),
];

/* The two accept gestures must agree: tabbing a completion to its
   fixpoint and materializing it wholesale converge to the same
   program modulo whitespace. Guards the type-it-for-me / make-it-so
   split from semantic drift. */
let strip_ws = (s: string): string =>
  String.filter(s, ~f=c => !Char.equal(c, ' ') && !Char.equal(c, '\n'));

let tabs_vs_materialize = (~name, ~acts, ()) =>
  test_case(
    name,
    `Quick,
    () => {
      let z0 = Test_Editing.perform(Zipper.init(), acts);
      let via_mat =
        CanonicalCompletion.materialize_all(
          ~sort=Sort.Exp,
          Zipper.unselect_and_zip(~erase_buffer=true, z0),
        )
        |> print_seg;
      let rec tab_out = (z, fuel) =>
        fuel <= 0
          ? z
          : (
            switch (tab_once(z)) {
            | Some(z) => tab_out(z, fuel - 1)
            | None => z
            }
          );
      let via_tabs =
        tab_out(z0, 8)
        |> Zipper.unselect_and_zip(~erase_buffer=true)
        |> print_seg;
      check(string_testable, name, strip_ws(via_mat), strip_ws(via_tabs));
    },
  );

let tab_materialize_equiv_tests = [
  tabs_vs_materialize(
    ~name="equiv: let missing in",
    ~acts=Test_Editing.mk("let a = 4¦"),
    (),
  ),
  tabs_vs_materialize(
    ~name="equiv: annotated let missing = and in",
    ~acts=Test_Editing.mk("let _: (Int, Bool) ¦"),
    (),
  ),
  tabs_vs_materialize(
    ~name="equiv: paren case missing end and closer",
    ~acts=Test_Editing.mk("(case x | 1 => 2¦"),
    (),
  ),
  tabs_vs_materialize(
    ~name="equiv: rule arrow witness",
    ~acts=Test_Editing.mk("case x | 1 =¦"),
    (),
  ),
  tabs_vs_materialize(
    ~name="equiv: nested second let",
    ~acts=Test_Editing.mk("let a = 2 in\nlet _: (Int, Bo¦"),
    (),
  ),
];

/* Materialization: ALL = the joint result; ONE discharges a single
   tile and moves nothing else. */
let materialize_tests = [
  test_case(
    "Closing a parenthesis leaves the module declaration open",
    `Quick,
    () => {
      let seg = must_parse("({let x=1 let y=2}");
      let tiles = Segment.incomplete_tiles_deep(seg);
      let id = token =>
        List.find_exn(tiles, ~f=(t: Tile.t) =>
          String.equal(Tile.token(t, 0), token)
        ).
          id;
      let closed =
        CanonicalCompletion.materialize_one(~sort=Exp, seg, id("("))
        |> Option.value_exn;
      let remaining =
        Segment.incomplete_tiles_deep(closed)
        |> List.map(~f=(t: Tile.t) => t.id);
      check(
        bool,
        "only the same let remains",
        true,
        List.equal(Id.equal, [id("let")], remaining),
      );
    },
  ),
  test_case(
    "materialize all commits the joint completion",
    `Quick,
    () => {
      let z =
        Test_Editing.perform(Zipper.init(), Test_Editing.mk("let x = 1¦"));
      let z = Test_Editing.perform(z, [ApplyCompletion(All)]);
      check(
        string_testable,
        "all",
        "let x = 1 in?",
        print_seg(Zipper.unselect_and_zip(~erase_buffer=true, z)),
      );
    },
  ),
  test_case(
    "materialize one discharges only that tile",
    `Quick,
    () => {
      let z =
        Test_Editing.perform(
          Zipper.init(),
          Test_Editing.mk("(case x | 1 => 2¦"),
        );
      let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
      let case_id =
        Segment.incomplete_tiles_deep(seg)
        |> List.find_exn(~f=(t: Tile.t) =>
             List.mem(Tile.label(t), "case", ~equal=String.equal)
           )
        |> ((t: Tile.t) => t.id);
      let z = Test_Editing.perform(z, [ApplyCompletion(One(case_id))]);
      check(
        string_testable,
        "one",
        "(case x | 1 => 2 end",
        print_seg(Zipper.unselect_and_zip(~erase_buffer=true, z)),
      );
    },
  ),
];

let bogus_materialize_test =
  test_case(
    "materialize one refuses a non-obligation id",
    `Quick,
    () => {
      let z =
        Test_Editing.perform(Zipper.init(), Test_Editing.mk("let x = 1¦"));
      let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
      check(
        Alcotest.bool,
        "bogus id",
        true,
        CanonicalCompletion.materialize_one(~sort=Sort.Exp, seg, Id.mk())
        == None,
      );
    },
  );

let entry_stability_tests = [
  edit_case(
    ~name="bar alone: end stays after the rule",
    ~acts=Test_Editing.mk("let new_fun =\nfun foo ->\ncase foo\n|¦\n2"),
    ~expected=
      "let new_fun =\n  fun foo ->\n    case foo\n    |\n    2=>?endin?",
  ),
  edit_case(
    ~name="bar pattern arrow: end stays after the rule",
    ~acts=Test_Editing.mk("let new_fun =\nfun foo ->\ncase foo\n| 1 =>¦\n2"),
    ~expected=
      "let new_fun =\n  fun foo ->\n    case foo\n    | 1 =>\n      2endin?",
  ),
  edit_case(
    ~name="complete rule: end after the rule body",
    ~acts=
      Test_Editing.mk("let new_fun =\nfun foo ->\ncase foo\n| 1 => 2¦\n3"),
    ~expected=
      "let new_fun =\n  fun foo ->\n    case foo\n    | 1 => 2end\n    in3",
  ),
];

/* Placement guards from the hygiene investigation: junction
   restoration for deleted middle delimiters (incl. multiline) and
   append landing at the content line's end, never after trailing
   linebreaks. */
let placement_guard_tests = [
  edit_case(
    ~name="deleted = restores at the definition junction",
    ~acts=Test_Editing.mk("let x =¦ f 1 in x") @ [destruct_l],
    ~expected="let x =f ~1 in x",
  ),
  edit_case(
    ~name="deleted = multiline restores at line end",
    ~acts=Test_Editing.mk("let x =¦\nf 1 in x") @ [destruct_l],
    ~expected="let x =\nf ~1 in x",
  ),
  edit_case(
    ~name="deleted rule arrow with next-line body restores exactly",
    ~acts=
      Test_Editing.mk("case v\n| Cons(x, xs) =>¦\ngo(xs)\nend")
      @ [destruct_l, destruct_l],
    ~expected="case v\n| Cons(x, xs) => go(xs)\nend",
  ),
  edit_case(
    ~name="deleted in lands before the trailing linebreak",
    ~acts=
      Test_Editing.mk("type Result = Ok(Exp) in¦\n1")
      @ [destruct_l, destruct_l],
    ~expected="type Result = Ok(Exp)in \n1",
  ),
  edit_case(
    ~name="entry in lands at the content line, not the blank line",
    ~acts=Test_Editing.mk("let x = 1¦\n\n2"),
    ~expected="let x = 1in\n\n2",
  ),
];

/* Inline deleted form heads: the sort clamp lands a restored head
   at the nearest span fitting its interior slot (clippable sorts),
   while Exp-slot wrappers keep their maximal span. */
/* Deleting the opening bracket of an arrow domain preserves both
   parts of a tuple pattern when the editor completes it. */
let restores_domain = ((((left, right), (before, tail)), a, b)) => {
  let after = a ++ "," ++ b ++ right ++ "->Int" ++ tail;
  let actual =
    edit_complete(
      Test_Editing.mk(before ++ left ++ "¦" ++ after) @ [destruct_l],
    );
  String.equal(actual, before ++ left ++ after)
  || QCheck.Test.fail_reportf("restores_domain: got %s", actual);
};

let domain_law = {
  let atom = QCheck.oneof_list(["Int", "Bool", "?"]);
  QuickAndSlow.law(
    ~quick=1,
    ~count=20,
    "restores_domain",
    QCheck.triple(
      QCheck.pair(
        QCheck.oneof_list([("(", ")"), ("[", "]")]),
        QCheck.oneof_list([
          ("let x:", ",y:Int=? in x"),
          ("let x:Int,y:", "=? in x"),
          ("case ? | x:", ",0 => 1 | _ => 0 end"),
        ]),
      ),
      atom,
      atom,
    ),
    restores_domain,
  );
};

/* A partial edit can leave adjacent pieces molded at different sorts.
   Keep the pattern and type molds of x:A while changing one shard. */
let placement_after_edit = (name, change, expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let seg = Option.value_exn(Parser.to_segment(~root=Pat, "x:A,B)->C"));
      let edited =
        List.map(seg, ~f=p =>
          switch (p) {
          | Piece.Tile(t) => Piece.Tile(change(t))
          | Secondary(_)
          | Grout(_)
          | Projector(_) => p
          }
        );
      let result =
        CanonicalCompletion.complete_segment_deep(~sort=Pat, edited);
      check(
        string_testable,
        name,
        expected,
        print_seg(result.completed_seg),
      );
    },
  );

let continuation_guards = [
  edit_case(
    ~name="qualified constructor before an annotated binder",
    ~acts=
      Test_Editing.mk("case ? | (M.C,x:(¦Int,Int)->Int) => 1 | _ => 0 end")
      @ [destruct_l],
    ~expected="case ? | (M.C,x:(Int,Int)->Int) => 1 | _ => 0 end",
  ),
  edit_case(
    ~name="qualified constructor inside a labeled field",
    ~acts=
      Test_Editing.mk(
        "case ? | (a=M.C,b=x:(¦Int,Int)->Int) => 1 | _ => 0 end",
      )
      @ [destruct_l],
    ~expected="case ? | (a=M.C,b=x:(Int,Int)->Int) => 1 | _ => 0 end",
  ),
  edit_case(
    ~name="labeled pattern keeps the arrow inside its annotation",
    ~acts=
      Test_Editing.mk("case ? | (a=x:(¦Int,Int)->Int,b=y) => 1 | _ => 0 end")
      @ [destruct_l],
    ~expected="case ? | (a=x:(Int,Int)->Int,b=y) => 1 | _ => 0 end",
  ),
  placement_after_edit(
    "a type comma cannot start the wrapped operand",
    t =>
      Tile.has_label(t, [":"])
        ? {
          ...t,
          form: Compound(Comma),
          sort: Typ,
        }
        : t,
    "x,(A,B)->C",
  ),
  placement_after_edit(
    "a function arrow opens a body",
    t =>
      Tile.is_paren_shaped(t)
        ? {
          ...t,
          form: Compound(Fun),
          sort: Exp,
        }
        : t,
    "funx:A,B->?->C",
  ),
];

let head_restoration_tests = [
  edit_case(
    ~name="inline second let head restores at its pattern",
    ~acts=
      Test_Editing.mk("let a = 1 in let¦ b = 2 in b")
      @ [destruct_l, destruct_l, destruct_l],
    ~expected="let a = 1 in  letb = 2 in b",
  ),
  edit_case(
    ~name="inline second type head restores at its tpat",
    ~acts=
      Test_Editing.mk("type A = Int in type¦ B = Bool in x")
      @ [destruct_l, destruct_l, destruct_l, destruct_l],
    ~expected="type A = Int in  typeB = Bool in x",
  ),
  edit_case(
    ~name="deleted open paren keeps maximal wrap",
    ~acts=Test_Editing.mk("(¦let a = 1 in a)") @ [destruct_l],
    ~expected="(let a = 1 in a)",
  ),
];

let joint_tests = [
  edit_case(
    ~name="end+in double deletion: placements incompatible (KNOWN-BAD)",
    ~acts=dbl_del_inline,
    ~expected="let f = case x | 1 => 2 | 3 => 4end in  f",
  ),
  /* control: in alone (end intact) — its deletion-debris junction
     should restore it in place */
  edit_case(
    ~name="in alone: junction restores in place",
    ~acts=
      Test_Editing.mk("let f = case x | 1 => 2 | 3 => 4 end in¦ f")
      @ [destruct_l, destruct_l],
    ~expected="let f = case x | 1 => 2 | 3 => 4 end in f",
  ),
];

/* === Clippable-sort guard ===
 * clip_position clips only Pat/TPat/Typ/MPat/Hyp slots; the justification
 * is statistical: an Exp frontier is vacuous (nearly every label has an
 * Exp mold) while the others' frontiers are real signal, and Rul
 * defers to the case-wrap machinery. This pins the form-table
 * coverage those decisions rest on — if the table drifts, re-decide
 * clippable_sort rather than repinning blindly. */
let clippable_guard_tests = {
  let labels =
    Form.forms
    |> List.map(~f=((_, d: Form.def)) => d.label)
    |> List.dedup_and_sort(~compare=List.compare(String.compare));
  let n = List.length(labels);
  let covered = (s: Sort.t): int =>
    labels
    |> List.filter(~f=l =>
         Form.base_molds(l)
         |> List.exists(~f=(m: Mold.t) => m.out == s || m.out == Sort.Any)
       )
    |> List.length;
  let table =
    [Sort.Exp, Pat, Typ, TPat, Rul, MPat, Hyp]
    |> List.map(~f=s =>
         Printf.sprintf("%s %d/%d", Sort.to_string(s), covered(s), n)
       )
    |> String.concat(~sep=" | ");
  [
    Alcotest.test_case("form-table sort coverage", `Quick, () =>
      Alcotest.(check(string))(
        "coverage",
        /* Pat 8 -> 9: negative literal patterns (#2419) gave `-` a
           Pat mold. Re-decided, not repinned blindly: 9/88 is still
           real signal, so clippable_sort stands.
           Typ 14 -> 15, TPat 2 -> 4: #2448's symbolic delimiter-prefix
           backup molds (Form.symbolic_delim_prefixes = `-`, `=`) reach
           the InfixDelimiterPrefix atomic, which molds at all four
           sorts. Re-decided: both frontiers stay far from vacuous, so
           clippable_sort stands.
           88 -> 89 families, Typ 15 -> 16, TPat 4 -> 5: #2254 split the
           value-level `typfun` (Exp) from the type-level `abs` (now Typ),
           and gave tpats comma and application molds (`T(a, b)`).
           89 -> 90 labels, one more at each sort but Rul: a signature's
           `module M`, whose bare `module` is an identifier's token too. The same holds for the new single-token `type`.
           Typ 18 -> 19 adds `@<...>` in a module path.
           Pat 11 -> 12 adds type parameters in a definition.
           Pat 12 -> 13 adds `.` for a qualified constructor. With 77
           families still missing, patterns remain clippable. Module names
           take parameter groups and fact names take identifiers. Neither
           accepts anything close to the expression frontier. */
        "Exp 68/90 | Pat 13/90 | Typ 19/90 | TPat 7/90 | Rul 1/90 | MPat 7/90 | Hyp 3/90",
        table,
      )
    ),
    Alcotest.test_case(
      "clippable = the meaningfully partial sorts", `Quick, () =>
      Alcotest.(check(list(bool)))(
        "clippable",
        [false, true, true, true, false, true, true],
        List.map(
          ~f=CanonicalCompletion.clippable_sort,
          [Sort.Exp, Pat, Typ, TPat, Rul, MPat, Hyp],
        ),
      )
    ),
  ];
};

/* === Closer-severance round (2026-09-01, PR #2374 review) ===
 * The hole-min back-over must not sever non-separator material.
 * Cyrus's premature `end in` (a completed if-form counted as a
 * span-final "trailing operator" and was backed over, landing the
 * end after the rule arrow) and the `)`-before-`:` annotation flip
 * are the same overfiring. Content at column 0 below is load-bearing
 * in every input: it arms the content-follows gate. */
let severance_tests = [
  test(
    ~name="end+in stay after the rule-body if (case-def)",
    ~input="let f =\n    case 0\n    | 0 =>\n        if \n1",
    ~expected=
      "let f =\n    case 0\n    | 0 =>\n        if?then?else? endin\n1",
  ),
  test(
    ~name="end+in stay after the rule-body if (Cyrus partition_at)",
    ~input=
      "let partition_at(xs : [Int], pivot: Int) =\n  case xs\n  | [] => ([], [])\n  | hd::tl =>\n    if \n1",
    ~expected=
      "let partition_at(xs : [Int], pivot: Int) =\n  case xs\n  | [] => ([], [])\n  | hd::tl =>\n    if?then?else? endin\n1",
  ),
  test(
    ~name="end stays after the rule-body if (standalone case)",
    ~input="case 0\n| 0 =>\n    if \n1",
    ~expected="case 0\n| 0 =>\n    if?then?else? end~\n1",
  ),
  test(
    ~name="ap-pattern closer stays after the annotation colon",
    ~input=
      "let qsort(xs :\ntest qsort([5, 4, 8, 9, 3, 2, 7]) == [2, 3, 4, 5, 7, 8, 9] end",
    ~expected=
      "let qsort(xs :?)=?in\ntest qsort([5, 4, 8, 9, 3, 2, 7]) == [2, 3, 4, 5, 7, 8, 9] end",
  ),
  test(
    ~name="paren closer stays after a trailing colon",
    ~input="(x :\nf(3)",
    ~expected="(x :?)~\nf(3)",
  ),
  test(
    ~name="paren closer keeps a trailing + when in interposes",
    ~input="let x = (1 +\nf(3)",
    ~expected="let x = (1 +?)in\nf(3)",
  ),
];

/* Each pass either closes a form, wraps a rule, or reaches a
   previously unseen opener. There is no fixed pass ceiling.
   30 obligations (the old fuel of 24 left 5). */
let depth_tests = [
  test(
    ~name="30 nested openers complete fully",
    ~input=String.make(30, '(') ++ "1",
    ~expected=String.make(30, '(') ++ "1" ++ String.make(30, ')'),
  ),
];
let depth_count_tests = [
  test_case(
    "a completed rule is wrapped even on the last pass",
    `Quick,
    () => {
      let complete =
        CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp);
      List.iter(
        [
          "if a case b | x",
          "test if a case b | x",
          "test if a case b | x => 1",
        ],
        ~f=text => {
          let r = complete(must_parse(text));
          check(int, text, 0, count_incomplete_deep(r.completed_seg));
          check(
            bool,
            "no rule outside a case",
            false,
            List.exists(r.completed_seg, ~f=Piece.is_case_rule),
          );
          check(
            string_testable,
            "already complete",
            print_seg(r.completed_seg),
            print_seg(complete(r.completed_seg).completed_seg),
          );
        },
      );
    },
  ),
  /* Slow: completion grows faster than quadratically in this nesting, and
     parsing the prefixes with the typing parser costs more still */
  test_case(
    "30 nested let prefixes leave nothing incomplete",
    `Slow,
    () => {
      let seg =
        must_parse(String.concat(List.init(30, ~f=_ => "let x = ")) ++ "1");
      let r = CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp, seg);
      check(
        Alcotest.int,
        "incomplete",
        0,
        count_incomplete_deep(r.completed_seg),
      );
    },
  ),
];

let tests: list((string, list(Alcotest.test_case(unit)))) = [
  (
    "CanonicalCompletion: depth",
    run_completion_tests(depth_tests) @ depth_count_tests,
  ),
  (
    "CanonicalCompletion: closer-severance",
    run_completion_tests(severance_tests),
  ),
  ("CanonicalCompletion: head-restoration", head_restoration_tests),
  ("CanonicalCompletion: reassociation-guards", probe_tests),
  ("CanonicalCompletion: closer-vs-separator", probe2_tests),
  ("CanonicalCompletion: tydi-gates", tydi_probe_tests),
  ("CanonicalCompletion: insertion-ordering", ordering_tests),
  ("CanonicalCompletion: rule-selection", rule_selection_tests),
  (
    "CanonicalCompletion: materialize",
    materialize_tests @ [bogus_materialize_test],
  ),
  ("CanonicalCompletion: entry-stability", entry_stability_tests),
  ("CanonicalCompletion: placement-guards", placement_guard_tests),
  ("CanonicalCompletion: tab-dispatch", tab_dispatch_tests),
  ("CanonicalCompletion: tab-materialize-equiv", tab_materialize_equiv_tests),
  ("CanonicalCompletion: joint-satisfiability", joint_tests),
  /* Regression: List.nth_exn (formerly Failure("nth")) crash on keyword interleaves */
  ("CanonicalCompletion: nth-crash-repro", nth_crash_tests),
  /* Debug test - run first to isolate crash */
  ("CanonicalCompletion: regrout-debug", regrout_debug_tests),
  /* Building block tests - verify Segment.reassemble and regrout behavior */
  ("CanonicalCompletion: reassemble", reassemble_tests),
  ("CanonicalCompletion: regrout", regrout_tests),
  /* Main completion tests */
  ("CanonicalCompletion: baseline", run_baseline_tests),
  (
    "CanonicalCompletion: trailing",
    run_completion_tests(trailing_single_tests),
  ),
  (
    "CanonicalCompletion: multi-incomplete",
    run_completion_tests(multi_incomplete_tests),
  ),
  (
    "CanonicalCompletion: leading",
    run_completion_tests(leading_tests) @ domain_law @ continuation_guards,
  ),
  ("CanonicalCompletion: middle", run_completion_tests(middle_tests)),
  ("CanonicalCompletion: junction", run_completion_tests(junction_tests)),
  ("CanonicalCompletion: frontier", run_completion_tests(frontier_tests)),
  (
    "CanonicalCompletion: trailing-junction",
    run_completion_tests(trailing_junction_tests),
  ),
  (
    "CanonicalCompletion: prefix-witness",
    run_completion_tests(prefix_witness_tests),
  ),
  (
    "CanonicalCompletion: case-repair",
    run_completion_tests(case_repair_tests),
  ),
  ("CanonicalCompletion: case-repair (edit-derived)", case_repair_edit_tests),
  ("CanonicalCompletion: entry-experience", entry_experience_tests),
  ("CanonicalCompletion: leading-witness", leading_witness_tests),
  ("CanonicalCompletion: symbolic-witness", symbolic_witness_tests),
  (
    "CanonicalCompletion: opener-walls",
    opener_wall_tests @ definition_openers,
  ),
  ("CanonicalCompletion: continuation", continuation_tests),
  (
    "CanonicalCompletion: leading-witness-roundtrip",
    leading_witness_roundtrip_tests,
  ),
  ("CanonicalCompletion: wraps", run_completion_tests(wrap_tests)),
  ("CanonicalCompletion: wraps (edit-derived)", run_wrap_seg_tests),
  ("CanonicalCompletion: linebreaks", run_completion_tests(linebreak_tests)),
  ("CanonicalCompletion: clippable-guard", clippable_guard_tests),
];
