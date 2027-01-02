/* Tests for Haz3lcore.MarkerParse's text round-trip.
 *
 * Property under test: any *parser-originated* program survives the
 * text round-trip — `to_text(p) == to_text(of_text(to_text(p)) |> persist)`.
 * Programs that originate from text are parser-canonical by construction,
 * so all the grout placement decisions have already been settled by the
 * parser before to_text sees them.
 *
 *   - TutorialLessons (`Slow`): the same check over every shipped .hzt
 *     lesson's impl and hidden tests. These are authored as text by hand,
 *     so they are the ones that can spell a hole the round-trip drops.
 *   - DocSlides (`Slow`): per-slide text fixed-point check. The shipped
 *     slides were created via the editor, which routes every keystroke
 *     through the parser, so they qualify. Complemented by
 *     Test_ReparseDocSlides, which asserts the stronger structural
 *     equality on the persisted `backup_text` field — text equality
 *     alone can mask a segment-shape divergence that prints the same.
 *   - TextReproducers (`Quick`): hand-picked text inputs that exercise
 *     specific shapes (let with hole, `?` token, `?((x))`, ...). These
 *     run on `-q` so we can iterate quickly.
 *   - Property (`Slow`): QCheck generates an arbitrary `Exp.t`, renders
 *     it through the standard show path (ExpToSegment + Printer with
 *     `~holes="?"`) to get a Hazel source text, then parses that text
 *     via the round-trip to establish a parser-canonical baseline, and
 *     checks the fixed-point. This sidesteps the ExpToSegment-vs-parser
 *     discrepancy (e.g. `Ap(EmptyHole, Parens(Var x))` where ExpToSegment
 *     emits a Grout in the function position that the parser doesn't
 *     reconstruct after marker deletion).
 *
 * Projectors round-trip through trigger syntax (`^^fold(body)` etc.):
 * `Printer.of_segment` unfolds them via `Triggers.projector_to_invoke`
 * and the parser reconstructs the wrapper via `Triggers.expand_projector`. */

open Alcotest;
open Haz3lcore;

let parse_or_fail = text =>
  switch (MarkerParse.of_text(~root=Exp, text)) {
  | Some(z) => z
  | None => Alcotest.fail("of_text returned None on: " ++ text)
  };

let roundtripped_text = (z: Zipper.t): string =>
  MarkerParse.to_text(z) |> parse_or_fail |> MarkerParse.to_text;

/* `load` runs in the test, so that listing the tests parses no slide. */
let slide_roundtrip_case = ((name, load): (string, unit => Zipper.t)) =>
  test_case(
    name,
    `Slow,
    () => {
      let z = load();
      let before = MarkerParse.to_text(z);
      let after = roundtripped_text(z);
      check(
        string,
        "marker text round-trip is fixed-point for " ++ name,
        before,
        after,
      );
    },
  );

/* Slides are text-backed (committed .hz): materialize each via the load
   path so the usual fixed-point check applies. (Includes the B2T2
   slides: they were excluded when each cost ~2s via the typing parser,
   but the fast path loads them in milliseconds.) */
let doc_slide_cases =
  Web.Init.documentation_slides
  |> List.map(~f=((name, p: PersistentZipper.t)) =>
       (name, () => PersistentZipper.unpersist(p, ~root=Exp))
     )
  |> List.map(~f=slide_roundtrip_case);

/* The .hzt lessons are authored as text too, so every section of each one
   must be a fixed point: what TutorialText parsed and the editor reprints
   has to be the text in the file, or `tutorial-decode` would not reproduce
   its own source. A hole regrout does not re-insert fails here.
   `hazel tutorial-verify --verbose` prints the diff. */
let tutorial_lesson_cases =
  List.zip_exn(Web.TutorialText.lessons, Tutorialslides.Slides.all)
  |> List.concat_map(~f=((lesson: Web.TutorialText.lesson, (_, source))) => {
       let spec = () => Lazy.force(lesson.spec);
       [
         (lesson.title ++ " (impl)", () => spec().your_impl),
         (lesson.title ++ " (tests)", () => spec().hidden_tests.tests),
       ]
       @ (
         Web.TutorialText.has_solution(source)
           ? [
             (
               lesson.title ++ " (solution)",
               () => Option.value_exn(spec().solution),
             ),
           ]
           : []
       );
     })
  |> List.map(~f=slide_roundtrip_case);

let text_fixed_point_case = (~name, text) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = text |> parse_or_fail;
      let before = MarkerParse.to_text(z);
      let after = roundtripped_text(z);
      check(
        string,
        "text round-trip is fixed-point starting from: " ++ text,
        before,
        after,
      );
    },
  );

let text_reproducer_cases = [
  text_fixed_point_case(~name="flat let with hole", "let x = ¿ in x"),
  text_fixed_point_case(~name="explicit ? token", "?"),
  text_fixed_point_case(~name="?((x))", "?((x))"),
  text_fixed_point_case(~name="?(([]))", "?(([]))"),
  text_fixed_point_case(~name="?((1))", "?((1))"),
  /* Edge cases — small inputs that exercise places the round-trip could
   * plausibly trip up: holes in non-Exp positions, holes adjacent to
   * comments, refractor + hole, multiple holes, backtick identifiers,
   * trailing whitespace, etc. Add new shapes here as we find them. */
  text_fixed_point_case(~name="empty input", ""),
  text_fixed_point_case(~name="only whitespace", "  \n  "),
  text_fixed_point_case(~name="only comment", "# hello "),
  text_fixed_point_case(~name="an empty line note", "#"),
  text_fixed_point_case(
    ~name="a missing operand before a line comment",
    "1 + # note",
  ),
  text_fixed_point_case(
    ~name="a line comment inside a tuple",
    "(1, # note\n)",
  ),
  text_fixed_point_case(~name="comment then hole", "# leading comment \n¿"),
  text_fixed_point_case(~name="hole in pattern position", "let ¿ = 1 in 2"),
  text_fixed_point_case(~name="hole in type position", "let x : ¿ = 1 in x"),
  text_fixed_point_case(~name="multiple adjacent holes", "let x = ¿ in ¿"),
  text_fixed_point_case(~name="hole inside list literal", "[1, ¿, 3]"),
  text_fixed_point_case(~name="hole inside tuple", "(1, ¿, 3)"),
  text_fixed_point_case(~name="refractor wrapping a hole", "^^probe(¿)"),
  text_fixed_point_case(
    ~name="nested refractors with hole",
    "^^probe(^^statics(¿))",
  ),
  text_fixed_point_case(
    ~name="backtick identifier with hole",
    "let `weird name` = ¿ in `weird name`",
  ),
  text_fixed_point_case(
    ~name="trailing newline preserved",
    "let x = 1 in x\n",
  ),
  text_fixed_point_case(
    ~name="string literal alongside hole",
    "let s = \"hello\" in ¿",
  ),
  /* Shape from Tuples slide: let with Seq RHS, hole body, inside parens. */
  text_fixed_point_case(
    ~name="seq-RHS let with hole body in parens",
    "((let x = a;b in ¿))",
  ),
  text_fixed_point_case(
    ~name="seq-RHS let inside projector",
    "^^fold((let x = a;b in ¿))",
  ),
];

/* A marker whose removal leaves a complete term used to be lost (#2518):
   `[¿]` reloaded as `[]`, because of_text destructed the marker and relied
   on regrout to put Grout back. Markers are now swapped for Grout in
   place; check the reload prints the same text AND that the hole survives
   the load-time regrout (PersistentZipper's fast path runs one). */
let sole_hole_case = (~name, text) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = parse_or_fail(text);
      check(
        string,
        "marker preserved by of_text",
        text,
        MarkerParse.to_text(z),
      );
      let z = Zipper.remold_regrout(Left, ~root=Exp, z);
      check(string, "hole survives regrout", text, MarkerParse.to_text(z));
    },
  );

let sole_hole_cases = [
  sole_hole_case(~name="sole list element", "[¿]"),
  sole_hole_case(
    ~name="sole list element, typed let",
    "let xs : [Int] = [¿] in xs",
  ),
  sole_hole_case(~name="nested sole list element", "[[¿]]"),
  sole_hole_case(~name="sole parenthesized", "(¿)"),
  sole_hole_case(~name="sole argument", "f(¿)"),
  sole_hole_case(~name="list with hole and element", "[¿, 1]"),
  /* the concave marker takes the same swap, as an operator hole */
  sole_hole_case(~name="concave operator hole", "1 ⧖ 2"),
  sole_hole_case(~name="concave hole in a let body", "let x = 1 in x ⧖ 2"),
];

/* #2980. Check the first load, before a misplaced closing quote can
   become a fixed point. */
let loaded = text => MarkerParse.to_text(parse_or_fail(text));

let quote_case = (name, text, expected) =>
  test_case(name, `Quick, () => check(string, name, expected, loaded(text)));

let quote_cases = [
  quote_case(
    "empty string before newline",
    "let s = \"\nin s",
    "let s = \"\"\nin s",
  ),
  quote_case("unclosed label", "`abc\n1", "`abc`\n⧖1"),
  quote_case(
    "line comment leaves the next binding outside",
    "let x = 1 in # todo\nlet y = 2 in\nx + y",
    "let x = 1 in # todo\nlet y = 2 in\nx + y",
  ),
  quote_case("multiline comment", "#(a\nb)# 1", "#(a\nb)# 1"),
];

/* An unmatched quote ends on its opening line, before the following code. */
let restores_line_end_quote = (quote, body, rest) => {
  let prefix = "let s = ";
  let start = prefix ++ quote ++ body;
  String.equal(loaded(start ++ rest), start ++ quote ++ rest);
};

/* A real closing quote on a later line takes precedence over recovery. */
let preserves_multiline_quote = (quote, body, rest) => {
  let text = quote ++ body ++ rest ++ quote;
  String.equal(loaded(text), text);
};

let quoted_lines =
  QCheck.make(
    ~print=QCheck.Print.(triple(string, string, string)),
    QCheck.Gen.
      /* Only rest can introduce the next line or close this quote. */
      (
        let+ (quote, body, rest) =
          triple(
            oneof_list(["\"", Token.label_delim]),
            oneof([
              MenhirParser.AST.gen_string_literal,
              oneof_list(["", "abc", "é👍", "¿", "⧖", "á"]),
            ]),
            oneof([
              oneof_list(["\nin s", "\nin 1", "\n\nin s"]),
              map(n => "\nin " ++ Int.to_string(n), nat_small),
            ]),
          );
        let body =
          String.filter(body, ~f=c =>
            !Char.equal(c, '\n') && !String.mem(quote, c)
          );
        (quote, body, rest)
      ),
  );

let quote_law =
  QuickAndSlow.law(
    ~quick=5,
    ~count=80,
    "restore only missing line-end quotes",
    quoted_lines,
    ((quote, body, rest)) =>
    (
      restores_line_end_quote(quote, body, rest)
      || QCheck.Test.fail_report("restores_line_end_quote")
    )
    && (
      preserves_multiline_quote(quote, body, rest)
      || QCheck.Test.fail_report("preserves_multiline_quote")
    )
  );

/* A literal marker prints exactly like a hole. Check the shape and the
   number of folds around each actual piece of grout, before and after a save. */
let rec holes_in_folds = (depth, seg: Segment.t) =>
  List.concat_map(
    seg,
    ~f=
      fun
      | Grout(g) => [(depth, g.shape)]
      | Tile(t) => List.concat_map(t.children, ~f=holes_in_folds(depth))
      | Projector(p) => holes_in_folds(depth + 1, [p.syntax])
      | Secondary(_) => [],
  );

let check_folded_holes = (text, expected) => {
  let load = text => PersistentZipper.from_backup_text(text, ~root=Exp);
  let check_holes = z => {
    check(string, "reprinted", text, MarkerParse.to_text(z));
    check(
      list(pair(int, testable(Grout.pp_shape, Grout.equal_shape))),
      text,
      expected,
      holes_in_folds(0, Zipper.zip(z)),
    );
  };
  check_holes(parse_or_fail(text));
  let z = load(text);
  check_holes(z);
  check_holes(load(PersistentZipper.persist(z).backup_text));
};

let folded_holes = [
  test_case("a hole in a fold", `Quick, () =>
    check_folded_holes("x + ^^fold(¿)", [(1, Convex)])
  ),
  test_case("a hole before a call and one in a fold", `Quick, () =>
    check_folded_holes("¿(x) + ^^fold(¿)", [(0, Convex), (1, Convex)])
  ),
];

let folded_roundtrip = {
  let bodies =
    QCheck.oneof_list([
      ("¿", Grout.Convex),
      ("f(¿)", Convex),
      ("[¿]", Convex),
      ("1 ⧖ 2", Concave),
    ]);
  QuickAndSlow.law(
    ~quick=4,
    ~count=40,
    "saving and loading keeps holes inside and outside folds",
    QCheck.pair(QCheck.int_range(1, 3), bodies),
    ((depth, (body, shape))) => {
      let rec fold = (n, body) =>
        n == 0 ? body : fold(n - 1, "^^fold(" ++ body ++ ")");
      let text = "¿(x) + " ++ fold(depth, body);
      check_folded_holes(text, [(0, Convex), (depth, shape)]);
      true;
    },
  );
};

/* Render an arbitrary `Exp.t` to source text (same path
 * `QCheck_Util.arb_exp_full` uses for `show`), then parse it. Going through
 * the parser canonicalizes the segment so the fixed-point check is
 * apples-to-apples. */
let render_exp_as_text = (exp: Language.Exp.t): string =>
  exp
  |> ExpToSegment.exp_to_segment(
       ~ctx=ExpToSegment.in_scope_everywhere,
       ~settings=ExpToSegment.Settings.editable(~inline=true),
       _,
     )
  |> Printer.of_segment(~holes="?", _);

let arb_exp_roundtrip =
  QuickAndSlow.law(
    ~quick=5,
    ~count=50,
    ~slow_cases=QCheck_Util.arb_exp_full(),
    "TextRoundtrip: parser-canonical exp text round-trips",
    QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()),
    exp => {
      let text = render_exp_as_text(exp);
      MarkerParse.of_text(~root=Exp, text)
      |> Option.exists(~f=z =>
           String.equal(MarkerParse.to_text(z), roundtripped_text(z))
         );
    },
  );

/* Concave-grout marker (`⧖`): an operator hole. The fast parse must
   accept it (that is the point of the marker — `1 ¿ 2` lexes as three
   operands and rejects, poisoning every reload of a text-persisted
   document that contains an infix hole), and the canonical print must
   be a fast-parse fixed point. */
let concave_fast_case = (~name, text) =>
  test_case(
    name,
    `Quick,
    () => {
      switch (FastParse.parsed_of_text(~root=Sort.Exp, text)) {
      | Error(why) => fail("fast parse rejected: " ++ why)
      | Ok(_) => ()
      };
      /* fast-parse fixed point via the persistence load path */
      switch (
        PersistentZipper.parse_text(~source="test", ~root=Sort.Exp, text)
      ) {
      | None => fail("parse_text returned None")
      | Some(z) =>
        let printed = MarkerParse.to_text(z);
        check(string, "print is the input", text, printed);
        switch (FastParse.parsed_of_text(~root=Sort.Exp, printed)) {
        | Error(why) => fail("reprint not fast-parseable: " ++ why)
        | Ok(_) => ()
        };
      };
    },
  );

let concave_marker_cases = [
  concave_fast_case(
    ~name="infix hole",
    "let x : Int = 1 \xe2\xa7\x96 2 in\nx",
  ),
  concave_fast_case(
    ~name="infix hole chain",
    "1 \xe2\xa7\x96 2 \xe2\xa7\x96 3",
  ),
  concave_fast_case(
    ~name="infix hole among operators",
    "1 + 2 \xe2\xa7\x96 3 * 4",
  ),
  /* NB `¿ ⧖ 2` standalone is NOT a legitimate case: load-time
     normalization (parse_text remold_regrouts fast results) deletes
     grout at fitting junctions, and no real zipper persists
     non-normal text. The canonical operand-hole-at-misfit shape: */
  concave_fast_case(~name="operand hole at misfit", "1 + \xc2\xbf * 2"),
  concave_fast_case(
    ~name="operator and operand holes in one program",
    "let x : Int = \xc2\xbf in\n1 \xe2\xa7\x96 x",
  ),
  /* legacy `¿`-as-infix text (persisted before the concave marker):
     still loads via the recovering parser and CANONICALIZES to the
     new spelling — the reprint must fast-parse */
  test_case("legacy infix ¿ canonicalizes to ⧖", `Quick, () =>
    switch (MarkerParse.of_text(~root=Sort.Exp, "1 \xc2\xbf 2")) {
    | None => fail("legacy parse failed")
    | Some(z) =>
      let printed = MarkerParse.to_text(z);
      switch (FastParse.parsed_of_text(~root=Sort.Exp, printed)) {
      | Error(why) =>
        fail("canonicalized legacy text not fast-parseable: " ++ why)
      | Ok(_) => ()
      };
    }
  ),
  /* slow-path parity: the marker also round-trips through the
     recovering parser */
  text_fixed_point_case(
    ~name="infix hole (recovering parser)",
    "1 \xe2\xa7\x96 2",
  ),
  /* the marker in every sort the editor molds it for: a document with
     a pattern/type/type-pattern hole must load on the fast path too */
  concave_fast_case(~name="pattern hole", "let x \xe2\xa7\x96 y = 1 in\n2"),
  concave_fast_case(~name="fun parameter hole", "fun x \xe2\xa7\x96 y -> x"),
  /* a hole right after a pattern's annotation is a TYPE hole, as the
     editor molds it (`Foo` is a type); EditedGrout checks the sorts */
  concave_fast_case(
    ~name="type hole after a pattern annotation (constructor)",
    "let x : Int \xe2\xa7\x96 Foo = 1 in\nx",
  ),
  concave_fast_case(
    ~name="type hole in a parenthesized ascription",
    "let x : (Int \xe2\xa7\x96 Bool) = 1 in\nx",
  ),
  concave_fast_case(
    ~name="type hole beside an arrow",
    "type t = Int -> Bool \xe2\xa7\x96 String in\n1",
  ),
  concave_fast_case(
    ~name="type-pattern hole",
    "let f : poly a \xe2\xa7\x96 b -> Int = 1 in\nf",
  ),
  concave_fast_case(
    ~name="type hole after a pattern annotation",
    "let x : Int \xe2\xa7\x96 y = 1 in\n2",
  ),
  concave_fast_case(
    ~name="pattern hole after a parenthesized annotated fun parameter",
    "fun (x : Int) \xe2\xa7\x96 y -> 1",
  ),
];

/* The point of the marker, end to end: grout the EDITOR leaves behind
   (simulated typing — two operands with nothing between them) must
   persist as text that reloads on the fast path, keep its grout, and
   reprint as a fixed point. Any bail here is a document that would hit
   the recovering parser on every load. */
let deep_concave_count = (seg: Segment.t): int => {
  let rec go = (seg: Segment.t) =>
    List.fold(
      ~f=
        (n, p: Piece.t) =>
          switch (p) {
          | Grout({ shape: Concave, _ }) => n + 1
          | Tile(t) => n + List.sum((module Int), t.children, ~f=go)
          | _ => n
          },
      ~init=0,
      seg,
    );
  go(seg);
};

/* Every tile's tokens with the sort it is molded at, and every grout's
   shape, in order: what the user sees (colours, which holes) and what
   MakeTerm reads. */
let molds = (seg: Segment.t): string => {
  let rec go = (seg: Segment.t) =>
    List.map(
      seg,
      ~f=
        fun
        | Piece.Tile(t) => {
            let label = Tile.label(t);
            let sort = ":" ++ Sort.show(t.sort);
            let children = List.map(t.children, ~f=c => "[" ++ go(c) ++ "]");
            String.concat(~sep=" ", label @ children) ++ sort;
          }
        | Grout({ shape: Concave, _ }) => "{op hole}"
        | Grout({ shape: Convex, _ }) => "{hole}"
        | Projector(_) => "{projector}"
        | Secondary(w) => Secondary.get_string(w.content),
    )
    |> String.concat(~sep=" ");
  go(seg);
};

let sem_term = (z: Zipper.t) => MakeTerm.from_zip_for_sem(z, ~root=Exp).term;

let term_testable =
  testable(
    Fmt.using(
      e =>
        Language.Exp.show(
          Language.Grammar.map_exp_annotation(
            _ => Language.IdTagged.IdTag.temp(),
            e,
          ),
        ),
      Fmt.string,
    ),
    Language.Equality.(equality(syntactic_settings)).exp,
  );

/* The fast load path and the recovering parser must agree on persisted
   text: same term from both. */
let check_fast_matches_slow = (text: string, fast: Zipper.t) =>
  switch (MarkerParse.of_text(~root=Exp, text)) {
  | None => fail("recovering parser returned None on: " ++ text)
  | Some(slow) =>
    check(
      term_testable,
      "fast load gives the slow-path term",
      sem_term(slow),
      sem_term(fast),
    )
  };

/* With [~fast=false] the fast parser leaves the text to the editor's. */
let check_edited_grout = (~fast, typed) => {
  let z = Option.value_exn(Parser.to_zipper(typed, ~root=Exp));
  let concave = deep_concave_count(Zipper.unselect_and_zip(z));
  check(bool, "typing left concave grout", true, concave > 0);
  let persisted = PersistentZipper.persist(z);
  let text = Util.StringUtil.strip_final_newline(persisted.backup_text);
  switch (
    FastParse.parsed_of_text(
      ~materialize=Triggers.invoked_projector,
      ~collect_refractors=true,
      ~root=Sort.Exp,
      text,
    )
  ) {
  | Error(why) when fast =>
    fail("persisted text bailed to the slow path: " ++ why)
  | Ok(_) when !fast => fail("no longer left to the editor")
  | Error(_)
  | Ok(_) => ()
  };
  switch (
    PersistentZipper.parse_text(
      ~source="test",
      ~root=Exp,
      persisted.backup_text,
    )
  ) {
  | None => fail("parse_text returned None")
  | Some(z') =>
    check(
      string,
      "reprint is the persisted text",
      text,
      MarkerParse.to_text(z'),
    );
    check(
      int,
      "concave grout survives the reload",
      concave,
      deep_concave_count(Zipper.unselect_and_zip(z')),
    );
    check(
      string,
      "reload molds every tile at the sort the editor had",
      molds(Zipper.unselect_and_zip(z)),
      molds(Zipper.unselect_and_zip(z')),
    );
    check_fast_matches_slow(text, z');
  };
};

let edited_grout_fast_case = (~name, ~fast=true, typed) =>
  test_case(name, `Quick, () => check_edited_grout(~fast, typed));

let keyword_cases = {
  open QCheck.Gen;
  let keyword = oneof_list(Token.base_typs);
  let* a = keyword;
  let* b = keyword;
  let+ text =
    oneof_list([
      "type t = " ++ a ++ " " ++ b ++ " in 1",
      "let x : " ++ a ++ " " ++ b ++ " = 1 in x",
      "let y = 1 in y " ++ a,
    ]);
  (a, text);
};

/* A base type and a constructor spelled alike have different sorts, preserved across reload. */
let keyword_sorts_survive = ((word, text)) => {
  let keyword = sort =>
    molds(Option.value_exn(Parser.to_segment(word, ~root=sort)));
  check(
    bool,
    "keyword_sorts_survive",
    false,
    String.equal(keyword(Typ), keyword(Exp)),
  );
  check_edited_grout(~fast=true, text);
  true;
};

let keyword_law =
  QuickAndSlow.law(
    ~quick=3,
    ~count=150,
    "keyword_sorts_survive",
    QCheck.make(~print=snd, keyword_cases),
    keyword_sorts_survive,
  );

let edited_grout_cases = [
  edited_grout_fast_case(~name="exp: let body", "let x = 1 in x 2"),
  edited_grout_fast_case(~name="exp: among operators", "1 + 2 3 * 4"),
  /* What follows the hole is a type to the editor, a value to Menhir. */
  edited_grout_fast_case(
    ~name="exp: after an ascription",
    ~fast=false,
    "1 : Int y",
  ),
  edited_grout_fast_case(~name="pat: let", "let x y = 1 in 2"),
  /* A hole typed right after a pattern's annotation is a TYPE-level
     hole, and the name after it a type variable: the reload must not
     turn it into a pattern variable. */
  edited_grout_fast_case(
    ~name="typ: after a let annotation",
    "let x : Int y = 1 in y",
  ),
  edited_grout_fast_case(
    ~name="typ: after a fun-parameter annotation",
    "fun x : Int y -> y",
  ),
  edited_grout_fast_case(
    ~name="typ: after a fun-parameter annotation, two holes",
    "fun x : Int y z -> y",
  ),
  edited_grout_fast_case(
    ~name="typ: after an annotated unit parameter",
    "fun () : Int y -> 1",
  ),
  edited_grout_fast_case(
    ~name="typ: after the last of several fun parameters",
    "fun x, y : Int z -> 1",
  ),
  edited_grout_fast_case(
    ~name="typ: after a case-rule annotation",
    "case 1 | y : Int z => 1 end",
  ),
  edited_grout_fast_case(
    ~name="typ: after an annotation in parens",
    "let (x : Int y) = 1 in x",
  ),
  edited_grout_fast_case(
    ~name="typ: after a module annotation",
    "module M : T y = {} in 1",
  ),
  edited_grout_fast_case(
    ~name="typ: after an annotation, then an arrow",
    "let x : Int y -> z = 1 in x",
  ),
  /* the editor molds a literal there as a pattern */
  edited_grout_fast_case(
    ~name="pat: literal after a let annotation",
    "let x : Int 1 = 1 in x",
  ),
  edited_grout_fast_case(
    ~name="pat: literal after a fun-parameter annotation",
    "fun x : Int \"s\" -> 1",
  ),
  edited_grout_fast_case(
    ~name="pat: type variable, then a literal",
    "let x : Int y 1 = 1 in x",
  ),
  edited_grout_fast_case(
    ~name="pat: after a parenthesized annotated fun parameter",
    "fun (x : Int) y -> 1",
  ),
  edited_grout_fast_case(
    ~name="pat: after a parenthesized annotated fun parameter, then more",
    "fun (x : Int) y, z -> 1",
  ),
  edited_grout_fast_case(
    ~name="pat: deleted arrow in an annotation",
    "let x : Int Bool = 1 in x",
  ),
  edited_grout_fast_case(~name="pat: fun parameter", "fun x y -> x"),
  edited_grout_fast_case(~name="typ: alias", "type t = Int Bool in 1"),
  edited_grout_fast_case(
    ~name="typ: beside an arrow",
    "type t = Int -> Bool String in 1",
  ),
  edited_grout_fast_case(
    ~name="typ: parenthesized annotation",
    "let x : (Int Bool) = 1 in x",
  ),
  edited_grout_fast_case(
    ~name="typ: in an unparenthesized tuple alias",
    "type t = Int, Bool String in 1",
  ),
  edited_grout_fast_case(~name="tpat: alias binder", "type a b = Int in 1"),
  edited_grout_fast_case(
    ~name="all sorts in one program",
    "let f = fun x y -> x 1 in f(2) 3",
  ),
];

/* Fast and slow loads agree on everything the editor writes: programs
   typed through the simulated-typing parser (operator holes in every
   sort), saved as text, then loaded both ways. Require the fast path for
   bare tuples. Some ascriptions still need recovery. Unlike EditedGrout,
   molds are not compared: after a type hole the editor can mold an `->` as
   Any (`let x : Int Bool -> Int`), which the reload reads as the type arrow
   it is. */
let fast_slow_case = (~require_fast, typed) =>
  test_case(
    typed,
    `Quick,
    () => {
      let z = Option.value_exn(Parser.to_zipper(typed, ~root=Exp));
      let text =
        Util.StringUtil.strip_final_newline(
          PersistentZipper.persist(z).backup_text,
        );
      let loaded =
        if (require_fast) {
          switch (PersistentZipper.fast_load(~root=Exp, text)) {
          | Error(why) => fail("fast load failed: " ++ why)
          | Ok((_, z)) => z
          };
        } else {
          switch (
            PersistentZipper.parse_text(~source="test", ~root=Exp, text)
          ) {
          | None => fail("parse_text returned None")
          | Some(z) => z
          };
        };
      check_fast_matches_slow(text, loaded);
    },
  );

let fast_slow_cases =
  List.map(
    ~f=fast_slow_case(~require_fast=false),
    [
      "1 2",
      "1 2 3 4",
      "1 + 2 3 * 4",
      "true || false true",
      "f(1 2)",
      "(1 2, 3)",
      "[1 2, 3]",
      "[1, 2 3]",
      "(a=1 2, b=3)",
      "let t = (a=1, b=2 3) in t",
      "case x | 1 => 2 3 end",
      "case x | 1 2 => 3 end",
      "case x | 1 => 2 | 3 => 4 5 end",
      "let x = 1 2 in x",
      "let x = 1 in x 2",
      "fun x -> x 1",
      "if true then 1 2 else 3",
      "if true then 1 else 2 3",
      "1; 2 3",
      "1 2; 3",
      "-1 2",
      "!true false",
      "1 :: 2 3",
      "\"a\" \"b\"",
      "1 2 : Int",
      "1 : Int y",
      "1 : Int 2",
      "test 1 2 end",
      "module M = {let a = 1 2; let b = 3} in M.a",
      "module M = {let a = 1; let b = 3 4} in M.a",
      "let x y = 1 in 2",
      "let (x y, z) = 1 in 2",
      "let [x y] = 1 in 2",
      "let x :: y z = 1 in 2",
      "let (a=x y, b=z) = 1 in 2",
      "fun x y -> 1",
      "fun (x y) -> 1",
      "fun x y, z -> 1",
      "fun x, y z -> 1",
      "fun x : Int y -> 1",
      "fun (x : Int) y -> 1",
      "case 1 | x y => 2 end",
      "let x : Int y = 1 in 2",
      "let x : Int y :: z = 1 in x",
      "let x : Int y : Bool = 1 in x",
      "let x : Int 1.5 = 1 in x",
      "let x : Int true = 1 in x",
      "let x : Int Foo = 1 in x",
      "let x : Int [y] = 1 in x",
      "let x : Int ? = 1 in x",
      "let x : Int () = 1 in x",
      "let x : Int Bool = 1 in x",
      "let x : Int poly a -> a = 1 in x",
      "type t = Int Bool in 1",
      "type t = Int -> Bool String in 1",
      "type t = Int Bool -> String in 1",
      "type t = (Int, Bool String) in 1",
      "type t = [Int Bool] in 1",
      "type t = + A + B C in 1",
      "type t = A + B C in 1",
      "type t = A(Int Bool) + B in 1",
      "type t = poly a -> a Int in 1",
      "type t = rec a -> a Int in 1",
      "let x : Int Bool -> Int = 1 in x",
      "let x : (Int Bool) = 1 in x",
      "fun (x : Int Bool) -> x",
      "fun x : Int Bool -> x",
      "let f : poly a b -> Int = 1 in f",
      "type t = (a=Int Bool, b=Int) in 1",
      "type a b = Int in 1",
      "typfun a b -> 1",
      "type t = poly a b -> a in 1",
      "let f = fun x y -> x 1 in f(2) 3",
      "let x = in 1 2",
      "1 +  2 3",
      "1 2 +",
    ],
  )
  @ List.map(
      ~f=fast_slow_case(~require_fast=true),
      [
        "use A, B, C in 1",
        "type t = [Int, Bool String] in 1",
        "use Int, Bool String in 1",
        "f@<Int, Bool String>",
        "type t = x=Int, y=Bool in 1",
        "type t = [x=Int, y=Bool] in 1",
        "type t = x=Int, y=Bool String in 1",
        "type t = Int -> Bool, String in 1",
        "type t = Int, Bool -> String in 1",
        "type t = Int -> Bool, String String in 1",
      ],
    );

let slow_parse_note_cases = [
  test_case(
    "The note reports UTF-8 bytes",
    `Quick,
    () => {
      let note =
        PersistentZipper.slow_parse_note(
          ~source="cli",
          ~why="failed",
          "1 ¿ 2",
        );
      check(
        bool,
        "the hole marker occupies two bytes",
        true,
        String.is_substring(note, ~substring=", 6 bytes)"),
      );
    },
  ),
  test_case(
    "The note keeps non-ASCII text readable",
    `Quick,
    () => {
      let note =
        PersistentZipper.slow_parse_note(
          ~source="cli",
          ~why="found ⧖",
          String.make(59, 'a') ++ "¿¿",
        );
      check(
        bool,
        "markers as typed, cut between characters: " ++ note,
        true,
        String.is_substring(note, ~substring="found ⧖")
        && String.is_suffix(note, ~suffix="a¿..."),
      );
    },
  ),
  test_case(
    "A slow parse's note is one line",
    `Quick,
    () => {
      let note =
        PersistentZipper.slow_parse_note(
          ~source="lesson\nname",
          ~why="menhir: (Failure\n  \"at line 1\")",
          "let x = f y in\nx",
        );
      check(
        bool,
        "preserves the escaped source label",
        true,
        String.is_substring(note, ~substring="lesson\\nname"),
      );
      check(
        bool,
        "no line break in " ++ note,
        false,
        String.contains(note, '\n'),
      );
    },
  ),
];

/* Source, sharing and the backup all preserve the complete written text. */
let roundtrips_comments = ((text, _)) => {
  let z = parse_or_fail(text);
  let loaded = PersistentZipper.from_backup_text(text ++ "\n", ~root=Exp);
  let saved = PersistentZipper.persist(loaded);
  String.equal(text, MarkerParse.to_text(z))
  && String.equal(text, roundtripped_text(z))
  && String.equal(saved.backup_text, text ++ "\n")
  || QCheck.Test.fail_reportf(
       "printed %S, then %S and saved %S",
       MarkerParse.to_text(z),
       roundtripped_text(z),
       saved.backup_text,
     );
};

let tests = [
  ("TextRoundtrip.Quotes", quote_cases @ quote_law),
  ("TextRoundtrip.SlowParseNote", slow_parse_note_cases),
  ("TextRoundtrip.TextReproducers", text_reproducer_cases),
  (
    "TextRoundtrip.Comments",
    QuickAndSlow.law(
      ~quick=12,
      ~count=100,
      "Read, print and read with exactly the hashes in the source",
      CommentExamples.arb,
      roundtrips_comments,
    ),
  ),
  ("TextRoundtrip.SoleHoles", sole_hole_cases),
  ("TextRoundtrip.FoldedHoles", folded_holes @ folded_roundtrip),
  ("TextRoundtrip.ConcaveMarker", concave_marker_cases),
  ("TextRoundtrip.EditedGrout", keyword_law @ edited_grout_cases),
  ("TextRoundtrip.EditedGroutFastSlow", fast_slow_cases),
  ("TextRoundtrip.DocSlides", doc_slide_cases),
  ("TextRoundtrip.TutorialLessons", tutorial_lesson_cases),
  ("TextRoundtrip.Property", arb_exp_roundtrip),
];
