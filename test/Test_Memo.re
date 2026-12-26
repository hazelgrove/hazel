open Alcotest;
open Haz3lcore;
open Web;

/* Each of these memos once wrapped a curried function, so it cached only
   the partial application on the first argument and reran the body on
   every call. A repeat call must now return the cached value itself. */
let same = (name: string, f: unit => 'a): unit =>
  check(
    bool,
    name ++ ": a repeat call returns the cached value",
    true,
    phys_equal(f(), f()),
  );

/* The converse: a different key must miss, so a key that is too coarse
   (an argument left out of the tuple) would return a stale value. */
let differs = (name: string, f: unit => 'a, g: unit => 'a): unit =>
  check(
    bool,
    name ++ ": a different key does not return the cached value",
    false,
    phys_equal(f(), g()),
  );

let parse_segment = (s: string): Segment.t =>
  switch (Parser.to_segment(~root=Exp, s)) {
  | None => Alcotest.fail("failed to parse: " ++ s)
  | Some(seg) => seg
  };

let parse_zipper = (s: string): Zipper.t =>
  switch (Parser.to_zipper(~root=Exp, s)) {
  | None => Alcotest.fail("failed to parse: " ++ s)
  | Some(z) => z
  };

let of_delim' = (~token="let", ~plurality=3, ~is_complete=true, ()) =>
  Code.of_delim'((
    token,
    plurality,
    Sort.Exp,
    true,
    false,
    is_complete,
    false,
    FontMetrics.init,
  ));

let tests = (
  "Memo",
  [
    test_case(
      "Measured per segment, shapes and rows",
      `Quick,
      () => {
        let seg = parse_segment("let x = 1 in x + 2");
        same("Measured.of_segment", () =>
          Measured.of_segment(
            seg,
            ProjectorCore.Shape.Map.empty,
            Id.Map.empty,
          )
        );
        same("Measured.of_program_segment", () =>
          Measured.of_program_segment(
            seg,
            ProjectorCore.Shape.Map.empty,
            Id.Map.empty,
          )
        );
      },
    ),
    /* A page recomputes its editors in turn, a Code exercise some ten of
       them; a memo that holds fewer evicts each before its next use. */
    test_case(
      "terms and statics of a page's editors outlive a pass over them",
      `Quick,
      () => {
        let segs =
          List.init(24, ~f=i =>
            parse_segment("let x = " ++ string_of_int(i) ++ " in x + 2")
          );
        let ctx = Language.Builtins.ctx_init(Some(Int));
        let pass = () =>
          List.map(
            segs,
            ~f=seg => {
              let made = MakeTerm.go(seg);
              let (info_map, _) =
                Language.Statics.mk(Language.CoreSettings.on, ctx, made.term);
              (made, info_map);
            },
          );
        let (first, second) = (pass(), pass());
        check(
          bool,
          "MakeTerm.go",
          true,
          List.equal(((a, _), (b, _)) => phys_equal(a, b), first, second),
        );
        check(
          bool,
          "Statics.mk",
          true,
          List.equal(((_, a), (_, b)) => phys_equal(a, b), first, second),
        );
      },
    ),
    test_case(
      "completions of a page's unfinished editors outlive a pass over them",
      `Quick,
      () => {
        let segs =
          List.init(12, ~f=i =>
            parse_segment("let x = (" ++ string_of_int(i) ++ " in x")
          );
        let pass = () => List.map(segs, ~f=CanonicalCompletion.for_editor);
        let (first, second) = (pass(), pass());
        check(
          bool,
          "each is completed",
          true,
          List.for_all(first, ~f=r => !List.is_empty(r.insertions)),
        );
        check(
          bool,
          "CanonicalCompletion.for_editor",
          true,
          List.equal(phys_equal, first, second),
        );
      },
    ),
    /* The bound has to be above the number of projectors on a slide: the color
       slide has 147, and they are asked for in turn (2628/F25). */
    test_case(
      "terms of a slide's projectors outlive a pass over them",
      `Quick,
      () => {
        let segs =
          List.init(200, ~f=i => parse_segment(string_of_int(i) ++ " + 1"));
        let pass = () => List.map(segs, ~f=MakeTerm.for_projection);
        let (first, second) = (pass(), pass());
        check(
          bool,
          "each has a term",
          true,
          List.for_all(first, ~f=Option.is_some),
        );
        check(
          bool,
          "MakeTerm.for_projection",
          true,
          List.equal(phys_equal, first, second),
        );
      },
    ),
    test_case("Code token per token and styling", `Quick, () =>
      same("Code.of_delim'", () =>
        Code.of_delim'((
          "let",
          3,
          Exp,
          true,
          false,
          true,
          false,
          FontMetrics.init,
        ))
      )
    ),
    test_case("Empty hole glyph per font metrics and shape", `Quick, () =>
      same("EmptyHoleDec.view", () =>
        EmptyHoleDec.view((FontMetrics.init, Concave))
      )
    ),
    test_case("Card per sort and card", `Quick, () =>
      same("CardView.Card.view", () =>
        CardView.Card.view((Exp, (Hearts, Ace)))
      )
    ),
    test_case(
      "Measured misses on a different key",
      `Quick,
      () => {
        let seg = parse_segment("let x = 1 in x + 2");
        let other = parse_segment("let x = 1 in x + 3");
        let no_shapes = ProjectorCore.Shape.Map.empty;
        let one_shape =
          Id.Map.singleton(Id.mk(), ProjectorCore.Shape.inline(3));
        let one_row = Id.Map.singleton(Id.mk(), 1);
        let check_misses = (label, fn) => {
          let measure = (s, shapes, rows, ()) => fn(s, shapes, rows);
          differs(
            label ++ " different segment",
            measure(seg, no_shapes, Id.Map.empty),
            measure(other, no_shapes, Id.Map.empty),
          );
          differs(
            label ++ " different shape_map",
            measure(seg, no_shapes, Id.Map.empty),
            measure(seg, one_shape, Id.Map.empty),
          );
          differs(
            label ++ " different refractor_rows",
            measure(seg, no_shapes, Id.Map.empty),
            measure(seg, no_shapes, one_row),
          );
        };
        check_misses("of_segment", (s, shapes, rows) =>
          Measured.of_segment(s, shapes, rows)
        );
        check_misses("of_program_segment", Measured.of_program_segment);
      },
    ),
    test_case(
      "Measured whole-program cache survives small-caller churn",
      `Quick,
      () => {
        let z = parse_zipper("let x = 1 in x + 2");
        let moved =
          switch (Zipper.move(Util.Direction.Left, z)) {
          | Some(z') => z'
          | None =>
            switch (Zipper.move(Util.Direction.Right, z)) {
            | Some(z') => z'
            | None => Alcotest.fail("failed to move caret")
            }
          };
        check(bool, "the caret moved", false, Zipper.equal(moved, z));
        let mk_syntax = z =>
          CachedSyntax.mk(
            ~show_implicit_quantifiers=false,
            ~info_map=Id.Map.empty,
            ~dyn_map=Id.Map.empty,
            z,
          );
        let first_program = mk_syntax(z).measured;
        let small_seg = parse_segment("1 + 2");
        /* Interleave more small measurements than both the old 16-entry
           bound and the small-caller bound; the whole-program entry must
           still hit on the moved caret. */
        for (_ in 1 to Measured.small_cache_bound + 4) {
          ignore(
            Measured.of_segment(
              small_seg,
              ProjectorCore.Shape.Map.empty,
              Id.Map.singleton(Id.mk(), 1),
            ),
          );
        };
        check(
          bool,
          "whole-program entry survives small-caller churn",
          true,
          phys_equal(first_program, mk_syntax(moved).measured),
        );
      },
    ),
    test_case(
      "Measured small cache holds >16 entries and evicts past its bound",
      `Quick,
      () => {
        let seg = parse_segment("let x = 1 in x + 2");
        let measure = rows => Measured.of_segment(seg, Id.Map.empty, rows);
        let first = measure(Id.Map.empty);
        /* >16 distinct small entries (e.g. probe values) must not evict. */
        for (_ in 1 to 20) {
          ignore(measure(Id.Map.singleton(Id.mk(), 1)));
        };
        check(
          bool,
          "entry still hits after 20 other small measurements",
          true,
          phys_equal(first, measure(Id.Map.empty)),
        );
        /* Exceeding small_cache_bound must push the oldest entry out. */
        for (_ in 1 to Measured.small_cache_bound + 4) {
          ignore(measure(Id.Map.singleton(Id.mk(), 1)));
        };
        check(
          bool,
          "the oldest small entry was evicted",
          false,
          phys_equal(first, measure(Id.Map.empty)),
        );
      },
    ),
    test_case(
      "Measured program cache evicts past its bound",
      `Quick,
      () => {
        let seg = parse_segment("let x = 1 in x + 2");
        let measure = rows =>
          Measured.of_program_segment(seg, Id.Map.empty, rows);
        let first = measure(Id.Map.empty);
        for (_ in 1 to Measured.program_cache_bound + 4) {
          ignore(measure(Id.Map.singleton(Id.mk(), 1)));
        };
        check(
          bool,
          "the oldest program entry was evicted",
          false,
          phys_equal(first, measure(Id.Map.empty)),
        );
      },
    ),
    test_case(
      "Code token misses on a different key",
      `Quick,
      () => {
        differs(
          "token",
          () => of_delim'(),
          () => of_delim'(~token="in", ()),
        );
        differs(
          "plurality",
          () => of_delim'(),
          () => of_delim'(~plurality=2, ()),
        );
        differs(
          "is_complete",
          () => of_delim'(),
          () => of_delim'(~is_complete=false, ()),
        );
      },
    ),
    test_case("Empty hole glyph misses on a different shape", `Quick, () =>
      differs(
        "EmptyHoleDec.view",
        () => EmptyHoleDec.view((FontMetrics.init, Concave)),
        () => EmptyHoleDec.view((FontMetrics.init, Convex)),
      )
    ),
    test_case("Card misses on a different card", `Quick, () =>
      differs(
        "CardView.Card.view",
        () => CardView.Card.view((Exp, (Hearts, Ace))),
        () => CardView.Card.view((Exp, (Spades, Ace))),
      )
    ),
  ],
);
