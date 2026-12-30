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

/* A BoundedMemo matches an uncached run and follows exact LRU eviction,
   including when every key collides in one bucket and when keys are
   structurally equal without physical sharing. */
let bounded_memo_matches_lru = (~hash=?, ~bound: int, keys: list(int)): bool => {
  let calls = ref(0);
  let memo =
    Util.BoundedMemo.general(
      ~hash?,
      ~bound,
      (k: list(int)) => {
        incr(calls);
        (k, calls^);
      },
    );
  /* Reference LRU queue: newest at the front, at most [bound] entries. */
  let rec check_seq = (lru: list((int, int)), expected_calls: int) =>
    fun
    | [] => true
    | [k, ...rest] => {
        /* Fresh list box on every lookup so hits test structural equality. */
        let key = [k, k + 1];
        let (returned_key, tag) = memo(key);
        let key_ok = List.equal(Int.equal, returned_key, key);
        switch (List.Assoc.find(lru, ~equal=Int.equal, k)) {
        | Some(expected_tag) =>
          let lru = [
            (k, expected_tag),
            ...List.Assoc.remove(lru, ~equal=Int.equal, k),
          ];
          key_ok
          && tag == expected_tag
          && calls^ == expected_calls
          && check_seq(lru, expected_calls, rest);
        | None =>
          let expected_calls = expected_calls + 1;
          let lru =
            bound <= 0
              ? [] : List.take([(k, expected_calls), ...lru], bound);
          key_ok
          && tag == expected_calls
          && calls^ == expected_calls
          && check_seq(lru, expected_calls, rest);
        };
      };
  check_seq([], 0, keys);
};

let fuzz_bounded_memo =
  QuickAndSlow.law(
    ~quick=40,
    ~count=400,
    "BoundedMemo matches exact LRU under normal and colliding hashes",
    QCheck.(
      pair(
        int_range(0, 6),
        list_size(Gen.int_range(1, 40), int_range(0, 9)),
      )
    ),
    ((bound, keys)) =>
    bounded_memo_matches_lru(~bound, keys)
    && bounded_memo_matches_lru(~hash=_ => 0, ~bound, keys)
  );

let fuzz_bounded_lru = {
  let step_gen =
    QCheck.Gen.(
      oneof_weighted([
        (5, map(k => `Set(k), int_range(0, 9))),
        (3, map(k => `Find(k), int_range(0, 9))),
        (2, map(k => `Remove(k), int_range(0, 9))),
      ])
    );
  let step_arb =
    QCheck.make(
      ~print=
        fun
        | `Set(k) => Printf.sprintf("Set(%d)", k)
        | `Find(k) => Printf.sprintf("Find(%d)", k)
        | `Remove(k) => Printf.sprintf("Remove(%d)", k),
      step_gen,
    );
  QuickAndSlow.law(
    ~quick=40,
    ~count=400,
    "BoundedMemo.Lru matches exact LRU model",
    QCheck.(
      pair(int_range(0, 6), list_size(Gen.int_range(1, 40), step_arb))
    ),
    ((bound, steps)) => {
      let tbl = Util.BoundedMemo.Lru.create(~bound, (module Int));
      let next_val = ref(0);
      let rec check_seq = (lru: list((int, int))) =>
        fun
        | [] => true
        | [`Set(k), ...rest] => {
            incr(next_val);
            let v = next_val^;
            Util.BoundedMemo.Lru.set(tbl, ~key=k, ~data=v);
            let lru =
              bound <= 0
                ? []
                : List.take(
                    [
                      (k, v),
                      ...List.Assoc.remove(lru, ~equal=Int.equal, k),
                    ],
                    bound,
                  );
            Util.BoundedMemo.Lru.length(tbl) == List.length(lru)
            && check_seq(lru, rest);
          }
        | [`Find(k), ...rest] => {
            let actual = Util.BoundedMemo.Lru.find(tbl, k);
            let expected = List.Assoc.find(lru, ~equal=Int.equal, k);
            let lru =
              switch (expected) {
              | None => lru
              | Some(v) => [
                  (k, v),
                  ...List.Assoc.remove(lru, ~equal=Int.equal, k),
                ]
              };
            Option.equal(Int.equal, actual, expected)
            && Bool.equal(
                 Util.BoundedMemo.Lru.mem(tbl, k),
                 Option.is_some(expected),
               )
            && check_seq(lru, rest);
          }
        | [`Remove(k), ...rest] => {
            Util.BoundedMemo.Lru.remove(tbl, k);
            let lru = List.Assoc.remove(lru, ~equal=Int.equal, k);
            Util.BoundedMemo.Lru.length(tbl) == List.length(lru)
            && !Util.BoundedMemo.Lru.mem(tbl, k)
            && check_seq(lru, rest);
          };
      check_seq([], steps);
    },
  );
};

let large_segment = (n: int, tag: int): Segment.t => {
  let parts = List.init(n, ~f=i => string_of_int(i + tag));
  parse_segment(String.concat(~sep=" + ", parts));
};

let large_memo_tiers_test = () => {
  /* CanonicalCompletion.for_editor: large tier bounded to 8, isolated from small */
  let big_cc0 = large_segment(550, 0);
  let r0 = CanonicalCompletion.for_editor(big_cc0);
  check(
    bool,
    "CanonicalCompletion.for_editor large hit",
    true,
    phys_equal(r0, CanonicalCompletion.for_editor(big_cc0)),
  );
  for (i in 1 to 20) {
    ignore(
      CanonicalCompletion.for_editor(parse_segment(string_of_int(i))),
    );
  };
  check(
    bool,
    "CanonicalCompletion.for_editor small churn keeps large entry",
    true,
    phys_equal(r0, CanonicalCompletion.for_editor(big_cc0)),
  );
  for (i in 1 to 8) {
    ignore(CanonicalCompletion.for_editor(large_segment(550, i)));
  };
  check(
    bool,
    "CanonicalCompletion.for_editor evicts oldest large entry after 8 newer",
    false,
    phys_equal(r0, CanonicalCompletion.for_editor(big_cc0)),
  );

  /* Measured.of_segment: large tier bounded to 8, isolated from small */
  let big_m0 = large_segment(280, 0);
  let m0 = Measured.of_segment(big_m0, Id.Map.empty, Id.Map.empty);
  check(
    bool,
    "Measured.of_segment large hit",
    true,
    phys_equal(m0, Measured.of_segment(big_m0, Id.Map.empty, Id.Map.empty)),
  );
  for (i in 1 to 20) {
    ignore(
      Measured.of_segment(
        parse_segment(string_of_int(i)),
        Id.Map.empty,
        Id.Map.empty,
      ),
    );
  };
  check(
    bool,
    "Measured.of_segment small churn keeps large entry",
    true,
    phys_equal(m0, Measured.of_segment(big_m0, Id.Map.empty, Id.Map.empty)),
  );
  for (i in 1 to 8) {
    ignore(
      Measured.of_segment(large_segment(280, i), Id.Map.empty, Id.Map.empty),
    );
  };
  check(
    bool,
    "Measured.of_segment evicts oldest large entry after 8 newer",
    false,
    phys_equal(m0, Measured.of_segment(big_m0, Id.Map.empty, Id.Map.empty)),
  );

  /* MakeTerm.for_projection: large tier bounded to 16 */
  let big_p0 = large_segment(120, 0);
  let p0 = MakeTerm.for_projection(big_p0);
  check(
    bool,
    "MakeTerm.for_projection large hit",
    true,
    phys_equal(p0, MakeTerm.for_projection(big_p0)),
  );
  for (i in 1 to 16) {
    ignore(MakeTerm.for_projection(large_segment(120, i)));
  };
  check(
    bool,
    "MakeTerm.for_projection evicts oldest large entry after 16 newer",
    false,
    phys_equal(p0, MakeTerm.for_projection(big_p0)),
  );
};

let bounded_memo_by_size_test = () => {
  let calls = ref(0);
  let memo =
    Util.BoundedMemo.by_size(
      ~hash=_ => 0,
      ~small=4,
      ~large=2,
      ~is_large=(k, _) => k >= 100,
      k => {
        incr(calls);
        (k, calls^);
      },
    );
  let l1 = memo(101);
  let l2 = memo(102);
  /* Small churn must not evict large entries. */
  for (i in 1 to 10) {
    ignore(memo(i));
  };
  check(
    bool,
    "large entries survive small churn",
    true,
    Poly.equal(l1, memo(101)),
  );
  check(
    bool,
    "second large entry survives small churn",
    true,
    Poly.equal(l2, memo(102)),
  );
  /* Third large entry evicts l1 (LRU) while keeping l2. */
  ignore(memo(103));
  check(bool, "MRU large entry kept", true, Poly.equal(l2, memo(102)));
  check(bool, "LRU large entry evicted", false, Poly.equal(l1, memo(101)));
};

let bounded_memo_reentrant_and_nan_test = () => {
  /* Re-entrant calls (as in Statics.by_key) must not corrupt the table. */
  let calls = ref(0);
  let memo_ref = ref(_ => 0);
  let memo =
    Util.BoundedMemo.general(
      ~hash=_ => 0,
      ~bound=3,
      k => {
        incr(calls);
        if (k > 0) {
          ignore(memo_ref^(k - 1));
        };
        k * 10 + calls^;
      },
    );
  memo_ref := memo;
  let r3 = memo(3);
  let c_after = calls^;
  check(int, "reentrant cached newest hits", r3, memo(3));
  check(int, "reentrant cached parent hits", memo(2), memo(2));
  check(int, "no recomputation on hits", c_after, calls^);
  /* Even a nested miss for the same key must leave just one entry. */
  let nested = ref(false);
  let reenter = ref(_ => 0);
  let shared =
    Util.BoundedMemo.general(
      ~bound=2,
      k => {
        incr(calls);
        if (k == 1 && ! nested^) {
          nested := true;
          ignore(reenter^(k));
        };
        k;
      },
    );
  reenter := shared;
  ignore(shared(0));
  ignore(shared(1));
  let before = calls^;
  ignore(shared(0));
  check(
    int,
    "same-key reentry does not displace another key",
    before,
    calls^,
  );
  /* Like Core.Memo.general, remember a failure until eviction. */
  let failed =
    Util.BoundedMemo.general(
      ~bound=1,
      k => {
        incr(calls);
        failwith(k);
      },
    );
  let raises = () =>
    check_raises("failure", Failure("bad"), () => failed("bad"));
  raises();
  raises();
  check(int, "cached exception", before + 1, calls^);
  /* NaN keys use Poly.compare equality in both positions. */
  let nan_calls = ref(0);
  let nan_memo =
    Util.BoundedMemo.general(
      ~hash=_ => 0,
      ~bound=2,
      (x: float) => {
        incr(nan_calls);
        (x, nan_calls^);
      },
    );
  let (_, c1) = nan_memo(Float.nan);
  let (_, c2) = nan_memo(Float.nan);
  ignore(nan_memo(1.0));
  let (_, c3) = nan_memo(Float.nan);
  check(int, "NaN hits MRU", c1, c2);
  check(int, "NaN hits after another key in same bucket", c1, c3);
};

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
    test_case(
      "BoundedMemo.by_size isolates small and large bounds",
      `Quick,
      bounded_memo_by_size_test,
    ),
    test_case(
      "BoundedMemo handles re-entrant calls and NaN keys",
      `Quick,
      bounded_memo_reentrant_and_nan_test,
    ),
    test_case(
      "Large whole-program caches evict past their large-tier bounds",
      `Quick,
      large_memo_tiers_test,
    ),
  ]
  @ fuzz_bounded_memo
  @ fuzz_bounded_lru,
);
