open Alcotest;
open Haz3lcore;
open Outline;
open OutlineHarness;

let examples = () => {
  let expect = (src, want) => check(string, src, want, show(of_text(src)));
  expect(
    "let x = 5 in theorem a = true in let y = 6 in y",
    "let x, theorem a, let y, result",
  );
  expect(
    "module M = { module N = { type T = Int; let f(n) = n; test f(1) == 1 end }; let a = N.f(0) } in M.a",
    "module M [module N [type T, fn f, test], let a], result",
  );
  expect(
    "let f = fun x -> let y = x in y in let g(x) = let z = x in z in g(f(1))",
    "fn f [let y], fn g [let z], result",
  );
  expect(
    "type S = { let a : Int; type T = Int } in module M : S = { let a = 1; type T = Int } in module N = M in 0",
    "type S, module M [let a, type T], module N, result",
  );
  expect(
    "let m = { let (a, b) = (0, 1); let f(x : Int) : Int = x } in use Nat in m.a; hint \"equal\" test m.a == 0 end; m.b",
    "module m [let a, b, fn f], use Nat, statement, test equal, result",
  );
  expect(
    "let Some(x) = Some(1) in let (label = a, b) = (label = 2, 3) in let _ = x in b",
    "let x, let a, b, let _, result",
  );
  expect(
    "let ^pct = { type T = Int; let init = 50 } in ^pct(0)",
    "module ^pct [type T, let init], result",
  );
  expect(
    "module M = { let f = let p = 1 in p; let a = 2 } in M.a",
    "module M [let f [let p], let a], result",
  );
  expect("let a = 1 in\nlet b =", "let a, let b");
};

let locality = () => {
  let cache = create();
  let source =
    CorpusUtil.seg_of(
      "module M = { let a = 1; let b = 2; test a == 1 end } in let y = M.b in y",
    );
  let before = build(cache, source);
  let count = built(cache);
  let (edited, found) =
    CorpusUtil.edit_token(
      ~at=`First,
      ~keep_id=true,
      ~needle="2",
      ~repl="3",
      source,
    );
  check(bool, "edit one member", true, found);
  let after = build(cache, edited);
  check(int, "only the member and its module", 2, built(cache) - count);
  check(
    bool,
    "test, sibling and following definition kept",
    true,
    List.for_all2_exn(flatten(before), flatten(after), ~f=(a, b) =>
      Bool.equal(
        phys_equal(a, b),
        !List.mem(["M", "b"], a.label, ~equal=String.equal),
      )
    ),
  );
};

/* On every edit, compare both the rows (including their piece ids) and
   the path index with independent cold builds. Check disappearing ids too. */
let edits = [|
  "let x = 5 in theorem a = true in let y = 6 in y",
  "module M = {\n  let x = 1;\n  let y = 2\n} in M.x",
  "let f(x) = let y = x in y in test f(1) == 1 end; f(2)",
  "module A = { module B = { type T = Int; let a = 0 }; test true end } in A",
  "let b = 3 in let b = 4 in (let z = b in z)",
  "hint \"a\" test 1 == 2 end; test true end; 0",
|];

let kept =
  QuickAndSlow.law(
    ~quick=4,
    ~count=200,
    "after each edit the kept outline and paths equal cold ones",
    QCheck.pair(
      QCheck.option(~ratio=0.5, QCheck_Util.arb_program()),
      Test_RoundtripFuzz.edits_of(edits),
    ),
    ((generated, (start, left, ns))) => {
      let program =
        switch (generated) {
        | Some(e) => of_exp(e)
        | None => CorpusUtil.seg_of(edits[start])
        };
      let cache = create();
      let steps = List.map(ns, ~f=Test_RoundtripFuzz.wide_action_of);
      let rec position = (z, n) =>
        n == 0
          ? z
          : (
            switch (Move.by_token(Left, z)) {
            | Some(next) => position(next, n - 1)
            | None => z
            }
          );
      let initial = position(Zipper.unzip(program), left);
      let seg = MakeTerm.semantic_source(initial);
      let rows = build(cache, seg);
      let rec check_steps = (zip, paths, prev, steps) =>
        switch (steps) {
        | [] => true
        | [action, ...rest] =>
          let zip = Test_RoundtripFuzz.apply(zip, action);
          let seg = MakeTerm.semantic_source(zip);
          let kept = build(cache, seg);
          let cold = build(create(), seg);
          let paths = EntryPath.update(paths, kept);
          let fresh = EntryPath.update(EntryPath.empty, cold);
          let same = id =>
            Poly.equal(
              EntryPath.of_piece(paths, id),
              EntryPath.of_piece(fresh, id),
            );
          if (!Poly.equal(kept, cold)
              || !
                   List.for_all(
                     Segment.ids(prev) @ Segment.ids(seg),
                     ~f=same,
                   )) {
            QCheck.Test.fail_reportf(
              "from %s after %s at %s\nkept %s\nfresh %s",
              CorpusUtil.text_of(program),
              Action.show(action),
              CorpusUtil.text_of(seg),
              show(kept),
              show(cold),
            );
          } else {
            check_steps(zip, paths, seg, rest);
          };
        };
      check_steps(
        initial,
        EntryPath.update(EntryPath.empty, rows),
        seg,
        steps,
      );
    },
  );

let tests = (
  "Outline",
  [
    test_case(
      "names, aliases, sugar, signatures, theorem, tests and incomplete let",
      `Quick,
      examples,
    ),
    test_case(
      "an edit rebuilds only the member and its parent",
      `Quick,
      locality,
    ),
  ]
  @ kept,
);
