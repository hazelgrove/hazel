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
    "module M [module N [type T, fn f, test f(1) == 1], let a], result",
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
    "module m [let (a, b), fn f], use Nat, statement, test equal, result",
  );
  expect(
    "let Some(x) = Some(1) in let (label = a, b) = (label = 2, 3) in let _ = x in b",
    "let x, let (a, b), let _, result",
  );
  expect(
    "let ^pct = { type T = Int; let init = 50 } in ^pct(0)",
    "module ^pct [type T, let init], result",
  );
  expect(
    "module M = { let f = let p = 1 in p; let a = 2 } in M.a",
    "module M [let f [let p], let a], result",
  );
  expect(
    "{ hide x in module X = x in 0; last }",
    "result [statement hide x, module X, result, statement]",
  );
  expect(
    "test\n  a == 1\nend; test b == 2 end; 0",
    "test a == 1, test b == 2, result",
  );
  expect(
    "{ test true end + test false end; last }",
    "result [statement [test true, test false], statement]",
  );
  expect("{ 1 2; last }", "result [statement, statement, statement]");
  expect("let a = 1 in\nlet b =", "let a, let b");
};

let locality = () => {
  let cache = create();
  let source =
    CorpusUtil.seg_of(
      "module M = { let a = 1; let b = 2; test a == 1 end } in let y = M.b in y",
    );
  let before = build(cache, source);
  let members = seg =>
    Option.value_exn(
      ItemSpans.members(ItemSpans.top(~ends=Read, ~root=Exp, seg), 0),
    );
  let original = members(source);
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
  check(
    bool,
    "changing a digit leaves the member boundaries alone",
    true,
    phys_equal(original.spans, members(edited).spans),
  );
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

/* Exercise the real remold/regrout path, including Backspace hitting a
   cached parse with the same ids and different physical pieces. */
let typed = () => {
  let source =
    CorpusUtil.seg_of(
      "let x = 11114 in\nmodule M = {\n  let a = 2;\n  let b = 3\n} in\n33334",
    );
  let cache = create();
  let step = (~others, z, a) => {
    let before = built(cache);
    let previous =
      ItemSpans.top(~ends=Read, ~root=Exp, MakeTerm.semantic_source(z));
    let z1 = Test_RoundtripFuzz.apply(z, a);
    let seg = MakeTerm.semantic_source(z1);
    check(bool, "the key changed the program", false, phys_equal(z, z1));
    /* The sparse regrout may rewrap the linebreak next to the key.
       Check the actual record, as for the other pieces. */
    let same_record = (x: Piece.t, y: Piece.t) =>
      switch (x, y) {
      | (Secondary(a), Secondary(b)) => phys_equal(a, b)
      | _ => phys_equal(x, y)
      };
    check(
      bool,
      "typing keeps the records of the other items",
      true,
      List.equal(
        same_record,
        others(MakeTerm.semantic_source(z)),
        others(seg),
      ),
    );
    ignore(build(cache, seg));
    let current = ItemSpans.top(~ends=Read, ~root=Exp, seg);
    check(
      bool,
      "the item boundaries have not changed",
      true,
      phys_equal(previous.spans, current.spans),
    );
    check(int, Action.show(a), 1, built(cache) - before);
    z1;
  };
  let rows = build(cache, source);
  let count = built(cache);
  let copy = Segment.t_of_sexp(Segment.sexp_of_t(source));
  let z = Option.value_exn(Move.by_char(Left, Zipper.unzip(copy)));
  let copied = build(cache, MakeTerm.semantic_source(z));
  check(
    int,
    "restored editor with the same pieces and ids",
    0,
    built(cache) - count,
  );
  check(
    bool,
    "same owners while waiting for a worker answer",
    true,
    List.equal(phys_equal, rows, copied),
  );
  let keys = [
    Action.Insert("7"),
    Destruct(Local(Left, ByChar)),
    Insert("8"),
  ];
  ignore(List.fold(keys, ~init=z, ~f=step(~others=List.drop_last_exn)));
  /* A click from the end walks over and reassembles the module. Without
     sharing, every following key compares the entire module again. */
  let z =
    Test_RoundtripFuzz.apply(
      Zipper.unzip(source),
      Move(Point(Util.Point.mk(~row=0, ~col=10), None)),
    );
  let clicked = MakeTerm.semantic_source(z);
  check(
    bool,
    "the next edit starts from the same module we already read",
    true,
    Segment.ptr_eq(List.tl_exn(source), List.tl_exn(clicked)),
  );
  ignore(build(cache, clicked));
  ignore(List.fold(keys, ~init=z, ~f=step(~others=List.tl_exn)));
};

/* Going to the next hole walks over whole modules, as a click does. */
let next_hole = () => {
  let source =
    CorpusUtil.seg_of("let x =  in\nmodule M = {\n  let a = 2\n} in\n3");
  let z =
    Test_RoundtripFuzz.apply(
      Zipper.unzip(source),
      Move(Goal(Hole(Left))),
    );
  check(bool, "moved", false, List.is_empty(z.relatives.ancestors));
  check(
    bool,
    "the module is the one we already read",
    true,
    Segment.ptr_eq(
      List.tl_exn(source),
      List.tl_exn(MakeTerm.semantic_source(z)),
    ),
  );
};

let at_members = () => {
  let expect = (text, rows) =>
    check(string, text, rows, show(of_text(~root=Mod, text)));
  expect("let x = 1; type T = Int", "let x, type T");
  expect("let x = 1 2; let y = x", "let x, let y");
  expect(
    "let x = 1\ntest x == 1 end; let y = x",
    "let x, test x == 1, let y",
  );
  expect(
    "module M = {let a = 1; let b = 2}; M.a",
    "module M [let a, let b], result",
  );
  expect("1; 2;", "statement, statement");
  expect("1; 2", "statement, result");
  expect("let x = 1; test x == 1 end", "let x, test x == 1");
  expect("let x = 1 in x; let y = 2", "let x, statement, let y");
  expect(
    "let x = 1 in theorem a = true in let y = 2 in y",
    "let x, theorem a, let y, result",
  );
  /* The first statement keeps its spelling, but the cursor inspector
     names it differently at a member root. Compare entire entries. */
  let src = CorpusUtil.seg_of(~root=Mod, "1; 2");
  let cache = create();
  List.iter([Sort.Exp, Mod, Exp], ~f=root =>
    check(
      bool,
      "the same pieces at a different root",
      true,
      Poly.equal(build(~root, create(), src), build(~root, cache, src)),
    )
  );
};

/* On every edit, compare both the rows (including their piece ids) and
   the path index with independent cold builds. Check disappearing ids too. */
let edits = (~root) => {
  let members = Sort.equal(root, Mod);
  let sep = members ? "; " : " in ";
  [|
    "let x = 5" ++ sep ++ "theorem a = true in let y = 6 in y",
    members
      ? "let x = 1;\nlet y = 2"
      : "module M = {\n  let x = 1;\n  let y = 2\n} in M.x",
    "let f(x) = let y = x in y" ++ sep ++ "test f(1) == 1 end; f(2)",
    "module A = { module B = { type T = Int; let a = 0 }; test true end }"
    ++ sep
    ++ "A",
    "let f = fun x -> let xs = [(v=1), (v=let y = x in y), (v=3)] in xs"
    ++ sep
    ++ "f(0)",
    "case 1 | 1 => test true end | x => let y = x in y end",
    "let b = 3" ++ sep ++ "let b = 4" ++ sep ++ "(let z = b in z)",
    "hint \"a\" test 1 == 2 end; test true end; 0",
  |];
};

let rec check_spans = (lv: ItemSpans.level) => {
  if (!Poly.equal(lv, ItemSpans.rebuild(lv))) {
    QCheck.Test.fail_reportf(
      "retained boundaries in %s",
      CorpusUtil.text_of(lv.seg),
    );
  };
  Array.iteri(lv.spans, ~f=(i, _) =>
    Option.iter(ItemSpans.children(lv, i), ~f=check_spans)
  );
};

let kept = (~root) => {
  let edits = edits(~root);
  QuickAndSlow.law(
    ~quick=3,
    ~count=200,
    "after each edit the kept outline and paths equal cold ones at "
    ++ Sort.show(root),
    QCheck.pair(
      QCheck.option(~ratio=0.5, QCheck_Util.arb_program(~root, ())),
      Test_RoundtripFuzz.edits_of(edits),
    ),
    ((generated, (start, left, ns))) => {
      let program =
        switch (generated) {
        | Some(e) => of_exp(~root, e)
        | None => CorpusUtil.seg_of(~root, edits[start])
        };
      let cache = create();
      let steps = List.concat_map(ns, ~f=Test_RoundtripFuzz.wide_edit);
      let initial = Test_RoundtripFuzz.position(Zipper.unzip(program), left);
      let seg = MakeTerm.semantic_source(initial);
      let rows = build(~root, cache, seg);
      let rec check_steps = (zip, paths, prev, steps) =>
        switch (steps) {
        /* Also exercise jumps in the final, possibly unfinished source. */
        | [] => check_locations(~root, prev)
        | [action, ...rest] =>
          let zip = Test_RoundtripFuzz.apply_at(~root, zip, action);
          let seg = MakeTerm.semantic_source(zip);
          check_spans(ItemSpans.top(~ends=Read, ~root, seg));
          let terms =
            List.is_empty(Segment.global_missing_shards(seg))
              ? Some(MakeTerm.program(~root, seg).terms) : None;
          let kept = build(~root, ~terms?, cache, seg);
          let cold = build(~root, create(), seg);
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
};

/* All the delimiters of a member's let are present at the '='.
   Completion still has to close its slot before the next member. */
let unfinished = () => {
  let source =
    CorpusUtil.seg_of("module M = {\n  let a = 1;\n  let c = 3\n} in M.c");
  let cache = create();
  let before = build(~terms=MakeTerm.go(source).terms, cache, source);
  let a = List.nth_exn(flatten(before), 1);
  let z = Option.value_exn(Move.jump_to_tile(Zipper.unzip(source), a.id));
  let z =
    List.fold(
      Test_RoundtripFuzz.start_member("let b ="),
      ~init=z,
      ~f=Test_RoundtripFuzz.apply,
    );
  let syntax = CachedSyntax.init(~root=Exp, z);
  check(
    bool,
    "no missing shards",
    true,
    List.is_empty(syntax.missing_shards),
  );
  check(
    string,
    "c remains a sibling",
    "module M [let a, let b, let c], result",
    show(build(~terms=syntax.terms, cache, syntax.segment)),
  );
  check(
    bool,
    "the parser and jumps agree",
    true,
    check_locations(syntax.segment),
  );
  let z =
    List.fold(
      [Action.Insert("2"), Insert(";")],
      ~init=z,
      ~f=Test_RoundtripFuzz.apply,
    );
  let rows = build(cache, MakeTerm.semantic_source(z));
  let marked =
    EntryPath.at_caret(EntryPath.update(EntryPath.empty, rows), z);
  check(
    list(string),
    "just after the member's semicolon",
    ["M", "b"],
    List.map(marked, ~f=row => row.label),
  );
};

/* Erase both delimiters. The result row must jump to a written piece
   even when the parser supplies an entire surrounding case. */
let bare_rule = () => {
  let seg = without_case("case 0 | _ => 0 end¦");
  check(
    string,
    "only the rule remains",
    "0 | _ => 0",
    String.strip(Printer.of_segment(~holes="", seg)),
  );
  let rows = build(create(), seg);
  check(string, "still a result", "result", show(rows));
  let i = List.find_exn(seg, ~f=p => !Segment.skip_secondary_and_grout(p));
  check(
    bool,
    "jump to the written scrutinee",
    true,
    Id.equal(Piece.id(i), List.hd_exn(rows).id),
  );
  check(bool, "the jump marks the row", true, check_locations(seg));
};

/* Every parsed item is still reachable, whether the missing delimiters
   were left out when typing or erased afterwards. */
let broken_locations =
  Test_CompletionLaw.holds(
    ~quick=1,
    ~count=200,
    ~differs=
      (~root, seed) => {
        module B = Test_CompletionLaw.Broken;
        let (tokens, gone) = B.source(~root, seed);
        let text = B.text(~without=gone, tokens);
        let typed = Test_CompletionLaw.typed(~root, text);
        let deleted = B.deleted(~root, tokens, gone);
        check(bool, "typed", true, check_locations(~root, typed));
        check(bool, "deleted", true, check_locations(~root, deleted));
        None;
      },
    "written jumps with delimiters missing",
  );

/* Recovery can put a member sequence in the name slot of a module
   head. Each statement still has its own destination, including the last. */
let recovered_members =
  QuickAndSlow.law(
    ~quick=2,
    ~count=24,
    "a recovered member sequence keeps its last row",
    QCheck.(
      triple(
        int_bound(99),
        list_size(Gen.int_range(0, 4), int_bound(99)),
        int_bound(99),
      )
    ),
    ((first, middle, last)) => {
      let values = [first, ...middle @ [last]];
      let text = String.concat(~sep=";", List.map(values, ~f=Int.to_string));
      let members = CorpusUtil.seg_of(~root=Mod, text);
      let head = Piece.mk_tile((Form.Compound(ModuleMod), Mod), [members]);
      let source = [head, ...CorpusUtil.seg_of(~root=Mod, "0")];
      let rows = build(~root=Mod, create(), source);
      let statements = List.hd_exn(rows).children;
      let written = List.filter(members, ~f=p => !Piece.is_semi(p));
      List.for_all(statements, ~f=row => Poly.equal(row.kind, Statement))
      && List.equal(
           Id.equal,
           List.map(written, ~f=Piece.id),
           List.map(statements, ~f=row => row.id),
         )
      && check_locations(~root=Mod, source);
    },
  );

/* An expression or unfinished binding inside a type parameter list
   keeps its own term-map entry instead of losing its id to `Param`. */
let nested_type_param = () => {
  let cache = create();
  let before = CorpusUtil.seg_of("{ type\n(let x = 1 in 2) }");
  ignore(build(cache, before));
  let after =
    Test_Editing.perform(
      Zipper.unzip(before),
      [
        Move(Point(Util.Point.mk(~row=0, ~col=6), None)),
        Insert(" "),
        Insert("T"),
      ],
    )
    |> MakeTerm.semantic_source;
  let kept = build(cache, after);
  let cold = build(create(), after);
  check(bool, "all entries match a cold read", true, Poly.equal(cold, kept));
  check(
    string,
    "hosted let remains visible",
    "result [type T [let x]]",
    show(cold),
  );
  check(bool, "hosted let jump", true, check_locations(after));
  let stranded = CorpusUtil.seg_of("y type T (let x = 1)");
  check(
    string,
    "nested unfinished type T (let x = 1)",
    "result [type T [let x]]",
    show(build(create(), stranded)),
  );
  check(
    bool,
    "nested unfinished type T (let x = 1) jump",
    true,
    check_locations(stranded),
  );
};

/* A flattened list no longer has a child to own its comma. */
let param_comma = () => {
  let source = CorpusUtil.seg_of("type T(a, b) = Int in 0");
  let terms = MakeTerm.go(source).terms;
  let comma =
    List.find_exn(Segment.ids(source), ~f=id =>
      switch (Segment.find_ctx(source, id)) {
      | Some((_, _, p)) => Piece.is_comma(p)
      | None => false
      }
    );
  switch (Language.Id.Map.find(terms, comma)) {
  | Some(TPat({ term: Param(_, [_, _]), _ })) => ()
  | _ => fail("comma must belong to the alias head")
  };
};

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
    test_case("typing a digit leaves other items alone", `Quick, typed),
    test_case("going to a hole keeps the modules passed", `Quick, next_hole),
  ]
  @ kept(~root=Exp)
  @ kept(~root=Mod)
  @ [test_case("the last member and a change of root", `Quick, at_members)]
  @ [test_case("unfinished member", `Quick, unfinished)]
  @ [test_case("reach a result without case or end", `Quick, bare_rule)]
  @ [
    test_case(
      "hosted expression inside a type parameter list",
      `Quick,
      nested_type_param,
    ),
  ]
  @ [test_case("comma in a type parameter list", `Quick, param_comma)]
  @ broken_locations
  @ recovered_members,
);
