open Haz3lcore;
open Alcotest;
open OutlineHarness;
let expect = (~root=Sort.Exp, s, want) => {
  let program = seg(~root, s);
  let rows = Outline.build(~root, Outline.create(), program);
  check(string, s, want, show(~kinds=true, rows));
  check_parse(~root, program, rows);
  check_jumps(program, EntryPath.update(EntryPath.empty, rows), rows);
};

let recovered_rule = () => {
  let program =
    Test_Editing.perform(
      Test_Editing.parse_with_caret("case 0 | _ => 0 end¦"),
      [
        Destruct(Local(Left, ByToken)),
        Move(Start),
        Destruct(Local(Right, ByToken)),
      ],
    )
    |> MakeTerm.semantic_source;
  let rows = Outline.build(Outline.create(), program);
  check(string, "one result", "result", show(rows));
  check_jumps(program, EntryPath.update(EntryPath.empty, rows), rows);
};
/* Every displayed row and path after every attempted edit agrees with
   starting over. A refused action leaves the previous program on display. */
let history = (~root) => {
  let cache = Outline.create();
  let paths = ref(EntryPath.empty);
  let previous = ref([]);
  (z: Zipper.t) => {
    let source = MakeTerm.semantic_source(z);
    let rows = Outline.build(~root, cache, source);
    let cold = Outline.build(~root, Outline.create(), source);
    if (!Poly.equal(rows, cold)) {
      QCheck.Test.fail_reportf(
        "kept %s, fresh %s in\n%s",
        show(rows),
        show(cold),
        text(source),
      );
    };
    paths := EntryPath.update(paths^, rows);
    check_parse(~root, source, rows);
    check_paths(source, paths^, rows);
    /* A removed id must lose its path too. Include separators and other
       written pieces even when no row claims them. */
    let current = Segment.ids(source);
    let fresh = EntryPath.update(EntryPath.empty, cold);
    List.iter(previous^ @ current, ~f=id =>
      if (!
            Poly.equal(
              EntryPath.of_piece(paths^, id),
              EntryPath.of_piece(fresh, id),
            )) {
        QCheck.Test.fail_reportf("stale path in %s", text(source));
      }
    );
    previous := current;
    check_jumps(source, paths^, rows);
    z;
  };
};

let edits = (~root) => {
  let changed = QuickAndSlow.aim(~minimum=50, "successful edits or moves");
  let refused = QuickAndSlow.aim("refusals");
  /* One history rechecks up to nine states from scratch, including
     each jump and the whole parsed tree. Keep all twelve full parts. */
  QuickAndSlow.law(
    ~quick=1,
    ~parts=12,
    ~count=120,
    ~slow_cases=EditorPrograms.edits(~root, `Slow),
    ~aims=[changed, refused],
    "rows, jumps and paths at " ++ Sort.show(root),
    EditorPrograms.edits(~root, `Quick),
    ((seg, left, actions)) => {
      let see = history(~root);
      let step = (z, a) =>
        switch (
          Test_Editing.perform_one(
            ~root,
            ~settings=Test_RoundtripFuzz.settings,
            a,
            z,
          )
        ) {
        | Ok(next) =>
          QuickAndSlow.reach(changed);
          see(next);
        | Error(_) =>
          QuickAndSlow.reach(refused);
          see(z);
        };
      ignore(
        List.fold(
          actions,
          ~init=see(EditorPrograms.start(seg, left)),
          ~f=step,
        ),
      );
      true;
    },
  );
};

let hosted = () => {
  let see = history(~root=Exp);
  let z = see(Zipper.unzip(seg("{ type\n(let x = 1 in 2) }")));
  let z =
    Test_Editing.perform(
      z,
      [
        Move(Point(Util.Point.mk(~row=0, ~col=6), None)),
        Insert(" "),
        Insert("T"),
      ],
    );
  let rows =
    Outline.build(Outline.create(), MakeTerm.semantic_source(see(z)));
  check(string, "hosted let", "result [T [x]]", show(rows));
  expect("y type T (let x = 1)", "result [type T [let x]]");
};

/* A flattened list no longer has a child to own its comma. */
let param_comma = () => {
  let source = seg("type T(a, b) = Int in 0");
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

/* A bare expression in a module runs for its effect. Even the last
   expression is a statement, with or without a semicolon. */
let members = () => {
  let expect = (s, want) => expect(~root=Mod, s, want);
  expect("let x = 1; type T = Int", "let x, type T");
  expect(
    "module M = {let a = 1; let b = 2}; M.a",
    "module M [let a, let b], statement",
  );
  expect("1; 2;", "statement, statement");
  expect("1; 2", "statement, statement");
  expect("let x = 1; test x == 1 end", "let x, test x == 1");
  /* The body after in belongs to the local expression in one item. */
  expect("let x = 1 in x; let y = 2", "let x, let y");
  expect(
    "let x = 1 in theorem a = true in let y = 2 in y",
    "let x [theorem a, let y]",
  );
};

/* Changing the root can change the inspector's class without changing a tile. */
let change_root = () => {
  let src = seg(~root=Mod, "1; 2");
  let cache = Outline.create();
  List.iter([Sort.Exp, Mod, Exp], ~f=root =>
    check(
      bool,
      Sort.show(root),
      true,
      Poly.equal(
        Outline.build(~root, Outline.create(), src),
        Outline.build(~root, cache, src),
      ),
    )
  );
};

/* A selection can strand the right shards of a let inside its pattern.
   Follow the actual edit, since parsing its text loses that state. */
let stranded = () => {
  let before = Test_Editing.parse_with_caret("let y ¦= x in y");
  let see = history(~root=Exp);
  let after =
    Test_Editing.perform(
      see(before),
      [Select(Resize(Line(Right))), Insert("(")],
    );
  ignore(see(after));
  check(
    bool,
    "opening parenthesis",
    true,
    String.is_substring(
      text(MakeTerm.semantic_source(after)),
      ~substring="(",
    ),
  );
};

let interrupted = () => {
  let see = history(~root=Exp);
  let source = seg("module M = {\n  let a = 1;\n  let c = 3\n} in M.c");
  let a = List.nth_exn(flatten(Outline.build(Outline.create(), source)), 1);
  let z =
    see(Option.value_exn(Move.jump_to_tile(Zipper.unzip(source), a.id)));
  let step = (z, action) =>
    see(
      Test_Editing.perform(
        ~settings=Test_RoundtripFuzz.settings,
        z,
        [action],
      ),
    );
  let z =
    List.fold(
      [Action.Move(Line(Right)), Insert(Token.linebreak)]
      @ Test_Editing.string_to_ltr_actions("let b ="),
      ~init=z,
      ~f=step,
    );
  let syntax = CachedSyntax.init(z);
  /* Directly after = the next let can supply a local binding as the
     operand. Completion expects its in. The separator ends that reading. */
  check(
    list(string),
    "local let needs in",
    ["in"],
    List.map(syntax.missing_shards, ~f=t => text([Piece.Tile(t)])),
  );
  check(
    string,
    "c visible",
    "module M [let a, let b [let c]], result",
    show(~kinds=true, Outline.build(Outline.create(), syntax.segment)),
  );
  let z = List.fold([Action.Insert("2"), Insert(";")], ~init=z, ~f=step);
  let rows = Outline.build(Outline.create(), MakeTerm.semantic_source(z));
  check(
    bool,
    "no missing shards",
    true,
    List.is_empty(CachedSyntax.init(z).missing_shards),
  );
  check(
    string,
    "c remains a sibling",
    "module M [let a, let b, let c], result",
    show(~kinds=true, rows),
  );
  let marked =
    EntryPath.at_caret(EntryPath.update(EntryPath.empty, rows), z);
  check(
    list(string),
    "after the separator",
    ["M", "b"],
    List.map(marked, ~f=row => row.label),
  );
};

/* The line break next to the edit may be rewrapped. Its contents
   and every other item should still be the records the editor measured. */
let digits = (cache, others, z) => {
  let step = (z, key) => {
    let before = Outline.built(cache);
    let next = Test_Editing.perform(z, [key]);
    let source = MakeTerm.semantic_source(next);
    let rows = Outline.build(cache, source);
    let unchanged = others(MakeTerm.semantic_source(z));
    check(
      bool,
      "other items",
      true,
      phys_equal(unchanged, Segment.shared(unchanged, others(source))),
    );
    check(int, Action.show(key), 1, Outline.built(cache) - before);
    check(
      bool,
      "fresh rows",
      true,
      Poly.equal(rows, Outline.build(Outline.create(), source)),
    );
    next;
  };
  ignore(
    List.fold(
      [Action.Insert("7"), Destruct(Local(Left, ByChar)), Insert("8")],
      ~init=z,
      ~f=step,
    ),
  );
};

let typed = () => {
  let source =
    seg(
      "let x = 11114 in\nmodule M = {\n  let a = 2;\n  let b = 3\n} in\n33334",
    );
  let start = Test_Editing.perform(Zipper.unzip(source), [Move(Start)]);
  let last = Test_Editing.perform(start, [Move(End)]);
  List.iter([start, last], ~f=z =>
    check(
      bool,
      "same pieces at either end",
      true,
      Segment.ptr_eq(source, MakeTerm.semantic_source(z)),
    )
  );
  let cache = Outline.create();
  let rows = Outline.build(cache, source);
  let count = Outline.built(cache);
  let copy = Segment.t_of_sexp(Segment.sexp_of_t(source));
  let z = Option.value_exn(Move.by_char(Left, Zipper.unzip(copy)));
  let copied = Outline.build(cache, MakeTerm.semantic_source(z));
  check(int, "restored", count, Outline.built(cache));
  check(bool, "same owners", true, List.equal(phys_equal, rows, copied));
  digits(cache, List.drop_last_exn, z);
  let z =
    Test_Editing.perform(
      Zipper.unzip(source),
      [Move(Point(Util.Point.mk(~row=0, ~col=10), None))],
    );
  let clicked = MakeTerm.semantic_source(z);
  check(
    bool,
    "same module after click",
    true,
    Segment.ptr_eq(List.tl_exn(source), List.tl_exn(clicked)),
  );
  ignore(Outline.build(cache, clicked));
  digits(cache, List.tl_exn, z);
};

let next_hole = () => {
  let source = seg("let x =  in\nmodule M = {\n  let a = 2\n} in\n3");
  let z =
    Test_Editing.perform(Zipper.unzip(source), [Move(Goal(Hole(Left)))]);
  check(
    bool,
    "entered the let",
    false,
    List.is_empty(z.relatives.ancestors),
  );
  check(
    bool,
    "same module",
    true,
    Segment.ptr_eq(
      List.tl_exn(source),
      List.tl_exn(MakeTerm.semantic_source(z)),
    ),
  );
};

/* Replacing a right side keeps the outer id, even if it replaces a
   module with one spelled exactly the same but with different piece ids. */
let replacement = () => {
  let original = seg("let x = 1 in let y = 2 in y");
  let see = history(~root=Exp);
  ignore(see(Zipper.unzip(original)));
  switch (original) {
  | [Tile({ children: [pat, _], _ } as head), ...rest] =>
    List.iter(
      ["1", "1;\n    2", "1", "{ let z = 0 }", "{ let z = 0 }"],
      ~f=s => {
        let part =
          Piece.Tile({
            ...head,
            children: [pat, seg(s)],
          });
        ignore(see(Zipper.unzip([part, ...rest])));
      },
    )
  | _ => fail("expected a let")
  };
};

let tests = (
  "Outline",
  edits(~root=Exp)
  @ edits(~root=Mod)
  @ [
    test_case(
      "a flattened comma belongs to its type parameter list",
      `Quick,
      param_comma,
    ),
    test_case("a let in a type parameter", `Quick, hosted),
    test_case("typing a digit leaves other items alone", `Quick, typed),
    test_case("going to a hole keeps the modules passed", `Quick, next_hole),
    test_case("replace a right-hand side", `Quick, replacement),
    test_case("an unmatched let in a pattern", `Quick, stranded),
    test_case("unfinished member", `Quick, interrupted),
    test_case(
      "leading hole after an incomplete type",
      `Quick,
      () => {
        expect("type T *", "type T, result");
        let see = history(~root=Exp);
        List.iter(["+let y = 2 in y", "test true end+test false end"], ~f=s =>
          ignore(see(Zipper.unzip(seg(s))))
        );
      },
    ),
    test_case(
      "repeated names have their own paths",
      `Quick,
      () => {
        let source =
          seg("let x = 1 in let x = { let x = 2; let x = 3 } in x");
        let rows = Outline.build(Outline.create(), source);
        check(string, "four bindings", "x, x [x, x], result", show(rows));
        check_paths(source, EntryPath.update(EntryPath.empty, rows), rows);
      },
    ),
    test_case("members and their last expression", `Quick, members),
    test_case("the same pieces at a different root", `Quick, change_root),
    test_case("a theorem between definitions", `Quick, () =>
      expect(
        "let x = 5 in theorem a = true in let y = 6 in y",
        "let x, theorem a, let y, result",
      )
    ),
    test_case("nested functions, types and tests", `Quick, () =>
      expect(
        "module M = { module N = { type T = Int; let f(n) = n; test f(1) == 1 end }; let a = N.f(0) } in M.a",
        "module M [module N [type T, fn f, test f(1) == 1], let a], result",
      )
    ),
    test_case("a module as a value before a directive", `Quick, () =>
      expect(
        "let m = { let (a, b) = (0, 1); let f(x : Int) : Int = x } in use Nat in m.a; hint \"equal\" test m.a == 0 end; m.b",
        "module m [let (a, b), fn f], use Nat, statement, test equal, result",
      )
    ),
    test_case("a custom literal definition", `Quick, () =>
      expect(
        "let ^pct = { type T = Int; let init = 50 } in ^pct(0)",
        "module ^pct [type T, let init], result",
      )
    ),
    test_case("a member containing a local binding", `Quick, () =>
      expect(
        "module M = { let f = let p = 1 in p; let a = 2 } in M.a",
        "module M [let f [let p], let a], result",
      )
    ),
    test_case("a directive in a module expression", `Quick, () =>
      expect(
        "{ hide x in module X = x in 0; last }",
        "result [statement hide x [module X], statement]",
      )
    ),
    test_case("a test written on three lines", `Quick, () =>
      expect(
        "test\n  a == 1\nend; test b == 2 end; 0",
        "test a == 1, test b == 2, result",
      )
    ),
    test_case("two tests in one statement", `Quick, () =>
      expect(
        "{ test true end + test false end; last }",
        "result [statement [test true, test false], statement]",
      )
    ),
    test_case("two expressions with a missing separator", `Quick, () =>
      expect("{ 1 2; last }", "result [statement, statement]")
    ),
    test_case("a definition awaiting its value", `Quick, () =>
      expect("let a = 1 in\nlet b =", "let a, let b")
    ),
    test_case("an invalid theorem name still shows its text", `Quick, () =>
      expect("theorem (a) = true in 0", "theorem (a), result")
    ),
    test_case("signature members belong to the type", `Quick, () =>
      expect(
        "type S = { let a : Int; type T = Int } in module M : S = { let a = 1; type T = Int } in module N = M in 0",
        "type S, module M [let a, type T], module N, result",
      )
    ),
    test_case(
      "bare rule after removing case and end",
      `Quick,
      recovered_rule,
    ),
    test_case("bindings without their parameters or labels", `Quick, () =>
      expect(
        "let Some(x) = Some(1) in let (label = a, b) = (label = 2, 3) in let _ = x in b",
        "let x, let (a, b), let _, result",
      )
    ),
    test_case("functions have their local definitions", `Quick, () =>
      expect(
        "let f = fun x -> let y = x in y in let g(x) = let z = x in z in g(f(1))",
        "fn f [let y], fn g [let z], result",
      )
    ),
    test_case("directives and named tests", `Quick, () =>
      expect(
        "use Nat in 0; hint \"equal\" test 1 == 1 end; 2",
        "use Nat, statement, test equal, result",
      )
    ),
    test_case("missing projection label", `Quick, () =>
      expect("x.test true end", "result [test true]")
    ),
    test_case("ascription and nested bodies", `Quick, () =>
      expect(
        "module M : { let x : Int } = { let x = 1; module N = {let a=0}; test true end } in M.x",
        "module M [let x, module N [let a], test true], result",
      )
    ),
    test_case("local binding in a member", `Quick, () =>
      expect(
        ~root=Mod,
        "let x = let a = 1 in a; let y = x",
        "let x [let a], let y",
      )
    ),
    test_case("function and value", `Quick, () =>
      expect("let f(x) = x in let y = f(1) in y", "fn f, let y, result")
    ),
    test_case("missing in", `Quick, () =>
      expect("let x = 1\nlet y = 2 in y", "let x, let y, result")
    ),
    test_case("unfinished brace", `Quick, () =>
      expect(
        "module M = {\n  let x = 1\n  let y = 2",
        "module M [let x, let y]",
      )
    ),
    test_case("test as operand", `Quick, () =>
      expect("test true end + 1; 2", "statement [test true], result")
    ),
  ],
);
