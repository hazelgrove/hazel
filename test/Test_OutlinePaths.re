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
    check_parse(~root, source, cold);
    check_paths(source, paths^, cold);
    check_jumps(source, paths^, cold);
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
