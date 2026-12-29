open Haz3lcore;
open Alcotest;
open OutlineHarness;
let expect = (~root=Sort.Exp, s, want) => {
  let program = seg(~root, s);
  let rows = Outline.build(~root, Outline.create(), program);
  check(string, s, want, show(rows));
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
  expect("y type T (let x = 1)", "result [T [x]]");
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
    test_case("signature members belong to the type", `Quick, () =>
      expect(
        "type S = { let a : Int; type T = Int } in module M : S = { let a = 1; type T = Int } in module N = M in 0",
        "S, M [a, T], N, result",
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
        "x, (a, b), _, result",
      )
    ),
    test_case("functions have their local definitions", `Quick, () =>
      expect(
        "let f = fun x -> let y = x in y in let g(x) = let z = x in z in g(f(1))",
        "f [y], g [z], result",
      )
    ),
    test_case("directives and named tests", `Quick, () =>
      expect(
        "use Nat in 0; hint \"equal\" test 1 == 1 end; 2",
        "use Nat, statement, equal, result",
      )
    ),
    test_case("missing projection label", `Quick, () =>
      expect("x.test true end", "result [true]")
    ),
    test_case("ascription and nested bodies", `Quick, () =>
      expect(
        "module M : { let x : Int } = { let x = 1; module N = {let a=0}; test true end } in M.x",
        "M [x, N [a], true], result",
      )
    ),
    test_case("local binding in a member", `Quick, () =>
      expect(~root=Mod, "let x = let a = 1 in a; let y = x", "x [a], y")
    ),
    test_case("function and value", `Quick, () =>
      expect("let f(x) = x in let y = f(1) in y", "f, y, result")
    ),
    test_case("missing in", `Quick, () =>
      expect("let x = 1\nlet y = 2 in y", "x, y, result")
    ),
    test_case("unfinished brace", `Quick, () =>
      expect("module M = {\n  let x = 1\n  let y = 2", "M [x, y]")
    ),
    test_case("test as operand", `Quick, () =>
      expect("test true end + 1; 2", "statement [true], result")
    ),
  ],
);
