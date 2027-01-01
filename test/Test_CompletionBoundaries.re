open Alcotest;
open Haz3lcore;
open Test_ItemCompletionLaw;

/* A targeted edit must land. Compare every state, including the ones
   between the first and last characters of a deleted keyword. */
let press =
    (
      ~settings=Test_Editing.default_settings,
      ~observe=after_key,
      ~root,
      z,
      action,
    ) => {
  let next =
    switch (
      Test_Editing.perform_one(
        ~settings,
        ~root,
        ~statics=CachedStatics.empty,
        action,
        z,
      )
    ) {
    | Ok(z) => z
    | Error(Cant_move) =>
      switch (action) {
      | Move(_) => z
      | _ => fail("No change on " ++ Action.show(action))
      }
    | Error(e) => fail(Action.Failure.show(e))
    };
  observe(~root, next);
  next;
};

let move = (~observe=after_key, ~root, z, point) => {
  let at = press(~observe, ~root, z, Move(Point(point, None)));
  let actual = Zipper.Caret.point(CachedSyntax.init(at).measured, at);
  check(
    testable(Fmt.using(Util.Point.show, Fmt.string), Util.Point.equals),
    "edit point",
    point,
    actual,
  );
  at;
};

let back = n => List.init(n, ~f=_ => Action.Destruct(Local(Left, ByChar)));

/* Delete the text inside each pair of § marks from right to left, so
   each point is still a point of the original program. */
let marked_edits = marked => {
  let rec targets = (prefix, rest, edits) =>
    switch (rest) {
    | [] => (prefix, edits)
    | [text, after, ...rest] =>
      let end_ = prefix ++ text;
      let at = Test_TabDispatch.point_after;
      targets(
        end_ ++ after,
        rest,
        [(at(prefix), text, at(end_)), ...edits],
      );
    | _ => fail("unpaired § in " ++ marked)
    };
  let parts = Util.StringUtil.plain_split(marked, "§");
  let rest = List.filteri(parts, ~f=(i, _) => i mod 2 == 0) |> String.concat;
  (targets(List.hd_exn(parts), List.tl_exn(parts), []), rest);
};

let erase = (~remaining=Fn.id, ~end_at=(_, _, point) => point, ~root, marked) => {
  let ((source, edits), rest) = marked_edits(marked);
  let z = AtOnce.zipper_at(~root, source);
  after_key(~root, z);
  let erased =
    List.fold(edits, ~init=z, ~f=(z, (_, text, point)) =>
      List.fold(
        back(Token.length(text)),
        ~init=move(~root, z, end_at(z, text, point)),
        ~f=press(~root),
      )
    );
  check(
    string,
    "text after deletion and indentation",
    remaining(rest),
    Order.print(MakeTerm.semantic_source(erased)),
  );
  (z, erased, edits);
};

/* Besides whole-read agreement check where the supplied words landed.
   Completion inserts shards without display padding. */
let placement = (~root, z, expected) => {
  after_key(~root, z);
  let source = MakeTerm.semantic_source(z);
  let result = CanonicalCompletion.complete_items(~sort=root, source);
  let compact = String.filter(~f=c => !Char.is_whitespace(c));
  check(
    string,
    Order.print(source),
    compact(expected),
    compact(Test_CanonicalCompletion.print_seg(result.completed_seg)),
  );
};

let name = String.substr_replace_all(~pattern="\n", ~with_="\\n");

let unfinished = (root, text, expected) =>
  test_case(name(text), `Quick, () =>
    placement(~root, loaded(~root, text), expected)
  );

let deleted = (root, marked, expected) =>
  test_case(
    name(marked),
    `Quick,
    () => {
      let (_, z, _) = erase(~root, marked);
      placement(~root, z, expected);
    },
  );

/* Given a surviving closer we can check the opener's position too.
   Deleting let or module can leave an independent =. In every case
   putting the word back must restore both the member and the preview. */
let restored = (~closer=false, marked) =>
  test_case(
    name(marked),
    `Quick,
    () => {
      let root = Sort.Mod;
      let (z, erased, edits) = erase(~root, marked);
      if (closer) {
        placement(~root, erased, Order.print(MakeTerm.semantic_source(z)));
      };
      let put = ((point, text, _), z) =>
        List.fold(
          Test_Editing.string_to_ltr_actions(text),
          ~init=move(~root, z, point),
          ~f=press(~root),
        );
      let back = List.fold_right(edits, ~init=erased, ~f=put);
      let read = z => MakeTerm.from_zip_for_sem(z, ~root).term;
      check(
        string,
        "member text",
        Order.print(MakeTerm.semantic_source(z)),
        Order.print(MakeTerm.semantic_source(back)),
      );
      require(
        "preview restored",
        Language.Printed.equal.exp(read(z), read(back)),
      );
      require(
        "member restored",
        Language.Printed.equal.exp(
          completed_term(~root, z),
          completed_term(~root, back),
        ),
      );
    },
  );

let edited = (~what="", root, marked, keys) =>
  test_case(
    what ++ name(marked),
    `Quick,
    () => {
      let (z, point) = Test_TabDispatch.marked_point(~root, marked);
      after_key(~root, z);
      let after =
        List.fold(keys, ~init=move(~root, z, point), ~f=press(~root));
      require(
        "the edit changed the text",
        !
          String.equal(
            Order.print(MakeTerm.semantic_source(z)),
            Order.print(MakeTerm.semantic_source(after)),
          ),
      );
    },
  );

/* The two sides of a missing operator change when the pieces are remolded. */
let grout = () => {
  let source = MakeTerm.semantic_source(loaded(~root=Exp, "1 i + 2"));
  let broken =
    List.map(
      source,
      ~f=
        fun
        | Piece.Grout(g) =>
          Piece.Grout({
            ...g,
            shape: Concave,
          })
        | p => p,
    );
  let print = s =>
    Test_CanonicalCompletion.print_seg(s)
    |> String.filter(~f=c => !Char.equal(c, ' '));
  require(
    "a hole has changed shape",
    !String.equal(print(source), print(broken)),
  );
  let n = Nib.Shape.concave();
  check(
    string,
    "regrouted",
    print(source),
    print(Segment.regrout((n, n), broken)),
  );
};

/* Reading an unfinished type must leave the space owed before its =. */
let space = () => {
  let (z, pt) = Test_TabDispatch.marked_point(~root=Exp, "type ¦2");
  let back =
    List.fold(
      Test_Editing.string_to_ltr_actions("T ="),
      ~init=move(~root=Exp, z, pt),
      ~f=press(~root=Exp),
    );
  check(
    string,
    "space before =",
    "type T =2",
    Order.print(MakeTerm.semantic_source(back)),
  );
};

/* Deleting } in leaves the test between the same two declarations. */
let close = () => {
  /* Losing the leading brace puts the empty caret row back inside Shop. */
  let remaining =
    String.substr_replace_first(
      ~pattern="\n\nShop.count",
      ~with_="\n  \nShop.count",
    );
  let (_, z, _) =
    erase(
      ~remaining,
      ~root=Exp,
      "module Shop = {\n  let price = 3\n  test price == 3 end;\n  let count = price\n§} in§\nShop.count",
    );
  let got = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let expected =
    AtOnce.exp(
      "module Shop = { let price = 3; test price == 3 end; let count = price } in Shop.count",
    );
  require(
    "three members in order, got " ++ Test_ModulePrinting.printed(got),
    Language.Printed.equal.exp(expected, got),
  );
};

let tests = (
  "CompletionBoundaries",
  [
    unfinished(Exp, "let x = 1 in x, 2]", "[let x = 1 in x, 2]"),
    unfinished(
      Exp,
      "let x = 1 in let y = 2 in\n3)",
      "let x = 1 in (let y = 2 in\n3)",
    ),
    unfinished(
      Exp,
      "2;\ncase 2\n\nlet y = 3 in 1\n| _ => 4 )",
      "(2;\ncase 2end~\n\ncase let y = 3 in 1\n| _ => 4end )",
    ),
    unfinished(Exp, "test (1;\n    x\n\n  ;2", "test (1;\n    x\n)\n  ;2end"),
    unfinished(Exp, "(1 in\n\n(2)", "(1 in?)\n\n(2)"),
    unfinished(Exp, "(1; let y = 2 in\n(x)", "(1; let y = 2 in?)\n(x)"),
    unfinished(
      Exp,
      "module M = {\n  fun x  x;\n  let y = 1;\n in\n(2)",
      "module M = {\n  fun x  ->x;\n  let y = 1;?\n in?}\n(2) in ?",
    ),
    unfinished(
      Mod,
      "if x then 2 let y = 1 in 2 x;",
      "if x then 2 ~let y = 1 in 2 ~x;? else ?",
    ),
    unfinished(
      Mod,
      "let b = if x then 1 let y = 2 in 1 | A => 1;",
      "let b = if x then 1 ~let y = 2 in 1 | A => 1;? else ?",
    ),
    unfinished(
      Exp,
      "fun x  fun x -> 1;\n\n1; case 2\n\n| 1 => 2 ",
      "fun x->  fun x -> 1;\n\n1; case 2\n\n| 1 => 2end ",
    ),
    unfinished(
      Mod,
      "let a = case 1\n\n  | 1 => 7\n\n  | _ => 3\n2;",
      "let a = case 1\n\n  | 1 => 7\n\n  | _ => 3 end~\n2;?",
    ),
    unfinished(
      Exp,
      "case 1\n| 1 => case 2\n  | 3 => 4\n\n| _ => 5",
      "case 1\n| 1 => case 2\n  | 3 => 4end\n\n| _ => 5end",
    ),
    unfinished(Mod, "let a\n1 + let b = 2;", "let a=\n1 + let b=2;? in ?"),
    unfinished(
      Mod,
      "let a = let y = 1 in\n  let z = 2 in (x;\n  ",
      "let a = let y = 1 in\n  let z = 2 in (x;?)\n  ",
    ),
    unfinished(
      Exp,
      "   let a = 1 in (let b = (2\n  3",
      "   let a = 1 in (let b = (2) in ?)~\n  3",
    ),
    unfinished(
      Mod,
      "let a = let y = 1  2; 2\n  1;",
      "let a = let y = 1 ~2; 2\n  ~1;? in ?",
    ),
    deleted(
      Mod,
      "let f = fun x ->\n  §case§ x\n  | 1 => 2\n  | _ => 3\n  end;\nlet g = 1;\ng",
      "let f=fun x -> case x | 1 => 2 | _ => 3 end; let g=1;g",
    ),
    deleted(
      Mod,
      "let f = fun x -> §case§ x | 1 => 2 | _ => 3 end;\nlet g = 1;\ng",
      "let f=case fun x -> x | 1 => 2 | _ => 3 end; let g=1;g",
    ),
    deleted(
      Exp,
      "module M={let f=§case§ x | 1 => 2 end; let g=1} in M",
      "module M={let f=case x | 1 => 2 end; let g=1} in M",
    ),
    deleted(Mod, "type T = §[§Int]; let x = 2", "type T = [Int]; let x = 2"),
    deleted(
      Exp,
      "1:{let a : Int; let b : §[§Int]}",
      "1:{let a:Int;let b:[Int]}",
    ),
    deleted(
      Exp,
      "module M={let a=1; §(§2 + 1); let b=3} in M",
      "module M={let a=1; (2+1); let b=3} in M",
    ),
    restored(~closer=true, "let a = [1];\n§test§ 1 == 1 end;\nlet b = 2"),
    restored(~closer=true, "let a = 1; §test§ 1 == 1 end; let b = 2"),
    restored("let a = 1;\n§module§ N = { let c = 1 };\nlet b = 2"),
    restored(~closer=true, "let a = 1;\n§case§ 2 | 1 => 2 end;\nlet b = 2"),
    restored(~closer=true, "let a = 1;\n§(§2 + 1);\nlet b = 2"),
    restored("let a = 1;\n§let§ b = (let c = 2 in\n  c);\n3"),
    restored("let a = 1;\n§let§ b = §(§let c = 2 in\n  c);\n3"),
    deleted(
      Mod,
      "let a = let y = 2 in let z = y in §z§;\nlet b = 1;",
      "let a = let y = 2 in let z = y in ?;\nlet b = 1;?",
    ),
    deleted(
      Exp,
      "let y = 1 in fun x -> (let x = x in\n 2§)§",
      "let y = 1 in fun x -> (let x = x in\n 2)",
    ),
    deleted(
      Mod,
      "1;\n  (let x = 1 in x§)§;\nlet b = 2;",
      "1;\n  (let x = 1 in x);\nlet b = 2;?",
    ),
    deleted(
      Mod,
      "let a = let y = 1 in let x = 2 §in§ let z = 3 in z;\nlet b = 1;",
      "let a = let y = 1 in let x = 2 in let z = 3 in z;\nlet b = 1;?",
    ),
    deleted(Exp, "§case§ 1 | A => 2 §end§", "case 1 | A => 2 end"),
    deleted(
      Mod,
      "let a = (§case§ 1 | A => 2 | B => 3 §end§);",
      "let a = (case 1 | A => 2 | B => 3 end);?",
    ),
    deleted(
      Exp,
      "let x = 1 in\n§case§ x | A => 2; 3 §end§; 4",
      "case let x = 1 in x | A => 2; 3; 4 end",
    ),
    deleted(
      Mod,
      "§test§ §let§ y = x in 2; let x = 2 in\n  1 end;",
      "let y = x in 2; let x = 2 in test 1 end;?",
    ),
    deleted(
      Exp,
      "§case§ 1 | 2 => 3 end);\n\n1",
      "case 1 | 2 => (case 3 end);\n\n1 end",
    ),
    deleted(
      Exp,
      "let b = §case§ 1 | A => 2 §end§} in\n§fun§ x -> 2",
      "let b = {case 1 | A => 2 end} in\nfun x -> 2",
    ),
    deleted(
      Exp,
      "module M = { §case§ 1 | A => 2 in\n  module",
      "module M = { case 1 | A => 2 end} in\n  module?=?in?",
    ),
    edited(
      Mod,
      "let b = let y = 1 in let x = 2 ¦in 3;\nlet a = 1;",
      Test_Editing.string_to_ltr_actions("let c"),
    ),
    edited(
      Mod,
      "let b = let y = 1 in let x = 2 in\n ¦ x;",
      Test_Editing.string_to_ltr_actions("["),
    ),
    edited(
      Mod,
      "let b = let y = 1 in\n  let x = 2 in 1;\nl¦et a = 1;",
      back(3),
    ),
    edited(Mod, "let a = le¦t y = 1;\n  1 in\n  2;", back(4)),
    edited(
      Mod,
      "module N : { let ¦a : Int; type T = Int } = { let c = 1 };",
      Test_Editing.string_to_ltr_actions("let "),
    ),
    edited(Mod, "let a = [1;\n    let y = 2 in\n\n  1]¦;", back(2)),
    test_case("a grout that no longer fits is replaced", `Quick, grout),
    test_case(
      "reading a program keeps the space the editor owes",
      `Quick,
      space,
    ),
    test_case("the end of a module deleted", `Quick, close),
  ],
);
