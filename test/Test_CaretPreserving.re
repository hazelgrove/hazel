open Alcotest;
open Haz3lcore;

/* CaretPreserving.transform must round-trip caret AND selection under
   an identity transform — including selections that abut the buffer
   end, where there is no right neighbor to track (formatting used to
   drop the selection and park the caret at buffer start). */

let roundtrip = (~name, init) =>
  test_case(
    name,
    `Quick,
    () => {
      let z = Test_Editing.mk_zipper(init);
      let z = CaretPreserving.transform(z, Fn.id);
      check(string, name, init, Test_Editing.printer(z));
    },
  );

/* Formatting can add space between an unclosed bracket and a selection. */
let formats = (~name, init, goal) =>
  test_case(
    name,
    `Quick,
    () => {
      let z =
        Test_Editing.perform(
          Test_Editing.mk_zipper(init),
          [Format(Pretty)],
        );
      check(string, name, goal, Test_Editing.printer(z));
    },
  );

let performs = (action: Action.t, ~name, init, goal) =>
  test_case(
    name,
    `Quick,
    () => {
      let z =
        Test_Editing.perform(Test_Editing.parse_zipper(init), [action]);
      check(string, name, goal, Test_Editing.printer(z));
    },
  );
let indents = performs(AdjustIndent(Right, Always));
let dedents = performs(AdjustIndent(Left, Always));
let prettifies = performs(Format(Pretty));
let spaces = performs(Format(Spacing));

let type_after = (~twice=false, kind, init, goal) =>
  test_case(
    init,
    `Quick,
    () => {
      let z =
        Test_Editing.perform(
          Test_Editing.parse_zipper(init),
          (twice ? [Action.Format(kind)] : [])
          @ [Action.Format(kind), Insert("y")],
        );
      check(string, "keyword stays separate", goal, Test_Editing.printer(z));
    },
  );

let tests = [
  (
    "CaretPreserving: selections of part of a form",
    [
      indents(
        ~name="from inside a form to its end",
        {|f(fun ab ->¦ ab)§|},
        {|  f(fun ab ->¦ ab)§|},
      ),
      indents(
        ~name="up to a middle delimiter",
        {|let ¦ab §= 12 in ab|},
        {|  let ¦ab §= 12 in ab|},
      ),
      indents(
        ~name="up to a last delimiter",
        "if ¦ab then 1\nelse [2§]",
        "  if ¦ab then 1\n  else [2§]",
      ),
    ],
  ),
  (
    "CaretPreserving: caret inside a delimiter",
    [
      indents(
        ~name="a middle delimiter that starts a line",
        "if ab then 1\nels¦e 2",
        "if ab then 1\n  els¦e 2",
      ),
      indents(
        ~name="a last delimiter that starts a line",
        "case xy\n| ab => 1\ne¦nd",
        "case xy\n| ab => 1\n  e¦nd",
      ),
    ],
  ),
  (
    "CaretPreserving: next to space that is replaced",
    [
      type_after(
        ~twice=true,
        Spacing,
        "let x = 1 in ¦ fun a -> a",
        "let x = 1 in y¦~ fun a -> a",
      ),
      spaces(
        ~name="between a case closing word and a let delimiter",
        "let x = case a | b => b end ¦ in x",
        "let x = case a | b => b end ¦ in x",
      ),
      type_after(
        Spacing,
        "type A = poly ¦ a -> a in 1",
        "type A = poly y¦a -> a in 1",
      ),
      type_after(Pretty, "let x = 1 in ¦ x", "let x = 1 in\ny¦x"),
      type_after(Spacing, "if a then ¦ b else c", "if a then y¦b else c"),
      type_after(Pretty, "if ab then 1\n¦  else 2", "if ab then 1y¦ else 2"),
      prettifies(
        ~name="selection before a space",
        "let x = §foo¦ + bar in\nx",
        "let x = §foo¦ + bar in\nx",
      ),
      prettifies(
        ~name="selection between spaces",
        "let x = foo ¦+§ bar in\nx",
        "let x = foo ¦+§ bar in\nx",
      ),
      prettifies(
        ~name="caret before a space",
        "let x = fun¦ y -> y in\nx",
        "let x = fun¦ y -> y in\nx",
      ),
      dedents(
        ~name="selection up to indentation",
        "let x = 1 §in\n¦  x",
        "let x = 1 §in\n¦x",
      ),
    ],
  ),
  (
    "CaretPreserving: keep selected tokens when whitespace disappears",
    [
      dedents(
        ~name="focus on the right",
        "foo +§ 1\n ¦ + bar",
        "foo +§ 1\n¦+ bar",
      ),
      prettifies(
        ~name="focus on the left",
        "let ¦ x §=  foo in\nx",
        "let ¦x§ = foo in\nx",
      ),
      prettifies(
        ~name="focus inside a word",
        "let x = f¦oo §  + bar in\nx",
        "let x = f¦oo§ + bar in\nx",
      ),
      dedents(
        ~name="focus inside a delimiter",
        "if ab then§\n  1\n  el¦se 2",
        "if ab then§\n1\nel¦se 2",
      ),
      dedents(
        ~name="focus inside a delimiter, on the right of a lost start",
        "if ab then\n § 1\n  el¦se 2",
        "if ab then\n§1\nel¦se 2",
      ),
    ],
  ),
  (
    "CaretPreserving: all the space around the caret is replaced",
    [
      spaces(
        ~name="after a delimiter",
        "let a = 1 in\nlet b = ¦ 2 in\nb",
        "let a = 1 in\nlet b =¦ 2 in\nb",
      ),
      spaces(
        ~name="a lost selection keeps the focus beside 2",
        "let a = 1 in\nlet b = ¦ §2 in\nb",
        "let a = 1 in\nlet b = ¦2 in\nb",
      ),
      spaces(
        ~name="keeping to its side of the space that is left",
        "let x = 1 in   ¦ x",
        "let x = 1 in ¦x",
      ),
    ],
  ),
  (
    "CaretPreserving: formatting an unfinished program",
    [
      formats(
        ~name="caret inside the first selected token",
        {|(le¦t xx = "st r" in xx§|},
        "( le¦t xx = \"st r\" in\n  xx§",
      ),
      formats(
        ~name="start inside the first selected token",
        {|1 + (le§t xx = "st r" in xx¦|},
        "1\n+ ( le§t xx = \"st r\" in\n  xx¦",
      ),
      formats(
        ~name="whole tokens selected",
        {|1 + (¦let xx = "st r" in xx§|},
        "1\n+ ( ¦let xx = \"st r\" in\n  xx§",
      ),
      formats(
        ~name="space selected at the near end is replaced",
        {|(§let xx = 1 in ¦xx|},
        "( §let xx = 1 in¦\n  xx",
      ),
    ],
  ),
  (
    "CaretPreserving: identity round-trips",
    [
      roundtrip(~name="last child", "f(1¦)"),
      roundtrip(~name="caret only", "1 + ¦2"),
      roundtrip(~name="token selected at EOF, focus left", "1 + ¦2§"),
      roundtrip(~name="token selected at EOF, focus right", "1 + §2¦"),
      roundtrip(~name="char selected at EOF", "ab¦c§"),
      roundtrip(~name="anchor inside the only token", "ab§c¦"),
      roundtrip(~name="focus inside a delimiter", "§t¦est a end"),
      roundtrip(~name="selection mid-buffer", "1 ¦+§ 2"),
      roundtrip(~name="selection at buffer start", "¦1§ + 2"),
      roundtrip(~name="whole buffer selected", "§1 + 2¦"),
    ],
  ),
  (
    "CaretPreserving: formatting",
    List.map(
      [
        ("let a = 1 in\nlet b =¦ 2 in b", "let a = 1 in\nlet b =¦ 2 in b"),
        ("a;\nif a then¦ b else c", "a;\nif a then¦ b else c"),
        ("case x | 1=¦> 1 end", "case x | 1 =¦> 1 end"),
      ],
      ~f=((text, formatted)) =>
      test_case(
        text,
        `Quick,
        () => {
          let z = Test_Editing.parse_zipper(text);
          let z = Test_Editing.perform(z, [Format(Spacing)]);
          check(string, "caret", formatted, Test_Editing.printer(z));
        },
      )
    ),
  ),
];
