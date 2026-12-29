open Haz3lcore;
open Action;

/* Three points of CodeRabbit on #3787, only printed. */
let load = s => PersistentZipper.from_backup_text(s ++ "\n", ~root=Exp);
let show = z =>
  String.escaped(
    Printer.of_zipper(~holes="", ~concave_holes="", ~caret="|", z),
  );
let rec go = (n, x) => n == 0 ? [] : [x, ...go(n - 1, x)];
let left = n => go(n, Move(Local(Left, ByChar)));
let right = n => go(n, Move(Local(Right, ByChar)));
let try_ = (name, f) =>
  Alcotest.test_case(name, `Quick, () =>
    Alcotest.fail(
      "RESULT "
      ++ name
      ++ ": "
      ++ (
        switch (f()) {
        | s => s
        | exception e => "raises " ++ Exn.to_string(e)
        }
      ),
    )
  );
let perform = Test_Editing.perform;
let start = Test_Editing.move_point(~row=0, ~col=0, ());
let tests = (
  "Cr3787",
  [
    try_("paste before (1)", () => {
      let z = perform(load("#(1)#"), [start] @ right(1) @ [Paste("#^^fold")]);
      show(z) ++ "   loaded: " ++ show(load("##^^fold(1)#"));
    }),
    try_("tab after an opened comment", () => {
      let z =
        perform(load("#1\t+2#"), [start] @ right(1) @ [Destruct(Local(Left, ByChar))]);
      show(z) ++ "   loaded: " ++ show(load("1\t+2#"));
    }),
    try_("bracket around a combining mark", () => {
      let z = perform(load("#a\t\xcc\x81b"), [start] @ right(3));
      let sel = perform(z, [Select(Resize(Local(Right, ByChar)))]);
      let w = perform(sel, [Insert("(")]);
      show(z)
      ++ "   selected: "
      ++ String.escaped(Test_Editing.copied_text(sel))
      ++ "   wrapped: "
      ++ show(w)
      ++ "   selected then: "
      ++ String.escaped(Test_Editing.copied_text(w));
    }),
  ],
);
