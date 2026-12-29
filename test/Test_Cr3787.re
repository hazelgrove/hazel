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
let trace = (text, actions) => {
  let (_, shown) =
    Base.List.fold(
      actions,
      ~init=(load(text), []),
      ~f=((z, shown), a) => {
        let z = perform(z, [a]);
        let sel = String.escaped(Test_Editing.copied_text(z));
        (z, [show(z) ++ (sel == "" ? "" : " {" ++ sel ++ "}"), ...shown]);
      },
    );
  String.concat("  >>  ", List.rev(shown));
};
let shift = Select(Resize(Local(Right, ByChar)));
let tests = (
  "Cr3787",
  [
    try_("paste before (1)", () =>
      trace("#(1)#", [start] @ right(1) @ [Paste("#^^fold")])
    ),
    try_("typed instead", () =>
      trace("#(1)#", [start] @ right(1) @ [Insert("#"), Paste("^^fold")])
    ),
    try_("tab after an opened comment", () =>
      trace("#1\t+2#", [start] @ right(1) @ [Destruct(Local(Left, ByChar))])
    ),
    try_("tab, delete forward", () =>
      trace("#1\t+2#", [start, Destruct(Local(Right, ByChar))])
    ),
    try_("bracket around a combining mark", () =>
      trace("#a\t\xcc\x81b", [start] @ right(3) @ [shift, Insert("(")])
    ),
  ],
);
