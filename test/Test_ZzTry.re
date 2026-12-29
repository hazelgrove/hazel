open Haz3lcore;
open Action;
open Test_MultilineComments;
let s = z => Printer.of_zipper(~holes="", ~concave_holes="", z);
let try_ = (name, f) =>
  run(name, () =>
    Alcotest.fail(
      "RESULT "
      ++ (
        switch (f()) {
        | r => r
        | exception e => "raised " ++ Exn.to_string(e)
        }
      ),
    )
  );
let tests = (
  "Zz Try",
  [
    try_("copy", () =>
      Test_Editing.copy_selection(
        select("^^probe(hello) + 12", (0, 1), (0, 4)),
      )
    ),
    try_("hash", () =>
      s(
        perform(
          select("^^probe(hello) + 12", (0, 1), (0, 4)),
          [Insert("#")],
        ),
      )
    ),
    try_("tab", () =>
      Printf.sprintf(
        "%S",
        s(
          perform(
            PersistentZipper.from_backup_text("#abc\n", ~root=Exp),
            [Move(End), Paste("\t")],
          ),
        ),
      )
    ),
    try_("string", () => {
      let z = perform(at("\"ac\"", 0, 2), [Paste("#\"x\"#")]);
      s(z) ++ "   " ++ EditingPrelude.print_seg(Zipper.unselect_and_zip(z));
    }),
    try_("p26", () =>
      Printf.sprintf("%S", Printer.of_zipper(
        ~holes="",
        ~concave_holes="",
        ~caret="|",
        perform(
          PersistentZipper.from_backup_text("#a\n^^probe(1)\n", ~root=Exp),
          [Move(End), Insert("#")],
        ),
      ))
    ),
  ],
);
