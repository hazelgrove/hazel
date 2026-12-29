open Haz3lcore;
open Action;
open Test_MultilineComments;
let tests = (
  "Zz Try",
  [
    run("nested", () => {
      let z =
        perform(
          PersistentZipper.from_backup_text("#^^fold(^^fold(1))#\n", ~root=Exp),
          [Move(Start), Destruct(Local(Right, ByChar))],
        );
      Alcotest.fail(
        "RESULT "
        ++ Printer.of_zipper(~holes="", ~concave_holes="", z)
        ++ " "
        ++ Sexp.to_string(Segment.sexp_of_t(Zipper.unselect_and_zip(z))),
      );
    }),
  ],
);
