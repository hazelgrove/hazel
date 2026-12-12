open Alcotest;
open Haz3lcore;
open Web;

/* Plain arrows leave the editor only from a bare caret at the buffer's
   edge. With everything selected (e.g. a lone projector) the selection
   sits at both edges, but the arrow must collapse it, not escape. */

let zipper = Test_TabDispatch.padding_zipper;

let escapes = (side, z) => CodeEditable.escapes_at_boundary(side, z);

let tests = (
  "CodeEditable.escapes_at_boundary",
  [
    test_case("bare caret at the start escapes left", `Quick, () =>
      check(bool, "left", true, escapes(Left, zipper("¦1 + 2")))
    ),
    test_case("bare caret at the start does not escape right", `Quick, () =>
      check(bool, "right", false, escapes(Right, zipper("¦1 + 2")))
    ),
    test_case("bare caret at the end escapes right", `Quick, () =>
      check(bool, "right", true, escapes(Right, zipper("1 + 2¦")))
    ),
    test_case(
      "selected whole buffer escapes neither way",
      `Quick,
      () => {
        let z = Test_Editing.perform(zipper("¦1 + 2"), [Select(All)]);
        check(bool, "selection", true, !Selection.is_empty(z.selection));
        check(bool, "left", false, escapes(Left, z));
        check(bool, "right", false, escapes(Right, z));
      },
    ),
    test_case(
      "single selected token escapes neither way",
      `Quick,
      () => {
        let z = Test_Editing.perform(zipper("¦1"), [Select(All)]);
        check(bool, "left", false, escapes(Left, z));
        check(bool, "right", false, escapes(Right, z));
      },
    ),
  ],
);
