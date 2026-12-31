open Alcotest;
open Js_of_ocaml;

/* Repeating a click advances the streak only in the same active cell. */
let click_streak = () => {
  module Mouse = Web.Pointer.MkState();
  let cell = () => Js.some(Js.Unsafe.obj([||]));
  let a = cell();
  let b = cell();
  let click = (~active=true, cell) => {
    Mouse.pointerdown(~active, ~cell, Util.Point.zero);
    let n = Mouse.count() + 1;
    Mouse.pointerup(Util.Point.zero);
    n;
  };
  check(int, "first", 1, click(a));
  check(int, "same cell", 2, click(a));
  check(int, "another cell", 1, click(b));
  check(int, "repeat there", 2, click(b));
  check(int, "cell lost activation", 1, click(~active=false, b));
};
let tests = (
  "Pointer",
  [test_case("click streaks belong to one cell", `Quick, click_streak)],
);
