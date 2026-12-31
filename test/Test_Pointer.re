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
/* Expiring the first cell's timer cannot break the second cell's streak. */
let stale_timer = () => {
  module Mouse = Web.Pointer.MkState();
  let callbacks = Queue.create();
  let schedule = (run, _) => {
    Queue.enqueue(callbacks, run);
    0;
  };
  let expire = (): unit =>
    Js.Unsafe.fun_call(Queue.dequeue_exn(callbacks), [||]);
  let click = cell => {
    Mouse.pointerdown(~active=true, ~cell, Util.Point.zero);
    Mouse.pointerup(Util.Point.zero);
  };
  FakePage.with_props(
    FakePage.window,
    [("setTimeout", Js.Unsafe.inject(Js.wrap_callback(schedule)))],
    () => {
      click(Js.some(Js.Unsafe.obj([||])));
      let other = Js.some(Js.Unsafe.obj([||]));
      click(other);
      expire();
      click(other);
      check(int, "second click", 2, Mouse.count());
      expire();
      check(int, "still current", 2, Mouse.count());
      expire();
      check(int, "expired", 0, Mouse.count());
    },
  );
};
let tests = (
  "Pointer",
  [
    test_case("stale click timer", `Quick, stale_timer),
    test_case("click streaks belong to one cell", `Quick, click_streak),
  ],
);
