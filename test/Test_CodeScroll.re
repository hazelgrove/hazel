open Alcotest;

/* The pure geometry behind sideways scrolling of a cell's code box
   (JsUtil.CodeScroll), edge scrolling during a drag (EdgeScroll), and
   scrolling a sample anchor into view (SampleAnchor). Viewport 0..1000. */

let px = float(0.001);

let speed = pos => Web.EdgeScroll.speed(~lo=0., ~hi=1000., pos);

let edge_speed_tests = [
  test_case("zero away from both edges", `Quick, () =>
    check(px, "middle", 0., speed(500.))
  ),
  test_case(
    "full speed past either edge",
    `Quick,
    () => {
      check(px, "before lo", -35., speed(-10.));
      check(px, "after hi", 35., speed(1010.));
    },
  ),
  test_case(
    "ramps up toward an edge",
    `Quick,
    () => {
      check(px, "at lo", -35., speed(0.));
      check(px, "halfway into lo margin", -17.5, speed(24.));
      check(px, "at lo margin", 0., speed(48.));
      check(px, "halfway into hi margin", 17.5, speed(976.));
      check(px, "at hi", 35., speed(1000.));
    },
  ),
];

let reveal = (el_left, el_right) =>
  Util.JsUtil.CodeScroll.reveal_delta(
    ~left=0.,
    ~right=1000.,
    ~el_left,
    ~el_right,
  );

let reveal_tests = [
  test_case("no scroll inside the margins", `Quick, () =>
    check(px, "inside", 0., reveal(200., 300.))
  ),
  test_case("scrolls left past the left margin", `Quick, () =>
    check(px, "left", -150., reveal(-50., 10.))
  ),
  test_case("scrolls right past the right margin", `Quick, () =>
    check(px, "right", 60., reveal(900., 960.))
  ),
  test_case("left edge wins when both are out", `Quick, () =>
    check(px, "both", -150., reveal(-50., 1100.))
  ),
];

let anchor = (el_left, el_right) =>
  Util.SampleAnchor.horizontal_delta(
    ~vp_left=0.,
    ~vp_right=1000.,
    ~el_left,
    ~el_right,
  );

let anchor_tests = [
  test_case("no scroll inside the comfort band", `Quick, () =>
    check(px, "inside", 0., anchor(400., 450.))
  ),
  test_case(
    "small sample gets a 10% lookahead",
    `Quick,
    () => {
      check(px, "left", -60., anchor(40., 60.));
      check(px, "right", 60., anchor(940., 960.));
    },
  ),
  test_case("sample that nearly fills shows fully, padded", `Quick, ()
    /* margin shrinks to width - el_width - pad = 34 */
    => check(px, "right", 84., anchor(100., 1050.))),
  test_case("sample wider than the viewport aligns its left", `Quick, () =>
    check(px, "wide", 284., anchor(300., 1300.))
  ),
];

let tests = ("CodeScroll", edge_speed_tests @ reveal_tests @ anchor_tests);
