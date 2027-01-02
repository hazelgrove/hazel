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

let reveal = (~origin, el_left, el_right) =>
  Util.JsUtil.reveal_delta(
    WithMargin,
    ~viewport=(origin, origin +. 1000.),
    ~element=(el_left, el_right),
  );

/* One reveal shows both ends of a fitting target and another leaves it still. */
let fits_after_one_reveal = reveal => {
  List.iter(
    [0., 127.],
    ~f=origin => {
      let pos = (a, b) => {
        let left = origin +. a;
        let right = origin +. b;
        let shift = reveal(~origin, left, right);
        let x = left -. shift;
        let y = right -. shift;
        check(
          bool,
          "both ends visible",
          true,
          Float.(x >= origin && y <= origin +. 1000.),
        );
        check(px, "stable", 0., reveal(~origin, x, y));
      };
      pos(300., 1300.);
      pos(20., 980.);
      List.iter(
        [0., 1., 10., 31., 32., 50., 200., 999.],
        ~f=spare => {
          pos(-1., 999. -. spare);
          pos(spare +. 1., 1001.);
        },
      );
    },
  );
};

let caret = reveal(~origin=0.);
let reveal_tests = [
  test_case("the caret still fits after giving up the margins", `Quick, () =>
    fits_after_one_reveal(reveal)
  ),
  test_case(
    "give a target larger than the pane a stable start",
    `Quick,
    () => {
      let shift = caret(300., 1400.);
      check(px, "no alternation", 0., caret(300. -. shift, 1400. -. shift));
    },
  ),
  test_case("no scroll inside the margins", `Quick, () =>
    check(px, "inside", 0., caret(200., 300.))
  ),
  test_case("scrolls left past the left margin", `Quick, () =>
    check(px, "left", -150., caret(-50., 10.))
  ),
  test_case("scrolls right past the right margin", `Quick, () =>
    check(px, "right", 60., caret(900., 960.))
  ),
  test_case("left edge wins when both are out", `Quick, ()
    /* Spend the entire pane on the target when it exceeds the pane. */
    => check(px, "start flush with the edge", -50., caret(-50., 1100.))),
];

let anchor = (~origin, el_left, el_right) =>
  Util.SampleAnchor.horizontal_delta(
    ~vp_left=origin,
    ~vp_right=origin +. 1000.,
    ~el_left,
    ~el_right,
  );

let sample = anchor(~origin=0.);
let anchor_tests = [
  test_case("no scroll inside the comfort band", `Quick, () =>
    check(px, "inside", 0., sample(400., 450.))
  ),
  test_case(
    "small sample gets a 10% lookahead",
    `Quick,
    () => {
      check(px, "left", -60., sample(40., 60.));
      check(px, "right", 60., sample(940., 960.));
    },
  ),
  test_case(
    "a fitting sample stays fully visible after one reveal", `Quick, () =>
    fits_after_one_reveal(anchor)
  ),
  test_case("sample wider than the viewport aligns its left", `Quick, () =>
    check(px, "wide", 300., sample(300., 1301.))
  ),
];

let clip = span => Util.FloatingElement.clip_span(~clip=(0., 1000.), span);
let span = option(pair(px, px));

let clip_tests = [
  test_case("a span in view is whole", `Quick, () =>
    check(span, "inside", Some((200., 300.)), clip((200., 300.)))
  ),
  test_case(
    "a span partly in view keeps the part that is",
    `Quick,
    () => {
      check(span, "off the left", Some((0., 300.)), clip(((-20.), 300.)));
      check(
        span,
        "off the right",
        Some((900., 1000.)),
        clip((900., 1100.)),
      );
      check(span, "off both", Some((0., 1000.)), clip(((-20.), 1100.)));
    },
  ),
  test_case(
    "a span out of view is gone",
    `Quick,
    () => {
      check(span, "left", None, clip(((-300.), (-200.))));
      check(span, "right", None, clip((1200., 1300.)));
    },
  ),
  test_case(
    "a point on the edge is in view, a pixel's rounding included",
    `Quick,
    () => {
      check(span, "on it", Some((1000., 1000.)), clip((1000., 1000.)));
      check(
        span,
        "within 1px",
        Some((1000., 1000.)),
        clip((1000.5, 1000.5)),
      );
      check(span, "past 1px", None, clip((1002., 1002.)));
    },
  ),
];

let tests = (
  "CodeScroll",
  edge_speed_tests @ reveal_tests @ anchor_tests @ clip_tests,
);
