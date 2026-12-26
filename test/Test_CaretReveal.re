open Alcotest;
open Util;

/* Endpoints are given in viewport coordinates. */
let height = 500.;
let rh = 20.;
let delta = (~editor_top=0., ~scroll_top, row) => {
  let top = editor_top +. float_of_int(row) *. rh -. scroll_top;
  JsUtil.reveal_delta(~viewport=(0., height), ~element=(top, top +. rh));
};
let close = (name, want, got) => check(float(0.001), name, want, got);

let band = () => {
  /* rows 3 to 21 sit clear of both 50px margins at scroll 0 */
  close("inside the band", 0., delta(~scroll_top=0., 10));
  close("just inside at the bottom", 0., delta(~scroll_top=0., 21));
  /* row 30 spans 600 to 620: bring its bottom to 450 */
  close("below scrolls down", 170., delta(~scroll_top=0., 30));
  close("then sits at the margin", 0., delta(~scroll_top=170., 30));
  /* row 12 spans 240 to 260: at scroll 300 its top is at -60, so up to 50 */
  close("above scrolls up", -110., delta(~scroll_top=300., 12));
  close("then sits at the margin", 0., delta(~scroll_top=190., 12));
  close(
    "the editor's offset counts",
    0.,
    delta(~editor_top=200., ~scroll_top=200., 10),
  );
};

/* typing new lines at the bottom: each line scrolls by one row, and the
   caret's row keeps its place at the bottom margin */
let burst = () => {
  let scroll = ref(delta(~scroll_top=0., 22));
  for (row in 23 to 60) {
    let d = delta(~scroll_top=scroll^, row);
    close("one row per line", rh, d);
    scroll := scroll^ +. d;
  };
  let bottom = 60. *. rh +. rh -. scroll^;
  close("still at the margin", 450., bottom);
};

let tests = (
  "CaretReveal",
  [
    test_case("the margin band", `Quick, band),
    test_case("a burst of new lines", `Quick, burst),
  ],
);
