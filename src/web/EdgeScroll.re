open Js_of_ocaml;
open Util;
open Poly;

/* A setInterval timer drives the scrolling, so it continues while the
 * pointer is still; on_tick updates the selection after each step. */

let margin_px = 48.0;
let max_speed_px = 35.0;
let interval_ms = 10.0;

let timer_id: ref(option(Dom_html.interval_id)) = ref(None);
let last_client_x: ref(float) = ref(0.0);
let last_client_y: ref(float) = ref(0.0);
let code_scroller: ref(option(Js.t(Dom_html.element))) = ref(None);
let on_tick: ref(option(unit => unit)) = ref(None);

let is_active = (): bool => timer_id^ != None;

let clear_timer = () =>
  switch (timer_id^) {
  | Some(id) =>
    Dom_html.window##clearInterval(id);
    timer_id := None;
  | None => ()
  };

let stop = () => {
  clear_timer();
  last_client_x := 0.0;
  last_client_y := 0.0;
  code_scroller := None;
  on_tick := None;
};

/* Pixels per tick to scroll for a pointer at `pos` between the edges `lo`
 * and `hi`: negative toward lo, positive toward hi. */
let speed = (~lo: float, ~hi: float, pos: float): float => {
  let dist_from_lo = pos -. lo;
  let dist_from_hi = hi -. pos;
  if (dist_from_lo < 0.0) {
    -. max_speed_px;
  } else if (dist_from_hi < 0.0) {
    max_speed_px;
  } else if (dist_from_lo < margin_px) {
    let ratio = 1.0 -. dist_from_lo /. margin_px;
    -. max_speed_px *. ratio;
  } else if (dist_from_hi < margin_px) {
    let ratio = 1.0 -. dist_from_hi /. margin_px;
    max_speed_px *. ratio;
  } else {
    0.0;
  };
};

/* Zero once #main has no further to scroll that way, so a drag held still
 * near its edge at the top or bottom doesn't keep the timer going. */
let compute_delta_y = (client_y: float): float =>
  switch (JsUtil.get_elem_by_id_opt("main")) {
  | None => 0.0
  | Some(container) =>
    let rect = container##getBoundingClientRect;
    let delta =
      speed(
        ~lo=Js.to_float(rect##.top),
        ~hi=Js.to_float(rect##.bottom),
        client_y,
      );
    let scroll_top = Js.to_float(container##.scrollTop);
    /* less a pixel: scrollHeight and clientHeight are rounded */
    let scroll_max =
      float_of_int(container##.scrollHeight - container##.clientHeight - 1);
    let can_scroll = delta < 0.0 ? scroll_top > 0.0 : scroll_top < scroll_max;
    can_scroll ? delta : 0.0;
  };

/* Zero once the code has no further to scroll that way: most code fits
 * its scroller, and a drag near its edges shouldn't keep the timer going. */
let compute_delta_x = (client_x: float): float =>
  switch (code_scroller^) {
  | None => 0.0
  | Some(scroller) =>
    let (left, right) = JsUtil.CodeScroll.visible_x(scroller);
    let delta = speed(~lo=left, ~hi=right, client_x);
    let scroll_left = Js.to_float(scroller##.scrollLeft);
    /* less a pixel: scrollWidth and clientWidth are rounded */
    let scroll_max =
      float_of_int(scroller##.scrollWidth - scroller##.clientWidth - 1);
    let can_scroll =
      delta < 0.0 ? scroll_left > 0.0 : scroll_left < scroll_max;
    can_scroll ? delta : 0.0;
  };

let tick = () => {
  let delta_x = compute_delta_x(last_client_x^);
  let delta_y = compute_delta_y(last_client_y^);
  if (delta_x != 0.0 || delta_y != 0.0) {
    Option.iter(~f=JsUtil.CodeScroll.scroll_by(_, delta_x), code_scroller^);
    Option.iter(
      ~f=JsUtil.adjust_scroll(_, delta_y),
      JsUtil.get_elem_by_id_opt("main"),
    );
    switch (on_tick^) {
    | Some(f) => f()
    | None => ()
    };
  } else {
    /* Reached the end, with the pointer still: stop polling until it
     * moves again (update restarts the timer). */
    clear_timer();
  };
};

let ensure_timer = () =>
  switch (timer_id^) {
  | Some(_) => ()
  | None =>
    let id =
      Dom_html.window##setInterval(
        Js.wrap_callback(() => tick()),
        Js.float(interval_ms),
      );
    timer_id := Some(id);
  };

/* `container` is the code container the drag is in. */
let update =
    (
      ~container: Js.t(Dom_html.element),
      ~client_x: float,
      ~client_y: float,
      ~on_scroll: unit => unit,
    ) => {
  last_client_x := client_x;
  last_client_y := client_y;
  code_scroller := JsUtil.CodeScroll.containing(container);
  on_tick := Some(on_scroll);
  if (compute_delta_x(client_x) != 0.0 || compute_delta_y(client_y) != 0.0) {
    ensure_timer();
  } else {
    clear_timer();
  };
};
