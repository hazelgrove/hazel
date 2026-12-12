/* Caret reveal without forced layout while typing. The caret's row is
   model data, which CaretDec puts on the #caret node it draws (data-row,
   data-row-height), so the row and the rect come from the same caret;
   only the editor's origin in its scroll container and the scroll state
   need the DOM. A reveal after a pause reads them into mirrors; reveals
   within a burst are arithmetic plus a scrollTop write. The mirrors hold
   while the scroll container's box is unchanged: a change in its height
   drops them. A throttled after-layout check re-reads ground truth and
   heals drift. */

open Js_of_ocaml;

let margin_ratio = 0.10; /* trigger band, fraction of viewport height
                            (matches scroll_vertically_into_view) */

let burst_ms = 500.;
let verify_min_gap_ms = 150.;
let heal_tolerance_px = 2.;

type geom = {
  container: Js.t(Dom_html.element),
  /* the caret node the anchor was read against: moving to another
     editor mints a new caret node, and a caret's row is
     editor-relative, so a burst reveal requires this same node */
  caret_el: Js.t(Dom_html.element),
  /* content-space y of the active editor's row 0 */
  mutable editor_top: float,
  mutable height: float,
  /* mirror of container##.scrollTop: our writes plus a scroll listener,
     which also catches programmatic writes */
  mutable scroll_top: float,
};

/* the caret's row and row height, as attributes of the caret node */
let row_attr = "data-row";
let row_height_attr = "data-row-height";
let row_of_attrs =
    ((row, rh): (option(string), option(string))): option((int, float)) =>
  switch (
    Option.bind(row, int_of_string_opt),
    Option.bind(rh, float_of_string_opt),
  ) {
  | (Some(row), Some(rh)) when row >= 0 && rh > 0. => Some((row, rh))
  | _ => None
  };
/* getAttribute is not a layout read */
let read_row = (caret: Js.t(Dom_html.element)): option((int, float)) => {
  let get = name =>
    Js.Opt.to_option(caret##getAttribute(Js.string(name)))
    |> Option.map(Js.to_string);
  row_of_attrs((get(row_attr), get(row_height_attr)));
};

let geom: ref(option(geom)) = ref(None);
let last_reveal_ms: ref(float) = ref(0.);
let last_verify_ms: ref(float) = ref(0.);
let verify_scheduled = ref(false);

let now_ms = PerfTimer.now;

/* is the caret mid-glide? the glide (a WAAPI animation) displaces its
   rect, which would poison the anchor. the permanent CSS blink is
   ignored: CSS animations have animationName/transitionProperty,
   WAAPI ones don't */
let animating = (el: Js.t(Dom_html.element)): bool =>
  try({
    let anims = Js.Unsafe.meth_call(el, "getAnimations", [||]);
    let n: int = Js.Unsafe.get(anims, "length");
    let rec go = (i: int): bool =>
      if (i >= n) {
        false;
      } else {
        let a = Js.Unsafe.get(anims, i);
        let is_css =
          Js.Optdef.test(Js.Unsafe.get(a, "animationName"))
          || Js.Optdef.test(Js.Unsafe.get(a, "transitionProperty"));
        is_css ? go(i + 1) : true;
      };
    go(0);
  }) {
  | _ => false
  };

let set_scroll_top = (g: geom, v: float): unit => {
  g.container##.scrollTop := int_of_float(v);
  /* browser clamps; keep the mirror exact */
  g.scroll_top = float_of_int(g.container##.scrollTop);
};

/* the burst mirror holds while the container's box does: a change in its
   height (a window resize, a panel or drawer opening, zoom) drops geom, so
   the next reveal goes cold and re-anchors from ground truth. Its size is
   read in the pass, so this costs no layout. Watching reports at once, so
   an unchanged height keeps geom */
let watcher =
  lazy(
    AfterLayout.watcher(els => {
      let stale =
        switch (geom^) {
        | Some(g) =>
          List.exists(
            (el: Js.t(Dom_html.element)) =>
              el === g.container
              && {
                let h =
                  Js.Optdef.get(el##getBoundingClientRect##.height, _ =>
                    g.height
                  );
                abs_float(h -. g.height) > heal_tolerance_px;
              },
            els,
          )
        | None => false
        };
      () =>
        if (stale) {
          geom := None;
        };
    })
  );

/* one handler reading the current geom, on at most one container: a
   listener per cold anchor would leak a handler (and its dead geom) per
   post-pause action. The container is watched with it. Watched on its
   content box, which ScrollWidth also watches #main by (an element has one
   box) and which changes whenever its border box does; watched from inside
   a pass, its first report comes a frame late, which is harmless here */
let listened:
  ref(option((Js.t(Dom_html.element), Dom_html.event_listener_id))) =
  ref(None);
let ensure_scroll_listener = (container: Js.t(Dom_html.element)): unit =>
  switch (listened^) {
  | Some((c, _)) when c === container => ()
  | old =>
    let w = Lazy.force(watcher);
    Option.iter(
      ((c, id)) => {
        Dom_html.removeEventListener(id);
        AfterLayout.unwatch(w, c);
      },
      old,
    );
    AfterLayout.watch(~box=`Content, w, container);
    let id =
      Dom_html.addEventListener(
        container,
        Dom_html.Event.scroll,
        Dom_html.handler(_ => {
          switch (geom^) {
          | Some(g) => g.scroll_top = float_of_int(g.container##.scrollTop)
          | None => ()
          };
          Js._true;
        }),
        Js._false,
      );
    listened := Some((container, id));
  };

/* scroll delta keeping row [row] out of the margin band of a viewport
   [height] tall, else 0 */
let band_delta =
    (~editor_top: float, ~scroll_top: float, ~height: float, row: int, rh)
    : float => {
  let y_top = editor_top +. float_of_int(row) *. rh -. scroll_top;
  let y_bot = y_top +. rh;
  let margin = height *. margin_ratio;
  if (y_top < margin) {
    y_top -. margin;
  } else if (y_bot > height -. margin) {
    y_bot -. (height -. margin);
  } else {
    0.;
  };
};
let decide = (g: geom, row: int, rh: float): float =>
  band_delta(
    ~editor_top=g.editor_top,
    ~scroll_top=g.scroll_top,
    ~height=g.height,
    row,
    rh,
  );

/* content-space y of the editor's row 0, read off the caret's rect */
let anchor_of =
    (~caret_top: float, ~cont_top: float, ~scroll_top: float, row: int, rh)
    : float =>
  caret_top -. cont_top +. scroll_top -. float_of_int(row) *. rh;

let apply = (g: geom, delta: float): unit =>
  if (delta != 0.) {
    set_scroll_top(g, g.scroll_top +. delta);
  };

/* the cold and verify reads scroll, which counts as a read in a pass, so
   they leave nothing to write */
let no_write: AfterLayout.write = () => ();

let schedule_verify = (): unit =>
  if (! verify_scheduled^ && now_ms() -. last_verify_ms^ >= verify_min_gap_ms) {
    verify_scheduled := true;
    AfterLayout.schedule(() => {
      verify_scheduled := false;
      last_verify_ms := now_ms();
      let caret = JsUtil.get_elem_by_id_opt("caret");
      switch (geom^, Option.bind(caret, read_row), caret) {
      | (Some(g), Some((row, rh)), Some(caret))
          when
            caret === g.caret_el
            && JsUtil.connected(g.container)
            && !animating(caret) =>
        /* after layout, so reading here costs no layout of its own */
        let caret_r = caret##getBoundingClientRect;
        let cont_r = g.container##getBoundingClientRect;
        g.height = Js.Optdef.get(cont_r##.height, _ => g.height);
        g.scroll_top = float_of_int(g.container##.scrollTop);
        let fresh =
          anchor_of(
            ~caret_top=caret_r##.top,
            ~cont_top=cont_r##.top,
            ~scroll_top=g.scroll_top,
            row,
            rh,
          );
        if (abs_float(fresh -. g.editor_top) > heal_tolerance_px) {
          g.editor_top = fresh;
          apply(g, decide(g, row, rh));
        };
      | _ => ()
      };
      no_write;
    });
  };

/* ground-truth reveal + anchor, after this frame's layout and before its
   paint (AfterLayout): cold reveals follow a pause, so no keystroke races
   it; the scroll lands in the frame that moved the caret, and the read
   costs no layout of its own */
let cold_scheduled = ref(false);
let schedule_cold = (): unit =>
  if (! cold_scheduled^) {
    cold_scheduled := true;
    AfterLayout.schedule(() => {
      cold_scheduled := false;
      let caret = JsUtil.get_elem_by_id_opt("caret");
      switch (Option.bind(caret, read_row), caret) {
      | (None, _)
      | (_, None) => ()
      | (Some((row, rh)), Some(caret)) =>
        switch (JsUtil.find_scroll_container_cached(caret)) {
        | None =>
          caret##scrollIntoView(
            Js.Unsafe.obj([|
              ("block", Js.Unsafe.inject(Js.string("nearest"))),
              ("inline", Js.Unsafe.inject(Js.string("nearest"))),
            |]),
          )
        | Some(container) =>
          let caret_r = caret##getBoundingClientRect;
          let cont_r = container##getBoundingClientRect;
          let height = Js.Optdef.get(cont_r##.height, _ => 0.);
          let margin = height *. margin_ratio;
          let scroll_pre = float_of_int(container##.scrollTop);
          let top_gap = caret_r##.top -. (cont_r##.top +. margin);
          let bottom_gap = caret_r##.bottom -. (cont_r##.bottom -. margin);
          let delta =
            if (top_gap < 0.) {
              top_gap;
            } else if (bottom_gap > 0.) {
              bottom_gap;
            } else {
              0.;
            };
          JsUtil.adjust_scroll(container, delta);
          if (animating(caret)) {
            /* a mid-glide rect is off by at most the glide; don't
               anchor on it, a later reveal will */
            geom := None;
          } else {
            let g = {
              container,
              caret_el: caret,
              editor_top:
                anchor_of(
                  ~caret_top=caret_r##.top,
                  ~cont_top=cont_r##.top,
                  ~scroll_top=scroll_pre,
                  row,
                  rh,
                ),
              height,
              scroll_top: float_of_int(container##.scrollTop),
            };
            ensure_scroll_listener(container);
            geom := Some(g);
          };
        }
      };
      no_write;
    });
  };

let reveal = (): unit => {
  let now = now_ms();
  let burst = now -. last_reveal_ms^ < burst_ms;
  last_reveal_ms := now;
  /* getElementById is a lookup, not a layout read */
  let caret_now = JsUtil.get_elem_by_id_opt("caret");
  switch (caret_now, Option.bind(caret_now, read_row)) {
  /* no caret rendered (or none with a row), so none to reveal */
  | (None, _)
  | (_, None) => ()
  | (Some(caret), Some((row, rh))) =>
    switch (geom^) {
    | Some(g)
        when burst && caret === g.caret_el && JsUtil.connected(g.container) =>
      /* synchronous on purpose: under long-task holds the layout pass can
         lag behind keystrokes; the write keeps the caret pinned */
      apply(g, decide(g, row, rh));
      schedule_verify();
    | _ => schedule_cold()
    }
  };
};
