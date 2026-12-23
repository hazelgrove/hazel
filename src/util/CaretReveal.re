/* Caret reveal without forced layout while typing. The caret's row is
   model data (CaretDec publishes (row, row_height) at render); only the
   editor's origin in its scroll container and the scroll state need the
   DOM. A reveal after a pause reads them into mirrors; reveals within a
   burst are arithmetic plus a scrollTop write. A throttled check after
   layout re-reads ground truth and heals drift. Sideways, a cell's code
   scrolls in a box of its own: each reveal reads that after layout. */

open Js_of_ocaml;

let margin_ratio = 0.10; /* trigger band, fraction of viewport height
                            (matches scroll_vertically_into_view) */

let burst_ms = 500.;
let verify_min_gap_ms = 150.;
let heal_tolerance_px = 2.;

type geom = {
  container: Js.t(Dom_html.element),
  /* the caret node the anchor was read against: moving to another
     editor mints a new caret node, and published rows are
     editor-relative, so a burst reveal requires this same node */
  caret_el: Js.t(Dom_html.element),
  /* content-space y of the active editor's row 0 */
  mutable editor_top: float,
  mutable height: float,
  /* mirror of container##.scrollTop: our writes plus a scroll listener,
     which also catches programmatic writes */
  mutable scroll_top: float,
};

let published: ref(option((int, float))) = ref(None);
/* the caret's x span, from the left of its code container */
let published_x: ref((float, float)) = ref((0., 0.));
let publish = (~row: int, ~row_height: float, ~x: (float, float)): unit => {
  published := Some((row, row_height));
  published_x := x;
};

let geom: ref(option(geom)) = ref(None);
let last_reveal_ms: ref(float) = ref(0.);
let last_verify_ms: ref(float) = ref(0.);
let verify_scheduled = ref(false);

let now_ms = JsUtil.precise_timestamp;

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
  g.container##.scrollTop := Js.float(v);
  /* browser clamps; keep the mirror exact */
  g.scroll_top = Js.to_float(g.container##.scrollTop);
};

/* one handler reading the current geom, on at most one container: a
   listener per cold anchor would leak a handler (and its dead geom) per
   post-pause action */
let listened:
  ref(option((Js.t(Dom_html.element), Dom_html.event_listener_id))) =
  ref(None);
let ensure_scroll_listener = (container: Js.t(Dom_html.element)): unit =>
  switch (listened^) {
  | Some((c, _)) when phys_equal(c, container) => ()
  | old =>
    Option.iter(~f=((_, id)) => Dom_html.removeEventListener(id), old);
    let id =
      Dom_html.addEventListener(
        container,
        Dom_html.Event.scroll,
        Dom_html.handler(_ => {
          switch (geom^) {
          | Some(g) => g.scroll_top = Js.to_float(g.container##.scrollTop)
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
  if (Float.(y_top < margin)) {
    y_top -. margin;
  } else if (Float.(y_bot > height - margin)) {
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
  if (Float.(delta != 0.)) {
    set_scroll_top(g, g.scroll_top +. delta);
  };

let schedule_verify = (): unit =>
  if (! verify_scheduled^
      && Float.(now_ms() - last_verify_ms^ >= verify_min_gap_ms)) {
    verify_scheduled := true;
    AfterLayout.schedule(() => {
      verify_scheduled := false;
      last_verify_ms := now_ms();
      switch (geom^, published^, JsUtil.get_elem_by_id_opt("caret")) {
      | (Some(g), Some((row, rh)), Some(caret))
          when
            phys_equal(caret, g.caret_el)
            && JsUtil.connected(g.container)
            && !animating(caret) =>
        /* reading after layout costs none of its own; the heal's
           scroll happens here too, before the pass's writes */
        let caret_r = caret##getBoundingClientRect;
        let cont_r = g.container##getBoundingClientRect;
        g.height = Js.to_float(cont_r##.height);
        g.scroll_top = Js.to_float(g.container##.scrollTop);
        let fresh =
          anchor_of(
            ~caret_top=Js.to_float(caret_r##.top),
            ~cont_top=Js.to_float(cont_r##.top),
            ~scroll_top=g.scroll_top,
            row,
            rh,
          );
        if (Float.(abs(fresh - g.editor_top) > heal_tolerance_px)) {
          g.editor_top = fresh;
          apply(g, decide(g, row, rh));
        };
      | _ => ()
      };
      () => ();
    });
  };

/* Ground-truth reveal and anchor, after this frame's layout and before
   its paint, so the scroll lands in the frame the caret moves and the
   read costs no layout of its own. Cold reveals follow a pause, so no
   keystroke races it. The scroll happens in the read (AfterLayout counts
   a scroll as a read), so reading back the clamped scrollTop precedes
   every write of the pass. */
let cold_scheduled = ref(false);
let schedule_cold = (): unit =>
  if (! cold_scheduled^) {
    cold_scheduled := true;
    AfterLayout.schedule(() => {
      cold_scheduled := false;
      switch (published^, JsUtil.get_elem_by_id_opt("caret")) {
      | (None, _)
      | (_, None) => ()
      | (Some((row, rh)), Some(caret)) =>
        switch (JsUtil.find_scroll_container_cached(caret)) {
        /* nothing around the caret scrolls vertically, so all rows show.
           (The browser's scrollIntoView would read the caret mid-glide and
           scroll its code box sideways, against [schedule_sideways]) */
        | None => geom := None
        | Some(container) =>
          let caret_r = caret##getBoundingClientRect;
          let cont_r = container##getBoundingClientRect;
          let height = Js.to_float(cont_r##.height);
          let margin = height *. margin_ratio;
          let scroll_pre = Js.to_float(container##.scrollTop);
          let top_gap =
            Js.to_float(caret_r##.top)
            -. (Js.to_float(cont_r##.top) +. margin);
          let bottom_gap =
            Js.to_float(caret_r##.bottom)
            -. (Js.to_float(cont_r##.bottom) -. margin);
          let delta =
            if (Float.(top_gap < 0.)) {
              top_gap;
            } else if (Float.(bottom_gap > 0.)) {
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
                  ~caret_top=Js.to_float(caret_r##.top),
                  ~cont_top=Js.to_float(cont_r##.top),
                  ~scroll_top=scroll_pre,
                  row,
                  rh,
                ),
              height,
              scroll_top: Js.to_float(container##.scrollTop),
            };
            ensure_scroll_listener(container);
            geom := Some(g);
          };
        }
      };
      () => ();
    });
  };

/* The caret made visible in its code box. From the published position: the
   glide displaces its rect. The scroll happens in the read, as a cold
   reveal's does. */
let sideways_scheduled = ref(false);
let schedule_sideways = (): unit =>
  if (! sideways_scheduled^) {
    sideways_scheduled := true;
    AfterLayout.schedule(() => {
      sideways_scheduled := false;
      let caret = JsUtil.get_elem_by_id_opt("caret");
      let code =
        Option.bind(
          caret,
          ~f=JsUtil.find_ancestor_with_class(_, "code-container"),
        );
      Option.iter(
        Option.both(
          code,
          Option.bind(caret, ~f=JsUtil.CodeScroll.containing),
        ),
        ~f=((code, scroller)) => {
          let code_left = Js.to_float(code##getBoundingClientRect##.left);
          let (left, right) = published_x^;
          JsUtil.CodeScroll.reveal(
            scroller,
            ~el_left=code_left +. left,
            ~el_right=code_left +. right,
          );
        },
      );
      () => ();
    });
  };

let hooks_registered = ref(false);
let register_hooks = (): unit =>
  if (! hooks_registered^) {
    hooks_registered := true;
    /* geometry changes wholesale on resize; re-anchor */
    let on_resize = Js.wrap_callback(_ => geom := None);
    let _ =
      Js.Unsafe.meth_call(
        Dom_html.window,
        "addEventListener",
        [|
          Js.Unsafe.inject(Js.string("resize")),
          Js.Unsafe.inject(on_resize),
        |],
      );
    ();
  };

let reveal = (): unit => {
  register_hooks();
  let now = now_ms();
  let burst = Float.(now - last_reveal_ms^ < burst_ms);
  last_reveal_ms := now;
  switch (published^) {
  /* no caret rendered yet, so none to reveal */
  | None => ()
  | Some((row, rh)) =>
    schedule_sideways();
    /* getElementById is a lookup, not a layout read */
    let caret_now = JsUtil.get_elem_by_id_opt("caret");
    switch (geom^, caret_now) {
    | (Some(g), Some(caret))
        when
          burst
          && phys_equal(caret, g.caret_el)
          && JsUtil.connected(g.container) =>
      /* synchronous on purpose: under long-task holds the rAF can
         lag behind keystrokes; the write keeps the caret pinned */
      apply(g, decide(g, row, rh));
      schedule_verify();
    | _ => schedule_cold()
    };
  };
};
