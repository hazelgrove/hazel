/* Sizes probe drawer stripes (proj-probe.css .below-wrapper), which,
 * absolutely positioned inside the code, can't size themselves to it. A
 * stripe in a cell's code box (JsUtil.CodeScroll) spans that box's code
 * editor; any other spans #main, whose effective scrollWidth is published
 * as the `--main-scroll-width` CSS var (JsUtil.update_main_scroll_width).
 * Measuring #main forces whole-document layouts (cost scales with probe
 * count), so we gate it on `key` and re-measure only when an input changes.
 * The code boxes are only read, so they are fitted after every render: what
 * a probe draws also changes with its samples, which `key` doesn't cover.
 * Width changes that come without a re-render (a sidebar drag, a window
 * resize) reach us through a ResizeObserver on #main instead. */

open Js_of_ocaml;
open Haz3lcore;

/* The code editor in a cell's code box. */
let code_editor =
    (box: Js.t(Dom_html.element)): option(Js.t(Dom_html.element)) =>
  box##querySelector(Js.string(":scope > .code-editor")) |> Js.Opt.to_option;

/* Set a CSS variable on a code box, for what is rendered inside it to
 * inherit. Written only when it changes, so an idle frame stays clean. */
let set_box_var =
    (box: Js.t(Dom_html.element), name: string, px: float): unit => {
  let name = Js.string(name);
  let value = Js.string(Printf.sprintf("%.2fpx", px));
  if (!Js.equals(box##.style##getPropertyValue(name), value)) {
    box##.style##setProperty(name, value, Js.undefined) |> ignore;
  };
};

/* A stripe reaches from its left edge to the right edge of the box's code
 * editor: the box's, or a longer line's. Being absolutely positioned, it
 * adds nothing to the editor's width, so one pass measures it; any wider
 * content extends the stripe (width: max-content) and scrolls in the box.
 * All of a box's stripes start at column 0 (ProjectorView.below_wrapper), so
 * they share one width, which a stripe drawn afresh inherits. */
let fit_stripes = (box: Js.t(Dom_html.element)): unit =>
  switch (
    code_editor(box),
    box##querySelector(Js.string(".below-wrapper")) |> Js.Opt.to_option,
  ) {
  | (Some(editor), Some(stripe)) =>
    set_box_var(
      box,
      "--code-box-stripe-width",
      Js.to_float(editor##getBoundingClientRect##.right)
      -. Js.to_float(stripe##getBoundingClientRect##.left),
    )
  | (None, _)
  | (_, None) => ()
  };

/* Probe displays are absolutely positioned, so the code editor doesn't grow
 * with them. Where one ends below the code (a tall view near the last line,
 * a drawer under it, for which Measured has no next line to push down), have
 * the editor reserve the height (cell.css), or the box would cut it off. */
let reserve_displays = (box: Js.t(Dom_html.element)): unit =>
  Option.iter(
    code_editor(box),
    ~f=editor => {
      let displays =
        box##querySelectorAll(Js.string(".offside-wrapper, .below-wrapper"));
      let top = Js.to_float(editor##getBoundingClientRect##.top);
      let height = ref(0.);
      for (i in 0 to displays##.length - 1) {
        Js.Opt.iter(displays##item(i), display =>
          height :=
            Float.max(
              height^,
              Js.to_float(display##getBoundingClientRect##.bottom) -. top,
            )
        );
      };
      set_box_var(box, "--code-box-displays-height", height^);
    },
  );

let fit_code_boxes = (): unit => {
  let boxes =
    Dom_html.document##querySelectorAll(
      Js.string("." ++ Util.JsUtil.CodeScroll.class_name),
    );
  for (i in 0 to boxes##.length - 1) {
    Js.Opt.iter(
      boxes##item(i),
      box => {
        reserve_displays(box);
        fit_stripes(box);
      },
    );
  };
};

type key = (
  Measured.t,
  Id.Map.t(int),
  int, /* ProbeProj.Settings.version */
  Language.Sample.Focus.t,
  FontMetrics.t,
  option(Globals.VisibleRows.t) /* culling range: changes what renders */,
);

let last_key: ref(option(key)) = ref(None);

let measure = () => {
  Util.JsUtil.update_main_scroll_width();
  fit_code_boxes();
};

/* #main's width follows the window and the sidebar, which
 * Sidebar.resize_handle drags by setting styles, with no re-render. Only
 * width matters, so height-only resizes are skipped. A replaced #main gets
 * a fresh observer and the old one is disconnected. */
let observed_main:
  ref(
    option((Js.t(Dom_html.element), Js.t(ResizeObserver.resizeObserver))),
  ) =
  ref(None);

let observe = main => {
  let last_width: ref(option(float)) = ref(None);
  let on_resize = (entries, _) =>
    for (i in 0 to entries##.length - 1) {
      Js.Optdef.iter(
        Js.array_get(entries, i),
        entry => {
          let rect = entry##.contentRect;
          let width = Js.to_float(rect##.right) -. Js.to_float(rect##.left);
          if (!Option.equal(Float.equal, last_width^, Some(width))) {
            last_width := Some(width);
            measure();
          };
        },
      );
    };
  let observer = ResizeObserver.observe(~node=main, ~f=on_resize, ());
  observed_main := Some((main, observer));
};

let observe_main = () =>
  Js.Opt.iter(Dom_html.document##getElementById(Js.string("main")), main =>
    switch (observed_main^) {
    | Some((observed, _)) when phys_equal(observed, main) => ()
    | Some((_, stale)) =>
      stale##disconnect;
      observe(main);
    | None => observe(main)
    }
  );

let update =
    (
      ~measured: Measured.t,
      ~refractor_rows: Id.Map.t(int),
      ~sample_focus: Language.Sample.Focus.t,
      ~font_metrics: FontMetrics.t,
      ~visible_rows: option(Globals.VisibleRows.t),
    )
    : unit => {
  observe_main();
  let version = ProbeProj.Settings.version^;
  let stale =
    switch (last_key^) {
    | Some((m, rsm, v, sf, fm, vr)) =>
      !phys_equal(m, measured)
      || !phys_equal(rsm, refractor_rows)
      || v != version
      || !Language.Sample.Focus.equal(sf, sample_focus)
      || !FontMetrics.equal(fm, font_metrics)
      || !Option.equal(Globals.VisibleRows.equal, vr, visible_rows)
    | None => true
    };
  if (stale) {
    Util.JsUtil.update_main_scroll_width();
    last_key :=
      Some((
        measured,
        refractor_rows,
        version,
        sample_focus,
        font_metrics,
        visible_rows,
      ));
  };
};
