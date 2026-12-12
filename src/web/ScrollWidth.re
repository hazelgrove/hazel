/* Sizes probe drawer stripes (proj-probe.css .below-wrapper), which,
 * absolutely positioned inside the code, can't size themselves to it. A
 * stripe in a cell's code box (JsUtil.CodeScroll) spans that box's code
 * editor; any other spans #main, whose effective scrollWidth is published
 * as the `--main-scroll-width` CSS var (JsUtil.update_main_scroll_width).
 * The measures force whole-document layouts (cost scales with probe count),
 * so we gate on `key` and re-measure only when an input changes. */

open Js_of_ocaml;
open Haz3lcore;

/* Stretch each stripe in a code box from its left edge to the right edge of
 * the box's code editor: the box's, or a longer line's. Being absolutely
 * positioned, a stripe adds nothing to the editor's width, so one pass
 * measures it; any wider content extends the stripe (width: max-content)
 * and scrolls in the box. */
let fit_code_box_stripes = (): unit => {
  let stripes =
    Dom_html.document##querySelectorAll(
      Js.string(
        "." ++ Util.JsUtil.CodeScroll.class_name ++ " .below-wrapper",
      ),
    );
  for (i in 0 to stripes##.length - 1) {
    Js.Opt.iter(
      stripes##item(i),
      stripe => {
        let stripe: Js.t(Dom_html.element) = Js.Unsafe.coerce(stripe);
        let editor =
          Util.JsUtil.CodeScroll.containing(stripe)
          |> Option.bind(~f=scroller =>
               scroller##querySelector(Js.string(":scope > .code-editor"))
               |> Js.Opt.to_option
             );
        switch (editor) {
        | None => ()
        | Some(editor) =>
          let width =
            editor##getBoundingClientRect##.right
            -.
            stripe##getBoundingClientRect##.left;
          stripe##.style##setProperty(
            Js.string("min-width"),
            Js.string(Printf.sprintf("%fpx", width)),
            Js.undefined,
          )
          |> ignore;
        };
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
  int, /* viewport width */
  option(Globals.VisibleRows.t) /* culling range: changes what renders */,
);

let last_key: ref(option(key)) = ref(None);

let update =
    (
      ~measured: Measured.t,
      ~refractor_rows: Id.Map.t(int),
      ~sample_focus: Language.Sample.Focus.t,
      ~font_metrics: FontMetrics.t,
      ~visible_rows: option(Globals.VisibleRows.t),
    )
    : unit => {
  let viewport_w = Dom_html.document##.documentElement##.clientWidth;
  let version = ProbeProj.Settings.version^;
  let stale =
    switch (last_key^) {
    | Some((m, rsm, v, sf, fm, w, vr)) =>
      !phys_equal(m, measured)
      || !phys_equal(rsm, refractor_rows)
      || v != version
      || !Language.Sample.Focus.equal(sf, sample_focus)
      || !FontMetrics.equal(fm, font_metrics)
      || w != viewport_w
      || !Option.equal(Globals.VisibleRows.equal, vr, visible_rows)
    | None => true
    };
  if (stale) {
    Util.JsUtil.update_main_scroll_width();
    fit_code_box_stripes();
    last_key :=
      Some((
        measured,
        refractor_rows,
        version,
        sample_focus,
        font_metrics,
        viewport_w,
        visible_rows,
      ));
  };
};
