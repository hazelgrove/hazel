/* When probe drawers above the locus (the caret, or the probe that owns the
 * keyboard) change height, scroll #main so that the locus stays put. This is
 * also what keeps a probe still when Left/Right sample nav reflows the
 * drawers above it. The locus is in the editor Main hands it, the selected
 * cell's; the drawers may be in any cell on the page (exercises,
 * derivations), whose rows Main gives as `cells`.
 *
 * The browser may compensate too: scroll anchoring (Chromium, Firefox; not
 * Safari) can have moved #main by some or all of the change before
 * after_display runs. So the change in height is not what to scroll by. This
 * measures where the locus stands before the render (`before_render`) and
 * after layout (requested by `update`), and scrolls by what is left of the difference. */

open Js_of_ocaml;
open Haz3lcore;

/* Baseline keyed by editor identity (Main's key: Editors.Model.editor_key
 * plus the selected cell): comparing one editor's map against another's
 * (slide/exercise/mode or cell switch) would read its already-open drawers
 * as freshly opened and scroll #main for nothing. */
type frame = {
  editor_key: string,
  /* The selected cell's refractor_rows, and every cell's */
  own: Id.Map.t(int),
  cells: list(Id.Map.t(int)),
};
let prev: ref(option(frame)) = ref(None);

type anchor =
  /* The focused probe, which is the locus itself (the caret is hidden then) */
  | Probe
  /* The code around the caret. An action may move the caret as well, so its
     own place on screen doesn't tell how far the code moved under it. */
  | Code;

type measurement = {
  anchor,
  el: Js.t(Dom_html.element),
  top: float,
  prev_rows: Id.Map.t(int),
};

/* Until the observer runs, keep the first anchor and row map, and
   replace only the calculation of their final displacement. */
let before: ref(option(measurement)) = ref(None);
let correction: ref(option(unit => float)) = ref(None);

/* Relative to #main, which the sample focus bar moves when it shows or
 * hides; JsUtil.setup_focus_bar_scroll_compensation answers for that. */
let in_main = (el: Js.t(Dom_html.element)) =>
  Util.JsUtil.get_elem_by_id_opt("main")
  |> Option.map(~f=main => {
       let rect = el##getBoundingClientRect;
       let top =
         Js.to_float(rect##.top)
         -. Js.to_float(main##getBoundingClientRect##.top);
       (top, Js.to_float(rect##.height), main);
     });

/* A probe is measured by its projector, which stands on the probed term's
 * last row, and stays when a toggled drawer moves the samples (and the
 * focus) from the end of the line to below it. */
let find_anchor = (): option((anchor, Js.t(Dom_html.element))) => {
  let closest = (el: Js.t(Dom_html.element), selector: string) =>
    Js.Opt.to_option(el##closest(Js.string(selector)));
  let probe =
    Js.Opt.to_option(Dom_html.document##.activeElement)
    |> Option.bind(~f=closest(_, ".live-offside[data-probe-id]"))
    |> Option.bind(~f=closest(_, ".projector"));
  switch (probe) {
  | Some(el) => Some((Probe, el))
  | None =>
    Util.JsUtil.get_elem_by_id_opt("caret")
    |> Option.bind(~f=closest(_, ".code-container"))
    |> Option.map(~f=el => (Code, el))
  };
};

let before_render =
    (~editor_key: string, ~own: Id.Map.t(int), ~cells: list(Id.Map.t(int)))
    : unit =>
  switch (prev^) {
  | Some(prev) when String.equal(prev.editor_key, editor_key) =>
    /* CachedSyntax retains unchanged maps. Once we have a baseline,
       reading again here could force layout of an intermediate render. */
    if (Option.is_none(before^)
        && !(
             phys_equal(prev.own, own)
             && List.equal(phys_equal, prev.cells, cells)
           )) {
      before :=
        {
          open Util.OptUtil.Syntax;
          let* (anchor, el) = find_anchor();
          let+ (top, _, _) = in_main(el);
          {
            anchor,
            el,
            top,
            prev_rows: prev.own,
          };
        };
    }
  | Some(_)
  | None =>
    before := None;
    correction := None;
  };

/* Lays the code out again with the previous drawers, rather than adding up
 * what each drawer grew by: drawers can share the rows reserved under a line,
 * and Measured decides how. */
let above_locus_delta_rows =
    (~prev_rows: Id.Map.t(int), ~syntax: CachedSyntax.t, z: Zipper.t): int => {
  let { segment, shape_map, measured, refractor_rows, _ }: CachedSyntax.t = syntax;
  let locus_row = (measured: Measured.t): int =>
    Zipper.Caret.point(measured, z).row;
  let locus_row_with = rows =>
    locus_row(Measured.of_program_segment(segment, shape_map, rows));
  let without_short = rows =>
    List.fold(syntax.short_rows, ~init=rows, ~f=(rows, short) =>
      Id.Map.remove(rows, short.UnderlineLanes.id)
    );
  if (phys_equal(prev_rows, refractor_rows)) {
    0; /* the drawers that changed are in other cells */
  } else if (List.is_empty(syntax.short_rows)) {
    locus_row(measured) - locus_row_with(prev_rows);
  } else {
    locus_row_with(without_short(refractor_rows))
    - locus_row_with(without_short(prev_rows));
  };
};

/* How far to scroll for the locus to stand where it did, when the anchor
 * has moved down the screen by `moved`: a caret moves with its code, and down
 * that code by the rows its drawers above grew. */
let shift =
    (
      ~anchor: anchor,
      ~moved: float,
      ~delta_rows: unit => int,
      ~row_height: float,
    )
    : float =>
  switch (anchor) {
  | Probe => moved
  | Code => moved +. float_of_int(delta_rows()) *. row_height
  };

/* Both this and the focus bar compensate for movement of the page.
   Measure them before either correction scrolls, and apply both before
   following a caret or sample. */
let request =
  Util.AfterLayout.prepare(
    Compensate,
    () => {
      let measure = correction^;
      before := None;
      correction := None;
      let delta = Option.value_map(measure, ~default=0., ~f=f => f());
      if (Float.equal(delta, 0.)) {
        () => ();
      } else {
        () => Util.JsUtil.scroll_main_by(delta);
      };
    },
  );

let update =
    (
      ~editor_key: string,
      ~font_metrics: FontMetrics.t,
      ~syntax: CachedSyntax.t,
      ~cells: list(Id.Map.t(int)),
      z: Zipper.t,
    )
    : unit => {
  switch (before^) {
  | Some({ anchor, el, top, prev_rows }) =>
    correction :=
      Some(
        () =>
          if (EdgeScroll.is_active() || !Util.JsUtil.connected(el)) {
            0.;
          } else {
            Option.value_map(
              in_main(el), ~default=0., ~f=((new_top, height, main)) =>
              shift(
                ~anchor,
                ~moved=new_top -. top,
                /* When all the code fits where it started, keep its first
                   line visible. There may still be room to scroll, e.g.
                   under the last value. Undo any browser anchoring via
                   [moved], as for a drawer below the caret. */
                ~delta_rows=
                  () =>
                    Float.(
                      top >= 0.
                      && top
                      +. height <= of_int(main##.clientHeight)
                    )
                      ? 0 : above_locus_delta_rows(~prev_rows, ~syntax, z),
                ~row_height=font_metrics.row_height,
              )
            );
          },
      );
    request();
  | None => ()
  };
  prev :=
    Some({
      editor_key,
      own: syntax.refractor_rows,
      cells,
    });
};
