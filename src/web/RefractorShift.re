/* When probe drawers above the locus (the caret, or the probe that owns the
 * keyboard) change height, scroll #main so that the locus stays put. This is
 * also what keeps a probe still when Left/Right sample nav reflows the
 * drawers above it. Compensates the editor Main hands it: the selected
 * cell's, so in multi-cell views (tutorials, exercises) any cell, not just
 * the primary one.
 *
 * The browser may compensate too: scroll anchoring (Chromium, Firefox; not
 * Safari) can have moved #main by some or all of the change before
 * after_display runs. So the change in height is not what to scroll by. This
 * measures where the locus stands before the render (`before_render`) and
 * after it (`update`), and scrolls by what is left of the difference. */

open Js_of_ocaml;
open Haz3lcore;

/* Baseline keyed by editor identity (Main's key: Editors.Model.editor_key
 * plus the selected cell): comparing one editor's map against another's
 * (slide/exercise/mode or cell switch) would read its already-open drawers
 * as freshly opened and scroll #main for nothing. */
let prev: ref(option((string, Id.Map.t(int)))) = ref(None);

/* Whether drawers changed height since the last frame. Assumes CachedSyntax
 * is the sole producer of refractor_rows: it reuses the same physical map
 * while refractor shapes are unchanged. Cloning or rebuilding the map
 * elsewhere would silently defeat this, and have every frame measured. */
let rows_changed =
    (~editor_key: string, ~refractor_rows: Id.Map.t(int)): bool =>
  switch (prev^) {
  | Some((key, prev_rows)) =>
    String.equal(key, editor_key) && !phys_equal(prev_rows, refractor_rows)
  | None => false
  };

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
};

let before: ref(option(measurement)) = ref(None);

/* Relative to #main, which the sample focus bar moves when it shows or
 * hides; JsUtil.setup_focus_bar_scroll_compensation answers for that. */
let top_in_main = (el: Js.t(Dom_html.element)): option(float) =>
  Util.JsUtil.get_elem_by_id_opt("main")
  |> Option.map(~f=main =>
       Js.to_float(el##getBoundingClientRect##.top)
       -. Js.to_float(main##getBoundingClientRect##.top)
     );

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
    (~editor_key: string, ~refractor_rows: Id.Map.t(int)): unit =>
  before :=
    rows_changed(~editor_key, ~refractor_rows)
      ? {
        open Util.OptUtil.Syntax;
        let* (anchor, el) = find_anchor();
        let+ top = top_in_main(el);
        {
          anchor,
          el,
          top,
        };
      }
      : None;

/* refractor_rows holds nonzero entries only, so a drawer opening/closing
 * appears as a key appearing/disappearing: merge over the key union with
 * absent = 0 rows. A drawer's rows follow its term's LAST row (Measured
 * defers them past the tile's last shard), so that is what must be above. */
let above_locus_delta_rows =
    (
      ~prev: Id.Map.t(int),
      ~curr: Id.Map.t(int),
      ~measured: Measured.t,
      ~locus_row: int,
    )
    : int =>
  Id.Map.merge(
    prev,
    curr,
    ~f=(~key as _, heights) => {
      let (old_h, new_h) =
        switch (heights) {
        | `Left(old_h) => (old_h, 0)
        | `Right(new_h) => (0, new_h)
        | `Both(old_h, new_h) => (old_h, new_h)
        };
      old_h == new_h ? None : Some(new_h - old_h);
    },
  )
  |> Id.Map.fold(_, ~init=0, ~f=(~key as id, ~data as delta, acc) =>
       switch (Measured.find_by_id(id, measured)) {
       | Some({ last, _ }) when last.row < locus_row => acc + delta
       | Some(_)
       | None => acc
       }
     );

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

let update =
    (
      ~editor_key: string,
      ~font_metrics: FontMetrics.t,
      ~refractor_rows: Id.Map.t(int),
      ~measured: Measured.t,
      z: Zipper.t,
    )
    : unit => {
  switch (before^, prev^) {
  /* skip while EdgeScroll is driving the viewport, to avoid fighting it */
  | (Some({ anchor, el, top }), Some((_, prev_rows)))
      when
        !EdgeScroll.is_active()
        && Js.to_bool(Js.Unsafe.get(el, "isConnected")) =>
    top_in_main(el)
    |> Option.iter(~f=new_top =>
         Util.JsUtil.scroll_main_by(
           shift(
             ~anchor,
             ~moved=new_top -. top,
             ~delta_rows=
               () =>
                 above_locus_delta_rows(
                   ~prev=prev_rows,
                   ~curr=refractor_rows,
                   ~measured,
                   ~locus_row=Zipper.Caret.point(measured, z).row,
                 ),
             ~row_height=font_metrics.row_height,
           ),
         )
       )
  | (Some(_), Some(_))
  | (Some(_), None)
  | (None, _) => ()
  };
  before := None;
  prev := Some((editor_key, refractor_rows));
};
