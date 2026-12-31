/* Sizes a cell's code box (JsUtil.CodeScroll) and the probe displays in it,
 * which, absolutely positioned inside the code, can neither size themselves
 * to it nor make room for themselves. This runs on every animation frame
 * (Main's after_display), so it also follows what comes without a re-render:
 * a sidebar drag, a window resize. */

open Js_of_ocaml;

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

let right_and_bottom = (el: Js.t(Dom_html.element)): (float, float) => {
  let rect = el##getBoundingClientRect;
  (Js.to_float(rect##.right), Js.to_float(rect##.bottom));
};

/* The largest right and bottom edge of the elements that match. */
let extent =
    (box: Js.t(Dom_html.element), selector: string): option((float, float)) => {
  let els = box##querySelectorAll(Js.string(selector));
  List.init(els##.length, ~f=i => Js.Opt.to_option(els##item(i)))
  |> List.filter_opt
  |> List.map(~f=right_and_bottom)
  |> List.reduce(~f=((r1, b1), (r2, b2)) =>
       (Float.max(r1, r2), Float.max(b1, b2))
     );
};

/* Probe displays are absolutely positioned, so the code editor doesn't grow
 * with them, and has to reserve their extent (cell.css). Height: where one
 * ends below the code (a tall view near the last line, a drawer under it,
 * for which Measured has no next line to push down), the box would cut it
 * off. Width: the box scrolls to the end of a long sample, and the editor
 * must reach as far, for its line numbers to stick to the box's edge and its
 * rows to take clicks. A drawer's stripe is as wide as the editor, so its
 * content counts instead, or the editor could never shrink again. */
let reserve_displays = (box: Js.t(Dom_html.element)): unit =>
  Option.iter(
    code_editor(box),
    ~f=editor => {
      /* Most frames have neither kind of probe. Avoid forcing layout or
         matching a descendant selector against the entire editor then.
         Still clear any space reserved by a probe that just closed. */
      let rect = lazy(editor##getBoundingClientRect);
      let width_and_height = selector =>
        Option.value_map(
          extent(box, selector),
          ~default=(0., 0.),
          ~f=((right, bottom)) => {
            let origin = Lazy.force(rect);
            (
              right -. Js.to_float(origin##.left),
              bottom -. Js.to_float(origin##.top),
            );
          },
        );
      let (width, height) = width_and_height(".offside-wrapper");
      /* A stripe reaches from its left edge to the right edge of the box's code
       * editor: the box's, or a longer line's. Being absolutely positioned, it
       * adds nothing to the editor's width, so one pass measures it; any wider
       * content extends the stripe (width: max-content) and scrolls in the box.
       * All of a box's stripes start at column 0 (ProjectorView.below_wrapper), so
       * they share one width, which a stripe drawn afresh inherits. */
      let (stripe_width, stripe_height) =
        switch (
          box##querySelector(Js.string(".below-wrapper")) |> Js.Opt.to_option
        ) {
        | None => (0., 0.)
        | Some(stripe) =>
          let (_, h) = width_and_height(".below-wrapper");
          let (w, _) =
            width_and_height(
              ".below-wrapper > .rich-drawer, .below-wrapper > .live-offside > *",
            );
          set_box_var(
            box,
            "--code-box-stripe-width",
            Js.to_float(Lazy.force(rect)##.right)
            -. Js.to_float(stripe##getBoundingClientRect##.left),
          );
          (w, h);
        };
      set_box_var(
        box,
        "--code-box-displays-width",
        Float.max(width, stripe_width),
      );
      set_box_var(
        box,
        "--code-box-displays-height",
        Float.max(height, stripe_height),
      );
    },
  );

let fit_code_boxes = (): unit => {
  let boxes =
    Dom_html.document##querySelectorAll(
      Js.string("." ++ Util.JsUtil.CodeScroll.class_name),
    );
  for (i in 0 to boxes##.length - 1) {
    Js.Opt.iter(boxes##item(i), box => {reserve_displays(box)});
  };
};
