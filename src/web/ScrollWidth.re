/* Sizes a cell's code box (JsUtil.CodeScroll) and the probe displays in it,
 * which, absolutely positioned inside the code, can neither size themselves
 * to it nor make room for themselves. This runs on every animation frame
 * (Main's after_display), so it also follows what comes without a re-render,
 * a sidebar drag or a window resize. It reads after layout (AfterLayout),
 * and only the boxes that hold a display or still have room for one. */

open Js_of_ocaml;

/* The code editor in a cell's code box. */
let code_editor =
    (box: Js.t(Dom_html.element)): option(Js.t(Dom_html.element)) =>
  box##querySelector(Js.string(":scope > .code-editor")) |> Js.Opt.to_option;

/* Set a CSS variable on a box, for what is rendered inside it to
 * inherit. Written only when it changes, so an idle frame stays clean. */
let set_box_var =
    (box: Js.t(Dom_html.element), name: string, px: float): unit => {
  let name = Js.string(name);
  let value = Js.string(Printf.sprintf("%.2fpx", px));
  if (!Js.equals(box##.style##getPropertyValue(name), value)) {
    box##.style##setProperty(name, value, Js.undefined) |> ignore;
  };
};

/* A size query container would make fixed menus relative to the pane
   in older browsers. Give the last cell the pane height on resize instead. */
let watch_pane_height = {
  let watcher =
    Util.AfterLayout.watcher(
      Place,
      panes => {
        let writes =
          List.map(
            panes,
            ~f=pane => {
              let height = Float.of_int(pane##.clientHeight);
              () => set_box_var(pane, "--pane-height", height);
            },
          );
        () => List.iter(writes, ~f=write => write());
      },
    );
  () =>
    Option.iter(
      Util.JsUtil.get_elem_by_id_opt("main"),
      ~f=Util.AfterLayout.watch(watcher),
    );
};

let right_and_bottom = (~shift, el: Js.t(Dom_html.element)): (float, float) => {
  let rect = Util.AfterLayout.bounds(el);
  (Js.to_float(rect##.right) +. shift(el), Js.to_float(rect##.bottom));
};

/* The largest right and bottom edge of the elements that match. */
let extent =
    (~shift, box: Js.t(Dom_html.element), selector: string)
    : option((float, float)) => {
  let els = box##querySelectorAll(Js.string(selector));
  List.init(els##.length, ~f=i => Js.Opt.to_option(els##item(i)))
  |> List.filter_opt
  |> List.map(~f=right_and_bottom(~shift))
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
let displays_size =
    (~shift, box: Js.t(Dom_html.element)): option((float, float)) =>
  Option.map(
    code_editor(box),
    ~f=editor => {
      let rect = Util.AfterLayout.bounds(editor);
      let width_and_height = (~shift=_ => 0., selector) =>
        Option.value_map(
          extent(~shift, box, selector),
          ~default=(0., 0.),
          ~f=((right, bottom)) =>
          (
            right -. Js.to_float(rect##.left),
            bottom -. Js.to_float(rect##.top),
          )
        );
      let (width, height) = width_and_height(~shift, ".offside-wrapper");
      let (_, stripe_height) = width_and_height(".below-wrapper");
      let (stripe_width, _) =
        width_and_height(
          ".below-wrapper > .rich-drawer, .below-wrapper > .live-offside > *",
        );
      (Float.max(width, stripe_width), Float.max(height, stripe_height));
    },
  );

let displays_width_var = "--code-box-displays-width";
let displays_height_var = "--code-box-displays-height";

/* Whether a box holds a display, or room for one that has gone. */
let has_displays = (box: Js.t(Dom_html.element)): bool => {
  let holds = cls => Util.JsUtil.by_class(box, cls)##.length > 0;
  let has_room = name =>
    box##.style##getPropertyValue(Js.string(name))
    |> Js.to_string
    |> String.chop_suffix(~suffix="px")
    |> Option.bind(~f=float_of_string_opt)
    |> Option.exists(~f=px => !Float.equal(px, 0.));
  holds("offside-wrapper")
  || holds("below-wrapper")
  || has_room(displays_width_var)
  || has_room(displays_height_var);
};

/* Reserve room at the same time as the displays move. Leaving this
   until after the menu reads can change scrollLeft under an open menu. */
let measure = (~shift, box: Js.t(Dom_html.element)): Util.AfterLayout.write => {
  let displays = displays_size(~shift, box);
  () => {
    Option.iter(
      displays,
      ~f=((width, height)) => {
        set_box_var(box, displays_width_var, width);
        set_box_var(box, displays_height_var, height);
      },
    );
  };
};

let with_displays = () => {
  let boxes =
    Dom_html.document##getElementsByClassName(
      Js.string(Util.JsUtil.CodeScroll.class_name),
    );
  List.init(boxes##.length, ~f=i => Js.Opt.to_option(boxes##item(i)))
  |> List.filter_opt
  |> List.filter(~f=has_displays);
};

let fit_code_boxes = (~shift) => {
  let writes = List.map(with_displays(), ~f=measure(~shift));
  () => List.iter(writes, ~f=write => write());
};
