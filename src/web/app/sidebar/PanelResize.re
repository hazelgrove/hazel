open Virtual_dom.Vdom;
open Js_of_ocaml;
open Util;

type side =
  | Left
  | Right;

let px = width => Int.to_string(width) ++ "px";
let width_attr = width => Attr.create("style", "width: " ++ px(width));

let view = (~side, ~minimum, ~maximum, ~save, width) => {
  let (panel_id, name) =
    switch (side) {
    | Left => ("outline-sidebar", "Outline")
    | Right => ("side-bar", "Sidebar")
    };
  let clamp = n => min(maximum, max(minimum, n));
  /* In a narrow grid the panel can be smaller than its saved width.
     Read it once when grabbing the edge, never during the drag. */
  let current = () =>
    Option.value_map(
      JsUtil.get_elem_by_id_opt(panel_id), ~default=width, ~f=panel =>
      panel##.offsetWidth
    );
  let signed = x =>
    switch (side) {
    | Left => x
    | Right => - x
    };
  /* Keep the grab offset on the captured handle across redraws. */
  let grab = Js.string("data-grab-offset");
  let drag = (phase, evt) => {
    let p = Pointer.Event.mk(evt);
    let pointer = Pointer.Event.id_of(evt);
    switch (phase, Js.Opt.to_option(p.current_target)) {
    | (`Start, Some(handle)) when Poly.equal(p.button, Left) =>
      Dom.preventDefault(evt);
      let offset = current() - signed(p.loc.col);
      handle##setAttribute(grab, Js.string(Int.to_string(offset)));
      JsUtil.setPointerCapture(handle, pointer);
      Effect.Ignore;
    | (`Move | `End | `Cancel, Some(handle))
        when JsUtil.hasPointerCapture(handle, pointer) =>
      let panel = JsUtil.get_elem_by_id(panel_id);
      let w =
        if (Poly.equal(phase, `Cancel)) {
          width;
        } else {
          handle##getAttribute(grab)
          |> Js.Opt.to_option
          |> Option.value_map(~default=width, ~f=offset =>
               clamp(
                 Int.of_string(Js.to_string(offset)) + signed(p.loc.col),
               )
             );
        };
      panel##.style##.width := Js.string(px(w));
      if (Poly.equal(phase, `Move)) {
        Effect.Ignore;
      } else {
        handle##removeAttribute(grab);
        JsUtil.releasePointerCapture(handle, pointer);
        Poly.equal(phase, `End) ? save(w) : Effect.Ignore;
      };
    | _ => Effect.Ignore
    };
  };
  Node.div(
    ~attrs=[
      Attr.class_("resize-handle"),
      Attr.tabindex(0),
      Attr.title("Resize " ++ String.lowercase(name)),
      Attr.create("role", "separator"),
      Attr.create("aria-label", name ++ " width"),
      Attr.create("aria-controls", panel_id),
      Attr.create("aria-orientation", "vertical"),
      Attr.create("aria-valuemin", Int.to_string(min(minimum, maximum))),
      Attr.create("aria-valuemax", Int.to_string(maximum)),
      Attr.create("aria-valuenow", Int.to_string(clamp(width))),
      Attr.on_pointerdown_js_of_ocaml(drag(`Start)),
      Attr.on_pointermove_js_of_ocaml(drag(`Move)),
      Attr.on_pointerup_js_of_ocaml(drag(`End)),
      Attr.on_pointercancel_js_of_ocaml(drag(`Cancel)),
      Attr.on_keydown_js_of_ocaml(evt =>
        switch (Key.mk(KeyDown, evt)) {
        | {
            key: D(("ArrowLeft" | "ArrowRight") as key),
            alt: Up,
            meta: Up,
            ctrl: Up,
            shift: Up,
            _,
          } =>
          Dom.preventDefault(evt);
          Dom_html.stopPropagation(evt);
          let dx = String.equal(key, "ArrowRight") ? 16 : (-16);
          save(clamp(current() + signed(dx)));
        | _ => Effect.Ignore
        }
      ),
    ],
    [],
  );
};
