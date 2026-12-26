/* Read the target once the browser has laid out this frame, before the
   paint that moves the caret. Bursts and first reveals use the same path.
   Read the available height and closest scroller each time. A panel can
   change either of them without a window resize. */

open Js_of_ocaml;

/* During a glide the caret's rect is between rows. DecUtil.position puts
   the destination, in pixels relative to the code container, on the caret
   itself. Its inline position and size are unaffected by the transform. */
let reveal_caret =
    (caret: Js.t(Dom_html.element), code: Js.t(Dom_html.element)) => {
  let origin = code##getBoundingClientRect;
  let style = caret##.style;
  let span = (start, offset, size) => {
    let first = Js.to_float(start) +. Js.to_float(Js.parseFloat(offset));
    (first, first +. Js.to_float(Js.parseFloat(size)));
  };
  Option.iter(JsUtil.CodeScroll.containing(caret), ~f=scroller =>
    JsUtil.CodeScroll.scroll_by(
      scroller,
      JsUtil.reveal_delta(
        ~viewport=JsUtil.CodeScroll.visible_x(scroller),
        ~element=span(origin##.left, style##.left, style##.width),
      ),
    )
  );
  Option.iter(
    JsUtil.find_scroll_container(caret),
    ~f=container => {
      let bounds = container##getBoundingClientRect;
      JsUtil.adjust_scroll(
        container,
        JsUtil.reveal_delta(
          ~viewport=(
            Js.to_float(bounds##.top),
            Js.to_float(bounds##.bottom),
          ),
          ~element=span(origin##.top, style##.top, style##.height),
        ),
      );
    },
  );
};

let reveal =
  AfterLayout.scroll(() => {
    let caret =
      switch (JsUtil.get_elem_in_selected_cell("caret")) {
      | Some(_) as el => el
      | None => JsUtil.get_elem_by_id_opt("caret")
      };
    Option.iter(caret, ~f=caret =>
      Option.iter(
        JsUtil.find_ancestor_with_class(caret, "code-container"),
        ~f=reveal_caret(caret),
      )
    );
  });
