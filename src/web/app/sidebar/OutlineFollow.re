open Virtual_dom.Vdom;

/* Only the row newly holding the caret mounts this hook. In particular,
   editing within it must not fight someone scrolling through the list. */
module Reveal =
  Attr.Hooks.Make_js_of_ocaml({
    module State = Unit;
    module Input = {
      type t = unit;
      let sexp_of_t = Sexplib0.Sexp_conv.sexp_of_unit;
      let combine = ((), ()) => ();
    };
    let init = ((), _) => ();
    let on_mount =
      `Schedule_animation_frame(
        ((), (), el) =>
          Util.JsUtil.scroll_vertically_into_view_ancestors(el),
      );
    let update = (~old_input as (), ~new_input as (), (), _) => ();
    let destroy = ((), (), _) => ();
  });
let reveal = Attr.create_hook("follow-outline", Reveal.create());
