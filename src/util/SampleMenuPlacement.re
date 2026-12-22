open Js_of_ocaml;

/* Viewport-aware placement for the probe sample menu
 * (ProbeProj.sample_context_menu). Inline, the menu hangs from its sample's
 * bottom-left (`.live-offside .sample-context-menu`, position:absolute).
 * After each render, measure each shown menu and flip it above its sample,
 * and/or right-align it to its sample, when it doesn't fit below or to the
 * right within #main (Menu.space_from, Menu.fit_direction), naming the side
 * with the editor menu's open-* classes. Drawer-mode menus are
 * position:fixed and flip in FloatingElement (data-float-flip). */

/* The menu's inset from its sample's left edge (`left: 3px`). */
let inset = 3.0;

let place = (menu: Js.t(Dom_html.element)): unit =>
  switch (JsUtil.find_ancestor_with_class(menu, "sample")) {
  | None => ()
  | Some(sample) =>
    let rect = sample##getBoundingClientRect;
    let dir =
      Menu.fit_direction(
        ~menu_height=float_of_int(menu##.offsetHeight),
        ~menu_width=float_of_int(menu##.offsetWidth) +. inset,
        Menu.space_from(
          ~anchor_top=Js.to_float(rect##.top),
          ~anchor_bot=Js.to_float(rect##.bottom),
          ~anchor_left=Js.to_float(rect##.left),
          ~anchor_right=Js.to_float(rect##.right),
        ),
      );
    Menu.set_open_class(menu, Some(dir));
  };

let place_if_shown = (menu: Js.t(Dom_html.element)): unit =>
  /* Shown: open (dropdown-active) or the sticky ('/') focal sample's */
  if (menu##getClientRects##.length > 0) {
    place(menu);
  };

/* ProbeProj only renders `.sample-context-menu` while `open_id` is Some or
 * `sticky` ('/') is on. Skip DOM work on idle frames, look up a single open
 * menu by id, and scan with querySelectorAll only in sticky mode. */
let update_all = (~open_id: option(string), ~sticky: bool): unit =>
  if (sticky) {
    let menus =
      Dom_html.document##querySelectorAll(
        Js.string(".sample-context-menu:not(.floating-fixed)"),
      );
    for (i in 0 to menus##.length - 1) {
      switch (menus##item(i) |> Js.Opt.to_option) {
      | Some(menu) => place_if_shown(Js.Unsafe.coerce(menu))
      | None => ()
      };
    };
  } else {
    switch (open_id) {
    | None => ()
    | Some(id) =>
      switch (JsUtil.get_elem_by_id_opt(id)) {
      | Some(menu)
          when
            !
              Js.to_bool(
                menu##.classList##contains(Js.string("floating-fixed")),
              ) =>
        place_if_shown(menu)
      | _ => ()
      }
    };
  };
