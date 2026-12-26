open Virtual_dom.Vdom;
open Util;
open Js_of_ocaml;

let find = selector =>
  Js.Opt.to_option(Dom_html.document##querySelector(Js.string(selector)));

/* Like CaretReveal, scroll after layout and before any measurements.
   Look up the current target then: several keys can arrive in one frame,
   and the slide that requested a reveal may already be gone. */
let scroll =
  AfterLayout.scroll(() => {
    let target =
      switch (find(".outline-row:focus")) {
      | Some(_) as focused => focused
      | None => find(".outline-row[aria-current]")
      };
    Option.iter(target, ~f=JsUtil.scroll_vertically_into_view_ancestors);
  });

let focus = el => {
  Haz3lcore.FocusEffect.focus_no_scroll(el);
  scroll();
};

/* The browser owns the keyboard cursor. The caret stays put while
   browsing the tree and only moves on Enter or a click. */
let enter = (~show) =>
  switch (JsUtil.get_elem_by_id_opt("outline-sidebar")) {
  | None => None
  | Some(panel) =>
    if (Js.to_bool(panel##.classList##contains(Js.string("closed")))) {
      /* Hold focus here until the marked row mounts. The button may
         still have focus from closing the panel with the mouse. */
      Haz3lcore.FocusEffect.focus_no_scroll(panel);
      Some(show);
    } else if (Option.is_some(find("#outline-sidebar:focus-within"))) {
      JsUtil.focus_active_editor();
      Some(Effect.Ignore);
    } else {
      switch (find(".outline-row[aria-current]")) {
      | Some(row) => focus(row)
      | None => focus(Option.value(find(".outline-row"), ~default=panel))
      };
      Some(Effect.Ignore);
    }
  };

let escape =
  Attr.on_keydown_js_of_ocaml(evt => {
    if (Poly.equal(Key.mk(KeyDown, evt).key, Key.D("Escape"))) {
      Dom.preventDefault(evt);
      Dom_html.stopPropagation(evt);
      JsUtil.focus_active_editor();
    };
    Effect.Ignore;
  });

let row_prefix = "outline-";
let row_id = id => row_prefix ++ Id.to_string(id);
let id_of_row = row =>
  Option.bind(String.chop_prefix(row, ~prefix=row_prefix), ~f=Id.of_string);

/* The tree only mounts visible rows. Query them when browsing instead
   of maintaining another ordered list on every edit. */
let keys = (~parent, ~expanded, ~toggle, ~jump) =>
  Attr.on_keydown_js_of_ocaml(evt => {
    let move = el => {
      Js.Opt.iter(el, node => focus(Js.Unsafe.coerce(node)));
      Effect.Ignore;
    };
    let handle = (key, target: Js.t(Dom_html.element)) => {
      let step = key => {
        let rows =
          Dom_html.document##querySelectorAll(Js.string(".outline-row"));
        let rec index = i =>
          switch (Js.Opt.to_option(rows##item(i))) {
          | Some(row) when !phys_equal(row, target) => index(i + 1)
          | _ => i
          };
        let i =
          switch (key) {
          | "Home" => 0
          | "End" => rows##.length - 1
          | "ArrowUp" => index(0) - 1
          | _ => index(0) + 1
          };
        move(rows##item(i));
      };
      switch (key) {
      | "ArrowUp"
      | "ArrowDown"
      | "Home"
      | "End" => Some(step(key))
      | "ArrowRight" =>
        Some(
          switch (expanded) {
          | Some(false) => toggle()
          | Some(true) => step(key)
          | None => Effect.Ignore
          },
        )
      | "ArrowLeft" =>
        Some(
          switch (expanded) {
          | Some(true) => toggle()
          | _ =>
            Option.iter(parent, ~f=id =>
              Option.iter(JsUtil.get_elem_by_id_opt(row_id(id)), ~f=focus)
            );
            Effect.Ignore;
          },
        )
      | "Enter"
      | " " => Some(jump())
      | _ => None
      };
    };
    switch (Key.mk(KeyDown, evt), Js.Opt.to_option(evt##.currentTarget)) {
    | ({ key: D(key), shift: Up, alt: Up, ctrl: Up, meta: Up, _ }, Some(el)) =>
      switch (handle(key, el)) {
      | Some(action) =>
        Dom.preventDefault(evt);
        Dom_html.stopPropagation(evt);
        action;
      | None => Effect.Ignore
      }
    | _ => Effect.Ignore
    };
  });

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
      `Schedule_immediately_after_this_dom_patch_completes(
        ((), (), el) =>
          if (Option.is_some(find("#outline-sidebar:focus"))) {
            focus(el);
          } else {
            scroll();
          },
      );
    let update = (~old_input as (), ~new_input as (), (), _) => ();
    let destroy = ((), (), _) => ();
  });
let reveal = Attr.create_hook("follow-outline", Reveal.create());
/* A permutation can leave the same row current. Its mount hook will
   not run again, and a browser can drop focus when moving the node. */
let after_edit =
  AfterLayout.scroll(() =>
    Option.iter(
      find(".outline-row[aria-current]"),
      ~f=el => {
        Haz3lcore.FocusEffect.focus_no_scroll(el);
        JsUtil.scroll_vertically_into_view_ancestors(el);
      },
    )
  );
