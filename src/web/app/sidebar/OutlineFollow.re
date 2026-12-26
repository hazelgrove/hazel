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

/* Focus is independent of the caret until a jump. Decide from the
   visible rows only. [position] is needed only by movement keys. */
let shortcut = (~closed, ~inside, ~marked, ~fallback) =>
  if (closed) {
    `Open;
  } else if (inside) {
    `Editor;
  } else {
    `Focus(Option.value_or_thunk(marked, ~default=fallback));
  };

type action =
  | Row(int)
  | Parent
  | Toggle
  | Jump
  | Editor
  | Stay
  | Unhandled;

let navigate = (~expanded, ~position, key) => {
  let move = step => {
    let (index, length) = position();
    let next = step(index, length);
    next < 0 || next >= length ? Stay : Row(next);
  };
  switch (key) {
  | "Home" => move((_, _) => 0)
  | "End" => move((_, n) => n - 1)
  | "ArrowUp" => move((i, _) => i - 1)
  | "ArrowDown" => move((i, _) => i + 1)
  | "ArrowRight" =>
    switch (expanded) {
    | Some(false) => Toggle
    | Some(true) => move((i, _) => i + 1)
    | None => Stay
    }
  | "ArrowLeft" => Option.value(expanded, ~default=false) ? Toggle : Parent
  | "Enter"
  | " " => Jump
  | "Escape" => Editor
  | _ => Unhandled
  };
};

/* Read focus when the command runs. A palette entry can run repeatedly
   without any intervening update to the page. */
let enter = (~show) =>
  Effect.join(
    Effect.of_thunk(() =>
      switch (JsUtil.get_elem_by_id_opt("outline-sidebar")) {
      | None => Effect.Ignore
      | Some(panel) =>
        switch (
          shortcut(
            ~closed=
              Js.to_bool(panel##.classList##contains(Js.string("closed"))),
            ~inside=Option.is_some(find("#outline-sidebar:focus-within")),
            ~marked=find(".outline-row[aria-current]"),
            ~fallback=() =>
            Option.value(find(".outline-row"), ~default=panel)
          )
        ) {
        | `Open =>
          /* Hold focus here until the newly marked row mounts. */
          Haz3lcore.FocusEffect.focus_no_scroll(panel);
          show;
        | `Editor =>
          JsUtil.focus_active_editor();
          Effect.Ignore;
        | `Focus(row) =>
          focus(row);
          Effect.Ignore;
        }
      }
    ),
  );

let row_prefix = "outline-";
let row_id = id => row_prefix ++ Id.to_string(id);
let id_of_row = row =>
  Option.bind(String.chop_prefix(row, ~prefix=row_prefix), ~f=Id.of_string);

/* The command registry dispatches the configured shortcut. A row menu
   can use this same entry point by giving its row focus before dispatch. */
let focused_row = () =>
  find(".outline-row:focus")
  |> Option.bind(~f=el => id_of_row(Js.to_string(el##.id)));

/* The tree only mounts visible rows. Query them when browsing instead
   of maintaining another ordered list on every edit. */
type row = {
  parent: option(Id.t),
  expanded: option(bool),
  toggle: unit => Effect.t(unit),
  jump: unit => Effect.t(unit),
};

let keydown = (row, evt) => {
  switch (Key.mk(KeyDown, evt), Js.Opt.to_option(evt##.currentTarget)) {
  | (
      { key: D(key), shift: Up, alt: Up, ctrl: Up, meta: Up, _ },
      Some(target),
    )
      when Option.is_some(row) || String.equal(key, "Escape") =>
    let rows =
      lazy(Dom_html.document##querySelectorAll(Js.string(".outline-row")));
    let position = () => {
      let rows = Lazy.force(rows);
      let rec index = i =>
        switch (Js.Opt.to_option(rows##item(i))) {
        | Some(row) when !phys_equal(row, target) => index(i + 1)
        | _ => i
        };
      (index(0), rows##.length);
    };
    let consume = action => {
      Dom.preventDefault(evt);
      Dom_html.stopPropagation(evt);
      action;
    };
    let expanded = Option.bind(row, ~f=r => r.expanded);
    switch (navigate(~position, ~expanded, key), row) {
    | (Editor, _) =>
      JsUtil.focus_active_editor();
      consume(Effect.Ignore);
    | (Unhandled, _)
    | (_, None) => Effect.Ignore
    | (Row(i), Some(_)) =>
      Js.Opt.iter(Lazy.force(rows)##item(i), node =>
        focus(Js.Unsafe.coerce(node))
      );
      consume(Effect.Ignore);
    | (Parent, Some({ parent, _ })) =>
      Option.iter(parent, ~f=id =>
        Option.iter(JsUtil.get_elem_by_id_opt(row_id(id)), ~f=focus)
      );
      consume(Effect.Ignore);
    | (Stay, Some(_)) => consume(Effect.Ignore)
    | (Toggle, Some({ toggle, _ })) => consume(toggle())
    | (Jump, Some({ jump, _ })) => consume(jump())
    };
  | _ => Effect.Ignore
  };
};

let escape = Attr.on_keydown_js_of_ocaml(keydown(None));
let keys = (~parent, ~expanded, ~toggle, ~jump) =>
  Attr.on_keydown_js_of_ocaml(
    keydown(
      Some({
        parent,
        expanded,
        toggle,
        jump,
      }),
    ),
  );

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
let after_edit = target =>
  AfterLayout.scroll(
    () => {
      /* The edit can be outside the editor's zoom. Follow its destination
         in the tree, falling back to the caret if it is folded away. */
      let row =
        Option.bind(target, ~f=id => JsUtil.get_elem_by_id_opt(row_id(id)));
      Option.iter(
        Option.first_some(row, find(".outline-row[aria-current]")),
        ~f=el => {
          Haz3lcore.FocusEffect.focus_no_scroll(el);
          JsUtil.scroll_vertically_into_view_ancestors(el);
        },
      );
    },
    (),
  );
