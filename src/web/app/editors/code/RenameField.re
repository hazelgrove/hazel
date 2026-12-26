open Js_of_ocaml;
open Virtual_dom.Vdom;
open Haz3lcore;
open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  site: option(Id.t),
  row: option(Id.t),
  ids: list(Id.t),
  name: string,
  error: option(string),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type action =
  | Open(option(Util.Id.t))
  | Submit(t, string)
  | Cancel;

let start = (row, editor: Editor.t, statics: CachedStatics.t) => {
  let row =
    switch (row) {
    | Some(_) => row
    | None => OutlineFollow.focused_row()
    };
  switch (Rename.target(~id=?row, statics.info_map, editor.state.zipper)) {
  | Error(error) => {
      site: None,
      row,
      ids: [],
      name: "",
      error: Some(error),
    }
  | Ok({ site, ids, name }) => {
      site: Some(site),
      row,
      ids: Id.Set.to_list(ids),
      name,
      error: None,
    }
  };
};

/* The draft is the input's own. In particular neither a keystroke nor a
   refused edit writes to the program or replaces the user selection. */
module Mount =
  Attr.Hooks.Make_js_of_ocaml({
    module State = Unit;
    module Input = {
      [@deriving sexp]
      type t = option(Id.t);
      let combine = (_, b) => b;
    };
    let init = (_, _) => ();
    let position = (row, box: Js.t(Dom_html.element)) => {
      let anchor =
        Option.bind(row, ~f=id =>
          JsUtil.get_elem_by_id_opt(OutlineFollow.row_id(id))
          |> Option.bind(~f=el =>
               Js.Opt.to_option(
                 el##querySelector(Js.string(".outline-name")),
               )
             )
        )
        |> Option.value(
             ~default=
               Js.Unsafe.coerce(
                 Option.value_exn(Js.Opt.to_option(box##.parentNode)),
               ),
           );
      let rect = anchor##getBoundingClientRect;
      let clamp = (x, limit, size) => max(4, min(x, limit - size - 4));
      let px = n => Js.string(Int.to_string(n) ++ "px");
      box##.style##.left :=
        px(
          clamp(
            int_of_float(Js.to_float(rect##.left)) - 3,
            Dom_html.window##.innerWidth,
            box##.offsetWidth,
          ),
        );
      box##.style##.top :=
        px(
          clamp(
            int_of_float(Js.to_float(rect##.top)) - 3,
            Dom_html.window##.innerHeight,
            box##.offsetHeight,
          ),
        );
    };
    let on_mount =
      `Schedule_immediately_after_this_dom_patch_completes(
        (row, (), box) => {
          position(row, box);
          Js.Opt.iter(
            box##querySelector(Js.string("input")),
            el => {
              FocusEffect.focus_no_scroll(el);
              let _ = Js.Unsafe.meth_call(el, "select", [||]);
              ();
            },
          );
        },
      );
    let update = (~old_input as _, ~new_input, (), box) =>
      position(new_input, box);
    let destroy = (row, (), _) =>
      switch (
        Option.bind(row, ~f=id =>
          JsUtil.get_elem_by_id_opt(OutlineFollow.row_id(id))
        )
      ) {
      | Some(el) => FocusEffect.focus_no_scroll(el)
      | None => FocusEffect.schedule_cell()
      };
  });

let view = (~inject, ~font_metrics, editor: Editor.t, field) => {
  let measured = editor.syntax.measured;
  let point = Zipper.Caret.point(measured, editor.state.zipper);
  let location =
    Option.bind(field.site, ~f=id => Measured.find_by_id(id, measured))
    |> Option.value(
         ~default=
           Measured.{
             origin: point,
             last: point,
           },
       );
  let key = evt => {
    Dom_html.stopPropagation(evt);
    let send = a => {
      Dom.preventDefault(evt);
      inject(a);
    };
    switch (Key.mk(KeyDown, evt).key) {
    | D("Escape") => send(Cancel)
    | D("Enter") =>
      let el: Js.t(Dom_html.inputElement) =
        Js.Unsafe.coerce(
          Option.value_exn(Js.Opt.to_option(evt##.currentTarget)),
        );
      /* Drop the transient field before the historic action snapshots
         this page. Both updates render together, so a refusal keeps focus. */
      let value = Js.to_string(el##.value);
      Effect.Many([send(Cancel), inject(Submit(field, value))]);
    /* Text editing belongs to the native input. */
    | _ => Effect.Ignore
    };
  };
  Node.div(
    ~key="rename-anchor",
    ~attrs=[DecUtil.abs_style(~font_metrics, location)],
    [
      Node.div(
        ~attrs=[
          Attr.classes([
            "rename-field",
            Option.is_some(field.row) ? "in-outline" : "in-code",
          ]),
          Attr.create_hook("rename-position", Mount.create(field.row)),
          Attr.on_pointerdown_js_of_ocaml(evt => {
            Dom_html.stopPropagation(evt);
            Effect.Ignore;
          }),
          Attr.on_click_js_of_ocaml(evt => {
            Dom_html.stopPropagation(evt);
            Effect.Ignore;
          }),
        ],
        [
          Node.input(
            ~attrs=[
              Attr.create("aria-label", "Rename Symbol"),
              Attr.create("spellcheck", "false"),
              Attr.create("autocomplete", "off"),
              Attr.placeholder("Rename Symbol"),
              Attr.create("value", field.name),
              Attr.create("aria-describedby", "rename-reason"),
              Option.is_none(field.site)
                ? Attr.create("readonly", "") : Attr.empty,
              Attr.on_keydown_js_of_ocaml(key),
              Attr.on_blur_js_of_ocaml(_ => inject(Cancel)),
            ],
            (),
          ),
          Node.div(
            ~attrs=[Attr.id("rename-reason"), Attr.create("role", "alert")],
            Option.value_map(field.error, ~default=[], ~f=e =>
              [Node.text(e)]
            ),
          ),
        ],
      ),
    ],
  );
};
