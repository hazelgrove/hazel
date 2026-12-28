open Js_of_ocaml;
open Virtual_dom.Vdom;
open Haz3lcore;
open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  site: option(Id.t),
  row: option(Id.t),
  highlights: list((Id.t, option(Language.Sort.t))),
  name: string,
  error: option(string),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type action =
  | Open(option(Util.Id.t))
  | Submit(t, string)
  | Cancel;

let start =
    (
      ~settings=Language.CoreSettings.on,
      row,
      editor: Editor.t,
      statics: CachedStatics.t,
    ) => {
  /* A row may not even be near the caret. F2, like Rename.go on Enter,
     needs the complete signature links for this very zipper. Do not put
     this command's local map in the slide or in its history. */
  let source =
    switch (statics.relations) {
    | None => PageStatics.of_cache(statics)
    | Some(_) =>
      PageStatics.local(
        CompositionGo.Public.mk_statics_with(
          ~root=editor.root,
          {
            ...settings,
            Language.CoreSettings.statics: true,
          },
          editor.state.zipper,
        ),
      )
    };
  let row =
    switch (row) {
    | Some(_) => row
    | None => OutlineFollow.focused_row()
    };
  switch (Rename.target(~id=?row, source, editor.state.zipper)) {
  | Error(error) => {
      site: None,
      row,
      highlights: [],
      name: "",
      error: Some(error),
    }
  | Ok({ site, ids, name }) => {
      site: Some(site),
      row,
      highlights:
        List.map(Id.Set.to_list(ids), ~f=id =>
          (id, PageStatics.display_sort(source, id))
        ),
      name,
      error: None,
    }
  };
};

/* The draft is the input's own. In particular neither a keystroke nor a
   refused edit writes to the program or replaces the user selection. */
module Mount =
  Attr.Hooks.Make_js_of_ocaml({
    module State = {
      type t = ref(unit => unit);
    };
    module Input = {
      [@deriving sexp]
      type t = option(Id.t);
      let combine = (_, b) => b;
    };
    let init = (_, _) => ref(() => ());
    /* A use can be far from the declaration. Bring the anchor into view
       before the first placement and return to the same place on close. */
    let reveal = anchor => {
      let rec offsets = el =>
        switch (JsUtil.find_scroll_container(el)) {
        | None => []
        | Some(parent) => [
            (parent, parent##.scrollTop),
            ...offsets(parent),
          ]
        };
      let saved = offsets(anchor);
      let sideways =
        JsUtil.CodeScroll.containing(anchor)
        |> Option.map(~f=box => {
             let left = box##.scrollLeft;
             let rect = anchor##getBoundingClientRect;
             JsUtil.CodeScroll.scroll_by(
               box,
               JsUtil.reveal_delta(
                 ~viewport=JsUtil.CodeScroll.visible_x(box),
                 ~element=(
                   Js.to_float(rect##.left),
                   Js.to_float(rect##.right),
                 ),
               ),
             );
             (box, left);
           });
      JsUtil.scroll_vertically_into_view_ancestors(anchor);
      () => {
        Option.iter(sideways, ~f=((box, left)) => box##.scrollLeft := left);
        List.iter(saved, ~f=((parent, top)) => parent##.scrollTop := top);
      };
    };
    let on_mount =
      `Schedule_immediately_after_this_dom_patch_completes(
        (row, restore, box) => {
          if (Option.is_none(row)) {
            Option.iter(
              JsUtil.find_ancestor_with_class(box, "rename-anchor"), ~f=anchor =>
              restore := reveal(anchor)
            );
          };
          FloatingElement.update_all();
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
    let update = (~old_input as _, ~new_input as _, _, _) =>
      FloatingElement.update_all();
    let destroy = (row, restore, box) => {
      restore^();
      /* Only restore focus when focus stayed in the rename popup (e.g.
         Escape/Enter). Clicking elsewhere already moved focus via blur. */
      let still_here =
        switch (Js.Opt.to_option(Dom_html.document##.activeElement)) {
        | None => true
        | Some(el) =>
          Js.to_bool(box##contains((el :> Js.t(Dom.node))))
          || String.Caseless.equal(Js.to_string(el##.tagName), "BODY")
        };
      if (still_here) {
        switch (
          Option.bind(row, ~f=id =>
            JsUtil.get_elem_by_id_opt(OutlineFollow.row_id(id))
          )
        ) {
        | Some(el) => FocusEffect.focus_no_scroll(el)
        | None => FocusEffect.schedule_cell()
        };
      };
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
      send(Submit(field, Js.to_string(el##.value)));
    /* Text editing belongs to the native input. */
    | _ => Effect.Ignore
    };
  };
  let anchor_key =
    "rename-"
    ++ Option.value_map(field.site, ~default="none", ~f=Id.to_string)
    ++ "-"
    ++ Option.value_map(field.row, ~default="code", ~f=Id.to_string);
  Node.div(
    ~key=anchor_key,
    ~attrs=[
      Attr.class_("rename-anchor"),
      DecUtil.abs_style(~font_metrics, location),
    ],
    [
      Node.div(
        ~attrs=[
          Attr.classes([
            "rename-field",
            "floating-fixed",
            Option.is_some(field.row) ? "in-outline" : "in-code",
          ]),
          Attr.create(
            "data-float-anchor-class",
            Option.is_some(field.row) ? "outline-name" : "rename-anchor",
          ),
          Option.value_map(field.row, ~default=Attr.empty, ~f=id =>
            Attr.create("data-float-anchor-id", OutlineFollow.row_id(id))
          ),
          Attr.create("data-float-anchor-edge", "top"),
          Attr.create("data-float-local-top", "-3"),
          Attr.create("data-float-local-left", "-3"),
          Attr.create("data-float-flip", "true"),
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
              Attr.create("aria-label", "Rename definition"),
              Attr.create("spellcheck", "false"),
              Attr.create("autocomplete", "off"),
              Attr.placeholder("Rename definition"),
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
