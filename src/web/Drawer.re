open Js_of_ocaml;
open Virtual_dom.Vdom;
open Util;

/* A drawer's owning cell receives its actual height. The same element
   may be patched to show a different sample between layout passes. */
module Input = {
  type t = {
    height: float,
    content: Haz3lcore.CachedSyntax.content,
    report: (Haz3lcore.CachedSyntax.content, int) => Ui_effect.t(unit),
  };
  let sexp_of_t = _ => Sexplib.Sexp.Atom("drawer");
  let combine = (_, b) => b;
};
let inputs = PhysMemo.create();
let input = el => PhysMemo.find_or_add(inputs, el, ~compute=() => ref(None));
let measure = elements => {
  let writes =
    List.filter_map(elements, ~f=(el: Js.t(Dom_html.element)) =>
      switch ((input(el))^) {
      | Some({ content, height, report }: Input.t)
          when JsUtil.connected(el) && Float.(height > 0.) =>
        let h = Js.to_float(AfterLayout.bounds(el)##.height);
        let rows = max(1, Float.iround_up_exn(h /. height -. 0.05));
        Some(
          () =>
            Ui_effect.Expert.handle(~on_exn=raise, report(content, rows)),
        );
      | _ => None
      }
    );
  () => List.iter(writes, ~f=write => write());
};
let watcher = AfterLayout.watcher(Place, measure);
let watch = (~height, ~content, ~report, el) => {
  /* CachedSyntax.live_drawers discards a measurement when its content
     changes. Even if the pixels stay the same, observe the box afresh.
     A simultaneous size change then gives just one report, and unmount
     cancels it along with any other pending resize. */
  switch ((input(el))^) {
  | Some(old)
      when
        !Float.equal(old.height, height) || !Poly.equal(old.content, content) =>
    AfterLayout.unwatch(watcher, el)
  | _ => ()
  };
  input(el) :=
    Some(
      Input.{
        height,
        content,
        report,
      },
    );
  AfterLayout.watch(watcher, el);
};
let unwatch = el => {
  input(el) := None;
  AfterLayout.unwatch(watcher, el);
};
module Watch =
  Attr.Hooks.Make_js_of_ocaml({
    module Input = Input;
    module State = Unit;
    let init = ({ height, content, report }: Input.t, el) =>
      watch(~height, ~content, ~report, el);
    let on_mount = `Schedule_animation_frame((_, (), _) => ());
    let update = (~old_input as _, ~new_input, (), el) =>
      init(new_input, el);
    let destroy = (_, (), el) => unwatch(el);
  });
let view = (~globals: Globals.t, ~content, ~report, ~cls, node) =>
  Node.div(
    ~attrs=[
      Attr.class_(cls),
      Attr.create_hook(
        "drawer",
        Watch.create({
          height: globals.live.font_metrics.row_height,
          content,
          report,
        }),
      ),
      Attr.on_pointerdown(e => {
        e##stopPropagation;
        Effect.Ignore;
      }),
      Attr.on_mousedown(e => {
        e##stopPropagation;
        Effect.Ignore;
      }),
      Attr.on_click(e => {
        e##stopPropagation;
        Effect.Ignore;
      }),
    ],
    [node],
  );

/* a stepping drawer's title bar: what it steps, then its controls, undo
   first (a proof drawer's too) */
let bar = (~classes=[], ~label, ~name, ~title=?, ~status=[], ~undo, controls) => {
  Virtual_dom.Vdom.(
    Node.div(
      ~attrs=[Attr.classes(classes @ ["steps-bar"])],
      [
        WebUtil.div_c(
          "steps-bar-name",
          [
            WebUtil.span_c("steps-bar-label", [Node.text(label)]),
            Node.span(
              ~attrs=[
                Attr.classes(["steps-bar-expr"]),
                ...Option.to_list(Option.map(title, ~f=Attr.title)),
              ],
              [Node.text(name)],
            ),
          ],
        ),
        ...status,
      ]
      @ [
        WebUtil.div_c(
          "steps-bar-controls",
          [
            Widgets.button_d(
              ~tooltip="Step back",
              Icons.undo,
              Option.value(undo, ~default=Ui_effect.Ignore),
              ~disabled=Option.is_none(undo),
            ),
            ...controls,
          ],
        ),
      ],
    )
  );
};
