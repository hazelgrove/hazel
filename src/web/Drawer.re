open Js_of_ocaml;
open Virtual_dom.Vdom;
open Util;

/* A drawer's owning cell receives its actual height. The same element
   may be patched to show a different sample between layout passes. */
module Input = {
  type t = {
    height: float,
    report: int => Ui_effect.t(unit),
  };
  let sexp_of_t = _ => Sexplib.Sexp.Atom("drawer");
  let combine = (_, b) => b;
};
let inputs = PhysMemo.create();
let measure = elements => {
  let writes =
    List.filter_map(elements, ~f=(el: Js.t(Dom_html.element)) =>
      switch (PhysMemo.find(inputs, el)) {
      | Some({ height, report }: Input.t)
          when JsUtil.connected(el) && Float.(height > 0.) =>
        let h = Js.to_float(el##getBoundingClientRect##.height);
        let rows = max(1, Float.iround_up_exn(h /. height -. 0.05));
        Some(() => Ui_effect.Expert.handle(~on_exn=raise, report(rows)));
      | _ => None
      }
    );
  () => List.iter(writes, ~f=write => write());
};
let watcher = AfterLayout.watcher(Place, measure);
let watch = (~height, ~report, el) => {
  PhysMemo.set(
    inputs,
    el,
    Input.{
      height,
      report,
    },
  );
  AfterLayout.watch(watcher, el);
};
let unwatch = el => AfterLayout.unwatch(watcher, el);
module Watch =
  Attr.Hooks.Make_js_of_ocaml({
    module Input = Input;
    module State = Unit;
    let init = ({ height, report }: Input.t, el) =>
      watch(~height, ~report, el);
    let on_mount = `Schedule_animation_frame((_, (), _) => ());
    let update = (~old_input: Input.t, ~new_input: Input.t, (), el) => {
      PhysMemo.set(inputs, el, new_input);
      if (!Float.equal(old_input.height, new_input.height)) {
        AfterLayout.prepare(Place, () => measure([el]), ());
      };
    };
    let destroy = (_, (), el) => unwatch(el);
  });
let view = (~globals: Globals.t, ~report, ~cls, node) =>
  Node.div(
    ~attrs=[
      Attr.class_(cls),
      Attr.create_hook(
        "drawer",
        Watch.create({
          height: globals.live.font_metrics.row_height,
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
