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
let watcher = AfterLayout.watcher(measure);
module Watch =
  Attr.Hooks.Make_js_of_ocaml({
    module Input = Input;
    module State = Unit;
    let init = (input, el) => {
      PhysMemo.set(inputs, el, input);
      AfterLayout.watch(watcher, el);
    };
    let on_mount = `Schedule_animation_frame((_, (), _) => ());
    let update = (~old_input: Input.t, ~new_input: Input.t, (), el) => {
      PhysMemo.set(inputs, el, new_input);
      if (!Float.equal(old_input.height, new_input.height)) {
        AfterLayout.schedule(() => measure([el]));
      };
    };
    let destroy = (_, (), el) => AfterLayout.unwatch(watcher, el);
  });
let view = (~globals: Globals.t, ~report, ~cls, node) =>
  Node.div(
    ~attrs=[
      Attr.class_(cls),
      Attr.create_hook(
        "drawer",
        Watch.create({
          height: globals.font_metrics.row_height,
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
