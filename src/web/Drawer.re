open Js_of_ocaml;
open Virtual_dom.Vdom;
open Util;

/* A drawer's owning cell receives its actual height. The same element
   may be patched to show a different sample between layout passes. */
module Input = {
  type t = {
    height: float,
    owner: Haz3lcore.CachedSyntax.owner,
    report: (Haz3lcore.CachedSyntax.owner, int) => Ui_effect.t(unit),
  };
  let sexp_of_t = _ => Sexplib.Sexp.Atom("drawer");
  let combine = (_, b) => b;
};
let inputs = PhysMemo.create();
let input = el => PhysMemo.find_or_add(inputs, el, ~compute=() => ref(None));
let measure = elements => {
  /* A font change reaches layout before the next render. Share the
     specimen read with the font watcher, in this same batch. */
  let (_, pitch) = JsUtil.font_metrics_from_specimen();
  let writes =
    List.filter_map(elements, ~f=(el: Js.t(Dom_html.element)) =>
      switch ((input(el))^) {
      | Some({ owner, height, report }: Input.t)
          when JsUtil.connected(el) && Float.(height > 0.) =>
        let h = Js.to_float(AfterLayout.bounds(el)##.height);
        /* At 133% zoom two rows can measure 2.00000002. Allow one
           hundredth of a CSS pixel, the precision of ScrollWidth,
           independent of font size. A whole extra pixel needs room. */
        let rows = max(1, Float.iround_up_exn((h -. 0.01) /. pitch));
        Some(
          () => Ui_effect.Expert.handle(~on_exn=raise, report(owner, rows)),
        );
      | _ => None
      }
    );
  () => List.iter(writes, ~f=write => write());
};
let watcher = AfterLayout.watcher(Place, measure);
let watch = (~height, ~owner, ~report, el) => {
  /* A new opening gets its own measurement. Even if the pixels stay the same, observe the box afresh.
     A simultaneous size change then gives just one report, and unmount
     cancels it along with any other pending resize. */
  switch ((input(el))^) {
  | Some(old)
      when
        !Float.equal(old.height, height)
        || !Haz3lcore.CachedSyntax.equal_owner(old.owner, owner) =>
    AfterLayout.unwatch(watcher, el)
  | _ => ()
  };
  input(el) :=
    Some(
      Input.{
        height,
        owner,
        report,
      },
    );
  AfterLayout.watch(watcher, el);
};
let unwatch = el => {
  input(el) := None;
  AfterLayout.unwatch(watcher, el);
};
let follow_last_step = (owner, ()) =>
  Dom_html.document##querySelectorAll(
    Js.string(":is(.steps-drawer, .proof-drawer) > .drawer-height"),
  )
  |> Dom.list_of_nodeList
  |> List.find(~f=el =>
       Option.exists((input(el))^, ~f=i =>
         Haz3lcore.CachedSyntax.equal_owner(owner, i.owner)
       )
     )
  |> Option.bind(~f=el =>
       Js.Opt.to_option(
         el##closest(Js.string(":is(.steps-drawer, .proof-drawer)")),
       )
     )
  |> Option.iter(~f=drawer => {
       let steps = drawer##querySelectorAll(Js.string(".step-display"));
       Js.Opt.to_option(steps##item(steps##.length - 1))
       |> Option.iter(~f=el =>
            Js.Unsafe.coerce(el)##scrollIntoView(
              [%js { val block = Js.string("nearest") }],
            )
          );
     });
module Watch =
  Attr.Hooks.Make_js_of_ocaml({
    module Input = Input;
    module State = Unit;
    let init = ({ height, owner, report }: Input.t, el) =>
      watch(~height, ~owner, ~report, el);
    let on_mount = `Schedule_animation_frame((_, (), _) => ());
    let update = (~old_input as _, ~new_input, (), el) =>
      init(new_input, el);
    let destroy = (_, (), el) => unwatch(el);
  });
let view = (~globals: Globals.t, ~owner, ~report, ~cls, node) => {
  let ruler =
    Node.div(
      ~attrs=[
        Attr.class_("drawer-height"),
        Attr.create_hook(
          "drawer",
          Watch.create({
            height: globals.live.font_metrics.row_height,
            owner,
            report,
          }),
        ),
      ],
      [],
    );
  Node.div(
    ~attrs=[
      Attr.class_(cls),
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
    [node, ruler],
  );
};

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
