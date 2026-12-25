open Alcotest;
open Haz3lcore;
open Language;
module H = Virtual_dom_test_helpers.Node_helpers;

/* #2520: a rich view (table) replacing the drawer's sample chips must
   still open the sample context menu — with `Hide table` — on
   right-click, instead of letting it fall through to the editor menu. */

let code = {|^^probe([(a=1, b="x"), (a=2, b="y"), (a=3, b="z"),
  (a=4, b="w"), (a=5, b="v"), (a=6, b="u")])|};

/* The probe's statics and its one sample, from a real evaluation. */
let probe_sample = (): (Statics.Info.t, Sample.t) => {
  let (_term, elaborated, info_map, targets) =
    Test_Evaluator_Prelude.parse_with_probes(code);
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=EvalInfo.of_targets(targets),
      ~env=Builtins.env_init,
      elaborated,
    );
  switch (Id.Map.to_alist(EvaluatorState.get_probes(state))) {
  | [(id, [sample])] =>
    switch (Statics.Map.lookup(id, info_map)) {
    | Some(statics) => (statics, sample)
    | None => fail("no statics for the probe")
    }
  | _ => fail("expected one probe with one sample")
  };
};

/* Records `a` when the effect runs (not when it is built), so the
   recorded order is the order the actions are dispatched in. */
let record = (log, a) =>
  Ui_effect.of_sync_fun(() => log := [a, ...log^], ());

/* A drawer whose table view is active, recording the actions it asks for. */
let mk_ctx = (~locals, ~parents): ProbeProj.probe_ctx => {
  let (statics, sample) = probe_sample();
  let dynamics: Dynamics.Info.t = {
    samples: [sample],
    sample_focus: Sample.Focus.init,
    pinned_interval: None,
  };
  let info: ProjectorBase.info = {
    id: Id.mk(),
    syntax: [],
    statics: Some(statics),
    dynamics: Some(dynamics),
    elaborated: None,
    utility: ProjectorInfo.utility,
  };
  {
    id: info.id,
    ap_id: None,
    statics,
    settings: ProbeProj.Settings.s^,
    dynamics,
    utility: info.utility,
    parent: record(parents),
    local: record(locals),
    sort: Exp,
    active_renderer_id: Some("table"),
    auto_rich_ready: false,
    rich_model: None,
    auto_rich_on: false,
    auto_unbounded: false,
    editor_active: true,
    p_info: info,
  };
};

let view_seg = (~text_only as _, _) => Virtual_dom.Vdom.Node.none;

let rich_view = (ctx: ProbeProj.probe_ctx) =>
  ProbeProj.rich_sample_view(
    ctx,
    view_seg,
    List.hd_exn(ctx.dynamics.samples),
    Virtual_dom.Vdom.Node.div([Virtual_dom.Vdom.Node.text("table")]),
  )
  |> H.unsafe_convert_exn;

let run: Ui_effect.t(unit) => unit = Ui_effect.Expert.handle(~on_exn=raise);

let menu_of = (ctx: ProbeProj.probe_ctx) =>
  ProbeProj.sample_menu(ctx.id, List.hd_exn(ctx.dynamics.samples));

let with_menu_closed = (ctx: ProbeProj.probe_ctx, f) => {
  let menu = menu_of(ctx);
  run(Util.OpenMenu.close(menu));
  Exn.protect(~finally=() => run(Util.OpenMenu.close(menu)), ~f);
};

let fake_target =
  Js_of_ocaml.Js.Unsafe.(
    obj([|
      (
        "getBoundingClientRect",
        inject(
          Js_of_ocaml.Js.wrap_callback(() =>
            obj([|("left", inject(100.)), ("top", inject(50.))|])
          ),
        ),
      ),
    |])
  );

let pointerdown = (~button, ~alt=false, ~ctrl=false, node) =>
  H.trigger(
    node,
    ~event_name="onpointerdown",
    ~extra_fields=
      Js_of_ocaml.Js.Unsafe.[
        ("button", inject(button)),
        ("altKey", inject(Js_of_ocaml.Js.bool(alt))),
        ("ctrlKey", inject(Js_of_ocaml.Js.bool(ctrl))),
        ("metaKey", inject(Js_of_ocaml.Js._false)),
        ("clientX", inject(130)),
        ("clientY", inject(70)),
        ("currentTarget", inject(fake_target)),
        ("stopPropagation", inject(Js_of_ocaml.Js.wrap_callback(() => ()))),
        ("preventDefault", inject(Js_of_ocaml.Js.wrap_callback(() => ()))),
      ],
  );

let right_click = (~ctrl=false, node) => pointerdown(~button=2, ~ctrl, node);

let tests = (
  "ProbeDrawerMenu",
  [
    test_case(
      "Right-click on a rich drawer opens its sample's menu",
      `Quick,
      () => {
        let locals = ref([]);
        let parents = ref([]);
        let ctx = mk_ctx(~locals, ~parents);
        let menu = menu_of(ctx);
        with_menu_closed(
          ctx,
          () => {
            right_click(rich_view(ctx));
            check(
              bool,
              "opens this sample's menu",
              true,
              Util.OpenMenu.is_open(menu),
            );
            check(
              option(pair(float(0.01), float(0.01))),
              "records the pointer anchor",
              Some((30., 20.)),
              Util.OpenMenu.anchor(menu),
            );
            check(
              bool,
              "focuses the probe",
              true,
              List.exists(parents^, ~f=a =>
                Poly.equal(a, ProjectorBase.FocusById(ctx.id))
              ),
            );
          },
        );
      },
    ),
    test_case(
      "Alt + left-click on a rich drawer opens the menu",
      `Quick,
      () => {
        let locals = ref([]);
        let parents = ref([]);
        let ctx = mk_ctx(~locals, ~parents);
        let menu = menu_of(ctx);
        with_menu_closed(
          ctx,
          () => {
            pointerdown(~button=0, ~alt=true, rich_view(ctx));
            check(
              bool,
              "opens this sample's menu",
              true,
              Util.OpenMenu.is_open(menu),
            );
            check(
              option(pair(float(0.01), float(0.01))),
              "records the pointer anchor",
              Some((30., 20.)),
              Util.OpenMenu.anchor(menu),
            );
          },
        );
      },
    ),
    test_case(
      "A plain left-click is left to the rich view's own handlers",
      `Quick,
      () => {
        let locals = ref([]);
        let parents = ref([]);
        let ctx = mk_ctx(~locals, ~parents);
        let menu = menu_of(ctx);
        with_menu_closed(
          ctx,
          () => {
            pointerdown(~button=0, rich_view(ctx));
            check(
              bool,
              "menu stays closed",
              false,
              Util.OpenMenu.is_open(menu),
            );
            check(
              int,
              "no actions",
              0,
              List.length(locals^) + List.length(parents^),
            );
          },
        );
      },
    ),
    test_case(
      "Ctrl + right-click leaves the native menu alone",
      `Quick,
      () => {
        let locals = ref([]);
        let parents = ref([]);
        let ctx = mk_ctx(~locals, ~parents);
        let menu = menu_of(ctx);
        with_menu_closed(
          ctx,
          () => {
            right_click(~ctrl=true, rich_view(ctx));
            check(
              bool,
              "menu stays closed",
              false,
              Util.OpenMenu.is_open(menu),
            );
            check(
              int,
              "no actions",
              0,
              List.length(locals^) + List.length(parents^),
            );
          },
        );
      },
    ),
    test_case(
      "The open menu floats at the pointer and offers Hide",
      `Quick,
      () => {
        let locals = ref([]);
        let parents = ref([]);
        let ctx = mk_ctx(~locals, ~parents);
        let menu = menu_of(ctx);
        with_menu_closed(
          ctx,
          () => {
            right_click(rich_view(ctx));
            let menu_node =
              H.select_first_exn(
                rich_view(ctx),
                ~selector=".sample-context-menu.dropdown-active",
              );
            let html = H.to_string_html(menu_node);
            let has = s => String.is_substring(html, ~substring=s);
            check(bool, "floats", true, has("floating-fixed"));
            check(
              bool,
              "anchored to the rich view",
              true,
              has("data-float-anchor-class=\"rich-sample\""),
            );
            check(
              bool,
              "anchored at a point, not a clipped edge",
              false,
              has("data-float-anchor-edge="),
            );
            check(
              bool,
              "flips when out of room",
              true,
              has("data-float-flip=\"true\""),
            );
            check(
              bool,
              "at the pointer (x)",
              true,
              has("data-float-local-left=\"30\""),
            );
            check(
              bool,
              "at the pointer (y)",
              true,
              has("data-float-local-top=\"20\""),
            );
            check(bool, "offers Hide table", true, has("Hide table"));
            right_click(rich_view(ctx));
            check(
              bool,
              "second right-click closes the menu",
              false,
              Util.OpenMenu.is_open(menu),
            );
          },
        );
      },
    ),
    test_case(
      "Hide closes the menu before toggling the rich view",
      `Quick,
      () => {
        let locals = ref([]);
        let parents = ref([]);
        let menu_open_at_toggle = ref(None);
        let ctx = mk_ctx(~locals, ~parents);
        let menu = menu_of(ctx);
        let ctx = {
          ...ctx,
          local: a =>
            Ui_effect.of_sync_fun(
              () => {
                menu_open_at_toggle := Some(Util.OpenMenu.is_open(menu));
                locals := [a, ...locals^];
              },
              (),
            ),
        };
        with_menu_closed(
          ctx,
          () => {
            run(Util.OpenMenu.toggle(~anchor=(30., 20.), menu));
            pointerdown(
              ~button=0,
              H.select_first_exn(
                rich_view(ctx),
                ~selector=".sample-context-menu .rich-probe-action",
              ),
            );
            check(
              option(bool),
              "menu closed before ToggleRenderer ran",
              Some(false),
              menu_open_at_toggle^,
            );
            check(
              bool,
              "dispatched ToggleRenderer",
              true,
              switch (List.rev(locals^)) {
              | [ToggleRenderer(_)] => true
              | _ => false
              },
            );
          },
        );
      },
    ),
  ],
);
