open Alcotest;
open Haz3lcore;
open Language;
module H = Virtual_dom_test_helpers.Node_helpers;

/* #2520: a rich view (table) replacing the drawer's sample chips must
   still open the sample context menu — with `Hide table` — on
   right-click, instead of letting it fall through to the editor menu. */

let code = {|^^probe([(a=1, b="x"), (a=2, b="y"), (a=3, b="z"),
  (a=4, b="w"), (a=5, b="v"), (a=6, b="u")])|};

let probe_samples_of = (src: string): (Statics.Info.t, list(Sample.t)) => {
  let (_term, elaborated, info_map, targets) =
    Test_Evaluator_Prelude.parse_with_probes(src);
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=EvalInfo.of_targets(targets),
      ~env=Builtins.env_init,
      elaborated,
    );
  switch (Id.Map.to_alist(EvaluatorState.get_probes(state))) {
  | [(id, samples)] when !List.is_empty(samples) =>
    switch (Statics.Map.lookup(id, info_map)) {
    | Some(statics) => (statics, samples)
    | None => fail("no statics for the probe")
    }
  | _ => fail("expected one probe with samples")
  };
};

/* The probe's statics and its one sample, from a real evaluation. */
let probe_sample = (): (Statics.Info.t, Sample.t) =>
  switch (probe_samples_of(code)) {
  | (statics, [sample]) => (statics, sample)
  | _ => fail("expected one sample")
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
    utility: ProjectorInfo.utility_shown,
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

let pointerdown = (~button, ~alt=false, ~ctrl=false, ~meta=false, node) =>
  H.trigger(
    node,
    ~event_name="onpointerdown",
    ~extra_fields=
      Js_of_ocaml.Js.Unsafe.[
        ("button", inject(button)),
        ("altKey", inject(Js_of_ocaml.Js.bool(alt))),
        ("ctrlKey", inject(Js_of_ocaml.Js.bool(ctrl))),
        ("metaKey", inject(Js_of_ocaml.Js.bool(meta))),
        ("shiftKey", inject(Js_of_ocaml.Js._false)),
        ("clientX", inject(130)),
        ("clientY", inject(70)),
        ("currentTarget", inject(fake_target)),
        ("stopPropagation", inject(Js_of_ocaml.Js.wrap_callback(() => ()))),
        ("preventDefault", inject(Js_of_ocaml.Js.wrap_callback(() => ()))),
      ],
  );

let right_click = (~ctrl=false, node) => pointerdown(~button=2, ~ctrl, node);

let contextmenu = (~ctrl=false, node): (bool, bool) => {
  let stopped = ref(false);
  let prevented = ref(false);
  H.trigger(
    node,
    ~event_name="oncontextmenu",
    ~extra_fields=
      Js_of_ocaml.Js.Unsafe.[
        ("ctrlKey", inject(Js_of_ocaml.Js.bool(ctrl))),
        (
          "stopPropagation",
          inject(Js_of_ocaml.Js.wrap_callback(() => stopped := true)),
        ),
        (
          "preventDefault",
          inject(Js_of_ocaml.Js.wrap_callback(() => prevented := true)),
        ),
      ],
  );
  (stopped^, prevented^);
};

let mk_info = (~statics, ~samples): ProjectorBase.info => {
  let call_stack =
    switch (samples) {
    | [s, ..._] => s.Sample.call_stack
    | [] => []
    };
  {
    id: Id.mk(),
    syntax: [],
    statics: Some(statics),
    dynamics:
      Some({
        samples,
        sample_focus: {
          ...Sample.Focus.init,
          call_stack,
          index: 0,
        },
        pinned_interval: None,
      }),
    elaborated: None,
    utility: ProjectorInfo.utility_shown,
  };
};

let render_probe =
    (
      ~editor_active=true,
      ~locals=ref([]),
      ~parents=ref([]),
      info: ProjectorBase.info,
      model: ProbeProj.M.model,
    )
    : ProjectorBase.View.t =>
  ProbeProj.M.view({
    model,
    info,
    local: record(locals),
    parent: record(parents),
    view_typ: ProjectorStubs.view_typ,
    view_seg:
      (
        ~background as _=?,
        ~classes as _=?,
        ~text_only as _=?,
        ~bare as _=?,
        _,
        seg,
      ) =>
      Virtual_dom.Vdom.Node.text(Printer.of_segment(~holes="?", seg)),
    status: {
      kind: Probe,
      sort: Exp,
      editor_active,
      indication: None,
      selected: false,
      error: false,
      warning: false,
    },
    core_settings: CoreSettings.on,
  });

let model_of_renderer = (rid: string): ProbeProj.M.model =>
  ProbeProj.model_string_for_renderer(rid)
  |> Option.value_exn
  |> Sexplib.Sexp.of_string
  |> ProbeProj.M.model_of_sexp;

let plain_model: ProbeProj.M.model =
  ProbeProj.M.init(Exp(IdTagged.FreshGrammar.Exp.int(1)))
  |> Option.value_exn;

let in_window = (window: Sample.Window.mode, f: unit => 'a): 'a => {
  let before = ProbeProj.Settings.s^;
  ProbeProj.Settings.s :=
    {
      ...before,
      window,
    };
  Exn.protect(~f, ~finally=() => ProbeProj.Settings.s := before);
};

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
    test_case(
      "Context menu is suppressed unless Ctrl is held",
      `Quick,
      () => {
        let ctx = mk_ctx(~locals=ref([]), ~parents=ref([]));
        let view = rich_view(ctx);
        check(
          pair(bool, bool),
          "plain right-click suppresses native menu",
          (true, true),
          contextmenu(view),
        );
        check(
          pair(bool, bool),
          "Ctrl + right-click allows native menu",
          (false, false),
          contextmenu(~ctrl=true, view),
        );
      },
    ),
    test_case(
      "Sample chip pointer gestures share menu_gesture handling",
      `Quick,
      () => {
        let run_chip_gestures = (~code, ~label, ~is_pin_action) => {
          let (statics, samples) = probe_samples_of(code);
          let sample = List.hd_exn(samples);
          let info = mk_info(~statics, ~samples);
          let menu = ProbeProj.sample_menu(info.id, sample);
          let parents = ref([]);
          let chip = () =>
            render_probe(~parents, info, plain_model).offside
            |> Option.value_exn
            |> H.unsafe_convert_exn
            |> H.select_first_exn(~selector=".value");
          Exn.protect(
            ~finally=() => run(Util.OpenMenu.close(menu)),
            ~f=
              () => {
                /* Ctrl + right-click leaves native menu alone */
                right_click(~ctrl=true, chip());
                check(
                  bool,
                  label ++ ": Ctrl+right-click keeps menu closed",
                  false,
                  Util.OpenMenu.is_open(menu),
                );
                check(
                  int,
                  label ++ ": Ctrl+right-click dispatches nothing",
                  0,
                  List.length(parents^),
                );
                /* Right-click focuses probe, captures sample, opens menu */
                right_click(chip());
                check(
                  bool,
                  label ++ ": right-click opens sample menu",
                  true,
                  Util.OpenMenu.is_open(menu),
                );
                check(
                  bool,
                  label ++ ": right-click focuses probe",
                  true,
                  List.exists(parents^, ~f=a =>
                    Poly.equal(a, ProjectorBase.FocusById(info.id))
                  ),
                );
                run(Util.OpenMenu.close(menu));
                /* Plain left-click captures sample without opening menu */
                parents := [];
                pointerdown(~button=0, chip());
                check(
                  bool,
                  label ++ ": left-click leaves menu closed",
                  false,
                  Util.OpenMenu.is_open(menu),
                );
                check(
                  bool,
                  label ++ ": left-click captures sample",
                  true,
                  List.exists(
                    parents^,
                    ~f=
                      fun
                      | ProjectorBase.SampleFocus(Capture(_, _)) => true
                      | _ => false,
                  ),
                );
                /* Cmd + left-click pins or focuses enclosing call */
                parents := [];
                pointerdown(~button=0, ~meta=true, chip());
                check(
                  bool,
                  label ++ ": Cmd+left-click pins/focuses call",
                  true,
                  List.exists(parents^, ~f=is_pin_action),
                );
              },
          );
        };
        /* Call site (ap_id = Some): Cmd+click calls pin_call */
        run_chip_gestures(
          ~code="let f = fun x -> x + 1 in ^^probe(f(1))",
          ~label="call site",
          ~is_pin_action=
            fun
            | ProjectorBase.Probe(Pin(_, _)) => true
            | _ => false,
        );
        /* Inside call body (ap_id = None): Cmd+click calls focus_call */
        run_chip_gestures(
          ~code="let f = fun x -> ^^probe(x + 1) in f(1)",
          ~label="inside call",
          ~is_pin_action=
            fun
            | ProjectorBase.SampleFocus(TogglePin(_)) => true
            | _ => false,
        );
      },
    ),
    test_case(
      "Single-mode rich drawer renders its open menu with env bindings",
      `Quick,
      () => {
        let src = {|let k = 10 in ^^probe([(a=k, b="x"), (a=2, b="y"),
          (a=3, b="z"), (a=4, b="w"), (a=5, b="v"), (a=6, b="u")])|};
        let (statics, samples) = probe_samples_of(src);
        let sample = List.hd_exn(samples);
        let info = mk_info(~statics, ~samples);
        let menu = ProbeProj.sample_menu(info.id, sample);
        let model = model_of_renderer("table");
        let drawer = (~editor_active=true, ()) =>
          in_window(Single, () =>
            render_probe(~editor_active, info, model).below
            |> Option.value_exn
            |> H.unsafe_convert_exn
          );
        Exn.protect(
          ~finally=() => run(Util.OpenMenu.close(menu)),
          ~f=
            () => {
              let rich =
                H.select_first_exn(drawer(), ~selector=".rich-sample.live");
              right_click(rich);
              check(bool, "opened menu", true, Util.OpenMenu.is_open(menu));
              let menu_node =
                H.select_first_exn(
                  drawer(),
                  ~selector=".sample-context-menu.dropdown-active",
                );
              let text = H.inner_text(menu_node);
              check(
                bool,
                "renders env binding via view_seg_line",
                true,
                String.is_substring(text, ~substring="k"),
              );
              check(
                bool,
                "inactive editor hides the menu",
                true,
                Option.is_none(
                  H.select_first(
                    drawer(~editor_active=false, ()),
                    ~selector=".sample-context-menu",
                  ),
                ),
              );
            },
        );
      },
    ),
    test_case(
      "Many-mode drawer previews focus on left-click and open menu on right-click",
      `Quick,
      () => {
        let src = {|let f = fun n -> ^^probe([(a=n, b="x"), (a=n+1, b="y")]) in
          (f(1), f(2))|};
        let (statics, samples) = probe_samples_of(src);
        check(int, "two samples", 2, List.length(samples));
        let info = mk_info(~statics, ~samples);
        let model = model_of_renderer("table");
        let parents = ref([]);
        let drawer = () =>
          in_window(Many, () =>
            render_probe(~parents, info, model).below
            |> Option.value_exn
            |> H.unsafe_convert_exn
          );
        let preview_sample = List.nth_exn(samples, 1);
        let preview_menu = ProbeProj.sample_menu(info.id, preview_sample);
        Exn.protect(
          ~finally=() => run(Util.OpenMenu.close(preview_menu)),
          ~f=
            () => {
              let preview = () =>
                H.select_first_exn(
                  drawer(),
                  ~selector=".rich-sample:not(.live)",
                );
              /* Plain left-click focuses the preview sample without opening a menu */
              pointerdown(~button=0, preview());
              check(
                bool,
                "left-click leaves menu closed",
                false,
                Util.OpenMenu.is_open(preview_menu),
              );
              check(
                bool,
                "left-click focuses preview sample",
                true,
                List.exists(
                  parents^,
                  ~f=
                    fun
                    | ProjectorBase.SampleFocus(Capture(cap, _)) =>
                      Poly.equal(
                        cap,
                        Sample.capture_of_sample(preview_sample),
                      )
                    | _ => false,
                ),
              );
              /* Ctrl + right-click does nothing */
              parents := [];
              right_click(~ctrl=true, preview());
              check(
                int,
                "Ctrl+right-click dispatches nothing",
                0,
                List.length(parents^),
              );
              /* Right-click focuses probe and preview sample and opens its menu */
              right_click(preview());
              check(
                bool,
                "right-click opens preview sample's menu",
                true,
                Util.OpenMenu.is_open(preview_menu),
              );
              check(
                option(pair(float(0.01), float(0.01))),
                "records pointer anchor",
                Some((30., 20.)),
                Util.OpenMenu.anchor(preview_menu),
              );
              check(
                bool,
                "focuses probe and sample",
                true,
                List.exists(parents^, ~f=a =>
                  Poly.equal(a, ProjectorBase.FocusById(info.id))
                )
                && List.exists(
                     parents^,
                     ~f=
                       fun
                       | ProjectorBase.SampleFocus(Capture(cap, _)) =>
                         Poly.equal(
                           cap,
                           Sample.capture_of_sample(preview_sample),
                         )
                       | _ => false,
                   ),
              );
            },
        );
      },
    ),
    test_case(
      "Drawer handles missing dynamics/statics and auto_rich probes",
      `Quick,
      () => {
        let empty_info: ProjectorBase.info = {
          id: Id.mk(),
          syntax: [],
          statics: None,
          dynamics: None,
          elaborated: None,
          utility: ProjectorInfo.utility_shown,
        };
        let table_model = model_of_renderer("table");
        check(
          bool,
          "no below view without dynamics/statics",
          true,
          Option.is_none(render_probe(empty_info, table_model).below),
        );
        let (statics, samples) = probe_samples_of(code);
        let info = mk_info(~statics, ~samples);
        let auto_rich_model =
          ProbeProj.sexp_of_probe_model({
            active_renderer: None,
            drawer_mode: true,
            auto_rich: true,
            rich_off: false,
          })
          |> ProbeProj.M.model_of_sexp;
        /* Exercises rich_renderer_rows's auto_rich branch (with and without samples) */
        ignore(ProbeProj.M.placeholder(auto_rich_model, info));
        ignore(ProbeProj.M.placeholder(auto_rich_model, empty_info));
      },
    ),
  ],
);
