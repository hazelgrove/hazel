open Alcotest;
open Haz3lcore;
open Language;
module H = Virtual_dom_test_helpers.Node_helpers;
module OpenMenu = Util.OpenMenu;

/* #2520: a rich view (table) replacing the drawer's sample chips must
   still open the sample context menu — with `Hide table` — on
   right-click, instead of letting it fall through to the editor menu. */

let code = {|^^probe([(a=1, b="x"), (a=2, b="y"), (a=3, b="z"),
  (a=4, b="w"), (a=5, b="v"), (a=6, b="u")])|};

/* The probe's id, statics and its samples, from a real evaluation. */
let probe_samples = (src: string): (Id.t, Statics.Info.t, list(Sample.t)) => {
  let (_term, elaborated, info_map, targets) =
    Test_Evaluator_Prelude.parse_with_probes(src);
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=EvalInfo.of_targets(targets),
      ~env=Builtins.env_init,
      elaborated,
    );
  switch (Id.Map.to_alist(EvaluatorState.get_probes(state))) {
  | [(id, samples)] =>
    switch (Statics.Map.lookup(id, info_map)) {
    | Some(statics) => (id, statics, samples)
    | None => fail("no statics for the probe")
    }
  | _ => fail("expected one probe")
  };
};

let probe_sample = (): (Id.t, Statics.Info.t, Sample.t) =>
  switch (probe_samples(code)) {
  | (id, statics, [sample]) => (id, statics, sample)
  | _ => fail("expected one probe with one sample")
  };

let dynamics_for =
    (~focus: option(Sample.t)=?, id: Id.t, samples: list(Sample.t))
    : option(Dynamics.Info.t) => {
  let sample_focus: Sample.Focus.t =
    switch (focus) {
    | Some(s) => {
        calls: CallStack.ids_of_stack(s.call_stack),
        index: 0,
        probe: Some(id),
        pinned: None,
      }
    | None => Sample.Focus.init
    };
  let shown = Shown.of_run(sample_focus, Id.Map.singleton(id, samples));
  Shown.line(id, shown)
  |> Option.map(~f=(line): Dynamics.Info.t =>
       {
         samples,
         line,
         shown,
       }
     );
};

let run = (effect: Ui_effect.t(unit)): unit =>
  Ui_effect.Expert.handle(~on_exn=raise, effect);

/* Records `a` when the effect runs (not when it is built), so the
   recorded order is the order the actions are dispatched in. */
let record = (log, a) =>
  Ui_effect.of_sync_fun(() => log := [a, ...log^], ());

let mk_info = (): (ProjectorBase.info, Sample.t) => {
  let (id, statics, sample) = probe_sample();
  let info: ProjectorBase.info = {
    id,
    syntax: [],
    statics: Some(statics),
    dynamics: dynamics_for(id, [sample]),
    elaborated: None,
    utility: ProjectorInfo.utility,
  };
  (info, sample);
};

let table_model: ProbeProj.M.model =
  ProbeProj.model_string_for_renderer("table")
  |> Option.value_exn
  |> Sexplib.Sexp.of_string
  |> ProbeProj.M.model_of_sexp;

let plain_drawer_model = (info: ProjectorBase.info): ProbeProj.M.model => {
  let plain =
    ProbeProj.M.init(Exp(IdTagged.FreshGrammar.Exp.int(1)))
    |> Option.value_exn;
  ProbeProj.M.update(
    plain,
    info,
    ProbeProj.M.action_of_sexp(
      ProbeProj.sexp_of_action(SetDrawerMode(true)),
    ),
  );
};

let read_action = (a: ProbeProj.M.action): ProbeProj.action =>
  a |> ProbeProj.M.sexp_of_action |> ProbeProj.action_of_sexp;

let probe_view =
    (
      ~model=table_model,
      ~editor_active=true,
      ~read_only=false,
      ~locals,
      ~parents,
      info: ProjectorBase.info,
    ) =>
  ProbeProj.M.view({
    model,
    info,
    local: record(locals),
    parent: record(parents),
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
      indication: None,
      selected: false,
      error: false,
      warning: false,
      editor_active,
      read_only,
    },
    core_settings: CoreSettings.on,
  });

let drawer_node =
    (
      ~model=table_model,
      ~editor_active=true,
      ~read_only=false,
      ~locals,
      ~parents,
      info,
    ) =>
  probe_view(~model, ~editor_active, ~read_only, ~locals, ~parents, info).
    below
  |> Option.value_exn
  |> H.unsafe_convert_exn;

let rich_view = (~locals, ~parents, info: ProjectorBase.info) =>
  drawer_node(~locals, ~parents, info)
  |> H.select_first_exn(~selector=".rich-sample");

let in_window = (window: Sample.Window.mode, f: unit => 'a): 'a => {
  let before = ProbeProj.Settings.s^;
  ProbeProj.Settings.s :=
    {
      ...before,
      window,
    };
  Exn.protect(~f, ~finally=() => ProbeProj.Settings.s := before);
};

let with_clean_menu = (menu: OpenMenu.owner, f) =>
  Exn.protect(~finally=() => run(OpenMenu.close(menu)), ~f);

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
        ("metaKey", inject(Js_of_ocaml.Js._false)),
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

let tests = (
  "ProbeDrawerMenu",
  [
    test_case(
      "Right-click on a rich drawer opens its sample's menu",
      `Quick,
      () => {
        let (info, sample) = mk_info();
        let menu = ProbeProj.sample_menu(info.id, sample);
        with_clean_menu(
          menu,
          () => {
            let locals = ref([]);
            let parents = ref([]);
            right_click(rich_view(~locals, ~parents, info));
            check(
              bool,
              "opens this sample's menu",
              true,
              OpenMenu.is_open(menu),
            );
            check(
              option(pair(float(0.01), float(0.01))),
              "anchors at pointer offset",
              Some((30., 20.)),
              OpenMenu.anchor(menu),
            );
            check(
              bool,
              "focuses the probe",
              true,
              List.exists(parents^, ~f=a =>
                Poly.equal(a, ProjectorBase.FocusById(info.id))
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
        let (info, sample) = mk_info();
        let menu = ProbeProj.sample_menu(info.id, sample);
        with_clean_menu(
          menu,
          () => {
            let locals = ref([]);
            let parents = ref([]);
            pointerdown(
              ~button=0,
              ~alt=true,
              rich_view(~locals, ~parents, info),
            );
            check(
              bool,
              "opens this sample's menu",
              true,
              OpenMenu.is_open(menu),
            );
            check(
              option(pair(float(0.01), float(0.01))),
              "anchors at pointer offset",
              Some((30., 20.)),
              OpenMenu.anchor(menu),
            );
          },
        );
      },
    ),
    test_case(
      "A plain left-click is left to the rich view's own handlers",
      `Quick,
      () => {
        let (info, sample) = mk_info();
        let menu = ProbeProj.sample_menu(info.id, sample);
        with_clean_menu(
          menu,
          () => {
            let locals = ref([]);
            let parents = ref([]);
            pointerdown(~button=0, rich_view(~locals, ~parents, info));
            check(bool, "menu stays closed", false, OpenMenu.is_open(menu));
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
        let (info, sample) = mk_info();
        let menu = ProbeProj.sample_menu(info.id, sample);
        with_clean_menu(
          menu,
          () => {
            let locals = ref([]);
            let parents = ref([]);
            right_click(~ctrl=true, rich_view(~locals, ~parents, info));
            check(bool, "menu stays closed", false, OpenMenu.is_open(menu));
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
        let (info, sample) = mk_info();
        let menu = ProbeProj.sample_menu(info.id, sample);
        with_clean_menu(
          menu,
          () => {
            let locals = ref([]);
            let parents = ref([]);
            right_click(rich_view(~locals, ~parents, info));
            let menu_node =
              H.select_first_exn(
                rich_view(~locals, ~parents, info),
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
            check(
              bool,
              "flips when out of room",
              true,
              has("data-float-flip"),
            );
            check(bool, "offers Hide table", true, has("Hide table"));
            right_click(rich_view(~locals, ~parents, info));
            check(
              bool,
              "second right-click closes the menu",
              false,
              OpenMenu.is_open(menu),
            );
          },
        );
      },
    ),
    test_case(
      "Hide closes the menu before toggling the rich view",
      `Quick,
      () => {
        let (info, sample) = mk_info();
        let menu = ProbeProj.sample_menu(info.id, sample);
        with_clean_menu(
          menu,
          () => {
            let events = ref([]);
            let parents = ref([]);
            let local = a =>
              Ui_effect.of_sync_fun(
                () =>
                  events :=
                    [(OpenMenu.is_open(menu), read_action(a)), ...events^],
                (),
              );
            run(OpenMenu.toggle(~anchor=(30., 20.), menu));
            let view =
              ProbeProj.M.view({
                model: table_model,
                info,
                local,
                parent: record(parents),
                view_seg:
                  (
                    ~background as _=?,
                    ~classes as _=?,
                    ~text_only as _=?,
                    ~bare as _=?,
                    _,
                    _,
                  ) => Virtual_dom.Vdom.Node.none,
                status: {
                  kind: Probe,
                  sort: Exp,
                  indication: None,
                  selected: false,
                  error: false,
                  warning: false,
                  editor_active: true,
                  read_only: false,
                },
                core_settings: CoreSettings.on,
              });
            pointerdown(
              ~button=0,
              view.below
              |> Option.value_exn
              |> H.unsafe_convert_exn
              |> H.select_first_exn(
                   ~selector=".sample-context-menu .rich-probe-action",
                 ),
            );
            check(bool, "menu is closed", false, OpenMenu.is_open(menu));
            check(
              bool,
              "menu was already closed when ToggleRenderer ran",
              true,
              switch (List.rev(events^)) {
              | [(false, ProbeProj.ToggleRenderer(_))] => true
              | _ => false
              },
            );
          },
        );
      },
    ),
    test_case(
      "Context menu event is suppressed unless Ctrl is held",
      `Quick,
      () => {
        let (info, _) = mk_info();
        let locals = ref([]);
        let parents = ref([]);
        let node = rich_view(~locals, ~parents, info);
        check(
          pair(bool, bool),
          "plain right-click suppresses native menu",
          (true, true),
          contextmenu(node),
        );
        check(
          pair(bool, bool),
          "Ctrl + right-click leaves native menu alone",
          (false, false),
          contextmenu(~ctrl=true, node),
        );
      },
    ),
    test_case(
      "Sample chip handles right-click, Ctrl+right-click, plain click and Meta+click",
      `Quick,
      () => {
        let (info, sample) = mk_info();
        let model = plain_drawer_model(info);
        let menu = ProbeProj.sample_menu(info.id, sample);
        with_clean_menu(
          menu,
          () => {
            let locals = ref([]);
            let parents = ref([]);
            let chip_val = () =>
              drawer_node(~model, ~locals, ~parents, info)
              |> H.select_first_exn(~selector=".sample .value");
            right_click(~ctrl=true, chip_val());
            check(
              bool,
              "Ctrl+right-click: closed",
              false,
              OpenMenu.is_open(menu),
            );
            check(
              int,
              "Ctrl+right-click: no actions",
              0,
              List.length(parents^),
            );
            pointerdown(~button=0, chip_val());
            check(
              bool,
              "plain click captures sample",
              true,
              List.exists(parents^, ~f=a =>
                Poly.equal(
                  a,
                  ProjectorBase.SampleFocus(
                    Capture(Sample.capture_of_sample(sample)),
                  ),
                )
              ),
            );
            parents := [];
            pointerdown(~button=0, ~meta=true, chip_val());
            check(
              bool,
              "Meta+click keeps menu closed",
              false,
              OpenMenu.is_open(menu),
            );
            parents := [];
            right_click(chip_val());
            check(
              bool,
              "right-click opens menu",
              true,
              OpenMenu.is_open(menu),
            );
            check(
              option(pair(float(0.01), float(0.01))),
              "chip menu has no pointer anchor",
              None,
              OpenMenu.anchor(menu),
            );
            let menu_html =
              drawer_node(~model, ~locals, ~parents, info)
              |> H.select_first_exn(
                   ~selector=".sample-context-menu.dropdown-active",
                 )
              |> H.to_string_html;
            check(
              bool,
              "anchored to sample chip",
              true,
              String.is_substring(
                menu_html,
                ~substring="data-float-anchor-class=\"sample\"",
              ),
            );
            check(
              bool,
              "anchored to chip bottom edge",
              true,
              String.is_substring(
                menu_html,
                ~substring="data-float-anchor-edge=\"bottom\"",
              ),
            );
          },
        );
      },
    ),
    test_case(
      "Many mode: right-clicking a preview table focuses it and opens its menu",
      `Quick,
      () => {
        let many_code = {|let f = fun x -> ^^probe([(a=x, b="x"), (a=x+1, b="y"), (a=x+2, b="z"), (a=x+3, b="w")]) in (f(1), f(2))|};
        let (id, statics, samples) = probe_samples(many_code);
        let s0 = List.nth_exn(samples, 0);
        let s1 = List.nth_exn(samples, 1);
        let info: ProjectorBase.info = {
          id,
          syntax: [],
          statics: Some(statics),
          dynamics: dynamics_for(~focus=s0, id, samples),
          elaborated: None,
          utility: ProjectorInfo.utility,
        };
        let menu1 = ProbeProj.sample_menu(info.id, s1);
        in_window(Many, () =>
          with_clean_menu(
            menu1,
            () => {
              let locals = ref([]);
              let parents = ref([]);
              let preview = () =>
                drawer_node(~locals, ~parents, info)
                |> H.select_first_exn(~selector=".rich-sample:not(.live)");
              pointerdown(~button=0, preview());
              check(
                bool,
                "plain click does not open menu",
                false,
                OpenMenu.is_open(menu1),
              );
              check(
                bool,
                "plain click captures preview sample",
                true,
                List.exists(parents^, ~f=a =>
                  Poly.equal(
                    a,
                    ProjectorBase.SampleFocus(
                      Capture(Sample.capture_of_sample(s1)),
                    ),
                  )
                ),
              );
              parents := [];
              right_click(preview());
              check(
                bool,
                "right-click opens preview sample's menu",
                true,
                OpenMenu.is_open(menu1),
              );
              check(
                bool,
                "right-click focuses probe",
                true,
                List.exists(parents^, ~f=a =>
                  Poly.equal(a, ProjectorBase.FocusById(info.id))
                ),
              );
              check(
                bool,
                "right-click captures preview sample",
                true,
                List.exists(parents^, ~f=a =>
                  Poly.equal(
                    a,
                    ProjectorBase.SampleFocus(
                      Capture(Sample.capture_of_sample(s1)),
                    ),
                  )
                ),
              );
            },
          )
        );
      },
    ),
    test_case(
      "Unanchored open menu defaults to (0, 0); close button clears renderer",
      `Quick,
      () => {
        let (info, sample) = mk_info();
        let menu = ProbeProj.sample_menu(info.id, sample);
        with_clean_menu(
          menu,
          () => {
            let locals = ref([]);
            let parents = ref([]);
            run(OpenMenu.toggle(menu));
            let html =
              rich_view(~locals, ~parents, info)
              |> H.select_first_exn(
                   ~selector=".sample-context-menu.dropdown-active",
                 )
              |> H.to_string_html;
            check(
              bool,
              "unanchored menu defaults to local-left=0",
              true,
              String.is_substring(
                html,
                ~substring="data-float-local-left=\"0\"",
              ),
            );
            check(
              bool,
              "unanchored menu defaults to local-top=0",
              true,
              String.is_substring(
                html,
                ~substring="data-float-local-top=\"0\"",
              ),
            );
            H.trigger(
              drawer_node(~locals, ~parents, info)
              |> H.select_first_exn(~selector=".rich-drawer-close"),
              ~event_name="onclick",
            );
            check(
              bool,
              "close button dispatches ToggleRenderer(None)",
              true,
              List.exists(locals^, ~f=a =>
                Poly.equal(read_action(a), ProbeProj.ToggleRenderer(None))
              ),
            );
          },
        );
      },
    ),
    test_case(
      "Open menu renders environment bindings; missing dynamics/statics gives no rich drawer",
      `Quick,
      () => {
        let env_code = {|let k = 42 in ^^probe([(a=k, b="x"), (a=2, b="y"), (a=3, b="z"), (a=4, b="w")])|};
        let (id, statics, samples) = probe_samples(env_code);
        let sample = List.hd_exn(samples);
        let info: ProjectorBase.info = {
          id,
          syntax: [],
          statics: Some(statics),
          dynamics: dynamics_for(id, samples),
          elaborated: None,
          utility: ProjectorInfo.utility,
        };
        let menu = ProbeProj.sample_menu(info.id, sample);
        with_clean_menu(
          menu,
          () => {
            let locals = ref([]);
            let parents = ref([]);
            run(OpenMenu.toggle(~anchor=(10., 15.), menu));
            let text =
              rich_view(~locals, ~parents, info)
              |> H.select_first_exn(~selector=".sample-context-menu")
              |> H.inner_text;
            check(
              bool,
              "renders bound variable value in menu",
              true,
              String.is_substring(text, ~substring="42"),
            );
            let no_dyn = {
              ...info,
              dynamics: None,
            };
            let no_stat = {
              ...info,
              statics: None,
            };
            check(
              bool,
              "no dynamics => no below drawer",
              true,
              Option.is_none(probe_view(~locals, ~parents, no_dyn).below),
            );
            check(
              bool,
              "no statics => no below drawer",
              true,
              Option.is_none(probe_view(~locals, ~parents, no_stat).below),
            );
          },
        );
      },
    ),
    test_case(
      "Right-clicking a table opens its sample's menu while a sample is focused and a value part is folded",
      `Quick,
      () => {
        /* Two calls: one produces a tall non-table list (drawn as a foldable
           outline in Many mode), the other produces a table. */
        let mixed_code = {|let f = fun x -> ^^probe(if x == 0 then ["aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", "cccccccccccccccccccccccccccccc", "dddddddddddddddddddddddddddddd"] else [(a=x, b="p"), (a=x+1, b="q"), (a=x+2, b="r"), (a=x+3, b="s")]) in (f(0), f(99))|};
        let (id, statics, samples) = probe_samples(mixed_code);
        let table_r = RichProbeRegistry.find("table") |> Option.value_exn;
        let s_table =
          List.find_exn(samples, ~f=(s: Sample.t) =>
            table_r.can_handle(Sort.Exp, s.value)
          );
        let info: ProjectorBase.info = {
          id,
          syntax: [],
          statics: Some(statics),
          dynamics: dynamics_for(~focus=s_table, id, samples),
          elaborated: None,
          utility: ProjectorInfo.utility,
        };
        let root_list: ValueOutline.path = {
          up: [],
          part: Some(List),
        };
        let folded_model =
          ProbeProj.M.update(
            table_model,
            info,
            ProbeProj.M.action_of_sexp(
              ProbeProj.sexp_of_action(SetFold(root_list, false)),
            ),
          );
        let menu = ProbeProj.sample_menu(info.id, s_table);
        in_window(Many, () =>
          with_clean_menu(
            menu,
            () => {
              let locals = ref([]);
              let parents = ref([]);
              let drawer =
                drawer_node(~model=folded_model, ~locals, ~parents, info);
              check(
                bool,
                "sibling list value has a folded summary",
                true,
                !List.is_empty(H.select(drawer, ~selector=".summary")),
              );
              let live_table =
                H.select_first_exn(drawer, ~selector=".rich-sample.live");
              right_click(live_table);
              check(
                bool,
                "opens focused table sample's menu",
                true,
                OpenMenu.is_open(menu),
              );
              let text =
                drawer_node(~model=folded_model, ~locals, ~parents, info)
                |> H.select_first_exn(
                     ~selector=".sample-context-menu.dropdown-active",
                   )
                |> H.inner_text;
              check(
                bool,
                "offers Hide table",
                true,
                String.is_substring(text, ~substring="Hide table"),
              );
              check(
                bool,
                "shows focused sample's env (99)",
                true,
                String.is_substring(text, ~substring="99"),
              );
            },
          )
        );
      },
    ),
    test_case(
      "Read-only drawer leaves right-click to the editor and omits the close button",
      `Quick,
      () => {
        let (info, sample) = mk_info();
        let menu = ProbeProj.sample_menu(info.id, sample);
        with_clean_menu(
          menu,
          () => {
            let locals = ref([]);
            let parents = ref([]);
            let drawer =
              drawer_node(~read_only=true, ~locals, ~parents, info);
            check(
              int,
              "no close button in read-only drawer",
              0,
              List.length(H.select(drawer, ~selector=".rich-drawer-close")),
            );
            let node = H.select_first_exn(drawer, ~selector=".rich-sample");
            check(
              bool,
              "no pointerdown handler on read-only rich sample",
              true,
              switch (right_click(node)) {
              | () => false
              | exception _ => true
              },
            );
            check(bool, "menu stays closed", false, OpenMenu.is_open(menu));
          },
        );
      },
    ),
  ],
);
