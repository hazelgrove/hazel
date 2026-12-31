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

/* Records `a` when the effect runs (not when it is built), so the
   recorded order is the order the actions are dispatched in. */
let record = (log, a) =>
  Ui_effect.of_sync_fun(() => log := [a, ...log^], ());

let run: Ui_effect.t(unit) => unit = Ui_effect.Expert.handle(~on_exn=raise);

let fake_target = (~top=50., ~drawer_top=50., ~drawer_left=100., ()) =>
  Js_of_ocaml.Js.Unsafe.(
    let bounds = (left, top) =>
      inject(
        Js_of_ocaml.Js.wrap_callback(() =>
          obj([|("left", inject(left)), ("top", inject(top))|])
        ),
      );
    let drawer =
      obj([|("getBoundingClientRect", bounds(drawer_left, drawer_top))|]);
    obj([|
      ("getBoundingClientRect", bounds(100., top)),
      (
        "closest",
        inject(
          Js_of_ocaml.Js.wrap_callback(selector => {
            check(
              string,
              "drawer selector",
              ".rich-drawer",
              Js_of_ocaml.Js.to_string(selector),
            );
            drawer;
          }),
        ),
      ),
    |])
  );

let pointerdown =
    (
      ~target=fake_target(),
      ~client_y=70,
      ~stopped=ref(false),
      ~prevented=ref(false),
      ~button,
      ~alt=false,
      ~ctrl=false,
      ~meta=false,
      node,
    ) =>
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
        ("clientY", inject(client_y)),
        ("currentTarget", inject(target)),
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
    (~editor_active=true, ~locals=ref([]), ~parents=ref([]), info, model) =>
  Test_ProbeDrawer.view(
    ~editor_active,
    ~local=record(locals),
    ~parent=record(parents),
    info,
    model,
  );

let model_of_renderer = Test_ProbeDrawer.model_of;
let plain_model = Test_ProbeDrawer.plain;
let in_window = Test_ProbeDrawer.in_window;
let with_table = f => {
  let (statics, samples) = probe_samples_of(code);
  let info = mk_info(~statics, ~samples);
  let menu = ProbeProj.sample_menu(info.id, List.hd_exn(samples));
  let parents = ref([]);
  let locals = ref([]);
  let local = action =>
    Ui_effect.of_sync_fun(
      () => {
        let action =
          ProbeProj.M.sexp_of_action(action) |> ProbeProj.action_of_sexp;
        locals := [(action, Util.OpenMenu.is_open(menu)), ...locals^];
      },
      (),
    );
  let model = model_of_renderer("table");
  let table = () =>
    Test_ProbeDrawer.view(~parent=record(parents), ~local, info, model).below
    |> Option.value_exn
    |> H.unsafe_convert_exn
    |> H.select_first_exn(~selector=".rich-sample.live");
  in_window(Single, () =>
    Exn.protect(
      ~finally=() => run(Util.OpenMenu.close(menu)),
      ~f=() => f(info.id, menu, table, parents, locals),
    )
  );
};

let tests = (
  "ProbeDrawerMenu",
  [
    test_case(
      "Right-click on a rich drawer opens its sample's menu", `Quick, () => {
      with_table((id, menu, table, parents, _) => {
        let stopped = ref(false);
        let prevented = ref(false);
        pointerdown(~button=2, ~stopped, ~prevented, table());
        check(
          pair(bool, bool),
          "consume pointerdown",
          (true, true),
          (stopped^, prevented^),
        );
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
            Poly.equal(a, ProjectorBase.FocusById(id))
          ),
        );
      })
    }),
    test_case(
      "Column controls keep Alt-click but pass right-click", `Quick, () => {
      with_table((_, _, table, _, _) =>
        List.iter(
          [".menu-trigger", ".add-column-header"],
          ~f=selector => {
            let control = H.select_first_exn(table(), ~selector);
            let bubbles = button => {
              let stopped = ref(false);
              pointerdown(~button, ~alt=true, ~stopped, control);
              ! stopped^;
            };
            check(bool, selector ++ " keeps Alt-click", false, bubbles(0));
            check(bool, selector ++ " passes right-click", true, bubbles(2));
          },
        )
      )
    }),
    test_case("Alt + left-click on a rich drawer opens the menu", `Quick, () => {
      with_table((_, menu, table, _, _) => {
        pointerdown(~button=0, ~alt=true, table());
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
      })
    }),
    test_case(
      "A plain left-click is left to the rich view's own handlers", `Quick, () => {
      with_table((_, menu, table, parents, locals) => {
        pointerdown(~button=0, table());
        check(bool, "menu stays closed", false, Util.OpenMenu.is_open(menu));
        check(
          int,
          "no actions",
          0,
          List.length(locals^) + List.length(parents^),
        );
      })
    }),
    test_case("Ctrl + right-click leaves the native menu alone", `Quick, () => {
      with_table((_, menu, table, parents, locals) => {
        right_click(~ctrl=true, table());
        check(bool, "menu stays closed", false, Util.OpenMenu.is_open(menu));
        check(
          int,
          "no actions",
          0,
          List.length(locals^) + List.length(parents^),
        );
      })
    }),
    test_case(
      "The open menu floats at the pointer and offers Hide", `Quick, () => {
      with_table((_, menu, table, _, _) => {
        right_click(table());
        let menu_node =
          H.select_first_exn(
            table(),
            ~selector=".sample-context-menu.dropdown-active",
          );
        let html = H.to_string_html(menu_node);
        let has = s => String.is_substring(html, ~substring=s);
        check(bool, "floats", true, has("floating-fixed"));
        check(
          bool,
          "anchored to the drawer",
          true,
          has("data-float-anchor-class=\"rich-drawer\""),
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
        right_click(table());
        check(
          bool,
          "anchor cleared",
          true,
          Option.is_none(Util.OpenMenu.anchor(menu)),
        );
        check(
          bool,
          "second right-click closes the menu",
          false,
          Util.OpenMenu.is_open(menu),
        );
      })
    }),
    test_case("Hide closes the menu before toggling the rich view", `Quick, () => {
      with_table((_, menu, table, _, locals) => {
        run(Util.OpenMenu.toggle(~anchor=(30., 20.), menu));
        pointerdown(
          ~button=0,
          H.select_first_exn(
            table(),
            ~selector=".sample-context-menu .rich-probe-action",
          ),
        );
        check(
          bool,
          "closed before dispatching ToggleRenderer",
          true,
          switch (List.rev(locals^)) {
          | [(ProbeProj.ToggleRenderer(_), false)] => true
          | _ => false
          },
        );
      })
    }),
    test_case("Context menu is suppressed unless Ctrl is held", `Quick, () => {
      with_table((_, _, table, _, _) => {
        let view = table();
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
      })
    }),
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
        let preview_sample = List.nth_exn(samples, 1);
        let preview_menu = ProbeProj.sample_menu(info.id, preview_sample);
        let open_at_capture = ref(None);
        let parent = a =>
          Ui_effect.of_sync_fun(
            () => {
              parents := [a, ...parents^];
              switch (a) {
              | ProjectorBase.SampleFocus(Capture(_, _)) =>
                open_at_capture := Some(Util.OpenMenu.is_open(preview_menu))
              /* Only capture tells us whether the menu was open when focus moved. */
              | _ => ()
              };
            },
            (),
          );
        let drawer = () =>
          in_window(Many, () =>
            Test_ProbeDrawer.drawer(~parent, info, model)
          );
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
              open_at_capture := None;
              /* The sticky preview starts at 258. Once live it scrolls with
                 the drawer, whose top is 170 pixels higher. */
              pointerdown(
                ~button=2,
                ~client_y=297,
                ~target=
                  fake_target(
                    ~top=258.,
                    ~drawer_top=88.,
                    ~drawer_left=20.,
                    (),
                  ),
                preview(),
              );
              check(
                option(bool),
                "capture before opening",
                Some(false),
                open_at_capture^,
              );
              check(
                bool,
                "right-click opens preview sample's menu",
                true,
                Util.OpenMenu.is_open(preview_menu),
              );
              let (x, y) =
                Util.OpenMenu.anchor(preview_menu) |> Option.value_exn;
              check(
                pair(float(0.01), float(0.01)),
                "opening the scrolled preview menu keeps it at the pointer",
                (130., 297.),
                (20. +. x, 88. +. y),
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
        List.iter([info, empty_info], ~f=i =>
          check(
            int,
            "no automatic renderer uses ordinary height",
            ProbeProj.DrawerHeight.compute(i),
            Test_ProbeDrawer.drawer_rows(i, auto_rich_model),
          )
        );
      },
    ),
  ],
);
