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

let run = (effect: Ui_effect.t(unit)): unit =>
  Ui_effect.Expert.handle(~on_exn=raise, effect);

/* Records `a` when the effect runs (not when it is built), so the
   recorded order is the order the actions are dispatched in. */
let record = (log, a) =>
  Ui_effect.of_sync_fun(() => log := [a, ...log^], ());

let mk_info = (): (ProjectorBase.info, Sample.t) => {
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
  (info, sample);
};

let table_model: ProbeProj.M.model =
  ProbeProj.model_string_for_renderer("table")
  |> Option.value_exn
  |> Sexplib.Sexp.of_string
  |> ProbeProj.M.model_of_sexp;

let read_action = (a: ProbeProj.M.action): ProbeProj.action =>
  a |> ProbeProj.M.sexp_of_action |> ProbeProj.action_of_sexp;

let rich_view = (~locals, ~parents, info: ProjectorBase.info) => {
  let view =
    ProbeProj.M.view({
      model: table_model,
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
      },
      core_settings: CoreSettings.on,
    });
  view.below
  |> Option.value_exn
  |> H.unsafe_convert_exn
  |> H.select_first_exn(~selector=".rich-sample");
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
  ],
);
