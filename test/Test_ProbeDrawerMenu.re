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
    parent: a => {
      parents := [a, ...parents^];
      Ui_effect.Ignore;
    },
    local: a => {
      locals := [a, ...locals^];
      Ui_effect.Ignore;
    },
    sort: Exp,
    active_renderer_id: Some("table"),
    auto_rich_ready: false,
    rich_model: None,
    auto_rich_on: false,
    auto_unbounded: false,
    p_info: info,
  };
};

let view_seg = (~text_only as _, _) => Virtual_dom.Vdom.Node.none;

let rich_view = (ctx: ProbeProj.probe_ctx) =>
  ProbeProj.rich_sample_view(
    ctx,
    view_seg,
    ctx.local,
    List.hd_exn(ctx.dynamics.samples),
    Virtual_dom.Vdom.Node.div([Virtual_dom.Vdom.Node.text("table")]),
  )
  |> H.unsafe_convert_exn;

let with_open_dropdown = (did, f) => {
  let saved = ProbeProj.Settings.open_dropdown^;
  ProbeProj.Settings.open_dropdown := did;
  Exn.protect(~finally=() => ProbeProj.Settings.open_dropdown := saved, ~f);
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

let right_click = (~ctrl=false, node) =>
  H.trigger(
    node,
    ~event_name="onpointerdown",
    ~extra_fields=
      Js_of_ocaml.Js.Unsafe.[
        ("button", inject(2)),
        ("altKey", inject(Js_of_ocaml.Js._false)),
        ("ctrlKey", inject(Js_of_ocaml.Js.bool(ctrl))),
        ("metaKey", inject(Js_of_ocaml.Js._false)),
        ("clientX", inject(130)),
        ("clientY", inject(70)),
        ("currentTarget", inject(fake_target)),
        ("stopPropagation", inject(Js_of_ocaml.Js.wrap_callback(() => ()))),
        ("preventDefault", inject(Js_of_ocaml.Js.wrap_callback(() => ()))),
      ],
  );

let tests = (
  "ProbeDrawerMenu",
  [
    test_case(
      "Right-click on a rich drawer opens its sample's menu", `Quick, () =>
      with_open_dropdown(
        None,
        () => {
          let locals = ref([]);
          let parents = ref([]);
          let ctx = mk_ctx(~locals, ~parents);
          right_click(rich_view(ctx));
          let did = ProbeProj.dropdown_id(List.hd_exn(ctx.dynamics.samples));
          check(
            bool,
            "toggles this sample's dropdown",
            true,
            List.exists(locals^, ~f=a =>
              Poly.equal(a, ProbeProj.ToggleDropdown(did))
            ),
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
      )
    ),
    test_case("Ctrl + right-click leaves the native menu alone", `Quick, () =>
      with_open_dropdown(
        None,
        () => {
          let locals = ref([]);
          let parents = ref([]);
          let ctx = mk_ctx(~locals, ~parents);
          right_click(~ctrl=true, rich_view(ctx));
          check(
            int,
            "no actions",
            0,
            List.length(locals^) + List.length(parents^),
          );
        },
      )
    ),
    test_case(
      "The open menu floats at the pointer and offers Hide",
      `Quick,
      () => {
        let locals = ref([]);
        let parents = ref([]);
        let ctx = mk_ctx(~locals, ~parents);
        let did = ProbeProj.dropdown_id(List.hd_exn(ctx.dynamics.samples));
        with_open_dropdown(
          None,
          () => {
            right_click(rich_view(ctx));
            with_open_dropdown(
              Some(did),
              () => {
                let menu =
                  H.select_first_exn(
                    rich_view(ctx),
                    ~selector=".sample-context-menu.dropdown-active",
                  );
                let html = H.to_string_html(menu);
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
              },
            );
          },
        );
      },
    ),
  ],
);
