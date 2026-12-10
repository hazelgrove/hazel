[@deriving (show({with_path: false}), sexp, yojson)]
type probe_model = {
  active_renderer: option(RichProbe.packed_model),
  drawer_mode: bool,
  dropdown_redraw: int,
  auto_rich: bool,
  rich_off: bool,
};
let init_probe_model: probe_model;
let model_string_for_renderer: string => option(string);
let model_string_auto_rich: option(string) => string;
let renderer_of_model_string: string => option(string);
[@deriving (show({with_path: false}), sexp, yojson)]
type action =
  | ChangeLength(int, int)
  | ToggleModal(option(RichProbe.packed_model))
  | RendererAction(RichProbe.packed_action)
  | ToggleWindowMode
  | ToggleAutoRich
  | ToggleDrawerMode
  | SetDrawerMode(bool)
  | ToggleDropdown(string)
  | SetDropdown(option(string))
  | ResetSettings;
type sample_display =
  | Inline
  | Block;
module Settings: {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type sample_base =
    | Calls
    | Hybrid
    | StepRange
    | Simple;
  [@deriving (show({with_path: false}), sexp, yojson)]
  type drawer_settings = {width: int};
  [@deriving (show({with_path: false}), sexp, yojson)]
  type settings = {
    window: Language.Sample.Window.mode,
    sample_base,
    before_cutoff: option(int),
    after_cutoff: option(int),
    caller_cutoff: option(int),
    callee_cutoff: option(int),
    drawer: drawer_settings,
    auto_rich_default: bool,
  };
  type set_action =
    | ToggleAutoRichDefault
    | ToggleWindow
    | SetWindow(Language.Sample.Window.mode)
    | SetSampleBase(sample_base)
    | ToggleBeforeCutoff
    | ToggleAfterCutoff
    | ToggleCallerCutoff
    | ToggleCalleeCutoff;
  let init_drawer: drawer_settings;
  let init: settings;
  let skip_unaligned_nav: bool;
  let update: (settings, set_action) => settings;
  let offset: Core.Hashtbl.t(Language.Id.Key.t, int);
  let s: ref(settings);
  let version: ref(int);
  let sticky: ref(bool);
  let on_sticky_toggle: ref(unit => Virtual_dom.Vdom.Effect.t(unit));
  let set_sticky: bool => unit;
  let open_dropdown: ref(option(string));
  let set_open_dropdown: option(string) => unit;
  let reset_mode: unit => unit;
  let go: set_action => unit;
};
type probe_ctx = {
  id: Language.Id.t,
  ap_id: option(Language.Id.t),
  statics: Language.Statics.Info.t,
  settings: Settings.settings,
  dynamics: Language.Dynamics.Info.t,
  utility: ProjectorBase.utility,
  parent: ProjectorBase.external_action => Ui_effect.t(unit),
  local: action => Ui_effect.t(unit),
  sort: Language.Sort.t,
  active_renderer_id: option(string),
  auto_rich_ready: bool,
  rich_model: option(RichProbe.packed_model),
  auto_rich_on: bool,
  auto_unbounded: bool,
  p_info: ProjectorBase.info,
};
module WindowState: {
  let get_offset: Language.Id.t => int;
  let set_offset: (Language.Id.t, int) => unit;
  let reform:
    (~window: Language.Sample.Window.mode, Language.Id.t, int, int) =>
    (int, int);
};
module SampleLength: {
  let lengths: Core.Hashtbl.t(int, int);
  let reset: unit => unit;
  let is_explicit: Language.Sample.t => bool;
  let get: (Language.Sample.Window.mode, Language.Sample.t) => int;
  let set: (int, int) => unit;
};
let select_samples:
  (
    ~settings: Settings.settings,
    ~id: Language.Id.t,
    ~ap_id: option(Language.Id.t),
    ~filtered: list(Language.Sample.t)=?,
    Language.Dynamics.Info.t
  ) =>
  list(Language.Sample.t);
let seg_of_exp: (ProjectorBase.utility, Language.Exp.t) => (Segment.t, int);
let abbreviated_seg_of:
  (ProjectorBase.utility, int, Language.Exp.t) => (Segment.t, int);
let pretty_seg_of_value:
  (ProjectorBase.utility, ~width: int, Language.Exp.t) => Segment.t;
let inline_rows_cap: int;
module DrawerHeight: {
  let max_rows: int;
  let row_count: Segment.t => int;
  let sample_rows: (ProjectorBase.utility, Language.Sample.t) => int;
  let content_rows: ProjectorBase.info => int;
  let compute: ProjectorBase.info => int;
};
let pos_rel_to_target:
  Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.mouseEvent) => option(Util.Point.t);
let length_cls: int => string;
let depth_clss:
  (
    ~settings: Settings.settings,
    ~ap_id: option(Util.Id.t),
    Language.Dynamics.Info.t,
    Language.Sample.t
  ) =>
  list(string);
let color_clss:
  (
    ~settings: Settings.settings,
    ~ap_id: option(Util.Id.t),
    Language.Dynamics.Info.t,
    Language.Sample.t
  ) =>
  list(string);
let cursor_clss:
  (
    ~settings: Settings.settings,
    ~ap_id: option(Util.Id.t),
    Language.Dynamics.Info.t,
    Language.Sample.t
  ) =>
  list(string);
module Debug: {
  let stack: Language.CallStack.t => string;
  let str: (~ap_id: option(Language.Id.t), Language.Sample.t) => string;
};
let pin_call: probe_ctx => Virtual_dom.Vdom.Effect.t(unit);
let focus_call: probe_ctx => Virtual_dom.Vdom.Effect.t(unit);
let find_best_budget: (int => int, int) => int;
module ValueState: {
  let mousedown:
    ref(option(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)));
};
let value_view:
  (
    ~display: sample_display,
    ~alt_toggle: unit => Ui_effect.t(unit),
    probe_ctx,
    ~num_total: int,
    (~text_only: bool, Segment.t) => Virtual_dom.Vdom.Node.t,
    action => Virtual_dom.Vdom.Effect.t(unit),
    Language.Sample.t
  ) =>
  Virtual_dom.Vdom.Node.t;
let standalone_rich:
  (
    ~info: ProjectorBase.info,
    ~sort: Language.Sort.t,
    ~view_seg: (Language.Sort.t, Segment.t) => Virtual_dom.Vdom.Node.t,
    Language.Exp.t
  ) =>
  option(Virtual_dom.Vdom.Node.t);
let dropdown_value_width: int;
let env_val:
  (
    probe_ctx,
    (~text_only: bool, Segment.t) => Virtual_dom.Vdom.Node.t,
    'a,
    Language.Sample.Env.entry
  ) =>
  Virtual_dom.Vdom.Node.t;
let show_pin: (probe_ctx, Language.Sample.t) => bool;
let show_focus: (probe_ctx, Language.Sample.t) => bool;
let pin_view: (probe_ctx, Language.Sample.t) => list(Virtual_dom.Vdom.Node.t);
let dropdown_id: Language.Sample.t => string;
let step_into_sample:
  (
    ~parent: ProjectorBase.external_action => Virtual_dom.Vdom.Effect.t(unit),
    ~local: action => Virtual_dom.Vdom.Effect.t(unit),
    ~sample: Language.Sample.t,
    ~ap_id: Language.Id.t
  ) =>
  Ui_effect.t(unit);
let can_step_into: (Language.Statics.Info.t, Language.Sample.t) => bool;
let pin_action: (probe_ctx, Language.Sample.t) => Virtual_dom.Vdom.Node.t;
let focus_action: (probe_ctx, Language.Sample.t) => Virtual_dom.Vdom.Node.t;
let step_into_action:
  (probe_ctx, Language.Sample.t, Language.Id.t) => Virtual_dom.Vdom.Node.t;
let rich_probe_action:
  (probe_ctx, Language.Sample.t, RichProbe.packed_renderer) =>
  Virtual_dom.Vdom.Node.t;
let rich_probe_items:
  (probe_ctx, Language.Sample.t) => list(Virtual_dom.Vdom.Node.t);
let sample_primary_actions:
  (
    probe_ctx,
    ~can_step_into: bool,
    ~include_rich: bool=?,
    Language.Sample.t
  ) =>
  list(Virtual_dom.Vdom.Node.t);
let get_fn_name_from_statics: Language.Statics.Info.t => option(string);
let get_arg_var_info: Language.Statics.Info.t => list(option(string));
let fn_header: string => list(Virtual_dom.Vdom.Node.t);
let arg_row:
  (~var_info: option(string), ~is_last: bool, Virtual_dom.Vdom.Node.t) =>
  Virtual_dom.Vdom.Node.t;
let sample_call_display:
  (
    probe_ctx,
    (~text_only: bool, Segment.t) => Virtual_dom.Vdom.Node.t,
    Language.Sample.t
  ) =>
  list(Virtual_dom.Vdom.Node.t);
let filtered_env_entries:
  (~filter_vars: list(string), Language.Sample.t) =>
  list(Language.Sample.Env.entry);
let sample_environment:
  (
    probe_ctx,
    ~filter_vars: list(string)=?,
    (~text_only: bool, Segment.t) => Virtual_dom.Vdom.Node.t,
    Language.Sample.t
  ) =>
  list(Virtual_dom.Vdom.Node.t);
let hide_env: Language.Statics.Info.t => bool;
let sample_context_sections:
  (
    probe_ctx,
    ~include_rich: bool=?,
    (~text_only: bool, Segment.t) => Virtual_dom.Vdom.Node.t,
    Language.Sample.t
  ) =>
  (bool, bool, list(Virtual_dom.Vdom.Node.t));
let sample_context_menu:
  (
    ~show_env: bool,
    ~drawer: bool,
    probe_ctx,
    (~text_only: bool, Segment.t) => Virtual_dom.Vdom.Node.t,
    Language.Sample.t
  ) =>
  list(Virtual_dom.Vdom.Node.t);
let sample_view:
  (
    ~display: sample_display,
    probe_ctx,
    ~indicated_sample_id: option(int),
    ~num_total: int,
    (~text_only: bool, Segment.t) => Virtual_dom.Vdom.Node.t,
    action => Virtual_dom.Vdom.Effect.t(unit),
    Language.Sample.t
  ) =>
  Virtual_dom.Vdom.Node.t;
let mv_least_distant_sample:
  (probe_ctx, 'a) => Virtual_dom.Vdom.Effect.t(unit);
let ellipsis_view:
  (action => Virtual_dom__.Effect.t(unit)) => Virtual_dom.Vdom.Node.t;
let empty_status_view:
  (
    probe_ctx,
    ~status: Language.Sample.Selection.empty_status,
    action => Virtual_dom__.Effect.t(unit)
  ) =>
  Virtual_dom.Vdom.Node.t;
let move_cursor: (probe_ctx, int) => Virtual_dom.Vdom.Effect.t(unit);
let nav_bar_view:
  (probe_ctx, ~num_total: int, ~show_arrows: bool) => Virtual_dom.Vdom.Node.t;
let num_samples_view: (~count: int) => Virtual_dom.Vdom.Node.t;
let count_badge_nodes: (~count: int) => list(Virtual_dom.Vdom.Node.t);
let round_up: (probe_ctx, Language.Sample.t) => int;
let round_down: (probe_ctx, Language.Sample.t) => int;
let indicated_sample: probe_ctx => option(Language.Sample.t);
let key_handler:
  (
    probe_ctx,
    ~id: Language.Id.t,
    ~drawer_mode_active: bool,
    action => Virtual_dom.Vdom.Effect.t(unit),
    Js_of_ocaml.Js.t({
      ..
      altKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool)}),
      code:
        Js_of_ocaml.Js.gen_prop({
          ..
          get:
            Js_of_ocaml.Js.Optdef.t(
              Js_of_ocaml.Js.t(Js_of_ocaml.Js.js_string),
            ),
        }),
      ctrlKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool)}),
      key:
        Js_of_ocaml.Js.gen_prop({
          ..
          get:
            Js_of_ocaml.Js.Optdef.t(
              Js_of_ocaml.Js.t(Js_of_ocaml.Js.js_string),
            ),
        }),
      metaKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool)}),
      shiftKey: Js_of_ocaml.Js.gen_prop({.. get: Js_of_ocaml.Js.t(bool)}),
    })
  ) =>
  Virtual_dom.Vdom.Effect.t(unit);
let empty_view:
  (~id: Language.Id.t, ~settings: Settings.settings) => Virtual_dom.Vdom.Node.t;
type offside_data = {
  ctx: probe_ctx,
  id: Language.Id.t,
  num_total: int,
  num_shown: int,
  groups: list(list(Language.Sample.t)),
  is_cursor_aligned: bool,
  empty_status: option(Language.Sample.Selection.empty_status),
};
let prepare_offside:
  (
    ProjectorBase.info,
    action => Ui_effect.t(unit),
    ProjectorBase.external_action => Ui_effect.t(unit),
    ~settings: Settings.settings,
    ~sort: Language.Sort.t,
    ~model: probe_model
  ) =>
  option(offside_data);
let nav_bar_wrapper_view:
  (offside_data, ~settings: Settings.settings) => Virtual_dom.Vdom.Node.t;
let live_offside_view:
  (
    ~display: sample_display,
    ~include_nav_bar: bool,
    ~drawer_mode_active: bool,
    ~rich_content: option(Virtual_dom.Vdom.Node.t)=?,
    ~scrollable: bool=?,
    offside_data,
    action => Virtual_dom__.Effect.t(unit),
    ProjectorBase.View.seg,
    ~settings: Settings.settings
  ) =>
  Virtual_dom.Vdom.Node.t;
let get_current:
  (~settings: Settings.settings, ProjectorBase.info) =>
  option(Language.DHExp.t);
let rich_content:
  (
    ~settings: Settings.settings,
    probe_model,
    ProjectorBase.info,
    ~local: action => Ui_effect.t(unit),
    ~parent: ProjectorBase.external_action => Ui_effect.t(unit),
    ~view_seg: (Language.Sort.t, Segment.t) => Virtual_dom.Vdom.Node.t,
    ~sort: Language.Sort.t
  ) =>
  option(Virtual_dom.Vdom.Node.t);
let rich_drawer_view:
  (
    ~local: action => Ui_effect.t(unit),
    ~overflowing: bool,
    ~closable: bool=?,
    Virtual_dom.Vdom.Node.t
  ) =>
  Virtual_dom.Vdom.Node.t;
let rich_drawer_rows: (probe_model, ProjectorBase.info) => option(int);
let set_drawer_mode: (probe_model, ProjectorBase.info, bool) => probe_model;
[@deriving (show({with_path: false}), sexp, yojson)]
type a = action;
module M: ProjectorBase.Projector;
