[@deriving (show({ with_path: false }), sexp, yojson)]
type probe_model = {
  active_renderer: option(RichProbe.packed_model),
  drawer_mode: bool,
  [@default false]
  bare: bool,
  auto_rich: bool,
  rich_off: bool,
};
let tail_model: string;
let is_bare: string => bool;
let model_string_for_renderer: string => option(string);
let renderer_of_model_string: string => option(string);
[@deriving (show({ with_path: false }), sexp, yojson)]
type action =
  | ChangeLength(int, int)
  | ToggleRenderer(option(RichProbe.packed_model))
  | RendererAction(RichProbe.packed_action)
  | ToggleWindowMode
  | ToggleAutoRich
  | ToggleDrawerMode
  | SetDrawerMode(bool)
  | ResetSettings;
type sample_display =
  | Inline
  | Block;
module Settings: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type sample_base =
    | Calls
    | Hybrid
    | StepRange
    | Simple;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type drawer_settings = {width: int};
  [@deriving (show({ with_path: false }), sexp, yojson)]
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
  let reset_mode: unit => unit;
  let go: set_action => unit;
};
type probe_ctx = {
  id: Language.Id.t,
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
  editor_active: bool,
  p_info: ProjectorBase.info,
};
/* The menu of one of this probe's samples. */
let sample_menu: (Language.Id.t, Language.Sample.t) => Util.OpenMenu.owner;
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
/* The tallest rich content, in rows, drawn in a sample chip. */
let inline_rows_cap: int;
/* Whether rich content this many rows tall lives in the drawer instead. */
let in_drawer: (RichProbe.packed_renderer, int) => bool;
module DrawerHeight: {
  let max_rows: int;
  let row_count: Segment.t => int;
  let sample_rows: (ProjectorBase.utility, Language.Sample.t) => int;
  let content_rows: (~model: probe_model=?, ProjectorBase.info) => int;
  let compute: (~model: probe_model=?, ProjectorBase.info) => int;
};
let cursor_clss:
  (~settings: Settings.settings, Language.Shown.t, Language.Sample.t) =>
  list(string);
module Debug: {
  let stack: Language.CallStack.t => string;
  let str: Language.Sample.t => string;
};
/* The variable each argument of the indicated call is, if it is one */
let get_arg_var_info: Language.Statics.Info.t => list(option(string));
/* The name beside a call argument's row, and the value in it. A labeled
   argument shows its label where a positional one shows its parameter's
   name (var_info). */
let call_arg_row:
  (~var_info: option(string), Language.TupleEntry.t(Language.Exp.t)) =>
  (option(string), Language.Exp.t);
/* What P does with a sample: pin the call that it is the result of, on the line
   of a call, or else the call that produced it, or unpin it. */
let pin: Language.Sample.t => option(ProjectorBase.external_action);
/* The horizontal resize cursor over samples while Shift is held. */
module ResizeCursor: {
  open Js_of_ocaml;
  let start:
    (
      ~drawer: bool=?,
      Js.t(Dom_html.pointerEvent),
      int => Ui_effect.t(unit)
    ) =>
    unit;
  let release: Js.t(Dom_html.pointerEvent) => Ui_effect.t(unit);
  let move: Js.t(Dom_html.mouseEvent) => Ui_effect.t(unit);
  /* Attaches the document listeners. Call once at startup; repeat calls are
     ignored. */
  let install: unit => unit;
};
let show_pin: (probe_ctx, Language.Sample.t) => bool;
let show_focus: (probe_ctx, Language.Sample.t) => bool;
/* Where an arrow goes, 1 for left and -1 for right: to the next sample on the
   line, or from ⊖ to the one that a click goes to. */
let arrow_target: (Language.Shown.line, int) => option(Language.Sample.t);
let move_cursor: (probe_ctx, int) => Virtual_dom.Vdom.Effect.t(unit);
type offside_data = {
  ctx: probe_ctx,
  id: Language.Id.t,
  num_total: int,
  num_shown: int,
  groups: list(list(Language.Sample.t)),
  empty_status: option(Language.Sample.Selection.empty_status),
};
/* What is kept for a value goes by its identity, and an evaluation makes all
   values anew. */
module SteadyValues: {
  /* The samples of a probe, with the values this gave them before where those
     are equal and written the same. Their ids are then the old ones. */
  let of_samples:
    (Language.Id.t, list(Language.Sample.t)) => list(Language.Sample.t);
};
/* The samples shown, when Many mode shows more than one. */
let many_samples:
  (~settings: Settings.settings, ProjectorBase.info) =>
  option(list(Language.Sample.t));
[@deriving (show({ with_path: false }), sexp, yojson)]
type a = action;
module M: ProjectorBase.Projector;
