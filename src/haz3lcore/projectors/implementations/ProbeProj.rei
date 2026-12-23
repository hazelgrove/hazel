/* The drawer's sizes that a drag or a key sets. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type drawer_sizes = {
  rows: option(int),
  width: option(int),
  samples: list((int, int)),
};

/* A drag, and the sizes from before it. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type drag = {
  id: Language.Id.t,
  start: drawer_sizes,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type probe_model = {
  active_renderer: option(RichProbe.packed_model),
  drawer_mode: bool,
  auto_rich: bool,
  rich_off: bool,
  /* Drawer folds, by path into the value, shared by the probe's samples:
     groups the user opened (true) or folded (false), and the items a
     sequence shows. See ValueOutline. */
  folds: list((string, bool)),
  shown: list((string, int)),
  /* the drawer's height cap in rows, once its edge is dragged */
  drawer_rows: option(int),
  /* the probe's sample width in the drawer (DrawerWidth), once resized */
  drawer_width: option(int),
  /* the widths of samples resized by themselves, by id (DrawerWidth) */
  sample_widths: list((int, int)),
  /* the drag that last set a size */
  drag: option(drag),
};
let init_probe_model: probe_model;
let model_string_for_renderer: string => option(string);
let renderer_of_model_string: string => option(string);
/* What replacing a model with another is to undo. */
type history_step =
  /* nothing: undo would have nothing to show for it */
  | Same
  /* a step, of a drag if it is one's first change */
  | Step(option(Language.Id.t))
  /* the end of the drag's step: its sizes are again those from before it */
  | Back(Language.Id.t);
let history_step: (string, string) => history_step;
[@deriving (show({ with_path: false }), sexp, yojson)]
type action =
  | ChangeLength(int, int)
  | ToggleRenderer(option(RichProbe.packed_model))
  | RendererAction(RichProbe.packed_action)
  | ToggleWindowMode
  | ToggleAutoRich
  | ToggleDrawerMode
  | SetDrawerMode(bool)
  | SetFold(string, bool)
  | ShowItems(string, int)
  /* a size, and the drag it is part of, if any */
  | SetDrawerRows(int, option(Language.Id.t))
  /* a sample's own width in the drawer (DrawerWidth) */
  | SetSampleWidth(int, int, option(Language.Id.t))
  | SetDrawerWidth(int, option(Language.Id.t))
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
  editor_active: bool,
  /* the parent editor's caret is on this probe's term */
  indicated: bool,
  p_info: ProjectorBase.info,
  /* drawer folds, height and width live in the model */
  model: probe_model,
  /* the first sample shown, for DrawerWidth.drag */
  first_sample: option(int),
  /* the one the drawer shows whole; others are previews */
  whole_sample: option(int),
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
/* Whose width a sample in the drawer has: see the rule in ProbeProj.re. */
module DrawerWidth: {
  let of_sample: (probe_model, Language.Sample.t) => int;
  /* What Shift+Left/Right does, by columns. */
  let step:
    (probe_model, ~indicated: option(Language.Sample.t), int) => action;
  /* What a drag of the sample to this width does. */
  let drag:
    (
      probe_model,
      ~first: option(int),
      ~drag: option(Language.Id.t),
      Language.Sample.t,
      int
    ) =>
    action;
};
module DrawerHeight: {
  /* The height cap until the drawer's edge is dragged. */
  let max_rows: int;
  /* The drawer's height cap in rows: the dragged height, or the default. */
  let cap: probe_model => int;
  /* A drag of the drawer's bottom edge: the pointer's y when pressed, whether
     it has moved since, and the drawer's rows. */
  type drag = {
    pressed: float,
    moved: bool,
    rows: int,
  };
  /* The drag with the pointer at `y` and the drawer's top at `top`. */
  let drag_to: (drag, ~y: float, ~top: float, ~row_height: float) => drag;
};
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
/* The pin on the call that produced the sample, if any did. */
let enclosing_call_pin: Language.Sample.t => option(Action.sample_focus);
let pin_call: probe_ctx => Virtual_dom.Vdom.Effect.t(unit);
/* The horizontal resize cursor over samples while Shift is held. */
module ResizeCursor: {
  /* Attaches the document listeners. Call once at startup; repeat calls are
     ignored. */
  let install: unit => unit;
};
let show_pin: (probe_ctx, Language.Sample.t) => bool;
let show_focus: (probe_ctx, Language.Sample.t) => bool;
let move_cursor: (probe_ctx, int) => Virtual_dom.Vdom.Effect.t(unit);
/* What a probe does when the page's focus reaches it: if it came by keyboard
   and the caret is on another term, the effect that brings the caret here. */
let indicate_on_focus:
  (
    ~indicated: bool,
    ~indicate: Virtual_dom.Vdom.Effect.t(unit),
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.focusEvent)
  ) =>
  Virtual_dom.Vdom.Effect.t(unit);
type offside_data = {
  ctx: probe_ctx,
  id: Language.Id.t,
  num_total: int,
  num_shown: int,
  groups: list(list(Language.Sample.t)),
  is_cursor_aligned: bool,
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
