[@deriving (show({ with_path: false }), sexp, yojson)]
type probe_model = {
  active_renderer: option(RichProbe.packed_model),
  drawer_mode: bool,
  [@default false]
  bare: bool,
  auto_rich: bool,
  rich_off: bool,
  /* Drawer folds, by path into the value, shared by the probe's samples:
     groups the user opened (true) or folded (false), and the items a
     sequence shows. See ValueOutline. */
  folds: list((ValueOutline.path, bool)),
  shown: list((ValueOutline.path, int)),
  /* the drawer's height cap in rows, once its edge is dragged */
  drawer_rows: option(int),
  /* the probe's sample width in the drawer (DrawerWidth), once resized */
  drawer_width: option(int),
  /* the widths of samples resized by themselves, by id (DrawerWidth) */
  sample_widths: list((int, int)),
};
let init_probe_model: probe_model;
/* What Shift+Esc leaves of a probe's model. Also resets the settings of all
   probes. */
let reset: probe_model => probe_model;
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
  | SetFold(ValueOutline.path, bool)
  | ShowItems(ValueOutline.path, int)
  /* the drawer's height, its width, and that of a sample by itself, or None for
     the drawer's */
  | SetDrawerRows(int)
  | SetDrawerWidth(int)
  | SetSampleWidth(int, option(int));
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
  editor_active: bool,
  read_only: bool,
  /* the parent editor's caret is on this probe's term */
  indicated: bool,
  p_info: ProjectorBase.info,
  /* drawer folds, height and width live in the model */
  model: probe_model,
  /* the first sample shown, for DrawerWidth.dragged */
  first_sample: option(int),
  /* the one that the keys act on: the line's, or on ⊖ the one that a click goes
     to. Whole in the drawer, where the others are previews */
  focused_sample: option(Language.Sample.t),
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
  type owner =
    | Probe
    | Sample(int);
  /* The width that it has, set or not. */
  let width: (probe_model, owner) => int;
  let resize: (owner, int) => action;
  /* What Shift+Left/Right does, by columns. */
  let step: (probe_model, Language.Sample.t, int) => action;
  /* Whose width a drag of the sample sets, asked when it is pressed. */
  let dragged: (probe_model, ~first: option(int), Language.Sample.t) => owner;
  /* What a drag to this width does, given the model as it is now. */
  let drag: (probe_model, owner, int) => action;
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
/* All that the rows reserved for a drawer depend on: see ProbeProj.re. */
type sources('models) = {
  models: 'models,
  statics: Language.Statics.Map.t,
  dynamics: Language.Dynamics.Map.t,
  elaborated: option(Language.Exp.t),
  show_implicit_quantifiers: bool,
  tail: option(Language.Id.t),
  focus: Language.Sample.Focus.t,
  settings: Settings.settings,
  settings_version: int,
};
/* As they are now. */
let sources:
  (
    ~models: 'models,
    ~tail: option(Language.Id.t),
    ~statics: Language.Statics.Map.t,
    ~dynamics: Language.Dynamics.Map.t,
    ~elaborated: option(Language.Exp.t),
    ~show_implicit_quantifiers: bool,
    ~focus: Language.Sample.Focus.t
  ) =>
  sources('models);
/* `any_open`: whether any rows are reserved now. */
let same_sources:
  (
    ~same_models: ('models, 'models) => bool,
    ~any_open: bool,
    sources('models),
    sources('models)
  ) =>
  bool;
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
  /* What a drag sets, settled by its press. */
  type gesture =
    | Set(int => Ui_effect.t(unit))
    /* a width in the drawer: the undo step of the drag, and whose it is */
    | SetDrawer(Util.Id.t, DrawerWidth.owner);
  let start: (~drawer: bool=?, Js.t(Dom_html.pointerEvent), gesture) => unit;
  let release: Js.t(Dom_html.pointerEvent) => Ui_effect.t(unit);
  /* `set_drawer` does what SetDrawer asks, to the probe as it is now. */
  let move:
    (
      ~set_drawer: (Util.Id.t, DrawerWidth.owner, int) => Ui_effect.t(unit)=?,
      Js.t(Dom_html.mouseEvent)
    ) =>
    Ui_effect.t(unit);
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
