module Model = CodeWithStatics.Model;

module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Perform(Haz3lcore.Action.t)
    | RenameField(RenameField.action)
    | TAB
    | CopySelection(bool)
    | ContextMenu(ContextMenu.Model.action)
    | DebugConsole(string);
  exception CantReset;
  /* Whether this action requires up-to-date statics before running. */
  let reads_statics: (t, Model.t) => bool;
  let update:
    (
      ~check_rename: Haz3lcore.Rename.check=?,
      ~settings: Settings.t,
      t,
      Model.t
    ) =>
    Updated.t(Model.t);
  /* A SetModel is an undo step only if undo would visibly restore
   * something. */
  let model_step:
    (Haz3lcore.Action.t, Model.t, Updated.t(Model.t)) => Updated.t(Model.t);
  let calculate:
    (
      ~settings: Language.CoreSettings.t,
      ~autoprobe_mode: Haz3lcore.AutoProbe.t=?,
      ~tail_probe: bool=?,
      ~is_edited: bool,
      ~statics_mode: StaticsMode.t=?,
      ~ctx: Language.Ctx.t=?,
      ~stitch: Language.Exp.t => Language.Exp.t,
      ~dynamics: Language.Dynamics.Map.t,
      ~run: Language.Dynamics.run,
      ~is_dynamic_term: bool,
      ~ana: Language.Typ.t=?,
      CodeWithStatics.Model.t
    ) =>
    CodeWithStatics.Model.t;
};
module Selection: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = unit;
  let is_command_palette_open: unit => bool;
  let get_cursor_info:
    (
      ~inject: Update.t => Ui_effect.t(unit),
      ~selection: unit,
      ~takes: ContextMenu.command => bool,
      Model.t
    ) =>
    Cursor.cursor(Update.t);
  let focus_indicated_probe:
    (~takes: ContextMenu.command => bool, Model.t) => option(Update.t);
  let focus_probe_on_row:
    (~takes: ContextMenu.command => bool, Model.t) => option(Update.t);
  let handle_key_event:
    (
      ~selection: unit,
      ~takes: ContextMenu.command => bool,
      Model.t,
      Util.Key.t
    ) =>
    option(Update.t);
  let jump_to_tile: (Util.Id.t, Model.t) => option(Update.t);
};
/* Always exactly one node, so the siblings after it keep their positions. */
let incr_eval_overlay:
  option(Virtual_dom.Vdom.Node.t) => list(Virtual_dom.Vdom.Node.t);
let incr_eval_overlay_for:
  (~incr_eval: option('a), ~show: bool, 'a => Virtual_dom.Vdom.Node.t) =>
  list(Virtual_dom.Vdom.Node.t);
/* A clipboard with no text leaves the selection alone. */
let paste_of_clipboard:
  (Haz3lcore.Zipper.t, string) => option(Haz3lcore.Action.t);
module View: {
  type event =
    | MakeActive;
  let container_target:
    Js_of_ocaml.Js.opt(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)) =>
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element);
  module PointerCapture: {
    let set:
      (
        Js_of_ocaml.Js.opt(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)),
        int
      ) =>
      unit;
    let release:
      (
        Js_of_ocaml.Js.opt(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)),
        int
      ) =>
      unit;
  };
  module MouseState: {
    type count = int;
    let pp_count: (Ppx_deriving_runtime.Format.formatter, count) => unit;
    let show_count: count => string;
    let count_of_sexp: Sexplib0.Sexp.t => count;
    let sexp_of_count: count => Sexplib0.Sexp.t;
    let count_of_yojson: Ppx_yojson_conv_lib.Yojson.Safe.t => count;
    let yojson_of_count: count => Ppx_yojson_conv_lib.Yojson.Safe.t;
    type button =
      | Up
      | Down;
    let pp_button: (Ppx_deriving_runtime.Format.formatter, button) => unit;
    let show_button: button => string;
    let button_of_sexp: Sexplib0.Sexp.t => button;
    let sexp_of_button: button => Sexplib0.Sexp.t;
    let button_of_yojson: Ppx_yojson_conv_lib.Yojson.Safe.t => button;
    let yojson_of_button: button => Ppx_yojson_conv_lib.Yojson.Safe.t;
    type state = {
      mutable button,
      mutable count: int,
      mutable loc: Util.Point.t,
      mutable has_left_down_loc: bool,
      mutable skip_count: bool,
    };
    let pp_state: (Ppx_deriving_runtime.Format.formatter, state) => unit;
    let show_state: state => string;
    let state_of_sexp: Sexplib0.Sexp.t => state;
    let sexp_of_state: state => Sexplib0.Sexp.t;
    let state_of_yojson: Ppx_yojson_conv_lib.Yojson.Safe.t => state;
    let yojson_of_state: state => Ppx_yojson_conv_lib.Yojson.Safe.t;
    type timer = option((state, state));
    let pp_timer: (Ppx_deriving_runtime.Format.formatter, timer) => unit;
    let show_timer: timer => string;
    let timer_of_sexp: Sexplib0.Sexp.t => timer;
    let sexp_of_timer: timer => Sexplib0.Sexp.t;
    let timer_of_yojson: Ppx_yojson_conv_lib.Yojson.Safe.t => timer;
    let yojson_of_timer: timer => Ppx_yojson_conv_lib.Yojson.Safe.t;
    let state: state;
    let delay_ms: float;
    let toggle: button => button;
    let count: unit => int;
    let is_button_down: unit => bool;
    let get_down_loc: unit => Util.Point.t;
    let has_left_down_loc: unit => bool;
    let note_move: Util.Point.t => unit;
    let is_init: unit => bool;
    let reset_gesture_locals: unit => unit;
    let reset: unit => unit;
    let count_reset_timer: int => unit;
    let pointerdown: Util.Point.t => unit;
    let pointerdown_no_count: Util.Point.t => unit;
    let pointerup: Util.Point.t => unit;
  };
  module DragClass: {
    let name: Js_of_ocaml.Js.t(Js_of_ocaml.Js.js_string);
    let add:
      Js_of_ocaml.Js.opt(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)) =>
      unit;
    let remove:
      Js_of_ocaml.Js.opt(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)) =>
      unit;
  };
  let deco:
    (
      ~rename: option(RenameField.t),
      ~expand_selection: bool=?,
      ~root: Haz3lcore.Sort.t,
      ~syntax: Haz3lcore.CachedSyntax.t,
      ~info_map: Haz3lcore.PageStatics.t,
      ~globals: Globals.t,
      ~on_apply: option(Util.Id.t => Ui_effect.t(unit))=?,
      Haz3lcore.Zipper.t
    ) =>
    list(Util.WebUtil.Node.t);
  type key_dispatch =
    | Escape(Util.Direction.t)
    | Copy
    | Cut
    | Paste
    | Action(Update.t)
    | Ignore;
  let move_handoff:
    (
      ~between_cells: bool=?,
      ~takes: ContextMenu.command => bool,
      Model.t,
      Haz3lcore.Action.move
    ) =>
    option(
      [
        | `Escape(Util.Direction.t)
        | `Action(Update.t)
      ],
    );
  let dispatch_key:
    (
      ~takes: ContextMenu.command => bool,
      /* Whether a key may leave the editor from where the model's caret is */
      ~handoff: bool=?,
      Model.t,
      Util.Key.t
    ) =>
    key_dispatch;
  let view:
    (
      ~globals: Globals.t,
      ~signal: event => Ui_effect.t(unit),
      ~edit_mode: EditMode.t(Update.t, unit),
      ~takes: ContextMenu.command => bool,
      ~overlays: list(Virtual_dom.Vdom.Node.t)=?,
      ~lines: bool,
      ~cull: bool=?,
      ~dynamics: Language.Dynamics.Map.t,
      ~drawer: Util.Id.t => option(Virtual_dom.Vdom.Node.t)=?,
      ~proofs: list((Util.Id.t, Virtual_dom.Vdom.Node.t))=?,
      ~incr_eval: Language.EvaluatorState.incr_eval=?,
      ~pending_eval_ids: Language.EvalWorklist.t=?,
      ~show_active_eval: bool=?,
      ~expand_selection: bool=?,
      ~keys_on_focus: bool=?,
      /* The code is a result, not a program: see CutTypes. */
      ~shown: bool,
      Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
};
