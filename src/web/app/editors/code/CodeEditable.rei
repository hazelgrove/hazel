module Model = CodeWithStatics.Model;

module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Perform(Haz3lcore.Action.t)
    | TAB
    | ContextMenu(ContextMenu.Model.action)
    | DebugConsole(string);
  exception CantReset;
  let update: (~settings: Settings.t, t, Model.t) => Updated.t(Model.t);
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
      ~expand_selection: bool=?,
      ~syntax: Haz3lcore.CachedSyntax.t,
      ~info_map: Language.Statics.Map.t,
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
  let dispatch_key:
    (~takes: ContextMenu.command => bool, Model.t, Util.Key.t) => key_dispatch;
  let view:
    (
      ~globals: Globals.t,
      ~signal: event => Ui_effect.t(unit),
      ~edit_mode: EditMode.t(Update.t, unit),
      ~takes: ContextMenu.command => bool,
      /* false: Tab goes on to the next control of the page */
      ~takes_tab: bool=?,
      ~overlays: list(Virtual_dom.Vdom.Node.t)=?,
      ~lines: bool,
      ~gutter: bool=?,
      ~cull: bool=?,
      ~dynamics: Language.Dynamics.Map.t,
      ~drawer:
        Haz3lcore.ProjectorBase.info => option(Virtual_dom.Vdom.Node.t)=?,
      ~proofs: list((Util.Id.t, Virtual_dom.Vdom.Node.t))=?,
      ~incr_eval: Language.EvaluatorState.incr_eval=?,
      ~pending_eval_ids: Language.EvalWorklist.t=?,
      ~show_active_eval: bool=?,
      ~expand_selection: bool=?,
      /* The code is a result, not a program: see CutTypes. */
      ~shown: bool,
      Model.t
    ) =>
    Virtual_dom.Vdom.Node.t;
};
