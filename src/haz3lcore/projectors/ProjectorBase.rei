[@deriving (show({ with_path: false }), sexp, yojson)]
type syntax = Base.piece;
type external_action =
  | SampleFocus(Action.sample_focus)
  | Probe(Action.probe)
  | Remove
  | Escape(Util.Direction.t)
  | EscapeToLineEnd(ProjectorCore.Kind.t)
  | SetSyntax(Base.segment)
  | JoinTextLines(int, int, Util.Direction.t)
  | FocusById(Util.Id.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type utility = {
  seg_to_term: Base.segment => option(Language.Any.t),
  term_to_seg: (~inline: bool, Language.Any.t) => Base.segment,
  typ_to_seg_with_diff_ids:
    (
      ~inline: bool,
      ~ctx: Language.Ctx.t,
      ~against: Language.Typ.t,
      Language.Typ.t
    ) =>
    (Base.segment, Language.Id.Set.t),
  seg_to_string: Base.segment => string,
  lift_syntax:
    (~inline: bool, Language.Any.t => Language.Any.t, Base.segment) =>
    option(Base.segment),
};
module Focusable: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type focus_keyboard = (Language.Id.t, Util.Direction.t) => unit;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type focus_pointer = Language.Id.t => unit;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    pointer: option(focus_pointer),
    keyboard: option(focus_keyboard),
  };
  let non: t;
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type info = {
  id: Language.Id.t,
  syntax: Base.segment,
  statics: option(Language.Statics.Info.t),
  dynamics: option(Language.Dynamics.Info.t),
  elaborated: option(Language.Exp.t),
  stepping: option(Language.Sample.span_ref),
  program_value: bool,
  drawer_rows: Language.Id.Map.t(int),
  utility,
};
type error = {message: string};
module View: {
  type t = {
    inline: Virtual_dom.Vdom.Node.t,
    overlay: option(Virtual_dom.Vdom.Node.t),
    offside: option(Virtual_dom.Vdom.Node.t),
    below: option(Virtual_dom.Vdom.Node.t),
    error: bool,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type status = {
    kind: ProjectorCore.Kind.t,
    sort: Language.Sort.t,
    indication: option(Util.Direction.t),
    selected: bool,
    error: bool,
    warning: bool,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type seg =
    (
      ~background: bool=?,
      ~classes: Language.Id.t => list(string)=?,
      ~text_only: bool=?,
      Language.Sort.t,
      list(syntax)
    ) =>
    Virtual_dom.Vdom.Node.t;
  /* What the web layer renders into drawers, by anchor id. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type drawers = {
    steps: Language.Id.t => option(Virtual_dom.Vdom.Node.t),
    stopped: Language.Id.t => option(Virtual_dom.Vdom.Node.t),
    proof: Language.Id.t => option(Virtual_dom.Vdom.Node.t),
  };
  let no_drawers: drawers;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type args('model, 'action) = {
    model: 'model,
    info,
    local: 'action => Ui_effect.t(unit),
    parent: external_action => Ui_effect.t(unit),
    view_seg: seg,
    drawers,
    status,
    core_settings: Language.CoreSettings.t,
  };
  let mk:
    (
      ~overlay: option(Virtual_dom.Vdom.Node.t)=?,
      ~offside: option(Virtual_dom.Vdom.Node.t)=?,
      ~below: option(Virtual_dom.Vdom.Node.t)=?,
      ~error: bool=?,
      Virtual_dom.Vdom.Node.t
    ) =>
    t;
};
module type Projector = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action;
  let init: Language.Any.t => option(model);
  let focusable: Focusable.t;
  let elaborate_syntax: bool;
  let view: View.args(model, action) => View.t;
  let placeholder: (model, info) => ProjectorCore.Shape.t;
  let update: (model, info, action) => model;
  let error: (model, info) => option(error);
};
module type Cooked = {
  type model = string;
  let pp_model: (Ppx_deriving_runtime.Format.formatter, model) => unit;
  let show_model: model => string;
  let sexp_of_model: model => Sexplib0.Sexp.t;
  let model_of_sexp: Sexplib0.Sexp.t => model;
  let yojson_of_model: model => Ppx_yojson_conv_lib.Yojson.Safe.t;
  let model_of_yojson: Ppx_yojson_conv_lib.Yojson.Safe.t => model;
  type action = string;
  let pp_action: (Ppx_deriving_runtime.Format.formatter, action) => unit;
  let show_action: action => string;
  let sexp_of_action: action => Sexplib0.Sexp.t;
  let action_of_sexp: Sexplib0.Sexp.t => action;
  let yojson_of_action: action => Ppx_yojson_conv_lib.Yojson.Safe.t;
  let action_of_yojson: Ppx_yojson_conv_lib.Yojson.Safe.t => action;
  let init: Language.Any.t => option(model);
  let focusable: Focusable.t;
  let elaborate_syntax: bool;
  let view: View.args(model, action) => View.t;
  let placeholder: (model, info) => ProjectorCore.Shape.t;
  let update: (model, info, action) => model;
  let error: (model, info) => option(error);
};
module Cook: (Projector) => Cooked;
