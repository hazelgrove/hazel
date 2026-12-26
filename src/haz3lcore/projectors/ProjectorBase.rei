[@deriving (show({ with_path: false }), sexp, yojson)]
type syntax = Base.segment;
type external_action =
  | SampleFocus(Action.sample_focus)
  | Probe(Action.probe)
  | Remove
  | Escape(Util.Direction.t)
  | EscapeToLineEnd(ProjectorCore.Kind.t)
  | SetSyntax(Base.segment)
  | SetTerm(Language.Any.t, bool)
  | JoinTextLines(int, int, Util.Direction.t)
  | FocusById(Util.Id.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type utility = {
  seg_to_term: Base.segment => option(Language.Any.t),
  /* Whether implicit quantifiers / type instantiations are shown */
  show_implicit_quantifiers: bool,
  exp_to_seg: (~inline: bool, Language.Exp.t) => Base.segment,
  label_to_seg: (~inline: bool, Language.Label.t) => Base.segment,
  typ_to_seg:
    (~inline: bool, ~ctx: Language.Ctx.t, Language.Typ.t) => Base.segment,
  typ_to_seg_with_diff_ids:
    (
      ~inline: bool,
      ~ctx: Language.Ctx.t,
      ~against: Language.Typ.t,
      Language.Typ.t
    ) =>
    (Base.segment, Language.Id.Set.t),
  seg_to_string: Base.segment => string,
  string_to_exp: string => option(Language.Exp.t),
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
  statics_at: Language.Id.t => option(Language.Statics.Info.t),
  dynamics: option(Language.Dynamics.Info.t),
  dynamics_at: Language.Id.t => option(list(Language.Sample.t)),
  elaborated: option(Language.Exp.t),
  utility,
};
type error = {message: string};
/* A context-menu item a projector contributes for its own splices. */
type context_action = {
  label: string,
  action: external_action,
};
/* A replacement for the projector's underlying syntax, from [init]. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type init_override =
  | Term(Language.Any.t)
  | Syntax(Base.segment);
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
    /* Is the parent editor the selected one? Exercises may draw a program,
       and so a projector, in two cells. */
    editor_active: bool,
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
      /* Only the box and the tokens in it: a third less DOM, for many small
         pieces of code */
      ~bare: bool=?,
      Language.Sort.t,
      Base.segment
    ) =>
    Virtual_dom.Vdom.Node.t;
  /* A splice's view, by its id: a sub-editor of its own. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type splice_view = Language.Id.t => Virtual_dom.Vdom.Node.t;
  /* The size of a splice's content, measured in its own frame. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type splice_size = Language.Id.t => Util.Size.t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type args('model, 'action) = {
    model: 'model,
    info,
    local: 'action => Ui_effect.t(unit),
    parent: external_action => Ui_effect.t(unit),
    view_seg: seg,
    splice_view,
    splice_size,
    splices: list(Base.splice),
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
  let init:
    (Language.Any.t, Base.segment) => option((model, option(init_override)));
  let focusable: Focusable.t;
  let elaborate_syntax: bool;
  let view: View.args(model, action) => View.t;
  let placeholder: (model, info, View.splice_size) => ProjectorCore.Shape.t;
  let splice_rows: (model, info, View.splice_size) => Language.Id.Map.t(int);
  let update: (model, info, action) => model;
  let error: (model, info) => option(error);
  let context_actions:
    (model, info, ~splice: Language.Id.t) => list(context_action);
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
  let init:
    (Language.Any.t, Base.segment) => option((model, option(init_override)));
  let focusable: Focusable.t;
  let elaborate_syntax: bool;
  let view: View.args(model, action) => View.t;
  let placeholder: (model, info, View.splice_size) => ProjectorCore.Shape.t;
  let splice_rows: (model, info, View.splice_size) => Language.Id.Map.t(int);
  let update: (model, info, action) => model;
  let error: (model, info) => option(error);
  let context_actions:
    (model, info, ~splice: Language.Id.t) => list(context_action);
};
module Cook: (Projector) => Cooked;
