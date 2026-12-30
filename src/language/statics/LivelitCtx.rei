type model_state = {
  get: TermBase.Exp.t,
  set: TermBase.Exp.t => unit,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type model_exp = TermBase.Exp.t;
[@deriving (show({ with_path: false }), sexp, yojson)]
type expansion_exp = TermBase.Exp.t;
[@deriving (show({ with_path: false }), sexp, yojson)]
type action_exp = TermBase.Exp.t;
[@deriving (show({ with_path: false }), sexp, yojson)]
type send_action = action_exp => Ui_effect.t(unit);
/* What a livelit draws: virtual DOM made in OCaml, or a value of type
   Html(m) (BuiltinsADT.HTML) for HazelDOM to render, whose handlers make
   the livelit's actions (action_exp). */
type view =
  | Vdom(Virtual_dom.Vdom.Node.t)
  | Html(TermBase.Exp.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type raw_livelit = {
  name: string,
  id: Util.Id.t,
  model_t: TermBase.Typ.t,
  model_default: model_exp,
  expansion_t: TermBase.Typ.t,
  expand: model_exp => option(expansion_exp),
  action_t: TermBase.Typ.t,
  update: (action_exp, model_exp) => model_exp,
  view: (model_exp, send_action) => view,
  size: Util.ProjectorShape.t,
};
/* Html handlers already produce Hazel actions. Only a virtual DOM
   drawing needs the callback to send an action itself. */
type builtin_view('model) =
  | HtmlView('model => TermBase.Exp.t)
  | VdomView(('model, send_action) => Virtual_dom.Vdom.Node.t);

module type BuiltinLivelit = {
  let name: string;
  type model_t;
  type expansion_t;
  type action_t;
  let hazel_model_t: TermBase.Typ.t;
  let model_to_hazel: model_t => model_exp;
  let model_from_hazel: model_exp => option(model_t);
  let model_default: model_t;
  let hazel_expansion_t: TermBase.Typ.t;
  let expand: model_t => expansion_t;
  let expand_to_hazel: expansion_t => expansion_exp;
  let hazel_action_t: TermBase.Typ.t;
  let action_from_hazel: action_exp => option(action_t);
  let update: (action_t, model_t) => model_t;
  let view: builtin_view(model_t);
  let size: Util.ProjectorShape.t;
};
let raw_of_builtin: (module BuiltinLivelit) => raw_livelit;
