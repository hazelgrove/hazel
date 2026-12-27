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
   HTML (BuiltinsADT.HTML) for HazelDOM to render, whose handlers make
   the livelit's actions (action_exp). */
type view =
  | Vdom(Virtual_dom.Vdom.Node.t)
  | Html(TermBase.Exp.t);
/* How a livelit's uses expand, and run in the editor: by OCaml, or by the
   members of a definition in the program, `let ^name = { ... }` (UserLivelit),
   which the editor does not run yet. Only a builtin holds functions: a ctx is
   compared, and two functions are not. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type impl =
  | Builtin({
      model_default: model_exp,
      expand: model_exp => option(expansion_exp),
      update: (action_exp, model_exp) => model_exp,
      view: (model_exp, send_action) => view,
    })
  | Defined;
[@deriving (show({ with_path: false }), sexp, yojson)]
type raw_livelit = {
  name: string,
  id: Util.Id.t,
  /* The variable a use's co-context records. */
  use_var: string,
  model_t: TermBase.Typ.t,
  expansion_t: TermBase.Typ.t,
  action_t: TermBase.Typ.t,
  size: Util.ProjectorShape.t,
  impl,
};
/* A use's expansion, of its model as written and as elaborated. None if a
   builtin cannot read the model. */
let expand:
  (raw_livelit, ~written: model_exp, ~elab: model_exp) =>
  option(expansion_exp);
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
  let action_to_hazel: action_t => action_exp;
  let action_from_hazel: action_exp => option(action_t);
  let update: (action_t, model_t) => model_t;
  let view: (model_t, action_t => Ui_effect.t(unit)) => view;
  let size: Util.ProjectorShape.t;
};
let raw_of_builtin: (module BuiltinLivelit) => raw_livelit;
