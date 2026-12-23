module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type tier =
    | Selector
    | Original;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action_kind =
    | Update
    | Insert
    | Delete
    | Read
    | SelectorRead
    | SelectorUpdate
    | SelectorDelete
    | SelectorInsertBefore
    | SelectorInsertAfter;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type target =
    | Definition
    | Body
    | Pattern
    | BindingClause
    | TypeAnnotation;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type direction =
    | Before
    | After;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type read_kind =
    | GetSyntax
    | GetStatics
    | GetContext
    | GetCompleteness;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type selector_read_kind =
    | SelSyntax
    | SelStatics
    | SelContext
    | SelCanonical;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    tier,
    action_kind,
    target,
    direction,
    read_kind,
    selector_read_kind,
    path: string,
    selector: string,
    code: string,
    highlight_ids: list(Util.Id.t),
    result_msg: option(string),
  };
  let init: t;
  /* Not used elsewhere yet; exported so it does not count as unused. */
  let is_read: t => bool;
  let to_structural_action: t => option(Haz3lcore.Action.Structural.t);
  let to_read_action: t => option(Haz3lcore.CompositionActions.read_action);
};
module Update: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | SetTier(Model.tier)
    | SetActionKind(Model.action_kind)
    | SetTarget(Model.target)
    | SetDirection(Model.direction)
    | SetReadKind(Model.read_kind)
    | SetSelectorReadKind(Model.selector_read_kind)
    | SetPath(string)
    | SetSelector(string)
    | SetCode(string)
    | SetHighlightIds(list(Util.Id.t))
    | SetResult(option(string))
    | Execute;
  let update: (~action: t, ~model: Model.t) => Model.t;
};
module View: {
  let view:
    (~inject: Update.t => Ui_effect.t(unit), Model.t) =>
    Virtual_dom.Vdom.Node.t;
};
