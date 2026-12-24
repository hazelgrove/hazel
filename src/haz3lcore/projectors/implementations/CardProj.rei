[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type mode =
  | Show
  | Choose(int)
  | Flipped;
[@deriving (show({ with_path: false }), sexp, yojson)]
type model = {mode};
[@deriving (show({ with_path: false }), sexp, yojson)]
type action =
  | SetMode(mode);
[@deriving (show({ with_path: false }), sexp, yojson)]
type update =
  | ReplaceCard(CardTypes.card)
  | ReplaceCardInHand(int, CardTypes.card);
let update: (CardTypes.state, update) => CardTypes.state;
module SyntaxTerm: {
  let put: (ProjectorBase.info, CardTypes.state) => option(Language.Any.t);
  let get_opt: Language.Any.t => option(CardTypes.state);
  let get: ProjectorBase.info => CardTypes.state;
  let width_of_any: ProjectorBase.info => int;
};
module Chooser: {
  let on_pick:
    (
      ProjectorBase.info,
      ProjectorBase.external_action => Ui_effect.t(unit),
      option(int),
      CardTypes.card
    ) =>
    Ui_effect.t(unit);
  let view:
    (
      ProjectorBase.info,
      ProjectorBase.external_action => Ui_effect.t(unit),
      Language.Sort.t,
      CardTypes.card,
      option(int)
    ) =>
    Virtual_dom.Vdom.Node.t;
};
module Singleton: {
  let view:
    (
      ProjectorBase.info,
      mode,
      ProjectorBase.external_action => Ui_effect.t(unit),
      action => Ui_effect.t(unit),
      Language.Sort.t,
      CardTypes.card
    ) =>
    Virtual_dom.Vdom.Node.t;
};
module CardInHand: {
  let view:
    (
      ProjectorBase.info,
      mode,
      ProjectorBase.external_action => Ui_effect.t(unit),
      action => Ui_effect.t(unit),
      Language.Sort.t,
      CardTypes.card,
      int
    ) =>
    Virtual_dom.Vdom.Node.t;
};
module Hand: {
  let card_wrapper:
    (
      ProjectorBase.info,
      Language.Id.t,
      mode,
      ProjectorBase.external_action => Ui_effect.t(unit),
      action => Ui_effect.t(unit),
      Language.Sort.t,
      int,
      CardTypes.card
    ) =>
    Virtual_dom.Vdom.Node.t;
  let view:
    (
      ProjectorBase.info,
      mode,
      ProjectorBase.external_action => Ui_effect.t(unit),
      action => Ui_effect.t(unit),
      Language.Sort.t,
      CardTypes.hand
    ) =>
    Virtual_dom.Vdom.Node.t;
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type m = model;
[@deriving (show({ with_path: false }), sexp, yojson)]
type a = action;
module M: ProjectorBase.Projector;
