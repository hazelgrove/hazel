module Card: {
  let width: int;
  let height: int;
  let card_to_offset: (Sort.t, CardTypes.card) => (int, int);
  let background_offset: (~flipped: bool, Sort.t, CardTypes.card) => Css_gen.t;
  let side:
    (Sort.t, CardTypes.card, ~flipped: bool, string) => Virtual_dom.Vdom.Node.t;
  let view: Core.Memo.fn((Sort.t, CardTypes.card), Virtual_dom.Vdom.Node.t);
};
module Empty: {
  let view: Virtual_dom.Vdom.Node.t;
};
module Chooser: {
  let col_width: int;
  let row_height: int;
  let grid: CardTypes.sort => list(list(CardTypes.card));
  let card_pos: (int, int) => Virtual_dom.Vdom.Attr.t;
  let card_wrapper:
    (
      ~on_pick: CardTypes.card => Ui_effect.t(unit),
      ~indicated: CardTypes.card,
      Sort.t,
      int,
      int,
      CardTypes.card
    ) =>
    Virtual_dom.Vdom.Node.t;
  let view:
    (
      ~on_pick: CardTypes.card => Ui_effect.t(unit),
      ~indicated: CardTypes.card,
      Sort.t,
      CardTypes.sort
    ) =>
    Virtual_dom.Vdom.Node.t;
};
