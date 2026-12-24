let jump_to: (~globals: Globals.t, Uuidm.t, 'a) => Ui_effect.t(unit);
let empty_view: unit => Virtual_dom__Node.t;
let card:
  (
    ~globals: Globals.t,
    Haz3lcore.Base.projector,
    Virtual_dom__Node.t,
    ~inject: Haz3lcore.Action.t => Ui_effect.t(unit)
  ) =>
  Virtual_dom__Node.t;
let view:
  (~globals: Globals.t, ~editor: CodeWithStatics.Model.t) =>
  Virtual_dom__Node.t;
