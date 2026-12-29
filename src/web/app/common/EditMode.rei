type t('action, 'focus) =
  | ReadOnly
  | Editable({
      inject: 'action => Virtual_dom.Vdom.Effect.t(unit),
      escape: Util.Direction.t => Virtual_dom.Vdom.Effect.t(unit),
      take_focus: 'focus => Virtual_dom.Vdom.Effect.t(unit),
      focus: option('focus),
    });
let is_active: t('a, 'b) => bool;
