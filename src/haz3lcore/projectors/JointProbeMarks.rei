type key = (Id.t, Language.Slicer.side);
type look = {
  pinned: bool,
  hovered: bool,
  influenced: bool,
  shade: option(string),
};
let looks: ref(list((key, look)));
let version: ref(int);
let bump: unit => unit;
let hover: ref(option(key) => unit);
let release: ref(list(key) => unit);
let faded: ref(Id.t => bool);
let remove: ref(key => Ui_effect.t(unit));
let remove_dynamic: ref(Id.t => Ui_effect.t(unit));
let pin: ref(key => Ui_effect.t(unit));
let folded: ref(list(Id.t) => list(key));
type shown_as = {
  typ: Language.Typ.t,
  ctx: Language.Ctx.t,
  together: option(list(Language.Typ.t)),
  of_constructor: bool,
};
type render =
  (
    key,
    shown_as,
    Language.Typ.t,
    list(Language.TypFold.t),
    list(Language.TypFold.t) => Ui_effect.t(unit)
  ) =>
  option(Virtual_dom.Vdom.Node.t);
let drawn_plain: render;
let render: ref(render);
let find: key => option(look);
