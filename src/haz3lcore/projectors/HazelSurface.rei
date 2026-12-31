module Input: {
  type t = {
    scope: HazelEvents.scope,
    driver: string,
    protocol: int,
    view: Language.HazelJitValue.view,
    snapshot: Language.Exp.t,
    emit: string => unit,
  };
};
let attr: Input.t => Virtual_dom.Vdom.Attr.t;
