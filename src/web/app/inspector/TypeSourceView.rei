open Virtual_dom.Vdom;
open Language;

let view:
  (
    ~globals: Globals.t,
    ~ctx: Ctx.t,
    ~together: list(Typ.t)=?,
    ~beside: Typ.names=?,
    ~binder: Id.t=?,
    ~of_constructor: bool=?,
    Typ.t
  ) =>
  Node.t;
