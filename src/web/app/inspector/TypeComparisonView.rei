open Language;
open Virtual_dom.Vdom;
let draw:
  (
    ~member: string=?,
    ~place: TypeOutlineView.place,
    ~globals: Globals.t,
    ~ctx: Ctx.t,
    ~expected: Typ.t,
    ~actual: Typ.t,
    unit => list(Node.t)
  ) =>
  list(Node.t);
