let option_view: (bool, string) => Virtual_dom.Vdom.Node.t;
type event =
  | Previous
  | Next
  | Add
  | Rename
  | Delete;
let view:
  (
    ~nav_buttons: bool,
    ~edit_buttons: bool,
    ~extra_edit_buttons: list(Virtual_dom.Vdom.Node.t)=?,
    ~unit_name: string=?,
    ~add_tooltip: string=?,
    ~signal: event => Virtual_dom__.Effect.t(unit),
    ~indicator: list(Virtual_dom.Vdom.Node.t),
    unit
  ) =>
  list(Virtual_dom.Vdom.Node.t);
let indicator_n: (int, int) => list(Virtual_dom.Vdom.Node.t);
/* [shown]: the slides a crumb may offer */
let indicator_select:
  (
    ~signal: int => Virtual_dom.Vdom.Effect.t(unit),
    ~shown: int => bool=?,
    int,
    list(SlidePath.t)
  ) =>
  list(Virtual_dom.Vdom.Node.t);
