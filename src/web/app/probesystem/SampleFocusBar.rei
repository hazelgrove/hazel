/* The bar above the editor showing the call stack of the focused probe
   sample, one breadcrumb per frame, each a jump target. Long stacks are
   shown windowed around the focused frame. */

let view:
  (
    ~globals: Globals.t,
    ~shown: Language.Shown.t,
    ~info_map: Haz3lcore.PageStatics.t
  ) =>
  Virtual_dom.Vdom.Node.t;
