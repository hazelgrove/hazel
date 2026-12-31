open Virtual_dom.Vdom;
let mk:
  (
    ~tabbable: bool=?,
    ~change: (string, ValueOutline.choice) => Effect.t(unit),
    ~view_seg: Segment.t => Node.t,
    ValueOutline.out
  ) =>
  Node.t;
