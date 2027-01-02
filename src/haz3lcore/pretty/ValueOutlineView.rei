open Virtual_dom.Vdom;
let mk:
  (
    ~tabbable: bool=?,
    ~view_inline: 'source => Node.t=?,
    ~change: (string, ValueOutline.choice) => Effect.t(unit),
    ~view_seg: Segment.t => Node.t,
    ValueOutline.out('source)
  ) =>
  Node.t;
