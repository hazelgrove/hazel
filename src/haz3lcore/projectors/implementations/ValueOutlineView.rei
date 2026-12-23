/* Draws a ValueOutline layout, with its heads: what a click acts on, and
   Enter or Space when `tabbable` makes them Tab stops. The keys do `on_key`
   first, for what the press of a click does outside. `on_fold` gets the
   path of a group and whether to open it, `on_show` the path of a sequence
   and how many items to show. */
let mk:
  (
    ~tabbable: bool,
    ~on_key: unit => Ui_effect.t(unit),
    ~on_fold: (string, bool) => Ui_effect.t(unit),
    ~on_show: (string, int) => Ui_effect.t(unit),
    ~view_seg: Segment.t => Virtual_dom.Vdom.Node.t,
    ValueOutline.drawn
  ) =>
  Virtual_dom.Vdom.Node.t;
