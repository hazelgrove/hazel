/* How the elements for the part at a path are marked: `data-fold` on the part
   and `data-fold-head` on its heads. */
let path_attr: ValueOutline.path => string;

/* Draws a ValueOutline layout, with its heads: what a click acts on, and
   Enter or Space when `tabbable` makes them Tab stops. The keys do `on_key`
   first, for what the press of a click does outside. `on_fold` gets the
   path of a group and whether to open it, `on_show` the path of a sequence
   and how many items to show. When `read_only` is true, heads draw their
   tokens as plain text with no controls, carets, or handlers. */
let mk:
  (
    ~read_only: bool=?,
    ~tabbable: bool,
    ~on_key: unit => Ui_effect.t(unit),
    ~on_fold: (ValueOutline.path, bool) => Ui_effect.t(unit),
    ~on_show: (ValueOutline.path, int) => Ui_effect.t(unit),
    ~view_seg: Segment.t => Virtual_dom.Vdom.Node.t,
    ValueOutline.drawn
  ) =>
  Virtual_dom.Vdom.Node.t;
