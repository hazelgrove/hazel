open Haz3lcore;
open Language;
open Virtual_dom.Vdom;

/* State belongs to this use of the type. An edit replacing the type
   drops its choices, even if its first few labels happen to be the same. */
type place =
  | Bar
  | Context(Id.t)
  | Probe(Id.t)
  | Scope({
      key: string,
      width: int,
      rows: int,
      budget: int,
      modules: bool,
      reveal: Id.Set.t,
    })
  | Panel(string, int, int)
  | Comparison(string, int, int, OutlineDifference.side, Typ.t);
let comparison_open: (Typ.t, Typ.t) => ref(bool);
let in_editor: string => unit;
type activate = (Ctx.t, Typ.t) => list(Attr.t);
let mk:
  (
    ~globals: Globals.t,
    ~settings: ExpToSegment.Settings.t,
    ~ctx: Ctx.t,
    ~place: place,
    ~original: Typ.t,
    ~view_inline: (~activate: activate, (Ctx.t, Typ.t)) => Node.t,
    ~view_seg: Segment.t => Node.t,
    Typ.t
  ) =>
  Node.t;
