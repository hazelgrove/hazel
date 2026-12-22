let view:
  (
    ~extras: Util.Id.t => option(Code.extras)=?,
    ~globals: Globals.t,
    ~measured: Haz3lcore.Measured.t,
    ~term_data: Haz3lcore.TermData.t,
    ~ghost_marks: list((Util.Id.t, option(int)))=?,
    ~typed_lens: list(((Util.Id.t, int), int))=?,
    ~shape_map: Haz3lcore.ProjectorCore.Shape.Map.t,
    ~refractor_rows: Util.Id.Map.t(int),
    ~refine_sort: (Haz3lcore.Id.t, Haz3lcore.Sort.t) => Haz3lcore.Sort.t=?,
    Haz3lcore.Segment.t
  ) =>
  Util.WebUtil.Node.t;
let view_segment:
  (
    ~extras: Util.Id.t => option(Code.extras)=?,
    ~globals: Globals.t,
    Haz3lcore.Segment.t
  ) =>
  Util.WebUtil.Node.t;
let view_typ:
  (
    ~globals: Globals.t,
    ~settings: Haz3lcore.ExpToSegment.Settings.t,
    Language.Typ.t
  ) =>
  Util.WebUtil.Node.t;
let view_any:
  (
    ~globals: Globals.t,
    ~settings: Haz3lcore.ExpToSegment.Settings.t,
    Language.Any.t
  ) =>
  Util.WebUtil.Node.t;
