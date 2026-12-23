let view:
  (
    ~extras: Util.Id.t => option(Code.extras)=?,
    ~globals: Globals.t,
    ~measured: Haz3lcore.Measured.t,
    ~term_data: Haz3lcore.TermData.t,
    ~buffer_ids: list(Util.Id.t),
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
/* A type that is of no place in the program, with the builtins in scope. */
let view_typ:
  (
    ~globals: Globals.t,
    ~settings: Haz3lcore.ExpToSegment.Settings.t,
    Language.Typ.t
  ) =>
  Util.WebUtil.Node.t;
/* A type as it reads where [ctx] is in scope, among the types shown with it,
   [together] (by default just itself; see Naming.show). Each type variable the
   program binds is a link to where it is bound. */
let view_typ_at:
  (
    ~globals: Globals.t,
    ~settings: Haz3lcore.ExpToSegment.Settings.t,
    ~ctx: Language.Ctx.t,
    ~together: list(Language.Typ.t)=?,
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
