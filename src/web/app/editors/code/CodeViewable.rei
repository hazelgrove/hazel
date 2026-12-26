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
/* View a type where [~ctx] is in scope, among the types shown with it
   ([~together]): a type variable whose written name would mean another
   binding there is tagged (Typ.show_vars_in), and one that the program binds
   gets the attributes that [~link] gives for its binder's id.
   [~implicit_tp]: the binder that view_typ_with split off. */
let view_typ_shown:
  (
    ~globals: Globals.t,
    ~settings: Haz3lcore.ExpToSegment.Settings.t,
    ~ctx: Language.Ctx.t,
    ~together: list(Language.Typ.t),
    ~link: Util.Id.t => list(Virtual_dom.Vdom.Attr.t)=?,
    ~implicit_tp: option(Language.TPat.t),
    Language.Typ.t
  ) =>
  Util.WebUtil.Node.t;
/* View a type by [~plain], hiding an outermost implicit `poly` or showing
   it dimmed before the type. It is hidden with the "Implicit quantifiers"
   setting off and without [~show_implicit]. [~plain] gets the binder that is
   shown before it, if any. [~of_constructor]: the type is a constructor's own,
   whose `poly` over its type's parameters is hidden alike. */
let view_typ_with:
  (
    ~globals: Globals.t,
    ~of_constructor: bool=?,
    ~ctx: Language.Ctx.t,
    ~show_implicit: bool,
    ~plain:
      (~implicit_tp: option(Language.TPat.t), Language.Typ.t) =>
      Util.WebUtil.Node.t,
    Language.Typ.t
  ) =>
  Util.WebUtil.Node.t;
/* The same for a type shown by itself. Without [~ctx], what the type would
   read as is not known, so nothing is hidden and no variable is tagged. */
let view_typ:
  (
    ~globals: Globals.t,
    ~settings: Haz3lcore.ExpToSegment.Settings.t,
    ~ctx: Language.Ctx.t=?,
    ~of_constructor: bool=?,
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
