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
/* The names of types that are shown near each other, as the rows of a list,
   where the ctx is in scope: made once, for [~beside] of each. */
let names_beside:
  (~globals: Globals.t, Language.Ctx.t, list(Language.Typ.t)) =>
  Language.Typ.names;
/* View a type where [~ctx] is in scope, among the types shown with it
   ([~together]), and near it ([~beside]): a type
   variable whose written name would mean another binding there is tagged
   (Typ.show_vars_in), and one that the program binds gets the attributes that
   [~link] gives for its site. [~left_out]: the variables of a `poly` that is
   left out of the type: one that is tagged has a tooltip that says so. */
let view_typ_shown:
  (
    ~globals: Globals.t,
    ~settings: Haz3lcore.ExpToSegment.Settings.t,
    ~ctx: Language.Ctx.t,
    ~together: list(Language.Typ.t),
    ~beside: Language.Typ.names=?,
    ~link: Util.Id.t => list(Virtual_dom.Vdom.Attr.t)=?,
    ~left_out: list(Language.TyVar.t),
    Language.Typ.t
  ) =>
  Util.WebUtil.Node.t;
/* View a type by [~plain], without an outermost implicit `poly`, or, with the
   "Implicit quantifiers" setting on, with it dimmed before the type. [~plain]
   gets the ctx for what is left of the type, and the variables of a `poly` that
   is left out. [~of_constructor]: the type is a constructor's own, whose `poly`
   over its type's parameters is left out alike. */
let view_typ_with:
  (
    ~globals: Globals.t,
    ~of_constructor: bool=?,
    ~ctx: Language.Ctx.t,
    ~plain:
      (
        ~ctx: Language.Ctx.t,
        ~left_out: list(Language.TyVar.t),
        Language.Typ.t
      ) =>
      Util.WebUtil.Node.t,
    Language.Typ.t
  ) =>
  Util.WebUtil.Node.t;
/* The same for a type shown by itself. Without [~ctx], what the type would
   read as is not known, so no variable is tagged. */
let view_typ:
  (
    ~globals: Globals.t,
    ~settings: Haz3lcore.ExpToSegment.Settings.t,
    ~ctx: Language.Ctx.t=?,
    ~beside: Language.Typ.names=?,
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
