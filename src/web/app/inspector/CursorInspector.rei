/* The cursor inspector: the bar describing the term at the cursor -- its
   class, type and any error. Each sort-specific view renders that
   description for a given info on its own. */

let status: Virtual_dom.Vdom.Node.t;
let announcer:
  unit =>
  (
    (~editor_key: string, Cursor.cursor('a)) => Util.AfterLayout.read,
    Util.AfterLayout.write,
  );

/* One type in an inspector message, without the surrounding prose. */
let view_type:
  (
    ~globals: Globals.t,
    ~ctx: Language.Ctx.t,
    ~together: list(Language.Typ.t)=?,
    ~of_constructor: bool=?,
    Language.Typ.t
  ) =>
  Virtual_dom.Vdom.Node.t;

let exp_view:
  (~globals: Globals.t, ~show_type_colon: bool=?, Language.Info.exp) =>
  Virtual_dom.Vdom.Node.t;

let pat_view:
  (~globals: Globals.t, ~show_type_colon: bool=?, Language.Info.pat) =>
  Virtual_dom.Vdom.Node.t;

let typ_view:
  (~globals: Globals.t, Language.Info.typ) => Virtual_dom.Vdom.Node.t;

let mod_view:
  (
    ~globals: Globals.t,
    ~ctx: Language.Ctx.t,
    Language.Cls.t,
    ~user_term: Language.Mod.t,
    ~marks: list(Language.Mark.t),
    ~ty: option(Language.Typ.t)
  ) =>
  Virtual_dom.Vdom.Node.t;

let sig_view:
  (~globals: Globals.t, Language.Info.sig_) => Virtual_dom.Vdom.Node.t;

let tpat_view:
  (
    ~globals: Globals.t,
    ~ctx: Language.Ctx.t,
    Language.Cls.t,
    ~marks: list(Language.Mark.t),
    ~message: option(Language.Message.t)
  ) =>
  Virtual_dom.Vdom.Node.t;

let warning_view:
  (~in_sidebar: bool, list(Language.Warning.list_item)) =>
  Virtual_dom.Vdom.Node.t;

let label_info_view:
  (~globals: Globals.t, Language.Info.label) => Virtual_dom.Vdom.Node.t;

let mpat_view:
  (Language.Cls.t, Language.MPat.t, list(Language.Mark.t)) =>
  Virtual_dom.Vdom.Node.t;

let view:
  (~globals: Globals.t, Cursor.cursor(Editors.Update.t)) =>
  Virtual_dom.Vdom.Node.t;

/** The info the bar describes: the implied hole's when quiver is on, else
    the cursor's. Exported for Test_ImpliedHole. */
let info_for_view:
  (~quiver: bool, Cursor.cursor('action)) => option(Language.Info.t);
