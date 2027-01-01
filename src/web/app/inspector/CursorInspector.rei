/* The cursor inspector: the bar describing the term at the cursor -- its
   class, type and any error. Each sort-specific view renders that
   description for a given info on its own. */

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

let tpat_view:
  (
    ~globals: Globals.t,
    ~ctx: Language.Ctx.t,
    ~binder: Language.TPat.t=?,
    Language.Cls.t,
    ~marks: list(Language.Mark.t),
    ~message: option(Language.Message.t)
  ) =>
  Virtual_dom.Vdom.Node.t;

let warning_view:
  (
    ~globals: Globals.t,
    ~in_sidebar: bool,
    list(Language.Warning.list_item)
  ) =>
  Virtual_dom.Vdom.Node.t;

let label_info_view: Language.Info.label => Virtual_dom.Vdom.Node.t;

let item_view: Language.Info.t => Virtual_dom.Vdom.Node.t;

let view:
  (~globals: Globals.t, Cursor.cursor(Editors.Update.t)) =>
  Virtual_dom.Vdom.Node.t;

/** The info the bar describes: the implied hole's when quiver is on, else
    the cursor's. Exported for Test_ImpliedHole. */
let info_for_view:
  (~quiver: bool, Cursor.cursor('action)) => option(Language.Info.t);

/** The panel over the bar, while the `inspector_expanded` setting is on:
    what the bar inspects, its types and terms printed whole, on several
    lines (#2674). Empty otherwise. */
let expanded_view:
  (~globals: Globals.t, Cursor.cursor(Editors.Update.t)) =>
  Virtual_dom.Vdom.Node.t;
