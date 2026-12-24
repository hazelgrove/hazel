/* The cursor inspector: the bar describing the term at the cursor -- its
   class, type and any error. Each sort-specific view renders that
   description for a given info on its own. */

/** One drawing of the views below: the bar's, on one line, or the panel's,
    whole and over lines. Built by whoever draws, and passed down, so no
    drawing sees another's state. */
type draw;

/** A drawing on one line, as the bar's: with [toggle], the bar's own,
    which the first type it prints takes. */
let bar_draw: (~toggle: Virtual_dom.Vdom.Node.t=?, unit) => draw;

let exp_view:
  (
    ~globals: Globals.t,
    ~draw: draw,
    ~show_type_colon: bool=?,
    Language.Cls.t,
    Language.Message.t,
    Language.Info.exp
  ) =>
  Virtual_dom.Vdom.Node.t;

let pat_view:
  (
    ~globals: Globals.t,
    ~draw: draw,
    ~show_type_colon: bool=?,
    Language.Cls.t,
    Language.Message.t,
    Language.Info.pat
  ) =>
  Virtual_dom.Vdom.Node.t;

let typ_view:
  (
    ~globals: Globals.t,
    ~draw: draw,
    ~ctx: Language.Ctx.t,
    Language.Cls.t,
    ~marks: list(Language.Mark.t),
    ~message: option(Language.Message.t),
    ~warnings: list(Language.Warning.list_item)
  ) =>
  Virtual_dom.Vdom.Node.t;

let tpat_view:
  (
    ~globals: Globals.t,
    ~draw: draw,
    ~ctx: Language.Ctx.t,
    /* the binder itself: an alias's definition is read where it binds */
    ~binder: Language.TPat.t,
    Language.Cls.t,
    ~marks: list(Language.Mark.t),
    ~message: option(Language.Message.t),
    ~warnings: list(Language.Warning.list_item)
  ) =>
  Virtual_dom.Vdom.Node.t;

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
