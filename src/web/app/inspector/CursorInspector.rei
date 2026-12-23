/* The cursor inspector: the bar describing the term at the cursor -- its
   class, type and any error. Each sort-specific view renders that
   description for a given info on its own. */

let exp_view:
  (
    ~globals: Globals.t,
    ~show_type_colon: bool=?,
    Language.Cls.t,
    Language.Message.t,
    Language.Info.exp
  ) =>
  Virtual_dom.Vdom.Node.t;

let pat_view:
  (
    ~globals: Globals.t,
    ~show_type_colon: bool=?,
    Language.Cls.t,
    Language.Message.t,
    Language.Info.pat
  ) =>
  Virtual_dom.Vdom.Node.t;

let typ_view:
  (
    ~globals: Globals.t,
    ~ctx: Language.Ctx.t,
    Language.Cls.t,
    ~marks: list(Language.Mark.t),
    ~message: option(Language.Message.t),
    ~warnings: list(Language.Warning.list_item)
  ) =>
  Virtual_dom.Vdom.Node.t;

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
  (
    ~globals: Globals.t,
    ~ctx: Language.Ctx.t,
    Language.Cls.t,
    ~marks: list(Language.Mark.t),
    ~member: option(Language.Sig.member)
  ) =>
  Virtual_dom.Vdom.Node.t;

let tpat_view:
  (
    ~globals: Globals.t,
    ~ctx: Language.Ctx.t,
    Language.Cls.t,
    ~marks: list(Language.Mark.t),
    ~message: option(Language.Message.t),
    ~warnings: list(Language.Warning.list_item)
  ) =>
  Virtual_dom.Vdom.Node.t;

let view:
  (~globals: Globals.t, Cursor.cursor(Editors.Update.t)) =>
  Virtual_dom.Vdom.Node.t;

/** The inspector's expanded panel, below the bar. */
let expanded_view:
  (~globals: Globals.t, Cursor.cursor(Editors.Update.t)) =>
  Virtual_dom.Vdom.Node.t;

let code_view_settings: Haz3lcore.ExpToSegment.Settings.t;

/** The info the bar describes: the implied hole's when quiver is on, else
    the cursor's. Exported for Test_ImpliedHole. */
let info_for_view:
  (~quiver: bool, Cursor.cursor('action)) => option(Language.Info.t);

/** What a type name that is not found may have meant: a module of that
    name, or an old global alias that moved into a builtin module. */
type free_type_hint =
  | ModuleTypes(list(string))
  | MovedTo(string);
let free_type_hint: (Language.Ctx.t, string) => option(free_type_hint);
