let view:
  (
    ~classes: Util.Id.t => list(string)=?,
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
    ~classes: Util.Id.t => list(string)=?,
    ~extras: Util.Id.t => option(Code.extras)=?,
    ~globals: Globals.t,
    Haz3lcore.Segment.t
  ) =>
  Util.WebUtil.Node.t;
/* What a segment is drawn with: view_segment, unless a caller draws more. */
type draw =
  (
    ~classes: Util.Id.t => list(string)=?,
    ~extras: Util.Id.t => option(Code.extras)=?,
    ~globals: Globals.t,
    Haz3lcore.Segment.t
  ) =>
  Util.WebUtil.Node.t;
/* A type to view. [of_constructor]: it is a constructor's own, whose `poly` over
   its type's parameters nobody wrote either. */
type own_typ = Haz3lcore.TypeReadings.own;
/* The names of types that are shown near each other, as the rows of a list,
   where the ctx is in scope: made once, for [~beside] of each. */
let names_beside:
  (~globals: Globals.t, Language.Ctx.t, list(own_typ)) => Language.Typ.names;
/* View a type without an outermost implicit `poly`, or, with the "Implicit
   quantifiers" setting on or where two types shown together would read the same
   without (ErrorPrint.Print.reads_alike), with it dimmed before the type. This
   decides it for the type and for those it is shown with, which are given
   whole.

   Where [~ctx] is in scope, among the types shown with it ([~together], by
   default just itself) and near it ([~beside]), a type variable whose written
   name would mean another binding there is tagged (Typ.show_vars_in), with a
   tooltip if the `poly` that is left out binds it, and one that the program
   binds gets the attributes that [~link] gives for its site. Without [~ctx],
   what the type would read as is not known: the `poly` shows, and no variable is
   tagged. The stepper, probes and results have none, and print two variables of
   one name with numbers instead (Typ.written_apart). */
let view_typ:
  (
    ~globals: Globals.t,
    ~settings: Haz3lcore.ExpToSegment.Settings.t,
    ~ctx: Language.Ctx.t=?,
    ~against: Language.Typ.t=?,
    ~together: list(Language.Typ.t)=?,
    ~beside: Language.Typ.names=?,
    ~link: Util.Id.t => list(Virtual_dom.Vdom.Attr.t)=?,
    ~decorate:
      (Util.Id.t, option(Util.Id.t)) =>
      option(list(Virtual_dom.Vdom.Attr.t))
        =?,
    ~of_constructor: bool=?,
    ~draw: draw=?,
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

let code_view_settings: Haz3lcore.ExpToSegment.Settings.t;
/* Inspector types link to the binding in the active editor. */
let view_linked_typ:
  (
    ~globals: Globals.t,
    ~settings: Haz3lcore.ExpToSegment.Settings.t=?,
    ~against: Language.Typ.t=?,
    ~ctx: Language.Ctx.t,
    ~together: list(Language.Typ.t)=?,
    ~beside: Language.Typ.names=?,
    ~decorate:
      (Util.Id.t, option(Util.Id.t)) =>
      option(list(Virtual_dom.Vdom.Attr.t))
        =?,
    ~of_constructor: bool=?,
    ~draw: draw=?,
    Language.Typ.t
  ) =>
  Util.WebUtil.Node.t;
let view_shaped:
  (
    ~extras: Util.Id.t => option(Code.extras)=?,
    ~slice: Util.Id.Set.t=?,
    ~shapes: Util.Id.t => list(list(string)),
    ~globals: Globals.t,
    Haz3lcore.Segment.t
  ) =>
  Util.WebUtil.Node.t;
let lay_out: (~width: int, Haz3lcore.Segment.t) => Haz3lcore.Segment.t;
let window_columns: Globals.t => int;
