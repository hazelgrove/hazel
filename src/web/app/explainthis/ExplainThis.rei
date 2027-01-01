let memo_parse: Core.Memo.fn(string, option(Haz3lcore.Zipper.t));
let mk_translation_doc:
  (~globals: Globals.t, ~inject: ExplainThisUpdate.update => 'a, Omd.doc) =>
  (list(Util.WebUtil.Node.t), ColorSteps.t);
let mk_translation:
  (~globals: Globals.t, ~inject: ExplainThisUpdate.update => 'a, string) =>
  (list(Util.WebUtil.Node.t), ColorSteps.t);
/* An explanation's rendered text, with its feedback buttons when enabled,
   and the colors of the terms it links to. */
let mk_explanation:
  (
    ~globals: Globals.t,
    ~inject: ExplainThisUpdate.update => Ui_effect.t(unit),
    ExplainThisForm.group_id,
    ExplainThisForm.form_id,
    string,
    ExplainThisModel.t
  ) =>
  (Util.WebUtil.Node.t, ColorSteps.t);
type doc = {
  group: ExplainThisForm.group,
  form: ExplainThisForm.form,
  options: list((ExplainThisForm.form_id, Haz3lcore.Segment.t)),
  explanation: string,
  colorings: list((Language.Id.t, Language.Id.t)),
  color_map: option(ColorSteps.t),
};
type decision =
  | NoDoc
  | Prose(string)
  | Markdown(string)
  | DrvSyntax(Haz3lcore.Segment.t, string)
  | Projected(Language.ProjectorKind.t, string)
  | Doc(doc);
type decision_deduction = {
  group: ExplainThisForm.group,
  form: ExplainThisForm.form_id,
  explanation: string,
};
type info_deduction = option(DrvGrading.VerifiedTree.info);
let narrow_color_map:
  (
    ~globals: Globals.t,
    ~mode: EditorMode.t,
    ~tutorial_reference_available: bool,
    unit => ColorSteps.colorMap
  ) =>
  option(ColorSteps.colorMap);
let get_color_map_deduction:
  (
    ~globals: Globals.t,
    ~mode: EditorMode.t,
    ~tutorial_reference_available: bool,
    ~explainThisModel: ExplainThisModel.t,
    info_deduction
  ) =>
  option(ColorSteps.colorMap);
/* ~indicated: the indicated tile, which picks the labeled entry whose `=`
   it is
   ~projector: the projector that the caret is on. One that covers code is
   explained itself, not the code. */
let decide:
  (
    ~docs: ExplainThisModel.t,
    ~indicated: option(Util.Id.t),
    ~projector: option(Haz3lcore.Base.projector),
    option(Language.Statics.Info.t)
  ) =>
  decision;
let color_map_of: (~globals: Globals.t, decision) => ColorSteps.t;
let get_color_map:
  (
    ~globals: Globals.t,
    ~mode: EditorMode.t,
    ~tutorial_reference_available: bool,
    ~explainThisModel: ExplainThisModel.t,
    ~indicated: option(Util.Id.t),
    ~projector: option(Haz3lcore.Base.projector),
    option(Language.Statics.Info.t)
  ) =>
  option(ColorSteps.colorMap);
type info = {
  cursor: option(Language.Statics.Info.t),
  /* The indicated tile, which picks a labeled entry out of its tuple */
  indicated: option(Util.Id.t),
  /* The projector that the caret is on */
  projector: option(Haz3lcore.Base.projector),
  deduction: info_deduction,
};
let view_empty: (~globals: Globals.t) => Virtual_dom.Vdom.Node.t;
let view:
  (
    ~globals: Globals.t,
    ~inject: ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ~explainThisModel: ExplainThisModel.t,
    info
  ) =>
  Virtual_dom.Vdom.Node.t;
