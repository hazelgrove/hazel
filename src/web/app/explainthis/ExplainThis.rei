let feedback_view:
  (
    string,
    bool,
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.mouseEvent) =>
    Virtual_dom__.Effect.t(unit),
    bool,
    Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.mouseEvent) =>
    Virtual_dom__.Effect.t(unit)
  ) =>
  Util.WebUtil.Node.t;
let explanation_feedback_view:
  (
    ~inject: ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ExplainThisForm.group_id,
    ExplainThisForm.form_id,
    ExplainThisModel.t
  ) =>
  Util.WebUtil.Node.t;
let example_feedback_view:
  (
    ~inject: ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ExplainThisForm.group_id,
    ExplainThisForm.form_id,
    ExplainThisForm.example_id,
    ExplainThisModel.t
  ) =>
  Util.WebUtil.Node.t;
let code_node: string => Util.WebUtil.Node.t;
let highlight:
  (
    ~globals: Globals.t,
    ~inject: ExplainThisUpdate.update => 'a,
    list(Util.WebUtil.Node.t),
    Language.Id.t,
    ColorSteps.t
  ) =>
  (Util.WebUtil.Node.t, ColorSteps.t);
let memo_parse: Core.Memo.fn(string, option(Haz3lcore.Zipper.t));
let mk_translation_doc:
  (~globals: Globals.t, ~inject: ExplainThisUpdate.update => 'a, Omd.doc) =>
  (list(Util.WebUtil.Node.t), ColorSteps.t);
let mk_translation:
  (~globals: Globals.t, ~inject: ExplainThisUpdate.update => 'a, string) =>
  (list(Util.WebUtil.Node.t), ColorSteps.t);
let mk_explanation:
  (
    ~globals: Globals.t,
    ~inject: ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ExplainThisForm.group_id,
    ExplainThisForm.form_id,
    string,
    ExplainThisModel.t
  ) =>
  (Util.WebUtil.Node.t, ColorSteps.t);
let expander_deco:
  (
    ~globals: Globals.t,
    ~docs: ExplainThisModel.t,
    ~inject: ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ~options: list((ExplainThisForm.form_id, Haz3lcore.Segment.t)),
    ~group: ExplainThisForm.group,
    ~doc: ExplainThisForm.form,
    Haz3lcore.Editor.Model.t
  ) =>
  Virtual_dom.Vdom.Node.t;
let example_view:
  (
    ~globals: Globals.t,
    ~inject: ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ~group_id: ExplainThisForm.group_id,
    ~form_id: ExplainThisForm.form_id,
    ~examples: list(ExplainThisForm.example),
    ~model: ExplainThisModel.t
  ) =>
  list(Virtual_dom.Vdom.Node.t);
let curried_spine:
  Language.Pat.t => option((Language.Pat.t, list(Language.Pat.t)));
let bypass_parens_and_annot_pat: Language.Pat.t => Language.Pat.t;
let bypass_parens_pat: Language.Pat.t => Language.Pat.t;
let nth_rep_id:
  (list(Language.Annotated.t('a, Language.IdTagged.IdTag.t)), int) =>
  Util.Id.t;
let bypass_parens_typ: Language.Typ.t => Language.Typ.t;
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
  | Doc(doc);
type decision_deduction = {
  group: ExplainThisForm.group,
  form: ExplainThisForm.form_id,
  explanation: string,
};
type info_deduction = option(DrvGrading.VerifiedTree.info);
let decide_deduction:
  (~globals: Globals.t, ~docs: ExplainThisModel.t, info_deduction) =>
  decision_deduction;
let view_deduction:
  (
    ~globals: Globals.t,
    ~inject: ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ~docs: ExplainThisModel.t,
    ~info: info_deduction,
    decision_deduction
  ) =>
  (
    list(Util.WebUtil.Node.t),
    (list(Util.WebUtil.Node.t), ColorSteps.t),
    list(Util.WebUtil.Node.t),
  );
let color_map_deduction:
  (~globals: Globals.t, decision_deduction) => ColorSteps.t;
let narrow_color_map:
  (~globals: Globals.t, unit => ColorSteps.colorMap) =>
  option(ColorSteps.colorMap);
let get_color_map_deduction:
  (
    ~globals: Globals.t,
    ~explainThisModel: ExplainThisModel.t,
    info_deduction
  ) =>
  option(ColorSteps.colorMap);
let decide:
  (~docs: ExplainThisModel.t, option(Language.Statics.Info.t)) => decision;
let view_doc:
  (
    ~globals: Globals.t,
    ~inject: ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ~docs: ExplainThisModel.t,
    ~info: option(Language.Statics.Info.t),
    decision
  ) =>
  (
    list(Util.WebUtil.Node.t),
    (list(Util.WebUtil.Node.t), ColorSteps.t),
    list(Util.WebUtil.Node.t),
  );
let color_map_of: (~globals: Globals.t, decision) => ColorSteps.t;
let section:
  (~section_clss: string, ~title: string, list(Util.WebUtil.Node.t)) =>
  Virtual_dom.Vdom.Node.t;
let get_color_map:
  (
    ~globals: Globals.t,
    ~explainThisModel: ExplainThisModel.t,
    option(Language.Statics.Info.t)
  ) =>
  option(ColorSteps.colorMap);
type info = {
  cursor: option(Language.Statics.Info.t),
  deduction: info_deduction,
};
let view:
  (
    ~globals: Globals.t,
    ~inject: ExplainThisUpdate.update => Virtual_dom__.Effect.t(unit),
    ~explainThisModel: ExplainThisModel.t,
    info
  ) =>
  Virtual_dom.Vdom.Node.t;
