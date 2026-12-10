let exp_show:
  (Language.Drv.Exp.t, ~color_map: ColorSteps.t, ~globals: Globals.t) =>
  Virtual_dom.Vdom.Node.t;
let test_show:
  (
    Language.RuleFormula.t(bool),
    ~color_map: ColorSteps.t,
    ~globals: Globals.t
  ) =>
  Virtual_dom.Vdom.Node.t;
let copy_color_map_of_specceds:
  (list(Language.RuleVerify.specced), ColorSteps.t) => ColorSteps.t;
let copy_color_map:
  (Language.RuleVerify.failure, ColorSteps.t) => ColorSteps.t;
let conclusion_view:
  (~spec: Language.Drv.Exp.t, ~color_map: ColorSteps.t, ~globals: Globals.t) =>
  Virtual_dom.Vdom.Node.t;
let rule_to_label: option(Language.RuleImage.t) => string;
let label_view: (~label: string) => Virtual_dom.Vdom.Node.t;
let premises_view:
  (
    ~spec: Language.RuleSpec.t,
    ~rule: option(Language.RuleImage.t),
    ~color_map: ColorSteps.t,
    ~globals: Globals.t
  ) =>
  Virtual_dom.Vdom.Node.t;
let deduction_view:
  (
    ~spec: Language.RuleSpec.t,
    ~rule: option(Language.RuleImage.t),
    ~color_map: ColorSteps.t,
    ~globals: Globals.t
  ) =>
  list(Virtual_dom.Vdom.Node.t);
let rule_example_view_of_info:
  (
    ~info: DrvGrading.VerifiedTree.info,
    ~color_map: ColorSteps.t,
    ~globals: Globals.t
  ) =>
  Virtual_dom.Vdom.Node.t;
let rule_example_view:
  (
    ~info: option(DrvGrading.VerifiedTree.info),
    ~color_map: ColorSteps.t,
    ~globals: Globals.t
  ) =>
  Virtual_dom.Vdom.Node.t;
let mk_explanation_title: unit => Virtual_dom.Vdom.Node.t;
let premise_mismatch: ExplainThisForm.group;
