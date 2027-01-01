let deduction_view:
  (
    ~spec: Language.RuleSpec.t,
    ~rule: option(Language.RuleImage.t),
    ~color_map: ColorSteps.t,
    ~globals: Globals.t
  ) =>
  list(Virtual_dom.Vdom.Node.t);
let rule_example_view:
  (
    ~info: option(DrvGrading.VerifiedTree.info),
    ~color_map: ColorSteps.t,
    ~globals: Globals.t
  ) =>
  Virtual_dom.Vdom.Node.t;
let mk_explanation_title: unit => Virtual_dom.Vdom.Node.t;
let premise_mismatch: ExplainThisForm.group;
