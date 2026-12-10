let dot_example_1: ExplainThisForm.example;
let dot_example_2: ExplainThisForm.example;
let tup: Language.Exp.t;
let lab: Language.Exp.t;
let dot_coloring_ids:
  (~tup_id: Language.Id.t, ~lab_id: Language.Id.t) =>
  list((Language.Id.t, Language.Id.t));
let syntactic_form: Language.Exp.t;
let dot_exp_segment: Haz3lcore.Segment.t;
let dot_exp_form:
  (~lab_id: Language.Id.t, ~tup_id: Language.Id.t) => ExplainThisForm.form;
let dot_exp:
  (~lab_id: Language.Id.t, ~tup_id: Language.Id.t) => ExplainThisForm.group;
