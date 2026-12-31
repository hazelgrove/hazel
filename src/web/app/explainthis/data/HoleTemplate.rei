let empty_hole_template:
  ('a, string, ExplainThisForm.form_id) => ExplainThisForm.form;
let multi_hole_explanation: string => string;
let multi_hole_template:
  (string => Haz3lcore.Base.piece, string, ExplainThisForm.form_id) =>
  ExplainThisForm.form;
