[@deriving (show({ with_path: false }), sexp, yojson)]
type update =
  | SpecificityOpen(bool)
  | ToggleExplanationFeedback(
      ExplainThisForm.group_id,
      ExplainThisForm.form_id,
      ExplainThisModel.feedback_option,
    )
  | ToggleExampleFeedback(
      ExplainThisForm.group_id,
      ExplainThisForm.form_id,
      ExplainThisForm.example_id,
      ExplainThisModel.feedback_option,
    )
  | UpdateGroupSelection(ExplainThisForm.group_id, ExplainThisForm.form_id);
let set_update: (ExplainThisModel.t, update) => Updated.t(ExplainThisModel.t);
