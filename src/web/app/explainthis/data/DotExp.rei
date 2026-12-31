let fields:
  (~lab_id: Language.Id.t, ~tup_id: Language.Id.t) => ExplainThisForm.group;
let dot_exp:
  (~lab_id: Language.Id.t, ~tup_id: Language.Id.t) => ExplainThisForm.group;
/* `m.x`, a member of a module value. */
let module_dot_exp:
  (~member_id: Language.Id.t, ~module_id: Language.Id.t) =>
  ExplainThisForm.group;
