module Local: {
  module Utils: {
    let get_individual_ids_of_let:
      Language.Statics.Info.t => (Language.Id.t, Language.Id.t, Language.Id.t);
    let get_def_id_of_let: Language.Statics.Info.t => Language.Id.t;
  };
  module ViewUtils: {
    let fold_terms:
      (Zipper.t, list(Language.Id.t), ~root: Language.Sort.t) => Zipper.t;
    let is_term_folded: (TermData.t, Language.Id.t, Zipper.t) => bool;
    let collapse_terms:
      (~z: Zipper.t, ~ids: list(Language.Id.t), ~root: Language.Sort.t) =>
      Zipper.t;
    let collapse_definitions:
      (
        ~z: Zipper.t,
        ~ids: list(Language.Id.t),
        ~info_map: Language.Id.Map.t(Language.Statics.Info.t),
        ~root: Language.Sort.t
      ) =>
      Zipper.t;
  };
  let projector_to_segment: Base.projector => Segment.t;
  module Printer: {
    let print_segment: Segment.t => string;
    let print_zipper: Zipper.t => string;
    let zipper_for_agent_context:
      (~info_map: Language.Statics.Map.t=?, Editor.t, AgentContext.Model.t) =>
      Zipper.t;
    let print:
      (
        ~probe_map: Language.Sample.Map.t=?,
        ~info_map: Language.Statics.Map.t=?,
        Editor.t,
        AgentContext.Model.t
      ) =>
      string;
    let segment_for_agent_context:
      (Editor.t, AgentContext.Model.t) => Segment.t;
  };
};
module Public: {
  let print_segment: Segment.t => string;
  let print:
    (
      ~probe_map: Language.Sample.Map.t=?,
      ~info_map: Language.Statics.Map.t=?,
      Editor.t,
      AgentContext.Model.t
    ) =>
    string;
  let print_zipper: Zipper.t => string;
  let segment_for_agent_context: (Editor.t, AgentContext.Model.t) => Segment.t;
};
