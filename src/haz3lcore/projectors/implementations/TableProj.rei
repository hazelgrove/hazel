let error_message: string;
let table_of:
  Language.Any.t =>
  option((list(Language.LabeledTuple.label), list(list(Language.Exp.t))));
let get:
  ProjectorBase.info =>
  option((list(Language.LabeledTuple.label), list(list(Language.Exp.t))));
let table:
  (
    ProjectorBase.info,
    ~parent: ProjectorBase.external_action => Ui_effect.t(unit),
    (list(Language.LabeledTuple.label), list(list(Language.Exp.t))),
    ~view_seg: (Language.Sort.t, Segment.t) => Virtual_dom.Vdom.Node.t
  ) =>
  Virtual_dom.Vdom.Node.t;
module M: ProjectorBase.Projector;
