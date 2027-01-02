let make:
  (
    ~text: Segment.t => string,
    ~print: (~inline: bool, Language.Any.t) => Segment.t,
    ~show_implicit_quantifiers: bool,
    Language.Exp.t
  ) =>
  ValueOutline.node(unit);
