module C = Language.BuiltinsADT.Color;
module M: ProjectorBase.Projector;

module Literal: {
  [@deriving (show, eq)]
  type literal =
    | LOklch(float, float, float)
    | LRgb(int, int, int);
  let of_any: Language.Any.t => option(literal);
  let put: (ProjectorBase.info, literal) => Base.segment;
};
