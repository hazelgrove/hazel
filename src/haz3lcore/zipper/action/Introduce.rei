/* Whether the indicated hole offers Introduce in the menu. */
let can_introduce: option(Language.Info.t) => bool;
module type Introducable = {
  type t;
  let parse: Segment.t => t;
  let is_hole: t => bool;
  let introduce: Language.Typ.t => option((t, Language.Id.t, bool));
  let to_segment: (~settings: ExpToSegment.Settings.t, t, bool) => Segment.t;
};
module IntroducePat: {
  type t = Language.Pat.t;
  let parse: Segment.t => t;
  let is_hole: t => bool;
  let introduce: Language.Typ.t => option((t, Language.Id.t, bool));
  let to_segment: (~settings: ExpToSegment.Settings.t, t, bool) => Segment.t;
};
module IntroduceExp: {
  type t = Language.Exp.t;
  let parse: Segment.t => t;
  let is_hole: t => bool;
  let introduce: Language.Typ.t => option((t, Language.Id.t, bool));
  let to_segment: (~settings: ExpToSegment.Settings.t, t, bool) => Segment.t;
};
module Make:
  (Introducable) =>
   {
    let introduce: (Zipper.t, Language.Typ.t) => option(Zipper.t);
  };
let introduce: (option(Language.Info.t), Zipper.t) => option(Zipper.t);
