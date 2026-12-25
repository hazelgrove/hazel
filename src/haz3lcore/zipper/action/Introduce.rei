let introduced_type: (Language.Ctx.t, Language.Typ.t) => Language.Typ.t;
let can_introduce_exp_type: Language.Typ.t => bool;
let can_introduce_pat_type: Language.Typ.t => bool;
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
    let introduce:
      (Zipper.t, Language.Typ.t, Language.Ctx.t) => option(Zipper.t);
  };
let introduce: (option(Language.Info.t), Zipper.t) => option(Zipper.t);
