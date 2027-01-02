/* Renders a segment or zipper as plain text with each probe's recorded value
   inlined at the probe, for anywhere without a DOM. `~window` selects how much of a probe's sample
   history is shown. */

/* A sample's value as one line, cut to `max_length` columns. */
let format_value:
  (~ctx: Language.Ctx.t=?, ~max_length: int=?, Language.Exp.t) => string;

let of_segment:
  (
    ~projector_to_segment: Base.projector => Segment.t=?,
    ~window: Language.Sample.Window.mode=?,
    ~info_map: Language.Statics.Map.t=?,
    ~probe_map: Language.Sample.Map.t,
    ~refractors: Zipper.Refractor.RefractorList.t,
    Segment.t
  ) =>
  string;

let of_zipper:
  (
    ~projector_to_segment: Base.projector => Segment.t=?,
    ~window: Language.Sample.Window.mode=?,
    ~info_map: Language.Statics.Map.t=?,
    ~probe_map: Language.Sample.Map.t,
    ZipperBase.t
  ) =>
  string;
