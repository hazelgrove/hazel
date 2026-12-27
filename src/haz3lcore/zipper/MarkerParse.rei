let default_implicit_hole: string;
let seg_to_text:
  (
    ~implicit_hole: string=?,
    ~refractors: list((Util.Id.t, Refractors.entry))=?,
    ~projector_to_segment: Base.projector => Segment.t=?,
    ~refractor_seg_to_seg:
      (Refractors.RefractorList.t, Segment.t) =>
      (Refractors.RefractorList.t, Segment.t)
        =?,
    Segment.t
  ) =>
  string;
let to_text:
  (
    ~implicit_hole: string=?,
    ~projector_to_segment: Base.projector => Segment.t=?,
    ~refractor_seg_to_seg:
      (Refractors.RefractorList.t, Segment.t) =>
      (Refractors.RefractorList.t, Segment.t)
        =?,
    Zipper.t
  ) =>
  string;
let of_text:
  (~implicit_hole: string=?, ~root: Sort.t, string) => option(Zipper.t);
