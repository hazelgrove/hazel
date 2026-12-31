/* Positions in the printed text of a segment with no projectors or probes
   left standing: each is measured as its invocation. */
let measured_no_projectors:
  (~refractors: list((Id.t, Refractors.entry))=?, Segment.t) => Measured.t;
let of_segment:
  (
    ~holes: string=?,
    ~concave_holes: string=?,
    ~projector_to_segment: Base.projector => Segment.t=?,
    ~refractors: list((Id.t, Refractors.entry))=?,
    ~refractor_seg_to_seg:
      (Zipper.Refractor.RefractorList.t, Segment.t) =>
      (Zipper.Refractor.RefractorList.t, Segment.t)
        =?,
    ~caret: option((string, Measured.Point.t))=?,
    ~selection_anchor: option((string, Measured.Point.t))=?,
    Segment.t
  ) =>
  string;
/* The selection as it goes on the clipboard. A multiline comment on its
   first row moves to the clipboard's frame, where that row starts at
   column 0, so its continuation rows keep their place relative to `#`.
   [text] is all that [segment] prints unless a token was selected in part. */
type copied = {
  segment: Segment.t,
  text: string,
  is_whole: bool,
};
/* [shown]: the zipper holds a result, not a program (see CutTypes). */
let copied:
  (~holes: string=?, ~concave_holes: string=?, ~shown: bool, ZipperBase.t) =>
  copied;
let of_zipper:
  (
    ~holes: string=?,
    ~concave_holes: string=?,
    ~projector_to_segment: Base.projector => Segment.t=?,
    ~caret: string=?,
    ~selection_anchor: string=?,
    ZipperBase.t
  ) =>
  string;
