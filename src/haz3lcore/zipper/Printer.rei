let invocations:
  (
    ~refractors: list((Id.t, Refractors.entry))=?,
    ~projector_to_segment: Base.projector => Segment.t=?,
    Segment.t
  ) =>
  Segment.t;
let measured_no_projectors:
  (~projector_to_segment: Base.projector => Segment.t=?, Segment.t) =>
  Measured.t;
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
/* The selected characters, and the text of all the pieces that they are in.
   [printed] is the selection's content as it should be printed. */
let selected_text:
  (
    ~holes: string=?,
    ~concave_holes: string=?,
    ~refractors: Zipper.Refractor.RefractorList.t,
    ~printed: Segment.t=?,
    Zipper.t
  ) =>
  (string, string);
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
