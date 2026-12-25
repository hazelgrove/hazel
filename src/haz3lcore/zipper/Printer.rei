let measured_no_projectors: Segment.t => Measured.t;
/* Insert a string into one of the printed rows, at a column. A point past
   the last row changes nothing. */
let insert_string: (string, Measured.Point.t, list(string)) => list(string);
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
   [shown]: the zipper holds a result, not a program (see CutTypes). */
let copied_segment: (~shown: bool=?, ZipperBase.t) => Segment.t;
let selected_text:
  (
    ~holes: string=?,
    ~refractors: list((Id.t, Refractors.entry))=?,
    ZipperBase.t
  ) =>
  string;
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
