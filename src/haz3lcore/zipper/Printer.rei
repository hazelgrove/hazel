let remove_projector: Piece.t => Segment.t;
let measured_no_projectors: Segment.t => Measured.t;
let insert_string: (string, Util.Point.t, list(string)) => list(string);
let add_caret:
  (
    ~caret: option((string, Util.Point.t)),
    ~selection_anchor: option((string, Util.Point.t)),
    list(string)
  ) =>
  list(string);
let add_indent: (Measured.t, string, int, string) => string;
let add_indents:
  (Segment.t, option(Measured.t), string, list(string)) => list(string);
let of_segment:
  (
    ~holes: string=?,
    ~concave_holes: string=?,
    ~projector_to_segment: Base.projector => Base.segment=?,
    ~indent: string=?,
    ~refractors: list((Util.Id.t, Refractors.entry))=?,
    ~refractor_seg_to_seg:
      (Zipper.Refractor.RefractorList.t, Base.segment) =>
      (Zipper.Refractor.RefractorList.t, Base.segment)
        =?,
    ~caret: option((string, Util.Point.t))=?,
    ~selection_anchor: option((string, Util.Point.t))=?,
    ~measured: Measured.t=?,
    ~is_single_line: bool=?,
    Segment.t
  ) =>
  string;
let selected_text:
  (
    ~holes: string=?,
    ~indent: string=?,
    ~refractors: list((Util.Id.t, Refractors.entry))=?,
    Zipper.t
  ) =>
  string;
let of_zipper:
  (
    ~holes: string=?,
    ~concave_holes: string=?,
    ~projector_to_segment: Base.projector => Base.segment=?,
    ~indent: string=?,
    ~caret: string=?,
    ~selection_anchor: string=?,
    Zipper.t
  ) =>
  string;
