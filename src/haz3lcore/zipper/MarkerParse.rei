let default_implicit_hole: string;
let seg_to_text:
  (
    ~implicit_hole: string=?,
    ~refractors: list((Util.Id.t, Refractors.entry))=?,
    Segment.t
  ) =>
  string;
let to_text: (~implicit_hole: string=?, Zipper.t) => string;
let replace_markers: (~implicit_hole: string, Segment.t) => Segment.t;
let strip_implicit_holes: (~implicit_hole: string, Zipper.t) => Zipper.t;
let of_text:
  (~implicit_hole: string=?, ~root: Sort.t, string) => option(Zipper.t);
