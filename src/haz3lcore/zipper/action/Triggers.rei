let is_refractor_trigger: string => bool;
let is_refractor_invoke: Tile.t => bool;
let refractor_of_invoke_token:
  string => option((ProjectorCore.Kind.t, option(string)));
let invoked_projector: (string, Segment.t) => option(Piece.t);
let apply_refractors: (list((Util.Id.t, string)), Zipper.t) => Zipper.t;
let refractor_to_invoke:
  (~model: string=?, ProjectorCore.Kind.t, Segment.t) => Segment.t;
let refractor_model_of_opt: (ProjectorCore.Kind.t, string) => option(string);
let refractor_opt_of_model: (ProjectorCore.Kind.t, string) => option(string);
let refractor_to_invoke_text: (ProjectorCore.Kind.t, Segment.t) => Segment.t;
let projector_to_invoke: Base.projector => Segment.t;
let expand_projector:
  (
    ~file_end: unit => bool=?,
    ~on_projector: (Util.Id.t, Util.Id.t) => unit=?,
    Zipper.t
  ) =>
  option(Zipper.t);
let insert:
  (
    ~file_end: unit => bool,
    ~on_projector: (Util.Id.t, Util.Id.t) => unit=?,
    ~ci: option(Language.Info.t),
    Zipper.t
  ) =>
  Zipper.t;
let destruct: Zipper.t => option(Zipper.t);
let refractor_seg_to_seg_recording:
  (
    ~on_entry: Refractors.entry => unit,
    Zipper.Refractor.RefractorList.t,
    Segment.t
  ) =>
  (Zipper.Refractor.RefractorList.t, Segment.t);
let refractor_seg_to_seg:
  (Zipper.Refractor.RefractorList.t, Segment.t) =>
  (Zipper.Refractor.RefractorList.t, Segment.t);
let invocations_at:
  (~id: Id.t, Zipper.Refractor.RefractorList.t, Segment.t) =>
  (Zipper.Refractor.RefractorList.t, Segment.t);
let refractor_seg_to_seg_uncut:
  (~cut: list(Id.t), Zipper.Refractor.RefractorList.t, Segment.t) =>
  (Zipper.Refractor.RefractorList.t, Segment.t);
let refractor_seg_to_seg_text:
  (Zipper.Refractor.RefractorList.t, Segment.t) =>
  (Zipper.Refractor.RefractorList.t, Segment.t);
