let refractor_kind_of_name: string => option(ProjectorCore.Kind.t);
let refractor_kind_of_token: string => option(ProjectorCore.Kind.t);
let is_refractor_trigger: string => bool;
let of_refractor_trigger: string => ProjectorCore.Kind.t;
let refractor_model_of_opt: (ProjectorCore.Kind.t, string) => option(string);
let refractor_opt_of_model: (ProjectorCore.Kind.t, string) => option(string);
let refractor_of_invoke_token:
  string => option((ProjectorCore.Kind.t, option(string)));
let exp_to_seg: (~already_paren: bool=?, Language.Exp.t) => Segment.t;
let invoked_projector: (string, Segment.t) => option(Piece.t);
let apply_refractors: (list((Util.Id.t, string)), Zipper.t) => Zipper.t;
let is_invoke_tile: (Token.t => bool, Tile.t) => bool;
let expand_projector: Zipper.t => option(Zipper.t);
let refractor_to_invoke:
  (~model: string=?, ProjectorCore.Kind.t, Segment.t) => Segment.t;
let refractor_to_invoke_text: (ProjectorCore.Kind.t, Segment.t) => Segment.t;
let projector_to_invoke: Base.projector => Segment.t;
let expand_livelit: (~ctx: Language.Ctx.t, Zipper.t) => option(Zipper.t);
let insert: (~ci: option(Language.Info.t), Zipper.t) => Zipper.t;
let destruct: Zipper.t => option(Zipper.t);
let refractor_seg_to_seg_with:
  (
    ~wrapper: (Zipper.Refractor.entry, Segment.t) => Segment.t,
    Zipper.Refractor.RefractorList.t,
    Segment.t
  ) =>
  (Zipper.Refractor.RefractorList.t, Segment.t);
let refractor_seg_to_seg:
  (Zipper.Refractor.RefractorList.t, Segment.t) =>
  (Zipper.Refractor.RefractorList.t, Segment.t);
let refractor_seg_to_seg_text:
  (Zipper.Refractor.RefractorList.t, Segment.t) =>
  (Zipper.Refractor.RefractorList.t, Segment.t);
