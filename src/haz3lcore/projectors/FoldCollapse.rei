type content =
  | Folded
  | Hole
  | Open;
type region = {
  sort: Sort.t,
  contents: Segment.t,
};
let go: (~keep: Id.Set.t=?, ZipperBase.t) => ZipperBase.t;
