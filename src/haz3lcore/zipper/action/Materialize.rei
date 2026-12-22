let all:
  (
    ~skip: Piece.t => bool=?,
    ~kept: SpaceNormalize.junction => bool=?,
    Zipper.t,
    ~root: Sort.t
  ) =>
  Zipper.t;
let one: (Zipper.t, ~root: Sort.t, Util.Id.t) => option(Zipper.t);
