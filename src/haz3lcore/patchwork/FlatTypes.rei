module Flat: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type tile = {
    id: Util.Id.t,
    label: Label.t,
    mold: Mold.t,
    shards: list(int),
    children: list(list(Util.Id.t)),
  };
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type projector = {
    id: Util.Id.t,
    kind: string,
    syntax: Util.Id.t,
    model: string,
  };
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type piece =
    | Tile(tile)
    | Grout(Grout.t)
    | Secondary(Secondary.t)
    | Projector(projector);
};
module Doc: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = Util.Id.Map.t(Flat.piece);
  let singleton: (Util.Id.t, Flat.piece) => t;
  let set: (t, ~key: Util.Id.t, ~data: Flat.piece) => t;
  let find: (t, Util.Id.t) => option(Flat.piece);
  let length: t => int;
  let iter: (t, ~f: Flat.piece => unit) => unit;
  let add_all:
    (
      t,
      t,
      ~combine: (~key: Util.Id.t, Flat.piece, Flat.piece) => Flat.piece
    ) =>
    t;
  let union_all: list(t) => t;
};
