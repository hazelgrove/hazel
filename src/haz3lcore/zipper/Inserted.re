open Util;

/* One independently writable insertion. Site is the term where we asked,
   place is a side of a term (a field, for example). The pieces in text
   share their ids with the ones currently in the zipper. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type origin =
  | TypeArguments
  | ExpectedLabel;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  site: Id.t,
  place: (Id.t, Direction.t),
  text: Base.segment,
  origin,
};

let ids = groups =>
  List.concat_map(groups, ~f=g => Segment.IDs.all(g.text)) |> Id.Set.of_list;

let erase = (groups, seg) =>
  switch (groups) {
  | [] => seg
  | _ =>
    let marked = ids(groups);
    Segment.map_deep(
      List.filter(~f=p => !Id.Set.mem(marked, Piece.id(p))),
      seg,
    );
  };
