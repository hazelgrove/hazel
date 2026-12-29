open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type generation = (Ancestor.t, Siblings.t);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = list(generation);

let empty = [];

let parent: t => option(Ancestor.t) =
  fun
  | [] => None
  | [(parent, _), ..._] => Some(parent);

let sort = (root: Sort.t) =>
  fun
  | [] => root
  | [(a, _), ..._] => Ancestor.sort(a);

let zip_gen = (seg: Segment.t, (a, (pre, suf)): generation): Segment.t =>
  pre @ [Piece.Tile(Ancestor.zip(seg, a)), ...suf];
let zip = (seg: Segment.t, ancs: t) =>
  ancs |> List.fold_left(~f=zip_gen, ~init=seg);

let regrout = (~protect=?, ancs: t) =>
  List.fold_right(
    ~f=
      ((a, sibs): generation, regrouted) => {
        let ((pre, l, trim_l), (trim_r, r, suf)) =
          Siblings.regrout(~protect?, sibs);
        let (l', r') = Tuple2.map(Ancestor.nibs(a), ~f=Nib.shape);
        let trim_l = Segment.Trim.regrout((l, l'), trim_l);
        let trim_r = Segment.Trim.regrout((r', r), trim_r);
        let pre = pre @ Segment.Trim.to_seg(trim_l);
        let suf = Segment.Trim.to_seg(trim_r) @ suf;
        let a = {
          ...a,
          children:
            Tuple2.map(~f=Segment.inner_regrout(~protect?), a.children),
        };
        [(a, (pre, suf)), ...regrouted];
      },
    ~init=empty,
    ancs,
  );

let local_missing_shards = (ancs: t): list(Tile.t) =>
  switch (ancs) {
  | [] => []
  | [(a, _), ..._] => Ancestor.missing_middle_shards(a)
  };
