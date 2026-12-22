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

/* Remold every generation, outermost first, each at the sort the one around
 * it asks for. The ancestor is remolded in place among its siblings, with
 * a hole for the child the caret is in. */
let remold = (root: Sort.t, ancs: t): t =>
  List.fold_right(
    ~f=
      ((a, (pre, suf)): generation, outer) => {
        let seg = pre @ [Piece.Tile(Ancestor.zip([], a)), ...suf];
        switch (
          Segment.remold(seg, sort(root, outer))
          |> ListUtil.split_n(List.length(pre))
        ) {
        | (pre, [Piece.Tile(t), ...suf]) => [
            (Ancestor.unzip(t, a), (pre, suf)),
            ...outer,
          ]
        | (_, [] | [Grout(_) | Secondary(_) | Projector(_), ..._]) =>
          failwith("Ancestors.remold: remolding keeps every piece")
        };
      },
    ~init=empty,
    ancs,
  );

/* Rescan what follows each ancestor. */
let rescan: t => t =
  List.map(~f=((a, (pre, suf)): generation) =>
    (a, (pre, Segment.rescan_deep(suf)))
  );

let regrout = (ancs: t) =>
  List.fold_right(
    ~f=
      ((a, sibs): generation, regrouted) => {
        let regrouted = regrouted;
        let ((pre, l, trim_l), (trim_r, r, suf)) = Siblings.regrout(sibs);
        let (l', r') = Tuple2.map(Ancestor.nibs(a), ~f=Nib.shape);
        let trim_l = Segment.Trim.regrout((l, l'), trim_l);
        let trim_r = Segment.Trim.regrout((r', r), trim_r);
        let pre = pre @ Segment.Trim.to_seg(trim_l);
        let suf = Segment.Trim.to_seg(trim_r) @ suf;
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
