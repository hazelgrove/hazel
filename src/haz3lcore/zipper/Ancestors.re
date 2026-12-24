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
  pre @ [Ancestor.zip(seg, a), ...suf];
let zip = (seg: Segment.t, ancs: t) =>
  ancs |> List.fold_left(~f=zip_gen, ~init=seg);

/* Up to the innermost splice only: an edit in a splice changes nothing outside
   it. Further out, the pieces beside a projector's outermost frame are held in
   the projector's own (Ancestor.proj_anc), so that frame would seem to stand
   alone here: the argument of a livelit's `^name(...)` would get a hole as the
   function it lacks. */
let rec regrout = (ancs: t): t =>
  switch (ancs) {
  | [] => []
  | [(Splice(_) | Projector(_), _), ..._] => ancs
  | [(Tile(_) as a, sibs), ...ancs] =>
    let ((pre, l, trim_l), (trim_r, r, suf)) = Siblings.regrout(sibs);
    let (l', r') = Tuple2.map(Ancestor.nibs(a), ~f=Nib.shape);
    let trim_l = Segment.Trim.regrout((l, l'), trim_l);
    let trim_r = Segment.Trim.regrout((r', r), trim_r);
    let pre = pre @ Segment.Trim.to_seg(trim_l);
    let suf = Segment.Trim.to_seg(trim_r) @ suf;
    [(a, (pre, suf)), ...regrout(ancs)];
  };

let local_missing_shards = (ancs: t): list(Tile.t) =>
  switch (ancs) {
  | [] => []
  | [(a, _), ..._] => Ancestor.missing_middle_shards(a)
  };
