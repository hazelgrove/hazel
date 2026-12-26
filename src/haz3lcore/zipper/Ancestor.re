open Util;
open Poly;

exception Empty_shard_affix;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type step = int;

/* A tile around the caret: the caret is in one of the tile's children. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type tile_anc = {
  [@equal (_, _) => true]
  id: Id.t,
  form: Form.t,
  sort: Sort.t,
  shards: (list(int), list(int)),
  children: (list(Segment.t), list(Segment.t)),
};

/* A projector around the caret, which is in one of its splices. Its whole
 * syntax is [before], the splice the caret is in (zipped from the frames
 * below), and [after]; its other pieces, other splices among them, are in
 * those two. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type proj_anc = {
  [@equal (_, _) => true]
  id: Id.t,
  kind: ProjectorCore.Kind.t,
  model: string,
  before: Segment.t,
  after: Segment.t,
};

/* A splice around the caret: the caret is in its content, which is edited
 * as a program of its own. The projector holding it is a frame further
 * up. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type splice_anc = {
  [@equal (_, _) => true]
  id: Id.t,
  sort: Sort.t,
};

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  | Tile(tile_anc)
  | Projector(proj_anc)
  | Splice(splice_anc);

let id: t => Id.t =
  fun
  | Tile(a) => a.id
  | Projector(a) => a.id
  | Splice(a) => a.id;

let is_tile: t => option(tile_anc) =
  fun
  | Tile(a) => Some(a)
  | Projector(_)
  | Splice(_) => None;

let is_splice: t => option(splice_anc) =
  fun
  | Splice(a) => Some(a)
  | Tile(_)
  | Projector(_) => None;

let label = (a: tile_anc): FormLabel.t => Form.label_of(a.form);
let mold = (a: tile_anc): Mold.t => Form.mold_of(a.form, a.sort);

// TODO(d) revisit naming w.r.t. outer vs inner shards
let l_shard = (a: tile_anc) =>
  List.hd(fst(a.shards)) |> OptUtil.get_or_raise(Empty_shard_affix);
let r_shard = (a: tile_anc) =>
  List.last(snd(a.shards)) |> OptUtil.get_or_raise(Empty_shard_affix);

let nibs = (a: t): (Nib.t, Nib.t) =>
  switch (a) {
  | Tile(a) =>
    let (l, _) = Mold.nibs(~index=l_shard(a), mold(a));
    let (_, r) = Mold.nibs(~index=r_shard(a), mold(a));
    (l, r);
  /* A projector or a splice is convex from outside. */
  | Projector(_)
  | Splice(_) =>
    Nib.(
      {
        shape: Convex,
        sort: Any,
      },
      {
        shape: Convex,
        sort: Any,
      },
    )
  };

/* The piece a frame is, around the child segment the caret is in: a tile
 * around one of its children, a splice around its content, or a projector
 * around its syntax, of which the child is the part between [before] and
 * [after]. */
let zip = (child: Segment.t, a: t): Piece.t =>
  switch (a) {
  | Tile({ id, form, sort, shards, children }) =>
    Base.Tile({
      id,
      form,
      sort,
      shards: fst(shards) @ snd(shards),
      children: fst(children) @ [child, ...snd(children)],
    })
  | Splice({ id, _ }) => Piece.mk_splice(~id, child)
  | Projector({ id, kind, model, before, after }) =>
    Base.Projector(
      ProjectorCore.mk(~id, kind, before @ child @ after, model),
    )
  };

let sort = (a: t): Sort.t =>
  switch (a) {
  | Tile(a) =>
    let (pre, _suf) = a.shards;
    switch (ListUtil.split_last_opt(pre)) {
    | Some((_, i)) =>
      let (_, l) = Mold.nibs(~index=i, mold(a));
      /* Use the right nib of the last left shard: this is the
       * sort of the child immediately after the caret's left
       * boundary. Correct even when shards are missing between
       * the left and right boundaries (e.g. partial let...in
       * without =), where checking both nibs would disagree
       * and previously fell back to Any. */
      l.sort;
    | None => raise(Empty_shard_affix)
    };
  | Projector(_) => Sort.Any
  | Splice({ sort, _ }) => sort
  };

/* The siblings a frame's own shards and children make. A projector or a
 * splice is entered and left whole, so it has none. */
let disassemble = (a: t): Siblings.t =>
  switch (a) {
  | Tile({ id, form, sort, shards, children: (kids_l, kids_r) }) =>
    let (shards_l, shards_r) =
      shards
      |> Tuple2.map(~f=Tile.split_shards(id, form, sort))
      |> Tuple2.map(~f=List.map(~f=Tile.to_piece));
    let flatten = (shards, kids) =>
      Aba.mk(shards, kids) |> Aba.join(p => [p], Fn.id) |> List.concat;
    (flatten(shards_l, kids_l), flatten(shards_r, kids_r));
  | Projector(_)
  | Splice(_) => (Segment.empty, Segment.empty)
  };

let missing_middle_shards = (a: t): list(Tile.t) =>
  switch (a) {
  | Tile(a) =>
    let (shards_l, shards_r) = a.shards;
    let last_l =
      List.last(shards_l) |> OptUtil.get_or_raise(Empty_shard_affix);
    let first_r =
      List.hd(shards_r) |> OptUtil.get_or_raise(Empty_shard_affix);
    let ls = List.init(first_r - last_l - 1, ~f=i => last_l + i + 1);
    Tile.split_shards(a.id, a.form, a.sort, ls);
  | Projector(_)
  | Splice(_) => []
  };

let reassemble = (match_l: Aba.t(Tile.t, Segment.t) as 'm, match_r: 'm): t => {
  // TODO(d) bit hacky, need to do a flip/orientation pass
  // let match_l = Aba.map_b(Segment.rev, match_l);
  let (t_l, t_r) = Tile.(reassemble(match_l), reassemble(match_r));
  assert(t_l.id == t_r.id);
  Tile({
    id: t_l.id,
    form: t_l.form,
    sort: t_l.sort,
    shards: (t_l.shards, t_r.shards),
    children: (t_l.children, t_r.children),
  });
};
