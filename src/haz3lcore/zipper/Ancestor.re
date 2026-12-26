open Util;
open Poly;

exception Empty_shard_affix;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type step = int;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  [@equal (_, _) => true]
  id: Id.t,
  form: Form.t,
  sort: Sort.t,
  shards: (list(int), list(int)),
  children: (list(Segment.t), list(Segment.t)),
};

let label = (a: t): FormLabel.t => Form.label_of(a.form);
let mold = (a: t): Mold.t => Form.mold_of(a.form, a.sort);

// TODO(d) revisit naming w.r.t. outer vs inner shards
let l_shard = a =>
  List.hd(fst(a.shards)) |> OptUtil.get_or_raise(Empty_shard_affix);
let r_shard = a =>
  List.last(snd(a.shards)) |> OptUtil.get_or_raise(Empty_shard_affix);

let nibs = (a: t) => {
  let (l, _) = Mold.nibs(~index=l_shard(a), mold(a));
  let (_, r) = Mold.nibs(~index=r_shard(a), mold(a));
  (l, r);
};

let zip = (child: Segment.t, { id, form, sort, shards, children }: t): Tile.t => {
  id,
  form,
  sort,
  shards: fst(shards) @ snd(shards),
  children: fst(children) @ [child, ...snd(children)],
};

/* The inverse of zip, also for partial tiles. The child between
   shards k and k + 1 is child k in the stored tile. */
let unzip = (k, tile: Tile.t): (Segment.t, t) => {
  let (before, rest) = ListUtil.split_n(k, tile.children);
  let (child, after) = ListUtil.split_first(rest);
  (
    child,
    {
      id: tile.id,
      form: tile.form,
      sort: tile.sort,
      shards: ListUtil.split_n(k + 1, tile.shards),
      children: (before, after),
    },
  );
};

let sort = (a: t): Sort.t => {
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
};

let disassemble =
    ({ id, form, sort, shards, children: (kids_l, kids_r) }: t): Siblings.t => {
  let (shards_l, shards_r) =
    shards
    |> Tuple2.map(~f=Tile.split_shards(id, form, sort))
    |> Tuple2.map(~f=List.map(~f=Tile.to_piece));
  let flatten = (shards, kids) =>
    Aba.mk(shards, kids) |> Aba.join(p => [p], Fn.id) |> List.concat;
  (flatten(shards_l, kids_l), flatten(shards_r, kids_r));
};

let missing_middle_shards = (a: t): list(Tile.t) => {
  let (shards_l, shards_r) = a.shards;
  let last_l =
    List.last(shards_l) |> OptUtil.get_or_raise(Empty_shard_affix);
  let first_r = List.hd(shards_r) |> OptUtil.get_or_raise(Empty_shard_affix);
  let ls = List.init(first_r - last_l - 1, ~f=i => last_l + i + 1);
  Tile.split_shards(a.id, a.form, a.sort, ls);
};

let reassemble = (match_l: Aba.t(Tile.t, Segment.t) as 'm, match_r: 'm): t => {
  // TODO(d) bit hacky, need to do a flip/orientation pass
  // let match_l = Aba.map_b(Segment.rev, match_l);
  let (t_l, t_r) = Tile.(reassemble(match_l), reassemble(match_r));
  assert(t_l.id == t_r.id);
  {
    id: t_l.id,
    form: t_l.form,
    sort: t_l.sort,
    shards: (t_l.shards, t_r.shards),
    children: (t_l.children, t_r.children),
  };
};
