open Util;

/* Commit the virtual completion to the buffer: rebuild the zipper
 * around the materialized segment, caret re-anchored by neighbor id. The
 * whole program is put in, which the completion has put together and molded,
 * so nothing around it is left to settle. */

let rezip = (z: Zipper.t, seg: Segment.t): Zipper.t => {
  let anchor = Zipper.representative_piece(z);
  let z0: Zipper.t = {
    selection: Selection.mk([]),
    relatives: {
      siblings: ([], seg),
      ancestors: [],
    },
    caret: Outer,
    refractors: z.refractors,
  };
  switch (anchor) {
  | Some((p, d)) =>
    Move.jump_to_side_of_id(Direction.toggle(d), z0, Piece.id(p))
    |> Option.value(~default=z0)
  | None => z0
  };
};

let prepared = (z: Zipper.t): Segment.t =>
  z
  |> Zipper.clear_unparsed_buffer
  |> Zipper.unselect_and_zip(~erase_buffer=true);

/* Materialized shards splice in without lexing, so a synthesized
   delimiter can land glued to its neighbor (end|in re-lexes as one
   token). Repair spacing only at junctions touching a shard
   synthesized by completion, leaving untouched user spacing intact. */
let space_synthesized =
    (records: list(CanonicalCompletion.shard_record), seg: Segment.t)
    : Segment.t =>
  if (List.is_empty(records)) {
    seg;
  } else {
    let original_shards =
      List.fold(
        records,
        ~init=Id.Map.empty,
        ~f=(m, r: CanonicalCompletion.shard_record) =>
        Id.Map.mem(m, r.tile_id)
          ? m : Id.Map.set(m, ~key=r.tile_id, ~data=r.original_shards)
      );
    let is_synthesized = (id: Id.t, shard: int): bool =>
      switch (Id.Map.find(original_shards, id)) {
      | None => false
      | Some(present) => !List.mem(present, shard, ~equal=Int.equal)
      };
    SpaceNormalize.go(~repair_shard=is_synthesized, seg);
  };

let all = (z: Zipper.t, ~root: Sort.t): Zipper.t => {
  let result =
    CanonicalCompletion.complete_segment_deep(~sort=root, prepared(z));
  rezip(z, space_synthesized(result.shard_records, result.completed_seg))
  |> Settle.close_empty_pairs;
};

let one = (z: Zipper.t, ~root: Sort.t, id: Id.t): option(Zipper.t) => {
  let seg = prepared(z);
  let is_obligation =
    Segment.incomplete_tiles_deep(seg)
    |> List.exists(~f=(t: Tile.t) => Id.equal(t.id, id));
  if (!is_obligation) {
    None;
  } else {
    let result =
      CanonicalCompletion.complete_segment_deep(
        ~sort=root,
        ~only_tile=Some(id),
        seg,
      );
    Segment.incomplete_tiles_deep(result.completed_seg)
    |> List.exists(~f=(t: Tile.t) => Id.equal(t.id, id))
      ? None
      : Some(
          rezip(
            z,
            space_synthesized(result.shard_records, result.completed_seg),
          ),
        );
  };
};
