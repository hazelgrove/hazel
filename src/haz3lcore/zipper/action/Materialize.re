open Util;

/* Commit the virtual completion to the buffer: rebuild the zipper
 * around the materialized segment, caret re-anchored by neighbor id. The
 * whole program is put in, which the completion has put together and molded,
 * so nothing around it is left to settle. */

let rezip = (z: Zipper.t, seg: Segment.t): Zipper.t => {
  let anchor = Zipper.representative_piece(z);
  let z0: Zipper.t = {
    ...Zipper.unzip(~direction=Left, seg),
    refractors: z.refractors,
    clamped_comments: z.clamped_comments,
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

/* A planned pair contains an operand hole. Keep it separate as
   Tab does, before rezip can put the caret inside the pair. */
let keep_operands =
  Zipper.MapPiece.of_segment(
    fun
    | Tile({ children: [[Grout(_) as gap]], _ } as t)
        when
          Tile.is_complete(t)
          && Piece.is_gap(gap)
          && Token.is_opening_bracket(Tile.token(t, 0)) => [
        Piece.Tile({
          ...t,
          children: [[gap, SpaceNormalize.space()]],
        }),
      ]
    /* Only a bracket pair holding one empty gap risks collapsing into a literal; other pieces pass through unchanged. */
    | p => [p],
  );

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
    SpaceNormalize.go(
      ~repair_shard=CanonicalCompletion.synthesized_shards(records),
      seg,
    );
  };

let commit = (z, result: CanonicalCompletion.completion_result) =>
  rezip(z, space_synthesized(result.shard_records, result.completed_seg));

let all = (z: Zipper.t, ~root: Sort.t): Zipper.t => {
  let result = CanonicalCompletion.materialize_all(~sort=root, prepared(z));
  rezip(
    z,
    space_synthesized(result.shard_records, result.completed_seg)
    |> keep_operands,
  );
};

let one = (z: Zipper.t, ~root: Sort.t, id: Id.t): option(Zipper.t) =>
  CanonicalCompletion.materialize_one(~sort=root, prepared(z), id)
  |> Option.map(~f=commit(z));
