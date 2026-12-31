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
    /* Only a pair containing exactly one gap risks collapsing into a literal. Every other piece must pass through unchanged. */
    | p => [p],
  );

/* Materialized shards splice in without lexing, so a synthesized
   delimiter can land glued to its neighbor (end|in re-lexes as one
   token). SpaceNormalize inserts the space the lexer would have
   forced; it only fires at glom junctions, which parsed user
   material cannot contain. */
let all = (z: Zipper.t, ~root: Sort.t): Zipper.t =>
  rezip(
    z,
    CanonicalCompletion.materialize_all(~sort=root, prepared(z))
    |> SpaceNormalize.go
    |> keep_operands,
  );

let one = (z: Zipper.t, ~root: Sort.t, id: Id.t): option(Zipper.t) =>
  CanonicalCompletion.materialize_one(~sort=root, prepared(z), id)
  |> Option.map(~f=SpaceNormalize.go)
  |> Option.map(~f=rezip(z));
