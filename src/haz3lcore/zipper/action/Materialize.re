open Util;

/* Commit the virtual completion to the buffer: rebuild the zipper
 * around the materialized segment, caret re-anchored by neighbor id. The
 * whole program is put in, which the completion has put together and molded,
 * so nothing around it is left to settle. */

let rezip = (z: Zipper.t, seg: Segment.t): Zipper.t => {
  let z0 = {
    ...Zipper.unzip(~direction=Left, seg),
    refractors: z.refractors,
  };
  switch (Zipper.representative_piece(z)) {
  | Some((p, d)) =>
    Move.jump_to_side_of_id(Direction.toggle(d), z0, Piece.id(p))
    |> Option.value_or_thunk(~default=() => {
         /* A witness or junction can disappear. Use the same surviving
            neighbors and enclosing child as formatting, with the selection
            already committed and no inner offset into the lost token. */
         let before = Zipper.unselect(Zipper.clear_unparsed_buffer(z));
         CaretPreserving.transform(
           {
             ...before,
             caret: Outer,
           },
           _ => seg);
       })
  | None => z0
  };
};

let prepared = (z: Zipper.t): Segment.t =>
  z
  |> Zipper.clear_unparsed_buffer
  |> Zipper.unselect_and_zip(~erase_buffer=true);

/* Materialized shards splice in without lexing, so a synthesized
   delimiter can land glued to its neighbor (end|in re-lexes as one
   token). SpaceNormalize inserts the space the lexer would have
   forced; it only fires at glom junctions, which parsed user
   material cannot contain. */
let all = (z: Zipper.t, ~root: Sort.t): Zipper.t =>
  rezip(
    z,
    CanonicalCompletion.materialize_all(~sort=root, prepared(z))
    |> SpaceNormalize.go,
  )
  |> Settle.close_empty_pairs;

let one = (z: Zipper.t, ~root: Sort.t, id: Id.t): option(Zipper.t) =>
  CanonicalCompletion.materialize_one(~sort=root, prepared(z), id)
  |> Option.map(~f=SpaceNormalize.go)
  |> Option.map(~f=rezip(z));
