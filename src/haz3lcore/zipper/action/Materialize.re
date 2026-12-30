open Util;

/* Commit the virtual completion to the buffer: rebuild the zipper
 * around the materialized segment, caret re-anchored by neighbor id. The
 * whole program is put in, which the completion has put together and molded,
 * so nothing around it is left to settle. */

let rezip = (z: Zipper.t, seg: Segment.t): Zipper.t => {
  let z0: Zipper.t = {
    selection: Selection.mk([]),
    relatives: {
      siblings: ([], seg),
      ancestors: [],
    },
    caret: Outer,
    refractors: z.refractors,
  };
  /* Try the caret's representative piece first; if materialization absorbed it
     (a witness prefix token or replaced junction grout), fall back to the
     nearest surviving neighbor so the caret stays at the edit site. */
  let candidates =
    Option.to_list(
      Zipper.representative_piece(z)
      |> Option.map(~f=((p, d)) => (Piece.id(p), Direction.toggle(d))),
    )
    @ List.map(List.rev(fst(z.relatives.siblings)), ~f=p =>
        (Piece.id(p), Direction.Right)
      )
    @ List.map(snd(z.relatives.siblings), ~f=p =>
        (Piece.id(p), Direction.Left)
      )
    @ List.concat_map(z.relatives.ancestors, ~f=((anc: Ancestor.t, sibs)) =>
        List.map(List.rev(fst(sibs)), ~f=p =>
          (Piece.id(p), Direction.Right)
        )
        @ List.map(snd(sibs), ~f=p => (Piece.id(p), Direction.Left))
        @ [(anc.id, Direction.Left)]
      );
  List.find_map(candidates, ~f=((id, side)) =>
    Move.jump_to_side_of_id(side, z0, id)
  )
  |> Option.value(~default=z0);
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
