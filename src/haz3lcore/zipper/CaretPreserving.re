open Util;
open Zipper;
open Language;

/* Layout can replace whitespace, but the selected tokens still have
   their ids, shard numbers and inner offsets. Track those tokens
   directly. A neighbor outside the selection may have disappeared. */
let restore_selection = (~before: t, seg, z: t) => {
  let ids = Id.Set.of_list(Segment.ids(seg));
  let kept =
    List.filter(before.selection.content, ~f=p =>
      Id.Set.mem(ids, Piece.id(p))
    );
  let matches = (a: Piece.t, b: Piece.t) =>
    Id.equal(Piece.id(a), Piece.id(b))
    && (
      switch (a, b) {
      | (Tile(a), Tile(b)) => List.equal(Int.equal, a.shards, b.shards)
      | (Tile(_) | Grout(_) | Secondary(_) | Projector(_), _) => true
      }
    );
  let rec seek = (first, last, rs, acc) => {
    open OptUtil.Syntax;
    let* (p, rest) = Relatives.pop(Right, rs);
    if (List.is_empty(acc) && !matches(p, first)) {
      seek(
        first,
        last,
        Relatives.push(Left, p, rest) |> Relatives.reassemble,
        [],
      );
    } else if (matches(p, last)) {
      let content = Segment.reassemble(List.rev([p, ...acc]));
      Some({
        ...z,
        relatives: rest,
        caret: before.caret,
        selection: {
          ...before.selection,
          content,
        },
      });
    } else {
      seek(first, last, rest, [p, ...acc]);
    };
  };
  switch (kept) {
  | [] => None
  | [p, ..._] =>
    seek(
      fst(Piece.pop_l(p)),
      snd(Piece.pop_r(List.last_exn(kept))),
      z.relatives,
      [],
    )
  };
};

let rec move_to_start = (z: t): t =>
  switch (Move.local(ByToken, Left, z)) {
  | Some(z) => move_to_start(z)
  | None => z
  };

/* Fall back only to predecessors in the same child. An outer
   sibling would move the caret outside its enclosing form. */
let collect_predecessor_ids = (z: t): Id.Map.t(unit) =>
  z.relatives.siblings
  |> fst
  |> List.map(~f=p => (Piece.id(p), ()))
  |> Id.Map.of_list;

/* Find position based on same-segment predecessors. Scans left-to-right,
   tracking the rightmost position where the piece to our left is a predecessor. */
let move_to_predecessor = (z: t, predecessor_ids: Id.Map.t(unit)): option(t) => {
  let z = move_to_start(z);
  let rec go = (z: t, best: option(t)): option(t) => {
    let is_pred =
      z.relatives.siblings
      |> fst
      |> List.last
      |> Option.exists(~f=p => Id.Map.mem(predecessor_ids, Piece.id(p)));
    let best = is_pred ? Some(z) : best;
    switch (Move.local(ByToken, Right, z)) {
    | Some(z) => go(z, best)
    | None => best
    };
  };
  go(z, None);
};

let move_to_id_anc = (z: t, (id, shard, child_idx)): option(t) => {
  /* Find a position where the target ancestor is in the ancestor stack,
     preferring the correct child index. Falls back to the highest child
     index <= target if exact match not found. */
  let z = move_to_start(z);
  let rec go = (z: t, best: option(t)): option(t) => {
    let match_opt =
      List.find(
        ~f=
          (a: Ancestors.generation) =>
            Id.equal(fst(a).id, id)
            && Option.equal(
                 Int.equal,
                 fst(a).shards |> fst |> List.hd,
                 shard,
               ),
        z.relatives.ancestors,
      );
    let (best, found_exact) =
      switch (match_opt) {
      | Some((anc, _)) =>
        let current_child = List.length(fst(anc.children));
        if (current_child == child_idx) {
          (Some(z), true);
        } else if (current_child < child_idx) {
          let dominated =
            switch (best) {
            | None => true
            | Some(best_z) =>
              switch (
                List.find(
                  ~f=(a: Ancestors.generation) => Id.equal(fst(a).id, id),
                  best_z.relatives.ancestors,
                )
              ) {
              | Some((best_anc, _)) =>
                current_child > List.length(fst(best_anc.children))
              | None => true
              }
            };
          (dominated ? Some(z) : best, false);
        } else {
          (best, false);
        };
      | None => (best, false)
      };
    found_exact
      ? best
      : (
        switch (Move.local(ByToken, Right, z)) {
        | Some(z) => go(z, best)
        | None => best
        }
      );
  };
  go(z, None);
};

let rec seek = (found: t => bool, z: t): option(t) =>
  found(z)
    ? Some(z) : Option.bind(Move.local(ByToken, Right, z), ~f=seek(found));

/* Whether a caret stands where the one of [before] did: beside the same
   piece or, inside a closing word as in `th|en`, at the end of the same
   child. The word is then part of the tile around the caret. */
let same_place = (~before: t, ~caret_init: Caret.t): (t => option(t)) => {
  /* The common case has a surviving neighbor. Use the same direct jump as
     focus, without walking through every token before a gray group. */
  let beside = (side, p, z) =>
    Move.jump_to_side_of_id(side, z, Piece.id(p));
  switch (before.relatives.siblings, before.relatives.ancestors, caret_init) {
  | ((_, [p, ..._]), _, _) => beside(Left, p)
  | ((_, []), [(anc, _), ..._], Inner(_)) =>
    seek(z =>
      switch (z.relatives) {
      | { siblings: (_, []), ancestors: [(a, _), ..._] } =>
        Id.equal(a.id, anc.id)
        && List.equal(Int.equal, fst(a.shards), fst(anc.shards))
      | { siblings: (_, [_, ..._]), _ }
      | { ancestors: [], _ } => false
      }
    )
  | (([_, ..._] as l, []), _, _) => beside(Right, List.last_exn(l))
  | (([], []), _, _) => (_ => None)
  };
};

/* Reposition cursor after a transform, using layered fallback strategy:
   1. Try to find the same place (same_place)
   2. If deleted, find the rightmost "same-segment predecessor" that survives
   3. Fall back to ancestor-based positioning. */
let reposition_cursor =
    (
      z: t,
      ~predecessor_ids: Id.Map.t(unit),
      ~ancestor_ids: list((Id.t, option(int), int)),
      ~found: t => option(t),
      ~caret_init: Caret.t,
    )
    : Zipper.t =>
  switch (found(z)) {
  | Some(z) => {
      ...z,
      caret: caret_init,
    }
  | None =>
    let z = {
      ...z,
      caret: Outer,
    };
    switch (move_to_predecessor(z, predecessor_ids)) {
    | Some(z) => z
    | None =>
      List.find_map(ancestor_ids, ~f=move_to_id_anc(z))
      |> Option.value(~default=z)
    };
  };

/* Apply a segment transformation while preserving caret position.
   Saves cursor state, unzips to segment, applies the transform,
   re-zips, and repositions the cursor using layered fallback. */
let try_transform =
    (z: Zipper.t, f: Segment.t => option(Segment.t)): option(Zipper.t) => {
  open OptUtil.Syntax;
  let before = z;
  let caret_init = Selection.is_empty(z.selection) ? z.caret : Outer;
  let refractors = z.refractors;
  let predecessor_ids = collect_predecessor_ids(z);
  let ancestor_ids =
    z.relatives.ancestors
    |> List.map(~f=((anc: Ancestor.t, _sibs)) =>
         (
           anc.id,
           anc.shards |> fst |> List.hd,
           List.length(fst(anc.children)),
         )
       );

  let current_seg = Zipper.unselect_and_zip(z);
  let+ new_seg = f(current_seg);
  let z = Zipper.unzip(~direction=Left, new_seg);

  let z = {
    ...z,
    refractors,
    inserted: before.inserted,
  };

  let reposition = () =>
    reposition_cursor(
      z,
      ~predecessor_ids,
      ~ancestor_ids,
      ~found=same_place(~before, ~caret_init),
      ~caret_init,
    );
  switch (before.selection) {
  | { content: [], _ }
  | { mode: Buffer(_), _ } => reposition()
  | { mode: Normal, _ } =>
    restore_selection(~before, new_seg, z)
    |> Option.value_or_thunk(~default=reposition)
  };
};

let transform = (z, f) =>
  try_transform(z, seg => Some(f(seg))) |> Option.value_exn;

/* A removed tile takes the whole level containing the caret with it.
   Collapse that position to the outer edge before restoring by neighbors. */
let leave_removed = (groups, z: Zipper.t) => {
  let inside = (g: Inserted.t) => {
    let ids = Inserted.ids([g]);
    List.exists(z.relatives.ancestors, ~f=((a: Ancestor.t, _)) =>
      Id.Set.mem(ids, a.id)
    );
  };
  switch (
    Selection.is_empty(z.selection) ? List.find(groups, ~f=inside) : None
  ) {
  | None => z
  | Some(g) =>
    Move.jump_to_side_of_id(Right, z, Piece.id(List.last_exn(g.text)))
    |> Option.value(~default=z)
  };
};

/* Project onto the source using the same caret and selection restoration as
   layout changes. A suggestion in the selection is temporary too. */
let without_insertions = (groups, z: Zipper.t) =>
  switch (groups) {
  | [] => z
  | _ =>
    let inserted =
      List.filter(z.inserted, ~f=g =>
        !List.mem(groups, g, ~equal=phys_equal)
      );
    {
      ...
        transform(
          leave_removed(groups, Zipper.clear_buffer(z)),
          Inserted.erase(groups),
        ),
      inserted,
    };
  };

let source = (z: Zipper.t) => without_insertions(z.inserted, z);
