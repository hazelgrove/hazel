open Util;
open Zipper;
open Language;

/* Selection restoration data: both endpoints by piece id (+ shards for
   tiles), and which EDGE of the selection reposition will park the
   cursor at — the side whose neighbor id_init tracks. Restoration
   grows from that edge toward the far endpoint. */
type endpoint = {
  id: Id.t,
  shards: option(list(int)) /* Some for Tile, None for others */,
};
type selection_anchor_info = {
  focus: Direction.t,
  first: endpoint,
  last: endpoint,
  cursor_edge: Direction.t,
};

let endpoint_of = (p: Piece.t): endpoint => {
  id: Piece.id(p),
  shards:
    switch (p) {
    | Tile(t) => Some(t.shards)
    | Grout(_)
    | Secondary(_)
    | Projector(_) => None
    },
};

/* None for empty or Buffer selections. */
let get_selection_anchor_info =
    (~cursor_edge: Direction.t, z: Zipper.t): option(selection_anchor_info) =>
  switch (z.selection) {
  | { content: [], _ } => None
  | { mode: Buffer(_), _ } => None
  | { focus, content: [first_piece, ..._] as content, mode: Normal, _ } =>
    Some({
      focus,
      first: endpoint_of(first_piece),
      last: endpoint_of(List.last_exn(content)),
      cursor_edge,
    })
  };

/* Tiles must match both ID and shards: multi-delimiter forms may be
   fragmented into several pieces sharing one ID. */
let piece_matches = (p: Piece.t, e: endpoint): bool =>
  Id.equal(Piece.id(p), e.id)
  && (
    switch (p, e.shards) {
    | (Tile(t), Some(shards)) => List.equal(Int.equal, t.shards, shards)
    | (_, None) => true
    | (_, Some(_)) => false
    }
  );

/* Get the piece at the grow-direction end of the selection. */
let get_selection_edge_piece =
    (grow_direction: Direction.t, z: Zipper.t): option(Piece.t) =>
  switch (grow_direction, z.selection.content) {
  | (_, []) => None
  | (Left, [p, ..._]) => Some(p)
  | (Right, content) => List.last(content)
  };

/* Grow from the cursor's edge toward the far endpoint: cursor at the
   RIGHT edge grows leftward to the first piece; at the LEFT edge (a
   selection abutting buffer end has no right neighbor to track)
   grows rightward to the last piece. */
let restore_selection_by_walking =
    (z: Zipper.t, anchor_info: selection_anchor_info): Zipper.t => {
  let { focus: focus_init, first, last, cursor_edge } = anchor_info;
  let (grow_direction, target) =
    switch (cursor_edge) {
    | Right => (Direction.Left, first)
    | Left => (Direction.Right, last)
    };
  let z = Zipper.set_focus(z, grow_direction);
  let rec grow_to_target = (z: Zipper.t): Zipper.t =>
    switch (Zipper.select(grow_direction, z)) {
    | None => Zipper.unselect(z)
    | Some(z) =>
      switch (get_selection_edge_piece(grow_direction, z)) {
      | Some(p) when piece_matches(p, target) =>
        Zipper.set_focus(z, focus_init)
      | _ => grow_to_target(z)
      }
    };
  grow_to_target(z);
};

let rec move_to_start = (z: t): t =>
  switch (Move.local(ByToken, Left, z)) {
  | Some(z) => move_to_start(z)
  | None => z
  };

/* IDs of the cursor's "same-segment predecessors": left siblings at the
   current level and at each ancestor level. */
let collect_predecessor_ids = (z: t): Id.Map.t(unit) => {
  let current_preds = z.relatives.siblings |> fst |> List.map(~f=Piece.id);
  let ancestor_preds =
    z.relatives.ancestors
    |> List.concat_map(~f=((_, sibs): Ancestors.generation) =>
         sibs |> fst |> List.map(~f=Piece.id)
       );
  current_preds
  @ ancestor_preds
  |> List.map(~f=id => (id, ()))
  |> Id.Map.of_list;
};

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

let move_to_id =
    (d_init: Direction.t, caret_init: Caret.t, z: t, id: Id.t): option(t) => {
  let rec go = (z: t): option(t) => {
    let (found, needs_adjust) =
      switch (z.relatives.siblings) {
      | (_, [p, ..._]) when Direction.equal(d_init, Right) => (
          Id.equal(Piece.id(p), id),
          false,
        )
      | ([_, ..._] as l, _) when Direction.equal(d_init, Left) => (
          Id.equal(Piece.id(List.last_exn(l)), id),
          false,
        )
      | (_, [p, ..._]) when Zipper.equal_caret(caret_init, Outer) => (
          Id.equal(Piece.id(p), id),
          Zipper.equal_caret(caret_init, Outer),
        )
      | _ => (false, false)
      };
    found
      ? needs_adjust ? Move.local(ByToken, Left, z) : Some(z)
      : Option.bind(Move.local(ByToken, Right, z), ~f=go);
  };
  go(z);
};

/* The same selection as restore_selection_by_walking takes, in one pass. It
   takes the pieces off as Relatives.pop does, but with both sides of the
   caret held nearest first, and puts the tiles among them back together once
   at the end rather than after each piece. */
let restore_selection =
    (z: Zipper.t, anchor_info: selection_anchor_info): Zipper.t => {
  let { focus, first, last, cursor_edge } = anchor_info;
  let (grow_direction: Direction.t, target) =
    switch (cursor_edge) {
    | Right => (Left, first)
    | Left => (Right, last)
    };
  /* The shards taken so far of each tile, in order: what the piece at the
     growing end has once its tile is put back together. */
  let taken = ref(Id.Map.empty);
  let reaches = (p: Piece.t): bool => {
    let p: Piece.t =
      switch (p) {
      | Tile(t) =>
        let shards = Id.Map.find(taken^, t.id) |> Option.value(~default=[]);
        let shards =
          switch (grow_direction) {
          | Left => t.shards @ shards
          | Right => shards @ t.shards
          };
        taken := Id.Map.set(taken^, ~key=t.id, ~data=shards);
        Tile({
          ...t,
          shards,
        });
      | Grout(_)
      | Secondary(_)
      | Projector(_) => p
      };
    piece_matches(p, target);
  };
  /* [content] is nearest the growing end first. */
  let finish = (pre_rev, suf, ancestors, content): Zipper.t => {
    let content =
      switch (grow_direction) {
      | Left => content
      | Right => List.rev(content)
      };
    {
      ...z,
      selection: Selection.mk(~focus, Segment.reassemble(content)),
      relatives: {
        siblings: (List.rev(pre_rev), suf),
        ancestors,
      },
    };
  };
  let rec grow =
          (pre_rev, suf, ancestors: Ancestors.t, content: Segment.t): Zipper.t => {
    let side: Segment.t =
      switch (grow_direction) {
      | Left => pre_rev
      | Right => suf
      };
    switch (side, ancestors) {
    | ([p, ...side], _) =>
      let (p, pre_rev, suf) =
        switch (grow_direction) {
        | Left =>
          let (rest, p) = Piece.pop_r(p);
          (p, List.rev_append(rest, side), suf);
        | Right =>
          let (p, rest) = Piece.pop_l(p);
          (p, pre_rev, rest @ side);
        };
      let content = [p, ...content];
      reaches(p)
        ? finish(pre_rev, suf, ancestors, content)
        : grow(pre_rev, suf, ancestors, content);
    | ([], [(ancestor, (l, r)), ...ancestors]) =>
      let (anc_l, anc_r) = Ancestor.disassemble(ancestor);
      grow(
        pre_rev @ List.rev_append(anc_l, List.rev(l)),
        suf @ anc_r @ r,
        ancestors,
        content,
      );
    | ([], []) =>
      /* No such piece this way: select nothing, from where this ended. */
      Zipper.unselect(
        Zipper.set_focus(
          finish(pre_rev, suf, ancestors, content),
          grow_direction,
        ),
      )
    };
  };
  let (pre, suf) = z.relatives.siblings;
  grow(List.rev(pre), suf, z.relatives.ancestors, []);
};

/* A place the caret can rest between two tokens of a segment, held so that
   making one costs nothing: the pieces to its left (nearest first) and to its
   right, and the tiles it is inside (innermost first), each with the child it
   is in and the pieces around the tile. */
type frame = {
  tile: Tile.t,
  child: int,
  before_rev: Segment.t,
  after: Segment.t,
};
type spot = {
  pre_rev: Segment.t,
  suf: Segment.t,
  frames: list(frame),
};

let ancestor_of_frame =
    ({ tile, child, before_rev, after }: frame): Ancestors.generation => {
  let (before, rest) = ListUtil.split_n(child, tile.children);
  (
    {
      id: tile.id,
      form: tile.form,
      sort: tile.sort,
      shards: ListUtil.split_n(child + 1, tile.shards),
      children: (before, List.tl_exn(rest)),
    },
    (List.rev(before_rev), after),
  );
};

let relatives_of_spot = ({ pre_rev, suf, frames }: spot): Relatives.t => {
  siblings: (List.rev(pre_rev), suf),
  ancestors: List.map(~f=ancestor_of_frame, frames),
};

/* Calls [at] on each spot of [seg] in the order that moving Right a token at
   a time reaches them: into the children of a tile, not into a projector.
   [enter] is called at the first spot of each child. */
let iter_spots =
    (~enter: (frame, spot) => unit, ~at: spot => unit, seg: Segment.t): unit => {
  let rec go = (frames, pre_rev, suf: Segment.t) => {
    at({
      pre_rev,
      suf,
      frames,
    });
    switch (suf) {
    | [] => ()
    | [p, ...after] =>
      switch (p) {
      | Tile(tile) =>
        List.iteri(
          tile.children,
          ~f=(child, c) => {
            let frame = {
              tile,
              child,
              before_rev: pre_rev,
              after,
            };
            let frames = [frame, ...frames];
            enter(
              frame,
              {
                pre_rev: [],
                suf: c,
                frames,
              },
            );
            go(frames, [], c);
          },
        )
      | Grout(_)
      | Secondary(_)
      | Projector(_) => ()
      };
      go(frames, [p, ...pre_rev], after);
    };
  };
  go([], [], seg);
};

exception Found(spot);

/* Where reposition_cursor_by_walking below puts the caret, found in one pass
   over the segment: the same layered strategy, with each of its walks read
   off the same pass. */
let find_spot =
    (
      seg: Segment.t,
      ~predecessor_ids: Id.Map.t(unit),
      ~ancestor_ids: list((Id.t, option(int), int)),
      ~id_init: Id.t,
      ~d_init: Direction.t,
      ~caret_init: Caret.t,
    )
    : (spot, bool) => {
  let is_target = p => Id.equal(Piece.id(p), id_init);
  let previous = ref(None);
  let looking = ref(true);
  let predecessor = ref(None);
  /* By ancestor id: the child wanted, and the best spot so far with the
     child it is in. */
  let wanted =
    List.fold(
      ancestor_ids, ~init=Id.Map.empty, ~f=(m, (id, shard, child_idx)) =>
      Id.Map.set(m, ~key=id, ~data=(shard, child_idx))
    );
  let nearest = ref(Id.Map.empty);
  let enter = ({ tile, child, _ }: frame, spot: spot) =>
    switch (Id.Map.find(wanted, tile.id)) {
    | Some((shard, child_idx))
        when
          Option.equal(Int.equal, List.hd(tile.shards), shard)
          && child <= child_idx =>
      switch (Id.Map.find(nearest^, tile.id)) {
      | Some((best, _)) when best >= child => ()
      | _ =>
        nearest := Id.Map.set(nearest^, ~key=tile.id, ~data=(child, spot))
      }
    | _ => ()
    };
  let at = (spot: spot) => {
    if (looking^) {
      let (found, step_back) =
        switch (spot.pre_rev, spot.suf) {
        | (_, [p, ..._]) when Direction.equal(d_init, Right) => (
            is_target(p),
            false,
          )
        | ([p, ..._], _) when Direction.equal(d_init, Left) => (
            is_target(p),
            false,
          )
        | (_, [p, ..._]) when Zipper.equal_caret(caret_init, Outer) => (
            is_target(p),
            true,
          )
        | _ => (false, false)
        };
      if (found) {
        /* There is no stepping back from the start of the program: the
           search for the piece then fails. */
        looking := false;
        switch (step_back ? previous^ : Some(spot)) {
        | Some(spot) => raise(Found(spot))
        | None => ()
        };
      };
      previous := Some(spot);
    };
    switch (spot.pre_rev) {
    | [p, ..._] when Id.Map.mem(predecessor_ids, Piece.id(p)) =>
      predecessor := Some(spot)
    | _ => ()
    };
  };
  switch (iter_spots(~enter, ~at, seg)) {
  | exception (Found(spot)) => (spot, true)
  | () =>
    let spot =
      switch (predecessor^) {
      | Some(spot) => spot
      | None =>
        List.find_map(ancestor_ids, ~f=((id, _, _)) =>
          Id.Map.find(nearest^, id) |> Option.map(~f=snd)
        )
        |> Option.value(
             ~default={
               pre_rev: [],
               suf: seg,
               frames: [],
             },
           )
      };
    (spot, false);
  };
};

/* Put the caret back in [z], at the start of the transformed program [seg]. */
let reposition_cursor =
    (
      z: t,
      seg: Segment.t,
      ~predecessor_ids: Id.Map.t(unit),
      ~ancestor_ids: list((Id.t, option(int), int)),
      ~id_init: Id.t,
      ~d_init: Direction.t,
      ~caret_init: Caret.t,
    )
    : (Zipper.t, bool) => {
  let (spot, found_exact) =
    find_spot(
      seg,
      ~predecessor_ids,
      ~ancestor_ids,
      ~id_init,
      ~d_init,
      ~caret_init,
    );
  (
    {
      ...z,
      relatives: relatives_of_spot(spot),
      caret: found_exact ? caret_init : Outer,
    },
    found_exact,
  );
};

/* Reposition cursor after a transform, using layered fallback strategy:
   1. Try to find the exact piece the cursor was on (by ID)
   2. If deleted, find the rightmost "same-segment predecessor" that survives
   3. Fall back to ancestor-based positioning

   Returns (zipper, found_exact) where found_exact is true only if case 1 succeeded.

   This does it by walking the zipper a token at a time, which takes time
   quadratic in the length of the program. It says what reposition_cursor
   above must do, and Test_CaretPreserving checks that they agree. */
let reposition_cursor_by_walking =
    (
      z: t,
      ~predecessor_ids: Id.Map.t(unit),
      ~ancestor_ids: list((Id.t, option(int), int)),
      ~id_init: Id.t,
      ~d_init: Direction.t,
      ~caret_init: Caret.t,
    )
    : (Zipper.t, bool) =>
  switch (move_to_id(d_init, caret_init, z, id_init)) {
  | Some(z) => (
      {
        ...z,
        caret: caret_init,
      },
      true,
    )
  | None =>
    let z = {
      ...z,
      caret: Outer,
    };
    let z =
      switch (move_to_predecessor(z, predecessor_ids)) {
      | Some(z) => z
      | None =>
        List.find_map(ancestor_ids, ~f=move_to_id_anc(z))
        |> Option.value(~default=z)
      };
    (z, false);
  };

/* Apply a segment transformation while preserving caret position.
   Saves cursor state, unzips to segment, applies the transform,
   re-zips, and repositions the cursor using layered fallback. */
let transform_with =
    (~walk: bool, z: Zipper.t, f: Segment.t => Segment.t): Zipper.t => {
  /* id_init: the piece the cursor is tracked against; d_init: which
     side of it the cursor sits; cursor_edge: for a selection, which
     edge of the selection that puts the cursor at after reposition */
  let (id_init, d_init: Direction.t, cursor_edge: Direction.t) =
    switch (z.relatives.siblings, z.selection.content) {
    | ((_, [p, ..._]), _) => (Piece.id(p), Right, Right)
    | (([_, ..._] as l, []), _) => (
        Piece.id(List.last_exn(l)),
        Left,
        Left,
      )
    | (([], []), [_, ..._] as sel) =>
      switch (z.selection.focus) {
      | Right => (Piece.id(List.last_exn(sel)), Left, Right)
      | Left => (Piece.id(List.hd_exn(sel)), Right, Left)
      }
    | (([], []), []) => (Id.invalid, Left, Left)
    };
  let caret_init = z.caret;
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
  let selection_anchor = get_selection_anchor_info(~cursor_edge, z);

  let current_seg = Zipper.unselect_and_zip(z);
  let new_seg = f(current_seg);
  let z = Zipper.unzip(~direction=Left, new_seg);

  let z = {
    ...z,
    refractors,
  };

  let (z, found_exact) =
    walk
      ? reposition_cursor_by_walking(
          z,
          ~predecessor_ids,
          ~ancestor_ids,
          ~id_init,
          ~d_init,
          ~caret_init,
        )
      : reposition_cursor(
          z,
          new_seg,
          ~predecessor_ids,
          ~ancestor_ids,
          ~id_init,
          ~d_init,
          ~caret_init,
        );

  switch (selection_anchor) {
  | Some(anchor_info) when found_exact =>
    walk
      ? restore_selection_by_walking(z, anchor_info)
      : restore_selection(z, anchor_info)
  | _ => z
  };
};

let transform = transform_with(~walk=false);
let transform_by_walking = transform_with(~walk=true);
