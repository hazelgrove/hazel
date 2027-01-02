open Util;
open Zipper;
open Language;

let matches = (a: Piece.t, b: Piece.t) =>
  Id.equal(Piece.id(a), Piece.id(b))
  && (
    switch (a, b) {
    | (Tile(a), Tile(b)) => List.equal(Int.equal, a.shards, b.shards)
    | (Tile(_) | Grout(_) | Secondary(_) | Projector(_), _) => true
    }
  );

/* Keep the offset in the last surviving piece of the paste. Reading
   the suffix can extend a token or consume the opener of a trigger. */
let return_to_paste = (before: Zipper.t, after: Zipper.t) => {
  let code = Zipper.zip(after);
  let pieces = Reassociate.taken_apart(code);
  let locate = p => List.findi(pieces, ~f=(_, q) => matches(p, q));
  /* A new token can absorb the last key, as when `(` becomes `()`.
     Look for that key only beside its immediate predecessor. */
  let boundary = (index, missing) =>
    switch (
      missing,
      Option.bind(List.nth(pieces, index), ~f=Piece.token_of),
    ) {
    | (Some(prefix), Some(token)) when String.is_prefix(token, ~prefix) => (
        index,
        Token.length(prefix),
      )
    | _ => (index, 0)
    };
  let rec preceding = (rs, ~at_end=true, missing) =>
    switch (Relatives.pop(Left, rs)) {
    | None => boundary(0, missing)
    | Some((p, rest)) =>
      switch (locate(p), Piece.token_of(p)) {
      | (Some((i, _)), Some(t)) when at_end => (i, Token.length(t))
      | (Some((i, _)), _) => boundary(i + 1, missing)
      | (None, token) =>
        preceding(rest, ~at_end=false, at_end ? token : None)
      }
    };
  let (index, offset) =
    switch (before.caret, Zipper.generalized_neighbor(Right, before)) {
    | (Inner(n), Some(p)) =>
      switch (locate(p)) {
      | Some((i, _)) => (i, n + 1)
      | None => preceding(before.relatives, None)
      }
    | _ => preceding(before.relatives, None)
    };
  let siblings = Segment.split_tokens(index, code);
  let relatives =
    Relatives.reassemble({
      siblings,
      ancestors: [],
    });
  Zipper.move_over(
    Right,
    offset,
    {
      ...after,
      caret: Outer,
      relatives,
    },
  );
};

/* Layout can replace whitespace, but the selected tokens still have
   their ids, shard numbers and inner offsets. Track those tokens
   directly. A neighbor outside the selection may have disappeared. */
let restore_selection = (~before: t, seg, z: t) => {
  let ids = Id.Set.of_list(Segment.ids(seg));
  let kept =
    List.filter(before.selection.content, ~f=p =>
      Id.Set.mem(ids, Piece.id(p))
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
let same_place = (~before: t, ~caret_init: Caret.t): (t => bool) => {
  let beside = (d, p, z: t) =>
    Option.exists(Siblings.neighbor(d, z.relatives.siblings), ~f=q =>
      Id.equal(Piece.id(p), Piece.id(q))
    );
  switch (before.relatives.siblings, before.relatives.ancestors, caret_init) {
  | ((_, [p, ..._]), _, _) => beside(Right, p)
  | ((_, []), [(anc, _), ..._], Inner(_)) => (
      z =>
        switch (z.relatives) {
        | { siblings: (_, []), ancestors: [(a, _), ..._] } =>
          Id.equal(a.id, anc.id)
          && List.equal(Int.equal, fst(a.shards), fst(anc.shards))
        | { siblings: (_, [_, ..._]), _ }
        | { ancestors: [], _ } => false
        }
    )
  | (([_, ..._] as l, []), _, _) => beside(Left, List.last_exn(l))
  | (([], []), _, _) => (_ => false)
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
      ~found: t => bool,
      ~caret_init: Caret.t,
    )
    : Zipper.t =>
  switch (seek(found, z)) {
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
  let clamped_comments = z.clamped_comments;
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
    clamped_comments,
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

/* A saved pair of relatives and caret shares pieces with the live zipper.
   Look up the tokens only when returning. The same id can label several
   delimiters, so keep the shard number too. */
let return_goal = (~before: Relatives.t, ~caret: CaretBase.t, z: Zipper.t) => {
  let tokens = rs => Reassociate.taken_apart(Relatives.zip(rs));
  let key = (p: Piece.t) => (
    Piece.id(p),
    switch (p) {
    | Tile(t) => t.shards
    | Grout(_)
    | Secondary(_)
    | Projector(_) => []
    },
  );
  let current = Hashtbl.Poly.create();
  let z = Zipper.unselect(Zipper.clear_buffer(z));
  List.iteri(tokens(z.relatives), ~f=(i, p) =>
    Hashtbl.set(current, ~key=key(p), ~data=i)
  );
  let index = Relatives.tokens_before(before);
  let old = Array.of_list(tokens(before));
  let lookup = i => Hashtbl.find(current, key(old[i]));
  /* Prefer the right token (which holds an Inner caret), then the left
     token, then the next pair out. Land on the side facing the deletion. */
  let rec nearest = (l, r) =>
    if (l < 0 && r >= Array.length(old)) {
      None;
    } else {
      switch (
        r < Array.length(old) ? lookup(r) : None,
        l >= 0 ? lookup(l) : None,
      ) {
      | (Some(i), _) => Some(Action.AtToken(i, r == index ? caret : Outer))
      | (_, Some(i)) => Some(Action.AtToken(i + 1, Outer))
      | (None, None) => nearest(l - 1, r + 1)
      };
    };
  nearest(index - 1, index);
};
