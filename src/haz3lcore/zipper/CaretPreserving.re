open Util;
open Zipper;
open Language;

/* Selection restoration data: which EDGE of the selection reposition will
   park the cursor at — the side of the place it was found at — and the
   tokens that restoration, growing from that edge toward the far one, has to
   find. The anchor's place in its token is kept as is; the focus's is the
   caret, which reposition restores. */
type token = {
  id: Id.t,
  shards: option(list(int)) /* Some for Tile, None for others */,
};
type selection_anchor_info = {
  focus: Direction.t,
  cursor_edge: Direction.t,
  /* The first selected token from the cursor's edge that is not space, as the
     transform may replace space; None if all that is selected is space */
  near: option(token),
  /* Whether space is selected before it */
  space_before_near: bool,
  far: token,
  anchor_caret: CaretBase.t,
  smart_rounded: bool,
};

let token_of = (p: Piece.t): token => {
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
    (~cursor_edge: Direction.t, z: Zipper.t): option(selection_anchor_info) => {
  let { focus, content, mode, anchor_caret, smart_rounded }: Selection.t =
    z.selection;
  let tokens = Segment.disassemble(content);
  let from_cursor =
    switch (cursor_edge) {
    | Left => tokens
    | Right => List.rev(tokens)
    };
  switch (mode, from_cursor) {
  | (Buffer(_), _)
  | (Normal, []) => None
  | (Normal, [first, ..._]) =>
    Some({
      focus,
      cursor_edge,
      near:
        List.find(from_cursor, ~f=p => !Piece.is_whitespace(p))
        |> Option.map(~f=token_of),
      space_before_near: Piece.is_whitespace(first),
      far: token_of(List.last_exn(from_cursor)),
      anchor_caret,
      smart_rounded,
    })
  };
};

/* The delimiters of one form share its ID, so their shards must match too. */
let is_token = (p: Piece.t, tok: token): bool => {
  let { id, shards } = token_of(p);
  Id.equal(id, tok.id)
  && Option.equal(List.equal(Int.equal), shards, tok.shards);
};

/* Grow from the cursor's edge toward the far endpoint: cursor at the
   RIGHT edge grows leftward to the first token; at the LEFT edge (a
   selection abutting buffer end has no right neighbor to track)
   grows rightward to the last token. An offset inside a token is only good
   for that token, so unless both ends' tokens are where they should be,
   nothing is selected. */
let restore_selection =
    (z: Zipper.t, anchor_info: selection_anchor_info): Zipper.t => {
  let {
    focus: focus_init,
    cursor_edge,
    near,
    space_before_near,
    far,
    anchor_caret,
    smart_rounded,
  } = anchor_info;
  let grow_direction = Direction.toggle(cursor_edge);
  /* Only space can be between the cursor and the near token */
  let rec move_to_near = (near: token, z: Zipper.t): option(Zipper.t) =>
    switch (Zipper.generalized_neighbor(grow_direction, z)) {
    | Some(p) when is_token(p, near) => Some(z)
    | Some(p) when Piece.is_whitespace(p) =>
      Option.bind(Zipper.move(grow_direction, z), ~f=move_to_near(near))
    | Some(_)
    | None => None
    };
  let rec grow_to_far = (step: Zipper.step, z: Zipper.t): option(Zipper.t) => {
    open OptUtil.Syntax;
    let* z = step(grow_direction, z);
    let* p = Selection.focus_piece(z.selection);
    is_token(p, far) ? Some(z) : grow_to_far(step, z);
  };
  let restored = {
    open OptUtil.Syntax;
    let* start =
      switch (near) {
      | None => Some(z)
      | Some(near) =>
        let+ at_near = move_to_near(near, z);
        /* Space that the transform put there was not selected */
        space_before_near ? z : at_near;
      };
    Zipper.set_focus(start, grow_direction) |> Zipper.extend(grow_to_far);
  };
  switch (restored) {
  | None => Zipper.Caret.set(Outer, z)
  | Some(z) => {
      ...z,
      selection: {
        ...z.selection,
        focus: focus_init,
        anchor_caret,
        smart_rounded,
      },
    }
  };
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

/* Find the position with the token on side d_init. A selection can take part
   of a form, so the token next to it can be any of the form's delimiters. */
let rec move_to_token = (d_init: Direction.t, tok: token, z: t): option(t) =>
  switch (Zipper.generalized_neighbor(d_init, z)) {
  | Some(p) when is_token(p, tok) => Some(z)
  | Some(_)
  | None =>
    Option.bind(
      Move.local(ByToken, Right, z),
      ~f=move_to_token(d_init, tok),
    )
  };

/* A place next to which the cursor was: the token there, the side of the
   cursor it is on and, for a selection, the edge of it the cursor was at. */
type place = {
  token,
  side: Direction.t,
  cursor_edge: Direction.t,
};

/* The places to look for the cursor at after a transform, best first. The
   transform may replace space, so one of them may be gone. */
let places = (z: t): list(place) => {
  let outside = (d: Direction.t) =>
    Relatives.pop(d, z.relatives)
    |> Option.map(~f=((p, _)) =>
         {
           token: token_of(p),
           side: d,
           cursor_edge: d,
         }
       );
  let selected =
    Selection.focus_piece(z.selection)
    |> Option.map(~f=p =>
         {
           token: token_of(p),
           side: Direction.toggle(z.selection.focus),
           cursor_edge: z.selection.focus,
         }
       );
  List.filter_opt(
    switch (z.caret, z.selection.content) {
    /* The caret is inside this token, so it can be nowhere else */
    | (Inner(_), []) => [outside(Right)]
    | (Inner(_), [_, ..._])
    | (Outer, _) =>
      /* At the end of a child, keep to what is in it */
      List.is_empty(snd(z.relatives.siblings))
        ? [outside(Left), outside(Right), selected]
        : [outside(Right), outside(Left), selected]
    },
  );
};

/* Reposition cursor after a transform, using layered fallback strategy:
   1. Try to find one of the places the cursor was at
   2. If all are gone, find the rightmost "same-segment predecessor" that
      survives
   3. Fall back to ancestor-based positioning

   Returns (zipper, place), where place is the one found in case 1. */
let reposition_cursor =
    (
      z: t,
      ~predecessor_ids: Id.Map.t(unit),
      ~ancestor_ids: list((Id.t, option(int), int)),
      ~places: list(place),
      ~caret_init: Caret.t,
    )
    : (Zipper.t, option(place)) =>
  switch (
    List.find_map(places, ~f=place =>
      move_to_token(place.side, place.token, z)
      |> Option.map(~f=z => (z, place))
    )
  ) {
  | Some((z, place)) => (
      {
        ...z,
        caret: caret_init,
      },
      Some(place),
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
    (z, None);
  };

/* Apply a segment transformation while preserving caret position.
   Saves cursor state, unzips to segment, applies the transform,
   re-zips, and repositions the cursor using layered fallback. */
let transform = (z: Zipper.t, f: Segment.t => Segment.t): Zipper.t => {
  let z_init = z;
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

  let current_seg = Zipper.unselect_and_zip(z);
  let new_seg = f(current_seg);
  let z = Zipper.unzip(~direction=Left, new_seg);

  let z = {
    ...z,
    refractors,
  };

  let (z, place) =
    reposition_cursor(
      z,
      ~predecessor_ids,
      ~ancestor_ids,
      ~places=places(z_init),
      ~caret_init,
    );

  switch (
    Option.bind(place, ~f=({ cursor_edge, _ }) =>
      get_selection_anchor_info(~cursor_edge, z_init)
    )
  ) {
  | Some(anchor_info) => restore_selection(z, anchor_info)
  | None => z
  };
};
