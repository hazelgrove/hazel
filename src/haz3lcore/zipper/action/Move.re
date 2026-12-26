open Util;
open OptUtil.Syntax;
open Zipper;
open Poly;

let by_char_left = (z: t): option(t) =>
  switch (z.caret, Caret.nhbr_max_idx(Left, z)) {
  | (Outer, None) => move(Left, z)
  | (Outer, Some(max_idx)) => z |> Caret.set(Inner(max_idx)) |> move(Left)
  | (Inner(char), None | Some(_)) when char == 0 =>
    z |> Caret.set(Outer) |> Option.some
  | (Inner(char), None | Some(_)) =>
    z |> Caret.set(Inner(char - 1)) |> Option.some
  };

let by_char_right = (z: t): option(t) =>
  switch (z.caret, Caret.nhbr_max_idx(Right, z)) {
  | (Outer, None) => move(Right, z)
  | (Outer, Some(_)) => z |> Caret.set(Inner(0)) |> Option.some
  | (Inner(char), Some(max_idx)) when char >= max_idx =>
    z |> Caret.set(Outer) |> move(Right)
  | (Inner(_), None) =>
    /* Inner references the right-side piece. If the right neighbor
     * isn't a multi-char token (grout, projector, single-char token,
     * or empty), `Inner(char)` has no valid internal position to step
     * to — collapse to Outer and pop. Without this, `do_towards_point`
     * loops when Inner was set by a prior char-level selection and
     * the post-unselect right neighbor can't accept it: col advances
     * by 1 per step but row never changes, so `(Under, _)` keeps
     * recursing. */
    z |> Caret.set(Outer) |> move(Right)
  | (Inner(char), Some(_)) =>
    z |> Caret.set(Inner(char + 1)) |> Option.some
  };

let by_char = (d: Direction.t, z: t): option(t) =>
  switch (d) {
  | Left => by_char_left(z)
  | Right => by_char_right(z)
  };

let by_token = (d: Direction.t, z: t): option(t) =>
  switch (z.caret) {
  | Outer => move(d, z)
  | Inner(_) =>
    let z = Caret.set(Outer, z);
    switch (d) {
    | Left => Some(z)
    | Right => move(Right, z)
    };
  };

/* === Indentation-transparent caret movement ===
   Arrow movement never RESTS inside leading whitespace: a position is
   skippable iff everything left of it at its level, up to a linebreak
   (or buffer start at top level), is spaces AND its right neighbor is
   a space. Kept positions: first content (right = content), line ends
   (right = linebreak / nothing), and a blank line's single position —
   every line keeps at least one reachable position. Clicks (Point
   moves) and selection resizing are exempt: click into indentation
   and movement is normal until the caret exits the run. */
let in_skippable_indent = (z: t): bool =>
  z.caret == Outer
  && List.is_empty(z.selection.content)
  && (
    switch (z.relatives.siblings) {
    | (l, [Piece.Secondary(w), ..._]) when Secondary.is_space(w) =>
      let rec all_white = (ps: list(Piece.t)) =>
        /* scanning right-to-left from the caret */
        switch (ps) {
        | [] => List.is_empty(z.relatives.ancestors) /* buffer start */
        | [Piece.Secondary(s), ...rest] =>
          Secondary.is_space(s)
            ? all_white(rest) : Secondary.is_linebreak(s)
        | _ => false
        };
      all_white(List.rev(l));
    | _ => false
    }
  );

let local = (chunkiness: Action.chunkiness, d: Direction.t, z: t): option(t) => {
  let z = unselect(z);
  switch (chunkiness) {
  | ByToken => by_token(d, z)
  /* BySmart is a selection-only granularity; for caret movement it
   * degrades to ByChar. Never emitted for Move actions in practice. */
  | ByChar
  | BySmart => by_char(d, z)
  };
};

/* Do move_action until the indicated piece is such that piece_p is true,
   restarting from the beginning/end if not found in forward direction.
   If no such piece is found, don't move. */
let move_until_wrap = (p, d, z) =>
  switch (do_until(local(ByToken, d), p, z)) {
  | None =>
    let z = do_to_extreme(local(ByToken, Direction.toggle(d)), z);
    do_until(local(ByToken, d), p, z);
  | Some(z) => Some(z)
  };

/* This moves the caret to the directionmost edge of
 * the piece with the target id. Note that this may not
 * mean that the piece at that id will be considered
 * indicated from the point of view of the code deco
 * and cursor info display. This is true even when the
 * direction is set to the Left, though in relatively
 * few cases including for example `true && !|flag`,
 * where the caret (|) is at the leftmost edge of
 * `flag`, but the not operator ("!") is indicated */
let jump_to_side_of_id_by_walking = (d: Direction.t, z, id): option(t) => {
  let at_piece =
    fun
    | (_, Some(piece)) when d == Left => Piece.id(piece) == id
    | (Some(piece), _) when d == Right => Piece.id(piece) == id
    | _ => false;
  let z = do_to_extreme(local(ByToken, d), z);
  at_piece(Zipper.generalized_neighbors(z))
    ? Some(z) : do_until(local(ByToken, Direction.toggle(d)), at_piece, z);
};

/* Where the walk above ends, found without walking. It goes to one end of
 * the program and steps a token at a time back until the piece is beside
 * the caret: a Zipper.move per token, so focusing a projector near the end
 * of a long program pays for every token before it. `local` steps into
 * tiles but not into a projector's syntax, so when the piece is reached
 * through tiles alone the walk stops at the one boundary beside it, in its
 * own segment: nothing earlier in the walk's order has it as a neighbour
 * (a tile's own children come after its left side and before its right
 * side). That zipper is built here directly. A piece inside a projector's
 * syntax, or no such piece, is left to the walk. Test_Move checks the two
 * agree. */
let rec has_id_deep = (id: Id.t, seg: Segment.t): bool =>
  List.exists(
    ~f=
      (p: Piece.t) =>
        Id.equal(Piece.id(p), id)
        || (
          switch (p) {
          | Tile(t) => List.exists(t.children, ~f=has_id_deep(id))
          | Projector(pr) => has_id_deep(id, [pr.syntax])
          | Grout(_)
          | Secondary(_) => false
          }
        ),
    seg,
  );

exception Not_through_tiles;

/* The relatives with [id] beside the caret on side [d] of it, if [id] is
 * reached through tiles alone. */
let relatives_beside_id =
    (d: Direction.t, id: Id.t, seg: Segment.t): option(Relatives.t) => {
  let rec in_seg =
          (seg: Segment.t, ancestors: Ancestors.t): option(Relatives.t) => {
    let rec go = (pre_rev: Segment.t, suf: Segment.t) =>
      switch (suf) {
      | [] => None
      | [p, ...rest] when Piece.id(p) == id =>
        let pre = List.rev(pre_rev);
        Some(
          Relatives.{
            siblings:
              switch (d) {
              | Left => (pre, suf)
              | Right => (pre @ [p], rest)
              },
            ancestors,
          },
        );
      | [Tile(t) as p, ...rest] =>
        let sibs = (List.rev(pre_rev), rest);
        let n = List.length(t.children);
        let rec child = k =>
          if (k >= n) {
            None;
          } else {
            let (before, after) = ListUtil.split_n(k, t.children);
            let (c, after) =
              switch (after) {
              | [c, ...after] => (c, after)
              | [] => failwith("relatives_beside_id: child index")
              };
            let anc: Ancestor.t = {
              id: t.id,
              form: t.form,
              sort: t.sort,
              shards: ListUtil.split_n(k + 1, t.shards),
              children: (before, after),
            };
            switch (in_seg(c, [(anc, sibs), ...ancestors])) {
            | Some(_) as found => found
            | None => child(k + 1)
            };
          };
        switch (child(0)) {
        | Some(_) as found => found
        | None => go([p, ...pre_rev], rest)
        };
      | [Projector(_) as p, ..._] when has_id_deep(id, [p]) =>
        raise(Not_through_tiles)
      | [p, ...rest] => go([p, ...pre_rev], rest)
      };
    go([], seg);
  };
  switch (in_seg(seg, [])) {
  | found => found
  | exception Not_through_tiles => None
  };
};

/* For tests: jumps made without walking. */
let direct_jumps = ref(0);

let jump_to_side_of_id = (d: Direction.t, z, id): option(t) => {
  let z' = unselect(z);
  switch (relatives_beside_id(d, id, Zipper.zip(z'))) {
  | Some(relatives) =>
    incr(direct_jumps);
    Some({
      ...z',
      relatives,
      caret: Outer,
    });
  | None => jump_to_side_of_id_by_walking(d, z, id)
  };
};

/* Caret-position invariant for the char-level selection model:
 *   `Inner(n)` is right-neighbor-relative — the right-generalized
 *   neighbor must be a Piece P with `piece_max_idx(P) >= n`.
 * `by_char` / `by_token` movements maintain this via `set + move`.
 * Selection operations that lift content + reassemble can break it
 * (reassemble may absorb the named piece into an ancestor or shuffle
 * adjacent Secondaries across the caret). Such transitions must
 * re-canonicalize the structural state before setting an Inner caret;
 * the helpers below do that via `jump_to_shard`. */

/* (tile_id, shard_idx) precisely identifies a single shard of a tile.
 * Shards of a multi-shard tile share `tile_id` so id alone is
 * ambiguous; `shard_idx` is the shard's index within the tile's label. */
type inner_locator =
  | Shard(Id.t, int)
  | SecondaryId(Id.t);

let inner_locator_of_piece = (p: option(Piece.t)): option(inner_locator) =>
  switch (p) {
  | Some(Tile(t)) =>
    switch (t.shards) {
    | [idx] => Some(Shard(t.id, idx))
    | _ => None
    }
  | Some(Secondary(s)) => Some(SecondaryId(s.id))
  | Some(Grout(_) | Projector(_))
  | None => None
  };

/* Navigate so the right-generalized neighbor is the shard identified
 * by (tile_id, shard_idx). by_token-based, so the resulting structural
 * state is canonical. */
let jump_to_shard = (z: t, tile_id: Id.t, shard_idx: int): option(t) => {
  let at_target = ((_, r): Zipper.neighbors) =>
    switch (r) {
    | Some(Piece.Tile(t)) =>
      Id.equal(t.id, tile_id)
      && (
        switch (t.shards) {
        | [idx] => idx == shard_idx
        | _ => false
        }
      )
    | _ => false
    };
  let z = do_to_extreme(local(ByToken, Left), z);
  at_target(Zipper.generalized_neighbors(z))
    ? Some(z) : do_until(local(ByToken, Right), at_target, z);
};

/* Post-unselect canonicalization for collapsing a char-level selection
 * to an Inner caret target. Pre-unselect, capture the boundary piece
 * via `inner_locator_of_piece`; pass `target_caret` and `locator` here after
 * `Zipper.directional_unselect`. No-op for Outer targets or when the
 * boundary piece isn't a token. Comments need the same restoration as
 * tiles: reassembly can leave them to the left of another token while
 * Inner still indexes the original comment. */
let canonicalize_inner_unselect =
    (~locator: option(inner_locator), ~target_caret: CaretBase.t, z: t): t =>
  switch (locator, target_caret) {
  | (Some(Shard(tile_id, shard_idx)), Inner(_)) =>
    switch (jump_to_shard(z, tile_id, shard_idx)) {
    | Some(z') => Zipper.Caret.set(target_caret, z')
    | None => Zipper.Caret.set(target_caret, z)
    }
  | (Some(SecondaryId(id)), Inner(_)) =>
    switch (jump_to_side_of_id(Left, z, id)) {
    | Some(z') => Zipper.Caret.set(target_caret, z')
    | None => z
    }
  | _ => z
  };

/* Moves to the side of the tile with the given id where it is indicated: the
 * left, or else the right. None if it is indicated at neither. */
let jump_to_id_indicated = (z: t, id: Id.t): option(t) => {
  let* z_l = jump_to_side_of_id(Left, z, id);
  let* indicated_id = Indicated.index(z_l);
  if (id == indicated_id) {
    Some(z_l);
  } else {
    let* z_r = jump_to_side_of_id(Right, z, id);
    let* indicated_id = Indicated.index(z_r);
    id == indicated_id ? Some(z_r) : None;
  };
};

/* Moves to the tile with the given id: where it is indicated, which may be
 * inside its token. No position indicates a token of one character with a term
 * right beside it on both sides, like `+` in n+m, nor the label of a
 * projection; then one character into it, or past it if it has only one. */
let jump_to_tile = (z: t, id: Id.t): option(t) =>
  switch (jump_to_id_indicated(z, id)) {
  | Some(z) => Some(z)
  | None =>
    let* z_l = jump_to_side_of_id(Left, z, id);
    by_char(Right, z_l);
  };

let to_next_grout: (Direction.t, t) => option(t) =
  move_until_wrap(neighbors =>
    switch (neighbors) {
    | (Some(Grout(_)), _) => true
    | _ => false
    }
  );

/* Refractors reserve empty rows below the probed tile that hold no caret
 * positions; vertical movement skips past a reserved range in dir. */
let skip_refractor_dead_rows =
    (
      ~refractor_rows: Id.Map.t(int),
      ~measured: Measured.t,
      ~dir: int,
      candidate: int,
    )
    : int =>
  Id.Map.fold(
    refractor_rows, ~init=candidate, ~f=(~key as id, ~data as height, acc) =>
    switch (Measured.find_by_id(id, measured)) {
    | Some({ last, _ })
        when height > 0 && acc >= last.row + 1 && acc <= last.row + height =>
      dir > 0 ? last.row + height + 1 : last.row
    | _ => acc
    }
  );

let vertical =
    (
      ~col_target: int,
      ~measured: Measured.t,
      ~refractor_rows: Id.Map.t(int),
      d: Action.vertical,
      z: t,
    )
    : option(t) => {
  let dir = d == Down ? 1 : (-1);
  let from_row = Zipper.Caret.point(measured, z).row;
  let goal =
    Point.{
      col: col_target,
      row:
        skip_refractor_dead_rows(
          ~refractor_rows,
          ~measured,
          ~dir,
          from_row + dir,
        ),
    };
  do_towards_point(~force_progress=true, ~measured, local(ByChar), goal, z);
};

/* A move across a complete program can reuse its assembled pieces.
   Keep walking through missing shards, where reassembly can change the
   shape of the tree, or from a partial selection. */
let assembled = (z: t) =>
  if (!Selection.is_empty(z.selection)) {
    None;
  } else {
    let seg = Zipper.zip(z);
    List.is_empty(Segment.incomplete_tiles_deep(seg)) ? Some(seg) : None;
  };

/* For a distant click, skip to the line break on the approach side
   of the desired row. Walk the remaining columns with the usual tie
   breaking, including inner carets and wide characters. */
let near_row = (~measured, ~goal: Point.t, z: t) => {
  let row = Caret.point(measured, z).row;
  if (abs(row - goal.row) < 2) {
    z;
  } else {
    let down = row < goal.row;
    let jump = () => {
      let* seg = assembled(z);
      let at_row = (p: Piece.t) =>
        Piece.is_linebreak(p)
        && Option.exists(
             Measured.find_opt_by_id(Piece.id(p), measured),
             ~f=(m: Measured.measurement) =>
             (down ? m.last.row : m.origin.row) == goal.row
           );
      let (left, right) = List.split_while(seg, ~f=p => !at_row(p));
      switch (right) {
      | [] => None
      | [br, ...rest] =>
        Some({
          ...z,
          caret: Outer,
          relatives: {
            ancestors: [],
            siblings: down ? (left @ [br], rest) : (left, right),
          },
        })
      };
    };
    Option.value(jump(), ~default=z);
  };
};

let to_point = (~measured: Measured.t, ~goal: Point.t, z: t): option(t) => {
  let z = near_row(~measured, ~goal, z);
  Some(
    do_towards_point(~measured, local(ByChar), goal, z)
    |> Option.value(~default=z),
  );
};

let extreme = (direction, z) =>
  switch (assembled(z)) {
  | None => do_to_extreme(local(ByToken, direction), z)
  | Some(seg) => {
      ...Zipper.unzip(~direction, seg),
      refractors: z.refractors,
    }
  };
let to_start = z => extreme(Left, z);
let to_end = z => extreme(Right, z);

/* Neighbor in direction d is horizontal whitespace (space, not linebreak) */
let space_on = (d: Direction.t, z: t): bool =>
  switch (d, Zipper.generalized_neighbors(z)) {
  | (Right, (_, Some(Secondary(s)))) => Secondary.is_space(s)
  | (Left, (Some(Secondary(s)), _)) => Secondary.is_space(s)
  | _ => false
  };

let rec skip_spaces = (d: Direction.t, z: t): t =>
  if (space_on(d, z)) {
    switch (local(ByToken, d, z)) {
    | Some(z') => skip_spaces(d, z')
    | None => z
    };
  } else {
    z;
  };

/* Move to the literal line boundary, without crossing it. */
let to_linebreak_raw = (d: Direction.t, z: t): option(t) =>
  do_until_text_linebreak(
    (d, z) => local(multiline_step(d, z) ? ByChar : ByToken, d, z),
    d,
    z,
  );

/* Move to the line boundary, then skip back past leading/trailing
 * spaces to the first/last content on the line. A line of only spaces
 * has no content, so stay at the boundary. */
let to_linebreak = (d: Direction.t, z: t): option(t) => {
  let+ z = to_linebreak_raw(d, z);
  let skipped = skip_spaces(Direction.toggle(d), z);
  Zipper.linebreak_on(
    Direction.toggle(d),
    Zipper.generalized_neighbors(skipped),
  )
    ? z : skipped;
};

let to_next_problem =
    (
      ~measured: Measured.t,
      ~problem_ids: Sequence.t(Id.t),
      d: Direction.t,
      z: t,
    )
    : option(t) => {
  let cursor_pos = Zipper.Caret.point(measured, z);
  /* Orders points by how soon they come when going in direction d */
  let compare = (p1: Point.t, p2: Point.t): int =>
    switch (d) {
    | Right => Point.compare(p1, p2)
    | Left => Point.compare(p2, p1)
    };
  /* Each problem's tile, from where it is met to where it is left */
  let tiles =
    problem_ids
    |> Sequence.filter_map(~f=id => {
         let+ { origin, last } = Measured.find_by_id(id, measured);
         switch (d) {
         | Right => (id, origin, last)
         | Left => (id, last, origin)
         };
       })
    |> Sequence.to_list
    |> List.sort(~compare=((_, p1, _), (_, p2, _)) => compare(p1, p2));
  /* The caret may land anywhere on a tile, so the next problem is the one with
     the next landing, which is not always the next tile. Only the tiles met
     before the landing found so far are tried. */
  let next_after = (start: option(Point.t)): option(t) => {
    let is_after = p => Option.for_all(start, ~f=s => compare(p, s) > 0);
    List.fold_until(
      tiles,
      ~init=None,
      ~f=
        (best, (id, met, left)) =>
          switch (best) {
          | Some((p, _)) when compare(met, p) > 0 => Stop(best)
          | Some(_)
          | None when !is_after(left) => Continue(best)
          | Some(_)
          | None =>
            let landing = {
              let+ z = jump_to_tile(z, id);
              (Zipper.Caret.point(measured, z), z);
            };
            switch (landing, best) {
            | (Some((p, _)), None) when is_after(p) => Continue(landing)
            | (Some((p, _)), Some((p_best, _)))
                when is_after(p) && compare(p, p_best) < 0 =>
              Continue(landing)
            | (Some(_) | None, _) => Continue(best)
            };
          },
      ~finish=Fun.id,
    )
    |> Option.map(~f=snd);
  };
  switch (next_after(Some(cursor_pos))) {
  | Some(z) => Some(z)
  | None => next_after(None) /* wrap around */
  };
};

let move_dispatch =
    (
      ~statics: Language.Statics.Map.t,
      ~problem_ids: Sequence.t(Id.t),
      ~col_target: int,
      ~measured: Measured.t,
      ~refractor_rows: Id.Map.t(int),
      d: Action.move,
      z: t,
    )
    : option(t) =>
  switch (d) {
  | Local(d, chunk) => local(chunk, d, z)
  | Start => Some(to_start(z))
  | End => Some(to_end(z))
  | Line(d) => to_linebreak(d, z)
  | Vertical(d, _) => vertical(~measured, ~refractor_rows, ~col_target, d, z)
  | Point(goal, _) => to_point(~measured, ~goal, z)
  | Goal(Hole(d)) => to_next_grout(d, z)
  | Goal(NextProblem(d)) => to_next_problem(~measured, ~problem_ids, d, z)
  | Goal(TileId(id)) => jump_to_tile(z, id)
  | Goal(BindingSiteOfIndicatedVar) =>
    let* ci = Indicated.ci_of(z, statics);
    let* binding_id = Language.Statics.Map.binding_site_of(statics, ci);
    jump_to_tile(z, binding_id);
  };

let pre_unselect = (a: Action.move, z: t): t => {
  let d =
    switch (a) {
    | Local(d, _) => d
    | Vertical(Up, _) => Left
    | Vertical(Down, _) => Right
    | Start
    | End
    | Line(_)
    | Point(_)
    | Goal(_) => z.selection.focus
    };
  let landing_at_anchor = d != z.selection.focus;
  let target_caret: CaretBase.t =
    landing_at_anchor ? z.selection.anchor_caret : z.caret;
  let locator =
    inner_locator_of_piece(
      landing_at_anchor
        ? Selection.anchor_piece(z.selection)
        : Selection.focus_piece(z.selection),
    );
  let z = Zipper.directional_unselect(d, z);
  canonicalize_inner_unselect(~locator, ~target_caret, z);
};

/* Drop the selection, caret at its focus, which may be inside a token. */
let unselect_at_focus = (z: t): t =>
  Selection.is_empty(z.selection)
    ? z : pre_unselect(Local(z.selection.focus, ByChar), z);

let rec skip_indent = (~fuel=10000, d: Direction.t, z: t): t =>
  if (fuel <= 0 || !in_skippable_indent(z)) {
    z;
  } else {
    switch (local(ByChar, d, z)) {
    | Some(z) => skip_indent(~fuel=fuel - 1, d, z)
    | None => z
    };
  };

let go =
    (
      ~statics: Language.Statics.Map.t,
      ~problem_ids: Sequence.t(Id.t),
      ~col_target: int,
      ~measured: Measured.t,
      ~refractor_rows: Id.Map.t(int),
      a: Action.move,
      z: t,
    )
    : option(t) =>
  if (Selection.is_empty(z.selection)) {
    move_dispatch(
      ~statics,
      ~problem_ids,
      ~col_target,
      ~measured,
      ~refractor_rows,
      a,
      z,
    );
  } else {
    let z = pre_unselect(a, z);
    switch (a) {
    // By char or smart just unselects (movement within selection)
    | Local(Left, ByChar | BySmart)
    | Local(Right, ByChar | BySmart) => Some(z)
    | _ =>
      /* Always empty selection on move action,
       * even if we don't actually move */
      Some(
        move_dispatch(
          ~statics,
          ~problem_ids,
          ~col_target,
          ~measured,
          ~refractor_rows,
          a,
          z,
        )
        |> Option.value(~default=z),
      )
    };
  };
