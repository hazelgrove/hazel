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

/* The caret at the start (Left) or end (Right) of the program: the zipper
   that moving a token at a time until it gets there ends at, built outright.
   Each of those steps is a Zipper.move, which reassembles what it passes, so
   walking is quadratic in the length of the program. Test_Move checks the two
   agree. As with the walk, a caret already there leaves [z] as it was. */
let to_extreme = (d: Direction.t, z: t): t => {
  let unselected = unselect(z);
  let { siblings, ancestors }: Relatives.t = unselected.relatives;
  let there =
    List.is_empty(ancestors)
    && List.is_empty((d == Left ? fst : snd)(siblings));
  /* Except that a caret inside the first token moves out of it. */
  there && (unselected.caret == Outer || d == Right)
    ? z
    /* unselect_and_zip reassembles; Zipper.zip would keep a multi-shard
       tile split when directional_unselect popped its closing shard to
       keep an Inner caret on its right. */
    : {
      ...Zipper.unzip(~direction=d, Zipper.unselect_and_zip(unselected)),
      selection: unselected.selection,
      refractors: z.refractors,
    };
};

/* A complete token cannot join a sibling. Cross it if its characters
   advance on one row and its far edge reaches or falls short of the goal.
   Grout and line breaks have no inner caret, even when a break spans
   reserved rows. Leave any overshoot to ByChar. */
let towards = (~measured, ~goal, d: Direction.t, z: t) => {
  let before_goal = p =>
    Piece.is_complete(p)
    && (Option.is_some(Piece.token_of(p)) || Piece.is_grout(p))
    && {
      let Measured.{ origin, last } = Measured.find_p(p, measured);
      (origin.row == last.row ? origin.col < last.col : Piece.is_linebreak(p))
      && (
        switch (d) {
        | Left => Point.compare(goal, origin) <= 0
        | Right => Point.compare(last, goal) <= 0
        }
      );
    };
  let (l, r) = z.relatives.siblings;
  switch (z.caret, z.selection.content) {
  | (Outer, []) =>
    let (crossed, rest) =
      List.split_while(d == Left ? List.rev(l) : r, ~f=before_goal);
    switch (crossed) {
    | [] => local(ByChar, d, z)
    | [_, ..._] =>
      let siblings =
        d == Left
          ? (List.rev(rest), List.rev_append(crossed, r))
          : (l @ crossed, rest);
      Some({
        ...z,
        relatives:
          Relatives.reassemble({
            ...z.relatives,
            siblings,
          }),
      });
    };
  | (Inner(_), _)
  | (Outer, [_, ..._]) => local(ByChar, d, z)
  };
};

let to_point = (~measured: Measured.t, ~goal: Point.t, z: t): option(t) =>
  Some(
    do_towards_point(~measured, towards(~measured, ~goal), goal, z)
    |> Option.value(~default=z),
  );

/* Do move_action until the indicated piece is such that piece_p is true,
   restarting from the beginning/end if not found in forward direction.
   If no such piece is found, don't move. */
let move_until_wrap = (p, d, z) =>
  switch (do_until(local(ByToken, d), p, z)) {
  | None =>
    let z = to_extreme(Direction.toggle(d), z);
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
/* The ordinary caret stops on the projector. An explicit jump into
   folded code also needs to know which folds stand in the way. */
let rec projector_path = (id: Id.t, seg: Segment.t) =>
  List.find_map(seg, ~f=p =>
    if (Id.equal(Piece.id(p), id)) {
      Some([]);
    } else {
      switch (p) {
      | Tile(t) => List.find_map(t.children, ~f=projector_path(id))
      | Projector(pr) =>
        Option.map(projector_path(id, [pr.syntax]), ~f=rest =>
          [pr, ...rest]
        )
      | Grout(_)
      | Secondary(_) => None
      };
    }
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
      | [Projector(_) as p, ..._]
          when Option.is_some(projector_path(id, [p])) =>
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

/* Look past layout at the focus, never back over a token the user typed.
   The operand immediately before a new delimiter can itself be new,
   as with the condition in 'if ' followed by Tab. */
let rec before_layout = rs =>
  switch (Relatives.pop(Left, rs)) {
  | Some((Secondary(s), rest)) when Secondary.is_space(s) =>
    before_layout(rest)
  | Some((Grout(_), rest)) => before_layout(rest)
  | Some((Tile(_) | Secondary(_) | Projector(_), _))
  | None => Relatives.tokens_before(rs)
  };

/* The body after 'in' is a sibling. A written '?' is a tile, so it
   never appears in Segment.holes. */
let completion_target = (~was, ~before, z, delimiter: Tile.t) => {
  let* (seg, i, p) = Segment.find_ctx(Zipper.zip(z), delimiter.id);
  let* t =
    switch (p) {
    | Tile(t) => Some(t)
    | Grout(_)
    | Secondary(_)
    | Projector(_) => None
    };
  let next = Tile.child_index_before(t, Tile.r_shard(delimiter)) + 1;
  let rec leading = rs =>
    switch (Relatives.pop(Left, rs)) {
    | Some((Secondary(s), rest)) when Secondary.is_space(s) => leading(rest)
    | Some((Grout({ shape: Convex, id, _ }), rest))
        when
          next > 0
          && Relatives.tokens_before(rest)
          >= before_layout(Zipper.unselect(was).relatives) =>
      Some(id)
    | Some((Tile(_) | Grout(_) | Secondary(_) | Projector(_), _))
    | None => None
    };
  let children = List.drop(t.children, next);
  let first = child =>
    List.find(Segment.holes(child), ~f=g => g.shape == Convex)
    |> Option.map(~f=Grout.id);
  switch (
    Option.first_some(leading(before), List.find_map(children, ~f=first))
  ) {
  | Some(id) => Some((Direction.Left, id))
  | None =>
    switch (Segment.next_content(~skip=Piece.is_secondary, seg, i + 1)) {
    | Some((_, Grout({ shape: Convex, id, _ })))
        when snd(Tile.nibs(t)).shape != Convex =>
      Some((Left, id))
    /* With no following operand hole, jumping past a filled form depends only on t. */
    | _
        when
          Tile.is_complete(t) && Tile.r_shard(t) > Tile.r_shard(delimiter) =>
      Some((Right, t.id))
    /* Without a target in this form, keep the insertion point regardless of the next sibling. */
    | _ => None
    }
  };
};

/* Use the delimiter that typing actually produced. Its form may have
   acquired a new id, or its two brackets may now be a single token. */
let after_completion = (~was, z: t) => {
  let rec delimiter = z =>
    switch (Relatives.pop(Left, z.relatives)) {
    | Some((Secondary(_) | Grout(_), _)) =>
      let* prev = move(Left, z);
      delimiter(prev);
    | Some((Tile(t), before)) => Some((t, before, z))
    | Some((Projector(_), _))
    | None => None
    };
  let* (t, before, at_delimiter) = delimiter(z);
  let token = Tile.token(t, Tile.r_shard(t));
  if (Token.is_empty_tuple(token)
      || Token.is_empty_list(token)
      || Token.is_empty_module(token)) {
    by_char(Left, at_delimiter);
  } else if (Tile.is_multidelimiter(t)) {
    switch (completion_target(~was, ~before, z, t)) {
    | Some((side, id)) => jump_to_side_of_id(side, z, id)
    | None => Some(z)
    };
  } else {
    None;
        /* A trigger may have consumed the entire call, leaving its
           operand beside the caret. Keep the trigger's own placement. */
  };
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

let to_start: t => t = to_extreme(Left);

let to_end: t => t = to_extreme(Right);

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
  Zipper.directional_unselect(d, z);
};

let unselect_at_focus = Zipper.unselect;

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
