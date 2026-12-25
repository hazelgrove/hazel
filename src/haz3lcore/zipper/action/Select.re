open Util;
open OptUtil.Syntax;
open Zipper;
open Poly;

/* The steps of each size, made of the token steps that Zipper.extend gives a
 * walk. The loops below take them many times and join only at the end. */
let by_token = (step: step, d: Direction.t, z: t): option(t) =>
  /* Only extending left from an Inner caret with an empty selection needs
   * to first move past the token; with a non-empty selection the caret is
   * the selection's, so `move(Right)` would collapse it. */
  if (z.caret != Outer && d == Left && Selection.is_empty(z.selection)) {
    z
    |> Zipper.Caret.set(Outer)
    |> Zipper.move(Right)
    |> Option.bind(~f=step(d));
  } else {
    z |> Zipper.Caret.set(Outer) |> step(d);
  };

/* Max inner index for a piece (Token.length - 2, or None for non-tokens / single-char) */
let piece_max_idx = (p: Piece.t): option(int) => {
  let* tok = Piece.token_of(p);
  let max_idx = Token.length(tok) - 2;
  max_idx < 0 ? None : Some(max_idx);
};

/* Max inner index of the token at the selection's focus */
let focus_max_idx = (z: Zipper.t): int =>
  switch (Selection.focus_piece(z.selection)) {
  | Some(p) => piece_max_idx(p) |> Option.value(~default=0)
  | None => 0
  };

/* Set caret to the edge of a token when entering it from direction d.
 * Right means entering from the left (set Inner(0)),
 * Left means entering from the right (set Inner(max_idx)). */
let enter_token_edge = (d: Direction.t, max_idx: int, z: Zipper.t): Zipper.t =>
  switch (d) {
  | Right => Zipper.Caret.set(Inner(0), z)
  | Left => Zipper.Caret.set(Inner(max_idx), z)
  };

/* Character-level selection: grow the selection by one character in
 * direction d. Uses anchor_caret to track partial tokens at the
 * anchor end of the selection. */
let rec by_char = (step: step, d: Direction.t, z: Zipper.t): option(Zipper.t) => {
  let is_growing = Selection.is_empty(z.selection) || d == z.selection.focus;

  if (is_growing) {
    grow_by_char(step, d, z);
  } else {
    shrink_by_char(step, d, z);
  };
}

and grow_by_char =
    (step: step, d: Direction.t, z: Zipper.t): option(Zipper.t) => {
  let is_empty = Selection.is_empty(z.selection);
  /* Ensure focus direction matches growth direction */
  let z =
    if (is_empty) {
      {
        ...z,
        selection: {
          ...z.selection,
          focus: d,
        },
      };
    } else {
      z;
    };

  switch (z.caret) {
  | Inner(n) when is_empty =>
    /* Starting from inside a token: pop it into selection and set
     * anchor_caret. max_idx must be read post-grow via focus_max_idx;
     * Siblings.neighbor pre-grow returns the whole multi-shard tile
     * (token_of=None, defaults to 0), which would force Outer here
     * and over-select. */
    switch (d) {
    | Right =>
      let+ z =
        step(
          d,
          {
            ...z,
            caret: Outer,
          },
        );
      let z = {
        ...z,
        selection: {
          ...z.selection,
          anchor_caret: CaretBase.Inner(n),
        },
      };
      let max_idx = focus_max_idx(z);
      n < max_idx
        ? Zipper.Caret.set(Inner(n + 1), z) : Zipper.Caret.set(Outer, z);
    | Left =>
      let+ z =
        {
          ...z,
          caret: Outer,
          selection: {
            ...z.selection,
            focus: Left,
          },
        }
        |> Zipper.move(Right)
        |> Option.bind(~f=step(d));
      let z = {
        ...z,
        selection: {
          ...z.selection,
          anchor_caret: CaretBase.Inner(n),
        },
      };
      n > 0
        ? Zipper.Caret.set(Inner(n - 1), z) : Zipper.Caret.set(Outer, z);
    }

  | Inner(n) =>
    /* Already have a selection; caret is inside the focus-side
     * boundary piece of selection.content. */
    let max_idx = focus_max_idx(z);
    switch (z.selection.focus) {
    | Right when n < max_idx => Some(Zipper.Caret.set(Inner(n + 1), z))
    | Right => Some(Zipper.Caret.set(Outer, z))
    | Left when n > 0 => Some(Zipper.Caret.set(Inner(n - 1), z))
    | Left => Some(Zipper.Caret.set(Outer, z))
    };

  | Outer =>
    let* z = step(d, z);
    let+ p = Selection.end_piece(d, z.selection);
    switch (piece_max_idx(p)) {
    | None => z
    | Some(max_idx) => enter_token_edge(d, max_idx, z)
    };
  };
}

and shrink_by_char =
    (step: step, d: Direction.t, z: Zipper.t): option(Zipper.t) => {
  /* Shrinking: d is opposite to focus. Pulling focus toward anchor. */
  switch (z.caret) {
  | Inner(n) =>
    /* `at_crossover` is meaningful only within one token; with several
     * the anchor lives in another one and these index comparisons
     * would be coincidental. */
    let at_crossover =
      Selection.is_one_token(z.selection)
      && (
        switch (z.selection.anchor_caret) {
        | CaretBase.Outer =>
          switch (d) {
          | Left => n == 0
          | Right =>
            let max = focus_max_idx(z);
            n == max;
          }
        | CaretBase.Inner(an) =>
          switch (d) {
          | Left => n == an + 1 || n == an
          | Right => n == an - 1 || n == an
          }
        }
      );

    if (at_crossover) {
      let anchor_caret = z.selection.anchor_caret;
      switch (anchor_caret) {
      | CaretBase.Outer =>
        let anchor_dir = Direction.toggle(z.selection.focus);
        Some(
          Zipper.Caret.set(
            Outer,
            Zipper.directional_unselect(anchor_dir, z),
          ),
        );
      | CaretBase.Inner(an) =>
        let locator =
          Move.inner_locator_of_piece(Selection.anchor_piece(z.selection));
        let z = Zipper.directional_unselect(Left, z);
        Some(
          Move.canonicalize_inner_unselect(
            ~locator,
            ~target_caret=Inner(an),
            z,
          ),
        );
      };
    } else {
      switch (d) {
      | Left when n > 0 => Some(Zipper.Caret.set(Inner(n - 1), z))
      | Right =>
        let max = focus_max_idx(z);
        n < max
          ? Some(Zipper.Caret.set(Inner(n + 1), z))
          : step(d, z) |> Option.map(~f=Zipper.Caret.set(Outer));
      | Left =>
        /* n == 0 but not at crossover: more pieces; pop focus-side
         * piece back to siblings and continue at Outer. */
        step(d, z) |> Option.map(~f=Zipper.Caret.set(Outer))
      };
    };

  | Outer =>
    /* Focus is at a piece boundary. Look at the focus-side boundary
     * piece in the selection to see if we should enter it. */
    switch (Selection.focus_piece(z.selection)) {
    | None =>
      /* Empty selection — toggle and grow */
      let selection = Selection.toggle_focus(z.selection);
      grow_by_char(
        step,
        d,
        {
          ...z,
          selection,
        },
      );
    | Some(p) =>
      switch (piece_max_idx(p)) {
      | None =>
        /* Single-char / non-token piece: shrink by whole piece */
        step(d, z)
      | Some(max_idx) =>
        /* If entering from the focus side at Inner(entry_idx) would
         * coincide with anchor_caret's Inner index, skip the
         * intermediate state and collapse directly — also keeps the
         * caret column changing, which honors do_towards_point's
         * no-progress guard. Only meaningful within one token;
         * the Inner-branch at_crossover above has the same guard. */
        let entry_idx = d == Right ? 0 : max_idx;
        let crossover_at_edge =
          switch (z.selection.anchor_caret) {
          | CaretBase.Inner(an) =>
            Selection.is_one_token(z.selection) && an == entry_idx
          | Outer => false
          };
        if (crossover_at_edge) {
          let locator =
            Move.inner_locator_of_piece(Selection.anchor_piece(z.selection));
          let z = Zipper.directional_unselect(Left, z);
          Some(
            Move.canonicalize_inner_unselect(
              ~locator,
              ~target_caret=Inner(entry_idx),
              z,
            ),
          );
        } else {
          Some(enter_token_edge(d, max_idx, z));
        };
      }
    }
  };
};

/* Smart-rounded selection: char-granular while the selection stays
 * within the "starting token" (the token the selection was first
 * anchored in or entered). When the focus goes *past* the starting
 * token's edge — i.e., we extend into a new piece — the display
 * rounds up to the whole starting token (via `smart_rounded`).
 * Reaching the token's outer edge via a char step is *not* itself a
 * round-up; that at-edge state renders as a normal partial char
 * selection. The round-up fires only when the selection crosses into
 * a new piece.
 *
 * The underlying `anchor_caret` is preserved across round-up;
 * shrinking back to that one token clears `smart_rounded`, so the
 * original partial-token anchor re-displays automatically.
 *
 * - Nothing selected: bootstrap via by_char.
 * - One token, caret Inner: char step (no round-up).
 * - One token, caret Outer, shrinking: char step — re-enter the starting
 *   token at Inner(max_idx), or pop it if it is a single char.
 * - One token, caret Outer, growing: extend past the starting token by
 *   one whole token. If anchor_caret was Inner, set smart_rounded=true
 *   on this step — this is the "going past" transition.
 * - Several tokens: grow or shrink by a whole token. smart_rounded is
 *   kept until Selection.pop is back to one token. */
let by_smart = (step: step, d: Direction.t, z: Zipper.t): option(Zipper.t) => {
  let one_token = Selection.is_one_token(z.selection);
  let growing = d == z.selection.focus;
  if (Selection.is_empty(z.selection)
      || one_token
      && (z.caret != Outer || !growing)) {
    by_char(step, d, z);
  } else if (one_token) {
    let+ z = step(d, z);
    {
      ...z,
      selection: {
        ...z.selection,
        /* only visible if anchor_caret is Inner */
        smart_rounded: z.selection.anchor_caret != Outer,
      },
    };
  } else {
    /* The caret can be Inner here (reachable from a ByChar phase before a
     * chunkiness switch). Round the focus to the Outer edge first: Smart
     * mode operates with caret=Outer across tokens; otherwise the stale
     * Inner(n) gets re-interpreted against later focus tokens and produces
     * caret jumps several chars into them. The partial-token offset is
     * intentionally discarded — re-engaging the modifier resumes ByChar
     * from this Outer position. */
    z |> Zipper.Caret.set(Outer) |> step(d);
  };
};

let by = (chunkiness: Action.chunkiness) =>
  switch (chunkiness) {
  | ByChar => by_char
  | ByToken => by_token
  | BySmart => by_smart
  };

let local = (chunkiness: Action.chunkiness, d: Direction.t): (t => option(t)) =>
  Zipper.extend(step => by(chunkiness, step, d));

/* Basic term selection uses term data, which is out of date
 * with the parsing logic which makes list listerals. We also
 * treat tuples as including the parens (if any), though this
 * is a free choice. We also handle case rules, whose parent
 * term in tylr is considered to be the combination of the
 * rules and the scrutinee, but we want to consider it to be
 * the whole case expression. */
let term_id_of = (p: Piece.t, rel: Indicated.relation, z: t): option(Id.t) => {
  switch (p) {
  | Secondary(_) => None
  | Grout(_)
  | Projector(_) => Some(Piece.id(p))
  | Tile(t) =>
    switch (t.form, Zipper.parent(z)) {
    | (
        Form.Compound(Comma),
        Some(Tile({ form: Form.Compound(ListLit | Parens | Ap), id, _ })),
      ) =>
      Some(id)
    | (
        Form.Compound(Rule),
        Some(Tile({ form: Form.Compound(Case), id, _ })),
      )
        when rel == Sibling =>
      Some(id)
    | (Form.Compound(Rule), Some(Tile({ form: Form.Compound(Rule), _ })))
        when rel == Parent =>
      switch (z.relatives.ancestors) {
      | [_, (gp, _), ..._] => Some(gp.id)
      | _ => None
      }
    | _ => Some(Piece.id(p))
    }
  };
};

let tile = (id: Id.t, z: t): option(t) => {
  let* z = Move.jump_to_side_of_id(Left, z, id);
  switch (z.relatives.siblings) {
  | (_, []) => None
  | (l, [r, ...rs]) =>
    let z = Zipper.update_siblings(_ => (l, rs), z);
    let z = Zipper.replace_selection(Right, [r], z);
    Some(z);
  };
};

let current_tile = (z: t): option(t) => {
  let* id = Indicated.index(z);
  tile(id, z);
};

/* Select the containing case rule, if any */
let containing_rule = (z: t): option(t) => {
  let grow_left_by_piece = (z: t): option(t) => {
    switch (z.relatives.siblings) {
    | (_, []) => None
    | (l, [r, ...rs]) =>
      let z = Zipper.Caret.set(Outer, z);
      let z = Zipper.update_siblings(_ => (l, rs), z);
      /* Whole siblings are joined already, so this needs no rejoining */
      Some({
        ...z,
        selection: Selection.push(r, z.selection),
      });
    };
  };
  let shrink_right_by_piece = (z: t): option(t) => {
    switch (z.selection.content) {
    | [] => None
    | [_, ..._] as s =>
      let z = Zipper.Caret.set(Outer, z);
      let (s, p) = ListUtil.split_last(s);
      let z = Zipper.update_siblings(((l, r)) => (l, [p, ...r]), z);
      Some({
        ...z,
        selection: {
          ...z.selection,
          content: s,
        },
      });
    };
  };
  let rule_or_end_of_seg_to_right =
    fun
    | (_, None) => true
    | (_, Some(Piece.Tile({ form: Form.Compound(Rule), _ }))) => true
    | _ => false;
  let grow_right_until_case_or_rule = z =>
    Zipper.do_until_piece(grow_left_by_piece, rule_or_end_of_seg_to_right, z);
  /* shrink while the selection still ENDS in secondaries: the grow
     pass swept up the trailing linebreak + next line's indentation */
  let rec shrink_past_secondary = (z: t): option(t) =>
    switch (List.last(z.selection.content)) {
    | Some(Piece.Secondary(_)) =>
      switch (shrink_right_by_piece(z)) {
      | Some(z) => shrink_past_secondary(z)
      | None => Some(z)
      }
    | _ => Some(z)
    };
  let* z = current_tile(z);
  let* z = grow_right_until_case_or_rule(z);
  let* z = shrink_past_secondary(z);
  Some(z);
};

/* Check if a piece matches a shard, accounting for reassembled tiles.
 * A full tile like (0+1,1) matches shard 0 or shard 1 of the same tile. */
let piece_matches_shard = (piece: Piece.t, shard: Piece.t): bool =>
  piece == shard
  || (
    switch (piece, shard) {
    | (Tile(t1), Tile(t2)) =>
      Id.equal(t1.id, t2.id)
      && (
        switch (t2.shards) {
        | [s] => List.mem(t1.shards, s, ~equal=Poly.equal)
        | _ => false
        }
      )
    | _ => false
    }
  );

/* Select the (inclusive) range between two shards */
let shard_range = (l: Piece.t, r: Piece.t, z: t): option(t) => {
  let pl = neighbors =>
    switch (neighbors) {
    | (_, Some(piece)) => piece_matches_shard(piece, l)
    | _ => false
    };
  let pr = neighbors =>
    switch (neighbors) {
    | (Some(piece), _) => piece_matches_shard(piece, r)
    | _ => false
    };
  let* z =
    pl(Zipper.generalized_neighbors(z))
      ? Some(z) : Zipper.do_until(Move.local(ByToken, Left), pl, z);
  Zipper.extend(step => Zipper.do_until(by_token(step, Right), pr), z);
};

/* Select a term by its id using term_data extremes, without
 * needing to navigate to the term first. */
let term_by_extremes = (id: Id.t, term_data: TermData.t, z: t): option(t) =>
  switch (TermData.extreme_ids(id, term_data)) {
  | Some((lid, rid)) when Id.equal(lid, rid) =>
    /* Term bounded by a single tile (parens, brackets, etc.);
     * shard_range can't handle same-tile extremes after reassembly */
    tile(lid, z)
  | Some(_)
  | None =>
    let* (l, r) = TermData.extremes_shards(id, term_data);
    shard_range(l, r, z);
  };

/* Select the term of a piece at the caret. Optionally, we can consider
 * definitions to not include their bodies, and we can consider case
 * rules as separate pseudo-terms. */
let term_of_piece =
    (
      term_data: TermData.t,
      ~defs_exclude_bodies: bool,
      ~case_rules: bool,
      p: Piece.t,
      relation: Indicated.relation,
      z: t,
    )
    : option(t) =>
  switch (p) {
  | Tile({ form: Form.Compound(Let | TypeAlias | ModuleExp), _ })
      when defs_exclude_bodies =>
    tile(Piece.id(p), z)
  | Tile({ form: Form.Compound(Rule), _ }) when case_rules =>
    containing_rule(z)
  | Tile(_)
  | Grout(_)
  | Projector(_)
  | Secondary(_) =>
    let* id = term_id_of(p, relation, z);
    term_by_extremes(id, term_data, z);
  };

/* Select the currently indicated term */
let current_term =
    (term_data, ~defs_exclude_bodies, ~case_rules, z: t): option(t) => {
  let* { piece, relation, _ } = Indicated.for_decoration(z);
  term_of_piece(
    term_data,
    ~defs_exclude_bodies,
    ~case_rules,
    piece,
    relation,
    z,
  );
};

/* Select a term by id. Navigates to the term and uses current_term
 * (which applies special cases for defs, case rules, comma→parens).
 * No position may indicate its tile, as `+` in n+m; then the tile is the one
 * to the right of its left side. An id of no tile (e.g., Ap from
 * juxtaposition, where MakeTerm assigns a fresh id) falls back to
 * term_by_extremes. */
let term =
    (
      ~defs_exclude_bodies: bool,
      ~case_rules: bool,
      term_data: TermData.t,
      id: Id.t,
      z: t,
    )
    : option(t) =>
  switch (Move.jump_to_id_indicated(z, id)) {
  | Some(z) => current_term(term_data, ~defs_exclude_bodies, ~case_rules, z)
  | None =>
    let at_tile = {
      let* z = Move.jump_to_side_of_id(Left, z, id);
      let+ p = Siblings.neighbor(Right, z.relatives.siblings);
      (p, z);
    };
    switch (at_tile) {
    | Some((p, z)) =>
      term_of_piece(
        term_data,
        ~defs_exclude_bodies,
        ~case_rules,
        p,
        Sibling,
        z,
      )
    | None => term_by_extremes(id, term_data, z)
    };
  };

/* Select the containing run of secondary if any */
let containing_secondary_run = (z: t): option(t) => {
  let not_comment_or_space = (p: Piece.t) =>
    switch (p) {
    | Secondary(s) => Secondary.is_linebreak(s)
    | _ => true
    };
  let not_comment_or_space_to_right =
    fun
    | (_, Some(piece)) => not_comment_or_space(piece)
    | (_, None) => true;
  let not_comment_or_space_to_left =
    fun
    | (Some(piece), _) => not_comment_or_space(piece)
    | (None, _) => true;
  let grow_right_until_not_comment_or_space =
    Zipper.extend(step =>
      Zipper.do_until(by_token(step, Right), not_comment_or_space_to_right)
    );
  let move_left_until_not_comment_or_space = z =>
    not_comment_or_space_to_left(Zipper.generalized_neighbors(z))
      ? Some(z)
      : Zipper.do_until(
          Move.local(ByToken, Left),
          not_comment_or_space_to_left,
          z,
        );
  z
  |> OptUtil.replace(move_left_until_not_comment_or_space)
  |> grow_right_until_not_comment_or_space;
};

/* Select the token that was clicked: between two that touch, the one under the
 * mouse, which is on this side of the caret, and else the indicated one. For
 * the purposes of this function, contiguous spans of secondary are considered
 * a single token, although technically this is not the case */
let clicked_token = (~side: Direction.t, z: t): option(t) => {
  let side =
    switch (Siblings.neighbors(z.relatives.siblings)) {
    | (Some(l), Some(r))
        when !Piece.is_secondary(l) && !Piece.is_secondary(r) =>
      Some(side)
    | (Some(_) | None, Some(_) | None) => Indicated.direction(z)
    };
  switch (Indicated.for_index(z), side) {
  | (Some({ piece: Secondary(_), _ }), _) =>
    /* If there is secondary on both sides, select the
     * largest contiguous run of non-linebreak secondary */
    containing_secondary_run(z)
  | (Some(_), Some(Left)) when z.caret == Outer =>
    /* If we're on the far right side of a non-secondary piece, we
     * still prefer to select it over secondary to the right */
    let* z = Move.local(ByToken, Left, z);
    local(ByToken, Right, z);
  | (Some(_), _) => local(ByToken, Right, z)
  | (None, _) => None
  };
};

/* See `select_as_parent` */
let def_body_indicated =
    (z: t, info_map: Language.Statics.Map.t): option(Id.t) => {
  let* id = Indicated.index(z);
  let* parent_id = Language.Statics.Map.ancestors_of(id, info_map) |> List.hd;
  let* ci_parent = Language.Statics.Map.lookup_exp(parent_id, info_map);
  switch (ci_parent) {
  | { user_term: { term: Let(_, _, body) | TyAlias(_, _, body), _ }, _ } =>
    let body_id = Language.IdTagged.rep_id(body);
    id == body_id ? Some(body_id) : None;
  | _ => None
  };
};

/* Rules aren't treated as terms in the syntax model, but we
 * do want to treat them as possible parents for selection */
let parent_is_rule = (id: Id.t, z: t, info_map): option(Id.t) => {
  let is_case_or_rule = (p: Piece.t) =>
    switch (p) {
    | Tile({ form: Form.Compound(Case | Rule), _ }) => true
    | _ => false
    };
  let move_left_until_case_or_rule =
    Zipper.do_until(Move.local(ByToken, Left), neighbors =>
      switch (neighbors) {
      | (Some(piece), _) => is_case_or_rule(piece)
      | _ => false
      }
    );
  let is_inside_rule = (z: t) => {
    let* z = move_left_until_case_or_rule(z);
    let* { piece: p, _ } = Indicated.for_decoration(z);
    switch (p) {
    | Tile({ form: Form.Compound(Rule), id, _ }) => Some(id)
    | _ => None
    };
  };
  let parent_cls = {
    let* parent_id =
      Language.Statics.Map.ancestors_of(id, info_map) |> List.hd;
    let+ parent_statics = Language.Statics.Map.lookup(parent_id, info_map);
    Language.Statics.Info.cls_of(parent_statics);
  };
  switch (is_inside_rule(z)) {
  | Some(rule_id) when parent_cls == Some(Exp(Match)) => Some(rule_id)
  | _ => None
  };
};

let parent_term_id = (id: Id.t, z: t, info_map) =>
  switch (parent_is_rule(id, z, info_map)) {
  | Some(rule_id) => Some(rule_id)
  | None => Language.Statics.Map.ancestors_of(id, info_map) |> List.hd
  };

let is_rule_tile =
  fun
  | Piece.Tile({ form: Form.Compound(Rule), _ }) => true
  | _ => false;

/* Check if id has a module item cls (ModLet, ModType, etc.).
 * Module items are elaborated as nested Lets, so they need
 * special handling to avoid escalating between siblings. */
let has_mod_cls = (id, info_map) =>
  switch (Id.Map.find(info_map, id)) {
  | Some(
      Language.Statics.Info.InfoExp({
        cls: Mod(ModLet | ModType | ModuleMod | ModExp),
        _,
      }),
    ) =>
    true
  | Some(
      Language.Statics.Info.(
        InfoDrv(_) | InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) |
        InfoMod(_) |
        InfoSig(_) |
        InfoMPat(_) |
        InfoLabel(_) |
        Secondary(_)
      ),
    )
  | None => false
  };

/* Check if from_id is the body of the definition at parent_id.
 * Returns false for module items (elaborated as nested Lets
 * where each item appears as the "body" of the previous). */
let is_def_body = (from_id, parent_id, info_map) =>
  switch (Language.Statics.Map.lookup(parent_id, info_map)) {
  | Some(
      Language.Statics.Info.InfoExp({
        cls: Mod(ModLet | ModType | ModuleMod),
        _,
      }),
    ) =>
    false
  | Some(
      Language.Statics.Info.InfoExp({
        user_term: { term: Let(_, _, body) | TyAlias(_, _, body), _ },
        _,
      }),
    ) =>
    Language.IdTagged.rep_id(body) == from_id
  | _ => false
  };

/* Select a term as a parent. In general we use
 * defs_exclude_bodies=true so definitions are treated as
 * pseudo-terms (header only). But if the indicated piece
 * is the body of a definition, we use false so the parent
 * selection includes that body. Take care in refactoring
 * this, as it's easy to overgeneralize: only the body
 * of a def should exhibit this behavior, not the name
 * or def terms. */
let select_as_parent =
    (parent_id: Id.t, z: t, term_data: TermData.t, info_map) => {
  let defs_exclude_bodies = Option.is_none(def_body_indicated(z, info_map));
  term(~defs_exclude_bodies, ~case_rules=true, term_data, parent_id, z);
};

/* The parent of the term with this id, which the caret is beside. It need not
 * be the indicated one: beside the label of p.a that is the projection. */
let parent_of = (id: Id.t, z: t, term_data, info_map) => {
  let* parent_id = parent_term_id(id, z, info_map);
  select_as_parent(parent_id, z, term_data, info_map);
};

/* Escalate from a fully-matched selection to its parent.
 * Priority order:
 * 1. Def body → parent def (include body in selection)
 * 2. Module item → enclosing module tile {…}
 * 3. Inside case rule → enclosing rule tile |=>
 * 4. Default → parent term from info_map ancestors */
let escalate_from_term =
    (root_id: Id.t, parent_id: Id.t, z: t, term_data: TermData.t, info_map) =>
  if (is_def_body(root_id, parent_id, info_map)) {
    term(
      ~defs_exclude_bodies=false,
      ~case_rules=true,
      term_data,
      parent_id,
      z,
    );
  } else if (has_mod_cls(root_id, info_map)) {
    let* p = Zipper.parent(z);
    select_as_parent(Piece.id(p), z, term_data, info_map);
  } else {
    /* Find the closest enclosing rule tile in left siblings.
     * Left siblings are in document order, so reverse to
     * find the nearest one first. */
    let enclosing_rule =
      fst(z.relatives.siblings) |> List.rev |> List.find(~f=is_rule_tile);
    switch (enclosing_rule) {
    | Some(p) => select_as_parent(Piece.id(p), z, term_data, info_map)
    | None => select_as_parent(parent_id, z, term_data, info_map)
    };
  };

/* Select the smallest term strictly enclosing the current
 * selection (or cursor position if no selection). For empty
 * selections, this is the indicated term. For non-empty
 * selections, we find the root term of the selection using
 * measured ranges, then either select it (if it's bigger
 * than the selection) or escalate to its parent (if the
 * selection already covers it). */
let select_enclosing_term =
    (
      term_data: TermData.t,
      measured: Measured.t,
      info_map: Language.Statics.Map.t,
      z: t,
    )
    : option(t) => {
  switch (z.selection.content) {
  | [] =>
    current_term(term_data, ~defs_exclude_bodies=true, ~case_rules=true, z)
  | sel =>
    let z0 = Zipper.unselect(z);
    if (List.exists(~f=is_rule_tile, sel)) {
      /* Rule → case: rules aren't terms in term_data,
       * so escalate to the parent case expression */
      let* p = Zipper.parent(z0);
      select_as_parent(Piece.id(p), z0, term_data, info_map);
    } else {
      let* root_id =
        TermData.get_root_id_using_ranges(sel, term_data, measured);
      let root_sel =
        term(
          ~defs_exclude_bodies=false,
          ~case_rules=true,
          term_data,
          root_id,
          z0,
        );
      let sel_matches =
        Option.exists(root_sel, ~f=(z': Zipper.t) =>
          z'.selection.content == sel
        );
      if (sel_matches) {
        let* info = Id.Map.find(info_map, root_id);
        let* parent_id = Language.Info.ancestors_of(info) |> List.hd;
        escalate_from_term(root_id, parent_id, z0, term_data, info_map);
      } else {
        /* Selection is partial or matches only def header:
         * round up to root term (including body) */
        root_sel;
      };
    };
  };
};

let smart = (term_data, info_map, ~side, clicks, z: t): option(t) => {
  switch (clicks) {
  | 2 => clicked_token(~side, z)
  | 3 =>
    /* Use the selected piece from two clicks to determine what
     * term to select. This avoids the fragile unselect-then-
     * re-indicate pattern, which fails when reassembly after
     * unselect changes the cursor's structural position (e.g.
     * creating ancestors from multi-shard tile shards). */
    switch (z.selection.content) {
    | [p] when Piece.is_term(p) =>
      /* Single-token term: two clicks already selected the whole
       * term, so three escalates to the parent term. Unselect
       * to anchor side (safe for single-token terms). */
      let z0 =
        Zipper.directional_unselect(Direction.toggle(z.selection.focus), z);
      parent_of(Piece.id(p), z0, term_data, info_map);
    | [p] =>
      /* Non-term token (operator, delimiter, multi-shard tile):
       * select the term containing this token. Jump to the piece
       * by ID, which navigates independently of the current
       * cursor position. */
      let id = Piece.id(p);
      let z = Zipper.unselect(z);
      term(~defs_exclude_bodies=true, ~case_rules=true, term_data, id, z);
    | _ => None
    }
  | _ => None
  };
};

let vertical =
    (
      d: Action.vertical,
      ~col_target: int,
      ~measured: Measured.t,
      ~refractor_rows: Id.Map.t(int),
      ~chunkiness: Action.chunkiness=ByChar,
      z: t,
    )
    : option(t) => {
  let dir = d == Down ? 1 : (-1);
  let from_row = Zipper.Caret.point(measured, z).row;
  let goal =
    Point.{
      col: col_target,
      row:
        Move.skip_refractor_dead_rows(
          ~refractor_rows,
          ~measured,
          ~dir,
          from_row + dir,
        ),
    };
  Zipper.extend(
    step =>
      Zipper.do_towards_point(
        ~measured,
        ~force_progress=true,
        by(chunkiness, step),
        goal,
      ),
    z,
  );
};

let to_point =
    (
      ~chunkiness: Action.chunkiness=ByChar,
      ~measured: Measured.t,
      ~goal: Point.t,
      z: t,
    )
    : option(t) => {
  /* Where the selection began, even while it is rounded */
  let anchor =
    Zipper.selection_anchor_point(
      measured,
      {
        ...z,
        selection: {
          ...z.selection,
          smart_rounded: false,
        },
      },
    )
    |> Option.value(~default=Zipper.Caret.point(measured, z));
  Some(
    Zipper.extend(
      step =>
        Zipper.do_towards_point(
          ~measured,
          ~anchor,
          by(chunkiness, step),
          goal,
        ),
      z,
    )
    |> Option.value(~default=z),
  );
};

let to_extreme = (d: Direction.t, z: t): t =>
  z
  |> OptUtil.replace(
       Zipper.extend((step, z) =>
         Some(Zipper.do_to_extreme(by_token(step, d), z))
       ),
     );

let to_start: t => t = to_extreme(Left);

let to_end: t => t = to_extreme(Right);

let all = (z: t): t => z |> Move.to_start |> to_end;

let by_linebreak = (step: step, d: Direction.t, z: t): option(t) =>
  Zipper.do_until_text_linebreak(
    (d, z) =>
      if (Zipper.multiline_step(d, z)) {
        by_char(step, d, z);
      } else if (z.caret != Outer
                 && !Selection.is_empty(z.selection)
                 && d == z.selection.focus) {
        /* The line can end at the edge of the token the caret is in, which
         * is selected whole already */
        Some(
          Zipper.Caret.set(Outer, z),
        );
      } else {
        by_token(step, d, z);
      },
    d,
    z,
  );

let to_linebreak = (d: Direction.t): (t => option(t)) =>
  Zipper.extend(step => by_linebreak(step, d));
