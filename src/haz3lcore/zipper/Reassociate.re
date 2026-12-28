open Util;
open Poly;

type t = ZipperBase.t;

/* Reassociation reconciles textual completion with structural stability.
   Anchors (already-complete multi-delimiter forms) encode committed intent and
   must stay stable through incomplete edits, since probe placement depends on
   it; requests are the directional, token-compatible delimiter obligations the
   local edit induces. While the edit is still incomplete we preserve anchors;
   once it is delimiter-complete we realize the complete structure rather than
   stale history. */

type request = {
  left: list(Token.t),
  right: list(Token.t),
};

type repair_stats = {
  complete_multitiles: int,
  incomplete_multitiles: int,
  preserved_anchors: int,
};

/* Requests */

let token_of_shard = (shard: Tile.t): option(Token.t) =>
  switch (Tile.effective_label(shard)) {
  | [tok] => Some(tok)
  | _ => None
  };

let tokens_of_shards = (shards: list(Tile.t)): list(Token.t) =>
  List.filter_map(~f=token_of_shard, shards);

let rec local_missing_tokens_segment =
        (~side: Direction.t, seg: Segment.t): list(Token.t) =>
  (
    switch (side) {
    | Left => List.rev(seg)
    | Right => seg
    }
  )
  |> List.concat_map(
       ~f=
         fun
         | Piece.Tile(tile) => {
             let self =
               if (!Tile.is_complete(tile) && Tile.is_multidelimiter(tile)) {
                 (
                   switch (side) {
                   | Left => Tile.right_missing_shards(tile)
                   | Right => Tile.left_missing_shards(tile)
                   }
                 )
                 |> tokens_of_shards;
               } else {
                 [];
               };
             let children =
               (
                 switch (side) {
                 | Left => List.rev(tile.children)
                 | Right => tile.children
                 }
               )
               |> List.concat_map(~f=local_missing_tokens_segment(~side));
             self @ children;
           }
         | _ => [],
     );

let request_of_relatives =
    ({ siblings: (pre, suf), ancestors }: Relatives.t): option(request) => {
  let left =
    local_missing_tokens_segment(~side=Left, pre)
    @ tokens_of_shards(Ancestors.local_missing_shards(ancestors));
  let right = local_missing_tokens_segment(~side=Right, suf);
  switch (left, right) {
  | ([], []) => None
  | _ =>
    Some({
      left,
      right,
    })
  };
};

let request_is_empty = (request: request): bool =>
  switch (request.left, request.right) {
  | ([], []) => true
  | _ => false
  };

let request_changed = (a: request, b: request): bool =>
  compare(a.left, b.left) != 0 || compare(a.right, b.right) != 0;

let consume_tokens_in_order =
    (obligations: list(Token.t), available: list(Token.t)): list(Token.t) => {
  let rec go = (obligations, available) =>
    switch (obligations, available) {
    | ([], _) => []
    | (_, []) => obligations
    | ([need, ...rest_need] as obligations, [tok, ...rest_available]) =>
      need == tok
        ? go(rest_need, rest_available) : go(obligations, rest_available)
    };
  go(obligations, available);
};

let rec tokens_of_segment = (seg: Segment.t): list(Token.t) =>
  List.concat_map(~f=tokens_of_piece, seg)

and tokens_of_piece = (piece: Piece.t): list(Token.t) =>
  switch (piece) {
  | Piece.Tile(tile)
      when List.length(tile.shards) == 1 && List.is_empty(tile.children) =>
    tokens_of_shards([tile])
  | Piece.Tile(tile) => tokens_of_segment(Tile.disassemble(tile))
  | _ => []
  };

let consume_request =
    (
      ~left_available: list(Token.t),
      ~right_available: list(Token.t),
      request: request,
    )
    : request => {
  left: consume_tokens_in_order(request.left, right_available),
  right: consume_tokens_in_order(request.right, left_available),
};

let consume_request_by_generation =
    (request: request, (ancestor, parent_sibs): Ancestors.generation)
    : request => {
  let (left_dis, right_dis) = Ancestor.disassemble(ancestor);
  consume_request(
    ~left_available=tokens_of_segment(fst(parent_sibs) @ left_dis),
    ~right_available=tokens_of_segment(right_dis @ snd(parent_sibs)),
    request,
  );
};

let rec any_generation_consumes_request =
        (request: request, ancestors: Ancestors.t): bool =>
  switch (ancestors) {
  | [] => false
  | [generation, ...rest] =>
    let next = consume_request_by_generation(request, generation);
    request_changed(request, next)
    || any_generation_consumes_request(next, rest);
  };

/* Candidate Construction */

let shard_pieces = (tile: Tile.t): list(Piece.t) =>
  List.map(
    ~f=
      shard =>
        Piece.Tile({
          ...tile,
          shards: [shard],
          children: [],
        }),
    tile.shards,
  );

let rec has_incomplete_multi_deep = (seg: Segment.t): bool =>
  List.exists(
    ~f=
      fun
      | Piece.Tile(tile) =>
        !Tile.is_complete(tile)
        && Tile.is_multidelimiter(tile)
        || List.exists(~f=has_incomplete_multi_deep, tile.children)
      | _ => false,
    seg,
  );

let rec flatten_tiles_with_incomplete = (seg: Segment.t): Segment.t =>
  List.concat_map(
    ~f=
      fun
      | Piece.Tile(tile)
          when
            Tile.is_complete(tile)
            && Tile.is_multidelimiter(tile)
            && List.exists(~f=has_incomplete_multi_deep, tile.children) =>
        Aba.mk(
          shard_pieces(tile),
          List.map(~f=flatten_tiles_with_incomplete, tile.children),
        )
        |> Aba.join(piece => [piece], Fn.id)
        |> List.concat
      | Piece.Tile(tile) => [
          Piece.Tile({
            ...tile,
            children:
              List.map(~f=flatten_tiles_with_incomplete, tile.children),
          }),
        ]
      | piece => [piece],
    seg,
  );

let crack_siblings = ((pre, suf): Siblings.t): Siblings.t =>
  Tuple2.map((pre, suf), ~f=flatten_tiles_with_incomplete);

/* Repair-scope crack: also explode incomplete multi-delimiter tiles
   into shard singletons (children interleaved) — rescan only matches
   singletons, so a two-shard remnant can never pair otherwise. Gated
   fallback only: exploding on the fast path would make every
   mid-entry state pay a rescan. */
let rec explode_incomplete = (seg: Segment.t): Segment.t =>
  List.concat_map(
    ~f=
      fun
      | Piece.Tile(tile)
          when
            !Tile.is_complete(tile)
            && Tile.is_multidelimiter(tile)
            && List.length(tile.shards) > 1 =>
        Aba.mk(
          shard_pieces(tile),
          List.map(~f=explode_incomplete, tile.children),
        )
        |> Aba.join(piece => [piece], Fn.id)
        |> List.concat
      | Piece.Tile(tile) => [
          Piece.Tile({
            ...tile,
            children: List.map(~f=explode_incomplete, tile.children),
          }),
        ]
      | piece => [piece],
    seg,
  );

/* Give fresh IDs to ancestor shard pieces on the right side.
   This prevents duplicate (id, shard_index) after rescan converts
   a newly-inserted delimiter to the ancestor's ID. The left-side
   shards keep their original IDs (first-seen in L-to-R order).
   Returns (freshened_segment, updated_fresh_map). */
let freshen_ancestor_shards =
    (
      ancestor_id: Id.t,
      fresh_map: Id.Map.t((Id.t, list(int))),
      seg: Segment.t,
    )
    : (Segment.t, Id.Map.t((Id.t, list(int)))) =>
  List.fold_right(
    ~f=
      (piece, (acc_seg, acc_map)) =>
        switch (piece) {
        | Piece.Tile(tile) when tile.id == ancestor_id =>
          let fresh_id = Id.mk();
          (
            [
              Piece.Tile({
                ...tile,
                id: fresh_id,
              }),
              ...acc_seg,
            ],
            Id.Map.set(
              acc_map,
              ~key=fresh_id,
              ~data=(ancestor_id, tile.shards),
            ),
          );
        | _ => ([piece, ...acc_seg], acc_map)
        },
    ~init=([], fresh_map),
    seg,
  );

/* Flatten one ancestor generation into the sibling scope, freshening the
   generation's right-side shard ids (see freshen_ancestor_shards). */
let flatten_generation =
    (
      (ancestor, parent_sibs): Ancestors.generation,
      siblings: Siblings.t,
      fresh_map: Id.Map.t((Id.t, list(int))),
    )
    : (Siblings.t, Id.Map.t((Id.t, list(int)))) => {
  let (left_dis, right_dis) = Ancestor.disassemble(ancestor);
  let (right_dis, fresh_map) =
    freshen_ancestor_shards(ancestor.id, fresh_map, right_dis);
  (
    Siblings.concat([siblings, (left_dis, right_dis), parent_sibs]),
    fresh_map,
  );
};

/* Flatten ancestors into siblings until the current request has been
   satisfied. Irrelevant generations may still be traversed to reach an
   outer generation that can discharge the request, but once the request
   is empty the remaining outer context is preserved. */
let rec expand_scope =
        (
          request: request,
          siblings: Siblings.t,
          affected_rev: Ancestors.t,
          ancestors: Ancestors.t,
          fresh_map: Id.Map.t((Id.t, list(int))),
        ) =>
  switch (ancestors) {
  | [] => (siblings, List.rev(affected_rev), [], fresh_map)
  | _ when request_is_empty(request) => (
      siblings,
      List.rev(affected_rev),
      ancestors,
      fresh_map,
    )
  | [generation, ...rest] =>
    let (siblings, fresh_map) =
      flatten_generation(generation, siblings, fresh_map);
    let request = consume_request_by_generation(request, generation);
    expand_scope(
      request,
      siblings,
      [generation, ...affected_rev],
      rest,
      fresh_map,
    );
  };

/* Repair incidental breakage from freshening: if a freshened shard
   survived rescan (still has its fresh ID) and no other piece was
   converted to take its original (id, shard_index), then it was
   merely shadowed by rescan's LIFO stack — not genuinely displaced.
   Restore its original ID so reassembly can group it with its siblings,
   unless that puts the tile's shards out of order: in
   `hint o x end test a end`, where the tile took the first `end`, its `test`
   is out of place, and Tile.reassemble fails on shards out of order. The
   order is one of the whole scope, so all of it is looked at, on both sides
   of the shard. Nor may two tiles cross, as the `if` and the derivation in
   `if 1 of_alfa_exp a else a end`: which of them has the other's shard inside
   it would then depend on where the caret is. */
let repair_fresh_ids =
    (fresh_map: Id.Map.t((Id.t, list(int))), (pre, suf): Siblings.t)
    : option(Siblings.t) =>
  if (Id.Map.is_empty(fresh_map)) {
    Some((pre, suf));
  } else {
    let split = ref(false);
    let scope = Array.of_list(pre @ suf);
    /* Whether the shards of `id` are in order in the scope */
    let in_order = (id: Id.t): bool =>
      scope
      |> Array.to_list
      |> List.concat_map(~f=(p: Piece.t) =>
           switch (p) {
           | Tile(t) when Id.equal(t.id, id) => t.shards
           | Tile(_)
           | Grout(_)
           | Secondary(_)
           | Projector(_) => []
           }
         )
      |> List.is_sorted_strictly(~compare=Int.compare);
    /* Whether each other tile is between the same two shards of `id`, or
       outside of all */
    let crosses_none = (id: Id.t): bool => {
      let count = Array.count(scope, ~f=p => Id.equal(Piece.id(p), id));
      let (_, places) =
        Array.fold(scope, ~init=(0, Id.Map.empty), ~f=((n, places), p) =>
          Id.equal(Piece.id(p), id)
            ? (n + 1, places)
            : (
              n,
              Id.Map.add_multi(places, ~key=Piece.id(p), ~data=n % count),
            )
        );
      Id.Map.for_all(places, ~f=ns =>
        List.for_all(ns, ~f=n => n == List.hd_exn(ns))
      );
    };
    Array.iteri(scope, ~f=(i, p) =>
      switch (p) {
      | Tile(t) =>
        switch (Id.Map.find(fresh_map, t.id)) {
        | Some((id, _)) =>
          scope[i] =
            Tile({
              ...t,
              id,
            });
          if (!in_order(id)) {
            scope[i] = p;
          } else if (!crosses_none(id)) {
            /* The old shard is still due. Completing a different form
               across it would tear this one apart (let (a in a)). */
            split := true;
            scope[i] = p;
          };
        | None => ()
        }
      | Grout(_)
      | Secondary(_)
      | Projector(_) => ()
      }
    );
    split^
      ? None
      : Some(ListUtil.split_n(List.length(pre), Array.to_list(scope)));
  };

/* The standard candidate-construction step over a flattened sibling scope:
   crack complete wrappers that hide incomplete descendants, rescan to
   re-associate delimiters left-to-right, then restore any freshened ids that
   rescan did not actually displace. */
let crack_rescan_repair =
    (~explode=false, ~fresh_map=Id.Map.empty, siblings: Siblings.t)
    : option(Siblings.t) => {
  let cracked = crack_siblings(siblings);
  let cracked =
    explode ? Tuple2.map(cracked, ~f=explode_incomplete) : cracked;
  Siblings.rescan(cracked)
  |> Option.value(~default=cracked)
  |> repair_fresh_ids(fresh_map);
};

/* Acceptance */

/* Walk a segment (recursing into children) and return the ids of complete
   multi-delimiter tiles together with the count of incomplete ones. Both the
   base scope and a candidate are scored from this single pass. */
let rec collect_multitiles = (seg: Segment.t): (list(Id.t), int) =>
  List.fold_left(
    ~f=
      ((complete_ids, incomplete), piece) =>
        switch (piece) {
        | Piece.Tile(tile) =>
          let (complete_ids, incomplete) =
            List.fold_left(
              ~f=
                ((complete_ids, incomplete), child) => {
                  let (child_ids, child_incomplete) =
                    collect_multitiles(child);
                  (child_ids @ complete_ids, child_incomplete + incomplete);
                },
              ~init=(complete_ids, incomplete),
              tile.children,
            );
          if (!Tile.is_multidelimiter(tile)) {
            (complete_ids, incomplete);
          } else if (Tile.is_complete(tile)) {
            ([tile.id, ...complete_ids], incomplete);
          } else {
            (complete_ids, incomplete + 1);
          };
        | _ => (complete_ids, incomplete)
        },
    ~init=([], 0),
    seg,
  );

/* Score a segment's multi-delimiter tiles, counting how many complete ones are
   anchors (ids present in `anchors`). */
let stats_of = (~anchors: Id.Map.t(unit), seg: Segment.t): repair_stats => {
  let (complete_ids, incomplete_multitiles) = collect_multitiles(seg);
  {
    complete_multitiles: List.length(complete_ids),
    incomplete_multitiles,
    preserved_anchors:
      List.count(complete_ids, ~f=id => Id.Map.mem(anchors, id)),
  };
};

let should_accept_repair =
    (base_stats: repair_stats, candidate_stats: repair_stats): bool =>
  candidate_stats.complete_multitiles > base_stats.complete_multitiles
  || candidate_stats.complete_multitiles == base_stats.complete_multitiles
  && candidate_stats.preserved_anchors == base_stats.preserved_anchors
  && candidate_stats.incomplete_multitiles < base_stats.incomplete_multitiles;

let accept_candidate =
    (
      ~base_scope: Relatives.t,
      ~candidate_siblings: Siblings.t,
      ~outer_ancestors: Ancestors.t,
      ~root: Sort.t,
      z: t,
    )
    : t => {
  let (base_complete_ids, base_incomplete) =
    collect_multitiles(Relatives.zip(base_scope));
  /* The base's complete multi-delimiter tiles are the anchors; all of them are
     trivially preserved in the base itself. */
  let anchors =
    List.fold_left(
      ~f=(m, id) => Id.Map.set(m, ~key=id, ~data=()),
      ~init=Id.Map.empty,
      base_complete_ids,
    );
  let base_stats = {
    complete_multitiles: List.length(base_complete_ids),
    incomplete_multitiles: base_incomplete,
    preserved_anchors: List.length(base_complete_ids),
  };
  let local_relatives =
    {
      Relatives.siblings: candidate_siblings,
      ancestors: [],
    }
    |> Relatives.reassemble;
  let candidate_stats = stats_of(~anchors, Relatives.zip(local_relatives));
  if (should_accept_repair(base_stats, candidate_stats)) {
    Zipper.settle(
      ~was=Zipper.zip(z),
      ~root,
      ~d=Right,
      {
        ...z,
        relatives: {
          siblings: local_relatives.siblings,
          ancestors: local_relatives.ancestors @ outer_ancestors,
        },
      },
    );
  } else {
    z;
  };
};

/* Check if siblings still have incomplete multi-delimiter tiles
   (top-level only, no child recursion). */
let siblings_have_incomplete = ((pre, suf): Siblings.t): bool =>
  has_incomplete_multi_deep(pre) || has_incomplete_multi_deep(suf);

/* An incomplete multi-delimiter tile that is missing a LEADING shard, i.e. an
   orphaned trailing shard (a stray closer like a lone `)`, or a dangling
   `then`/`else`/`end`/`->`). This is the signature of a cross-scope edit that
   a left-to-right rescan of the local siblings cannot fix on its own, because
   the matching opener lives in an outer generation. Crucially it does NOT fire
   for an ordinary unclosed opener (e.g. `(` awaiting its `)`), whose missing
   shard is on the right — keeping the common mid-typing state off the
   spine-flattening path. */
let rec has_orphaned_trailing_shard = (seg: Segment.t): bool =>
  List.exists(
    ~f=
      fun
      | Piece.Tile(tile) =>
        !Tile.is_complete(tile)
        && Tile.is_multidelimiter(tile)
        && !List.is_empty(Tile.left_missing_shards(tile))
        || List.exists(~f=has_orphaned_trailing_shard, tile.children)
      | _ => false,
    seg,
  );

let siblings_have_orphaned_trailing_shard = ((pre, suf): Siblings.t): bool =>
  has_orphaned_trailing_shard(pre) || has_orphaned_trailing_shard(suf);

/* Flatten the first `depth` ancestor generations into one flat sibling scope,
   freshening right-side ancestor shard ids (see freshen_ancestor_shards).
   Returns the flattened siblings, the flattened (affected) generations, the
   remaining (outer, untouched) generations, and the fresh-id map. `~fresh_map`
   lets a caller continue flattening from an earlier stage's id map. */
let flatten_to_depth =
    (
      ~fresh_map=Id.Map.empty,
      depth: int,
      siblings: Siblings.t,
      ancestors: Ancestors.t,
    )
    : (Siblings.t, Ancestors.t, Ancestors.t, Id.Map.t((Id.t, list(int)))) => {
  let rec go = (i, siblings, affected_rev, ancestors, fresh_map) =>
    if (i >= depth) {
      (siblings, List.rev(affected_rev), ancestors, fresh_map);
    } else {
      switch (ancestors) {
      | [] => (siblings, List.rev(affected_rev), [], fresh_map)
      | [generation, ...rest] =>
        let (siblings, fresh_map) =
          flatten_generation(generation, siblings, fresh_map);
        go(i + 1, siblings, [generation, ...affected_rev], rest, fresh_map);
      };
    };
  go(0, siblings, [], ancestors, fresh_map);
};

/* Fast path: caret-local, request-driven reassociation. Handles the common
   out-of-order completion cases (typing/pasting a delimiter that should match
   an incomplete tile reachable through a bounded number of ancestor
   generations) cheaply. Returns z UNCHANGED (physically) when it finds no
   local request to act on or when no candidate improves on the base. */
let go_request = (~root, z: t): t =>
  switch (request_of_relatives(z.relatives)) {
  | None => z
  | Some(request) =>
    if (any_generation_consumes_request(request, z.relatives.ancestors)) {
      let (siblings, affected_ancestors, outer_ancestors, fresh_map) =
        expand_scope(
          request,
          z.relatives.siblings,
          [],
          z.relatives.ancestors,
          Id.Map.empty,
        );
      let candidate = crack_rescan_repair(~fresh_map, siblings);
      /* If the result still has incomplete multi-delimiter tiles and
         there are unflattened outer ancestors, flatten them all and
         retry. This handles cascading reassociation where completing
         one layer reveals that an outer ancestor also needs work. */
      let (candidate, affected_ancestors, outer_ancestors) =
        switch (candidate) {
        | Some(siblings)
            when
              siblings_have_incomplete(siblings)
              && !List.is_empty(outer_ancestors) =>
          let (siblings, more_affected, outer, more_fresh) =
            flatten_to_depth(
              ~fresh_map,
              List.length(outer_ancestors),
              siblings,
              outer_ancestors,
            );
          let siblings = crack_rescan_repair(~fresh_map=more_fresh, siblings);
          (siblings, affected_ancestors @ more_affected, outer);
        | _ => (candidate, affected_ancestors, outer_ancestors)
        };
      let base_scope = {
        Relatives.siblings: z.relatives.siblings,
        ancestors: affected_ancestors,
      };
      switch (candidate) {
      | None => z
      | Some(candidate_siblings) =>
        accept_candidate(
          ~base_scope,
          ~candidate_siblings,
          ~outer_ancestors,
          ~root,
          z,
        )
      };
    } else {
      let cracked = crack_siblings(z.relatives.siblings);
      if (cracked == z.relatives.siblings) {
        z;
      } else {
        let siblings =
          Option.value(Siblings.rescan(cracked), ~default=cracked);
        let base_scope = {
          Relatives.siblings: z.relatives.siblings,
          ancestors: [],
        };
        accept_candidate(
          ~base_scope,
          ~candidate_siblings=siblings,
          ~outer_ancestors=z.relatives.ancestors,
          ~root,
          z,
        );
      };
    }
  };

/* A generous bound on how many ancestor generations the fallback will flatten
   looking for an orphan's match. Real orphaned closers find their opener
   within a few generations; the cap only stops a degenerate, never-matching
   orphan (e.g. a lone `)` with no opener) from re-scanning the whole spine. */
let max_repair_depth = 32;

/* Fallback for edits the request-driven fast path leaves untouched: an
   incomplete delimiter form sits OUTSIDE the caret-local cone (a stray closer
   in the prefix whose opener is an outer generation; a pasted leading keyword
   whose trailing shards are across an enclosing form).

   We ascend a generation at a time rather than flattening straight to the
   root: at each depth we flatten that many generations, crack, rescan, and ask
   should_accept_repair whether the candidate strictly improves completeness
   without sacrificing anchors. The FIRST accepted depth wins, so the cost of a
   typical fire is proportional to the local nesting context that actually held
   the match — not the whole document. A non-matching orphan rejects at every
   depth and falls through (capped at max_repair_depth), leaving z unchanged. */
let flatten_and_repair = (~root, z: t): t => {
  let limit = min(List.length(z.relatives.ancestors), max_repair_depth);
  let rec ascend = (depth: int): t =>
    if (depth > limit) {
      z;
    } else {
      let (flattened, affected_ancestors, outer_ancestors, fresh_map) =
        flatten_to_depth(depth, z.relatives.siblings, z.relatives.ancestors);
      let result =
        switch (crack_rescan_repair(~explode=true, ~fresh_map, flattened)) {
        | None => z
        | Some(candidate_siblings) =>
          accept_candidate(
            ~base_scope={
              Relatives.siblings: z.relatives.siblings,
              ancestors: affected_ancestors,
            },
            ~candidate_siblings,
            ~outer_ancestors,
            ~root,
            z,
          )
        };
      !phys_equal(result, z) ? result : ascend(depth + 1);
    };
  /* depth 0 = the sibling scope: the orphan's match can be a sibling
     (top level has no ancestors to flatten) */
  ascend(0);
};

/* The delimiters of the forms that have several */
let is_owned: Token.t => bool = {
  let tokens =
    List.concat_map(Form.forms, ~f=((_, { label, _ }: Form.def)) =>
      List.length(label) > 1 ? label : []
    )
    |> String.Set.of_list;
  Set.mem(tokens);
};

/* A delimiter without a form, as a lone `in`. A word that is no keyword everywhere,
   as `with` or `val`, is a name where it is an operand by itself. No word is an
   operator: the `t` of `a t b` may become a `then`. */
let is_alone = (t: Tile.t): bool => {
  let is_name = token =>
    Form.Expansion.is_leading(token)
    || Token.is_var(token)
    && !Token.is_keyword(token);
  let token = Tile.token(t, 0);
  switch (t.form) {
  | Compound(_) => false
  | Tok(_) => is_owned(token) && !is_name(token)
  | TokInfix(_) =>
    Token.is_wordish(token)
    || is_owned(token)
    && !Form.Expansion.is_leading(token)
  };
};

/* Whether every delimiter is of a finished form */
let rec is_finished = (seg: Segment.t): bool =>
  List.for_all(
    Segment.tiles(seg),
    ~f=t => {
      incr(Segment.pieces_searched);
      Tile.is_complete(t)
      && !is_alone(t)
      && List.for_all(t.children, ~f=is_finished);
    },
  );

/* Whether two operands are side by side with no operator between them, as in
   `fu x -> x` */
let rec lacks_an_operator = (seg: Segment.t): bool =>
  List.exists(
    seg,
    ~f=
      fun
      | Piece.Grout({ shape: Concave, _ }) => true
      | Tile(t) => List.exists(t.children, ~f=lacks_an_operator)
      | Grout({ shape: Convex, _ })
      | Secondary(_)
      | Projector(_) => false,
  );

let is_program = seg => is_finished(seg) && !lacks_an_operator(seg);

/* The tokens of the program, its forms taken apart. A form's first token keeps
   its id, so a form that is put together again is the same. */
let rec taken_apart = (seg: Segment.t): Segment.t =>
  List.concat_map(
    seg,
    ~f=
      fun
      | Piece.Tile(t) when Tile.is_multidelimiter(t) =>
        Aba.mk(t.shards, List.map(t.children, ~f=taken_apart))
        |> Aba.join(
             i =>
               if (i == 0) {
                 [Piece.Tile(Tile.shard_of(t, i))];
               } else {
                 let (form, sort) =
                   Form.classify_label(t.sort, [Tile.token(t, i)]);
                 [
                   Piece.Tile({
                     id: Id.mk(),
                     form,
                     sort,
                     shards: [0],
                     children: [],
                   }),
                 ];
               },
             Fn.id,
           )
        |> List.concat
      | (Tile(_) | Grout(_) | Secondary(_) | Projector(_)) as p => [p],
  );

/* A place among tokens and gaps: before the `index`-th, or so many characters into
   it. */
type place = {
  index: int,
  into: int,
};

/* Whether two tokens that touch are read as others: the first goes on into the
   second, unless one is closed in itself, as a string is. */
let joins = (left: Token.t, right: Token.t): bool => {
  let is_closed = token =>
    Token.is_string_or_comment(token) || Token.is_quoted_label(token);
  !is_closed(left) && !is_closed(right) && SpaceNormalize.joins(left, right);
};

/* Whether a file reads a word across the two as well: `fun1.2` begins with `fun1` */
let joins_in_a_word = (left: Token.t, right: Token.t): bool =>
  Token.is_var(Token.append(left, fst(Token.split_nth(right, 1))));

/* What join_touching makes */
type joined = {
  tokens: Segment.t,
  caret: place,
  is_changed: bool,
  /* Whether a keyword became a part of what is no word in a file */
  keyword_is_lost: bool,
};

/* The tokens, joined and cut where they touch as they are when they are typed
   from left to right (Form.tokens_of_run): `typ` and `fun` that have met are a
   `typfun`, and a `(` and `)` with nothing between them a `()`. `caret` is moved
   along. What is probed stays apart, as a hole that stands for spaces keeps apart
   what is around it. A form that has several of its delimiters here is no token. */
let join_touching =
    (~is_probed: Id.t => bool, ~caret: place, tokens: Segment.t): joined => {
  let is_token = (t: Tile.t) =>
    List.length(t.shards) == 1 && !is_probed(t.id);
  /* The token that these, last one first, end in, with the holes after it */
  let rec last = (holes, before: Segment.t) =>
    switch (before) {
    | [Tile(t), ...before] when is_token(t) => Some((t, holes, before))
    | [Grout(g), ...before]
        when !is_probed(g.id) && List.is_empty(Grout.owed_spaces(g)) =>
      last(holes + 1, before)
    | [Tile(_) | Grout(_) | Secondary(_) | Projector(_), ..._]
    | [] => None
    };
  /* The place `into` characters into these tokens, of which the first is the
     `index`-th */
  let rec place_in = (index, into, words) =>
    switch (words) {
    | [word, ...words] when into >= Token.length(word) =>
      place_in(index + 1, into - Token.length(word), words)
    | [_, ..._]
    | [] => {
        index,
        into,
      }
    };
  let word = (t: Tile.t) => Tile.token(t, Tile.l_shard(t));
  /* `length` is that of `before`, which has the last one first. */
  let rec go = (acc, length, before: Segment.t, tokens: Segment.t) =>
    switch (tokens) {
    | [] => {
        ...acc,
        tokens: List.rev(before),
      }
    | [p, ...tl] =>
      let touching =
        switch (p) {
        | Tile(t) when is_token(t) =>
          Option.bind(last(0, before), ~f=((l, holes, before)) =>
            joins(word(l), word(t)) ? Some((l, holes, before, t)) : None
          )
        | Tile(_)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => None
        };
      let joined =
        Option.bind(
          touching,
          ~f=((l, holes, before, t)) => {
            let olds = [word(l), word(t)];
            let news = Form.tokens_of_run(String.concat(olds));
            let is_a_word = joins_in_a_word(word(l), word(t));
            let is_lost =
              !is_a_word
              && List.exists(olds, ~f=old =>
                   is_owned(old)
                   && Token.is_wordish(old)
                   && !List.mem(news, old, ~equal=String.equal)
                 );
            List.equal(String.equal, olds, news)
              ? None : Some((l, holes, before, t, news, is_lost));
          },
        );
      switch (joined) {
      | None => go(acc, length + 1, [p, ...before], tl)
      | Some((l, holes, before, t, news, is_lost)) =>
        let start = length - holes - 1;
        let caret =
          if (acc.caret.index < start) {
            acc.caret;
          } else if (acc.caret.index > length) {
            {
              ...acc.caret,
              index: acc.caret.index - length - 1 + start + List.length(news),
            };
          } else {
            let is_in_the_first = acc.caret.index == start;
            place_in(
              start,
              acc.caret.into + (is_in_the_first ? 0 : Token.length(word(l))),
              news,
            );
          };
        let pieces =
          List.mapi(
            news,
            ~f=(i, token) => {
              let (form, sort) = Form.classify_label(l.sort, [token]);
              Piece.Tile({
                id: i == 0 ? l.id : i == 1 ? t.id : Id.mk(),
                form,
                sort,
                shards: [0],
                children: [],
              });
            },
          );
        go(
          {
            tokens: [],
            caret,
            is_changed: true,
            keyword_is_lost: acc.keyword_is_lost || is_lost,
          },
          start + List.length(news),
          List.rev_append(pieces, before),
          tl,
        );
      };
    };
  go(
    {
      tokens: [],
      caret,
      is_changed: false,
      keyword_is_lost: false,
    },
    0,
    [],
    tokens,
  );
};

/* The code that typing these tokens from left to right makes, or None if that
   leaves something unfinished. Each opens what it opens in its place, or is a
   delimiter of the form that takes it, by the rule of Zipper.find_missing_shard.
   The sorts are only as right as the molds are; settling sees to the rest. */
let read_tokens = (~root, tokens: Segment.t): option(Segment.t) => {
  let can_start = token =>
    Form.is_ambiguous_polymorph(token) || Form.Expansion.is_leading(token);
  let after = (place: Form.Expansion.place, t: Tile.t) => {
    ...place,
    local: Segment.next_sort(place.local, t),
  };
  /* The type in `1 : Int` ends at a `,` or `+`, by the rule of
     Segment.remold_typ_uni. */
  let past_a_type = (place: Form.Expansion.place, token) => {
    ...place,
    local:
      switch (place.local, place.parent, token) {
      | (Typ, Exp | Mod | Rul, "," | "+") => Exp
      | (Typ, Pat, ",") => Pat
      | (local, _, _) => local
      },
  };
  /* How often each delimiter is in `waiting`, which can be as long as the text */
  let awaited = Hashtbl.create((module String));
  let count = (change, missing: list(Tile.t)) =>
    List.iter(missing, ~f=t =>
      change(awaited, Tile.token(t, Tile.l_shard(t)))
    );
  /* `waiting` are the missing delimiters of the forms before, the innermost
     form first, each with its place. */
  let rec go =
          (
            waiting: list((list(Tile.t), Form.Expansion.place)),
            place: Form.Expansion.place,
            acc: Segment.t,
            seg: Segment.t,
          ) =>
    switch (seg) {
    | [] => List.is_empty(waiting) ? Some(List.rev(acc)) : None
    | [(Grout(_) | Secondary(_) | Projector(_)) as p, ...tl] =>
      go(waiting, place, [p, ...acc], tl)
    | [Tile(t), ...tl] =>
      incr(Segment.pieces_searched);
      let token = Tile.token(t, Tile.l_shard(t));
      let is_it = shard =>
        String.equal(Tile.token(shard, Tile.l_shard(shard)), token);
      let in_ =
        lazy(String.equal(token, "in") ? Segment.take_in(acc) : None);
      /* The delimiter, the place of its form, what is waiting around that, and what
         is before it */
      let taken =
        switch (waiting) {
        | [([first, ..._] as missing, outside), ...around]
            when is_it(first) =>
          count(Hashtbl.decr(~remove_if_zero=true), missing);
          Some((first, outside, around, acc));
        | _ when Option.is_some(Lazy.force(in_)) =>
          Option.map(Lazy.force(in_), ~f=((t, acc)) =>
            (t, place, waiting, acc)
          )
        /* Typed, it goes to that form, and leaves out what is waiting before. */
        | _ when Hashtbl.mem(awaited, token) && !can_start(token) => None
        | _ =>
          let place = past_a_type(place, token);
          let (sort, label) =
            switch (Form.Expansion.typed(place, token)) {
            | (sort, label, Left) => (sort, label)
            /* Between members a `;` is not the one of an expression, though a
               definition's body is right before it (Expansion.effective_sort). */
            | (sort, _, Right) when String.equal(token, ";") => (
                sort,
                [token],
              )
            | (_, _, Right) => (place.local, [token])
            };
          /* A label can have several forms of one sort: then what was there is the
             better guess. In another place it is another form, as a module's `{`
             in a type. */
          let t =
            if (Sort.equal(sort, t.sort)
                && List.equal(String.equal, label, Tile.label(t))) {
              t;
            } else {
              let (form, sort) = Form.classify_label(sort, label);
              {
                ...t,
                form,
                sort,
                shards: [0],
              };
            };
          Some((t, place, waiting, acc));
        };
      /* Not a function that calls `go`: that would take a frame for each token. */
      switch (taken) {
      | None => None
      | Some((shard, place, around, acc)) =>
        let acc = [Piece.Tile(shard), ...acc];
        if (Tile.has_end(Right, shard)) {
          go(around, after(place, shard), acc, tl);
        } else {
          let missing = Tile.right_missing_shards(shard);
          count(Hashtbl.incr, missing);
          go(
            [(missing, place), ...around],
            Segment.place_inside(
              ~in_case=place.in_case,
              shard,
              Tile.l_shard(shard),
            ),
            acc,
            tl,
          );
        };
      };
    };
  let place: Form.Expansion.place = {
    local: root,
    parent: root,
    in_case: lazy(false),
  };
  go([], place, [], tokens) |> Option.map(~f=Segment.reassemble);
};

let read = (~root, code: Segment.t): option(Segment.t) =>
  join_touching(
    ~is_probed=_ => false,
    ~caret={
      index: 0,
      into: 0,
    },
    taken_apart(code),
  ).
    tokens
  |> read_tokens(~root);

/* Whether the same tokens are in the same places of the same forms: which of its
   two `=` the `let` of `let x = y = 1 in 2` has is seen in what is before it. */
let rec same_forms = (a: Segment.t, b: Segment.t): bool => {
  List.equal(
    (a: Tile.t, b: Tile.t) =>
      Id.equal(a.id, b.id)
      && List.equal(String.equal, Tile.label(a), Tile.label(b))
      && List.equal(Int.equal, a.shards, b.shards)
      && List.equal(same_forms, a.children, b.children),
    Segment.tiles(a),
    Segment.tiles(b),
  );
};

let caret_at = ({ into, _ }: place): CaretBase.t =>
  into == 0 ? Outer : Inner(into - 1);
let place_of = (~index, z: t): place => {
  index,
  into:
    switch (z.caret) {
    | Outer => 0
    | Inner(i) => i + 1
    },
};

/* What is finished holds together as its text is read, not as its forms were
   before: of `(a, c)` with a pair of brackets around its `(a`, the first `)` is
   the inner one's. So the whole text is read, and if that finishes it, the code is
   what was read. Forms that are the same in it keep their ids (taken_apart), and
   with these their probes. None if the text is unfinished.

   An unfinished program has hysteresis: what it is depends on how it was typed, as
   its complete forms keep their delimiters until the text is finished. It is
   unfinished as long as a form lacks a delimiter, or two operands an operator: the
   `->` of `fu x -> x` waits for the `n`, and the `let` of `xlet y = 1` for a space.
   `join` is whether tokens that touch become one. */
let finish = (~join: bool, ~root, z: t): option(t) => {
  let code = Zipper.zip(z);
  let { tokens, caret, keyword_is_lost, _ } =
    join_touching(
      ~is_probed=id => !join || Zipper.has_manual(z, id),
      ~caret=place_of(~index=Relatives.tokens_before(z.relatives), z),
      taken_apart(code),
    );
  /* A file, or a paste of all of it, can have a keyword touch a word, as in
     `typfun?`, which is one word if it is typed. */
  if (keyword_is_lost && is_program(code)) {
    Some(z);
  } else {
    read_tokens(~root, tokens)
    |> Option.filter(~f=is_finished)
    |> Option.map(~f=read =>
         same_forms(read, code)
           ? z
           : Zipper.settle(
               ~was=code,
               ~root,
               ~d=Right,
               {
                 ...z,
                 caret: caret_at(caret),
                 relatives:
                   Relatives.reassemble({
                     siblings: Segment.split_tokens(caret.index, read),
                     ancestors: [],
                   }),
               },
             )
       )
    |> Option.filter(~f=read => is_program(Zipper.zip(read)));
  };
};

/* Tokens on the level of the caret that an edit let touch, as where a paste ends,
   are one in an unfinished program too, but a form keeps its delimiters. */
let join_beside_caret = (~root, z: t): t => {
  let (pre, suf) = z.relatives.siblings;
  let { tokens, caret, is_changed, _ } =
    join_touching(
      ~is_probed=Zipper.has_manual(z),
      ~caret=place_of(~index=List.length(pre), z),
      pre @ suf,
    );
  is_changed
    ? Zipper.settle(
        ~was=Zipper.zip(z),
        ~root,
        ~d=Right,
        {
          ...z,
          caret: caret_at(caret),
          relatives: {
            ...z.relatives,
            siblings: ListUtil.split_n(caret.index, tokens),
          },
        },
      )
    : z;
};

/* A piece of a program, or a token of one that was opened */
type item =
  | Whole(Piece.t)
  | Token(Token.t);

/* What two programs have between the tokens and gaps that both begin with and those
   that both end with, and the last item before that and the first after. What they
   share is not looked into. */
let differences = (a: Segment.t, b: Segment.t) => {
  let opened = (d: Direction.t, t: Tile.t): list(item) => {
    let items =
      Aba.mk(t.shards, List.map(t.children, ~f=List.map(~f=p => Whole(p))))
      |> Aba.join(i => [Token(Tile.token(t, i))], Fn.id)
      |> List.concat;
    Direction.equal(d, Left) ? items : List.rev(items);
  };
  /* From the `d` side, where the items of both start. No helper calls this, which
     would take a frame for each item. */
  let rec skip_common = (~last=None, d, a, b) =>
    switch (a, b) {
    | ([Whole(Grout(_)), ...a], b)
    | (a, [Whole(Grout(_)), ...b]) => skip_common(~last, d, a, b)
    | ([Whole(p) as item, ...a], [Whole(p'), ...b]) when phys_equal(p, p') =>
      skip_common(~last=Some(item), d, a, b)
    | ([Whole(Secondary(s)) as item, ...a], [Whole(Secondary(s')), ...b])
        when s.content == s'.content =>
      skip_common(~last=Some(item), d, a, b)
    | ([Token(t) as item, ...a], [Token(t'), ...b])
        when String.equal(t, t') =>
      skip_common(~last=Some(item), d, a, b)
    | ([Whole(Tile(t)), ...a], [Whole(Tile(t')), ...b]) =>
      skip_common(~last, d, opened(d, t) @ a, opened(d, t') @ b)
    | ([Whole(Tile(t)), ...a], [_, ..._]) =>
      skip_common(~last, d, opened(d, t) @ a, b)
    | ([_, ..._], [Whole(Tile(t)), ...b]) =>
      skip_common(~last, d, a, opened(d, t) @ b)
    | _ => (last, a, b)
    };
  let items = List.map(~f=p => Whole(p));
  let (before, a, b) = skip_common(Left, items(a), items(b));
  let (after, a, b) = skip_common(Right, List.rev(a), List.rev(b));
  (before, (a, b), after);
};

type edit =
  /* All that changed is inside one name, number, string or comment, which is no
     delimiter, was none, and does not touch what it would be one word with. */
  | In_a_word
  | Of_one_token
  | Of_several;

let edit_of = (~was: Segment.t, code: Segment.t): edit => {
  let is_word = token =>
    !is_owned(token)
    && !Token.is_potential_operator(token)
    && !List.mem(["()", "[]", "{}"], token, ~equal=String.equal);
  let token_at = (d: Direction.t, item) =>
    switch (item) {
    | Some(Token(token)) => Some(token)
    | Some(Whole(Tile(t))) =>
      Some(
        Tile.token(
          t,
          Direction.equal(d, Left) ? Tile.l_shard(t) : Tile.r_shard(t),
        ),
      )
    | Some(Whole(Grout(_) | Secondary(_) | Projector(_)))
    | None => None
    };
  switch (differences(was, code)) {
  | (before, ([Token(a)], [Token(b)]), after)
      when
        is_word(a)
        && is_word(b)
        && !Option.exists(token_at(Right, before), ~f=joins(_, b))
        && !Option.exists(token_at(Left, after), ~f=joins(b)) =>
    In_a_word
  | (_, ([Whole(Secondary(a))], [Whole(Secondary(b))]), _)
      when Secondary.is_comment(a) && Secondary.is_comment(b) =>
    In_a_word
  | (_, ([] | [_], [] | [_]), _) => Of_one_token
  | _ => Of_several
  };
};

/* `was` is the program before the edit, and `join` whether tokens that touch become
   one. After every edit but one inside a word the whole text is read, as the edit
   can change which delimiters belong together: Backspace over the `x` of
   `{x let y = 1}`, or over the end of a string, whose text becomes code. While the
   text is unfinished, delimiters that lost their partners look for others. */
let go = (~was: Segment.t, ~join: bool, ~root, z: t): t => {
  let read_or_repair = (~needs_repair) =>
    switch (finish(~join, ~root, z)) {
    | Some(z) => z
    /* Pasted, `_...x` is a program, as in a file, though it is none if typed. */
    | None when is_program(Zipper.zip(z)) => z
    | None =>
      let repaired = go_request(~root, z);
      let repaired =
        phys_equal(repaired, z) && needs_repair()
          ? flatten_and_repair(~root, z) : repaired;
      join ? join_beside_caret(~root, repaired) : repaired;
    };
  switch (edit_of(~was, Zipper.zip(z))) {
  | In_a_word => z
  | Of_one_token =>
    read_or_repair(~needs_repair=() =>
      siblings_have_orphaned_trailing_shard(z.relatives.siblings)
    )
  /* These can leave unfinished forms anywhere. */
  | Of_several =>
    read_or_repair(~needs_repair=() =>
      has_incomplete_multi_deep(Relatives.zip(z.relatives))
    )
  };
};
