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

let rec flatten_tiles_with_incomplete = (~cracked, seg: Segment.t): Segment.t =>
  List.concat_map(
    ~f=
      fun
      | Piece.Tile(tile)
          when
            Tile.is_complete(tile)
            && Tile.is_multidelimiter(tile)
            && List.exists(~f=has_incomplete_multi_deep, tile.children) => {
          cracked := Id.Set.add(cracked^, tile.id);
          Aba.mk(
            shard_pieces(tile),
            List.map(
              ~f=flatten_tiles_with_incomplete(~cracked),
              tile.children,
            ),
          )
          |> Aba.join(piece => [piece], Fn.id)
          |> List.concat;
        }
      | Piece.Tile(tile) => [
          Piece.Tile({
            ...tile,
            children:
              List.map(
                ~f=flatten_tiles_with_incomplete(~cracked),
                tile.children,
              ),
          }),
        ]
      | piece => [piece],
    seg,
  );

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

/* A later shard of a form we have taken apart can now be replaced by a
   nearer one. Give it a fresh id for rescan. repair_fresh_ids restores the
   old one if the shard still fits. This applies both to ancestors opened
   around the caret and to complete siblings cracked for the same rescan. */
let freshen_shards = (~matches, fresh_map, seg) =>
  List.fold_map(seg, ~init=fresh_map, ~f=(m, p: Piece.t) =>
    switch (p) {
    | Tile(tile) when matches(tile) =>
      let id = Id.mk();
      (
        Id.Map.set(m, ~key=id, ~data=tile.id),
        Piece.Tile({
          ...tile,
          id,
        }),
      );
    | _ => (m, p)
    }
  );

/* Flatten one ancestor generation into the sibling scope, freshening the
   generation's right-side shard ids (see freshen_shards). */
let flatten_generation =
    (
      (ancestor, parent_sibs): Ancestors.generation,
      siblings: Siblings.t,
      fresh_map: Id.Map.t(Id.t),
    )
    : (Siblings.t, Id.Map.t(Id.t)) => {
  let (left_dis, right_dis) = Ancestor.disassemble(ancestor);
  let (fresh_map, right_dis) =
    freshen_shards(
      ~matches=t => Id.equal(t.id, ancestor.id),
      fresh_map,
      right_dis,
    );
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
          fresh_map: Id.Map.t(Id.t),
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
    (fresh_map: Id.Map.t(Id.t), (pre, suf): Siblings.t): Siblings.t =>
  if (Id.Map.is_empty(fresh_map)) {
    (pre, suf);
  } else {
    let scope = Array.of_list(pre @ suf);
    /* Index the scope once. A nested edit can expose many shards.
       Only the old and new ids change places on each restoration. */
    let positions =
      Array.foldi(scope, ~init=Id.Map.empty, ~f=(i, m, p) =>
        Id.Map.add_multi(m, ~key=Piece.id(p), ~data=i)
      )
      |> ref;
    let at = id => Option.value(Id.Map.find(positions^, id), ~default=[]);
    let in_order = indices =>
      List.concat_map(indices, ~f=i =>
        switch (scope[i]) {
        | Tile(t) => t.shards
        | _ => []
        }
      )
      |> List.is_sorted_strictly(~compare=Int.compare);
    /* Each other id must occur in a single gap of these shards,
       counting the two outsides as one. */
    let crosses_none = (other, id, indices) => {
      let count = List.length(indices);
      let gap = i => List.count(indices, ~f=j => j < i) mod count;
      count == 1
      || Id.Map.for_alli(other, ~f=(~key, ~data) =>
           Id.equal(key, id)
           || (
             switch (data) {
             | [i, j, ...rest] =>
               let g = gap(i);
               gap(j) == g && List.for_all(rest, ~f=k => gap(k) == g);
             | _ => true
             }
           )
         );
    };
    Array.iteri(scope, ~f=(i, p) =>
      switch (p) {
      | Tile(t) =>
        switch (Id.Map.find(fresh_map, t.id)) {
        | Some(id) =>
          let indices = List.sort([i, ...at(id)], ~compare=Int.compare);
          if (in_order(indices)) {
            let rest =
              switch (List.filter(at(t.id), ~f=j => i != j)) {
              | [] => Id.Map.remove(positions^, t.id)
              | others => Id.Map.set(positions^, ~key=t.id, ~data=others)
              };
            if (crosses_none(rest, id, indices)) {
              positions := Id.Map.set(rest, ~key=id, ~data=indices);
              scope[i] =
                Tile({
                  ...t,
                  id,
                });
            };
          };
        | None => ()
        }
      | Grout(_)
      | Secondary(_)
      | Projector(_) => ()
      }
    );
    ListUtil.split_n(List.length(pre), Array.to_list(scope));
  };

/* The standard candidate-construction step over a flattened sibling scope:
   crack complete wrappers that hide incomplete descendants, rescan to
   re-associate delimiters left-to-right, then restore any freshened ids that
   rescan did not actually displace. */
let crack_rescan_repair =
    (
      ~if_cracked=false,
      ~explode=false,
      ~fresh_map=Id.Map.empty,
      siblings: Siblings.t,
    )
    : Siblings.t => {
  let ids = ref(Id.Set.empty);
  let cracked =
    Tuple2.map(siblings, ~f=flatten_tiles_with_incomplete(~cracked=ids));
  let cracked =
    explode ? Tuple2.map(cracked, ~f=explode_incomplete) : cracked;
  let (fresh_map, cracked) =
    if (Id.Set.is_empty(ids^)) {
      (fresh_map, cracked);
    } else {
      /* In (1)) the first ) can close the inner ( when another ( is
         typed at the start. Only freshen shards exposed at this level. */
      let matches = (t: Tile.t) =>
        Id.Set.mem(ids^, t.id) && !Tile.has_end(Left, t);
      let (fresh_map, pre) =
        freshen_shards(~matches, fresh_map, fst(cracked));
      let (fresh_map, suf) =
        freshen_shards(~matches, fresh_map, snd(cracked));
      (fresh_map, (pre, suf));
    };
  if (if_cracked && Id.Set.is_empty(ids^)) {
    siblings;
  } else {
    Siblings.rescan(cracked)
    |> Option.value(~default=cracked)
    |> repair_fresh_ids(fresh_map);
  };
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
    /* Otherwise, when reassociation absorbs a sibling that was serving as an
       operand (e.g. an `in` monotile that was the outer let's body) into a
       form as a shard, the siblings are left nonconvex and Segment.skel
       crashes downstream. */
    {
      ...z,
      relatives:
        Relatives.settle(
          ~was=Zipper.zip(z),
          ~root,
          {
            siblings: local_relatives.siblings,
            ancestors: local_relatives.ancestors @ outer_ancestors,
          },
        ),
    }
    |> Zipper.regrout(Left);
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
   freshening right-side ancestor shard ids (see freshen_shards).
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
    : (Siblings.t, Ancestors.t, Ancestors.t, Id.Map.t(Id.t)) => {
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
      let siblings = crack_rescan_repair(~fresh_map, siblings);
      /* If the result still has incomplete multi-delimiter tiles and
         there are unflattened outer ancestors, flatten them all and
         retry. This handles cascading reassociation where completing
         one layer reveals that an outer ancestor also needs work. */
      let (siblings, affected_ancestors, outer_ancestors) =
        if (siblings_have_incomplete(siblings)
            && !List.is_empty(outer_ancestors)) {
          let (siblings, more_affected, outer, more_fresh) =
            flatten_to_depth(
              ~fresh_map,
              List.length(outer_ancestors),
              siblings,
              outer_ancestors,
            );
          let siblings = crack_rescan_repair(~fresh_map=more_fresh, siblings);
          (siblings, affected_ancestors @ more_affected, outer);
        } else {
          (siblings, affected_ancestors, outer_ancestors);
        };
      let base_scope = {
        Relatives.siblings: z.relatives.siblings,
        ancestors: affected_ancestors,
      };
      accept_candidate(
        ~base_scope,
        ~candidate_siblings=siblings,
        ~outer_ancestors,
        ~root,
        z,
      );
    } else {
      let siblings =
        crack_rescan_repair(~if_cracked=true, z.relatives.siblings);
      if (siblings == z.relatives.siblings) {
        z;
      } else {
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
      let candidate_siblings =
        crack_rescan_repair(~explode=true, ~fresh_map, flattened);
      let result =
        accept_candidate(
          ~base_scope={
            Relatives.siblings: z.relatives.siblings,
            ancestors: affected_ancestors,
          },
          ~candidate_siblings,
          ~outer_ancestors,
          ~root,
          z,
        );
      !phys_equal(result, z) ? result : ascend(depth + 1);
    };
  /* depth 0 = the sibling scope: the orphan's match can be a sibling
     (top level has no ancestors to flatten) */
  ascend(0);
};

/* Entry point. Run the cheap request-driven path first; only if it makes no
   change consider the spine-flattening fallback, and only when something
   actually warrants repair.

   The guard keeps the hot per-keystroke path O(local): for a single-character
   Insert/Destruct we flatten only when the caret's immediate siblings hold an
   orphaned TRAILING shard (a stray closer whose opener is an outer
   generation) — the bug-1 signature. An ordinary unclosed opener does NOT
   match, so mid-typing inside `(`/`let`/`if` never pays the flatten.

   `~thorough` (Paste, a rare deliberate bulk edit) admits a broader scan,
   since a pasted leading keyword presents as an ordinary right-missing tile
   indistinguishable from a normal unclosed opener; should_accept_repair still
   rejects any flatten that would not strictly improve completeness.

   What is selected, as after wrapping, is not among the siblings, so nothing
   can be told of what belongs together around it. */
let go_with = (~thorough: bool, ~root, z: t): t =>
  if (!Selection.is_empty(z.selection)) {
    z;
  } else {
    let repaired = go_request(~root, z);
    if (!phys_equal(repaired, z)) {
      repaired;
    } else {
      let needs_repair =
        thorough
          ? has_incomplete_multi_deep(Relatives.zip(z.relatives))
          : siblings_have_orphaned_trailing_shard(z.relatives.siblings);
      needs_repair ? flatten_and_repair(~root, z) : z;
    };
  };

let go = (~root, z: t): t => {
  /* Both the token request and the orphan check descend through
     every child of every sibling. The incomplete tiles already kept
     for indentation and completion can rule out both walks. A parent
     can itself request a missing middle shard. */
  let { siblings: (pre, suf), ancestors }: Relatives.t = z.relatives;
  List.is_empty(ancestors)
  && List.is_empty(Segment.incomplete_tiles_incr(pre))
  && List.is_empty(Segment.incomplete_tiles_incr(suf))
    ? z : go_with(~thorough=false, ~root, z);
};

/* Thorough variant for Paste (a rare bulk edit): admits a full-relatives scan
   for incomplete forms left anywhere in the pasted region. */
let go_thorough = (~root, z: t): t => go_with(~thorough=true, ~root, z);
