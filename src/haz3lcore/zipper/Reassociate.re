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

/* Whether some of the code is unfinished, and has as many of each delimiter
   without a form as its unfinished forms lack: if not, no reading finishes it.
   `item` is looked at as a whole, but of what is `around` it only the levels that
   it is on: what is inside of another form that is finished, a form outside of
   it cannot have. */
let can_be_finished = (~item: Segment.t, ~around: list(Segment.t)): bool => {
  let is_unfinished = ref(false);
  /* Of each delimiter, how many more are lacking than are without a form */
  let lacking = Hashtbl.Poly.create();
  let add = (n, token) =>
    if (is_owned(token)) {
      Hashtbl.update(lacking, token, ~f=m => Option.value(m, ~default=0) + n);
    };
  let count = (t: Tile.t) => {
    let has_opener = Tile.has_end(Left, t);
    if (!Tile.is_complete(t)) {
      is_unfinished := true;
      if (has_opener) {
        List.iter(
          tokens_of_shards(Tile.right_missing_shards(t)),
          ~f=add(1),
        );
      };
    };
    if (!has_opener || !Tile.is_multidelimiter(t)) {
      List.iter(t.shards, ~f=i => add(-1, Tile.token(t, i)));
    };
  };
  let rec each = (~deep, seg: Segment.t): unit =>
    List.iter(
      seg,
      ~f=
        fun
        | Piece.Tile(t) => {
            incr(Segment.pieces_searched);
            count(t);
            if (deep) {
              List.iter(t.children, ~f=each(~deep));
            };
          }
        | Grout(_)
        | Secondary(_)
        | Projector(_) => (),
    );
  each(~deep=true, item);
  List.iter(around, ~f=each(~deep=false));
  is_unfinished^ && Hashtbl.for_all(lacking, ~f=n => n <= 0);
};

/* Whether every delimiter is of a finished form that its place has: not a lone
   `in`, nor the `->` after `fund x`, whose sort is Any. The molds are to be
   right. */
let rec is_finished = (seg: Segment.t): bool => {
  let is_alone = (t: Tile.t) =>
    is_owned(Tile.token(t, 0))
    && (
      switch (t.form) {
      | Compound(_) => Sort.equal(t.sort, Any)
      | Tok(_)
      | TokInfix(_) => true
      }
    );
  List.for_all(
    seg,
    ~f=
      fun
      | Piece.Tile(t) => {
          incr(Segment.pieces_searched);
          Tile.is_complete(t)
          && !is_alone(t)
          && List.for_all(t.children, ~f=is_finished);
        }
      | Grout(_)
      | Secondary(_)
      | Projector(_) => true,
  );
};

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

/* The tokens as typing them from left to right reads them: each opens what it
   opens in its place, or is a delimiter of the form that takes it
   (Zipper.find_missing_shard), from `place` on. None if a form is not finished. The sort of a
   place is only as right as the molds are; settling sees to the rest. */
let read_finished =
    (~place: Form.Expansion.place, tokens: Segment.t): option(Segment.t) => {
  let can_start = token =>
    Form.is_ambiguous_polymorph(token) || Form.Expansion.is_leading(token);
  let after = (place: Form.Expansion.place, t: Tile.t) => {
    ...place,
    local: Segment.next_sort(place.local, t),
  };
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
      let token = Tile.token(t, Tile.l_shard(t));
      let is_it = shard => token_of_shard(shard) == Some(token);
      /* A delimiter of a form that stands at `place` */
      let next = (shard: Tile.t, place, around) => {
        let acc = [Piece.Tile(shard), ...acc];
        Tile.has_end(Right, shard)
          ? go(around, after(place, shard), acc, tl)
          : go(
              [(Tile.right_missing_shards(shard), place), ...around],
              Segment.place_inside(
                ~in_case=place.in_case,
                shard,
                Tile.l_shard(shard),
              ),
              acc,
              tl,
            );
      };
      switch (waiting) {
      | [([first, ..._], outside), ...around] when is_it(first) =>
        next(first, outside, around)
      /* It would leave a delimiter out, or a form inside unfinished. */
      | _
          when
            !can_start(token)
            && List.exists(waiting, ~f=((missing, _)) =>
                 List.exists(missing, ~f=is_it)
               ) =>
        None
      | _ =>
        let (sort, label, d) = Form.Expansion.typed(place, token);
        let label = Direction.equal(d, Left) ? label : [token];
        let t =
          if (List.equal(String.equal, label, Tile.label(t))) {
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
        next(t, place, waiting);
      };
    };
  go([], place, [], tokens) |> Option.map(~f=Segment.reassemble);
};

/* The definition or the member of a module around the caret, and the item that it
   is in itself: what is beside them on their level, before and after, and what
   they are inside of. */
let item_around =
    ({ siblings, ancestors }: Relatives.t)
    : (Relatives.t, Siblings.t, Ancestors.t) => {
  let is_definition = ((a, _): Ancestors.generation) =>
    switch (Form.label_of(a.form)) {
    | [_, "=", "in"] => true
    | _ => false
    };
  let cut = ((pre, suf): Siblings.t): (Siblings.t, Siblings.t) => {
    let (item_pre, before) =
      List.split_while(List.rev(pre), ~f=p => !Segment.ends_item(p));
    let (item_suf, after) =
      List.split_while(suf, ~f=p => !Segment.ends_item(p));
    ((List.rev(item_pre), item_suf), (List.rev(before), after));
  };
  let (inside, around) =
    List.split_while(ancestors, ~f=g => !is_definition(g));
  let (inside, outer) =
    switch (around) {
    | [definition, ...outer] => (inside @ [definition], outer)
    | [] => (inside, [])
    };
  switch (List.rev(inside)) {
  | [] =>
    let (siblings, beside) = cut(siblings);
    (
      {
        siblings,
        ancestors: [],
      },
      beside,
      outer,
    );
  | [(a, level), ...inside] =>
    let (level, beside) = cut(level);
    (
      {
        siblings,
        ancestors: List.rev([(a, level), ...inside]),
      },
      beside,
      outer,
    );
  };
};

/* Whether the delimiters are partners in the same forms. */
let rec same_forms = (a: Segment.t, b: Segment.t): bool => {
  let forms = (seg: Segment.t) =>
    List.filter_map(
      seg,
      ~f=
        fun
        | Piece.Tile(t) => Option.some_if(Tile.is_multidelimiter(t), t)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => None,
    );
  List.equal(
    (a: Tile.t, b: Tile.t) =>
      Id.equal(a.id, b.id)
      && List.equal(String.equal, Tile.label(a), Tile.label(b))
      && List.equal(Int.equal, a.shards, b.shards)
      && List.equal(same_forms, a.children, b.children),
    forms(a),
    forms(b),
  );
};

/* `part` of the code, at `place`, as its text is read, if that finishes it, and
   puts its delimiters together otherwise. */
let read_part = (~place: Form.Expansion.place, part): option(Segment.t) =>
  read_finished(~place, taken_apart(part))
  |> Option.filter(~f=read => !same_forms(read, part))
  |> Option.map(~f=read => Segment.settle(~was=[], read, place.local))
  |> Option.filter(~f=is_finished);

/* The delimiters of a program that is finished belong together as its text is
   read, not as the forms had them that were there before: of `(a, c)` with a
   pair of brackets around its `(a`, the first `)` is the inner one's. Only while
   something is unfinished is a form kept for what may still come.
   So the item around the caret is read; and all of the program, if that leaves
   the item unfinished and the program has the delimiters that it lacks. */
let finish = (~root, z: t): t => {
  let put = ((part, (before, after), outer), read) => {
    let (pre, suf) =
      Segment.split_tokens(Relatives.tokens_before(part), read);
    let relatives =
      Relatives.reassemble({
        siblings: (before @ pre, suf @ after),
        ancestors: outer,
      });
    Zipper.settle(
      ~was=Relatives.zip(z.relatives),
      ~root,
      ~d=Right,
      {
        ...z,
        relatives,
      },
    );
  };
  let (item, (before, after), outer) as around = item_around(z.relatives);
  let place =
    Zipper.place(
      ~root,
      {
        ...z,
        relatives: {
          siblings: (before, []),
          ancestors: outer,
        },
      },
    );
  let code = Relatives.zip(item);
  switch (read_part(~place, code)) {
  | Some(read) => put(around, read)
  | None when is_finished(code) => z
  | None =>
    let levels =
      [before, after]
      @ List.concat_map(outer, ~f=((_, (before, after))) =>
          [before, after]
        );
    let place: Form.Expansion.place = {
      local: root,
      parent: root,
      in_case: lazy(false),
    };
    switch (
      can_be_finished(~item=code, ~around=levels)
        ? read_part(~place, Relatives.zip(z.relatives)) : None
    ) {
    | Some(read) => put((z.relatives, ([], []), []), read)
    | None => z
    };
  };
};

/* Those near the caret of `z`, on its `d` side: in the next `words`, of no more
   than `n` tokens. */
let delimiters_near =
    (~words: int, ~n: int, d: Direction.t, z: t): list((Id.t, int, Token.t)) => {
  let rec go = (~in_word, words, n, relatives) =>
    switch (Relatives.pop(d, relatives)) {
    | Some((p, relatives)) when n > 0 && words > 0 =>
      switch (p) {
      | Secondary(_) =>
        go(~in_word=false, in_word ? words - 1 : words, n, relatives)
      | Grout(_) => go(~in_word, words, n, relatives)
      | Projector(_) => go(~in_word=true, words, n - 1, relatives)
      | Tile(t) =>
        let rest = go(~in_word=true, words, n - 1, relatives);
        let shard =
          Direction.equal(d, Left) ? Tile.r_shard(t) : Tile.l_shard(t);
        let token = Tile.token(t, shard);
        is_owned(token)
        || List.mem(["()", "[]", "{}"], token, ~equal=String.equal)
          ? [(t.id, shard, token), ...rest] : rest;
      }
    | Some(_)
    | None => []
    };
  go(~in_word=false, words, n, z.relatives);
};

/* Whether a key typed or deleted at the caret put in, took out or changed a
   delimiter that a form can own. Only the tokens beside the caret can be others
   then; those in the next word before and after are looked for in a wider part
   of the other code, as the caret or the words may have moved. */
let changes_delimiters = (~was: t, z: t): bool => {
  let near = (~words, ~n, z) =>
    delimiters_near(~words, ~n, Left, z)
    @ delimiters_near(~words, ~n, Right, z);
  let all_in = (a, b) =>
    switch (near(~words=1, ~n=8, a)) {
    | [] => true
    | delimiters =>
      let there = near(~words=3, ~n=24, b);
      List.for_all(delimiters, ~f=List.mem(there, _, ~equal=Poly.equal));
    };
  !(all_in(was, z) && all_in(z, was));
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

   Last, code that its delimiters finish when it is read from its text takes that
   structure (finish). That can only be so once one of them is new, gone or
   another, so for a letter in a name or a digit nothing is looked at.

   What is selected, as after wrapping, is not among the siblings, so nothing
   can be told of what belongs together around it. */
let go_with = (~thorough: bool, ~was: option(t), ~root, z: t): t =>
  if (!Selection.is_empty(z.selection)) {
    z;
  } else {
    let repaired = go_request(~root, z);
    let repaired =
      if (!phys_equal(repaired, z)) {
        repaired;
      } else {
        let needs_repair =
          thorough
            ? has_incomplete_multi_deep(Relatives.zip(z.relatives))
            : siblings_have_orphaned_trailing_shard(z.relatives.siblings);
        needs_repair ? flatten_and_repair(~root, z) : z;
      };
    let changes_delimiters =
      switch (was) {
      | None => true
      | Some(was) => changes_delimiters(~was, z)
      };
    changes_delimiters ? finish(~root, repaired) : repaired;
  };

/* `was` is the code before, if one key was typed or deleted since. */
let go = (~was=?, ~root, z: t): t =>
  go_with(~thorough=false, ~was, ~root, z);

/* Thorough variant for Paste (a rare bulk edit): admits a full-relatives scan
   for incomplete forms left anywhere in the pasted region. */
let go_thorough = (~root, z: t): t =>
  go_with(~thorough=true, ~was=None, ~root, z);
