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

/* The delimiters that the unfinished forms of the program lack, and whether as
   many of each stand alone, or in a form without its first. If not, the program
   is unfinished however its delimiters are put together. */
let can_be_finished = (seg: Segment.t): bool => {
  let missing = Hashtbl.Poly.create();
  let add = (n, token) =>
    Hashtbl.update(missing, token, ~f=m => Option.value(m, ~default=0) + n);
  let rec each = (f, seg: Segment.t) =>
    List.iter(
      seg,
      ~f=
        fun
        | Piece.Tile(t) => {
            f(t);
            List.iter(t.children, ~f=each(f));
          }
        | Grout(_)
        | Secondary(_)
        | Projector(_) => (),
    );
  each(
    t =>
      if (!Tile.is_complete(t) && Tile.has_end(Left, t)) {
        List.iter(
          tokens_of_shards(Tile.right_missing_shards(t)),
          ~f=add(1),
        );
      },
    seg,
  );
  !Hashtbl.is_empty(missing)
  && {
    each(
      t =>
        if (!Tile.has_end(Left, t) || !Tile.is_multidelimiter(t)) {
          List.iter(t.shards, ~f=i =>
            if (Hashtbl.mem(missing, Tile.token(t, i))) {
              add(-1, Tile.token(t, i));
            }
          );
        },
      seg,
    );
    Hashtbl.for_all(missing, ~f=n => n <= 0);
  };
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

/* The tokens, each a delimiter of the form that takes it when they are typed from
   left to right (Zipper.find_missing_shard). None if a form is not finished. */
let read_finished = (tokens: Segment.t): option(Segment.t) => {
  let can_start = token =>
    Form.is_ambiguous_polymorph(token) || Form.Expansion.is_leading(token);
  /* `waiting` are the missing delimiters of the forms before, the innermost
     form first. */
  let rec go = (waiting: list(list(Tile.t)), acc: Segment.t, seg: Segment.t) =>
    switch (seg) {
    | [] => List.is_empty(waiting) ? Some(List.rev(acc)) : None
    | [(Grout(_) | Secondary(_) | Projector(_)) as p, ...tl] =>
      go(waiting, [p, ...acc], tl)
    | [Tile(t) as p, ...tl] =>
      let token = Tile.token(t, Tile.l_shard(t));
      let is_it = shard => token_of_shard(shard) == Some(token);
      let next = (p, t: Tile.t, around) =>
        go(
          Tile.has_end(Right, t)
            ? around : [Tile.right_missing_shards(t), ...around],
          [p, ...acc],
          tl,
        );
      switch (waiting) {
      | [[first, ..._], ...around] when is_it(first) =>
        next(Tile(first), first, around)
      /* It would leave a delimiter out, or a form inside unfinished. */
      | _
          when
            !can_start(token)
            && List.exists(waiting, ~f=List.exists(~f=is_it)) =>
        None
      | _ => next(p, t, waiting)
      };
    };
  go([], [], tokens) |> Option.map(~f=Segment.reassemble);
};

/* An edit can leave delimiters that finish the program if they are read from
   left to right, but not as the forms have them that were there before: of
   `(a, c)` with a pair of brackets around its `(a`, the first `)` is the inner
   one's. Nothing is unfinished then that a form has to be kept for. */
let finish = (~root, z: t): t => {
  let seg = Relatives.zip(z.relatives);
  switch (can_be_finished(seg) ? read_finished(taken_apart(seg)) : None) {
  | None => z
  | Some(read) =>
    let siblings =
      Segment.split_tokens(Relatives.tokens_before(z.relatives), read);
    Zipper.settle(
      ~was=seg,
      ~root,
      ~d=Right,
      {
        ...z,
        relatives:
          Relatives.reassemble({
            siblings,
            ancestors: [],
          }),
      },
    );
  };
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
    finish(~root, repaired);
  };

let go = (~root, z: t): t => go_with(~thorough=false, ~root, z);

/* Thorough variant for Paste (a rare bulk edit): admits a full-relatives scan
   for incomplete forms left anywhere in the pasted region. */
let go_thorough = (~root, z: t): t => go_with(~thorough=true, ~root, z);
