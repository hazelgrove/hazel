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

/* Requests */

let token_of_shard = (shard: Tile.t): option(Token.t) =>
  switch (Tile.effective_label(shard)) {
  | [tok] => Some(tok)
  | _ => None
  };

let tokens_of_shards = (shards: list(Tile.t)): list(Token.t) =>
  List.filter_map(~f=token_of_shard, shards);

let local_missing_tokens_segment = (~side: Direction.t, seg: Segment.t) =>
  Segment.incomplete_tiles_deep(~side, seg)
  |> List.concat_map(~f=tile =>
       !Tile.is_multidelimiter(tile)
         ? []
         : (
           switch (side) {
           | Left => Tile.right_missing_shards(tile)
           | Right => Tile.left_missing_shards(tile)
           }
         )
     )
  |> tokens_of_shards;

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

/* Match a prefix of the pending delimiters in reading order. When
   none is wanted on this side, leave its tiles together. */
let rec consume = (needed, available: Segment.t) =>
  switch (needed, available) {
  | ([], _)
  | (_, []) => needed
  | (
      [next, ...rest],
      [Tile({ shards: [i], children: [], _ } as t), ...tl],
    ) =>
    consume(String.equal(Tile.token(t, i), next) ? rest : needed, tl)
  | (_, [Tile(t), ...tl]) =>
    consume(consume(needed, Tile.disassemble(t)), tl)
  | (_, [Secondary(_) | Grout(_) | Projector(_), ...tl]) =>
    consume(needed, tl)
  };

/* How many generations must be opened to supply these delimiters?
   Stop at the first satisfying prefix. If only some are supplied,
   use all the generations. If none are supplied, keep them all. */
let request_depth = (request, ancestors: Ancestors.t) => {
  let rec go = (n, pending, ancestors: Ancestors.t) =>
    switch (ancestors) {
    | [(ancestor, (pre, suf)), ...tl] when !request_is_empty(pending) =>
      let (before, after) = Ancestor.disassemble(ancestor);
      let left = consume(consume(pending.left, after), suf);
      let right = consume(consume(pending.right, pre), before);
      go(
        n + 1,
        {
          left,
          right,
        },
        tl,
      );
    | []
    | [_, ..._] =>
      /* consume only drops elements from the front. */
      phys_equal(request.left, pending.left)
      && phys_equal(request.right, pending.right)
        ? 0 : n
    };
  go(0, request, ancestors);
};

/* Candidate Construction */

let has_incomplete_multi_deep: Segment.t => bool =
  Segment.exists_deep(
    ~f=
      fun
      | Piece.Tile(tile) =>
        !Tile.is_complete(tile) && Tile.is_multidelimiter(tile)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => false,
  );

/* A wrapper can hide a form that still needs a delimiter. The fallback
   also exposes each shard of an incomplete form, since rescan can only
   match single shards. Decide on the original children in both cases. */
let crack_siblings = (~explode=false, siblings: Siblings.t): Siblings.t => {
  let rec crack = (seg: Segment.t) =>
    List.concat_map(
      seg,
      ~f=
        fun
        | Piece.Tile(t) as p
            when
              TypingWork.incremental() && Segment.complete_through_children(t) => [
            p,
          ]
        | Piece.Tile(t) as p => {
            let split =
              Tile.is_multidelimiter(t)
              && (
                Tile.is_complete(t)
                  ? List.exists(t.children, ~f=has_incomplete_multi_deep)
                  : explode && List.length(t.shards) > 1
              );
            let tile = Tile.map_children(crack, t);
            split
              ? Tile.disassemble(tile)
              : [phys_equal(tile, t) ? p : Piece.Tile(tile)];
          }
        | (Grout(_) | Secondary(_) | Projector(_)) as p => [p],
    )
    |> Segment.shared(seg);
  Tuple2.map(siblings, ~f=crack);
};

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
      Array.fold_right(scope, ~init=[], ~f=(p: Piece.t, rest) =>
        switch (p) {
        | Tile(t) when Id.equal(t.id, id) => t.shards @ rest
        | Tile(_)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => rest
        }
      )
      |> List.is_sorted_strictly(~compare=Int.compare);
    /* For each other id remember the gap of its first piece. Before the
       first and after the last shard are the same gap. With a single
       shard that is the only possible gap. */
    let crosses_none = (id: Id.t): bool => {
      let count = Array.count(scope, ~f=p => Id.equal(Piece.id(p), id));
      count == 1
      && TypingWork.incremental()
      || {
        let places = Stdlib.Hashtbl.create(16);
        let n = ref(0);
        Array.for_all(
          scope,
          ~f=p => {
            let key = Piece.id(p);
            if (Id.equal(key, id)) {
              incr(n);
              true;
            } else {
              let gap = n^ % count;
              switch (Stdlib.Hashtbl.find_opt(places, key)) {
              | Some(old) => gap == old
              | None =>
                Stdlib.Hashtbl.add(places, key, gap);
                true;
              };
            };
          },
        );
      };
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
  let cracked = crack_siblings(~explode, siblings);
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

/* Prefer more complete forms. At equal counts accept fewer
   incomplete forms only if each complete id was complete before.
   Only that tie needs a set of anchors. */
let should_accept_repair = ((base, missing), (candidate, remaining)) => {
  let n = List.length(base);
  let m = List.length(candidate);
  m > n
  || m == n
  && remaining < missing
  && {
    let anchors = Hash_set.of_list((module Id.Key), base);
    List.for_all(candidate, ~f=Hash_set.mem(anchors));
  };
};

let accept_candidate =
    (
      ~base_scope: Relatives.t,
      ~candidate_siblings: Siblings.t,
      ~outer_ancestors: Ancestors.t,
      ~root: Sort.t,
      z: t,
    )
    : t => {
  let base = collect_multitiles(Relatives.zip(base_scope));
  let local_relatives =
    {
      Relatives.siblings: candidate_siblings,
      ancestors: [],
    }
    |> Relatives.reassemble;
  let candidate = collect_multitiles(Relatives.zip(local_relatives));
  if (should_accept_repair(base, candidate)) {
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
let has_orphaned_trailing_shard: Segment.t => bool =
  Segment.exists_deep(
    ~f=
      fun
      | Piece.Tile(tile) =>
        !Tile.is_complete(tile)
        && Tile.is_multidelimiter(tile)
        && !List.is_empty(Tile.left_missing_shards(tile))
      | Grout(_)
      | Secondary(_)
      | Projector(_) => false,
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
    let depth = request_depth(request, z.relatives.ancestors);
    if (depth > 0) {
      let (siblings, affected_ancestors, outer_ancestors, fresh_map) =
        flatten_to_depth(depth, z.relatives.siblings, z.relatives.ancestors);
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
      let (pre, suf) = z.relatives.siblings;
      if (phys_equal(fst(cracked), pre) && phys_equal(snd(cracked), suf)) {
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
    };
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

/* A delimiter without a form, as a lone `in`. A word that is no keyword everywhere,
   as `with` or `val`, is a name where it is an operand by itself. No word is an
   operator: the `t` of `a t b` may become a `then`. */
let is_alone = (place: Form.Expansion.place, t: Tile.t): bool => {
  let parent = place.parent;
  let is_name = token =>
    Form.Expansion.is_leading(token)
    || Token.is_var(token)
    && !Token.is_keyword(token);
  let hidden = token =>
    !Sort.equal(parent, t.sort) && Form.hides_opener(place, token);
  switch (t.form) {
  /* A misplaced compound has sort Any. A synthesis arrow there
     cannot stand in for a missing rule. */
  | Compound(_) =>
    (Sort.equal(t.sort, Any) || !Sort.equal(parent, t.sort))
    && Option.exists(Tile.single_token(t), ~f=token =>
         hidden(token)
         || Sort.equal(t.sort, Any)
         && Form.in_long_label(token)
       )
  | Tok(token) =>
    hidden(token) || Form.in_long_label(token) && !is_name(token)
  | TokInfix(token) =>
    Token.is_wordish(token)
    || hidden(token)
    || Form.in_long_label(token)
    && !Form.Expansion.is_leading(token)
  };
};

/* Only settled code tells whether every delimiter belongs to a form
   and every pair of adjacent operands has an operator between them. */
let is_program = (~root, seg) => {
  let rec finished = (place, seg: Segment.t) => {
    let pieces = lazy(Array.of_list(seg));
    List.for_alli(seg, ~f=(i, p) =>
      switch (p) {
      | Piece.Tile(t) =>
        incr(Segment.pieces_searched);
        Tile.is_complete(t)
        && !is_alone(place, t)
        && List.for_alli(t.children, ~f=(i, child) =>
             finished(
               Segment.place_inside(~in_case=place.in_case, t, i),
               child,
             )
           );
      | Grout({ shape: Concave, _ }) =>
        (Sort.equal(place.parent, Mod) || Sort.equal(place.parent, Sig))
        && Segment.is_item_gap(Lazy.force(pieces), i)
      | Grout({ shape: Convex, _ })
      | Secondary(_)
      | Projector(_) => true
      }
    );
  };
  finished(Form.Expansion.at_root(root), seg);
};

include TokenRuns;
let tokens_of_segment = seg =>
  taken_apart(seg) |> List.filter_map(~f=Piece.is_tile) |> tokens_of_shards;

/* The opener owns the ID of its form. Where it is missing, the
   first remaining shard does, even a lone ')' before which '()' is
   pasted. Only look these up if a later shard actually changed ID. */
let carries_id = tokens => {
  let first =
    lazy({
      let table = Hashtbl.create((module Id.Key));
      List.iter(tokens, ~f=(p: Piece.t) =>
        switch (p) {
        | Tile(t) =>
          ignore(Hashtbl.find_or_add(table, t.id, ~default=() => t))
        | Grout(_)
        | Secondary(_)
        | Projector(_) => ()
        }
      );
      table;
    });
  (t: Tile.t) =>
    Tile.has_end(Left, t)
    || phys_equal(t, Hashtbl.find_exn(Lazy.force(first), t.id));
};

/* Tells apart the tokens of a program, its forms taken apart */
let token_key = (p: Piece.t): (Id.t, int) =>
  switch (p) {
  | Tile(t) => (t.id, Tile.l_shard(t))
  | Grout(_)
  | Secondary(_)
  | Projector(_) => (Piece.id(p), 0)
  };

/* A comment can cover a projector too. It contains the invocation
   one would get on copying it. */
let comment_text = p =>
  Option.value_or_thunk(run_text(p), ~default=() =>
    Printer.of_segment(~holes="", ~concave_holes="", [p])
  );

/* The tokens of a program with the invocations of these probes written out,
   and the place of the caret among them. At the edge of a token it is
   outside of the invocation there. */
let written_out =
    (
      ~write=Triggers.refractor_seg_to_seg,
      ~refractors,
      { index, into }: place,
      code,
    ) => {
  let left = ref(refractors);
  let written =
    Segment.map_deep(
      seg => {
        let (rest, seg) = write(left^, seg);
        left := rest;
        seg;
      },
      code,
    );
  let before = Stdlib.Hashtbl.create(64);
  let known = Stdlib.Hashtbl.create(64);
  List.iteri(
    taken_apart(code),
    ~f=(i, p) => {
      Stdlib.Hashtbl.replace(known, token_key(p), ());
      if (i < index) {
        Stdlib.Hashtbl.replace(before, token_key(p), ());
      };
    },
  );
  let is_added = p => !Stdlib.Hashtbl.mem(known, token_key(p));
  let ends_invocation = p => is_added(p) && snd(token_key(p)) > 0;
  let tokens = taken_apart(written);
  /* A hole can have moved over a comment. */
  let index =
    List.foldi(tokens, ~init=0, ~f=(i, last, p) =>
      Stdlib.Hashtbl.mem(before, token_key(p)) ? i + 1 : last
    );
  let passed =
    List.take_while(
      List.drop(tokens, index),
      ~f=into > 0 ? is_added : ends_invocation,
    );
  (
    left^,
    tokens,
    {
      index: index + List.length(passed),
      into,
    },
  );
};

/* Grapheme position in the text of a run. A hole contributes only
   the spaces it stands for, regardless of its width on the screen. */
let offset_in = (run, index, into) =>
  List.sum((module Int), List.take(run, index), ~f=p =>
    Token.length(comment_text(p))
  )
  + into;

/* Expansion replaces the invocation to the left of the caret. Its
   argument travels with its IDs, possibly inside a projector. Once
   the invocation is gone, even an equal word at the same byte can
   belong to the paste. Check identity here in case the argument
   itself starts with an identical invocation. */
let invocation = (t: Tile.t) => {
  let word = Tile.token(t, Tile.l_shard(t));
  Option.is_some(Token.of_projector_invoke(word)) || Token.is_livelit(word);
};

/* Measure the old prefix from the start, the suffix from the end.
   A name extended on the right of the paste keeps its ID too, even
   when a previous word briefly took it ('a b' before 'x'). */
let match_side = (~remember, side, old, now) => {
  let at = original_at(now);
  List.fold_until(old, ~init=(), ~finish=Fn.id, ~f=((), p) =>
    switch (p, at(byte_length(p))) {
    | (Tile(t), Some(u)) when Id.equal(t.id, u.id) => Continue()
    | (Tile(t), Some(_) | None) when side == `Prefix && invocation(t) =>
      Stop()
    | (Tile(t), Some(u)) =>
      let word = Tile.token(t, Tile.l_shard(t));
      let next = Tile.token(u, Tile.l_shard(u));
      if (String.equal(word, next)
          || side == `Suffix
          && Token.is_potential_operand(next)
          && String.is_suffix(next, ~suffix=word)) {
        remember(t, u);
      };
      Continue();
    | (Tile(_), None)
    | (Grout(_) | Secondary(_) | Projector(_), Some(_) | None) => Continue()
    }
  );
};

/* Neither selected tokens nor the token cut by an inner caret are
   wholly on either side. A selection includes both boundary pieces. */
let outside_paste = (was: t, old) => {
  let (l, r) = List.split_n(old, Relatives.tokens_before(was.relatives));
  let skip =
    switch (was.caret, was.selection.content) {
    | (Inner(_), []) => 1
    | (Outer, selected)
    | (Inner(_), [_, ..._] as selected) => Segment.count_tokens(selected)
    };
  (l, List.drop(r, skip));
};

/* A trigger can put its probe on an ID temporarily borrowed from the
   suffix. add_manual prepends a fresh entry even for the same kind and
   model, and shares the entries it leaves alone. Only the new entries
   follow the rename. Restore any old entry they displaced, but don't
   bring back a probe that already moved off a filled hole. */
let rename_new_manuals = (~was: t, rename, z: t) => {
  let before = was.refractors.manuals;
  let now = z.refractors.manuals;
  if (phys_equal(before, now)) {
    z;
  } else {
    let old = Id.Map.of_list(before);
    let added =
      List.filter_map(now, ~f=((id, entry)) =>
        Option.exists(Id.Map.find(old, id), ~f=phys_equal(entry))
          ? None : Some((rename(id), entry))
      );
    let current = Id.Map.of_list(now);
    let targets = Id.Map.of_list(added);
    let kept =
      List.filter(before, ~f=((id, _)) =>
        Id.Map.mem(current, id) && !Id.Map.mem(targets, id)
      );
    ZipperBase.update_manuals(_ => added @ kept, z);
  };
};

/* A paste is a single edit. Its intermediate keys may have given the ID
   to another piece ('a(' before 'x') or lost it altogether ('fix ' before
   'x' in '[x]'). Rename all shards together, leaving old probes at their IDs. */
let preserve_ids = (~was: t, edit, z: t): t => {
  let old = Zipper.zip(was);
  if (!List.exists(old, ~f=p => Option.is_some(Piece.is_tile(p)))) {
    z;
  } else {
    let old = taken_apart(old);
    let now = taken_apart(Zipper.zip(z));
    let (l, r) =
      switch (edit) {
      | `Paste => outside_paste(was, old)
      | `Recut => (old, [])
      };
    let changes = Hashtbl.create((module Id.Key));
    let (before, after) = (carries_id(old), carries_id(now));
    let remember = (t, u) =>
      if (before(t) && after(u)) {
        Hashtbl.set(changes, ~key=u.id, ~data=t.id);
        /* This ID may still be on a pasted piece. A surviving tile's
           own assignment takes precedence, in either discovery order. */
        ignore(Hashtbl.find_or_add(changes, t.id, ~default=Id.mk));
      };
    match_side(~remember, edit == `Paste ? `Prefix : `Recut, l, now);
    if (!List.is_empty(r)) {
      match_side(~remember, `Suffix, List.rev(r), List.rev(now));
    };
    if (Hashtbl.is_empty(changes)) {
      z;
    } else {
      let rename = id =>
        Option.value(Hashtbl.find(changes, id), ~default=id);
      Zipper.map_segments(~ancestor_id=rename, Segment.IDs.map(rename), z)
      |> rename_new_manuals(~was, rename);
    };
  };
};

/* A token used only to ask about sorts never acquires an editor id. */
let token_tile = (sort, token): Tile.t => {
  let (form, sort) = Form.classify_label(sort, [token]);
  {
    id: Id.invalid,
    form,
    sort,
    shards: [0],
    children: [],
  };
};

/* The place where `token` is read: after a type that it ends, that around it */
let past_a_type =
    (~leading_plus, place: Form.Expansion.place, token: Token.t)
    : Form.Expansion.place => {
  let ends_it = (~in_exp) => {
    let t = token_tile(Typ, token);
    /* As in Segment.remold_typ_uni, a token with molds but none for
       a type belongs to the enclosing sort. In `1:a:[{let x : }]`
       the second colon therefore starts another type. */
    Segment.ends_a_type(~in_exp, ~leading_plus, t)
    || Sort.equal(t.sort, Any)
    && !Segment.is_unmolded(t);
  };
  let local: Sort.t =
    switch (place.local, place.parent) {
    | (Typ, Exp | Mod | Rul) => ends_it(~in_exp=true) ? Exp : Typ
    | (Typ, Pat | MPat) => ends_it(~in_exp=false) ? place.parent : Typ
    | (Typ, Typ | TPat | Hyp | Sig | Label | Drv(_) | Any) => Typ
    | (
        Exp | Mod | Rul | Pat | TPat | Hyp | MPat | Sig | Label | Drv(_) | Any,
        _,
      ) =>
      place.local
    };
  {
    ...place,
    local,
  };
};

/* The code that typing these tokens from left to right makes, or None if that
   leaves something unfinished. Each opens what it opens in its place, or is a
   delimiter of the form that takes it, by the rule of typing (Expansion.is_taken).
   Before settling, even a type arrow can have sort Any, as after `: ()`.
   Only ask whether a delimiter is loose once the whole reading has settled. */
let read_finished =
    (
      ~root,
      ~source=[],
      ~is_probed=_ => false,
      ~caret=ref({
               index: 0,
               into: 0,
             }),
      tokens: Segment.t,
    )
    : option(Segment.t) => {
  let original = original_at(source);
  let index = ref(-1);
  /* Save the outer sum with its place while inside a payload. */
  let after = ((place: Form.Expansion.place, leading_plus), t: Tile.t, rest) => {
    let local = Segment.next_sort(place.local, t);
    let leading_plus =
      local == Typ
      && (
        t.form == Compound(TypeAsc) ? Segment.starts_sum(rest) : leading_plus
      );
    (
      {
        ...place,
        local,
      },
      leading_plus,
    );
  };
  /* Each waiting shard contributes one binding. Removing the top
     binding exposes any other form waiting for the same token. */
  let awaited = Stdlib.Hashtbl.create(16);
  let opening = shard => {
    let missing = Tile.right_missing_shards(shard);
    List.iter(missing, ~f=t =>
      Stdlib.Hashtbl.add(awaited, Tile.token(t, Tile.l_shard(t)), ())
    );
    missing;
  };
  /* `member` is the definition waiting for a possible `in` at this level.
     Save it with the surrounding form while reading a child. When it turns
     into an expression, change its earlier shards on the final reversal:
     walking back to each `let` would cross nested modules once per level. */
  let expressions = Hash_set.create((module Id.Key));
  let finish = acc =>
    Hash_set.is_empty(expressions)
      ? List.rev(acc)
      : List.rev_map(acc, ~f=(p: Piece.t) =>
          switch (p) {
          | Tile(t)
              when Hash_set.mem(expressions, t.id) && Segment.can_take_in(t) =>
            Piece.Tile(Segment.member_as_expression(t))
          | Tile(_)
          | Grout(_)
          | Secondary(_)
          | Projector(_) => p
          }
        );
  /* `waiting` holds the missing delimiters of the forms before, innermost first. */
  let rec go =
          (
            waiting:
              list(
                (
                  list(Tile.t),
                  (Form.Expansion.place, bool),
                  option(Tile.t),
                ),
              ),
            (place: Form.Expansion.place, _) as here,
            member: option(Tile.t),
            acc: Segment.t,
            seg: Segment.t,
          ) =>
    switch (seg) {
    | [] => List.is_empty(waiting) ? Some(finish(acc)) : None
    | [(Grout(_) | Secondary(_) | Projector(_)) as p, ...tl] =>
      incr(index);
      if (!List.is_empty(source)) {
        ignore(original(byte_length(p)));
      };
      go(waiting, here, member, [p, ...acc], tl);
    | [Tile(t), ...tl] =>
      incr(index);
      incr(Segment.pieces_searched);
      let token = Tile.token(t, Tile.l_shard(t));
      /* A pasted operator or one left behind by a deletion can already
         include the last delimiter. Typing it would close the form first,
         even when the edit that restored the opener was far away. */
      let (token, tl) =
        switch (waiting) {
        | [([last], _, _), ..._] when String.length(token) > 1 =>
          let close = Tile.token(last, Tile.l_shard(last));
          if (Token.operator_extends(~delimiter=close, token)) {
            let more =
              Form.tokens_of_run(
                String.drop_prefix(token, String.length(close)),
              );
            if (caret^.index == index^) {
              caret := place_in(index^, caret^.into, [close, ...more]);
            } else if (caret^.index > index^) {
              caret :=
                {
                  into: caret^.into,
                  index: caret^.index + List.length(more),
                };
            };
            /* The rest starts a new run: in `=>|-`, the bar belongs
               with the minus. Move the caret along with that run alone. */
            let (run, rest) =
              List.split_while(tl, ~f=p =>
                Piece.is_gap(p)
                || Option.exists(
                     Piece.token_of(p),
                     ~f=Token.is_potential_operator,
                   )
              );
            let start = index^ + 1;
            let pieces =
              List.map(more, ~f=s =>
                Piece.mk_tile(Form.classify_label(place.local, [s]), [])
              );
            let cut =
              cut_runs(
                ~is_probed,
                ~caret={
                  index: caret^.index - start,
                  into: caret^.into,
                },
                pieces @ run,
              );
            caret :=
              {
                index: start + cut.caret.index,
                into: cut.caret.into,
              };
            (close, cut.tokens @ rest);
          } else {
            (token, tl);
          };
        | []
        | [_, ..._] => (token, tl)
        };
      let t =
        List.is_empty(source)
          ? t
          : (
            switch (original(String.length(token))) {
            | Some(old)
                when String.equal(Tile.token(old, Tile.l_shard(old)), token) => old
            | Some(_)
            | None => t
            }
          );
      let is_it = shard =>
        String.equal(Tile.token(shard, Tile.l_shard(shard)), token);
      /* A missing semicolon between lines ends a member just as a
         written one does. Decide this before the next opener can take
         the 'in' of a definition outside the module. */
      let ((place, leading_plus) as here, member) =
        Segment.after_item_gap(place, acc)
          ? (
            (
              {
                ...place,
                local: place.parent,
              },
              false,
            ),
            None,
          )
          : (here, member);
      let taken =
        switch (waiting, member) {
        | ([([first, ...more], outside, outer_member), ...around], _)
            when is_it(first) =>
          Stdlib.Hashtbl.remove(awaited, token);
          Some((first, outside, around, outer_member, more));
        | (_, Some(definition)) when String.equal(token, "in") =>
          Hash_set.add(expressions, definition.id);
          Some((Segment.member_in(definition), here, waiting, None, []));
        /* Typed, it goes to that form, and leaves out what is waiting before. */
        | (_, Some(_) | None)
            when
              Stdlib.Hashtbl.mem(awaited, token)
              && Form.Expansion.is_taken(~is_next=false, token) =>
          None
        | (_, Some(_) | None) =>
          let place = past_a_type(~leading_plus, place, token);
          let (sort, label) =
            switch (Form.Expansion.typed(place, token)) {
            | (sort, label, Left) => (sort, label)
            /* Between members a `;` is not the one of an expression, though a
               definition's body is right before it (Expansion.effective_sort). */
            | (sort, _, Right) when String.equal(token, ";") => (
                sort,
                [token],
              )
            /* Without a member opener the item starts an expression, as in
               remold_mod. Thus the colon of `{x : {let y}}` opens a type. */
            | (_, _, Right) => (Segment.in_item(place.local), [token])
            };
          /* A label can have several forms of one sort: then what was there is the
             better guess. In another place it is another form, as a module's `{`
             in a type. */
          let t =
            if (Tile.has_end(Left, t)
                && Sort.equal(sort, t.sort)
                && List.equal(String.equal, label, Tile.label(t))) {
              t;
            } else {
              let (form, sort) = Form.classify_label(sort, label);
              {
                id: own_id(t),
                form,
                sort,
                shards: [0],
                children: [],
              };
            };
          Some((t, (place, leading_plus), waiting, member, []));
        };
      /* Not a function that calls `go`: that would take a frame for each token. */
      switch (taken) {
      | None => None
      | Some((shard, (place, _) as here, around, member, more)) =>
        let acc = [Piece.Tile(shard), ...acc];
        if (Tile.has_end(Right, shard)) {
          let member =
            if (String.equal(token, ";")) {
              None;
            } else if (Segment.can_take_in(shard)) {
              Some(shard);
            } else {
              member;
            };
          go(around, after(here, shard, tl), member, acc, tl);
        } else {
          /* Taking the '=' of 'let' leaves exactly the 'in' we
             already put on the stack. Only a new opener adds shards. */
          let missing = List.is_empty(more) ? opening(shard) : more;
          go(
            [(missing, here, member), ...around],
            (
              Segment.place_inside(
                ~in_case=place.in_case,
                shard,
                Tile.l_shard(shard),
              ),
              false,
            ),
            None,
            acc,
            tl,
          );
        };
      };
    };
  go([], (Form.Expansion.at_root(root), false), None, [], tokens);
};

let as_program = (~root, z) =>
  is_program(~root, Zipper.zip(z)) ? Some(z) : None;

let read = (~root, code: Segment.t): option(Segment.t) => {
  let apart = taken_apart(code);
  let { tokens, is_changed, _ } =
    cut_runs(
      ~is_probed=_ => false,
      ~caret={
        index: 0,
        into: 0,
      },
      apart,
    );
  read_finished(~root, ~source=is_changed ? apart : [], tokens)
  |> Option.bind(~f=read =>
       Segment.reassemble(read)
       |> Zipper.unzip
       |> Zipper.settle(~was=[], ~root, ~d=Right)
       |> as_program(~root)
     )
  |> Option.map(~f=Zipper.zip);
};

/* Whether these are the same tokens of the same forms, both taken apart */
let same_forms: (Segment.t, Segment.t) => bool =
  List.equal((p: Piece.t, q: Piece.t) =>
    phys_equal(p, q)
    || (
      switch (p, q) {
      | (Tile(t), Tile(u)) =>
        Id.equal(t.id, u.id)
        && Tile.l_shard(t) == Tile.l_shard(u)
        && (
          phys_equal(t.form, u.form)
          || List.equal(String.equal, Tile.label(t), Tile.label(u))
        )
      | (Tile(_) | Projector(_) | Grout(_) | Secondary(_), _) => false
      }
    )
  );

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

let source_offset = z => {
  let z = z |> Zipper.clear_unparsed_buffer |> Zipper.unselect;
  let code = Zipper.zip(z);
  let at = place_of(~index=Relatives.tokens_before(z.relatives), z);
  switch (z.refractors.manuals) {
  | [] => offset_in(taken_apart(code), at.index, at.into)
  | [_, ..._] as refractors =>
    let (_, tokens, caret) = written_out(~refractors, at, code);
    offset_in(tokens, caret.index, caret.into);
  };
};

/* Splitting l|et can retire its id. Opening a comment inside a
   probed term can change the extent of the term even before the new
   pairing is known. Write those invocations while the term is intact. */
let before_hash = (~writes_hash, action: Action.t, z: t) => {
  let neighbor = d => Zipper.generalized_neighbor(d, z);
  let deleting = d => {
    let p = neighbor(z.caret == Outer ? d : Right);
    /* A missing delimiter may have extended the probe beyond its
       original term. Keep the live id while restoring that delimiter. */
    Option.filter(
      p,
      ~f=
        fun
        | Secondary({ content: Comment(text) | UnclosedComment(text), _ }) => {
            let at_edge =
              switch (z.caret, d) {
              | (Outer, Right) => true
              | (Outer, Left) => String.is_suffix(text, ~suffix=")#")
              | (Inner(i), Left) => i == 0
              | (Inner(i), Right) =>
                i
                + 2 == Token.length(text)
                && String.is_suffix(text, ~suffix=")#")
              };
            at_edge && !has_incomplete_multi_deep(Zipper.zip(z));
          }
        | Secondary({ content: Whitespace(_), _ })
        | Tile(_)
        | Grout(_)
        | Projector(_) => false,
    );
  };
  let target =
    switch (action) {
    | Destruct(Local(d, ByChar | BySmart)) => deleting(d)
    /* Any command that writes '#' outside a string or label can move a
       comment boundary at the neighbor. */
    | _ when writes_hash && !Zipper.within_string_or_label(z) =>
      neighbor(z.caret == Outer ? Left : Right)
    /* No other command deletes a comment edge or writes '#'. */
    | _ => None
    };
  switch (target) {
  | Some(p) =>
    let at = place_of(~index=Relatives.tokens_before(z.relatives), z);
    let (kept, tokens, caret) =
      written_out(
        ~write=Triggers.invocations_at(~id=Piece.id(p)),
        ~refractors=z.refractors.manuals,
        at,
        Zipper.zip(z),
      );
    List.length(kept) == List.length(z.refractors.manuals)
      ? z
      : {
        ...Zipper.update_manuals(_ => kept, z),
        relatives:
          Relatives.reassemble({
            siblings:
              Segment.split_tokens(caret.index, Segment.reassemble(tokens)),
            ancestors: [],
          }),
      };
  | None => z
  };
};

/* Extra work done by the comment reader. */
let comment_pieces = ref(0);
let comment_bytes = ref(0);

/* A join to an unfinished comment already knows there is no later
   close. In other cases the lexer can look ahead across lines. */
let comment_input = (work, rest) => {
  let out = Stdlib.Buffer.create(64);
  let rec copy = pieces =>
    switch (pieces) {
    | [] => ()
    | [p, ..._] when work == `Row && Piece.is_linebreak(p) => ()
    | [p, ...ps] =>
      incr(comment_pieces);
      Stdlib.Buffer.add_string(out, comment_text(p));
      copy(ps);
    };
  copy(rest);
  comment_bytes := comment_bytes^ + Stdlib.Buffer.length(out);
  (
    Lexing.from_string(Stdlib.Buffer.contents(out)),
    Language.QuotedText.pairs(),
  );
};

/* When the line break after an unfinished comment has gone, the
   caret marks the join. Pop only to the next line break, including
   any intervening shards of the forms around the caret. */
let joined_row = (z: t) => {
  open Util.OptUtil.Syntax;
  let rec take = (rev, rs) =>
    switch (Relatives.pop(Right, rs)) {
    | None => (List.rev(rev), rs)
    | Some((p, _)) when Piece.is_linebreak(p) => (List.rev(rev), rs)
    | Some((p, rest)) =>
      incr(comment_pieces);
      take([p, ...rev], rest);
    };
  let* z = z.caret == Outer ? Zipper.in_comment(z) : None;
  let+ (p, rs) = Relatives.pop(Left, z.relatives);
  incr(comment_pieces);
  take([p], rs);
};

/* Stop at the first common token boundary. An old close can
   become an opener, so this need not be the first hash. Delta is
   how many bytes the new reading is ahead of the old one. */
let common_cut = ((input, pairs), first, pieces) => {
  let rec meet = (delta, n, rev, old) =>
    switch (delta, old) {
    | (0, _) => (n, List.rev(rev), old)
    | (_, [p, ...tail]) when delta > 0 =>
      meet(delta - String.length(comment_text(p)), n + 1, rev, tail)
    | (_, _) =>
      /* The new token ended inside the old one. */
      switch (Language.QuotedText.next(~pairs, input)) {
      | "" => (n, List.rev(rev), old)
      | part => meet(delta + String.length(part), n, [part, ...rev], old)
      }
    };
  meet(String.length(first), 0, [first], pieces);
};

/* Replace only the interval whose boundaries moved. The probes in it are
   written out first, as they are in the text: then a comment that begins or
   ends within a probed term leaves the rest of its invocation outside. */
let recut_comments = (~root, ~d, work, code, z: t) => {
  let whole: Relatives.t = {
    siblings: ([], []),
    ancestors: [],
  };
  let rec search = (~skip=0, z: t, apart, caret, frame) => {
    /* Until a cut moves, every candidate is a suffix of the same input.
       Start copying at the first candidate. Keep its pair table and skip
       intact pieces by the byte lengths that comment_input wrote. */
    let cursor = ref(None);
    let input_at = rest =>
      switch (cursor^) {
      | Some(input) => input
      | None =>
        let input = comment_input(work, rest);
        if (work != `Row) {
          cursor := Some(input);
        };
        input;
      };
    let rec find = (start, rest: Segment.t) =>
      switch (rest) {
      | [] => z
      | [p, ...tail] =>
        incr(comment_pieces);
        let rec more = (
          fun
          | [] => false
          | [q, ...qs] =>
            Piece.is_gap(q) ? more(qs) : !Piece.is_linebreak(q)
        );
        if (Piece.is_unclosed_comment(p)
            || Piece.ends_line(p)
            && more(tail)
            || work == `Quotes
            && Option.exists(Piece.token_of(p), ~f=Token.is_quote_delim)) {
          let (input, pairs) = input_at(rest);
          let first = Language.QuotedText.next(~pairs, input);
          /* An exposed quote without a partner remains a bare tile. */
          Token.is_string_or_comment(first)
            ? replace(start, rest, common_cut((input, pairs), first, rest))
            : find(start + 1, tail);
        } else {
          Option.iter(cursor^, ~f=((input, _)) =>
            input.Lexing.lex_curr_pos =
              input.Lexing.lex_curr_pos + String.length(comment_text(p))
          );
          find(start + 1, tail);
        };
      }
    and replace = (start, rest, (n, parts, old)) =>
      if (n <= 1) {
        /* An unchanged recovered block has no matching close.
           It says nothing about a quote released on a later line.
           Keep looking for its mate, advancing only on a nonempty cut. */
        n == 1
          ? find(start + 1, old) : z;
      } else {
        switch (Zipper.take_manuals(List.take(rest, n), z)) {
        | ([_, ..._] as refractors, z) =>
          let at = place_of(~index=Relatives.tokens_before(z.relatives), z);
          let (_, apart, caret) = written_out(~refractors, at, code);
          search(z, apart, caret, whole);
        | ([], z) =>
          let words = Form.exposed_tokens(parts);
          let caret = recut_caret(caret, start, start + n, rest, words);
          let fresh = Zipper.exposed_pieces(words, z, ~root);
          let pieces = List.take(apart, start) @ fresh @ old;
          let seg = Segment.reassemble(pieces);
          let (left, right) = Segment.split_tokens(caret.index, seg);
          let relatives =
            frame
            |> Relatives.prepend(Left, left)
            |> Relatives.prepend(Right, right)
            |> Relatives.reassemble;
          let z =
            {
              ...z,
              caret: caret_at(caret),
              relatives,
            }
            |> Zipper.rescan;
          /* In )#( the hash can change sides. A newly closed block may
             release another line note that still needs its suffix. */
          let z =
            work != `Row
              ? search(
                  ~skip=start + List.length(fresh),
                  z,
                  pieces,
                  caret,
                  frame,
                )
              : z;
          Zipper.settle(~was=code, ~root, ~d, z);
        };
      };
    find(skip, List.drop(apart, skip));
  };
  switch (work == `Row ? joined_row(z) : None) {
  | Some((row, frame)) => search(z, row, place_of(~index=1, z), frame)
  | None =>
    let index = Relatives.tokens_before(z.relatives);
    search(z, taken_apart(code), place_of(~index, z), whole);
  };
};

/* Between keys of one paste, the reader may have set aside part of
   a form. Only the comment boundary is available to repair here. */
let comments = (~root, z) =>
  recut_comments(~root, ~d=Right, `Pair, Zipper.zip(z), z);

/* A probe invocation separates its argument from its neighbors. After
   expansion the operator hole between the two words records that boundary.
   A later edit must not join them again just because the probe belongs to
   an operator inside the argument, as in 1.^^probe(a+b). Only a new gap
   or one whose neighbors changed needs another decision. At the other
   end, a dot can start an operator directly after a number, without
   a hole. In ^^probe(a+1)... the number records that boundary. */
let word_gaps = (code: Segment.t) => {
  let rec collect = (gaps, seg: Segment.t) =>
    switch (seg) {
    | [] => gaps
    | [Tile(t), ...rest] =>
      let record = (key, u) =>
        Id.Map.set(gaps, ~key, ~data=(Tile.token(t, 0), Tile.token(u, 0)));
      let gaps =
        switch (rest) {
        | [Grout({ id, spaces: 0, shape: Concave, _ }), Tile(u), ..._]
            when Tile.arity(t) == 1 && Tile.arity(u) == 1 =>
          record(id, u)
        | [Tile(u), ..._]
            when
              Tile.arity(t) == 1
              && Tile.arity(u) == 1
              && String.is_prefix(Tile.token(u, 0), ~prefix=".")
              && Token.is_potential_operand(
                   Token.append(Tile.token(t, 0), "."),
                 ) =>
          record(t.id, u)
        | _ => gaps
        };
      collect(List.fold(t.children, ~init=gaps, ~f=collect), rest);
    | [_, ...rest] => collect(gaps, rest)
    };
  collect(Id.Map.empty, code);
};

let protected = (~was, z: t, code) => {
  let probed = Zipper.has_manual(z);
  let gaps = word_gaps(code);
  if (Id.Map.is_empty(gaps)) {
    probed;
  } else {
    let old = word_gaps(was);
    id =>
      probed(id)
      || Option.exists(Id.Map.find(gaps, id), ~f=words =>
           Id.Map.find(old, id) == Some(words)
         );
  };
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
   Tokens that touch can join unless a probe or a settled gap keeps them apart. */
let finish = (~join, ~is_probed, ~root, z: t, code) => {
  let apart = taken_apart(code);
  let { tokens, caret, is_changed } =
    cut_runs(
      ~at_edit=join,
      ~is_probed,
      ~caret=place_of(~index=Relatives.tokens_before(z.relatives), z),
      apart,
    );
  let caret = ref(caret);
  let settled = read =>
    Zipper.settle(
      ~was=code,
      ~root,
      ~d=Right,
      {
        ...z,
        caret: caret_at(caret^),
        relatives:
          Relatives.reassemble({
            siblings:
              Segment.split_tokens(caret^.index, Segment.reassemble(read)),
            ancestors: [],
          }),
      },
    );
  /* The original is already settled. The edit may also need it as a
     fallback, so check it at most once. */
  let original = lazy(as_program(~root, z));
  /* Cutting a run elides its empty gaps. If a waiting delimiter
     restores all the original boundaries, keep the caret on its
     side of the gap too, as when deleting the 1 in `fun x->1.2`. */
  let pieces = seg =>
    is_changed ? List.filter(seg, ~f=p => !Piece.is_gap(p)) : seg;
  let finished =
    read_finished(
      ~root,
      ~source=is_changed ? apart : [],
      ~is_probed,
      ~caret,
      tokens,
    )
    |> Option.bind(~f=read =>
         same_forms(pieces(read), pieces(apart))
           ? Lazy.force(original) : as_program(~root, settled(read))
       );
  (finished, is_changed, original);
};

/* In an unfinished program a form keeps its delimiters, but the loose
   tokens still join. A paste can end inside a different form from the
   one it started in. When the reading found a join, look in every
   segment, including the other children and siblings of ancestors. */
let join_loose = (~root, ~deep, ~is_probed, z: t): t => {
  let (pre, suf) = z.relatives.siblings;
  /* Only at the caret do the two sides have to be read together,
     tracking the caret through the new tokens. */
  let away = seg =>
    phys_equal(seg, pre) || phys_equal(seg, suf)
      ? seg : join_run(~is_probed, seg);
  let joined = deep ? Zipper.MapSegment.go(away, z) : z;
  let (pre, suf) = joined.relatives.siblings;
  let { tokens, caret, is_changed } =
    cut_runs(
      ~at_edit=true,
      ~is_probed,
      ~caret=place_of(~index=List.length(pre), z),
      pre @ suf,
    );
  is_changed || !phys_equal(z, joined)
    ? Zipper.settle(
        ~was=Zipper.zip(z),
        ~root,
        ~d=Right,
        {
          ...joined,
          caret: caret_at(caret),
          relatives: {
            ...joined.relatives,
            siblings: ListUtil.split_n(caret.index, tokens),
          },
        },
      )
    : z;
};

/* A piece of a program, or a token of one that was opened */
type item =
  | Whole(Piece.t)
  | Token(Id.t, Token.t);

/* What two programs have between the tokens and gaps that both begin with and those
   that both end with, and the last item before that and the first after. What they
   share is not looked into. */
let differences = (a: Segment.t, b: Segment.t) => {
  let opened = (d: Direction.t, t: Tile.t): list(item) => {
    let items =
      Aba.mk(t.shards, List.map(t.children, ~f=List.map(~f=p => Whole(p))))
      |> Aba.join(i => [Token(t.id, Tile.token(t, i))], Fn.id)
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
    | ([Token(_, t) as item, ...a], [Token(_, t'), ...b])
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

let comment =
  fun
  | Whole(Secondary(s)) => Secondary.is_comment(s)
  | Whole(Grout(_) | Tile(_) | Projector(_))
  | Token(_, _) => false;

let unfinished =
  fun
  | Whole(p) => Piece.ends_line(p)
  | Token(_, _) => false;

/* Completing forms on both sides can put an intact comment inside
   a new tile. Its quotes and probes stay put, even when another
   comment gained a delimiter in the same edit. */
let cut_comment = (kind, old, now) => {
  let id =
    fun
    | Whole(p) as item when kind(item) => Some(Piece.id(p))
    | Whole(_)
    | Token(_, _) => None;
  let kept =
    List.filter_map(
      now,
      ~f=
        fun
        | Whole(p) => Some(p)
        | Token(_, _) => None,
    )
    |> taken_apart
    |> List.filter_map(~f=p => id(Whole(p)))
    |> Id.Set.of_list;
  List.exists(old, ~f=item =>
    Option.exists(id(item), ~f=id => !Id.Set.mem(kept, id))
  );
};

/* Only changes of delimiter or a join to an unfinished comment
   can alter the boundaries. The changed pieces come in reverse order. */
let comment_work = (~writes_hash, (before, (old, now), after)) => {
  let closed = item => comment(item) && !unfinished(item);
  let quote =
    fun
    | Token(_, t) => Token.is_quote_delim(t)
    | Whole(p) => Option.exists(Piece.token_of(p), ~f=Token.is_quote_delim);
  let row = changes =>
    switch (Option.first_some(List.last(changes), after)) {
    | None => None
    | Some(Whole(p)) when Piece.is_linebreak(p) => None
    | Some(_) => Some(`Row) /* Text follows the unfinished end. */
    };
  let text =
    fun
    | Whole(p) => Option.value(Piece.token_of(p), ~default="")
    | Token(_, s) => s;
  let changed_pair = (a, b) => {
    let (a, b) = (text(a), text(b));
    let touches = s =>
      String.is_substring(s, ~substring=")#")
      || String.is_substring(s, ~substring="#(");
    let prefix = String.length(String.common_prefix2(a, b));
    let tail = s => String.drop_prefix(s, max(0, prefix - 1));
    let suffix = String.length(String.common_suffix2(tail(a), tail(b)));
    let part = s => String.drop_suffix(tail(s), max(0, suffix - 1));
    touches(part(a)) || touches(part(b));
  };
  switch (old, now) {
  /* A raw pair can also be formed inside what is currently a
     quoted literal on a later line of a recovered block. */
  | ([a], [b])
      when (comment(a) || Token.is_quoted(text(a))) && changed_pair(a, b) =>
    Some(`Pair)
  | ([a], [b])
      when unfinished(a) && unfinished(b) || comment(a) && closed(b) =>
    None
  | (_, [b]) when closed(b) && Option.is_none(before) => None
  /* A released quote can reach past the end of its old comment. */
  | _
      when
        List.exists(old, ~f=comment)
        && List.exists(now, ~f=quote)
        && cut_comment(comment, old, now) =>
    Some(`Quotes)
  /* Closing a known unfinished end exposes its tail as code.
     No later delimiter existed, so the tail cannot contain another. */
  | ([a], _) when unfinished(a) && !List.exists(now, ~f=unfinished) => None
  /* Any other new delimiter can meet an earlier or later one. */
  | _
      when
        writes_hash
        /* Turning a note into a block can also release a new note.
           The last note need not be the boundary that moved. */
        || List.exists(now, ~f=i =>
             closed(i) || unfinished(i) && Token.is_block(text(i))
           )
        || Option.exists(after, ~f=comment)
        && (!List.is_empty(old) || !List.is_empty(now)) =>
    Some(`Pair)
  /* A surviving open end with no new close can only grow on its row. */
  | _ when List.exists(now, ~f=unfinished) =>
    List.exists(old, ~f=unfinished)
      ? row(List.take_while(now, ~f=item => !unfinished(item)))
      : Some(`Pair)
  /* A deleted line break can expose the next row. */
  | _ when Option.exists(before, ~f=unfinished) => row(now)
  | _ => None /* No unfinished comment is left here to read on from. */
  };
};

type edit =
  /* A word stayed isolated, or whitespace separated it from punctuation. */
  | Of_no_form
  /* Only the text between delimiters changed. Read the whole text, but if it
     is unfinished there is no new delimiter to match. */
  | Of_no_delimiter
  | Of_one_token
  | Of_several;

let edit_of = (changes): edit => {
  let standalone = token =>
    !Form.in_long_label(token)
    && !List.mem(["()", "[]", "{}"], token, ~equal=String.equal);
  /* Even a single operator can give its prefix to an earlier form,
     as in `let x=:y = z`. An isolated name or number has no such
     effect if it stays the same kind of atom, with the same molds
     (a prefix of a delimiter can have an extra infix mold). */
  /* The comma in f(6,7) and the semicolon in {let a=6;let b=7}
     cannot join a word. The enclosing brackets cannot join it either.
     A common piece may already have been opened by differences. */
  let at_edge = (test, edge, item) =>
    switch (item) {
    | Some(Whole(Tile(t))) => test(Tile.token(t, edge(t)))
    | Some(Token(_, token)) => test(token)
    | None
    | Some(Whole(Secondary(_) | Grout(_) | Projector(_))) => false
    };
  let punctuation = (bracket, edge) =>
    at_edge(t => Form.is_separator(t) || bracket(t), edge);
  let left = punctuation(Token.is_opening_bracket, Tile.r_shard);
  let right = punctuation(Token.is_closing_bracket, Tile.l_shard);
  let separate = (boundary, item) =>
    switch (item) {
    | None
    | Some(Whole(Secondary(_))) => true
    | _ => boundary(item)
    };
  let whitespace =
    fun
    | Whole(p) => Piece.is_whitespace(p)
    | Token(_) => false;
  let same_word = (a, b) => {
    let (short, long) =
      String.length(a) < String.length(b) ? (a, b) : (b, a);
    let added = String.length(long) - String.length(short);
    added > 0
    && {
      let i = String.length(String.common_prefix2(short, long));
      String.equal(
        String.drop_prefix(short, i),
        String.drop_prefix(long, i + added),
      )
      && String.for_all(String.sub(long, ~pos=i, ~len=added), ~f=c =>
           Char.is_alpha(c) || Char.is_digit(c)
         );
    }
    && Form.same_word_molds(a, b);
  };
  let is_space =
    fun
    | Whole(Secondary(w)) =>
      switch (w.content) {
      | Whitespace(_) => true
      | Comment(_)
      | UnclosedComment(_) => false
      }
    | Whole(Grout(_) | Tile(_) | Projector(_))
    | Token(_) => false;
  switch (changes) {
  | (before, ([Token(_, a)], [Token(_, b)]), after)
      when
        TypingWork.incremental()
        && separate(left, before)
        && separate(right, after)
        && same_word(a, b) =>
    Of_no_form
  /* Enter can insert indentation along with the break. A run of
     blanks between an atom and enclosing punctuation keeps the
     same two separate tokens. */
  | (before, ([], [_, ..._] as gaps), after)
      when
        TypingWork.incremental()
        && List.for_all(gaps, ~f=whitespace)
        && (
          left(before)
          && at_edge(Form.is_ordinary_word, Tile.l_shard, after)
          || right(after)
          && at_edge(Form.is_ordinary_word, Tile.r_shard, before)
        ) =>
    Of_no_form
  | (_, (a, b), _)
      when
        List.for_all(
          a @ b,
          ~f=
            fun
            | Token(_, t) => standalone(t)
            | Whole(Secondary(_) | Grout(_) | Projector(_)) => true
            | Whole(Tile(t)) => standalone(Tile.token(t, Tile.l_shard(t))),
        ) =>
    Of_no_delimiter
  | (_, (a, b), _)
      when
        List.length(List.filter(a, ~f=x => !is_space(x))) <= 1
        && List.length(List.filter(b, ~f=x => !is_space(x))) <= 1 =>
    Of_one_token
  | _ => Of_several
  };
};

/* An invocation released from a comment, or written out where a comment now
   begins, can be anywhere in the code. Wait for its argument
   to assemble, then do exactly what typing its final parenthesis
   would have done. The change must have touched the name or the argument. */
let expand_released = (~writes_hash, (_, (old, now), _), z: t) => {
  let closes =
    List.exists(old, ~f=unfinished) && !List.exists(now, ~f=unfinished);
  let cut = cut_comment(comment);
  if (!(writes_hash || closes || cut(old, now) || cut(now, old))) {
    z;
  } else {
    let changed =
      List.concat_map(
        now,
        ~f=
          fun
          | Whole(p) => Segment.IDs.all_piece(p)
          | Token(id, _) => [id],
      )
      |> Id.Set.of_list;
    let touches = p =>
      List.exists(Segment.IDs.all_piece(p), ~f=Id.Set.mem(changed));
    let is_name = p =>
      Option.exists(Piece.token_of(p), ~f=word =>
        Option.is_some(Token.of_projector_invoke(word))
      );
    let pins = ref(z.refractors);
    /* The projector that each piece of its invocation went into */
    let went_into = Stdlib.Hashtbl.create(8);
    let rec pairs = (rev, seg: Segment.t) =>
      switch (seg) {
      | [name, arg, ...tail]
          when is_name(name) && (touches(name) || touches(arg)) =>
        let pair = Zipper.unzip([name, arg]);
        switch (
          Triggers.expand_projector({
            ...pair,
            refractors: pins^,
          })
        ) {
        | None => pairs([name, ...rev], [arg, ...tail])
        | Some(pair) =>
          pins := pair.refractors;
          let expanded = Zipper.zip(pair);
          let ids = Segment.IDs.all([name, arg]);
          switch (expanded) {
          | [Projector(pr)] when !List.mem(ids, pr.id, ~equal=Id.equal) =>
            List.iter(ids, ~f=id =>
              Stdlib.Hashtbl.replace(went_into, id, pr.id)
            )
          | _ => () /* A probe leaves its argument in the code. */
          };
          pairs(List.rev_append(expanded, rev), tail);
        };
      | [p, ...tail] => pairs([p, ...rev], tail)
      | [] => List.rev(rev)
      };
    /* The arguments first, as their own closing parentheses are typed before:
       a fold takes its argument in as it is. */
    let rec expand = (seg: Segment.t) => {
      let expanded =
        List.map(seg, ~f=(p: Piece.t) =>
          switch (p) {
          | Tile(t) =>
            let inside = Tile.map_children(expand, t);
            phys_equal(inside, t) ? p : Tile(inside);
          | Grout(_)
          | Projector(_)
          | Secondary(_) => p
          }
        )
        |> pairs([]);
      Segment.ptr_eq(expanded, seg) ? seg : expanded;
    };
    /* The caret can be between a name and its argument, or inside of it: so
       this reads the whole program. */
    let code = Zipper.zip(z);
    let expanded = expand(code);
    if (phys_equal(expanded, code)) {
      z;
    } else {
      let rec last = id =>
        switch (Stdlib.Hashtbl.find_opt(went_into, id)) {
        | Some(id) => last(id)
        | None => id
        };
      let places = Stdlib.Hashtbl.create(64);
      let after = taken_apart(expanded);
      List.iteri(after, ~f=(i, p) =>
        Stdlib.Hashtbl.replace(places, token_key(p), i)
      );
      /* The caret stays before its token. If that is gone, it is before what
         took its place or comes next. */
      let rec find = (into, tokens) =>
        switch (tokens) {
        | [] => {
            index: List.length(after),
            into: 0,
          }
        | [p, ...rest] =>
          let (id, shard) = token_key(p);
          let id' = last(id);
          let (key, into) =
            Id.equal(id, id') ? ((id, shard), into) : ((id', 0), 0);
          switch (Stdlib.Hashtbl.find_opt(places, key)) {
          | Some(index) => {
              index,
              into,
            }
          | None => find(0, rest)
          };
        };
      let caret = place_of(~index=Relatives.tokens_before(z.relatives), z);
      let caret =
        find(caret.into, List.drop(taken_apart(code), caret.index));
      {
        ...z,
        caret: caret_at(caret),
        refractors: pins^,
        relatives:
          Relatives.reassemble({
            siblings: Segment.split_tokens(caret.index, expanded),
            ancestors: [],
          }),
      };
    };
  };
};

let reassociate = (~was, ~join, ~root, edit, z: t) => {
  let repair = (needs_repair, ()) => {
    let repaired = go_request(~root, z);
    phys_equal(repaired, z) && needs_repair()
      ? flatten_and_repair(~root, z) : repaired;
  };
  let read_or_repair = repair => {
    let code = Zipper.zip(z);
    let is_probed = join ? protected(~was, z, code) : (_ => true);
    switch (finish(~join, ~is_probed, ~root, z, code)) {
    | (Some(z), _, _) => z
    | (None, deep, original) =>
      /* The old boundaries can themselves make an unfinished text look
         finished, as when `_...` is held as two tokens. */
      let repaired =
        Option.value_or_thunk(Lazy.force(original), ~default=repair);
      join ? join_loose(~root, ~deep, ~is_probed, repaired) : repaired;
    };
  };
  switch (edit) {
  | Of_no_form => z
  | Of_no_delimiter => read_or_repair(() => z)
  | Of_one_token =>
    read_or_repair(
      repair(() =>
        siblings_have_orphaned_trailing_shard(z.relatives.siblings)
      ),
    )
  /* These can leave unfinished forms anywhere. */
  | Of_several =>
    read_or_repair(
      repair(() => has_incomplete_multi_deep(Relatives.zip(z.relatives))),
    )
  };
};

/* Re-pair comments first, then let the ordinary form repair read the
   exposed code. Only a changed boundary needs a second difference. */
let go = (~was, ~join, ~root, ~writes_hash=false, ~d: Direction.t=Right, z) => {
  let code = Zipper.zip(z);
  let changes = differences(was, code);
  switch (edit_of(changes)) {
  | Of_no_form => z
  | (Of_no_delimiter | Of_one_token | Of_several) as edit =>
    let read =
      Option.value_map(
        comment_work(~writes_hash, changes), ~default=z, ~f=work =>
        recut_comments(~root, ~d, work, code, z)
      );
    let (changes, edit) =
      if (phys_equal(read, z)) {
        (changes, edit);
      } else {
        let changes = differences(was, Zipper.zip(read));
        (changes, edit_of(changes));
      };
    reassociate(~was, ~join, ~root, edit, read)
    |> expand_released(~writes_hash, changes);
  };
};
