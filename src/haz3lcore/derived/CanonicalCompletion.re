/* CanonicalCompletion — the completion engine.
 *
 * A buffer mid-edit contains INCOMPLETE TILES: multi-shard forms with
 * delimiters missing (`let x = 1` missing `in`; `(1 + 2` missing `)`).
 * This module completes a segment's incomplete tiles into ONE
 * canonical reading — the one semantics (statics, evaluation) are
 * computed from — recording provenance (per-tile masks of the
 * originally-present shards + absorbed prefix tokens) so printing can
 * strip the synthesized material back out (roundtrip) and the display
 * (quiver chips, tab) can tell synthesized from user-typed.
 *
 * The goal, in order: FEEDBACK PRESERVATION (types/errors/probe values
 * away from the break match the unbroken program), then intent-
 * matching at the break itself — "usually exact, never surprising".
 * Deletion is the unit test: deleting a delimiter and completing
 * should usually restore the original program exactly.
 *
 * EVIDENCE HIERARCHY (ordinal; every rule degrades to the previous
 * behavior when its signal is absent, never to a guess):
 *   witness > junction > sort frontier > wall > partition > append
 *
 * PIPELINE
 * 1. PARTITION by layout. A blank line splits (but inside an unclosed
 *    module `{`, whose members it parts); a line indented
 *    at-or-left-of the partition's first incomplete tile starts a new
 *    partition:  `let x = 1 ⏎ f(3)` — `in` completes on line one and
 *    f(3) is the let's BODY, not its definition. Continuation
 *    exceptions (none can occur in healthy code): a naked rule line
 *    (`| p => 2` under a broken case), a line starting concave-left
 *    (`+ 2` needs a left operand), a bare token prefixing a delimiter
 *    the partition still expects (`en` under a case missing `end`).
 *    At a member level (a module body, a Mod root) the boundary before
 *    a MEMBER LINE ends the member with a synthesized `;`, the member
 *    level's `in`: `let q ⏎ let next = …` -> `let q = ?; let next = …`
 *    (Member boundaries, below).
 * 2. SEQUENTIAL MATERIALIZATION, per partition: complete ONE tile per
 *    pass — strongest evidence first, weak ties innermost (the old
 *    backpack's stack order) — recursing on the regrouted result.
 *    This makes the suggestions jointly satisfiable: deleting BOTH
 *    `end` and `in` from `let f = case x | 1 => 2 end in f` restores
 *    exactly, instead of the `in` severing rules the `end` still owns.
 *
 * PLACEMENT HEURISTICS, per chosen tile
 * - PREFIX WITNESS: a typed token that proper-prefixes a delimiter an
 *   incomplete tile still EXPECTS marks where it lands (a position
 *   witness, not a form witness):  `let x = 1 i 2` -> the `i` becomes
 *   `in` (chip renders i bold, n faded). Three routes: interior
 *   operator-in-progress mold (`1 the 2` -> `then`); leading
 *   expectation, uniqueness-gated over the whole span (`le` mid-
 *   program under a broken let — but a scrutinee named `c` under a
 *   broken `case` is NOT eaten); symbolic sort-elimination (`fun x -
 *   1`: `-` has no infix Pat mold, so after a pattern it can only be
 *   a broken `->`; a genuine body minus lives at Exp, never taken).
 * - JUNCTION DROP: a deleted delimiter leaves concave grout where it
 *   sat; a shard whose SHAPE fills that operator hole drops back in
 *   when the junction is unique and sort-legal:  `let x 1 in x` ->
 *   `let x = 1 in x`;  `if true 1 else 2` -> `then` at the grout.
 *   Two legal junctions (`let x y 1 in`) = ambiguous: fall through.
 * - SORT-FRONTIER CLIP (Pat/TPat/Typ slots only — every label has an
 *   Exp mold, so an Exp frontier is vacuous): a trailing shard lands
 *   where its slot's sort stops being continuable, judged from the
 *   form TABLE (edit-stable), not current molds; the possible-sort
 *   set only grows (`x : Mod.My` continues as Typ past `:`), so
 *   over-absorption degrades to no-clip:  `fun x` above an indented
 *   let-body -> `fun x -> let ...` (the `->` stops before the body).
 * - OPENER PLACEMENT (leading shards): a synthesized opener splices
 *   at the start of its closer's left-operand span in the partition
 *   skel — maximal absorption, which closer semantics require:
 *   `let a = 1, 2]` -> `[1, 2]`. Clamped by LINE WALLS (never hoist
 *   above a line opening with a complete statement-shaped form:
 *   deleting the second `let` of a chain must not absorb the first
 *   definition), a SORT CLAMP (a clippable interior slot shrinks to
 *   a fitting span: `let a = 1 in let b = 2 in b` with the second
 *   `let` deleted restores at `b`), and unmatched-opener crossing.
 *   A member's definition (its head's operand, not a child) is bounded
 *   as a let-in's child is: openers stay after the member head, whose
 *   first definition tile opens a line. A module's `{` opens after the
 *   slot holding the literal (an open slot before a member head).
 * - RULE MACHINERY (the variadic-emulation family — dissolves if
 *   case ever becomes one n-ary form): a NAKED rule tile only exists
 *   once a case is broken, so rules wall placement for shards whose
 *   slot isn't Rul-sorted (`)` deleted from a scrutinee call restores
 *   in place instead of wrapping the arms), while case's own `end`
 *   absorbs rules as content; orphaned COMPLETE rules wrap in a
 *   synthesized case/end so they get statics (printing strips it).
 * - SEPARATOR-AWARE APPEND (hole-min): at the append rung a closer
 *   backs over a span-final SEQUENCE SEPARATOR when content follows:
 *   `test 1 == 1 ;` in a test cluster restores `end` BEFORE the semi,
 *   which then reconnects the cluster. Semis only — severing a
 *   trailing `+`/`:`/if-form saves nothing (the sort may not fit
 *   what follows, and a severed form can steal delimiters).
 * - MULTILINE GLUE: a single-line form's closer must not land alone
 *   past a trailing linebreak (`let x = 1 ⏎ body` glues `in` to the
 *   definition line); a MULTILINE form takes its closer on its own
 *   line (a broken multiline case-def restores end+in on the closer
 *   line, not glued to the last rule).
 * - MIDDLE FILL: interior missing shards fill IN PLACE — content
 *   keeps its opening-shard slot, fresh slots get holes (`let x in 2`
 *   -> `let x = ? in 2`) — unless a unique junction/witness splits
 *   the displaced child.
 * - APPEND: otherwise partition end, backing over trailing
 *   whitespace and junction debris.
 *
 * INVARIANTS: caret-independent; deterministic across recomputation
 * (synthesized ids derive from tile ids, stable across keystrokes);
 * deeply complete (no incomplete tile survives); print∘parse closes
 * (ExpToSegment strips exactly the synthesized shards via the masks).
 * Perf: for_editor memoizes on the segment; no-incomplete segments
 * take a regrout-only fast path; an unfinished member completes alone,
 * cut at its member line (units_of). Zipper-facing queries
 * (chip/tab) live in CompletionQuery; insertion-record derivation for
 * the display sits at the bottom of this file. */

open Util;

/* the layout partition and the member-line rule, shared with ItemSpans */
include MemberLines;

/* Record of which shards were originally present in an incomplete tile */
[@deriving (show({ with_path: false }), sexp, yojson)]
type shard_record = {
  /* partially-typed shards absorbed from prefix tokens */
  prefixes: list(Language.IdTagged.IdTag.shard_prefix),
  tile_id: Id.t,
  original_shards: list(int),
};

/* Build the MakeTerm masks map from shard records */
let masks_of_records =
    (records: list(shard_record))
    : Id.Map.t(Language.IdTagged.IdTag.incomplete_mask) =>
  List.fold_left(
    ~f=
      (m, r: shard_record) =>
        Id.Map.set(
          m,
          ~key=r.tile_id,
          ~data=
            Language.IdTagged.IdTag.{
              present: r.original_shards,
              prefixes: r.prefixes,
            },
        ),
    ~init=Id.Map.empty,
    records,
  );

/* A single delimiter to be inserted, with hole info */
[@deriving (show({ with_path: false }), sexp, yojson)]
type delimiter_info = {
  text: string, /* The delimiter token (e.g., "in", "->", ")") */
  trailing_hole: option(Grout.shape), /* A synthesized hole after this delimiter */
  leading_hole: bool, /* A synthesized hole before the first delimiter in a run */
  /* When completing a prefix-token witness: how many chars of the
     delimiter the user already typed (viz bolds the typed prefix and
     fades the completed remainder) */
  typed_len: option(int),
  /* (tile id, shard index) — lets the driver verify trailing_hole
     against the MATERIALIZED completion instead of trusting the
     nib-shape prediction */
  of_shard: option((Id.t, int)),
};

/* Information about a single insertion point for visualization.
 * Positions are looked up later using the adjacent piece ID. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type insertion = {
  adjacent_id: Id.t, /* ID of piece adjacent to insertion point */
  side: Direction.t, /* Which side of the adjacent piece (Left or Right) */
  delimiters: list(delimiter_info) /* The delimiter tokens with hole info */
};

/* The point an insertion's viz anchors at: the end of its adjacent
   piece on the anchored side */
let anchor_point = (measured: Measured.t, ins: insertion): option(Point.t) =>
  Measured.find_by_id(ins.adjacent_id, measured)
  |> Option.map(~f=(m: Measured.measurement) =>
       switch (ins.side) {
       | Right => m.last
       | Left => m.origin
       }
     );

/* Result of completing a segment */
[@deriving (show({ with_path: false }), sexp, yojson)]
type completion_result = {
  completed_seg: Segment.t,
  shard_records: list(shard_record),
  insertions: list(insertion) /* For visualization: where and what to insert */
};

/* Anything but space, comments and holes: a projector stands for the term it
   folds away, so it is content as a tile is. */
let has_content: Segment.t => bool =
  List.exists(~f=p => !Segment.skip_secondary_and_grout(p));

/* One record per (anchor, side): sequential passes emit separate
   insertion records that would render as stacked markers — merge
   them, delimiters kept in trace order */
let coalesce_insertions = (ins: list(insertion)): list(insertion) => {
  let same = (j: insertion, i: insertion) =>
    Id.equal(j.adjacent_id, i.adjacent_id) && Direction.equal(j.side, i.side);
  List.fold_left(
    ~f=
      (acc, i: insertion) => {
        let rec add = l =>
          switch (l) {
          | [] => [i]
          | [j, ...tl] =>
            same(j, i)
              ? [
                {
                  ...j,
                  delimiters: j.delimiters @ i.delimiters,
                },
                ...tl,
              ]
              : [j, ...add(tl)]
          };
        add(acc);
      },
    ~init=[],
    ins,
  );
};

/* Leading missing shard pieces for a tile (openers), natural order */
let leading_shards = (t: Tile.t): list(Piece.t) =>
  Tile.left_missing_shards(t) |> List.map(~f=st => Piece.Tile(st));

/* === Sort-fit (form table) ===
 * "Can this piece inhabit sort S" judged from the FORM TABLE (possible
 * molds by label), NOT the piece's current mold — label-level sort
 * inventories are edit-stable, so mid-edit remolding can't destabilize
 * placement decisions built on this. No-evidence cases (secondary,
 * grout, undefined tokens) fit everything: absence of a mold table
 * entry must never trigger clipping. */
let sort_fits = (out: Sort.t, s: Sort.t): bool =>
  Sort.equal(out, s) || Sort.equal(out, Sort.Any) || Sort.equal(s, Sort.Any);

/* Monotone possible-sorts frontier scan: a tile fits if some
 * form-table mold outs at a sort in the current set, and fitting
 * molds' concave-right sorts JOIN the set — `x : ...` in a Pat slot
 * legally continues with Typ material after the ascription. The set
 * only grows, so the scan is permissive rightward: over-absorbing
 * falls back to the status quo (no clip), never to a wrong clip.
 * Returns the index (relative to the given pieces) of the first
 * unfittable tile, or None. */
let scan_frontier = (~start: Sort.t, pieces: list(Piece.t)): option(int) => {
  let rec go = (j, sorts: list(Sort.t), ps) =>
    switch (ps) {
    | [] => None
    | [pc, ...rest] =>
      switch ((pc: Piece.t)) {
      | Secondary(_)
      | Grout(_)
      | Projector(_) => go(j + 1, sorts, rest)
      | Tile(t) =>
        switch (Form.base_molds(Tile.label(t))) {
        | [] => go(j + 1, sorts, rest) /* no evidence: don't clip */
        | molds =>
          let fitting =
            molds
            |> List.filter(~f=(m: Mold.t) =>
                 List.exists(~f=sr => sort_fits(m.out, sr), sorts)
               );
          if (List.is_empty(fitting)) {
            Some(j);
          } else {
            let opened =
              fitting
              |> List.filter_map(~f=(m: Mold.t) => {
                   /* frontier advances by the LAST PRESENT shard's
                      right nib (a case remnant opens Rul); same for
                      complete tiles */
                   let (_, r) = Mold.nibs(~index=Tile.r_shard(t), m);
                   switch (r.shape) {
                   | Concave(_) => Some(r.sort)
                   | Convex => None
                   };
                 });
            let sorts =
              List.fold_left(
                ~f=
                  (acc, sr) =>
                    List.mem(acc, sr, ~equal=Sort.equal)
                      ? acc : [sr, ...acc],
                ~init=sorts,
                opened,
              );
            go(j + 1, sorts, rest);
          };
        }
      }
    };
  go(0, [start], pieces);
};

/* Does an operand sit to the left of index j? If so the index is in
 * OPERATOR position, where a convex-left (prefix) mold cannot serve.
 * Secondary AND grout are transparent: grout is derived from the
 * molding under test (a prefix mold beside an operand is exactly what
 * makes regrout insert a concave junction there), so consulting it
 * would beg the question. The nearest real piece decides. */
let rec operand_to_left = (pieces: array(Piece.t), j: int): bool =>
  j <= 0
    ? false
    : (
      switch (pieces[j - 1]) {
      | Secondary(_)
      | Grout(_) => operand_to_left(pieces, j - 1)
      | Projector(_) => true
      | Tile(t) =>
        switch (snd(Mold.nibs(~index=Tile.r_shard(t), Tile.mold(t))).shape) {
        | Convex => true
        | Concave(_) => false
        }
      }
    );

/* A prefix-token witness for a missing shard: a token whose text is
 * a proper prefix of the expected shard's text: (1) an infix-molded
 * delimiter-prefix token, or (2) symbolic with no legitimate
 * non-label mold at the slot's sort AND position. `-` outs at Pat
 * only as unary minus, a prefix, so after a complete Pat operand it
 * can only be a broken `->`; label-precedence molds don't block. The
 * tile independently EXPECTS the delimiter; the token only witnesses
 * WHERE.
 *
 * (1) is deliberately NOT Piece.is_infix_delimiter_op_prefix: that
 * predicate wants the BACKUP mold (#2484, pending-delimiter display),
 * but the broken `>` of `=>` leaves an `=` that remolds as real infix
 * equality. Any infix mold witnesses here; the expectation gate is
 * what keeps it honest. */
let is_prefix_witness =
    (~slot: Sort.t, ~operand_left: bool, p: Piece.t, shard_text: Token.t)
    : bool =>
  switch (p) {
  | Tile(t) =>
    Option.exists(Tile.single_token(t), ~f=tok =>
      Tile.begins_token(t, shard_text)
      && (
        Mold.is_infix_op(Tile.mold(t))
        && Form.is_infix_delimiter_op_prefix(tok)
        || Token.is_symbolic(tok)
        && !
             List.exists(
               ~f=
                 (m: Mold.t) =>
                   sort_fits(m.out, slot)
                   && (
                     switch (fst(m.nibs).shape) {
                     | Concave(prec) => prec != Precedence.lab
                     | Convex => !operand_left
                     }
                   ),
               Form.base_molds([tok]),
             )
      )
    )
  | _ => false
  };

let prefix_of_witness =
    (p: Piece.t, shard: int): option(Language.IdTagged.IdTag.shard_prefix) =>
  switch (p) {
  | Tile({ id, _ } as t) when Tile.arity(t) == 1 =>
    Some({
      shard,
      len: Token.length(Tile.token(t, 0)),
      token_id: id,
      debris: None,
    })
  | _ => None
  };

/* A whole span can inhabit a slot if the frontier scan never fires */
let span_fits_sort = (ps: Segment.t, s: Sort.t): bool =>
  Option.is_none(scan_frontier(~start=s, ps));

/* is [arr]'s piece [j] an open right slot (not a `;`'s, nor a `{`'s member
   list) with a member head for its next content, which no slot holds: a member
   ends there. Past the end, [follows] is next; [before]: read no further */
let meets_member_head =
    (~follows: option(follows)=None, ~before=?, arr: array(Piece.t), j: int)
    : bool => {
  let stop = Option.value(before, ~default=Array.length(arr));
  let rec next = k =>
    k < stop && (Piece.is_secondary(arr[k]) || Piece.is_grout(arr[k]))
      ? next(k + 1) : k;
  switch (arr[j]) {
  | Tile(t) when !Tile.is_semi(t) =>
    switch (snd(Tile.nibs(t))) {
    | { shape: Concave(_), sort }
        when !at_members(sort) && !Sort.equal(sort, Sort.Any) =>
      let k = next(j + 1);
      (k < stop ? Some(arr[k]) : Option.map(~f=f => f.head, follows))
      |> Option.exists(~f=is_member_head);
    | { shape: Concave(_) | Convex, _ } => false
    }
  | Tile(_)
  | Grout(_)
  | Secondary(_)
  | Projector(_) => false
  };
};

/* Only non-Exp slots clip: nearly every label has an Exp mold, so an
 * Exp frontier is vacuous. Rul defers to the case-wrap machinery. */
let clippable_sort = (s: Sort.t): bool =>
  switch (s) {
  | Pat
  | TPat
  | Typ => true
  | _ => false
  };

/* === Junction drop (middle shards) ===
 * When exactly one interior shard is missing and the displaced child
 * contains exactly ONE sort-legal concave-grout junction, the child
 * splits there: `let x 1 in x` -> `let x = 1 in x` (the junction marks
 * where the deleted delimiter sat, its operands left juxtaposed).
 * Multiple legal junctions mean the deletion site is ambiguous
 * (`let x y 1 in`) — fall back to the stable everything-left
 * completion rather than guess. */
let middle_split_plan =
    (t: Tile.t)
    : option(
        (
          int,
          Segment.t,
          Segment.t,
          option(Language.IdTagged.IdTag.shard_prefix),
        ),
      ) => {
  let lo = Tile.l_shard(t);
  let hi = Tile.r_shard(t);
  /* lo/hi are always present, so interior = all missing within (lo, hi) */
  let missing =
    Tile.missing_shard_indices(t) |> List.filter(~f=i => lo < i && i < hi);
  switch (missing) {
  | [m] when m > lo && m < hi =>
    let k = Tile.child_index_before(t, m);
    switch (List.nth(t.children, k)) {
    | None => None
    | Some(child) =>
      let (l_nib, r_nib) = Mold.nibs(~index=m, Tile.mold(t));
      let legal = (j: int): option((Segment.t, Segment.t)) => {
        let (left, rest) = ListUtil.split_n(j, child);
        let right = List.tl_exn(rest);
        has_content(left)
        && has_content(right)
        && span_fits_sort(left, l_nib.sort)
        && span_fits_sort(right, r_nib.sort)
          ? Some((left, right)) : None;
      };
      let pieces = Array.of_list(child);
      let indexed = child |> List.mapi(~f=(j, pc) => (j, pc));
      let token_sites =
        indexed
        |> List.filter_map(~f=((j, pc): (int, Piece.t)) =>
             is_prefix_witness(
               ~slot=l_nib.sort,
               ~operand_left=operand_to_left(pieces, j),
               pc,
               Tile.token(t, m),
             )
               ? legal(j) |> Option.map(~f=lr => (pc, lr)) : None
           );
      let junctions =
        indexed
        |> List.filter_map(~f=((j, pc): (int, Piece.t)) =>
             switch (pc) {
             | Grout({ shape: Concave, _ }) => legal(j)
             | _ => None
             }
           );
      switch (token_sites, junctions) {
      | ([(pc, (left, right))], _) =>
        Some((m, left, right, prefix_of_witness(pc, m)))
      | ([], [(left, right)]) => Some((m, left, right, None))
      | _ => None
      };
    };
  | _ => None
  };
};

/* Middle-missing shards (`let x in 2`, `if true else 2` — targeted
 * put-down can leave an interior delimiter still missing). The
 * missing shard cannot be appended to the segment like leading/trailing
 * ones: reassemble requires shard order. Instead the tile is completed
 * in place — each original child stays in the slot opening at its
 * original left shard; newly created slots get a convex grout (a hole),
 * so `let x in 2` completes to `let x = ? in 2`. Grout ids derive
 * deterministically from the tile id. */
let complete_middle_shards = (t: Tile.t): Tile.t => {
  let lo = Tile.l_shard(t);
  let hi = Tile.r_shard(t);
  if (List.length(t.shards) == hi - lo + 1) {
    t; /* no interior gaps */
  } else {
    let index_in_shards = (i: int): option(int) => {
      let rec go = (k, xs) =>
        switch (xs) {
        | [] => None
        | [x, ..._] when x == i => Some(k)
        | [_, ...rest] => go(k + 1, rest)
        };
      go(0, t.shards);
    };
    let plan = middle_split_plan(t);
    let slot_id = ref(t.id);
    let children =
      List.init(
        hi - lo,
        ~f=j => {
          let slot_lo = lo + j;
          switch (plan) {
          | Some((m, left, _, _)) when slot_lo == m - 1 => left
          /* It was molded for the slot that it is taken out of. */
          | Some((m, _, right, _)) when slot_lo == m =>
            Segment.remold(right, Mold.child_sort(Tile.mold(t), m))
          | _ =>
            switch (index_in_shards(slot_lo)) {
            | Some(k) when k < List.length(t.children) =>
              List.nth_exn(t.children, k)
            | _ =>
              slot_id := Id.next(slot_id^);
              [Piece.Grout(Grout.mk(~id=slot_id^, Convex))];
            }
          };
        },
      );
    {
      ...t,
      shards: List.init(hi - lo + 1, ~f=i => lo + i),
      children,
    };
  };
};

/* === Opener placement ===
 * An opener's position is the start of its closer's LEFT-OPERAND SPAN in
 * the partition skel: the maximal span the completed form absorbs
 * without crossing enclosing structure (closer shards have permissively
 * loose concave-left nibs, so skel left kids are maximal chains, but a
 * containing prefix form like `let a = ...` bounds them — `let a = 1,2]`
 * must complete to `let a = [1,2] in ?`, not hoist `[` above the let).
 * All positions are computed against the ORIGINAL skel and materialized
 * simultaneously; insertion order can never mispair delimiters (shards
 * pair by tile id at reassembly) — it only decides absorption spans and
 * nesting. Same-position ties open the later closer outermost
 * (`1) + 2)` -> ((1) + 2)). */
let rec skel_leftmost = (sk: Skel.t): int =>
  switch (sk) {
  | Op(r)
  | Pre(r, _) => Aba.first_a(r)
  | Post(k, _)
  | Bin(k, _, _) => skel_leftmost(k)
  };

/* Build a skeleton whose indices refer to [seg], filling any adjacent
   shape mismatch with virtual grout so Skel.mk never pairs a postfix
   operator with an operand to its right on an unregrouted slice. */
let skel_of = (seg: Segment.t): Skel.t => {
  let concave = Piece.Grout(Grout.mk(~id=Id.invalid, Concave));
  let convex = Piece.Grout(Grout.mk(~id=Id.invalid, Convex));
  let rec fill = (prev_r: option(Nib.Shape.t), rev, ips) =>
    switch (ips) {
    | [] => List.rev(rev)
    | [(i, p), ...rest] =>
      let (l, r) =
        Piece.shapes(p) |> Option.value(~default=Nib.Shape.(Convex, Convex));
      let rev =
        switch (prev_r, l) {
        | (Some(Convex), Convex) => [((-1), concave), ...rev]
        | (Some(Concave(_)), Concave(_)) => [(i, convex), ...rev]
        | (None | Some(Convex), Concave(_))
        | (None | Some(Concave(_)), Convex) => rev
        };
      fill(Some(r), [(i, p), ...rev], rest);
    };
  seg
  |> List.mapi(~f=(i, p) => (i, p))
  |> List.filter(~f=((_, p)) => !Piece.is_secondary(p))
  |> fill(None, [])
  |> Skel.mk;
};

let rec opener_insertion_index = (sk: Skel.t, idx: int): option(int) => {
  let in_root = (r: Skel.root) =>
    List.mem(Aba.get_as(r), idx, ~equal=Int.equal);
  let first_some = opts => List.find_map(opts, ~f=Fn.id);
  let search_kids = (r: Skel.root) =>
    List.find_map(Aba.get_bs(r), ~f=k => opener_insertion_index(k, idx));
  switch (sk) {
  | Op(r) => in_root(r) ? None : search_kids(r)
  | Pre(r, k) =>
    in_root(r)
      ? None  /* prefix shape: no left operand to absorb */
      : first_some([search_kids(r), opener_insertion_index(k, idx)])
  | Post(k, r) =>
    in_root(r)
      ? Some(skel_leftmost(k))
      : first_some([opener_insertion_index(k, idx), search_kids(r)])
  | Bin(l, r, rr) =>
    in_root(r)
      ? Some(skel_leftmost(l))
      : first_some([
          opener_insertion_index(l, idx),
          search_kids(r),
          opener_insertion_index(rr, idx),
        ])
  };
};

/* a member's head with its definition to come. One that lost its first word
   (`a =`) heads its member still */
let member_head = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) =>
    is_member_head(p)
    && Tile.has_end(Right, t)
    && (
      switch (Tile.shapes(t)) {
      | (_, Concave(_)) => true
      | (_, Convex) => false
      }
    )
  | Grout(_)
  | Secondary(_)
  | Projector(_) => false
  };

/* a finished `let ... in` or the like: at the start of a line it is a statement,
   which an opener below it is not put above */
let opens_statement = (t: Tile.t): bool =>
  Tile.arity(t) > 1
  && Tile.is_complete(t)
  && (
    switch (Tile.shapes(t)) {
    | (Convex, Concave(_)) => true
    | (Convex | Concave(_), _) => false
    }
  );

/* How a scheduled opener lands at its position */
type opener_action =
  | Splice /* insert before the piece at the position (default) */
  | ReplaceJunction /* replace the junction grout in place */
  | ReplaceWitness(Language.IdTagged.IdTag.shard_prefix); /* complete a prefix token */

/* Per leading-incomplete tile: (position, tile index, tile, action);
 * position asc, same-position ties later-tile-first (later closer
 * outermost). */
let opener_schedule =
    (
      ~sort: Sort.t,
      ~only: option(Id.t)=None,
      subseg: Segment.t,
      incomplete: list(Tile.t),
    )
    : list((int, int, Tile.t, opener_action)) => {
  /* ~only restricts which tiles get PLACED; the full incomplete list
     still provides context (crossing clamps against other unmatched
     openers) — sequential materialization completes one tile per
     pass but must respect the others' presence */
  let leading_incomplete =
    incomplete
    |> List.filter(~f=(t: Tile.t) =>
         Tile.l_shard(t) > 0 && Option.for_all(only, ~f=Id.equal(t.id))
       );
  if (List.is_empty(leading_incomplete)) {
    [];
  } else {
    /* The opener's span can be the whole segment, so List.nth would be
       quadratic. */
    let pieces = Array.of_list(subseg);
    let index_of = (t: Tile.t) => {
      let rec go = (i, ps) =>
        switch (ps) {
        | [] => None
        | [Piece.Tile(t'), ..._] when Id.equal(t'.id, t.id) => Some(i)
        | [_, ...rest] => go(i + 1, rest)
        };
      go(0, subseg);
    };
    let at_of = (idx: int) =>
      switch (skel_of(subseg)) {
      | exception Skel.Nonconvex_segment =>
        /* A cut after a semicolon can leave its operand outside this
           segment. Start at the first piece the opener can enclose,
           as the leftmost operand of a complete skeleton would. */
        Segment.next_content(~skip=Segment.skip_secondary, subseg, 0)
        |> Option.value_map(~default=idx, ~f=fst)
      | skel => opener_insertion_index(skel, idx) |> Option.value(~default=0)
      };
    /* A synthesized opener must not cross an unmatched opener (whose
       closer is appended at partition end): `( ]` completes to
       `([?])`, not the crossed `[(])`. */
    let trailing_positions =
      incomplete
      |> List.filter(~f=(t: Tile.t) => Tile.l_shard(t) == 0)
      |> List.filter_map(~f=index_of);
    let clamp = (at, idx) =>
      trailing_positions
      |> List.filter(~f=p => p < idx)
      |> List.fold_left(~f=(acc, p) => max(acc, p + 1), ~init=at);
    /* Rule walls: an opener span must not absorb across a naked rule
       tile (a `|` for a later rule stops after the previous rule; a
       stray opener can't swallow an arm) — except case's own opener,
       whose whole job is to adopt the rule chain. */
    let rule_walls =
      subseg
      |> List.mapi(~f=(i, p: Piece.t) => (i, p))
      |> List.filter_map(~f=((i, p)) =>
           switch (p) {
           | Piece.Tile(t) when Tile.is_case_rule(t) => Some(i)
           | _ => None
           }
         );
    let clamp_walls = (t: Tile.t, at, idx) =>
      Tile.is_case(t)
        ? at
        : rule_walls
          |> List.filter(~f=w => w >= at && w < idx)
          |> List.fold_left(~f=(acc, w) => max(acc, w + 1), ~init=at);
    /* Member heads: at a member level a definition is its head's
       operand in the head's own segment, where a let-in's definition is
       a child the let bounds. So the definition's first tile opens a
       line as a child's first would, and an opener inside it stays
       after the head (member_floor) */
    let arr = Array.of_list(subseg);
    /* Line walls: an opener must not hoist above a line starting
       with a complete prefix-form tile (statement-shaped: convex-
       left, concave-right, multi-shard). Applies only across a
       linebreak, so inline wrapping keeps its maximal reading. */
    let line_walls: list(int) = {
      let rec go = (i, ps, after_lb, acc) =>
        switch (ps) {
        | [] => acc
        | [p, ...rest] =>
          switch ((p: Piece.t)) {
          | Secondary(sec) =>
            go(i + 1, rest, after_lb || Secondary.is_linebreak(sec), acc)
          | Grout(_)
          | Projector(_) => go(i + 1, rest, after_lb, acc)
          | Tile(t) =>
            let wall = after_lb && opens_statement(t);
            go(i + 1, rest, member_head(p), wall ? [i, ...acc] : acc);
          }
        };
      go(0, subseg, true, []);
    };
    /* the start of the definition of the member holding [idx]: after
       its head, if no `;` comes between */
    let member_floor = (idx: int): option(int) => {
      let rec back = j =>
        if (j < 0 || Piece.is_semi(arr[j])) {
          None;
        } else if (member_head(arr[j])) {
          let rec skip = k =>
            k < idx && Piece.is_secondary(arr[k]) ? skip(k + 1) : k;
          Some(skip(j + 1));
        } else {
          back(j - 1);
        };
      back(idx - 1);
    };
    /* at a member level, the first content of the member holding [idx]: a
       `;` there ends a member, where one in an expression joins two halves */
    let member_start = (idx: int): int => {
      let rec back = j =>
        j < 0 || Piece.is_semi(arr[j]) ? skip(j + 1) : back(j - 1)
      and skip = k =>
        k < idx && Piece.is_secondary(arr[k]) ? skip(k + 1) : k;
      at_members(sort) ? back(idx - 1) : 0;
    };
    /* an opener whose interior is a member list (a module's `{`) takes
       member heads as its content, not as walls or floors */
    let member_interior = (t: Tile.t) =>
      at_members(
        snd(Mold.nibs(~index=Tile.l_shard(t) - 1, Tile.mold(t))).sort,
      );
    /* such an opener's place: after the slot that holds the literal, the
       nearest earlier open slot whose next content is a member head (no
       definition is one); else the segment's start, a slot's content */
    let holder = (idx: int): int => {
      let rec skip = k =>
        k < idx && Piece.is_secondary(arr[k]) ? skip(k + 1) : k;
      let rec back = j =>
        if (j < 0) {
          skip(0);
        } else {
          switch (arr[j]) {
          | Tile(t)
              when
                Tile.is_complete(t) && meets_member_head(~before=idx, arr, j) =>
            skip(j + 1)
          | Tile(_)
          | Grout(_)
          | Secondary(_)
          | Projector(_) => back(j - 1)
          };
        };
      back(idx - 1);
    };
    let lb_between = (a, b) => {
      let rec go = j =>
        j < b
        && (
          switch (pieces[j]) {
          | Secondary(sec) when Secondary.is_linebreak(sec) => true
          | Secondary(_)
          | Grout(_)
          | Tile(_)
          | Projector(_) => go(j + 1)
          }
        );
      go(a + 1);
    };
    let clamp_lines = (at, idx) =>
      switch (
        line_walls
        |> List.filter(~f=w => w >= at && w < idx && lb_between(w, idx))
      ) {
      | [] => at
      | walls =>
        /* land at the first content after the last wall tile */
        let w = List.fold_left(~f=max, ~init=at, walls) + 1;
        let rec skip = j =>
          j < idx
            ? switch (pieces[j]) {
              | Secondary(_) => skip(j + 1)
              | Grout(_)
              | Tile(_)
              | Projector(_) => j
              }
            : j;
        skip(w);
      };
    /* Sort clamp: a convex-left opener whose interior slot is a
       clippable sort can't absorb left material that won't inhabit
       it — the head restored to `... in b = 2 in b` lands at b (Pat
       slot rejects the complete let), while a deleted `(` keeps its
       maximal Exp wrap. Same table as clip_position. */
    let clamp_sort = (t: Tile.t, at, idx) => {
      let last = Tile.l_shard(t) - 1;
      let (head_l, _) = Mold.nibs(~index=0, Tile.mold(t));
      let (_, slot_r) = Mold.nibs(~index=last, Tile.mold(t));
      let slice = (a, b) =>
        ListUtil.split_n(b, subseg) |> fst |> ListUtil.split_n(a) |> snd;
      switch (head_l.shape) {
      | Concave(_) => at
      | Convex =>
        if (clippable_sort(slot_r.sort)) {
          let rec fit = j =>
            j >= idx || span_fits_sort(slice(j, idx), slot_r.sort)
              ? j : fit(j + 1);
          let rec skip = j =>
            j < idx
              ? switch (pieces[j]) {
                | Secondary(_) => skip(j + 1)
                | Grout(_)
                | Tile(_)
                | Projector(_) => j
                }
              : j;
          let j = fit(at);
          j == at ? at : skip(j);
        } else {
          at;
        }
      };
    };
    /* Leading junction drops: a CONCAVE-LEFT leading shard (rules —
       bin-molded tiles) is shape-qualified to fill an operator hole,
       so it takes a unique sort-legal junction within its span over
       maximal-left placement. Convex-left openers ((, [, case) can't
       fill operator holes; maximal-left is correct for them
       (`let a = 1,2]` -> `[1,2]`). */
    let junction_for = (t: Tile.t, at: int, idx: int): option(int) =>
      if (Tile.l_shard(t) != 1) {
        None; /* exactly one missing leading shard */
      } else {
        let (l_nib, r_nib) = Mold.nibs(~index=0, Tile.mold(t));
        switch (l_nib.shape) {
        | Convex => None
        | Concave(_) =>
          let slice = (a, b) =>
            ListUtil.split_n(b, subseg) |> fst |> ListUtil.split_n(a) |> snd;
          let candidates =
            List.init(max(idx - at, 0), ~f=k => at + k)
            |> List.filter(~f=j =>
                 switch (pieces[j]) {
                 | Grout({ shape: Concave, _ }) => true
                 | Grout({ shape: Convex, _ })
                 | Tile(_)
                 | Secondary(_)
                 | Projector(_) => false
                 }
               )
            |> List.filter(~f=j => {
                 let left = slice(at, j);
                 let right = slice(j + 1, idx);
                 has_content(left)
                 && has_content(right)
                 && span_fits_sort(left, l_nib.sort)
                 && span_fits_sort(right, r_nib.sort);
               });
          switch (candidates) {
          | [j] => Some(j)
          | _ => None
          };
        };
      };
    /* Leading witness: the first content piece of the opener span is
       a bare token that proper-prefixes the missing opener (`cas` for
       a broken case whose end survived; `typ`, `le`, `fu` likewise) —
       complete the token in place. No mold gate exists in operand
       position, so the residual protections are: the tile's own
       EXPECTATION (we're completing this tile's opener), the token
       sitting at the opener's own position, and PREFIX LENGTH >= 2 —
       single chars are overwhelmingly genuine operands (`if i then`:
       a condition named i must not be eaten as an if-witness). */
    let witness_for =
        (t: Tile.t, at: int, idx: int)
        : option((int, Language.IdTagged.IdTag.shard_prefix)) =>
      if (Tile.l_shard(t) != 1) {
        None;
      } else {
        let opener_text = Tile.token(t, 0);
        /* search the whole span, not just its first piece: the span
           is maximal-left, so with definitions above the broken form
           it starts far away from the witness (deleting the t of a
           second let must not absorb the first) — the uniqueness
           gate does the disambiguation */
        let candidates =
          List.init(max(idx - at, 0), ~f=k => at + k)
          |> List.filter_map(~f=j =>
               switch (pieces[j]) {
               | Tile({ children: [], _ } as t) as pc
                   when Tile.arity(t) == 1 =>
                 Some((j, pc))
               | Tile(_)
               | Grout(_)
               | Secondary(_)
               | Projector(_) => None
               }
             );
        /* single-char candidates need CORROBORATION: a broken keyword
           leaves junction debris (its former neighbors juxtaposed) or
           sits against a hole, while a genuine variable filling the
           slot cleanly has structure, not grout, beside it. So
           deleting the f of `if x < 3 then` (i next to the junction)
           absorbs, while `i then v else x` from a whole-if deletion
           (clean single operand) is preserved as the condition.
           Accepted trade (pinned in tests): whole-form deletion where
           the slot held a multihole CONTAINING a var named like the
           prefix eats the var. */
        let rec corroborated = (j: int) => {
          let next = j + 1;
          next < idx
          && (
            switch (pieces[next]) {
            | Secondary(_) => corroborated(next)
            | Grout(_) => true
            | Tile(_)
            | Projector(_) => false
            }
          );
        };
        let matches =
          candidates
          |> List.filter_map(~f=((j, pc)) =>
               switch (pc) {
               | Piece.Tile({ id, _ } as t) =>
                 let tok = Tile.token(t, 0);
                 (Token.length(tok) >= 2 || corroborated(j))
                 && Token.length(tok) < Token.length(opener_text)
                 && String.equal(
                      String.sub(
                        opener_text,
                        ~pos=0,
                        ~len=Token.length(tok),
                      ),
                      tok,
                    )
                   ? Some((j, tok, id)) : None;
               | _ => None
               }
             );
        switch (matches) {
        | [(j, tok, id)] =>
          let debris =
            switch (List.nth(subseg, j + 1)) {
            | Some(Piece.Grout({ shape: Concave, _ })) =>
              Some(Id.derive(~salt="debris", id))
            | Some(
                Piece.Grout({ shape: Convex, _ }) | Tile(_) | Secondary(_) |
                Projector(_),
              )
            | None => None
            };
          Some((
            j,
            {
              shard: 0,
              len: Token.length(tok),
              token_id: id,
              debris,
            },
          ));
        | _ => None
        };
      };
    leading_incomplete
    |> List.filter_map(~f=t =>
         index_of(t)
         |> Option.map(~f=idx => {
              let at =
                if (member_interior(t)) {
                  clamp(holder(idx), idx);
                } else {
                  let at = max(at_of(idx), member_start(idx));
                  let at =
                    switch (member_floor(idx)) {
                    | Some(floor) => max(at, floor)
                    | None => at
                    };
                  clamp_sort(
                    t,
                    clamp(clamp_lines(clamp_walls(t, at, idx), idx), idx),
                    idx,
                  );
                };
              switch (witness_for(t, at, idx)) {
              | Some((j, sp)) => (j, idx, t, ReplaceWitness(sp))
              | None =>
                switch (junction_for(t, at, idx)) {
                | Some(j) => (j, idx, t, ReplaceJunction)
                | None => (at, idx, t, Splice)
                }
              };
            })
       )
    |> List.sort(~compare=((a1, i1, _, _), (a2, i2, _, _)) =>
         a1 == a2 ? compare(i2, i1) : compare(a1, a2)
       );
  };
};

let insert_openers =
    (
      ~sort,
      ~only: option(Id.t)=None,
      subseg: Segment.t,
      incomplete: list(Tile.t),
    )
    : (Segment.t, list((Id.t, Language.IdTagged.IdTag.shard_prefix))) => {
  let scheduled =
    opener_schedule(~sort, ~only, subseg, incomplete)
    |> List.map(~f=((at, idx, t: Tile.t, act)) =>
         (at, idx, leading_shards(t), t.id, act)
       );
  let absorbed = ref([]);
  /* [acc] is the result so far, reversed: a tail call for each piece */
  let rec splice = (acc, i, ps, sched) =>
    switch (sched) {
    | [] => List.rev_append(acc, ps)
    | [(at, _, openers, tid, act), ...rest] when at == i =>
      switch (act) {
      | ReplaceJunction
      | ReplaceWitness(_) =>
        /* the opener replaces the site piece in place (junction grout
           or the prefix token it completes). A witness also consumes
           the adjacent concave junction debris its brokenness left —
           RECORDED in the prefix mask (debris id), so the reprint
           reproduces the buffer's exact layout while the completed
           form stays clean. */
        switch (act) {
        | ReplaceWitness(sp) => absorbed := [(tid, sp), ...absorbed^]
        | _ => ()
        };
        switch (act, ps) {
        | (
            ReplaceWitness({ debris: Some(_), _ }),
            [_, Piece.Grout({ shape: Concave, _ }), ...ptl],
          ) =>
          splice(List.rev_append(openers, acc), i + 2, ptl, rest)
        | (_, [_, ...ptl]) =>
          splice(List.rev_append(openers, acc), i + 1, ptl, rest)
        | (_, []) => splice(List.rev_append(openers, acc), i, ps, rest)
        };
      | Splice => splice(List.rev_append(openers, acc), i, ps, rest)
      }
    | _ =>
      switch (ps) {
      | [] =>
        List.rev_append(
          acc,
          List.concat_map(~f=((_, _, o, _, _)) => o, sched),
        )
      | [p, ...ptl] => splice([p, ...acc], i + 1, ptl, sched)
      }
    };
  let seg = splice([], 0, subseg, scheduled);
  (seg, absorbed^);
};

/* A concave-right shard (`in`, `->`, `then`) expects material after
 * it, so a hole follows; convex-right shards (`)`, `]`, `end`) are
 * self-terminating. When several delimiters land at one position,
 * later ones can't fill earlier holes — closers are all concave-LEFT,
 * so `let f = fun x` completes to `-> ? in ?` (the `in` can't serve
 * as the `->` body). */
let shard_trailing_hole = (t: Tile.t, shard_idx: int): option(Grout.shape) => {
  let (_, right_nib) = Mold.nibs(~index=shard_idx, Tile.mold(t));
  switch (right_nib.shape) {
  | Concave(_) => Some(Grout.Convex)
  | Convex => None
  };
};

/* Viz records for leading openers: anchored Left of the piece at the
 * computed insertion index. Openers absorb existing content rightward,
 * so no hole follows. */
let leading_insertions =
    (
      ~sort,
      ~only: option(Id.t)=None,
      subseg: Segment.t,
      incomplete: list(Tile.t),
    )
    : list(insertion) =>
  opener_schedule(~sort, ~only, subseg, incomplete)
  |> List.filter_map(~f=((at, _, t: Tile.t, act)) =>
       List.nth(subseg, at)
       |> Option.map(~f=p =>
            {
              adjacent_id: Piece.id(p),
              /* a witness arrow sits at the END of the typed prefix
                 (the continuation point); splices/junctions point at
                 the position itself */
              side:
                switch (act) {
                | ReplaceWitness(_) => Direction.Right
                | _ => Direction.Left
                },
              delimiters:
                Tile.left_missing_shards(t)
                |> List.map(~f=(sh: Tile.t) => {
                     let i = List.hd_exn(sh.shards);
                     {
                       text: Tile.token(t, i),
                       leading_hole: false,
                       trailing_hole: None,
                       typed_len:
                         switch (act) {
                         | ReplaceWitness(sp) when sp.shard == i =>
                           Some(sp.len)
                         | _ => None
                         },
                       of_shard: Some((t.id, i)),
                     };
                   }),
            }
          )
     );

/* Viz records for interior gaps: each missing shard anchors Right of the
 * last piece of the child content preceding the gap (`let x in` shows
 * the pending = after the x). */
let middle_insertions = (incomplete: list(Tile.t)): list(insertion) =>
  incomplete
  |> List.concat_map(~f=(t: Tile.t) => {
       let lo = Tile.l_shard(t);
       let hi = Tile.r_shard(t);
       let plan = middle_split_plan(t);
       let interior =
         Tile.missing_shard_indices(t)
         |> List.filter(~f=i => lo < i && i < hi);
       interior
       |> List.filter_map(~f=m => {
            switch (plan) {
            | Some((pm, left, right, psp)) when pm == m =>
              /* junction/witness drop: shard lands inside the child,
                 no hole. A witness arrow anchors at the END of its
                 typed token; a junction arrow at the head of the
                 right span (the space side, where the shard actually
                 materializes) rather than flush against the left
                 content */
              let anchor =
                switch (psp) {
                | Some(sp) => Some((sp.token_id, Direction.Right))
                | None =>
                  switch (right) {
                  | [rp, ..._] => Some((Piece.id(rp), Direction.Left))
                  | [] =>
                    List.last(left)
                    |> Option.map(~f=p => (Piece.id(p), Direction.Right))
                  }
                };
              anchor
              |> Option.map(~f=((aid, aside)) =>
                   {
                     adjacent_id: aid,
                     side: aside,
                     delimiters: [
                       {
                         text: Tile.token(t, m),
                         leading_hole: false,
                         trailing_hole: None,
                         typed_len:
                           Option.map(
                             ~f=
                               (sp: Language.IdTagged.IdTag.shard_prefix) =>
                                 sp.len,
                             psp,
                           ),
                         of_shard: Some((t.id, m)),
                       },
                     ],
                   }
                 );
            | _ =>
              let k = Tile.child_index_before(t, m);
              switch (List.nth(t.children, k)) {
              | Some(child) =>
                List.last(child)
                |> Option.map(~f=p =>
                     {
                       adjacent_id: Piece.id(p),
                       side: Direction.Right,
                       delimiters: [
                         {
                           text: Tile.token(t, m),
                           leading_hole: false,
                           trailing_hole: shard_trailing_hole(t, m),
                           typed_len: None,
                           of_shard: Some((t.id, m)),
                         },
                       ],
                     }
                   )
              | None => None
              };
            }
          });
     });

/* === Member boundaries (Mod, Sig levels) ===
 * A member level's `;` is what an `in` is at an expression level: it
 * ends a definition. Completion synthesizes it where a member ends
 * without one:
 * - after an unfinished member, before a MEMBER LINE (one at-or-left of
 *   the member's first line that doesn't continue it: not concave-left,
 *   not a rule): the partition rule's boundary, as `let x = 1 ⏎ f(3)`
 *   starts a body at an expression level:
 *   `let q ⏎ let next = …` -> `let q = ?; let next = …`. An open `in`
 *   takes the line below as its body (a let-chain member's link, as at
 *   an expression level), unless that line starts a member head;
 * - after an open slot (`let q =`, `1 +`, `fun x ->`; nothing
 *   unfinished) meeting a MEMBER HEAD (`let … =`, `type … =`,
 *   `module … =`; a signature's `let`), which no slot holds.
 * Layout alone never ends a finished member, as it never ends a finished
 * definition at an expression level: `let f = ⏎ fun x -> x;` is one
 * member. The `;` is fully synthetic (no original shards: printing drops
 * it), its id derived from the piece on its left. A grout can't
 * separate here: the regrout deletes a hole between an open slot and a
 * convex head, their shapes fit. Finished members already apart by grout
 * (a missing `;`) read apart as they are, and are left alone. */

/* An unfinished line can still contain several members. A separator
   belongs to the piece it ends. That piece is inside the item and
   stays distinct even if we discover an earlier separator later. */
let member_semi = (~sort: Sort.t, after: Piece.t): Piece.t =>
  Tile({
    id: Id.derive(~salt="member-semi", Piece.id(after)),
    form: Form.Compound(CellJoin),
    sort,
    shards: [0],
    children: [],
  });

/* does [seg] end in an `in` without its body? */
let ends_open = (seg: Segment.t): bool =>
  switch (
    List.find(List.rev(seg), ~f=p =>
      !Piece.is_secondary(p) && !Piece.is_grout(p)
    )
  ) {
  | Some(p) => Segment.is_in_tile(p)
  | None => false
  };

/* Does an unfinished partition before [next] hand [next] to a trailing `in`
   as its Exp body instead of ending a member there? */
let takes_in_body =
    (~next: follows, seg: Segment.t, incomplete: list(Tile.t)): bool =>
  !is_member_head(next.head)
  && (
    ends_open(seg)
    || List.exists(incomplete, ~f=t =>
         Tile.ends_with_in(t) && !Tile.has_end(Right, t)
       )
  );

/* [seg] ended with its member's `;`, after its last content (before
   trailing trivia), unless a `;` ends it already, or an open `in` that
   [next] fills */
let seal =
    (~sort: Sort.t, ~next: follows, seg: Segment.t): (Segment.t, list(Id.t)) => {
  let rec go = (rev: Segment.t, after: Segment.t) =>
    switch (rev) {
    | [] => (seg, [])
    | [(Piece.Secondary(_) | Grout({ shape: Concave, _ })) as p, ...rev] =>
      go(rev, [p, ...after])
    | [p, ..._] when Piece.is_semi(p) => (seg, [])
    | [p, ..._] when Segment.is_in_tile(p) && !is_member_head(next.head) => (
        seg,
        [],
      )
    | [p, ...rev] =>
      let semi = member_semi(~sort, p);
      (List.rev_append(rev, [p, semi, ...after]), [Piece.id(semi)]);
    };
  go(List.rev(seg), []);
};

/* the shapes beside a segment, cut from its level where something [follows]:
   what a regrout of it has to meet */
let bounds = (~follows: option(follows)): (Nib.Shape.t, Nib.Shape.t) => (
  Nib.Shape.concave(),
  switch (Option.bind(follows, ~f=f => Piece.shapes(f.head))) {
  | Some((l, _)) => l
  | None => Nib.Shape.concave()
  },
);

/* An open right slot before a member head. */
let has_open_slot = (~follows, seg: Segment.t) => {
  let arr = Array.of_list(seg);
  List.existsi(seg, ~f=(j, _) => meets_member_head(~follows, arr, j));
};

/* rules outside any `case`, at an expression level (the other sorts have no
   `case` to give them): see Orphaned rule chains below */
let has_bare_rule = (~sort: Sort.t, seg: Segment.t): bool =>
  (Sort.equal(sort, Exp) || Sort.equal(sort, Any))
  && List.exists(seg, ~f=(p: Piece.t) =>
       switch (p) {
       | Tile(t) => Tile.is_case_rule(t)
       | Grout(_)
       | Secondary(_)
       | Projector(_) => false
       }
     );

/* Single-pass check for whether [seg] needs any completion work: an
   incomplete tile, an open member slot, a bare rule, or an adjacent shape
   mismatch (including boundary/interior mismatches in non-empty children).
   Only checks interior pairs at top level so a cut slice starting with
   concave grout or ending in a separator stays untouched. */
let rec needs_completion =
        (
          ~bounded=false,
          ~sort: Sort.t,
          ~follows: option(follows)=None,
          seg: Segment.t,
        )
        : bool =>
  (
    switch (sort) {
    | Mod
    | Sig => has_open_slot(~follows, seg)
    | Exp
    | Pat
    | Typ
    | TPat
    | Rul
    | MPat
    | Label
    | Any
    | Drv(_) => false
    }
  )
  || {
    let check_rules =
      switch (sort) {
      | Exp
      | Any => true
      | Pat
      | Typ
      | TPat
      | Rul
      | Mod
      | Sig
      | MPat
      | Label
      | Drv(_) => false
      };
    let rec check_children = (sorts: list(Sort.t), kids: list(Segment.t)) =>
      switch (sorts, kids) {
      | ([s, ...ss], [k, ...ks]) =>
        needs_completion(~bounded=true, ~sort=s, k) || check_children(ss, ks)
      | ([], []) => false
      | ([], [_, ..._])
      | ([_, ..._], []) => true
      };
    /* [prev]: -1 = none, 0 = concave, 1 = convex. Avoids allocating
       option/Nib.Shape values and Bool.equal calls on Cold MakeTerm. */
    let rec go = (seen: bool, prev: int, ps: Segment.t) =>
      switch (ps) {
      | [] => bounded && seen && prev == 0
      | [Secondary(_), ...rest] => go(seen, prev, rest)
      | [Tile(t), ...rest] =>
        switch (t.form) {
        | Tok(tok) =>
          /* ConcaveHoleMarker is Concave-Concave; every other Tok is
             Convex-Convex (Form.get_atomic_form). */
          let shape = String.equal(tok, Token.concave_hole_marker) ? 0 : 1;
          prev == shape || go(true, shape, rest);
        | TokInfix(_) => prev == 0 || go(true, 0, rest)
        | Compound(_) =>
          if (!Tile.is_complete(t) || check_rules && Tile.is_case_rule(t)) {
            true;
          } else {
            let m = Tile.mold(t);
            let (ln, rn) = m.nibs;
            let l_shape =
              switch (ln.shape) {
              | Convex => 1
              | Concave(_) => 0
              };
            let r_shape =
              switch (rn.shape) {
              | Convex => 1
              | Concave(_) => 0
              };
            prev == l_shape
            || (
              switch (t.children) {
              | [] => false
              | [_, ..._] => check_children(m.in_, t.children)
              }
            )
            || go(true, r_shape, rest);
          }
        }
      | [Grout(g), ...rest] =>
        let shape =
          switch (g.shape) {
          | Convex => 1
          | Concave => 0
          };
        prev == shape || go(true, shape, rest);
      | [Projector(_), ...rest] =>
        /* Projectors are always Convex-Convex (ProjectorCore.shapes). */
        prev == 1 || go(true, 1, rest)
      };
    go(false, bounded ? 0 : (-1), seg);
  };

/* what completion has something to do for although every tile is complete, at
   any level of [seg] (its own, at [sort]): a member level's open slot that
   ends its member, and a rule without its `case` */
let rec has_open_end =
        (~sort: Sort.t, ~follows: option(follows)=None, seg: Segment.t): bool =>
  at_members(sort)
  && has_open_slot(~follows, seg)
  || has_bare_rule(~sort, seg)
  || List.exists(
       ~f=
         (p: Piece.t) =>
           switch (p) {
           | Tile(t) =>
             List.exists(
               ~f=((s, kid)) => has_open_end(~sort=s, kid),
               Tile.sorted_children(t),
             )
           | Grout(_)
           | Secondary(_)
           | Projector(_) => false
           },
       seg,
     );

/* each open slot that ends its member ended with the member's `;` (the
   regrout gives the slot its hole); the `;`s' ids */
let seal_open_slots =
    (~sort: Sort.t, ~follows: option(follows), seg: Segment.t)
    : (Segment.t, list(Id.t)) =>
  if (!at_members(sort)) {
    (seg, []);
  } else {
    let arr = Array.of_list(seg);
    let rec insert = (j, ps, rev, ids) =>
      switch (ps) {
      | [] => (List.is_empty(ids) ? seg : List.rev(rev), List.rev(ids))
      | [p, ...ps] when meets_member_head(~follows, arr, j) =>
        let semi = member_semi(~sort, p);
        insert(j + 1, ps, [semi, p, ...rev], [Piece.id(semi), ...ids]);
      | [p, ...ps] => insert(j + 1, ps, [p, ...rev], ids)
      };
    insert(0, seg, [], []);
  };

/* === Orphaned rule chains ===
 * Complete `| p => e` rule tiles appearing outside any case (Exp/Any
 * sort context) are wrapped in a synthesized case/end tile so the rules
 * receive full statics. The wrap is recorded as a shard_record with NO
 * original shards (fully synthetic); printing deletes the tile and
 * splices its content back out (see ExpToSegment strip pass). The tile
 * id derives deterministically from the first rule tile so reparses are
 * stable across keystrokes. Incomplete rule tiles (missing =>) are not
 * wrapped in v1: wrap detection runs before trailing completion. */
/* Rule-chain nodes anywhere in the partition skel: nodes whose root
 * pieces are complete ["|","=>"] rule tiles. Each yields the index span
 * (leftmost..rightmost, kids included: scrutinee + clauses) to wrap in a
 * synthesized case/end, plus a deterministic wrap-tile id derived from
 * the first rule tile. Robust to enclosing junk (leading/trailing grout
 * or juxtaposed content): the chain need not be the partition root. */
let rec skel_rightmost = (sk: Skel.t): int =>
  switch (sk) {
  | Op(r)
  | Post(_, r) => Aba.last_a(r)
  | Pre(_, k)
  | Bin(_, _, k) => skel_rightmost(k)
  };

let rule_chain_spans =
    (subseg: Segment.t, sk: Skel.t): list((int, int, Id.t)) => {
  let pieces = Array.of_list(subseg);
  let root_rule_id = (r: Skel.root): option(Id.t) =>
    switch (Aba.get_as(r) |> List.map(~f=i => pieces[i])) {
    | [] => None
    | ps =>
      let all_rules =
        ps
        |> List.for_all(~f=(p: Piece.t) =>
             switch (p) {
             | Tile(t) => Tile.is_case_rule(t) && Tile.is_complete(t)
             | _ => false
             }
           );
      all_rules
        ? switch (List.hd_exn(ps)) {
          | Piece.Tile(t) => Some(Id.next(t.id))
          | _ => None
          }
        : None;
    };
  let rec go = (sk: Skel.t): list((int, int, Id.t)) => {
    let kids_of_root = r => Aba.get_bs(r) |> List.concat_map(~f=go);
    let here = r =>
      root_rule_id(r)
      |> Option.map(~f=id => [(skel_leftmost(sk), skel_rightmost(sk), id)]);
    switch (sk) {
    | Op(r) => here(r) |> Option.value(~default=kids_of_root(r))
    | Pre(r, k) =>
      here(r) |> Option.value(~default=kids_of_root(r) @ go(k))
    | Post(k, r) =>
      here(r) |> Option.value(~default=go(k) @ kids_of_root(r))
    | Bin(l, r, rr) =>
      here(r) |> Option.value(~default=go(l) @ kids_of_root(r) @ go(rr))
    };
  };
  go(sk);
};

/* Insert pieces before the given indices (computed against the
 * original segment), materialized in one pass. */
let splice_at_indices =
    (seg: Segment.t, inserts: list((int, Piece.t))): Segment.t => {
  let sorted =
    List.sort(~compare=((a, _), (b, _)) => compare(a, b), inserts);
  let rec go = (acc, i, ps, sched) =>
    switch (sched) {
    | [] => List.rev_append(acc, ps)
    | [(at, piece), ...rest] when at == i =>
      go([piece, ...acc], i, ps, rest)
    | _ =>
      switch (ps) {
      | [] => List.rev_append(acc, List.map(~f=snd, sched))
      | [p, ...ptl] => go([p, ...acc], i + 1, ptl, sched)
      }
    };
  go([], 0, seg, sorted);
};

let case_wrap_shards = (id: Id.t): (Piece.t, Piece.t) => {
  switch (Tile.split_shards(id, Form.Compound(Case), Sort.Exp, [0, 1])) {
  | [l, r] => (Piece.Tile(l), Piece.Tile(r))
  | _ => failwith("CanonicalCompletion.case_wrap_shards")
  };
};

/* A concave grout whose operand fell into the neighboring partition is
 * dangling: only secondary sits between it and the partition edge. It
 * makes the subsegment non-convex, so Segment.skel throws and opener
 * placement / wrap detection silently degrade to their fallbacks
 * (openers land at partition start — cf. `let x = 1, 2]` + newline +
 * unindented `x`). Drop it; the final regrout re-derives whatever the
 * completed boundary needs. */
let drop_dangling_grout = (subseg: Segment.t): Segment.t => {
  let drop_edge = ps => {
    let rec go = (secs, ps) =>
      switch (ps) {
      | [Piece.Secondary(_) as w, ...rest] => go([w, ...secs], rest)
      | [Piece.Grout({ shape: Concave, _ }), ...rest] =>
        List.rev_append(secs, rest)
      | _ => List.rev_append(secs, ps)
      };
    go([], ps);
  };
  subseg |> drop_edge |> List.rev |> drop_edge |> List.rev;
};

/* === Trailing-shard placement (sort-frontier clipping) ===
 * A missing trailing delimiter closes a specific child slot (the
 * shard's left-nib sort). For clippable (non-Exp) slots, the shard
 * lands at the frontier: before the first following top-level piece
 * that cannot inhabit that sort — `fun x` followed by a `let` line
 * completes `fun x -> let ...`, not by absorbing the let into the
 * pattern. When everything fits (or the slot is Exp-like), degrades
 * to the partition-end append. Tiles process inner-first, preserving
 * the old nesting order; an inner tile's own label rarely fits an
 * outer non-Exp slot, so outer shards naturally clip before inner
 * tiles. Returns viz records: clipped shards anchor at the piece
 * before their landing site; unclipped ones aggregate at the
 * partition's last piece as before. */
/* Strong-evidence site for trailing shard i of tile t: a unique
   prefix-token witness, or (concave-right shards) a unique legal
   junction. Searched WITHOUT wall bounds — walls rank below both and
   may only bound the fallback. */
type trailing_site =
  | TrailWitness(int)
  | TrailJunction(int);

let find_trailing_site =
    (~sort: Sort.t, seg: Segment.t, ~cursor: int, t: Tile.t, i: int)
    : option(trailing_site) => {
  let (l_nib, r_nib) = Mold.nibs(~index=i, Tile.mold(t));
  /* Every index after the cursor is looked at, so List.nth would be
     quadratic. */
  let pieces = Array.of_list(seg);
  /* a member's missing delimiter belongs in the member: what is past its `;` is
     no place for it, and makes no place before less certain */
  let rec member_end = j =>
    j >= Array.length(pieces) || Piece.is_semi(pieces[j])
      ? j : member_end(j + 1);
  let n = at_members(sort) ? member_end(cursor) : Array.length(pieces);
  let strong_end =
    if (clippable_sort(l_nib.sort) && cursor < n) {
      let (_, tail) = ListUtil.split_n(cursor, seg);
      switch (scan_frontier(~start=l_nib.sort, tail)) {
      | Some(j) => cursor + j
      | None => n
      };
    } else {
      n;
    };
  let slice = (a, b, sg) =>
    ListUtil.split_n(b, sg) |> fst |> ListUtil.split_n(a) |> snd;
  let shard_text = Tile.token(t, i);
  /* region includes the frontier piece: an eligible symbolic token
     fires the frontier at its own position */
  let witness_end = min(strong_end + 1, n);
  let witness_sites =
    List.init(max(witness_end - cursor, 0), ~f=k => cursor + k)
    |> List.filter(~f=j =>
         is_prefix_witness(
           ~slot=l_nib.sort,
           ~operand_left=operand_to_left(pieces, j),
           pieces[j],
           shard_text,
         )
       );
  /* LEFTMOST, not unique: `-` has a (prefix) Pat mold, so a Pat
     frontier doesn't end at a dash and a body minus can share the
     region with the broken shard. Position legitimacy carries the
     safety argument: a candidate must sit in operator position (see
     is_prefix_witness), which the pattern's OWN unary minus never
     does, so the leftmost candidate is the broken shard. */
  switch (witness_sites) {
  | [j, ..._] => Some(TrailWitness(j))
  | _ =>
    switch (r_nib.shape) {
    | Convex => None
    | Concave(_) =>
      /* at a member level a concave grout is a missing `;` (is_member_sep), and
         no place where the member list's closer was, nor an `in` after it: the
         lines below it are members too. [lists]: the member lists open before
         the piece at [j] */
      let rec gaps = (lists, j) =>
        j >= strong_end
          ? []
          : (
            switch (pieces[j]) {
            | Grout({ shape: Concave, _ }) when lists == 0 => [
                j,
                ...gaps(lists, j + 1),
              ]
            | Tile(t) when MemberLines.opens_members(t) =>
              gaps(lists + 1, j + 1)
            | Tile(t) when MemberLines.closes_members(t) =>
              gaps(max(lists - 1, 0), j + 1)
            | Grout(_)
            | Tile(_)
            | Secondary(_)
            | Projector(_) => gaps(lists, j + 1)
            }
          );
      let legal =
        gaps(at_members(l_nib.sort) ? 1 : 0, cursor)
        |> List.filter(~f=j => {
             let left = slice(cursor, j, seg);
             let right = slice(j + 1, strong_end, seg);
             has_content(left)
             && has_content(right)
             && span_fits_sort(left, l_nib.sort)
             && span_fits_sort(right, r_nib.sort);
           });
      switch (legal) {
      | [j] => Some(TrailJunction(j))
      | _ => None
      };
    }
  };
};

let place_trailing_shards =
    (
      ~sort: Sort.t,
      ~aggregate_anchor: option(Piece.t),
      ~content_follows: bool=false,
      ~ends_member,
      ~line: option(int),
      seg: Segment.t,
      incomplete,
    )
    : (
        Segment.t,
        list(insertion),
        list((Id.t, Language.IdTagged.IdTag.shard_prefix)),
      ) => {
  let insert_at = (i: int, pc: Piece.t, seg: Segment.t) => {
    let (a, b) = ListUtil.split_n(i, seg);
    a @ [pc] @ b;
  };
  let clip_position = (seg: Segment.t, ~from: int, slot: Sort.t): option(int) => {
    let n = List.length(seg);
    if (from >= n) {
      None;
    } else {
      let (_, tail) = ListUtil.split_n(from, seg);
      scan_frontier(~start=slot, tail) |> Option.map(~f=j => from + j);
    };
  };
  /* back over whitespace and junction grout so the shard lands
     against the content it closes (concave grout at the boundary is
     junction debris the final regrout re-derives; convex grout is a
     real operand and stays absorbed) */
  let rec back_over_boundary = (seg, j, floor) =>
    if (j > floor) {
      switch (List.nth(seg, j - 1)) {
      | Some(Piece.Secondary(_))
      | Some(Piece.Grout({ shape: Concave, _ })) =>
        back_over_boundary(seg, j - 1, floor)
      | Some(Piece.Grout({ shape: Convex, _ }) | Tile(_) | Projector(_))
      | None => j
      };
    } else {
      j;
    };
  /* A NAKED rule tile at placement level marks broken case
     structure (healthy rules live inside their case tile's child).
     Rules wall off placement for any shard whose slot isn't
     Rul-sorted — a `)` must not absorb a rule chain — while case's
     own `end` (Rul slot) absorbs rules as its content. */
  let is_rule_piece = (p: Piece.t): bool =>
    switch (p) {
    | Tile(t) => Tile.is_case_rule(t)
    | _ => false
    };
  /* A separator at the end of a member is outside every still open
     form. It can be the separator that the previous pass just put
     there to keep a new line from turning into a continuation. */
  let member_wall = (seg, cursor) =>
    if (ends_member) {
      let j = back_over_boundary(seg, List.length(seg), cursor) - 1;
      j >= cursor && Piece.is_semi(List.nth_exn(seg, j)) ? Some(j) : None;
    } else {
      None;
    };
  let wall_position = (seg: Segment.t, ~from: int, ~member): option(int) =>
    /* As for find_trailing_site, a member's missing = cannot take a
       later member into its name, even where the name has no sort frontier. */
    List.findi(seg, ~f=(j, p) =>
      j >= from && (is_rule_piece(p) || member && Piece.is_semi(p))
    )
    |> Option.map(~f=fst);
  /* The first rule after the `case` [t] at [pos] that is not its own: one on a
     line indented less than the rules before, or than the `case` itself, which
     belongs to an unfinished `case` that [t] is in */
  let outer_rule = (seg: Segment.t, ~pos: int): option(int) => {
    let pieces = Array.of_list(seg);
    let held =
      List.exists(ListUtil.split_n(pos, seg) |> fst, ~f=(p: Piece.t) =>
        switch (p) {
        | Tile(t) => is_open_case(t)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => false
        }
      );
    let rec starts_line = j =>
      j > 0
      && (
        Piece.is_linebreak(pieces[j - 1])
        || (
          Piece.is_secondary(pieces[j - 1]) || Piece.is_grout(pieces[j - 1])
        )
        && starts_line(j - 1)
      );
    let level = MemberLines.level_at(~line, pieces);
    let rec go = (j, own) =>
      if (j >= Array.length(pieces)) {
        None;
      } else if (is_rule_piece(pieces[j]) && starts_line(j)) {
        level(j) < own ? Some(j) : go(j + 1, level(j));
      } else {
        go(j + 1, own);
      };
    held ? go(pos + 1, level(pos)) : None;
  };
  /* the viz anchor must be a piece of the ORIGINAL program: shards
     synthesized earlier in this same fold carry the tile's id, and
     anchoring on one makes the chip render at the tile's visible
     head (an in pinned to the let keyword) instead of where the
     material actually lands */
  let original_anchor =
      (seg: Segment.t, stop: int, t: Tile.t): option(Piece.t) => {
    let rec go = j =>
      j > 0
        ? switch (List.nth(seg, j - 1)) {
          | Some(p) when Id.equal(Piece.id(p), t.id) => go(j - 1)
          | p => p
          }
        : None;
    go(stop);
  };
  let place_one = ((seg, ins, agg, abs), t: Tile.t) => {
    let entries =
      Tile.right_missing_shards(t)
      |> List.map(~f=(sh: Tile.t) => {
           let i = Tile.r_shard(sh);
           (i, Piece.Tile(Tile.shard_of(t, i)));
         });
    /* The last with its id: an opener inserted for it stands before it, and
       what is missing after it must not go between the two (`l x = 1`). */
    let pos =
      List.foldi(seg, ~init=None, ~f=(j, pos, pc) =>
        Id.equal(Piece.id(pc), t.id) ? Some(j) : pos
      );
    switch (pos) {
    | None => (
        seg @ List.map(~f=snd, entries),
        ins,
        agg
        @ List.map(
            ~f=
              ((i, _)) =>
                {
                  text: Tile.token(t, i),
                  leading_hole: false,
                  trailing_hole: shard_trailing_hole(t, i),
                  typed_len: None,
                  of_shard: Some((t.id, i)),
                },
            entries,
          ),
        abs,
      )
    | Some(pos) =>
      let (seg, ins, agg, abs, _) =
        List.fold_left(
          ~f=
            ((seg, ins, agg, abs, cursor), (i, piece)) => {
              let (l_nib, r_nib) = Mold.nibs(~index=i, Tile.mold(t));
              let clip = {
                let sort_clip =
                  clippable_sort(l_nib.sort)
                    ? clip_position(seg, ~from=cursor, l_nib.sort) : None;
                let wall =
                  Tile.is_case(t)
                    ? outer_rule(seg, ~pos)
                    : Sort.equal(l_nib.sort, Sort.Rul)
                        ? None
                        : wall_position(
                            seg,
                            ~from=cursor,
                            /* A trailing shard is missing here. The
                               member form can still have the sort of
                               an open bracket on the line before. */
                            ~member=
                              at_members(sort) && is_member_head(Tile(t)),
                          );
                let earlier = (left, right) =>
                  switch (left, right) {
                  | (Some(a), Some(b)) => Some(min(a, b))
                  | (Some(_) as s, None)
                  | (None, s) => s
                  };
                earlier(earlier(sort_clip, wall), member_wall(seg, cursor));
              };
              switch (find_trailing_site(~sort, seg, ~cursor, t, i)) {
              | Some(found) =>
                let (j, is_witness) =
                  switch (found) {
                  | TrailWitness(j) => (j, true)
                  | TrailJunction(j) => (j, false)
                  };
                /* the shard replaces the site piece (junction grout or
                   witness token) in place, inheriting its spacing. The
                   arrow anchors at the SITE itself: end of the typed
                   prefix for a witness (the continuation point), origin
                   of the debris grout for a junction (the actual drop
                   position, space-side) */
                let site = List.nth_exn(seg, j);
                let (before, after) = ListUtil.split_n(j, seg);
                let anchor = Some(site);
                let anchor_side =
                  is_witness ? Direction.Right : Direction.Left;
                let seg = before @ [piece] @ List.tl_exn(after);
                let witness_prefix =
                  is_witness ? prefix_of_witness(site, i) : None;
                let abs =
                  switch (witness_prefix) {
                  | Some(sp) => [(t.id, sp), ...abs]
                  | None => abs
                  };
                let ins =
                  switch (anchor) {
                  | Some(a) => [
                      {
                        adjacent_id: Piece.id(a),
                        side: anchor_side,
                        delimiters: [
                          {
                            text: Tile.token(t, i),
                            leading_hole: false,
                            trailing_hole: None,
                            typed_len:
                              Option.map(
                                ~f=
                                  (sp: Language.IdTagged.IdTag.shard_prefix) =>
                                    sp.len,
                                witness_prefix,
                              ),
                            of_shard: Some((t.id, i)),
                          },
                        ],
                      },
                      ...ins,
                    ]
                  | None => ins
                  };
                (seg, ins, agg, abs, j + 1);
              | None =>
                switch (clip) {
                | Some(stop) =>
                  let stop = back_over_boundary(seg, stop, cursor);
                  let anchor = original_anchor(seg, stop, t);
                  let seg = insert_at(stop, piece, seg);
                  let ins =
                    switch (anchor) {
                    | Some(a) => [
                        {
                          adjacent_id: Piece.id(a),
                          side: Direction.Right,
                          delimiters: [
                            {
                              text: Tile.token(t, i),
                              leading_hole: false,
                              trailing_hole: None,
                              typed_len: None,
                              of_shard: Some((t.id, i)),
                            },
                          ],
                        },
                        ...ins,
                      ]
                    | None => ins
                    };
                  (seg, ins, agg, abs, stop + 1);
                | None =>
                  /* gluing a closer back across a trailing linebreak
                     is aesthetic and only right for single-line forms;
                     a multiline form takes its closer on its own line.
                     Severance avoidance (below) overrides. */
                  let glue =
                    back_over_boundary(seg, List.length(seg), cursor);
                  let multiline =
                    List.existsi(seg, ~f=(j, p: Piece.t) =>
                      j >= cursor
                      && j < glue
                      && (
                        switch (p) {
                        | Secondary(s) => Secondary.is_linebreak(s)
                        | Grout(_)
                        | Tile(_)
                        | Projector(_) => false
                        }
                      )
                    );
                  /* hole-minimizing append: a convex-right closer
                     after a span-final trailing operator severs its
                     operand into a hole; when content follows the
                     partition, stopping before it is strictly fewer
                     holes. Concave-right shards tie: keep maximal. */
                  let hole_min_stop = {
                    let is_trailing_op = (p: Piece.t) =>
                      switch (p) {
                      | Tile(tt) =>
                        Tile.is_complete(tt)
                        /* only sequence separators are severable: a
                           statement semi legitimately binds across the
                           partition boundary; expression operators and
                           whole forms (a completed if) do not — backing
                           over them severs material for no hole gain */
                        && Tile.is_semi(tt)
                        /* rules are case-content, never severable:
                           mid-entry `case foo |` keeps its end after
                           the growing rule */
                        && !Tile.is_case_rule(tt)
                        && (
                          switch (snd(Tile.nibs(tt)).shape) {
                          | Concave(_) => true
                          | Convex => false
                          }
                        )
                      | _ => false
                      };
                    let convex_right =
                      switch (r_nib.shape) {
                      | Convex => true
                      | Concave(_) => false
                      };
                    if (content_follows && convex_right) {
                      let rec shrink = j => {
                        let j' = back_over_boundary(seg, j, cursor);
                        j' > cursor
                        && is_trailing_op(List.nth_exn(seg, j' - 1))
                          ? shrink(j' - 1) : j';
                      };
                      let stop = shrink(List.length(seg));
                      if (stop < glue) {
                        Some
                          (stop); /* backs past a severing op: semantic */
                      } else if (!multiline && stop < List.length(seg)) {
                        Some(stop);
                      } else {
                        None;
                      };
                    } else {
                      None;
                    };
                  };
                  /* plain append glues over trailing secondaries and
                     debris: a single-line form's closer must not land
                     after a trailing linebreak (alone on the next or
                     blank line) when its content ends here */
                  let backed =
                    !multiline && glue < List.length(seg)
                      ? Some(glue) : None;
                  switch (
                    switch (hole_min_stop) {
                    | Some(_) as s => s
                    | None => backed
                    }
                  ) {
                  | Some(stop) =>
                    let anchor = original_anchor(seg, stop, t);
                    let seg = insert_at(stop, piece, seg);
                    let ins =
                      switch (anchor) {
                      | Some(a) => [
                          {
                            adjacent_id: Piece.id(a),
                            side: Direction.Right,
                            delimiters: [
                              {
                                text: Tile.token(t, i),
                                leading_hole: false,
                                trailing_hole: None,
                                typed_len: None,
                                of_shard: Some((t.id, i)),
                              },
                            ],
                          },
                          ...ins,
                        ]
                      | None => ins
                      };
                    (seg, ins, agg, abs, stop + 1);
                  | None => (
                      seg @ [piece],
                      ins,
                      agg
                      @ [
                        {
                          text: Tile.token(t, i),
                          leading_hole: false,
                          trailing_hole: shard_trailing_hole(t, i),
                          typed_len: None,
                          of_shard: Some((t.id, i)),
                        },
                      ],
                      abs,
                      List.length(seg) + 1,
                    )
                  };
                }
              };
            },
          ~init=(seg, ins, agg, abs, pos + 1),
          entries,
        );
      (seg, ins, agg, abs);
    };
  };
  let (seg, ins, agg, abs) =
    List.fold_left(
      ~f=place_one,
      ~init=(seg, [], [], []),
      List.rev(incomplete),
    );
  let ins =
    switch (agg, aggregate_anchor) {
    | ([], _)
    | (_, None) => ins
    | (delimiters, Some(pc)) =>
      ins
      @ [
        {
          adjacent_id: Piece.id(pc),
          side: Direction.Right,
          delimiters,
        },
      ]
    };
  (seg, ins, abs);
};

/* A delimiter's hole displays only if completion actually leaves a
   SYNTHESIZED hole after that shard — verified against the completed
   segment, not predicted from nib shapes. */

let verify_holes =
    (~input: Segment.t, ~completed: Segment.t, ins: list(insertion))
    : list(insertion) => {
  let input_ids = Segment.ids(input);
  let fresh = id => !List.exists(~f=Id.equal(id), input_ids);
  let find = (sg: Segment.t, id: Id.t): option((Segment.t, int, Tile.t)) =>
    switch (Segment.find_ctx(sg, id)) {
    | Some((sg, i, Piece.Tile(t))) => Some((sg, i, t))
    | _ => None
    };
  /* skips ALL secondary (linebreaks included), unlike the space-only
     scan in continuation_line */
  let first_content = (ps: list(Piece.t)) =>
    Segment.next_content(~skip=Segment.skip_secondary, ps, 0)
    |> Option.map(~f=snd);
  let hole_after = (tid: Id.t, k: int): option(Grout.shape) =>
    switch (find(completed, tid)) {
    | None => None
    | Some((sg, i, t)) =>
      let probe =
        k >= Tile.arity(t) - 1
          ? first_content(ListUtil.split_n(i + 1, sg) |> snd)
          : Option.bind(List.nth(t.children, k), ~f=ch => first_content(ch));
      switch (probe) {
      | Some(Piece.Grout({ shape, id, _ })) when fresh(id) => Some(shape)
      | _ => None
      };
    };
  ins
  |> List.map(~f=(i: insertion) =>
       {
         ...i,
         delimiters:
           i.delimiters
           |> List.map(~f=(d: delimiter_info) =>
                switch (d.trailing_hole, d.of_shard) {
                | (Some(_), Some((tid, k))) => {
                    ...d,
                    trailing_hole: hole_after(tid, k),
                  }
                | _ => d
                }
              ),
       }
     );
};

/* SEQUENTIAL MATERIALIZATION: complete ONE tile per partition per
   pass — strongest evidence first (witness > junction > fallback),
   weak ties innermost-first — then recurse on the result. The
   suggestion set is the trace, so joint application reproduces the
   computed result by construction. Each pass strictly reduces the
   incomplete-tile count; recursion continues exactly while it does.
   Expects the children of seg's tiles as complete_segment_deep leaves
   them, regrouted at every level. */
let rec complete_segment =
        (
          ~use_indent_heuristic=true,
          ~only_tile: option(Id.t)=None,
          ~follows: option(follows)=None,
          ~line: option(int)=None,
          ~cut=false,
          sort: Sort.t,
          seg: Segment.t,
        )
        : completion_result => {
  /* a member level started mid-line counts its first line at [line] (past
     a `{`, the member level), and so does the rest of a level [cut] before
     it; any other level by its own indentation */
  let line = at_members(sort) || cut ? line : None;
  /* Only a tile missing a delimiter or a rule outside its case needs
     a partition. Holes and open member slots are settled below either way. */
  let (partitioned, ends) =
    if (List.is_empty(Segment.incomplete_tiles(seg))
        && !has_bare_rule(~sort, seg)) {
      ([], []);
    } else {
      let parts =
        partition_segment(
          ~use_indent_heuristic,
          ~keep_trailing_lb=Option.is_some(follows),
          ~line,
          seg,
        );
      (parts, member_ends(~line, ~sort, ~follows, seg, parts));
    };
  let bounds = bounds(~follows);
  let sanitize = subseg =>
    List.length(partitioned) <= 1 && Option.is_none(follows)
      ? subseg : drop_dangling_grout(subseg);

  /* Orphaned rule chains: per-partition case/end wrap spans (Exp/Any
     sort only; drv has its own rule forms) */
  let wraps_of = subseg =>
    switch (sort) {
    | Exp
    | Any =>
      /* A chain needs a rule at this level. Leave building the skeleton
         to MakeTerm when there is none. */
      if (List.exists(subseg, ~f=Piece.is_case_rule)) {
        switch (Segment.skel(subseg)) {
        | exception _ => []
        | skel => rule_chain_spans(subseg, skel)
        };
      } else {
        [];
      }
    | Pat
    | Typ
    | TPat
    | Rul
    | Mod
    | Sig
    | MPat
    | Label
    | Drv(_) => []
    };
  let partitioned =
    partitioned
    |> List.map(~f=((subseg, incomplete)) => {
         /* Arbitration: an incomplete case tile in this partition
            (orphan end / broken case) will absorb the rule chain
            through its own opener/closer completion — wrapping the
            same rules would double-complete (two cases + stray
            end). The wrap machinery is for TRULY orphaned rules
            (case AND end both gone). */
         let has_incomplete_case = List.exists(~f=Tile.is_case, incomplete);
         (
           subseg,
           incomplete,
           has_incomplete_case || Option.is_some(only_tile)
             ? [] : wraps_of(sanitize(subseg)),
         );
       });

  /* Complete only the first partition that still has work on this pass so
     earlier open forms finish and settle the sort of later partitions before
     any tile in a later partition is completed. */
  let active =
    List.findi(partitioned, ~f=(_, (_, inc, wraps)) =>
      switch (only_tile) {
      | Some(id) => List.exists(inc, ~f=(t: Tile.t) => Id.equal(t.id, id))
      | None => !List.is_empty(inc) || !List.is_empty(wraps)
      }
    )
    |> Option.map(~f=fst);
  let all_incomplete =
    List.concat_map(~f=((_, inc, _)) => inc, partitioned);
  /* fully synthetic tiles: case/end wraps, member `;`s */
  let synthetic = id => {
    tile_id: id,
    original_shards: [],
    prefixes: [],
  };

  /* once its tiles are complete, a member whose open slot meets a member
     head gets its `;` (materialize_one leaves other members as typed) */
  let seal_slots = (seg: Segment.t): (Segment.t, list(shard_record)) =>
    switch (
      Option.is_none(only_tile)
        ? seal_open_slots(~sort, ~follows, seg) : (seg, [])
    ) {
    | (_, []) => (seg, [])
    | (sealed, semis) => (
        Segment.regrout_top(bounds, sealed),
        List.map(~f=synthetic, semis),
      )
    };
  if (Option.is_none(active)) {
    /* No structural changes — but still regrout: edits can leave
       stray grout (glom ( onto an orphan )) and Segment.skel
       silently drops pieces on shape-invalid segments. Children have
       already been completed bottom up. Sealing a slot only adds a
       separator at this level. */
    let (completed_seg, shard_records) =
      seal_slots(Segment.regrout_top(bounds, seg));
    {
      completed_seg,
      shard_records,
      insertions: [],
    };
  } else {
    /* Evidence rank for the pass's choice: 0 witness, 1 junction,
       2 fallback — the strongest signal across the tile's missing
       sides. Ties among weak plans go innermost (rightmost opener). */
    let index_of = (subseg, t: Tile.t) => {
      let rec go = (i, ps) =>
        switch (ps) {
        | [] => None
        | [pc, ...rest] =>
          Id.equal(Piece.id(pc), t.id) ? Some(i) : go(i + 1, rest)
        };
      go(0, subseg);
    };
    let evidence_rank = (subseg, incomplete, t: Tile.t): int => {
      let trailing =
        switch (index_of(subseg, t), Tile.right_missing_shards(t)) {
        | (Some(pos), [sh, ..._]) =>
          let i = Tile.r_shard(sh);
          switch (find_trailing_site(~sort, subseg, ~cursor=pos + 1, t, i)) {
          | Some(TrailWitness(_)) => 0
          | Some(TrailJunction(_)) => 1
          | None => 2
          };
        | _ => 2
        };
      let leading =
        Tile.l_shard(t) > 0
          ? switch (
              opener_schedule(~sort, ~only=Some(t.id), subseg, incomplete)
            ) {
            | [(_, _, _, ReplaceWitness(_)), ..._] => 0
            | [(_, _, _, ReplaceJunction), ..._] => 1
            | _ => 2
            }
          : 2;
      let middle =
        switch (middle_split_plan(t)) {
        | Some((_, _, _, Some(_))) => 0
        | Some(_) => 1
        | None => 2
        };
      min(trailing, min(leading, middle));
    };
    let choose = (subseg, incomplete): option(Tile.t) =>
      incomplete
      |> List.map(~f=(t: Tile.t) =>
           (
             evidence_rank(subseg, incomplete, t),
             index_of(subseg, t) |> Option.value(~default=0),
             t,
           )
         )
      /* Core's min_elt keeps the first element on a tie, matching the
         earlier fold; don't swap in something that doesn't. */
      |> List.min_elt(~compare=((r1, p1, _), (r2, p2, _)) =>
           switch (Int.compare(r1, r2)) {
           | 0 => Int.compare(p2, p1)
           | c => c
           }
         )
      |> Option.map(~f=((_, _, t)) => t);
    /* When the first active partition ends a member and more partitions
       follow, complete it alone within its member boundary so an open form
       inside it cannot swallow later members on a subsequent pass and so
       later members settle to [sort] before they complete.
       Otherwise, complete partitions in parallel except that later trailing-
       only partitions wait while an earlier partition still has an open
       right-missing form that molds them into its slot. */
    let active_idx = Option.value_exn(active);
    let (active_subseg, active_inc, _) =
      List.nth_exn(partitioned, active_idx);
    let active_ending = List.nth_exn(ends, active_idx);
    let isolate_member =
      Option.is_none(only_tile)
      && List.length(partitioned) > 1
      && (
        switch (active_ending) {
        | Some(next) => !takes_in_body(~next, active_subseg, active_inc)
        | None => false
        }
      );
    let (seg_with_shards, shard_records, insertions, wrapped) =
      if (isolate_member) {
        let part_line =
          List.take(partitioned, active_idx)
          |> List.fold_left(~init=line, ~f=(l, (sg, _, _)) =>
               MemberLines.line_after(~line=l, sg)
             );
        let sub_res =
          complete_segment_deep(
            ~use_indent_heuristic,
            ~follows=active_ending,
            ~line=part_line,
            ~cut=true,
            ~sort,
            active_subseg,
          );
        let seg_with_shards =
          partitioned
          |> List.mapi(~f=(pi, (sg, _, _)) =>
               pi == active_idx ? sub_res.completed_seg : sg
             )
          |> List.concat;
        (seg_with_shards, sub_res.shard_records, sub_res.insertions, false);
      } else {
        let has_open_right = inc =>
          List.exists(inc, ~f=(t: Tile.t) => !Tile.has_end(Right, t));
        let has_leading_or_wrap = (inc, wraps) =>
          !List.is_empty(wraps)
          || List.exists(inc, ~f=(t: Tile.t) => Tile.l_shard(t) > 0);
        let ends_concave = (sg: Segment.t) =>
          switch (Segment.shape_affix(Left, sg, Nib.Shape.concave())) {
          | Concave(_) => true
          | Convex => false
          };
        let blocked = ref(false);
        let prev_concave = ref(false);
        let completed_parts =
          partitioned
          |> List.mapi(~f=(pi, (raw_subseg, incomplete, wraps)) => {
               let spilled = blocked^;
               let run_here =
                 Option.is_some(only_tile)
                 || pi == active_idx
                 || !spilled
                 || has_leading_or_wrap(incomplete, wraps);
               if (has_open_right(incomplete)) {
                 blocked := true;
               };
               if (!run_here) {
                 let sg = prev_concave^ ? sanitize(raw_subseg) : raw_subseg;
                 prev_concave := ends_concave(sg);
                 (sg, [], [], [], [], []);
               } else {
                 let (raw_subseg, incomplete) =
                   spilled && Option.is_none(only_tile)
                     ? {
                       let remolded = Segment.remold(raw_subseg, sort);
                       (remolded, Segment.incomplete_tiles(remolded));
                     }
                     : (raw_subseg, incomplete);
                 let subseg = sanitize(raw_subseg);
                 let content_follows =
                   Option.is_some(follows)
                   || List.filteri(~f=(qi, _) => qi > pi, partitioned)
                   |> List.exists(~f=((sg, _, _)) => has_content(sg));
                 let chosen =
                   switch (only_tile) {
                   | Some(id) =>
                     incomplete
                     |> List.filter(~f=(t: Tile.t) => Id.equal(t.id, id))
                   | None =>
                     !List.is_empty(wraps)
                       ? [] : choose(subseg, incomplete) |> Option.to_list
                   };
                 let chosen_id =
                   switch (chosen) {
                   | [t] => Some(t.id)
                   | _ => None
                   };
                 let wrap_ins =
                   wraps
                   |> List.concat_map(~f=((l_idx, r_idx, wrap_id)) =>
                        switch (
                          List.nth(subseg, l_idx),
                          List.nth(subseg, r_idx),
                        ) {
                        | (Some(lp), Some(rp)) => [
                            {
                              adjacent_id: Piece.id(lp),
                              side: Direction.Left,
                              delimiters: [
                                {
                                  text: "case",
                                  leading_hole: false,
                                  trailing_hole: None,
                                  typed_len: None,
                                  of_shard: Some((wrap_id, 0)),
                                },
                              ],
                            },
                            {
                              adjacent_id: Piece.id(rp),
                              side: Direction.Right,
                              delimiters: [
                                {
                                  text: "end",
                                  leading_hole: false,
                                  trailing_hole: None,
                                  typed_len: None,
                                  of_shard: Some((wrap_id, 1)),
                                },
                              ],
                            },
                          ]
                        | _ => []
                        }
                      );
                 let static_ins =
                   (
                     Option.is_none(chosen_id)
                       ? []
                       : leading_insertions(
                           ~sort,
                           ~only=chosen_id,
                           subseg,
                           incomplete,
                         )
                   )
                   @ middle_insertions(chosen)
                   @ wrap_ins;
                 let aggregate_anchor = List.last(subseg);
                 let wrap_inserts =
                   wraps
                   |> List.concat_map(~f=((l_idx, r_idx, id)) => {
                        let (l, r) = case_wrap_shards(id);
                        [(l_idx, l), (r_idx + 1, r)];
                      });
                 let subseg = splice_at_indices(subseg, wrap_inserts);
                 let subseg =
                   subseg
                   |> List.map(~f=(pc: Piece.t) =>
                        switch (pc) {
                        | Tile(t)
                            when
                              !Tile.is_complete(t)
                              && Option.equal(
                                   Id.equal,
                                   chosen_id,
                                   Some(t.id),
                                 ) =>
                          Piece.Tile(complete_middle_shards(t))
                        | pc => pc
                        }
                      );
                 let (subseg, opener_abs) =
                   Option.is_none(chosen_id)
                     ? (subseg, [])
                     : insert_openers(
                         ~sort,
                         ~only=chosen_id,
                         subseg,
                         incomplete,
                       );
                 let ending = List.nth_exn(ends, pi);
                 let (subseg, trail_ins, abs) =
                   place_trailing_shards(
                     ~sort,
                     ~ends_member=Option.is_some(ending),
                     ~aggregate_anchor,
                     ~content_follows,
                     ~line,
                     subseg,
                     chosen,
                   );
                 let (subseg, semis) =
                   switch (chosen, ending) {
                   | ([_], Some(next)) => seal(~sort, ~next, subseg)
                   | _ => (subseg, [])
                   };
                 prev_concave := ends_concave(subseg);
                 let wrap_recs =
                   wraps |> List.map(~f=((_, _, id)) => synthetic(id));
                 (
                   subseg,
                   trail_ins @ static_ins,
                   opener_abs @ abs,
                   chosen,
                   semis,
                   wrap_recs,
                 );
               };
             });
        let seg_with_shards =
          List.concat_map(~f=((sg, _, _, _, _, _)) => sg, completed_parts);
        let insertions =
          List.concat_map(
            ~f=((_, ins, _, _, _, _)) => ins,
            completed_parts,
          );
        let chosen_all =
          List.concat_map(~f=((_, _, _, ch, _, _)) => ch, completed_parts);
        let absorbed =
          List.concat_map(~f=((_, _, ab, _, _, _)) => ab, completed_parts)
          @ List.filter_map(
              ~f=
                (t: Tile.t) =>
                  switch (middle_split_plan(t)) {
                  | Some((_, _, _, Some(sp))) => Some((t.id, sp))
                  | _ => None
                  },
              chosen_all,
            );
        let wrap_recs =
          List.concat_map(~f=((_, _, _, _, _, wr)) => wr, completed_parts);
        let shard_records =
          List.map(
            ~f=
              (t: Tile.t) =>
                {
                  tile_id: t.id,
                  original_shards: t.shards,
                  prefixes: [],
                },
            chosen_all,
          )
          @ wrap_recs
          @ List.map(
              ~f=synthetic,
              List.concat_map(
                ~f=((_, _, _, _, semis, _)) => semis,
                completed_parts,
              ),
            )
          |> List.map(~f=(r: shard_record) =>
               {
                 ...r,
                 prefixes:
                   List.filter_map(
                     ~f=
                       ((tid, sp)) =>
                         Id.equal(tid, r.tile_id) ? Some(sp) : None,
                     absorbed,
                   ),
               }
             );
        (
          seg_with_shards,
          shard_records,
          insertions,
          !List.is_empty(wrap_recs),
        );
      };

    /* Regrout to make the segment well-formed for reassemble */
    let regrouted = seg_with_shards |> Segment.regrout(bounds, _);

    /* Reassemble to combine same-ID shards; settle to get correct
       molds. Must recurse: an opener splice can capture
       still-unmerged shard pairs inside a fresh tile's child, which a
       top-level pass never revisits. */
    let reassembled =
      /* A slice cut after an unfinished member can start with pieces
         molded for its slot. Its prefix is new at the member level. */
      Segment.settle(
        ~was=at_members(sort) ? [] : seg,
        Segment.map_deep(Segment.reassemble, regrouted),
        sort,
      );

    /* Regrout again: remold may have changed shapes */
    let completed_seg = Segment.regrout(bounds, reassembled);

    let insertions =
      verify_holes(~input=seg, ~completed=completed_seg, insertions);
    /* materialization can capture still-broken remnants into the new
       tile's children; recurse until nothing incomplete remains. A `case` put
       around bare rules is progress too, though no tile more is complete: what
       this level comes to must not depend on progress elsewhere */
    let remaining =
      Option.is_some(only_tile)
        ? [] : Segment.incomplete_tiles_deep(completed_seg);
    let was_incomplete = lazy(Segment.incomplete_tiles_deep(seg));
    /* Reassembly can expose a bare rule or put an open slot next to
       a member head inside a newly closed module. Only another deep
       pass can finish the new children. This pass closed a tile. */
    let exposed =
      !List.is_empty(all_incomplete)
      && List.is_empty(remaining)
      && has_open_end(~sort, ~follows, completed_seg);
    let closed_any =
      List.exists(shard_records, ~f=(r: shard_record) =>
        !List.is_empty(r.original_shards)
        && !
             List.exists(remaining, ~f=(t: Tile.t) =>
               Id.equal(t.id, r.tile_id)
             )
      );
    if (Option.is_none(only_tile)
        && (
          !List.is_empty(remaining)
          && (
            List.length(remaining) < List.length(Lazy.force(was_incomplete))
            || closed_any
            || wrapped
          )
          || exposed
        )) {
      let rest =
        complete_segment_deep(
          ~use_indent_heuristic,
          ~follows,
          ~line,
          ~cut,
          ~sort,
          completed_seg,
        );
      /* later-pass anchors reference intermediate material the buffer
         can't measure: project onto the nearest measurable piece
         (post-order backward for Right, pre-order forward for Left) */
      let rest_insertions = {
        let rec ids_deep = (sg: Segment.t) =>
          List.concat_map(
            ~f=
              (p: Piece.t) =>
                switch (p) {
                | Tile(t) => [
                    t.id,
                    ...List.concat_map(~f=ids_deep, t.children),
                  ]
                | p => [Piece.id(p)]
                },
            sg,
          );
        /* a completed tile measures as its visible remnant: anchor
           from it only on the side where its visible shard sits */
        let all_ids = ids_deep(seg);
        let edge_ok = (~right: bool, id: Id.t) =>
          List.find(
            ~f=(t: Tile.t) => Id.equal(t.id, id),
            Lazy.force(was_incomplete),
          )
          |> Option.for_all(~f=(t: Tile.t) =>
               List.mem(
                 t.shards,
                 right ? Tile.arity(t) - 1 : 0,
                 ~equal=Int.equal,
               )
             );
        let measurable = (~right: bool, id: Id.t) =>
          List.exists(~f=Id.equal(id), all_ids) && edge_ok(~right, id);
        /* a consumed witness token is the visible alias of the shard
           that replaced it — emit it beside its tile so later-pass
           anchors resolve there */
        let alias = (~last: bool, tid: Id.t): list(Id.t) =>
          shard_records
          |> List.concat_map(~f=(r: shard_record) =>
               Id.equal(r.tile_id, tid)
                 ? r.prefixes
                   |> List.filter_map(
                        ~f=(sp: Language.IdTagged.IdTag.shard_prefix) =>
                        Bool.equal(last, sp.shard > 0)
                          ? Some(sp.token_id) : None
                      )
                 : []
             );
        let rec post = (sg: Segment.t) =>
          List.concat_map(
            ~f=
              (p: Piece.t) =>
                switch (p) {
                | Tile(t) =>
                  List.concat_map(~f=post, t.children)
                  @ alias(~last=true, t.id)
                  @ [t.id]
                | p => [Piece.id(p)]
                },
            sg,
          );
        let rec pre = (sg: Segment.t) =>
          List.concat_map(
            ~f=
              (p: Piece.t) =>
                switch (p) {
                | Tile(t) =>
                  [t.id]
                  @ alias(~last=false, t.id)
                  @ List.concat_map(~f=pre, t.children)
                | p => [Piece.id(p)]
                },
            sg,
          );
        let remap = (order: list(Id.t), ~fwd: bool, id: Id.t) => {
          let rec idx = (k, l) =>
            switch (l) {
            | [] => None
            | [x, ...tl] => Id.equal(x, id) ? Some(k) : idx(k + 1, tl)
            };
          switch (idx(0, order)) {
          | None => None
          | Some(k) =>
            let scan =
              fwd
                ? ListUtil.split_n(k, order) |> snd
                : ListUtil.split_n(k + 1, order) |> fst |> List.rev;
            List.find(~f=measurable(~right=!fwd), scan);
          };
        };
        let post_order = post(completed_seg);
        let pre_order = pre(completed_seg);
        rest.insertions
        |> List.filter_map(~f=(i: insertion) => {
             let mapped =
               switch (i.side) {
               | Direction.Right =>
                 remap(post_order, ~fwd=false, i.adjacent_id)
               | Direction.Left => remap(pre_order, ~fwd=true, i.adjacent_id)
               };
             Option.map(
               ~f=
                 id =>
                   {
                     ...i,
                     adjacent_id: id,
                   },
               mapped,
             );
           });
      };
      {
        completed_seg: rest.completed_seg,
        shard_records: shard_records @ rest.shard_records,
        insertions: coalesce_insertions(insertions @ rest_insertions),
      };
    } else {
      let (completed_seg, semis) = seal_slots(completed_seg);
      {
        completed_seg,
        shard_records: shard_records @ semis,
        insertions,
      };
    };
  };
}

/* Complete a segment recursively (descends into tile children).
 * Collects insertions from all levels for visualization. [line]: the
 * level of [seg]'s first line, when it starts mid-line */
and complete_segment_deep =
    (
      ~use_indent_heuristic=true,
      ~only_tile: option(Id.t)=None,
      ~follows: option(follows)=None,
      ~line: option(int)=None,
      ~cut=false,
      ~sort,
      seg: Segment.t,
    )
    : completion_result => {
  let seg = Segment.take_back(~sort, seg);
  let seg = recover_heads(~sort, seg);
  /* each child on the line of its tile, at [level]; a member list at its
     module's member level */
  let complete_children = (~level, t: Tile.t): list(completion_result) =>
    Tile.sorted_children(t)
    |> List.map(~f=((sort, child)) =>
         complete_segment_deep(
           ~use_indent_heuristic,
           ~only_tile,
           ~line=Some(MemberLines.child_level(sort, level)),
           ~sort,
           child,
         )
       );

  /* Do not complete children of tiles sitting after an open right-missing
     tile at this level: those tiles are still molded in the open tile's slot
     and will be settled to their real sort once it closes on the next pass. */
  let (_, completed) =
    List.fold_map(
      seg,
      ~init=(MemberLines.line_start(line), false),
      ~f=(((level, _) as at, open_seen), p: Piece.t) => {
        let at = MemberLines.line_step(at, p);
        switch (p) {
        | Tile(t) =>
          let next_open = open_seen || !Tile.has_end(Right, t);
          if (List.is_empty(t.children)
              || Option.is_none(only_tile)
              && open_seen) {
            ((at, next_open), (p, []));
          } else {
            let results = complete_children(~level, t);
            let children = List.map(~f=r => r.completed_seg, results);
            let kept = List.equal(Segment.ptr_eq, t.children, children);
            (
              (at, next_open),
              (
                kept
                  ? p
                  : Piece.Tile({
                      ...t,
                      children,
                    }),
                results,
              ),
            );
          };
        | Grout(_)
        | Secondary(_)
        | Projector(_) => ((at, open_seen), (p, []))
        };
      },
    );
  let (seg_with_completed_children, child_results) = List.unzip(completed);
  let child_results = List.concat(child_results);

  let top_result =
    complete_segment(
      ~use_indent_heuristic,
      ~only_tile,
      ~follows,
      ~line,
      ~cut,
      sort,
      seg_with_completed_children,
    );

  {
    ...top_result,
    insertions:
      List.concat_map(~f=r => r.insertions, child_results)
      @ top_result.insertions,
    shard_records:
      List.concat_map(~f=r => r.shard_records, child_results)
      @ top_result.shard_records,
  };
};

/* Materialization: the virtual reading, committed. ALL = the joint
   result verbatim; ONE = a single pass pinned to the given tile.
   None when the obligation could not be discharged. */
let materialize_all = (~sort: Sort.t, seg: Segment.t): Segment.t =>
  complete_segment_deep(~sort, seg).completed_seg;

let materialize_one =
    (~sort: Sort.t, seg: Segment.t, id: Id.t): option(Segment.t) => {
  let is_obligation =
    Segment.incomplete_tiles_deep(seg)
    |> List.exists(~f=(t: Tile.t) => Id.equal(t.id, id));
  if (!is_obligation) {
    None; /* not an incomplete tile here — nothing to discharge */
  } else {
    let result = complete_segment_deep(~sort, ~only_tile=Some(id), seg);
    Segment.incomplete_tiles_deep(result.completed_seg)
    |> List.exists(~f=(t: Tile.t) => Id.equal(t.id, id))
      ? None : Some(result.completed_seg);
  };
};

/* === Diff-derived insertions (display) ===
 * Chips are a PROJECTION of the landed material, never a note about
 * it: linearize the completed segment into leaves tagged
 * original/synthesized (shards by the tile's shard_record
 * present-mask, pieces by id membership in the input), and each
 * maximal synthesized run containing at least one shard becomes one
 * insertion anchored at the nearest preceding original leaf
 * (following leaf, side-Left, for leading runs). A shard anchors a
 * run only from its tile's outermost original shard — a tile
 * measures to its full visible extent. A witness-completed shard
 * anchors at its absorbed token (still visible) with typed_len.
 * Pure-grout runs are regrout debris, not insertions. */
type leaf =
  | LShard(Tile.t, int)
  | LPiece(Piece.t);

/* Keep the pieces as well as their ids. The same index that tells a
   supplied shard from an original one recovers the objects of untouched
   members inside an open item, including on a reload with the same ids. */
let originals = (original: Segment.t) => {
  let orig_ids = Stdlib.Hashtbl.create(List.length(original));
  let rec collect = (sg: Segment.t) =>
    List.iter(
      ~f=
        (p: Piece.t) => {
          Stdlib.Hashtbl.replace(orig_ids, Piece.id(p), p);
          switch (p) {
          | Tile(t) => List.iter(~f=collect, t.children)
          | Grout(_)
          | Secondary(_)
          | Projector(_) => ()
          };
        },
      sg,
    );
  collect(original);
  orig_ids;
};

let restore_pieces = (orig_ids, completed: Segment.t) => {
  let rec level = ps => Util.ListUtil.map_keep(piece, ps)
  /* Work upwards. Comparing every parent with all its descendants
     would visit the innermost changed piece once for each nested let. */
  and piece = p => {
    let old = Stdlib.Hashtbl.find_opt(orig_ids, Piece.id(p));
    switch (p, old) {
    | (_, Some(q)) when phys_equal(p, q) => q
    | (Tile(t), _) =>
      let t' = Tile.map_children(level, t);
      switch (old) {
      | Some(Tile(o) as q)
          when
            Tile.same_shape(t', o)
            && List.equal(Segment.ptr_eq, t'.children, o.children) => q
      | _ => phys_equal(t', t) ? p : Tile(t')
      };
    | (_, Some(q)) when Piece.identical(p, q) => q
    | (Grout(_) | Secondary(_) | Projector(_), _) => p
    };
  };
  level(completed);
};

let insertions_from =
    (~orig_ids, ~records: list(shard_record), completed: Segment.t)
    : list(insertion) => {
  let rec_of = (tid: Id.t) =>
    List.find(~f=(r: shard_record) => Id.equal(r.tile_id, tid), records);
  let originals_of = (t: Tile.t): list(int) =>
    Stdlib.Hashtbl.mem(orig_ids, t.id)
      ? switch (rec_of(t.id)) {
        | Some(r) => r.original_shards
        | None => t.shards
        }
      : [];
  let prefix_of = (t: Tile.t, i: int) =>
    switch (rec_of(t.id)) {
    | Some(r) =>
      List.find(
        ~f=(sp: Language.IdTagged.IdTag.shard_prefix) => sp.shard == i,
        r.prefixes,
      )
    | None => None
    };
  /* Thread the leaves to the right through each child. Appending its
     list here copies a nested leaf once for every enclosing tile. */
  let rec leaves = (sg: Segment.t, tail): list((leaf, bool)) =>
    List.fold_right(sg, ~init=tail, ~f=(p: Piece.t, tail) =>
      switch (p) {
      | Tile(t) =>
        let original = originals_of(t);
        let rec weave = (shards, children) =>
          switch (shards) {
          | [] => tail
          | [i, ...rest] =>
            let after =
              switch (children, rest) {
              | ([child, ...kids], [_, ..._]) =>
                leaves(child, weave(rest, kids))
              | _ => weave(rest, [])
              };
            [
              (LShard(t, i), List.mem(original, i, ~equal=Int.equal)),
              ...after,
            ];
          };
        weave(t.shards, t.children);
      | (Grout(_) | Secondary(_) | Projector(_)) as p => [
          (LPiece(p), Stdlib.Hashtbl.mem(orig_ids, Piece.id(p))),
          ...tail,
        ]
      }
    );
  let ls = leaves(completed, []);
  /* a leaf that can carry an anchor from the given side */
  let anchor_of = (~right: bool, (l, orig): (leaf, bool)): option(Id.t) =>
    if (!orig) {
      None;
    } else {
      switch (l) {
      | LPiece(Secondary(_))
      | LPiece(Grout(_)) => None
      | LPiece((Tile(_) | Projector(_)) as p) => Some(Piece.id(p))
      | LShard(t, i) =>
        let os = originals_of(t);
        let qualifies =
          right
            ? !List.is_empty(os) && i == List.last_exn(os)
            : !List.is_empty(os) && i == List.hd_exn(os);
        qualifies ? Some(t.id) : None;
      };
    };
  let arr = Array.of_list(ls);
  let n = Array.length(arr);
  /* whitespace and grout never anchor but never block the walk;
     original CONTENT that can't anchor (a mid-tile shard) stops it —
     better no chip than a chip on the wrong side of visible text */
  let walkable = ((l, orig): (leaf, bool)): bool =>
    switch (l) {
    | LPiece(Secondary(_))
    | LPiece(Grout(_)) => true
    | LPiece(Tile(_) | Projector(_))
    | LShard(_) => !orig
    };
  /* a run separated from its left content by a LINEBREAK lives on a
     later line: anchor on the leaf immediately before it (the
     indentation or the break itself) so line placement survives —
     spaces on the same line stay walkable */
  let anchor_left = (start: int) => {
    let immediate =
      start - 1 >= 0
        ? switch (fst(arr[start - 1])) {
          | LPiece(p) => Some(Piece.id(p))
          | LShard(_) => None
          }
        : None;
    let rec go = (j: int) =>
      j < 0
        ? None
        : (
          switch (anchor_of(~right=true, arr[j])) {
          | Some(_) as a => a
          | None =>
            switch (fst(arr[j])) {
            | LPiece(Secondary(w)) when Secondary.is_linebreak(w) => immediate
            | LPiece(Secondary(_) | Grout(_) | Tile(_) | Projector(_))
            | LShard(_) => walkable(arr[j]) ? go(j - 1) : None
            }
          }
        );
    go(start - 1);
  };
  let rec anchor_right = (j: int) =>
    j >= n
      ? None
      : (
        switch (anchor_of(~right=false, arr[j])) {
        | Some(_) as a => a
        | None => walkable(arr[j]) ? anchor_right(j + 1) : None
        }
      );
  /* runs: [start, stop) of consecutive synthesized leaves */
  let rec runs = (j: int, acc) =>
    if (j >= n) {
      List.rev(acc);
    } else if (snd(arr[j])) {
      runs(j + 1, acc);
    } else {
      let rec stop = k => k < n && !snd(arr[k]) ? stop(k + 1) : k;
      let k = stop(j);
      runs(k, [(j, k), ...acc]);
    };
  runs(0, [])
  |> List.filter_map(~f=((a, b)) => {
       let delims =
         List.init(b - a, ~f=k => a + k)
         |> List.filter_map(~f=j =>
              switch (fst(arr[j])) {
              | LShard(t, i) =>
                let trailing_hole =
                  j + 1 < b
                    ? switch (fst(arr[j + 1])) {
                      | LPiece(Grout({ shape, _ })) => Some(shape)
                      | LPiece(Secondary(_) | Tile(_) | Projector(_))
                      | LShard(_) => None
                      }
                    : None;
                Some({
                  text: Tile.token(t, i),
                  trailing_hole,
                  leading_hole:
                    j > a
                    && List.for_all(
                         ~f=
                           k =>
                             switch (fst(arr[k])) {
                             | LPiece(Grout(_)) => true
                             | LPiece(Secondary(_) | Tile(_) | Projector(_))
                             | LShard(_) => false
                             },
                         List.init(j - a, ~f=k => a + k),
                       ),
                  typed_len:
                    prefix_of(t, i)
                    |> Option.map(
                         ~f=(sp: Language.IdTagged.IdTag.shard_prefix) =>
                         sp.len
                       ),
                  of_shard: Some((t.id, i)),
                });
              | LPiece(Tile(_) | Grout(_) | Secondary(_) | Projector(_)) =>
                None
              }
            );
       if (List.is_empty(delims)) {
         None; /* pure grout: regrout debris */
       } else {
         /* witness runs anchor at the absorbed, still-visible token */
         let witness_anchor =
           List.init(b - a, ~f=k => a + k)
           |> List.find_map(~f=j =>
                switch (fst(arr[j])) {
                | LShard(t, i) =>
                  prefix_of(t, i)
                  |> Option.map(~f=(sp: Language.IdTagged.IdTag.shard_prefix) =>
                       sp.token_id
                     )
                | LPiece(Tile(_) | Grout(_) | Secondary(_) | Projector(_)) =>
                  None
                }
              );
         switch (witness_anchor, anchor_left(a), anchor_right(b)) {
         | (Some(tok), _, _) =>
           Some({
             adjacent_id: tok,
             side: Direction.Right,
             delimiters: delims,
           })
         | (_, Some(id), _) =>
           Some({
             adjacent_id: id,
             side: Direction.Right,
             delimiters: delims,
           })
         | (_, None, Some(id)) =>
           Some({
             adjacent_id: id,
             side: Direction.Left,
             delimiters: delims,
           })
         | (_, None, None) => None /* never lie about placement */
         };
       };
     });
};

let derive_insertions = (~original, ~records, completed) =>
  insertions_from(~orig_ids=originals(original), ~records, completed);

/* === Integration Points === */

/* per-item completion over ItemSpans.completion_slices. a complete item comes back
 * physically unchanged, so what is kept downstream by a piece's pointer
 * stays local to the edit. an unfinished one is completed with the items that
 * its open form reaches into (see [units_of]); one after it is re-molded (see
 * [remolded]). that it is read as what complete_segment_deep completes,
 * after any edit of a finished program, is tested (Test_CompletionLaw) */

/* each item's last completion, and what it read of the level around it: what
   followed it, and its line. keyed by sort since items are read at the
   document's root sort (Exp, or Mod for a Mod-rooted document); shared by
   all editors */
let item_cache:
  Swept.t(
    (Sort.t, Id.t),
    (Segment.t, option(follows), option(int), completion_result),
  ) =
  Swept.mk();
let items_completed: ref(int) = ref(0); /* observability for tests */
let items_by_member: ref(int) = ref(0); /* observability for tests */

/* Drop new edge grout only when the adjacent item supplies that
   operand. Completing a missing opener (e.g. the bar of a rule)
   can expose a left operand which a preceding `;` cannot supply. */
let strip_edge_grout =
    (
      ~previous: list(completion_result),
      ~trailing: bool,
      ~original: Segment.t,
      completed: Segment.t,
    )
    : Segment.t => {
  let had = p =>
    List.exists(~f=q => Id.equal(Piece.id(q), Piece.id(p)), original);
  let rec drop = (sg: Segment.t) =>
    switch (sg) {
    | [Piece.Grout(_) as p, ...tl] when !had(p) => drop(tl)
    | [Grout(_) | Tile(_) | Secondary(_) | Projector(_), ..._]
    | [] => sg
    };
  let leading =
    switch (completed, previous) {
    | ([Grout(g), ..._], [prev, ..._]) =>
      !
        Grout.fits_shape(
          g,
          Segment.shape_affix(Left, prev.completed_seg, Nib.Shape.concave()),
        )
    | _ => false
    };
  let completed = leading ? drop(completed) : completed;
  if (trailing) {
    switch (List.last(completed)) {
    | Some(Piece.Grout(_) as p) when !had(p) =>
      completed |> List.rev |> drop |> List.rev
    | Some(Piece.Grout(_) | Tile(_) | Secondary(_) | Projector(_))
    | None => completed
    };
  } else {
    completed;
  };
};

/* An open tile molds what follows into its slot. Once the slot
   ends, read those tiles again at the root sort and with the new
   boundaries. An unchanged tile can still need different grout
   (for example f(1 followed by a new member). */
let deriving_grout = (phase, item, f) =>
  switch (item) {
  | [] => f()
  | [piece, ..._] =>
    /* Shards of an incomplete tile can start separate items. */
    let shard =
      switch ((piece: Piece.t)) {
      | Tile(t) => Tile.l_shard(t)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => 0
      };
    Grout.with_derived_ids(
      ~salt=phase ++ Int.to_string(shard) ++ "/",
      Piece.id(piece),
      f,
    );
  };

let remolded =
    (
      ~shape: Nib.Shape.t=Nib.Shape.concave(),
      ~left: Nib.Shape.t=Nib.Shape.concave(),
      ~sort: Sort.t,
      ~follows: option(follows),
      item: Segment.t,
    )
    : option(Segment.t) =>
  /* Closing a preceding member with a semicolon can leave a redundant
     junction in front of a projector too. */
  if (has_content(item)) {
    Some(
      deriving_grout("remold", item, () =>
        Segment.regrout(
          (left, snd(bounds(~follows))),
          Segment.without_owed_spaces(Segment.remold(~shape, item, sort)),
        )
      ),
    );
  } else {
    None;
  };

let same_pieces = Segment.same_pieces;

/* [remolded], memoized like items (only items after an unfinished one ask).
   Cache an unchanged item as None, so even a hit on a copy with the
   same IDs returns the caller's pieces. Where remolding did change it,
   reuse what we can from the previous result for MakeTerm's member memo. */
let remold_cache:
  Swept.t(
    (Sort.t, Id.t),
    (
      Segment.t,
      Nib.Shape.t,
      Nib.Shape.t,
      option(follows),
      option(Segment.t),
    ),
  ) =
  Swept.mk();
let remolded_item =
    (
      ~shape: Nib.Shape.t,
      ~left: Nib.Shape.t,
      ~sort: Sort.t,
      ~follows: option(follows),
      item: Segment.t,
    )
    : option(Segment.t) =>
  switch (item) {
  | [] => None
  | [p, ..._] =>
    let key = (sort, Piece.id(p));
    switch (Swept.find_opt(remold_cache, key)) {
    | Some((ps, sh, lf, f, r))
        when
          same_pieces(ps, item)
          && Nib.Shape.equal(sh, shape)
          && Nib.Shape.equal(lf, left)
          && same_follows(f, follows) => r
    | last =>
      let r =
        switch (last, remolded(~shape, ~left, ~sort, ~follows, item)) {
        | (_, Some(neu)) when same_pieces(item, neu) => None
        | (Some((_, _, _, _, Some(old))), Some(neu)) =>
          Some(fst(Segment.restore_identity_dirty(old, neu)))
        | (_, r) => r
        };
      Swept.replace(remold_cache, key, (item, shape, left, follows, r));
      r;
    };
  };

/* a `}` that lost its `{`: the members it held spilled into the level,
   whose units were cut at their `;`s, so the slot holding the literal is
   in a unit before it */
let spilled_closer = (seg: Segment.t): bool =>
  List.exists(
    ~f=
      fun
      | Piece.Tile(t) =>
        !Tile.has_end(Left, t)
        && at_members(
             snd(Mold.nibs(~index=Tile.l_shard(t) - 1, Tile.mold(t))).sort,
           )
      | Grout(_)
      | Secondary(_)
      | Projector(_) => false,
    seg,
  );

/* A closer that lost its opener, elsewhere: opener_schedule puts the opener
   as far left as the level reads, over an `in` too, and over a `;` that ends
   no member, but not above a member's head, nor above a line that starts with a finished `let ... in`
   or the like. How many of the units [above] (nearest first) the opener of
   [seg]'s first such closer can reach. Erring high only completes more at
   once */
let opener_reach = (~sort, above: list(Segment.t), seg: Segment.t): int => {
  let closer =
    fun
    | Piece.Tile(t) => !Tile.has_end(Left, t)
    | Grout(_)
    | Secondary(_)
    | Projector(_) => false;
  /* does the piece after [rev] start its line? */
  let rec starts_line = (rev: Segment.t, above: list(Segment.t)) =>
    switch (rev, above) {
    | ([], []) => true
    | ([], [unit, ...above]) => starts_line(List.rev(unit), above)
    | ([Secondary(_) as p, ...rev], _) =>
      Piece.is_linebreak(p) || starts_line(rev, above)
    | ([Grout(_) | Projector(_), ...rev], _) => starts_line(rev, above)
    | ([Tile(_) as p, ..._], _) => member_head(p)
    };
  /* backward from the closer: [n] units up. [below]: a linebreak lies
     between; [semi]: a `;` does; [gap]: one lies before the next content.
     [cut]: [rev] ends its unit, and the next starts on a new line: one
     that starts mid-line would be read, alone, as starting it. [ruled]: bare
     rules lie between, whose `case` takes in the statements before them */
  let rec go = (n, ~ruled, ~below, ~semi, ~gap, ~cut, rev: Segment.t, above) =>
    switch (rev, above) {
    | ([], []) => n
    | ([], [unit, ...above]) =>
      go(n + 1, ~ruled, ~below, ~semi, ~gap, ~cut=gap, List.rev(unit), above)
    | ([Secondary(_) as p, ...rest], _) =>
      let lb = Piece.is_linebreak(p);
      go(
        n,
        ~ruled,
        ~below=below || lb,
        ~semi,
        ~gap=gap || lb,
        ~cut,
        rest,
        above,
      );
    | ([Grout(_) | Projector(_), ...rest], _) =>
      go(n, ~ruled, ~below, ~semi, ~gap=false, ~cut=false, rest, above)
    | ([Tile(t) as p, ...rest], _) =>
      let ruled = ruled || Tile.is_case_rule(t);
      let walled =
        !ruled && below && opens_statement(t) && starts_line(rest, above);
      let headed = !semi && member_head(p);
      let ended = at_members(sort) && Piece.is_semi(p);
      if (walled || headed || ended) {
        cut ? n - 1 : n;
      } else {
        let semi = semi || Piece.is_semi(p);
        go(n, ~ruled, ~below, ~semi, ~gap=false, ~cut=false, rest, above);
      };
    };
  switch (List.split_while(seg, ~f=p => !closer(p))) {
  | (_, []) => 0
  | (before, _) =>
    let rev = List.rev(before);
    go(
      0,
      ~ruled=false,
      ~below=false,
      ~semi=false,
      ~gap=false,
      ~cut=false,
      rev,
      above,
    );
  };
};

/* An unfinished form can depend on the indentation and gaps in
   earlier links of a let chain. An open slot alone only needs the
   piece on its left and the next head. */
let joined = (items: list(Segment.t)): list(Segment.t) =>
  List.group(items, ~break=(part, _) => !ends_open(part))
  |> List.concat_map(~f=parts =>
       List.exists(parts, ~f=part =>
         !List.is_empty(Segment.incomplete_tiles(part))
       )
         ? [List.concat(parts)] : parts
     );

/* does [seg] start with the grout that parts it from what is before? */
let rec starts_apart = (seg: Segment.t): bool =>
  switch (seg) {
  | [Secondary(_), ...seg] => starts_apart(seg)
  | [Grout({ shape: Concave, _ }), ..._] => true
  | [Grout({ shape: Convex, _ }) | Tile(_) | Projector(_), ..._]
  | [] => false
  };

/* a hole is content: the operand of what is before it */
let is_content = (p: Piece.t): bool =>
  switch (p) {
  | Secondary(_)
  | Grout({ shape: Concave, _ }) => false
  | Grout({ shape: Convex, _ })
  | Tile(_)
  | Projector(_) => true
  };

/* A level's items as the units they are completed in, each as completing the
   whole level reads it. No unit is tried first and then again with more of the
   level, so completing them all costs no more than completing the whole.

   What completion reads of a level is a part of it
   (MemberLines.partition_segment), and only an unfinished form ends one. So
   where a form is completed can depend on all of its part, which goes to the
   next line that is not indented deeper, and on nothing beyond but whether
   anything follows. The units a part reaches, from the first with something to
   complete on, are therefore completed together, and at a member level a unit
   ends where its part ends a member. Bare rules take the whole of their level
   into the `case` they get, unless they follow one that only lacks its `end` */
let units_of =
    (~line: option(int), ~sort: Sort.t, items: list(Segment.t))
    : list(Segment.t) => {
  let level = List.concat(items);
  let items = at_members(sort) ? joined(items) : items;
  if (List.is_empty(Segment.incomplete_tiles(level))
      && !has_bare_rule(~sort, level)) {
    items;
  } else if (!phys_equal(Segment.take_back(~sort, level), level)) {
    [
      /* A later shard can reclaim a delimiter in an earlier item.
         Complete them together so the repair can reach that far. */
      level,
    ];
  } else {
    /* An expression awaiting "in" may span the cut. Recover its member
       form before partitioning, just as complete_segment_deep does. */
    let recovered = recover_heads(~sort, level);
    let items =
      phys_equal(recovered, level)
        ? items : joined(ItemSpans.completion_slices(recovered));
    let level = recovered;
    let parts = partition_segment(~line, level);
    let member_ends = member_ends(~line, ~sort, ~follows=None, level, parts);
    /* each part from [lo] to [hi], and where it ends a member what follows */
    let (_, parts) =
      List.fold_map(
        List.zip_exn(parts, member_ends),
        ~init=0,
        ~f=(lo, ((seg, _), next)) => {
          let hi = lo + List.length(seg);
          (hi, (seg, lo, hi, next));
        },
      );
    /* an item cut where a member ends in it */
    let rec cut = (lo, item: Segment.t, ends) =>
      switch (ends) {
      | [at, ...ends] when at <= lo => cut(lo, item, ends)
      | [at, ...ends] when at < lo + List.length(item) =>
        let (unit, item) = ListUtil.split_n(at - lo, item);
        [unit, ...cut(at, item, ends)];
      | _ => [item]
      };
    let member_ends =
      List.filter_map(parts, ~f=((_, _, hi, next)) =>
        Option.map(next, ~f=_ => hi)
      );
    let (_, units) =
      List.fold_map(items, ~init=0, ~f=(lo, item) =>
        (lo + List.length(item), cut(lo, item, member_ends))
      );
    let units = List.concat(units);
    let us = Array.of_list(units);
    let n = Array.length(us);
    let ends = Array.create(~len=n, 0);
    let _: int =
      Array.foldi(
        us,
        ~init=0,
        ~f=(i, at, seg) => {
          ends[i] = at + List.length(seg);
          ends[i];
        },
      );
    /* [glued[i]]: unit i is completed with the one before it */
    let glued = Array.create(~len=n, false);
    let glue = (a, b) =>
      for (k in a + 1 to b) {
        glued[k] = true;
      };
    /* a closer without its opener completes with the units the opener can go
       before: a spilled one's with the level up to it */
    let _: list(Segment.t) =
      List.foldi(
        units,
        ~init=[],
        ~f=(i, above, seg) => {
          glue(
            spilled_closer(seg) ? 0 : i - opener_reach(~sort, above, seg),
            i,
          );
          [seg, ...above];
        },
      );
    /* A rule in [seg] has no open `case` before it, or an open `case` before
       it closes early at a witness token, leaving a rule behind. */
    let bare_rule = (seg: Segment.t) => {
      let rec go = (pos, ps: Segment.t) =>
        switch (ps) {
        | [Tile(t), ..._]
            when
              Tile.is_case(t)
              && Tile.has_end(Left, t)
              && !Tile.is_complete(t) =>
          switch (find_trailing_site(~sort, seg, ~cursor=pos + 1, t, 1)) {
          | Some(TrailWitness(w)) =>
            has_bare_rule(~sort, List.drop(seg, w + 1))
          | Some(TrailJunction(_))
          | None => false
          }
        | [p, ...rest] => has_bare_rule(~sort, [p]) || go(pos + 1, rest)
        | [] => false
        };
      go(0, seg);
    };
    let damaged = (seg: Segment.t) =>
      has_bare_rule(~sort, seg)
      || !List.is_empty(Segment.incomplete_tiles(seg));
    /* A blank line can end a part between its two breaks, and trailing
       spaces or comments after `in`/`;` can start the next slice while
       still belonging to the open form's partition. A unit with only a
       hole also goes with what came before. */
    let reached = (hi, j) => {
      let start = ends[j] - List.length(us[j]);
      !has_content(us[j])
      || List.existsi(us[j], ~f=(k, p) =>
           start + k < hi && (is_content(p) || Piece.is_secondary(p))
         );
    };
    /* can [seg], here after an open form, go on with what is before it once
       that is closed, as `(x)` does as an argument, a tuple label `x =`
       whose Label/Exp sort depends on the preceding shape, a headless
       member whose restored keyword becomes a member head, or a hole? */
    let goes_on = (seg: Segment.t) =>
      at_members(sort)
      && List.exists(Segment.incomplete_tiles(seg), ~f=(t: Tile.t) =>
           Tile.l_shard(t) > 0
           && (is_member_head(Piece.Tile(t)) || Tile.is_definition_form(t))
         )
      || (
        switch (Segment.next_content(~skip=Segment.skip_secondary, seg, 0)) {
        | Some((k, Tile(t))) =>
          Sort.equal(t.sort, Label)
          || (
            switch (
              Segment.next_content(
                ~skip=Segment.skip_secondary_and_grout,
                seg,
                k + 1,
              )
            ) {
            | Some((_, Tile(next))) => Tile.has_label_of(next, TupleLabeled)
            | Some((_, Grout(_) | Secondary(_) | Projector(_)))
            | None => false
            }
          )
          || Form.remold_candidates(Tile.label(t), sort)
          |> List.exists(~f=((form, sort)) =>
               switch (
                 Tile.shapes({
                   ...t,
                   form,
                   sort,
                 })
               ) {
               | (Concave(_), _) => true
               | (Convex, _) => false
               }
             )
        | Some((_, Grout({ shape: Convex, _ }))) => true
        | Some((
            _,
            Grout({ shape: Concave, _ }) | Secondary(_) | Projector(_),
          ))
        | None => false
        }
      );
    let level = Array.of_list(level);
    /* the part from [lo] to [hi], extended across any following partitions
       that a later pass can merge into it: either [goes_on] (the next
       partition can attach once a form closes), or a blank line with two
       open forms (the closer lands between the two breaks and the outer
       open form then absorbs deeper/continuing lines below). */
    let reach = (lo, hi, rest) => {
      let part = Array.to_list(Array.sub(level, ~pos=lo, ~len=hi - lo));
      let open_in_part = Segment.incomplete_tiles(part);
      let has_outer =
        switch (open_in_part) {
        | [_, _, ..._] => true
        | []
        | [_] => false
        };
      let rec after_blank = (first_indent, hi, rest) =>
        switch (rest) {
        | [(seg, _, hi', _), ...rest] =>
          switch (MemberLines.lead(seg)) {
          | Some(next)
              when
                next.indent > first_indent
                || MemberLines.continues(next.head)
                || goes_on(seg) =>
            after_blank(first_indent, hi', rest)
          | Some(_)
          | None => hi
          }
        | [] => hi
        };
      let rec go = (hi, rest) =>
        switch (rest) {
        | [(seg, _, hi', _), ...rest] when has_outer && goes_on(seg) =>
          go(hi', rest)
        | [(seg, _, hi', _), ...rest]
            when
              hi < Array.length(level)
              && Piece.is_linebreak(level[hi])
              && Piece.is_linebreak(level[hi - 1]) =>
          switch (open_in_part, MemberLines.lead(seg)) {
          | ([first, _, ..._], Some(next)) =>
            let at =
              Array.findi(level, ~f=(_, p) =>
                Id.equal(Piece.id(p), first.id)
              )
              |> Option.value_map(~default=0, ~f=fst);
            let first_indent = MemberLines.level_at(~line, level, at);
            next.indent > first_indent || MemberLines.continues(next.head)
              ? after_blank(first_indent, hi', rest) : hi;
          | ([], _)
          | ([_], _)
          | ([_, _, ..._], None) => hi
          }
        | [_, ..._]
        | [] => hi
        };
      go(hi, rest);
    };
    let rec glue_parts = (i, parts) =>
      switch (parts) {
      | [] => ()
      | [(seg, lo, hi, next), ...rest] =>
        let hi = Option.is_none(next) ? reach(lo, hi, rest) : hi;
        /* the units that the part reaches into: i to j */
        let rec first = i => i < n && ends[i] <= lo ? first(i + 1) : i;
        let i = first(i);
        let rec last = j =>
          j + 1 < n && reached(hi, j + 1) ? last(j + 1) : j;
        let j = last(i);
        let rec from = a => a < j && !damaged(us[a]) ? from(a + 1) : a;
        /* A layout break may fall inside unit i. An opener on its
           previous line does not reach this part or its later units. */
        let needs_completion = damaged(seg);
        if (needs_completion) {
          glue(from(i), j);
        };
        if (bare_rule(seg)) {
          glue(0, n - 1);
        };
        if (j
            + 1 < n
            && needs_completion
            && (
              switch (next) {
              /* an `in` added at a member's end takes the next line as its
                 body, unless that starts a member (seal) */
              | Some(next) =>
                takes_in_body(~next, seg, Segment.incomplete_tiles(seg))
              | None => goes_on(us[j + 1])
              }
            )) {
          glue(j, j + 1);
        };
        glue_parts(i, rest);
      };
    glue_parts(0, parts);
    List.groupi(units, ~break=(i, _, _) => !glued[i])
    |> List.map(~f=List.concat);
  };
};

let rec complete_item_uncached =
        (~line=None, ~sort, ~follows=None, item: Segment.t): completion_result =>
  if (!needs_completion(~sort, ~follows, item)) {
    {
      completed_seg: item,
      shard_records: [],
      insertions: [],
    };
  } else {
    let incomplete = Segment.incomplete_tiles_deep(item);
    switch (complete_members(~line, ~sort, ~follows, incomplete, item)) {
    | Some(r) => r
    | None =>
      incr(items_completed);
      /* Only materializing a completion redeems spaces a hole owes.
         Clear them on the open item alone, after the cache lookup. */
      let result =
        deriving_grout("complete", item, () =>
          complete_segment_deep(
            ~line,
            ~cut=true,
            ~sort,
            ~follows,
            Segment.without_owed_spaces(item),
          )
        );
      let orig_ids = originals(item);
      {
        ...result,
        completed_seg: restore_pieces(orig_ids, result.completed_seg),
        insertions:
          insertions_from(
            ~orig_ids,
            ~records=result.shard_records,
            result.completed_seg,
          ),
      };
    };
  }

/* [line]: the level of [item]'s first line, when it starts mid-line */
and complete_item =
    (~line=None, ~sort, ~follows=None, item: Segment.t): completion_result =>
  switch (item) {
  | [] => complete_item_uncached(~line, ~sort, ~follows, item)
  | [p, ..._] =>
    let key = (sort, Piece.id(p));
    switch (Swept.find_opt(item_cache, key)) {
    | Some((ps, f, l, r))
        when
          Segment.ptr_eq(ps, item)
          && same_follows(f, follows)
          && Option.equal(Int.equal, l, line) => r
    /* A copy loaded under the same IDs owns its pieces, including the
       untouched members inside a module with an unfinished sibling. */
    | Some((ps, f, l, r))
        when
          same_pieces(ps, item)
          && same_follows(f, follows)
          && Option.equal(Int.equal, l, line) => {
        ...r,
        completed_seg:
          phys_equal(r.completed_seg, ps)
            ? item : restore_pieces(originals(item), r.completed_seg),
      }
    | _ =>
      let r = complete_item_uncached(~line, ~sort, ~follows, item);
      Swept.replace(item_cache, key, (item, follows, line, r));
      r;
    };
  }

/* a module literal item whose members alone are incomplete: completed
   member by member, as items are, so complete members keep their pieces,
   and the item rebuilt around them. None (an incomplete shell, a missing `}`):
   complete it whole */
and complete_members =
    (~line, ~sort, ~follows, incomplete: list(Tile.t), item: Segment.t)
    : option(completion_result) =>
  switch (ItemSpans.module_item(~root=sort, ~line, item)) {
  | Some((members, put, line))
      when
        List.length(
          List.concat_map(~f=Segment.incomplete_tiles_deep, members),
        )
        == List.length(incomplete)
        /* nor is anything else open, as a slot of its signature */
        && !needs_completion(~sort, ~follows, put([])) =>
    incr(items_by_member);
    let results = complete_slices(~line, ~sort=Sort.Mod, members);
    Some({
      completed_seg: put(List.concat_map(~f=r => r.completed_seg, results)),
      shard_records: List.concat_map(~f=r => r.shard_records, results),
      insertions: List.concat_map(~f=r => r.insertions, results),
    });
  | Some(_)
  | None => None
  }

/* [item] after an unfinished form, which molded it into its slot. Completion
   of the whole re-molds the level once its tiles are complete, and only then
   ends the members whose slots are left open: an operator before a member may
   first be read as one there */
and complete_opened =
    (~shape, ~left, ~line, ~sort, ~follows, item: Segment.t)
    : completion_result => {
  let remolded = remolded_item(~shape, ~left, ~sort, ~follows, item);
  let r =
    Option.value(remolded, ~default=item)
    |> complete_item(~line, ~sort, ~follows);
  switch (remolded) {
  | None => r
  | Some(_) =>
    let orig_ids = originals(item);
    {
      ...r,
      completed_seg: restore_pieces(orig_ids, r.completed_seg),
      insertions:
        insertions_from(~orig_ids, ~records=r.shard_records, r.completed_seg),
    };
  };
}

/* a level's slices completed one by one, each with what follows it. New grout
   at a slice's end is one too many where the next slice starts with its own.
   [opened]: an earlier block had an unfinished form at this level, which can
   give what follows another sort. [line]: the level of the level's first line,
   when it starts mid-line */
and complete_slices =
    (~line=None, ~sort, items: list(Segment.t)): list(completion_result) => {
  let shape_after = (shape: Nib.Shape.t, seg: Segment.t): Nib.Shape.t =>
    List.fold_left(seg, ~init=shape, ~f=(s, p: Piece.t) =>
      switch (p) {
      | Tile(t) => snd(Tile.shapes(t))
      | Projector(pr) => snd(ProjectorCore.shapes(pr))
      | Secondary(_)
      | Grout(_) => s
      }
    );
  let rec go =
          (
            ~opened: bool,
            ~shape: Nib.Shape.t,
            ~left: Nib.Shape.t,
            ~line: option(int),
            acc,
            units: list(Segment.t),
          )
          : list(completion_result) =>
    switch (units) {
    | [] => List.rev(acc)
    | [seg, ...rest] =>
      let follows = List.find_map(rest, ~f=MemberLines.lead);
      let r =
        opened
          ? complete_opened(~shape, ~left, ~line, ~sort, ~follows, seg)
          : complete_item(~line, ~sort, ~follows, seg);
      let completed_seg =
        strip_edge_grout(
          ~previous=acc,
          ~trailing=List.exists(List.take(rest, 1), ~f=starts_apart),
          ~original=seg,
          r.completed_seg,
        );
      let insertions =
        !phys_equal(completed_seg, r.completed_seg)
        && !List.is_empty(r.insertions)
          ? insertions_from(
              ~orig_ids=originals(seg),
              ~records=r.shard_records,
              completed_seg,
            )
          : r.insertions;
      go(
        ~opened=opened || !List.is_empty(Segment.incomplete_tiles(seg)),
        ~shape=shape_after(shape, completed_seg),
        ~left=Segment.shape_affix(Left, completed_seg, left),
        ~line=MemberLines.line_after(~line, seg),
        [
          {
            ...r,
            completed_seg,
            insertions,
          },
          ...acc,
        ],
        rest,
      );
    };
  go(
    ~opened=false,
    ~shape=Nib.Shape.concave(),
    ~left=Nib.Shape.concave(),
    ~line,
    [],
    units_of(~line, ~sort, items),
  );
};

let complete_items = (~sort, seg: Segment.t): completion_result => {
  Swept.next_pass(item_cache);
  Swept.next_pass(remold_cache);
  let results = complete_slices(~sort, ItemSpans.completion_slices(seg));
  {
    completed_seg: List.concat_map(~f=r => r.completed_seg, results),
    shard_records: List.concat_map(~f=r => r.shard_records, results),
    insertions: List.concat_map(~f=r => r.insertions, results),
  };
};

/* Rendered per frame by every completion-aware decoration (quiver
   chips, arm curtailing) and by tab dispatch, and what semantics reads: per
   item, so one edit recompletes one item. Kept as the parse is, since on a
   page of several editors each asks in turn, and again at every draw.
   [root]: the editor's, at which semantics reads the program too, so the
   chips show the `;`s semantics synthesizes */
let for_editor: (~root: Sort.t, Segment.t) => completion_result = {
  let completed =
    ProgramMemo.by_size(((root, seg)) => complete_items(~sort=root, seg));
  (~root, seg) => completed((Segment.root_sort(root), seg));
};

let clear_items = () => {
  Swept.clear(item_cache);
  Swept.clear(remold_cache);
};
