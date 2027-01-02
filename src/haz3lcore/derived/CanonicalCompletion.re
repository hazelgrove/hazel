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
 * 1. PARTITION by layout. A blank line can separate case arms or
 *    indented members of an open body. Otherwise it splits. A line indented
 *    at-or-left-of the partition's first incomplete tile starts a new
 *    partition:  `let x = 1 ⏎ f(3)` — `in` completes on line one and
 *    f(3) is the let's BODY, not its definition. While a closer
 *    lacks an opener, a completed pair can also mark that indent.
 *    Continuation
 *    exceptions (none can occur in healthy code): a naked rule line
 *    (`| p => 2` under a broken case), a line starting concave-left
 *    (`+ 2` needs a left operand), a bare token prefixing a delimiter
 *    the partition still expects (`en` under a case missing `end`).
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
 *   `let` deleted restores at `b`), the sort after a closer, and
 *   unmatched-opener crossing.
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
 * take a regrout-only fast path. Zipper-facing queries (chip/tab)
 * live in CompletionQuery; insertion-record derivation for the
 * display sits at the bottom of this file. */

open Util;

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
  /* (piece id, delimiter index). For a tile this locates the shard
     whose trailing hole the driver verifies. A comment owns its own
     second delimiter and has no hole. */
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
 * unfittable tile, or None. When looking for a delimiter,
 * the first operator that would end the form is also a boundary. */
let scan_frontier =
    (
      ~delimiter=?,
      ~pattern_tail=false,
      ~start: Sort.t,
      pieces: list(Piece.t),
    )
    : option(int) => {
  let rec go = (j, sorts: list(Sort.t), ps) =>
    switch (ps) {
    | [] => None
    | [pc, ...rest] =>
      switch ((pc: Piece.t)) {
      | Secondary(_)
      | Grout(_)
      | Projector(_) => go(j + 1, sorts, rest)
      /* A delimiter must come before an operator that would
         supply it, even when the operator itself has no mold. */
      | Tile(t)
          when
            Option.exists(delimiter, ~f=delimiter =>
              Option.exists(
                Tile.single_token(t),
                ~f=Token.operator_extends(~delimiter),
              )
            ) =>
        Some(j)
      | Tile(t) =>
        switch (Form.base_molds(Tile.label(t))) {
        | [] => go(j + 1, sorts, rest) /* no evidence: don't clip */
        | molds =>
          let fitting =
            molds
            |> List.filter(~f=(m: Mold.t) =>
                 List.exists(~f=sr => sort_fits(m.out, sr), sorts)
               );
          /* A comma can continue the type OR return to the surrounding
             pattern. Either reading suffices, even before a literal. */
          if (pattern_tail
              && List.exists(molds, ~f=(m: Mold.t) =>
                   Sort.equal(m.out, Pat) && Mold.is_infix_op(m)
                 )) {
            None;
          } else if (List.is_empty(fitting)) {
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

/* Does the span hold anything the user wrote? A projector counts: it is
 * an operand standing in for its syntax, as in operand_to_left below. */
let has_content: Segment.t => bool = List.exists(~f=Piece.is_content);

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
      Token.length(tok) < Token.length(shard_text)
      && String.equal(
           String.sub(shard_text, ~pos=0, ~len=Token.length(tok)),
           tok,
         )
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

/* An added delimiter can hold a form together. When the only
   forms with partners here are brackets, their partners cannot
   change. Read the words around them at the new sort. */
let has_completed = (completed, seg) => {
  let contains = f =>
    Segment.exists_deep(
      seg,
      ~f=
        fun
        | Piece.Tile(t) => f(t)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => false,
    );
  !Id.Set.is_empty(completed)
  && contains(t => Id.Set.mem(completed, t.id))
  && contains(t =>
       Tile.is_multidelimiter(t)
       && !Token.is_opening_bracket(Tile.token(t, 0))
     );
};

let open_bracket = (t: Tile.t) =>
  !Tile.has_end(Right, t) && Token.is_opening_bracket(Tile.token(t, 0));

/* Would the brackets that change sort across this split still read
   the way completion uses them? In a type the `let` of `type{let`
   no longer opens a definition. In a module the `let` of
   `module:a{let x == b = 1}` would take the first half of the `==`.
   The delimiter can go after the brackets instead. */
let keeps_forms =
    (~completed, ~around=[], outer: Tile.t, shard, seg: Segment.t, sort) => {
  let spare_in =
    lazy(
      List.exists(
        around,
        ~f=
          fun
          | Piece.Tile(t) => Tile.has_label(t, ["in"])
          | Grout(_)
          | Secondary(_)
          | Projector(_) => false,
      )
    );
  let takes_in = before => Option.is_some(Segment.take_in(before));
  let finishes =
    Tile.has_end(Right, outer) || shard == Tile.arity(outer) - 1;
  /* complete_middle_shards settles a moved expression before the
     general pass that protects the owners of added delimiters. */
  let reads_again = shard < Tile.r_shard(outer) && Sort.equal(sort, Exp);
  let rec check =
          (
            ~inside: Form.Expansion.place,
            owner,
            place: Form.Expansion.place,
            before,
            seg: Segment.t,
          ) =>
    switch (seg) {
    /* While the closer is still an offer, an inner definition
       can take the outer `in` only if another one can replace it.
       Otherwise typing just the split leaves the outer form intact. */
    | [] =>
      !(
        Tile.ends_with_in(outer)
        && Id.Set.mem(completed, owner)
        && takes_in(before)
        && Lazy.force(spare_in)
      )
    | [Tile(t) as piece, ...rest] =>
      let place = Segment.at_item(place, before);
      /* module_items will read an unfinished definition at its
         item sort after a semicolon, before adding its last shard. */
      (
        Segment.opens_as_typed(place, t)
        || Tile.is_definition_form(t)
        && !Tile.has_end(Right, t)
        && (Sort.equal(place.local, Mod) || Sort.equal(place.local, Sig))
      )
      /* With an outer delimiter still missing, a newly opened form
         gets its own offer before an operator. Otherwise one Tab can
         already finish the text, taking the operator for its end. */
      && !(
           Tile.is_multidelimiter(t)
           && Segment.is_cut_at(~following=finishes ? rest : [], place, t)
         )
      && !(Tile.has_label(t, ["in"]) && takes_in(before))
      && List.for_alli(
           t.children,
           ~f=(i, child) => {
             let child_place =
               Segment.place_inside(
                 ~in_case=place.in_case,
                 t,
                 List.nth_exn(t.shards, i),
               );
             check(~inside=child_place, t.id, child_place, [], child);
           },
         )
      && check(
           ~inside,
           owner,
           /* Completion closes an unfinished pattern before the next
              item, as in {let[1;type}. */
           Tile.is_semi(t)
           && (
             Sort.equal(inside.local, Mod) || Sort.equal(inside.local, Sig)
           )
             ? inside : Segment.after_form(place, t),
           [piece, ...before],
           rest,
         );
    | [piece, ...rest] =>
      check(~inside, owner, place, [piece, ...before], rest)
    };
  let rec fits = (before: Segment.t, after: Segment.t) =>
    switch (before, after) {
    | ([Tile(t), ...rest], [Tile(u), ...tail])
        when !Sort.equal(t.sort, u.sort) =>
      let moves = (i, child) => {
        let inside =
          Segment.place_inside(
            ~in_case=lazy(false),
            u,
            List.nth_exn(t.shards, i),
          );
        let moved =
          Segment.settle(
            ~was=[],
            ~keep_tokens=seg => !reads_again && has_completed(completed, seg),
            child,
            inside.local,
          );
        /* An offered brace cannot give back the equals sign just
           accepted inside it. A written brace can already enclose
           a signature, as in type T {let x=1} in 1. */
        !(
          (!finishes || Id.Set.mem(completed, t.id))
          && Sort.equal(inside.local, Sig)
          && List.exists(
               child,
               ~f=
                 fun
                 | Piece.Tile(
                     { form: Compound(ModLet | ModuleMod | ModType), _ } as item,
                   ) =>
                   Tile.is_complete(item)
                 /* Only completed module definitions own a final '=' that a signature releases. */
                 | _ => false,
             )
        )
        && TokenRuns.keeps_tokens(moved)
        && check(~inside, t.id, inside, [], moved);
      };
      /* Until a bracket gets its closer the tokens to its right are
         still its peers. They can become its child on a split. */
      open_bracket(t)
        ? moves(0, rest)
        : List.for_alli(t.children, ~f=moves) && fits(rest, tail);
    | ([_, ...rest], [_, ...tail]) => fits(rest, tail)
    | _ => true
    };
  !
    List.exists(
      seg,
      ~f=
        fun
        | Piece.Tile(t) => open_bracket(t) || !List.is_empty(t.children)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => false,
    )
  || fits(seg, Segment.remold(seg, sort));
};

/* A whole span can inhabit a slot if the frontier scan never fires */
let span_fits_sort = (~pattern_tail=false, ps: Segment.t, s: Sort.t): bool =>
  Option.is_none(scan_frontier(~pattern_tail, ~start=s, ps));

/* Only non-Exp slots clip: nearly every label has an Exp mold, so an
 * Exp frontier is vacuous. Rul defers to the case-wrap machinery. */
let clippable_sort = (s: Sort.t): bool =>
  switch (s) {
  | Pat
  | TPat
  | Hyp
  | MPat
  | Typ => true
  | Exp
  | Rul
  | Mod
  | Sig
  | Label
  | Drv(_)
  | Any => false
  };

/* === Junction drop (middle shards) ===
 * When exactly one interior shard is missing and the displaced child
 * contains exactly ONE sort-legal concave-grout junction, the child
 * splits there: `let x 1 in x` -> `let x = 1 in x` (the junction marks
 * where the deleted delimiter sat, its operands left juxtaposed).
 * Multiple legal junctions mean the deletion site is ambiguous
 * (`let x y 1 in`) — fall back to the stable everything-left
 * completion rather than guess. */
type middle_plan =
  option(
    (
      int,
      Segment.t,
      Segment.t,
      option(Language.IdTagged.IdTag.shard_prefix),
    ),
  );

let middle_split_plan = (~completed, ~around, t: Tile.t): middle_plan => {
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
        && keeps_forms(~completed, ~around, t, m, right, r_nib.sort)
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
let complete_middle_shards = (~plan, ~reserve_id, t: Tile.t): Tile.t => {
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
    let slot_id = ref(t.id);
    let children =
      List.init(
        hi - lo,
        ~f=j => {
          let slot_lo = lo + j;
          switch (plan) {
          | Some((m, left, _, _)) when slot_lo == m - 1 => left
          /* Read a moved expression in its new slot, as inserting the missing
             delimiter does. In `let:B {let=}in` the braces now hold module
             definitions, so even what the inner `let` opens changes. In a
             type, keep the signature items of `type T { let x; let y } in 1`. */
          | Some((m, _, right, _)) when slot_lo == m =>
            let sort = Mold.child_sort(Tile.mold(t), m);
            Sort.equal(sort, Exp)
              ? Segment.settle(~was=[], right, sort)
              : Segment.remold(right, sort);
          | _ =>
            switch (index_in_shards(slot_lo)) {
            | Some(k) when k < List.length(t.children) =>
              List.nth_exn(t.children, k)
            | _ =>
              slot_id := reserve_id(Id.next(slot_id^));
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

let has_members = sort => Sort.equal(sort, Mod) || Sort.equal(sort, Sig);

/* After erasing the operand and separator before a member its header
   can already have its final form. It cannot be the missing operand. */
let written_member = (sort, p: Piece.t) =>
  switch (sort, p) {
  | (Sort.Sig, _) => Segment.starts_declaration(p)
  | (
      Mod,
      Tile(
        { sort: Mod, form: Compound(ModLet | ModType | ModuleMod), _ } as t,
      ),
    ) =>
    Tile.is_complete(t)
  | _ => false
  };

/* A member's definition sits beside its header in the same segment.
   Neither the header nor a member separator can become part of the
   expression or type an inserted opener would enclose. */
let member_boundary = (p: Piece.t) =>
  switch (p) {
  | Tile(t) when has_members(t.sort) =>
    Tile.is_semi(t) || written_member(t.sort, p)
  | _ => false
  };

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
      ~sort,
      subseg: Segment.t,
      ~only: option(Id.t)=None,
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
      switch (Segment.skel(subseg)) {
      | exception _ => 0
      | skel =>
        /* Before regrouting, a closer can have a stray operand hole on
           its right, as when showing a suggested ) in an empty editor.
           Only a span to the left is evidence for where its opener goes. */
        opener_insertion_index(skel, idx)
        |> Option.filter(~f=start => start < idx)
        |> Option.value(~default=0)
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
    /* Line walls: an opener must not hoist above a line starting
       with a complete prefix-form tile (statement-shaped: convex-
       left, concave-right, multi-shard). Applies only across a
       linebreak, so inline wrapping keeps its maximal reading. The
       right side of a member starts as a fresh line, just as the
       definition in a let-in starts its own child segment. */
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
            let wall =
              after_lb
              && Tile.arity(t) > 1
              && Tile.is_complete(t)
              && (
                switch (Tile.nibs(t)) {
                | ({ shape: Nib.Shape.Convex, _ }, { shape: Concave(_), _ }) =>
                  true
                | _ => false
                }
              );
            go(i + 1, rest, member_boundary(p), wall ? [i, ...acc] : acc);
          }
        };
      go(0, subseg, true, []);
    };
    /* The first content from j on, or idx */
    let rec skip_space = (idx, j) =>
      j < idx
        ? switch (pieces[j]) {
          | Secondary(_) => skip_space(idx, j + 1)
          | Grout(_)
          | Tile(_)
          | Projector(_) => j
          }
        : j;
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
        skip_space(idx, List.fold_left(~f=max, ~init=at, walls) + 1)
      };
    /* A definition in a module ends at its first `=`, also that of an
       `==`. So a brace may not come to stand before `let x == y = 1 in x`,
       which would be read otherwise than it was typed: the brace opens
       after the `in`. */
    let clamp_definitions = (t: Tile.t, at, idx) => {
      let inside =
        Segment.place_inside(~in_case=lazy(false), t, Tile.l_shard(t) - 1);
      let rec go = (at, place: Form.Expansion.place, j) =>
        if (j >= idx) {
          at;
        } else {
          switch (pieces[j]) {
          | Tile(t)
              when
                Segment.is_cut_at(place, t)
                || !has_members(inside.parent)
                && member_boundary(pieces[j]) =>
            let next = skip_space(idx, j + 1);
            /* Around nothing, the two braces stay as far apart as the
               `in` is from the closing one. */
            let at =
              next < idx && Piece.is_grout(pieces[next]) ? j + 1 : next;
            go(at, inside, at);
          | Tile(t) when Tile.is_semi(t) => go(at, inside, j + 1)
          | Tile(t) =>
            let local = Segment.next_sort(place.local, t);
            go(
              at,
              {
                ...place,
                local,
              },
              j + 1,
            );
          | Secondary(_)
          | Grout(_)
          | Projector(_) => go(at, place, j + 1)
          };
        };
      go(at, inside, at);
    };
    /* The frontier only grows, so a rejected tile rules out every
       start up to that tile. Restart beyond it to visit each stretch
       once, even when several annotations precede the closer. */
    let earliest_start = (start, at, idx) => {
      let rec fit = (j, span) =>
        switch (scan_frontier(~start, span)) {
        | None => j
        | Some(k) => fit(j + k + 1, List.drop(span, k + 1))
        };
      at >= idx ? at : fit(at, List.take(List.drop(subseg, at), idx - at));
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
      switch (head_l.shape) {
      | Concave(_) => at
      | Convex =>
        if (clippable_sort(slot_r.sort)) {
          let j = earliest_start(slot_r.sort, at, idx);
          j == at ? at : skip_space(idx, j);
        } else {
          at;
        }
      };
    };
    /* A fold or an operand hole has no mold. Use the same local
       sort as the definition scan, starting at this segment's sort. */
    let local_sorts =
      lazy(
        List.folding_map(subseg, ~init=sort, ~f=(local, piece) =>
          switch (piece) {
          | Piece.Tile(t) => (Segment.next_sort(local, t), local)
          | Secondary(_)
          | Grout(_)
          | Projector(_) => (local, local)
          }
        )
        |> Array.of_list
      );
    let start_sort = j =>
      switch (pieces[j]) {
      /* A label names a field. The opener wraps the whole field,
         whose sort comes from the surrounding tuple. */
      | Tile({ sort: Label, _ })
      | Projector(_)
      | Grout({ shape: Convex, _ }) => Some(Lazy.force(local_sorts)[j])
      | Tile(o) => Some(Tile.mold(o).out)
      | Secondary(_)
      | Grout({ shape: Concave, _ }) => None
      };
    /* A closer ends the sort changes inside its brackets. Restart the
       frontier at the wrapped operand's sort: in `x : Int) -> Int`,
       the arrow continues a type but cannot continue a pattern.
       Try each sort once, keeping the maximal span if none fits. */
    let clamp_continuation = (t: Tile.t, at, idx) =>
      switch (snd(Tile.shapes(t))) {
      | Concave(_) => at
      | Convex =>
        let first = skip_space(idx, at);
        let after = lazy(List.drop(subseg, idx + 1));
        /* A type cannot wrap a later pattern ascription. */
        let earliest_type = lazy(earliest_start(Typ, first, idx));
        let rec fit = (j, rejected) =>
          if (j >= idx) {
            at;
          } else {
            switch (start_sort(j)) {
            | Some(s) when j == first || !operand_to_left(pieces, j) =>
              /* In a pattern the receiver of a qualified constructor
                 is an expression. The brackets enclose the whole
                 pattern, so its continuation must still fit Pat. */
              let s =
                Sort.equal(sort, Pat) && Sort.equal(s, Exp) ? Sort.Pat : s;
              let pattern_tail =
                Sort.equal(s, Typ)
                && List.mem(rejected, Sort.Pat, ~equal=Sort.equal);
              if (pattern_tail && j < Lazy.force(earliest_type)) {
                fit(Lazy.force(earliest_type), rejected);
              } else if (List.mem(rejected, s, ~equal=Sort.equal)) {
                fit(j + 1, rejected);
              } else if (!clippable_sort(s)
                         || span_fits_sort(
                              ~pattern_tail,
                              Lazy.force(after),
                              s,
                            )) {
                j == first ? at : j;
              } else {
                fit(j + 1, [s, ...rejected]);
              };
            | None
            | Some(_) => j == first ? at : fit(j + 1, rejected)
            };
          };
        fit(first, []);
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
            | Some(Piece.Grout({ id, shape: Concave, _ })) => Some(id)
            | _ => None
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
                clamp_definitions(
                  t,
                  clamp_sort(
                    t,
                    clamp(
                      clamp_lines(clamp_walls(t, at_of(idx), idx), idx),
                      idx,
                    ),
                    idx,
                  ),
                  idx,
                );
              let at = clamp_continuation(t, at, idx);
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
      subseg: Segment.t,
      ~only: option(Id.t)=None,
      incomplete: list(Tile.t),
    )
    : (Segment.t, list((Id.t, Language.IdTagged.IdTag.shard_prefix))) => {
  let scheduled =
    opener_schedule(~sort, subseg, ~only, incomplete)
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
      subseg: Segment.t,
      ~only: option(Id.t)=None,
      incomplete: list(Tile.t),
    )
    : list(insertion) =>
  opener_schedule(~sort, subseg, ~only, incomplete)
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
let middle_insertions =
    (~plan: middle_plan, incomplete: list(Tile.t)): list(insertion) =>
  incomplete
  |> List.concat_map(~f=(t: Tile.t) => {
       let lo = Tile.l_shard(t);
       let hi = Tile.r_shard(t);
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

/* Continuation lines: the indent heuristic reads same-indent as
   "not mine", but broken multiline forms put their own material at
   the head indent. Evidence-gated exceptions (neither can occur in
   healthy code): a line whose first content piece is (a) a NAKED
   rule tile (healthy rules live inside their case tile), or (b) a
   bare token proper-prefixing a delimiter some incomplete tile of
   this partition still expects (`en` under a case missing its end,
   `els` under an if missing its else) continues the partition. */
let continuation_line = (incomplete_acc: list(Tile.t), rest: Segment.t): bool => {
  /* skips spaces only: a linebreak IS the line's first content here */
  let first_content = (sg: Segment.t) =>
    Segment.next_content(~skip=Segment.skip_space, sg, 0)
    |> Option.map(~f=snd);
  switch (first_content(rest)) {
  | Some(Tile(t)) when Tile.is_case_rule(t) => true
  /* (c) a line opening with a concave-LEFT piece — an infix or
     postfix operator, a comma, a stranded closer shard — requires a
     left operand from the previous line, so it cannot start anything
     new (`+ 2` under an unclosed paren is a continuation, whatever
     its indent) */
  | Some(Tile(t))
      when
        switch (Tile.shapes(t)) {
        | (Concave(_), _) => true
        | _ => false
        } =>
    true
  | Some(Tile({ children: [], _ } as t)) when Tile.arity(t) == 1 =>
    let tok = Tile.token(t, 0);
    incomplete_acc
    |> List.exists(~f=(it: Tile.t) => {
         Tile.missing_tokens(it)
         |> List.exists(~f=dt =>
              Token.length(tok) < Token.length(dt)
              && String.equal(
                   String.sub(dt, ~pos=0, ~len=Token.length(tok)),
                   tok,
                 )
            )
       });
  | _ => false
  };
};

/* Does this line (the pieces up to its linebreak) carry any user
   content? Spaces and grout are not content; comments are. Used by
   ~absorb_empty_lines: a contentless line is no evidence of intent,
   so the relative-indent heuristic has nothing to read there.
   Deliberately not `has_content` above: that one asks whether a span holds
   an operand, so comments do not count there; here they do. Tiles and
   projectors count in both. */
let line_has_content = (rest: Segment.t): bool => {
  let rec scan = (sg: Segment.t) =>
    switch (sg) {
    | [] => false
    | [Piece.Secondary(w), ..._] when Secondary.is_linebreak(w) => false
    | [Piece.Secondary(w), ...tl] when Secondary.is_space(w) => scan(tl)
    | [Piece.Grout(_), ...tl] => scan(tl)
    | [_, ..._] => true
    };
  scan(rest);
};

/* The next nonempty line, with the intervening breaks and spaces.
   Skip a run of empty lines in one step even when Enter suggested
   indentation on them. */
let after_break = rest => {
  let (whitespace, next) = List.split_while(rest, ~f=Piece.is_whitespace);
  let (spaces, _) = Segment.split_space_run(List.rev(whitespace));
  (whitespace, List.length(spaces), next);
};

let starts_rule = seg =>
  List.hd(seg) |> Option.exists(~f=Piece.is_case_rule);

let open_body = t =>
  !Tile.has_end(Right, t)
  && (
    switch (snd(Tile.nibs(t)).sort) {
    | Mod
    | Sig => true
    | _ => false
    }
  );

/* A rule can still belong to an open case. In an open module or
   signature the next member can still belong to the body, until the
   indentation returns to the outer line. */
let across_blank = (~indent, incomplete, rest) => {
  let (whitespace, level, next) = after_break(rest);
  let rule = starts_rule(next);
  let continues = t =>
    rule && Segment.is_open_case(Tile(t)) || level > indent && open_body(t);
  List.exists(incomplete, ~f=continues)
    ? Some((whitespace, level, next)) : None;
};

/* A nested body starting beside its parent's brace inherits the
   member column. An ordinary unfinished operand takes its continuation
   from the spaces actually written on the first line. */
let opening_indent = (member, spaces, tile) =>
  open_body(tile) ? Option.value(member, ~default=spaces) : spaces;

/* Partition each segment before removing its original spaces.
   After the first incomplete tile, a blank line or a line no deeper
   than that tile can start a new partition. */
let partition_segment =
    (
      ~use_indent_heuristic=true,
      ~absorb_empty_lines=false,
      ~first=?,
      ~ignore_indent: Id.t => bool=_ => false,
      seg: Segment.t,
    )
    : list((Segment.t, list(Tile.t))) => {
  /* After accepting an opener on the preceding line, preserve
     the line boundary for later stranded closers. Otherwise the
     second opener in `?) x ⏎ a) ?` moves to the start. */
  let stranded =
    lazy(
      List.exists(
        seg,
        ~f=
          fun
          | Piece.Tile(t) =>
            !Tile.has_end(Left, t)
            && Token.is_opening_bracket(Tile.token(t, 0))
          | Grout(_)
          | Secondary(_)
          | Projector(_) => false,
      )
    );
  /* [parts], the partitions before, last one first, keeps the recursion a tail
     call: each line of a paste can be a partition. */
  let rec go =
          (
            parts: list((Segment.t, list(Tile.t))),
            seg: Segment.t,
            acc: Segment.t,
            incomplete_acc: list(Tile.t),
            member: option(int), /* beside a member body's opening brace */
            line_indent: int, /* spaces since last linebreak */
            past_indent: bool, /* have we seen non-space on this line? */
            incomplete_indent: option(int),
          ) /* indent of first incomplete tile */
          : list((Segment.t, list(Tile.t))) => {
    switch (seg) {
    | [] => List.rev([(List.rev(acc), List.rev(incomplete_acc)), ...parts])

    | [Secondary(w) as p, ...rest] when Secondary.is_linebreak(w) =>
      let (spaces, after_spaces) = Segment.split_space_run(rest);
      switch (incomplete_indent) {
      /* A blank line can end a partition. While indenting an open body,
         let the next line with content decide where the body ends. */
      | Some(indent)
          when
            Option.exists(List.hd(after_spaces), ~f=Piece.is_linebreak)
            && !(
                 absorb_empty_lines
                 && List.exists(incomplete_acc, ~f=open_body)
               ) =>
        switch (across_blank(~indent, incomplete_acc, rest)) {
        | Some((whitespace, level, next)) =>
          go(
            parts,
            next,
            List.rev_append(whitespace, [p, ...acc]),
            incomplete_acc,
            None,
            level,
            false,
            incomplete_indent,
          )
        | None =>
          /* Multiline closers anchor at the end of the blank line's
             indentation. Keep it with the form that owns the closer. */
          let current = List.rev_append([p, ...acc], spaces);
          go(
            [(current, List.rev(incomplete_acc)), ...parts],
            after_spaces,
            [],
            [],
            None,
            0,
            false,
            None,
          );
        }
      | Some(indent)
          when
            use_indent_heuristic
            && List.length(spaces) <= indent
            && !ignore_indent(w.id)
            && (!absorb_empty_lines || line_has_content(after_spaces))
            && !continuation_line(incomplete_acc, after_spaces) =>
        let current = List.rev(acc);
        go(
          [(current, List.rev(incomplete_acc)), ...parts],
          rest,
          [p],
          [],
          None,
          0,
          false,
          None,
        );
      | Some(_)
      | None =>
        go(
          parts,
          rest,
          [p, ...acc],
          incomplete_acc,
          None,
          0,
          false,
          incomplete_indent,
        )
      };

    | [Secondary(s) as p, ...rest] when Secondary.is_space(s) && !past_indent =>
      go(
        parts,
        rest,
        [p, ...acc],
        incomplete_acc,
        member,
        line_indent + 1,
        false,
        incomplete_indent,
      )

    | [Secondary(_) as p, ...rest] =>
      go(
        parts,
        rest,
        [p, ...acc],
        incomplete_acc,
        member,
        line_indent,
        past_indent,
        incomplete_indent,
      )

    | [Piece.Tile(t) as p, ...rest] when !Tile.is_complete(t) =>
      let new_incomplete_indent =
        switch (incomplete_indent) {
        | None => Some(opening_indent(member, line_indent, t))
        | some => some
        };
      go(
        parts,
        rest,
        [p, ...acc],
        [t, ...incomplete_acc],
        member,
        line_indent,
        true,
        new_incomplete_indent,
      );

    | [Tile(t) as p, ...rest]
        when
          Option.is_none(incomplete_indent)
          && Token.is_opening_bracket(Tile.token(t, 0))
          && Lazy.force(stranded) =>
      go(
        parts,
        rest,
        [p, ...acc],
        incomplete_acc,
        member,
        line_indent,
        true,
        Some(opening_indent(member, line_indent, t)),
      )
    | [p, ...rest] =>
      go(
        parts,
        rest,
        [p, ...acc],
        incomplete_acc,
        member,
        line_indent,
        true,
        incomplete_indent,
      )
    };
  };
  List.for_all(seg, ~f=Piece.is_complete)
    ? [(seg, [])] : go([], seg, [], [], first, 0, false, None);
};

/* === Orphaned rule chains ===
 * Complete `| p => e` rule tiles appearing outside any case (Exp/Any
 * sort context) are wrapped in a synthesized case/end tile so the rules
 * receive full statics. The wrap is recorded as a shard_record with NO
 * original shards (fully synthetic); printing deletes the tile and
 * splices its content back out (see ExpToSegment strip pass). The tile
 * id derives deterministically from the first rule tile so reparses are
 * stable across keystrokes. A rule that was missing its => can be
 * wrapped on the pass after trailing completion. */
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
    (~reserve_id, subseg: Segment.t, sk: Skel.t): list((int, int, Id.t)) => {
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
          | Piece.Tile(t) => Some(reserve_id(Id.next(t.id)))
          | _ => None
          }
        : None;
    };
  /* `before` has the spans to the left of `sk`, the last one first: a skeleton
     goes down to the right by a level for each of a chain of `let`s. */
  let rec go = (~before=[], sk: Skel.t): list((int, int, Id.t)) => {
    let kids_of_root = r => Aba.get_bs(r) |> List.concat_map(~f=k => go(k));
    let finish = spans => List.rev_append(before, spans);
    let here = r =>
      root_rule_id(r)
      |> Option.map(~f=id => [(skel_leftmost(sk), skel_rightmost(sk), id)]);
    switch (here(Skel.root(sk)), sk) {
    | (Some(span), _) => finish(span)
    | (None, Op(r)) => finish(kids_of_root(r))
    | (None, Pre(r, k)) =>
      go(~before=List.rev_append(kids_of_root(r), before), k)
    | (None, Post(k, r)) => finish(go(k) @ kids_of_root(r))
    | (None, Bin(l, r, rr)) =>
      go(
        ~before=
          List.rev_append(kids_of_root(r), List.rev_append(go(l), before)),
        rr,
      )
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

let trailing_frontier = (seg, ~cursor, ~slot, t, i) => {
  clippable_sort(slot)
    ? scan_frontier(
        ~delimiter=Tile.token(t, i),
        ~start=slot,
        List.drop(seg, cursor),
      )
      |> Option.map(~f=j => cursor + j)
    : None;
};

let find_trailing_site =
    (~completed, seg: Segment.t, ~cursor: int, t: Tile.t, i: int)
    : option(trailing_site) => {
  let (l_nib, r_nib) = Mold.nibs(~index=i, Tile.mold(t));
  /* Every index after the cursor is looked at, so List.nth would be
     quadratic. */
  let pieces = Array.of_list(seg);
  let n = Array.length(pieces);
  let strong_end =
    Option.value(
      trailing_frontier(seg, ~cursor, ~slot=l_nib.sort, t, i),
      ~default=n,
    );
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
  let fits = j =>
    keeps_forms(~completed, t, i, List.drop(seg, j + 1), r_nib.sort);
  switch (witness_sites) {
  | [j, ..._] => fits(j) ? Some(TrailWitness(j)) : None
  | _ =>
    switch (r_nib.shape) {
    | Convex => None
    | Concave(_) =>
      let legal =
        List.init(max(strong_end - cursor, 0), ~f=k => cursor + k)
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
             let left = slice(cursor, j, seg);
             let right = slice(j + 1, strong_end, seg);
             has_content(left)
             && has_content(right)
             && span_fits_sort(left, l_nib.sort)
             && span_fits_sort(right, r_nib.sort);
           });
      switch (legal) {
      | [j] when fits(j) => Some(TrailJunction(j))
      | _ => None
      };
    }
  };
};

let place_trailing_shards =
    (
      ~completed,
      ~aggregate_anchor: option(Piece.t),
      ~content_follows: bool=false,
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
      | _ => j
      };
    } else {
      j;
    };
  /* A NAKED rule tile at placement level marks broken case
     structure (healthy rules live inside their case tile's child).
     Rules wall off placement for any shard whose slot isn't
     Rul-sorted — a `)` must not absorb a rule chain — while case's
     own `end` (Rul slot) absorbs rules as its content. */
  let wall_position = (seg: Segment.t, ~from: int): option(int) =>
    List.findi(seg, ~f=(j, p) => j >= from && Piece.is_case_rule(p))
    |> Option.map(~f=fst);
  /* Among nested open cases, a line of rules belongs to the inner one
     until it steps left of that case or of its preceding rule. */
  let outer_rule = (seg, ~pos) => {
    let rec scan = (i, own, seg) =>
      switch (seg) {
      | [] => None
      | [p, ...rest] when Piece.is_linebreak(p) =>
        let (whitespace, level, next) = after_break(rest);
        let j = i + 1 + List.length(whitespace);
        let rule = j > pos && starts_rule(next);
        rule && level < own
          ? Some(j) : scan(j, j <= pos || rule ? level : own, next);
      | [_, ...rest] => scan(i + 1, own, rest)
      };
    List.exists(List.take(seg, pos), ~f=Segment.is_open_case)
      ? scan(0, List.length(fst(Segment.split_space_run(seg))), seg) : None;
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
                  trailing_frontier(seg, ~cursor, ~slot=l_nib.sort, t, i)
                  |> Option.filter(~f=j =>
                       keeps_forms(
                         ~completed,
                         t,
                         i,
                         List.drop(seg, j),
                         r_nib.sort,
                       )
                     );
                let wall =
                  Tile.is_case(t)
                    ? outer_rule(seg, ~pos)
                    : Sort.equal(l_nib.sort, Sort.Rul)
                        ? None : wall_position(seg, ~from=cursor);
                switch (sort_clip, wall) {
                | (Some(a), Some(b)) => Some(min(a, b))
                | (Some(a), None) => Some(a)
                | (None, w) => w
                };
              };
              switch (find_trailing_site(~completed, seg, ~cursor, t, i)) {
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

/* A written in makes an expression. A theorem has no item form.
   A signature's let or module cannot take a written equals sign. */
let declaration = (sort, t: Tile.t) =>
  if (Tile.is_definition_form(t)
      && Tile.has_end(Left, t)
      && !Tile.has_end(Right, t)) {
    let item =
      switch (sort, t.form, Tile.r_shard(t)) {
      /* "type" alone would choose the abstract form. */
      | (Sort.Sig, Compound(TypeAlias), 1) => Some(["type", "="])
      | _ =>
        Option.map(Form.Expansion.try_get(sort, Tile.token(t, 0)), ~f=fst)
      };
    switch (item) {
    | Some(label) when Tile.r_shard(t) < List.length(label) =>
      let (form, sort) = Form.classify_label(sort, label);
      Some({
        ...t,
        form,
        sort,
      });
    | Some(_)
    | None => None
    };
  } else {
    None;
  };

/* After a missing semicolon, typing can have opened a declaration as
   an expression awaiting `in`. Its scope can even extend over later
   semicolons. Give the opener the same form it would have at the start
   of an item, before completing any missing delimiters. Keep the grout
   marking the gap, and leave complete expressions and operands alone. */
let module_items = (~only_tile, ~sort, ~after_gap, seg: Segment.t) => {
  let ((_, changed), items) =
    List.fold_map(
      seg,
      ~init=(after_gap ? `Item : `Operand, false),
      ~f=((at_item, changed), p: Piece.t) =>
      switch (at_item, p) {
      /* Until an open form closes, every piece belongs to its child regardless of kind. */
      | (`Open, _)
      | (`Operand | `Gap | `Member | `Item, Secondary(_)) => (
          (at_item, changed),
          [p],
        )
      /* On one line a missing operator between declarations can be
         a deleted semicolon. Within an expression, as in `1 module`,
         the same gap does not start a new item. */
      | (_, Grout({ shape: Concave, _ }))
          when Sort.equal(sort, Sig) || Poly.equal(at_item, `Member) => (
          (`Gap, changed),
          [p],
        )
      | (_, Tile(t)) when Tile.is_semi(t) => ((`Item, changed), [p])
      | (`Item | `Gap, Tile(t))
          when
            Option.for_all(only_tile, ~f=Id.equal(t.id))
            && Tile.is_definition_form(t)
            && Tile.has_end(Left, t)
            && !Tile.has_end(Right, t) =>
        /* An existing equals sign can belong to the pattern instead
           (a signature's let), or come after an operator that would
           end the new form. Give it back before picking an end. */
        switch (Form.Expansion.try_get(sort, Tile.token(t, 0))) {
        | Some((label, _)) =>
          /* A bare type in a signature is abstract. The written
             equals sign makes this a definition, even if it has
             to move before an operator in the pattern. */
          let label =
            switch (sort, t.form, Tile.r_shard(t)) {
            | (Sort.Sig, Compound(TypeAlias), 1) =>
              Form.label_of(Compound(ModType))
            /* Every other opener already has its expansion's label; only type splits on '='. */
            | _ => label
            };
          let release =
            Tile.r_shard(t) >= List.length(label)
            || Segment.is_cut_by(label, t);
          let (first, rest) =
            release
              ? (Tile.shard_of(t, 0), Segment.release_children(sort, t))
              : (t, []);
          let (form, sort) = Form.classify_label(sort, label);
          (
            (`Member, true),
            [
              Piece.Tile({
                ...first,
                form,
                sort,
              }),
              ...rest,
            ],
          );
        | None => ((`Operand, changed), [p])
        }
      /* A semicolon in an open expression or an unfinished signature
         declaration can still belong to that form. Revisit the items
         after it when the form has its end. */
      | (_, Tile(t))
          when
            (Sort.equal(t.sort, Exp) || Sort.equal(t.sort, Sig))
            && !Tile.is_complete(t) => (
          (`Open, changed),
          [p],
        )
      | (_, Tile(t))
          when Sort.equal(t.sort, Mod) && Tile.is_multidelimiter(t) => (
          (`Member, changed),
          [p],
        )
      /* Once inside a member, only a boundary above ends it; all other pieces continue it. */
      | (`Member | `Gap, _) => ((`Member, changed), [p])
      | (`Operand | `Item, Tile(_) | Grout(_) | Projector(_)) => (
          (`Operand, changed),
          [p],
        )
      }
    );
  (changed, changed ? List.concat(items) : seg);
};

/* Recognize declarations before splitting at the gaps. An opening
   `let` that belongs to a signature has no `in` to wait for. Another
   declaration may follow it on the same line. */
let item_lines = (~only_tile, ~after_gap, sort, seg: Segment.t) => {
  let (changed, items) = module_items(~only_tile, ~sort, ~after_gap, seg);
  Segment.map_item_lines(items, ~f=(gap, line) =>
    if (after_gap || gap) {
      /* Start as after a semicolon. A line such as `rec x -> a` may
         otherwise have been read at the preceding item's type. */
      fst(
        Segment.settle_reading(~was=[], ~keep_forms=_ => false, line, sort),
      );
    } else {
      changed ? Segment.remold(line, sort) : line;
    }
  );
};

let join_items = (seg, results) => {
  let made = List.concat_map(results, ~f=r => r.completed_seg);
  {
    completed_seg: Segment.ptr_eq(seg, made) ? seg : made,
    shard_records: List.concat_map(results, ~f=r => r.shard_records),
    insertions: List.concat_map(results, ~f=r => r.insertions),
  };
};

/* If two members need a separator where grout cannot stand (after
   e.g. an equals sign), supply it just like a missing delimiter. */
let end_member = (~reserve_id, ~sort, ~next, result, written) => {
  let (sep, shard_records) =
    switch (written) {
    | Some(t: Tile.t) => (
        {
          ...t,
          sort,
        },
        result.shard_records,
      )
    | None =>
      let id = reserve_id(Id.derive(~salt="member-semi", next));
      let sep =
        List.hd_exn(Tile.split_shards(id, Compound(CellJoin), sort, [0]));
      let record = {
        tile_id: id,
        original_shards: [],
        prefixes: [],
      };
      (sep, result.shard_records @ [record]);
    };
  {
    ...result,
    completed_seg: result.completed_seg @ [Tile(sep)],
    shard_records,
  };
};

/* A missing delimiter can reach across a separator. So can a declaration
   away from the start of its item, or a gap read at the preceding sort.
   Let the whole level decide. Damage inside a child stays in the child. */
let needs_level = (~sort, seg) =>
  switch (sort) {
  | Sort.Mod
  | Sig =>
    let rec go = (start, ps) =>
      switch (ps) {
      | [] => false
      | [p, ...rest] =>
        !Piece.is_complete(p)
        || Segment.item_hole(p)
        || !start
        && written_member(sort, p)
        || go(Piece.is_semi(p) || start && Piece.is_secondary(p), rest)
      };
    go(true, seg);
  | Exp
  | Any =>
    List.exists(seg, ~f=p => !Piece.is_complete(p) || Piece.is_case_rule(p))
  | _ => List.exists(seg, ~f=p => !Piece.is_complete(p))
  };

/* Complete an unfinished member before the next line's declaration.
   An operator hole or written semicolon already separates finished
   members. After a written in, the next line is still its body. */
let before_declarations =
    (~for_indent=false, ~end_member, ~sort, ~read, seg: Segment.t) => {
  let finish = (parts, left, tail) =>
    read(~after_gap=!List.is_empty(parts), List.rev_append(left, tail));
  let rec go = (parts, before: Segment.t, unfinished, rest) =>
    switch (rest) {
    | [] => List.rev([finish(parts, before, []), ...parts])
    /* Let the layout partition enclose the child before asking
       which of its declarations belong together. */
    | [Piece.Tile(t), ..._] when open_body(t) =>
      List.rev([finish(parts, before, rest), ...parts])
    | [Piece.Tile(t) as p, ...rest]
        when Tile.is_definition_form(t) || written_member(sort, p) =>
      let (trim, left) =
        List.split_while(before, ~f=Segment.skip_secondary_and_grout);
      let again = open_ =>
        go(parts, [p, ...before], unfinished || open_, rest);
      let header =
        Tile.is_definition_form(t) ? declaration(sort, t) : Some(t);
      switch (header, left) {
      | (None, _)
      | (_, []) => again(!Tile.is_complete(t))
      | (Some(h), [last, ...earlier]) =>
        let written = Option.filter(Piece.is_tile(last), ~f=Tile.is_semi);
        let separated =
          Option.is_some(written) || List.exists(trim, ~f=Piece.is_grout);
        let body =
          switch (last) {
          | Tile(b) => Tile.is_definition_form(b) && Tile.has_end(Right, b)
          | _ => false
          };
        if (body
            || !List.exists(trim, ~f=Piece.is_linebreak)
            || separated
            && !unfinished) {
          /* After a written in or inside the expression on the
             same line this is still a let-in, even if it already
             has every shard of a member header. */
          let expression = body || !separated;
          again(expression || !Tile.is_complete(h));
        } else {
          /* Only the break immediately before the declaration starts
             its line. Enter after e.g. fun x -> still wants the indentation
             of the body, until a written semicolon ends it. */
          let (trim, tail) =
            if (for_indent && Option.is_none(written)) {
              let (head, breaks) =
                List.split_while(trim, ~f=p => !Piece.is_linebreak(p));
              switch (breaks) {
              | [lb, ...rest] => (head @ [lb], List.rev(rest))
              | [] => (trim, [])
              };
            } else {
              (trim, []);
            };
          let part =
            finish(parts, Option.is_some(written) ? earlier : left, tail);
          let part = end_member(t.id, part, written);
          go(
            [part, ...parts],
            [Tile(h), ...List.filter(trim, ~f=Piece.is_secondary)],
            !Tile.is_complete(h),
            rest,
          );
        };
      };
    | [p, ...rest] =>
      go(parts, [p, ...before], unfinished || !Piece.is_complete(p), rest)
    };
  go([], [], false, seg);
};

/* Indent each member at its own sort. The break starts the next
   member, so the separator itself needs no indentation. */
let member_lines = (~sort, seg) =>
  before_declarations(
    ~for_indent=true,
    ~sort,
    ~read=
      (~after_gap, line) =>
        item_lines(~only_tile=None, ~after_gap, sort, line),
    ~end_member=(_, line, _) => line,
    seg,
  );

/* A module starting on its parent's brace line has the same level as
   one on the next line. Carry the line across items while visiting
   their pieces. Only breaks at this level end the line. */
let member_level = base => base + 2;
type line =
  | Spaces(int)
  | Content(int);
let level =
  fun
  | Spaces(n)
  | Content(n) => n;
let next_line = (line, p) =>
  Piece.is_linebreak(p)
    ? Spaces(0)
    : (
      switch (line) {
      | Spaces(n) => Piece.is_space(p) ? Spaces(n + 1) : Content(n)
      | Content(_) => line
      }
    );

/* At either scale, finish the children at the sorts of their slots, in
   order. A parent with the same children is still the input piece. */
let complete_children = (~line, ~complete, seg: Segment.t) => {
  let current = ref(line);
  let inside = (p: Piece.t) => {
    current := next_line(current^, p);
    switch (p) {
    | Tile({ children: [_, ..._], _ } as t) =>
      let results =
        Tile.sorted_children(t)
        |> List.map(~f=((sort, child)) => {
             let line =
               has_members(sort)
                 ? Content(member_level(level(current^))) : current^;
             complete(~line, ~sort, child);
           });
      let children = List.map(~f=r => r.completed_seg, results);
      let same = List.equal(phys_equal, children, t.children);
      (
        same
          ? p
          : Piece.Tile({
              ...t,
              children,
            }),
        results,
      );
    | Tile(_)
    | Grout(_)
    | Secondary(_)
    | Projector(_) => (p, [])
    };
  };
  let (pieces, results) = List.unzip(List.map(seg, ~f=inside));
  (
    Segment.ptr_eq(seg, pieces) ? seg : pieces,
    List.concat(results),
    current^,
  );
};

/* The whole pass always descends from scratch. An open level of the
   preview makes the same decisions, but may reuse its children's work. */
let complete_level =
    (
      ~line,
      ~reserve_id,
      ~only_tile,
      ~completed,
      ~complete,
      ~finish,
      sort,
      seg,
    ) => {
  let seg = Segment.take_back(seg);
  let members = has_members(sort);
  let read = (~after_gap, seg) => {
    let seg = members ? item_lines(~only_tile, ~after_gap, sort, seg) : seg;
    /* A missing delimiter beside a brace may decide whether the
       brace encloses definitions or declarations. Do not add delimiters
       inside it until the enclosing form has taken its place. A child
       left unfinished here is completed by the next pass. */
    let outer_first =
      Option.is_none(only_tile)
      && List.exists(seg, ~f=p => !Piece.is_complete(p));
    let has_unfinished_item =
      Segment.exists_deep(
        ~f=
          fun
          | Piece.Tile(t) =>
            (Sort.equal(t.sort, Mod) || Sort.equal(t.sort, Sig))
            && !Tile.is_complete(t)
          | _ => false,
      );
    let child = (~line, ~sort, seg) =>
      if (outer_first
          && has_unfinished_item(seg)
          && !
               Segment.exists_deep(
                 seg,
                 ~f=
                   fun
                   | Tile(t) => open_bracket(t)
                   | Grout(_)
                   | Secondary(_)
                   | Projector(_) => false,
               )) {
        {
          completed_seg: seg,
          insertions: [],
          shard_records: [],
        };
      } else {
        complete(~line, ~sort, seg);
      };
    let (pieces, results, _) =
      complete_children(~line, ~complete=child, seg);
    let records = List.concat_map(results, ~f=r => r.shard_records);
    let completed =
      List.fold(records, ~init=completed, ~f=(ids, r: shard_record) =>
        Id.Set.add(ids, r.tile_id)
      );
    let top = finish(~line, ~completed, sort, pieces);
    {
      ...top,
      insertions:
        List.concat_map(results, ~f=r => r.insertions) @ top.insertions,
      shard_records: records @ top.shard_records,
    };
  };
  if (members && Option.is_none(only_tile) && needs_level(~sort, seg)) {
    let finish = (next, result, written) =>
      end_member(~reserve_id, ~sort, ~next, result, written);
    switch (before_declarations(~end_member=finish, ~sort, ~read, seg)) {
    | [r] => r
    | parts => join_items(seg, parts)
    };
  } else {
    read(~after_gap=false, seg);
  };
};

/* SEQUENTIAL MATERIALIZATION: complete ONE tile per partition per
   pass — strongest evidence first (witness > junction > fallback),
   weak ties innermost-first — then recurse on the result. The
   suggestion set is the trace, so joint application reproduces the
   computed result by construction. Each pass reduces the incomplete-tile
   count, wraps a stray rule, or finds a form that opens only at the new sort of
   its place, as the `let` of `type t = ? { let x : a }`, and that once for
   each: recursion continues exactly while it does.
   `completed` are the tiles in `seg` that have added delimiters already. */
let rec complete_segment =
        (
          ~line,
          ~reserve_id,
          ~use_indent_heuristic,
          ~only_tile,
          ~completed: Id.Set.t,
          sort: Sort.t,
          seg: Segment.t,
        )
        : completion_result => {
  let first =
    switch (line) {
    | Content(n) when has_members(sort) => Some(n)
    | _ => None
    };
  let partitioned = partition_segment(~use_indent_heuristic, ~first?, seg);
  /* Moving a signature can leave every member waiting for its equals
     sign. If no other form is open, semicolons separate independent
     choices just as line breaks do. Settle them in the same pass. */
  let partitioned =
    if (Sort.equal(sort, Mod)) {
      /* Until the preceding member gets its end a later one can still
         have sort Any. Ask about its form, as for a split. */
      let member = t =>
        Tile.has_end(Left, t)
        && List.exists(Form.base_molds(Tile.label(t)), ~f=(m: Mold.t) =>
             Sort.equal(m.out, Mod)
           );
      List.concat_map(
        partitioned,
        ~f=
          fun
          | (line, [_, _, ..._] as missing)
              when List.for_all(missing, ~f=member) =>
            List.group(line, ~break=(p, _) => Piece.is_semi(p))
            |> List.map(~f=item => (item, Segment.incomplete_tiles(item)))
          | part => [part],
      );
    } else {
      partitioned;
    };
  /* boundary sanitation only matters once a split actually happened */
  let partitioned =
    List.length(partitioned) <= 1
      ? partitioned
      : partitioned
        |> List.map(~f=((subseg, inc)) =>
             (drop_dangling_grout(subseg), inc)
           );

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
        | skel => rule_chain_spans(~reserve_id, subseg, skel)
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
    | Hyp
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
             ? [] : wraps_of(subseg),
         );
       });

  let all_incomplete =
    List.concat_map(~f=((_, inc, _)) => inc, partitioned);
  let wrap_records =
    partitioned
    |> List.concat_map(~f=((_, _, wraps)) =>
         wraps
         |> List.map(~f=((_, _, id)) =>
              {
                tile_id: id,
                original_shards: [],
                prefixes: [],
              }
            )
       );

  if (List.is_empty(all_incomplete) && List.is_empty(wrap_records)) {
    {
      /* No structural changes — but still regrout: edits can leave
         stray grout (glom ( onto an orphan )) and Segment.skel
         silently drops pieces on shape-invalid segments. The children
         were just completed and regrouted, with the same boundaries. */
      completed_seg:
        Segment.regrout(
          ~deep=false,
          (Nib.Shape.concave(), Nib.Shape.concave()),
          seg,
        ),
      shard_records: [],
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
    /* Close an open body around its indented declarations before
       deciding where the surrounding definition needs its in. Otherwise
       the gap between two members supplies that in and ejects the second. */
    let contains_declaration = (body, subseg) => {
      let sort = snd(Tile.nibs(body)).sort;
      let rec go = (newline, seg: Segment.t) =>
        switch (seg) {
        | [] => false
        | [p, ...tl] when Segment.skip_secondary_and_grout(p) =>
          go(newline || Piece.is_linebreak(p), tl)
        | [Tile(t), ...tl] =>
          newline
          && (
            Option.is_some(declaration(sort, t))
            || Sort.equal(t.sort, sort)
            && !Tile.is_semi(t)
          )
          || go(false, tl)
        | [_, ...tl] => go(false, tl)
        };
      go(
        false,
        List.drop_while(subseg, ~f=p => !Id.equal(Piece.id(p), body.id)),
      );
    };
    let evidence_rank = (subseg, incomplete, t: Tile.t, plan): int => {
      let trailing =
        switch (index_of(subseg, t), Tile.right_missing_shards(t)) {
        | (Some(pos), [sh, ..._]) =>
          let i = Tile.r_shard(sh);
          switch (
            find_trailing_site(~completed, subseg, ~cursor=pos + 1, t, i)
          ) {
          | Some(TrailWitness(_)) => 0
          | Some(TrailJunction(_)) => 1
          | None => 2
          };
        | _ => 2
        };
      let leading =
        Tile.l_shard(t) > 0
          ? switch (
              opener_schedule(~sort, subseg, ~only=Some(t.id), incomplete)
            ) {
            | [(_, _, _, ReplaceWitness(_)), ..._] => 0
            | [(_, _, _, ReplaceJunction), ..._] => 1
            | _ => 2
            }
          : 2;
      let middle =
        switch (plan) {
        | Some((_, _, _, Some(_))) => 0
        | Some(_) => 1
        | None => 2
        };
      min(trailing, min(leading, middle));
    };
    /* Settle a proposed split once. Ranking, display, the completed
       child and any absorbed prefix all use the same plan. */
    let plan = (around, t) => (
      t,
      middle_split_plan(~completed, ~around, t),
    );
    let strongest = (subseg, incomplete) =>
      incomplete
      |> List.map(~f=t => {
           let (_, middle) as candidate = plan(subseg, t);
           (
             evidence_rank(subseg, incomplete, t, middle),
             index_of(subseg, t) |> Option.value(~default=0),
             candidate,
           );
         })
      /* Core's min_elt keeps the first element on a tie, matching the
         earlier fold; don't swap in something that doesn't. */
      |> List.min_elt(~compare=((r1, p1, _), (r2, p2, _)) =>
           switch (Int.compare(r1, r2)) {
           | 0 => Int.compare(p2, p1)
           | c => c
           }
         )
      |> Option.map(~f=((_, _, t)) => t);
    let choose = (subseg, incomplete) =>
      switch (
        List.find(incomplete, ~f=t =>
          open_body(t) && contains_declaration(t, subseg)
        )
      ) {
      | Some(t) => Some(plan(subseg, t))
      | None => strongest(subseg, incomplete)
      };
    /* per partition: ONE tile (or the wraps) per pass; remaining
     * tiles complete in later passes against the materialized result */
    let last_content =
      List.foldi(partitioned, ~init=-1, ~f=(i, last, (sg, _, _)) =>
        has_content(sg) ? i : last
      );
    let (_, completed_parts) =
      partitioned
      |> List.fold_mapi(
           ~init=false,
           ~f=(pi, after_body, (subseg, incomplete, wraps)) => {
             let content_follows = pi < last_content;
             let choice =
               switch (only_tile) {
               | Some(id) =>
                 List.find(incomplete, ~f=(t: Tile.t) => Id.equal(t.id, id))
                 |> Option.map(~f=plan(subseg))
               | None =>
                 !after_body && List.is_empty(wraps)
                   ? choose(subseg, incomplete) : None
               };
             let (chosen, chosen_id, middle) =
               switch (choice) {
               | Some((t, plan)) => ([t], Some(t.id), plan)
               | None => ([], None, None)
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
                       subseg,
                       ~only=chosen_id,
                       incomplete,
                     )
               )
               @ middle_insertions(~plan=middle, chosen)
               @ wrap_ins;
             /* aggregate-append viz anchor: the partition's last piece (the
                linebreak or its indentation for blank-line partitions) */
             let aggregate_anchor = List.last(subseg);
             let wrap_inserts =
               wraps
               |> List.concat_map(~f=((l_idx, r_idx, id)) => {
                    let (l, r) = case_wrap_shards(id);
                    [(l_idx, l), (r_idx + 1, r)];
                  });
             let subseg = splice_at_indices(subseg, wrap_inserts);
             /* interior gaps are filled in place before shard insertion */
             let subseg =
               subseg
               |> List.map(~f=(pc: Piece.t) =>
                    switch (pc) {
                    | Tile(t)
                        when
                          !Tile.is_complete(t)
                          && Option.equal(Id.equal, chosen_id, Some(t.id)) =>
                      Piece.Tile(
                        complete_middle_shards(~plan=middle, ~reserve_id, t),
                      )
                    | pc => pc
                    }
                  );
             let (subseg, opener_abs) =
               Option.is_none(chosen_id)
                 ? (subseg, [])
                 : insert_openers(~sort, subseg, ~only=chosen_id, incomplete);
             let (subseg, trail_ins, abs) =
               place_trailing_shards(
                 ~completed,
                 ~aggregate_anchor,
                 ~content_follows,
                 subseg,
                 chosen,
               );
             let abs =
               switch (chosen_id, middle) {
               | (Some(id), Some((_, _, _, Some(sp)))) => [
                   (id, sp),
                   ...abs,
                 ]
               /* Absorption needs both the chosen tile ID and a witnessed split prefix. */
               | (None, _)
               | (Some(_), None | Some((_, _, _, None))) => abs
               };
             /* The new brace may put the next line back at member level.
                Let item_lines read it there before supplying an in. */
             let after_body =
               after_body
               || (Sort.equal(sort, Mod) || Sort.equal(sort, Sig))
               && List.exists(chosen, ~f=open_body);
             (
               after_body,
               (subseg, trail_ins @ static_ins, opener_abs @ abs, chosen),
             );
           },
         );
    let insertions =
      List.concat_map(~f=((_, ins, _, _)) => ins, completed_parts);
    let seg_with_shards =
      List.concat_map(~f=((sg, _, _, _)) => sg, completed_parts);
    let chosen_all =
      List.concat_map(~f=((_, _, _, ch)) => ch, completed_parts);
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
      @ wrap_records;
    let absorbed =
      List.concat_map(~f=((_, _, ab, _)) => ab, completed_parts);
    let shard_records =
      shard_records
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

    /* Regrout to make the segment well-formed for reassemble */
    let regrouted =
      seg_with_shards
      |> Segment.regrout((Nib.Shape.concave(), Nib.Shape.concave()), _);

    let completed =
      List.fold(shard_records, ~init=completed, ~f=(ids, r: shard_record) =>
        Id.Set.add(ids, r.tile_id)
      );
    /* Reassemble to combine same-ID shards; settle to get correct
       molds. Around an added delimiter the tokens stay as they are: read
       again where a sort is new, it would become a word, as the `->` of
       `1 : (a > (rec`. Code without one is read again where its sort is new:
       the braces of `module:a{let=}` now hold definitions. Must recurse: an
       opener splice can capture still-unmerged shard pairs inside a fresh
       tile's child, which a top-level pass never revisits. */
    let deep_reassemble = Segment.map_deep(Segment.reassemble);
    /* A declaration that moved from a signature can take its `=` from
       a token that had its own id. Remember the whole token just as
       we remember a partially written delimiter. */
    let joined_items = ref([]);
    let joined = (token: Tile.t, shard: Tile.t) =>
      switch (shard.form, shard.shards) {
      | (Compound(ModLet | ModuleMod), [1])
          when !Id.equal(token.id, shard.id) =>
        Option.iter(prefix_of_witness(Tile(token), 1), ~f=part =>
          joined_items :=
            [
              {
                tile_id: shard.id,
                original_shards: [0],
                prefixes: [part],
              },
              ...joined_items^,
            ]
        )
      | _ => ()
      };
    let reassembled =
      Segment.settle(
        ~was=seg,
        ~joined,
        ~keep_tokens=has_completed(completed),
        deep_reassemble(regrouted),
        sort,
      );

    let shard_records = List.rev_append(joined_items^, shard_records);
    /* Regrout again: remold may have changed shapes */
    let completed_seg =
      Segment.regrout(
        (Nib.Shape.concave(), Nib.Shape.concave()),
        reassembled,
      );

    let insertions =
      verify_holes(~input=seg, ~completed=completed_seg, insertions);
    /* materialization can capture still-broken remnants into the new
       tile's children; recurse until nothing incomplete remains */
    let remaining =
      Option.is_some(only_tile)
        ? [] : Segment.incomplete_tiles_deep(completed_seg);
    /* Finishing a rule (or enclosing its former case in another
       form) can leave it at the top level. Give it the same case
       wrapper as a rule that was already complete. Making that
       wrapper also counts as progress: there can still be a `test`
       around it waiting for its end. */
    let has_rules =
      Option.is_none(only_tile)
      && (Sort.equal(sort, Exp) || Sort.equal(sort, Any))
      && List.exists(completed_seg, ~f=Piece.is_case_rule);
    /* A newly enclosed body needs its own item_lines pass even when
       all its tiles look complete. In a signature a second let can
       still have the mold of a type name. */
    let new_body =
      Option.is_none(only_tile) && List.exists(chosen_all, ~f=open_body);
    let retry =
      if (List.is_empty(remaining) && !has_rules && !new_body) {
        None;
      } else {
        /* Keep the original tiles for projecting later-pass anchors. */
        let before = Segment.incomplete_tiles_deep(seg);
        let reopened =
          List.filter_map(remaining, ~f=(t: Tile.t) =>
            Id.Set.mem(completed, t.id)
            || List.exists(before, ~f=(b: Tile.t) => Id.equal(b.id, t.id))
              ? None : Some(t.id)
          );
        List.length(remaining) < List.length(before)
        || !List.is_empty(reopened)
        || !List.is_empty(wrap_records)
        && List.count(completed_seg, ~f=Piece.is_case_rule)
        < List.count(seg, ~f=Piece.is_case_rule)
          ? Some((
              before,
              List.fold(reopened, ~init=completed, ~f=Id.Set.add),
            ))
          : None;
      };
    switch (retry) {
    | Some((was_incomplete, completed)) =>
      let rest =
        complete_deep(
          ~line,
          ~reserve_id,
          ~use_indent_heuristic,
          ~only_tile,
          ~completed,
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
          List.find(~f=(t: Tile.t) => Id.equal(t.id, id), was_incomplete)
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
    | None => {
        completed_seg,
        shard_records,
        insertions,
      }
    };
  };
}

/* Complete a segment recursively (descends into tile children).
 * Collects insertions from all levels for visualization. */
and complete_deep =
    (
      ~line,
      ~reserve_id,
      ~use_indent_heuristic,
      ~only_tile,
      ~completed,
      ~sort,
      seg: Segment.t,
    )
    : completion_result => {
  complete_level(
    ~line,
    ~reserve_id,
    ~only_tile,
    ~completed,
    ~complete=
      complete_deep(
        ~reserve_id,
        ~use_indent_heuristic,
        ~only_tile,
        ~completed,
      ),
    ~finish=complete_segment(~reserve_id, ~use_indent_heuristic, ~only_tile),
    sort,
    seg,
  );
};

let reserve_ids = seg => {
  /* An accepted separator, wrapper or hole can still be in the text
     when its neighbour needs the same repair again. On the first such
     request protect the whole input, then protect each id as we give it out. */
  let used = lazy(Hash_set.of_list((module Id.Key), Segment.IDs.all(seg)));
  let rec reserve_id = id => {
    let ids = Lazy.force(used);
    if (Hash_set.mem(ids, id)) {
      reserve_id(Id.next(id));
    } else {
      Hash_set.add(ids, id);
      id;
    };
  };
  reserve_id;
};

let complete_segment_deep =
    (~use_indent_heuristic=true, ~only_tile=None, ~sort, seg) => {
  complete_deep(
    ~line=Spaces(0),
    ~reserve_id=reserve_ids(seg),
    ~use_indent_heuristic,
    ~only_tile,
    /* In code as it was written, no delimiter has been added yet. */
    ~completed=Id.Set.empty,
    ~sort,
    seg,
  );
};

/* Comments do not affect a term. Keep their original spelling for
   printing and saving. Supply missing delimiters on completion or
   when committing a structural edit. */
let close_comments = (~only=?, seg) =>
  Segment.map_deep(
    List.map(~f=(p: Piece.t) =>
      switch (p) {
      | Secondary({ content: UnclosedComment(text), id })
          when Option.for_all(only, ~f=Id.equal(id)) =>
        Piece.mk_secondary(id, text ++ Token.comment_close(text))
      | p => p /* Code, whitespace and all untargeted comments stay as written. */
      }
    ),
    seg,
  );

/* Materialization: the virtual reading, committed. ALL = the joint
   result verbatim; ONE = a single pass pinned to the given tile.
   None when the obligation could not be discharged. */
let materialize_one =
    (~sort: Sort.t, seg: Segment.t, id: Id.t): option(completion_result) => {
  let is_obligation =
    Segment.incomplete_tiles_deep(seg)
    |> List.exists(~f=(t: Tile.t) => Id.equal(t.id, id));
  if (!is_obligation) {
    switch (Segment.find_ctx(seg, id)) {
    | Some((_, _, p)) when Piece.is_unclosed_comment(p) =>
      Some({
        completed_seg: close_comments(~only=id, seg),
        shard_records: [],
        insertions: [],
      })
    | Some(_)
    | None => None /* No obligation at this id. */
    };
  } else {
    let result = complete_segment_deep(~sort, ~only_tile=Some(id), seg);
    Segment.incomplete_tiles_deep(result.completed_seg)
    |> List.exists(~f=(t: Tile.t) => Id.equal(t.id, id))
      ? None : Some(result);
  };
};

/* A later pass can complete the same tile again. The first record
   describes what the user wrote before any of these passes. */
let shard_origins = (~in_source=_ => true, records) => {
  let masks = masks_of_records(List.rev(records));
  let originals_of = (t: Tile.t): list(int) =>
    in_source(t.id)
      ? switch (Id.Map.find(masks, t.id)) {
        | Some(r) => r.present
        | None => t.shards
        }
      : [];
  let prefix_of = (t: Tile.t, i: int) =>
    switch (Id.Map.find(masks, t.id)) {
    | Some(r) =>
      List.find(
        ~f=(sp: Language.IdTagged.IdTag.shard_prefix) => sp.shard == i,
        r.prefixes,
      )
    | None => None
    };
  /* A whole token that became a delimiter is still visible at its
     original id. It anchors other insertions and needs none itself. */
  let shard_original = (t: Tile.t, i: int): bool =>
    /* Only a repair record identifies a supplied separator. A written delimiter can become one on its own, as the '='
       of a definition re-read in a signature. Its new id cannot anchor
       anything in the original buffer. */
    !Tile.is_multidelimiter(t)
    && Option.is_none(Id.Map.find(masks, t.id))
    || List.mem(originals_of(t), i, ~equal=Int.equal)
    || Option.exists(prefix_of(t, i), ~f=sp =>
         sp.len == Token.length(Tile.token(t, i))
       );
  (prefix_of, shard_original);
};

/* For spacing, a tile with no completion record needs no repair.
   Only display anchors need to locate its id in the original buffer. */
let synthesized_shards = records => {
  let (_, original) = shard_origins(records);
  (t, i) => !original(t, i);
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

let derive_insertions =
    (
      ~original: Segment.t,
      ~records: list(shard_record),
      completed: Segment.t,
    )
    : list(insertion) => {
  let orig_ids = EditIdentity.originals(original);
  let (prefix_of, shard_original) =
    shard_origins(~in_source=id => Hashtbl.mem(orig_ids, id), records);
  let rec leaves = (sg: Segment.t): list((leaf, bool)) =>
    List.concat_map(
      ~f=
        (p: Piece.t) =>
          switch (p) {
          | Tile(t) =>
            let rec weave = (shards, children) =>
              switch (shards) {
              | [] => []
              | [i] => [(LShard(t, i), shard_original(t, i))]
              | [i, ...rest] =>
                let (ch, chrest) =
                  switch (children) {
                  | [c, ...cr] => (leaves(c), cr)
                  | [] => ([], [])
                  };
                [(LShard(t, i), shard_original(t, i)), ...ch]
                @ weave(rest, chrest);
              };
            weave(t.shards, t.children);
          /* The written part anchors the synthesized closing delimiter. */
          | Secondary(_) as p when Piece.is_unclosed_comment(p) => [
              (LPiece(p), true),
              (LPiece(p), false),
            ]
          | (Grout(_) | Secondary(_) | Projector(_)) as p => [
              (LPiece(p), Hashtbl.mem(orig_ids, Piece.id(p))),
            ]
          },
      sg,
    );
  let ls = leaves(completed);
  /* a leaf that can carry an anchor from the given side */
  let anchor_of = (~right: bool, (l, orig): (leaf, bool)): option(Id.t) =>
    switch (l) {
    | LPiece(p) when orig && right && Piece.is_unclosed_comment(p) =>
      Some(Piece.id(p))
    | LPiece(Secondary(_))
    | LPiece(Grout(_)) => None
    | LPiece((Tile(_) | Projector(_)) as p) =>
      orig ? Some(Piece.id(p)) : None
    | LShard(t, i) =>
      switch (prefix_of(t, i)) {
      /* A typed prefix is visible, also while the rest is an offer. */
      | Some(sp) => Some(sp.token_id)
      | None when !orig => None
      | None =>
        /* A declaration can have given back its last delimiter. Its
           visible right edge is still the one in the original. */
        let os =
          switch (Hashtbl.find(orig_ids, t.id)) {
          | Some(Tile(source)) => source.shards
          | Some(Grout(_) | Secondary(_) | Projector(_))
          | None => []
          };
        let qualifies =
          right
            ? !List.is_empty(os) && i == List.last_exn(os)
            : !List.is_empty(os) && i == List.hd_exn(os);
        qualifies ? Some(t.id) : None;
      }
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
  /* A delimiter before a typed prefix lands before that token, so the
     prefix starts an offer of its own. */
  let is_prefix = ((l, _): (leaf, bool)) =>
    switch (l) {
    | LShard(t, i) => Option.is_some(prefix_of(t, i))
    | LPiece(Tile(_) | Grout(_) | Secondary(_) | Projector(_)) => false
    };
  /* runs: [start, stop) of consecutive synthesized leaves */
  let rec runs = (j: int, acc) =>
    if (j >= n) {
      List.rev(acc);
    } else if (snd(arr[j])) {
      runs(j + 1, acc);
    } else {
      let rec stop = k =>
        k < n && !snd(arr[k]) && !is_prefix(arr[k]) ? stop(k + 1) : k;
      let k = stop(j + 1);
      runs(k, [(j, k), ...acc]);
    };
  runs(0, [])
  |> List.filter_map(~f=((a, b)) => {
       let delims =
         List.init(b - a, ~f=k => a + k)
         |> List.filter_map(~f=j =>
              switch (fst(arr[j])) {
              /* shard_original already excludes released tokens. A
                 recorded member separator is new even with one shard. */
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
                  /* A supplied separator has no opener in the buffer
                     for Tab to complete. Insert it at its anchor. */
                  of_shard: Tile.arity(t) == 1 ? None : Some((t.id, i)),
                });
              | LPiece(Secondary({ content: UnclosedComment(text), id })) =>
                Some({
                  text: Token.comment_close(text),
                  leading_hole: false,
                  trailing_hole: None,
                  typed_len: None,
                  of_shard: Some((id, 1)),
                })
              | LPiece(Tile(_) | Grout(_) | Secondary(_) | Projector(_)) =>
                None
              }
            );
       if (List.is_empty(delims)) {
         None; /* pure grout: regrout debris */
       } else {
         /* witness runs anchor at the absorbed, still-visible token */
         let witness_anchor =
           is_prefix(arr[a]) ? anchor_of(~right=true, arr[a]) : None;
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

/* Inside a complete tile the shard on the left is never its last,
   and the shard on the right is never its first. Both stop the anchor
   search. If nothing changed outside it, project only its children.
   Otherwise the whole level decides, including across an item end. */
let rec project = (~original, ~records, completed) => {
  let rec inside = (before: Segment.t, after: Segment.t) =>
    switch (before, after) {
    | ([p, ...ps], [q, ...qs]) when phys_equal(p, q) => inside(ps, qs)
    | ([Tile(t), ...ps], [Tile(u), ...qs])
        when
          Id.equal(t.id, u.id)
          && Tile.same_header(t, u)
          && Tile.is_complete(t)
          && !
               List.exists(records, ~f=(r: shard_record) =>
                 Id.equal(t.id, r.tile_id)
               )
          && Segment.ptr_eq(ps, qs) =>
      Some((t.children, u.children))
    | _ => None
    };
  switch (inside(original, completed)) {
  | None => derive_insertions(~original, ~records, completed)
  | Some((before, after)) =>
    List.zip_exn(before, after)
    |> List.concat_map(~f=((original, completed)) =>
         phys_equal(original, completed)
           ? [] : project(~original, ~records, completed)
       )
  };
};
/* Plan with the spaces the user typed. They can keep two words apart,
   as when splitting `xy` with a space in `module A:T {let xy} in 1`.
   A hole gives its spaces back when it disappears on commit. In the
   virtual program they are still held by the hole, so leave those new
   spaces out of the view, without planning a different completion. */
let virtual_segment = (source, landed) => {
  /* exists_deep walks tile children. Projector syntax can hold spaces
     of its own, just as in Segment.without_owed_spaces_here. */
  let rec owes = (p: Piece.t) =>
    switch (p) {
    | Grout(g) => g.spaces > 0
    | Projector(pr) => Segment.exists_deep([pr.syntax], ~f=owes)
    | Secondary(_)
    | Tile(_) => false
    };
  if (Segment.exists_deep(source, ~f=owes)) {
    let original =
      Hash_set.of_list((module Id.Key), Segment.IDs.all(source));
    Segment.map_deep(
      List.filter(
        ~f=
          fun
          | Piece.Secondary(w) => Hash_set.mem(original, w.id)
          | Grout(_)
          | Tile(_)
          | Projector(_) => true,
      ),
      landed,
    )
    |> Segment.without_owed_spaces;
  } else {
    landed;
  };
};
let visible = (seg, result) => {
  ...result,
  completed_seg: virtual_segment(seg, result.completed_seg),
};

/* With no repairs at this level, complete_segment only regrouts. A written
   ; or the in of a definition ends in a concave nib, just like the left
   boundary of a segment. The next item owns all trim after it, including
   any missing operand. Only the last item needs a right boundary hole. */
let closed_item = (~line, ~complete, ~last, item) => {
  let (pieces, children, next) = complete_children(~line, ~complete, item);
  let right = last ? Nib.Shape.concave() : Nib.Shape.Convex;

  let made =
    Segment.regrout(~deep=false, (Nib.Shape.concave(), right), pieces);
  (
    next,
    {
      completed_seg:
        phys_equal(pieces, made)
          ? pieces : EditIdentity.restore(pieces, made),
      shard_records: List.concat_map(children, ~f=r => r.shard_records),
      insertions: List.concat_map(children, ~f=r => r.insertions),
    },
  );
};

/* A weak key finds a candidate. Only the very same input objects in the
   same context permit reuse. Reloading the same ids gives new objects. */
let memoize = () => {
  let memo = PhysMemo.create();
  (~line, ~sort, ~last, ~requests, pieces, ~read) =>
    switch (pieces) {
    | [] => read()
    | [first, ..._] =>
      let slot = PhysMemo.find_or_add(memo, first, ~compute=() => ref(None));
      switch (slot^) {
      | Some((start, root, was_last, old, result))
          when
            Poly.equal(line, start)
            && Sort.equal(root, sort)
            && Bool.equal(was_last, last)
            && Segment.ptr_eq(old, pieces) => result
      | _ =>
        /* An item depends on the whole input only if it or one of
           its children asked for an unused id during this read. */
        let before = requests^;
        let result = read();
        if (requests^ == before) {
          slot := Some((line, sort, last, pieces, result));
        };
        result;
      };
    };
};

let by_item = (~line, ~read, seg) => {
  let items = List.group(seg, ~break=(p, _) => Segment.ends_item(p));
  switch (items) {
  | []
  | [_] => snd(read(~line, ~last=true, seg))
  | [_, _, ..._] =>
    let last = List.length(items) - 1;
    let (_, results) =
      List.fold_mapi(items, ~init=line, ~f=(i, line, item) =>
        read(~line, ~last=i == last, item)
      );
    join_items(seg, results);
  };
};

let open_level = (~line, ~reserve_id, ~complete, ~sort, seg) => {
  let result =
    complete_level(
      ~line,
      ~reserve_id,
      ~only_tile=None,
      ~completed=Id.Set.empty,
      ~complete,
      ~finish=
        complete_segment(
          ~reserve_id,
          ~use_indent_heuristic=true,
          ~only_tile=None,
        ),
      sort,
      seg,
    );
  {
    ...result,
    completed_seg: EditIdentity.restore(seg, result.completed_seg),
  };
};

let make_planner = (~on_read=_ => (), ()) => {
  let cached = memoize();
  (~sort, seg) => {
    let reserve = reserve_ids(seg);
    let requests = ref(0);
    let reserve_id = base => {
      incr(requests);
      reserve(base);
    };
    let rec complete = (~line, ~sort, seg: Segment.t) => {
      let read = (~line, ~last, item, f) =>
        cached(
          ~line,
          ~requests,
          ~sort,
          ~last,
          item,
          ~read=() => {
            on_read(item);
            f(item);
          },
        );
      if (needs_level(~sort, seg)) {
        /* No later item follows a whole-level read. */
        snd(
          read(~line, ~last=true, seg, item =>
            (line, open_level(~line, ~reserve_id, ~complete, ~sort, item))
          ),
        );
      } else {
        by_item(
          ~line,
          ~read=
            (~line, ~last, item) =>
              read(~line, ~last, item, closed_item(~line, ~complete, ~last)),
          seg,
        );
      };
    };
    complete(~line=Spaces(0), ~sort, seg);
  };
};

/* The committed and virtual views share a plan. Only the virtual
   reading hides spaces redeemed by completion of the written holes. */
[@for_tests]
let make_completer = (~on_read=?, ()) => {
  let plan = make_planner(~on_read?, ());
  (~sort, seg) => visible(seg, plan(~sort, seg));
};
let plan_items = make_planner();
[@for_tests]
let complete_items = (~sort, seg) => visible(seg, plan_items(~sort, seg));

/* The semantic read consumes the record of the repairs. Decorations and
   tab need those repairs projected onto the source. Do this once, after
   joining, so even a chip anchored in the preceding item has its place. */
let preview = seg => {
  let landed = plan_items(~sort=Sort.Exp, seg);
  let result = visible(seg, landed);
  let editor =
    lazy(
      if (Segment.exists_deep(
            result.completed_seg,
            ~f=Piece.is_unclosed_comment,
          )) {
        /* A comment may need closing even in an unchanged child. */
        let insertions =
          derive_insertions(
            ~original=seg,
            ~records=result.shard_records,
            result.completed_seg,
          );
        {
          ...result,
          insertions,
          completed_seg: close_comments(result.completed_seg),
        };
      } else if (phys_equal(result.completed_seg, seg)
                 && List.is_empty(result.shard_records)) {
        result;
      } else {
        {
          ...result,
          insertions:
            project(
              ~original=seg,
              ~records=result.shard_records,
              result.completed_seg,
            ),
        };
      }
    );
  (seg, landed, result, editor);
};

/* Zipping the very same state again rebuilds every parent on the caret
   path. Share the reading with decorations, even in another frame. On a
   hit, pieces kept by completion must still belong to this input. */
let of_source =
  BoundedMemo.by_size(
    ~small=64,
    ~large=8,
    ~is_large=(seg, _) => Segment.has_more_pieces(~than=1000, seg),
    preview,
  );

let current = (source, seg, result) =>
  if (Segment.ptr_eq(source, seg)) {
    result;
  } else {
    {
      ...result,
      completed_seg:
        phys_equal(result.completed_seg, source)
          ? seg : EditIdentity.restore(seg, result.completed_seg),
    };
  };

let for_make_term = seg => {
  let (source, _, result, _) = of_source(seg);
  current(source, seg, result);
};
let for_editor = seg => {
  let (source, _, _, editor) = of_source(seg);
  current(source, seg, Lazy.force(editor));
};

/* Queries inspect ids, tokens and positions only. A second zip can
   rebox every ancestor without changing any of those. Only a caller
   returning the pieces to the editor needs to restore the new boxes. */
let for_query = seg => {
  let (_, _, _, editor) = of_source(seg);
  Lazy.force(editor);
};

let materialize_all = (~sort, seg) => {
  let result =
    if (Sort.equal(sort, Exp)) {
      let (source, landed, _, _) = of_source(seg);
      current(source, seg, landed);
    } else {
      complete_segment_deep(~sort, seg);
    };
  {
    ...result,
    completed_seg: close_comments(result.completed_seg),
  };
};
