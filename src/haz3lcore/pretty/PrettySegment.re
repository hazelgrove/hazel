open Poly;
/* Pretty printer for Hazel segments.

   Uses a Wadler/Lindig-style document IR with a greedy layout algorithm.
   Converts Segment.t → Doc → Segment.t, inserting linebreaks to keep
   code within a target line width. Indentation of linebreaks is handled
   downstream by Indentation.re / Measured.re.

   == Segment vs Term Nesting ==

   Segments represent delimiter-delimited nesting only — a tile's children
   are the segments between its matched delimiters. This does NOT include
   operator precedence parsing (done by Skel / MakeTerm). For prefix forms
   like `fun x -> body`, the segment doesn't know where `body` ends — the
   rest of the segment after `->` may include operators that bind looser
   than `fun`, which are NOT part of the body in the parsed term.

   Unfinished tiles add a dependency in the other direction. Before
   MakeTerm parses precedence, CanonicalCompletion partitions the segment
   at blank lines and by relative indentation, and uses line breaks to
   limit the reach of missing openers. Indentation.level_map sees only
   the breaks left after layout. It cannot recover a lost boundary.

   == On-Demand Tile Decomposition ==

   When segment_to_doc encounters a tile with children, it decomposes the
   tile on-demand using Tile.contained_children and Tile.shard_of, building
   a doc that interleaves keyword doc nodes with child docs. This allows
   the layout algorithm to make coordinated break decisions across tile
   boundaries (e.g., keeping `(` on the same line as `let x =`).

   After layout, Segment.reassemble reconstructs full tiles from the
   single-shard pieces in the output segment. */

/* === Settings === */

type settings = {
  width: int,
  break_fun_params: bool, /* break function params onto separate lines */
  hanging_delimiters: bool, /* keep ( and [ on the = line in bindings */
  soft_semis: bool /* semis break softly (set inside braces); top-level
                      statement semis always hard-break */
};

let default_settings: settings = {
  width: 80,
  break_fun_params: false,
  hanging_delimiters: true,
  soft_semis: false,
};

/* === Document IR === */

type doc =
  | Empty
  | Piece(Piece.t, int) /* piece with pre-computed flat width */
  | Space /* always emits a space */
  | Break /* space if flat, newline if broken */
  | SoftBreak /* nothing if flat, newline if broken */
  | HardBreak /* always a newline */
  | Cat(doc, doc) /* concatenation */
  | Nest(int, doc) /* increase indent by N for nested breaks */
  | Group(doc); /* try flat first; if doesn't fit, use breaks */

/* Indent unit (chars per nest level). Matches canonical-completion's
 * editor convention (Indentation.re uses +2 per level). */
let indent_unit: int = 2;

/* How a delimited body breaks: a module or signature body with more than
   one item puts each item on its own line, each item breaking only when it
   does not fit; anything else (parens, brackets, a one-item body) inlines
   when it fits. */
type delimited_breaks = {
  edge: doc,
  soft_semis: bool,
};
let delimited_breaks = (t: Tile.t, body: Segment.t): delimited_breaks =>
  switch (t.form) {
  | Compound(ModBody) when List.exists(~f=Piece.is_semi, body) => {
      edge: HardBreak,
      soft_semis: false,
    }
  | _ => {
      edge: SoftBreak,
      soft_semis: true,
    }
  };

/* Right-associative concatenation of a doc list */
let rec cats = (docs: list(doc)): doc =>
  switch (docs) {
  | [] => Empty
  | [d] => d
  | [d, ...rest] => Cat(d, cats(rest))
  };

/* === Width computation === */

/* A piece is written as it stands, with its source spacing. The width of
   what is laid out comes from its doc (flat_width). */
let rec piece_width = (p: Piece.t): int =>
  switch (p) {
  | Tile(t) =>
    /* Use effective_label to only count tokens for present shards.
       For complete tiles this is the full label; for single-shard
       pieces from decomposition it's just the shard's token. */
    let label_w =
      List.sum((module Int), Tile.effective_label(t), ~f=Token.columns);
    let children_w =
      List.sum((module Int), t.children, ~f=segment_flat_width);
    label_w + children_w;
  | Grout(_) => 1
  | Secondary(w) when Secondary.is_space(w) => 1
  | Secondary({ content: Whitespace(_), _ }) => 0
  | Secondary(s) =>
    /* Only the first row shares this line. Counting indentation added
       to later rows by follow_comments can change the next layout. */
    switch (String.lsplit2(Secondary.get_string(s.content), ~on='\n')) {
    | Some((first, _)) => Token.columns(first)
    | None => Secondary.columns(s)
    }
  | Projector(_) => 10
  }
and segment_flat_width = (seg: Segment.t): int =>
  /* Indentation is derived again after layout: counting it would let the
     next format decide differently. */
  List.fold_left(seg, ~init=(0, false), ~f=((width, indenting), p) =>
    indenting && Piece.is_space(p)
      ? (width, true) : (width + piece_width(p), Piece.is_linebreak(p))
  )
  |> fst;

/* The width of all of a doc on one line, with the spaces that layout
   writes. A list of docs, as a long spine would overflow the stack. */
let flat_width = (doc: doc): int => {
  let rec go = (width, docs) =>
    switch (docs) {
    | [] => width
    | [Empty | SoftBreak, ...rest] => go(width, rest)
    | [Piece(_, w), ...rest] => go(width + w, rest)
    | [Space | Break | HardBreak, ...rest] => go(width + 1, rest)
    | [Cat(x, y), ...rest] => go(width, [x, y, ...rest])
    | [Nest(_, x) | Group(x), ...rest] => go(width, [x, ...rest])
    };
  go(0, [doc]);
};

/* === Greedy layout algorithm (Lindig-style for strict evaluation) === */

type mode =
  | Flat
  | Breaking;

/* Check if the remaining doc fits on this line (first-line check only).
 * Indent is irrelevant to first-line fitting, so cmds carry only (mode, doc). */
let rec fits = (remaining: int, cmds: list((mode, doc))): bool =>
  if (remaining < 0) {
    false;
  } else {
    switch (cmds) {
    | [] => true
    | [(_, Empty), ...rest] => fits(remaining, rest)
    | [(_, Piece(_, w)), ...rest] => fits(remaining - w, rest)
    | [(_, Space), ...rest] => fits(remaining - 1, rest)
    | [(m, Cat(x, y)), ...rest] =>
      fits(remaining, [(m, x), (m, y), ...rest])
    | [(Flat, Break), ...rest] => fits(remaining - 1, rest)
    | [(Breaking, Break), ..._] => true
    | [(Flat, SoftBreak), ...rest] => fits(remaining, rest) /* 0 cost */
    | [(Breaking, SoftBreak), ..._] => true
    | [(Flat, HardBreak), ..._] => false /* Group can't go flat with HardBreak */
    | [(Breaking, HardBreak), ..._] => true
    | [(m, Nest(_, x)), ...rest] => fits(remaining, [(m, x), ...rest])
    | [(_, Group(x)), ...rest] => fits(remaining, [(Flat, x), ...rest])
    };
  };

/* Layout output commands */
type output =
  | OPiece(Piece.t)
  | OSpace
  | ONewline;

/* Greedy layout: process doc, deciding group modes based on fit.
 * Cmds carry (indent, mode, doc); indent is the current nesting level
 * in characters, used to indent newlines emitted inside Breaking groups.
 * Tail-recursive (reversed accumulator) so output length doesn't
 * grow the call stack under js_of_ocaml. */
let layout =
    (width: int, col: int, cmds: list((int, mode, doc))): list(output) => {
  /* Push ONewline then N OSpaces of indent onto the reversed acc. */
  let break_with_indent = (indent: int, acc: list(output)): list(output) => {
    /* A trailing operator can break just before a partition boundary.
       Keep only the new indentation. restore_breaks owns blank rows. */
    let acc =
      switch (List.drop_while(acc, ~f=o => o == OSpace)) {
      | [ONewline, ...rest] => rest
      | _ => acc
      };
    List.init(indent, ~f=_ => OSpace) @ [ONewline, ...acc];
  };
  let rec go =
          (acc: list(output), col: int, cmds: list((int, mode, doc)))
          : list(output) =>
    switch (cmds) {
    | [] => List.rev(acc)
    | [(_, _, Empty), ...rest] => go(acc, col, rest)
    | [(_, _, Piece(p, w)), ...rest] =>
      go([OPiece(p), ...acc], col + w, rest)
    | [(_, _, Space), ...rest] => go([OSpace, ...acc], col + 1, rest)
    | [(i, m, Cat(x, y)), ...rest] =>
      go(acc, col, [(i, m, x), (i, m, y), ...rest])
    | [(_, Flat, Break), ...rest] => go([OSpace, ...acc], col + 1, rest)
    | [(i, Breaking, Break), ...rest] =>
      /* col reset to 0 (not i) so fit-checks downstream use the full width.
       * Indent is rendered visually but doesn't reduce fit-check budget,
       * matching the "trailing keyword may overhang" convention. */
      go(break_with_indent(i, acc), 0, rest)
    | [(_, Flat, SoftBreak), ...rest] => go(acc, col, rest) /* emit nothing */
    | [(i, Breaking, SoftBreak), ...rest] =>
      go(break_with_indent(i, acc), 0, rest)
    | [(i, _, HardBreak), ...rest] =>
      go(break_with_indent(i, acc), 0, rest)
    | [(i, m, Nest(n, x)), ...rest] =>
      go(acc, col, [(i + n, m, x), ...rest])
    | [(i, _, Group(x)), ...rest] =>
      let fit_cmds =
        List.rev(
          List.rev_map(
            ~f=((_, m, d)) => (m, d),
            [(i, Flat, x), ...rest],
          ),
        );
      if (fits(width - col, fit_cmds)) {
        go(acc, col, [(i, Flat, x), ...rest]);
      } else {
        go(acc, col, [(i, Breaking, x), ...rest]);
      };
    };
  go([], col, cmds);
};

/* An unfinished comment forces the next token onto another line, even
   in a group that fits flat. Keep existing breaks and the end of input. */
let rec end_comment_line = (outputs: list(output)) =>
  switch (outputs) {
  | [OSpace, ...rest] => end_comment_line(rest)
  | [OPiece(p) as hole, ...rest] when Piece.is_gap(p) => [
      hole,
      ...end_comment_line(rest),
    ]
  | [OPiece(_), ..._] => [ONewline, ...outputs]
  | []
  | [ONewline, ..._] => outputs
  };

/* Layout may bring two tokens together even across a hole with no
   text. Keep a space where typing would make them one token, as
   in a call with a missing argument or a number before a dot.
   [was_apart]: whether there was whitespace before the piece. What stood
   together stays so, as the hole in a type `Some(?)` that is shown. */
let output_to_segment = (~was_apart, outputs: list(output)): Segment.t => {
  let rec go = (prev, acc, outputs) =>
    switch (outputs) {
    | [] => List.rev(acc)
    | [OSpace, ...rest] => go(None, [SpaceNormalize.space(), ...acc], rest)
    | [ONewline, ...rest] =>
      go(
        None,
        [Piece.secondary(Secondary.mk_newline(Id.mk())), ...acc],
        rest,
      )
    | [OPiece(p), ...rest] when Piece.ends_line(p) =>
      go(None, [p, ...acc], end_comment_line(rest))
    | [OPiece(p), ...rest] when Piece.is_gap(p) =>
      go(prev, [p, ...acc], rest)
    | [OPiece(p), ...rest] =>
      let acc =
        switch (prev, SpaceNormalize.first_token(p)) {
        | (Some(a), Some(b)) =>
          SpaceNormalize.joins(a, b) && was_apart(p)
            ? [SpaceNormalize.space(), ...acc] : acc
        | (None, _)
        | (Some(_), None) => acc
        };
      go(SpaceNormalize.last_token(p), [p, ...acc], rest);
    };
  go(None, [], outputs);
};

/* === Segment analysis helpers === */

let strip_whitespace = (seg: Segment.t): list(Piece.t) =>
  List.filter(~f=p => !Piece.is_whitespace(p), seg);

let is_comment = (p: Piece.t): bool =>
  switch (p) {
  | Secondary(s) => Secondary.is_comment(s)
  | _ => false
  };

/* Only comments following content on the same line may be absorbed.
   Share the original classification across every child and layout pass.
   [starts_item]: the holes between the pieces of a module or a signature, and
   whether what is after them is an item on a line of its own. */
type doc_context = {
  settings,
  trailing: Id.Map.t(unit),
  starts_item: Id.Map.t(bool),
};

let with_soft_semis = (s, soft_semis) => {
  ...s,
  settings: {
    ...s.settings,
    soft_semis,
  },
};

/* A blank line belongs to the next piece, which can be the closing
   delimiter of a child. Shards share an id, so remember which one.
   Count breaks in the same walk that finds trailing comments. */
let shard_index = (p: Piece.t) =>
  switch (p) {
  | Tile(t) => Tile.l_shard(t)
  | Secondary(_)
  | Grout(_)
  | Projector(_) => 0
  };

/* Those holes in the order of the program */
let item_holes = (seg: Segment.t): list((Id.t, bool)) => {
  let rec go = (~sort, holes, seg: Segment.t) => {
    let has_items = Sort.equal(sort, Mod) || Sort.equal(sort, Sig);
    let pieces = Array.of_list(seg);
    List.foldi(seg, ~init=holes, ~f=(i, holes, p) =>
      switch (p) {
      | Piece.Grout({ shape: Concave, id, _ }) when has_items => [
          (id, Segment.is_item_gap(pieces, i)),
          ...holes,
        ]
      | Tile(t) =>
        List.fold_left(
          Tile.sorted_children(t), ~init=holes, ~f=(holes, (sort, child)) =>
          go(~sort, holes, child)
        )
      | Grout(_)
      | Secondary(_)
      | Projector(_) => holes
      }
    );
  };
  List.rev(go(~sort=Exp, [], seg));
};

/* The shards with whitespace between them and the token before, also across a
   hole with no text */
let shards_apart = (seg: Segment.t): Id.Map.t(list(int)) => {
  let rec go = (apart, seg: Segment.t) =>
    List.fold(seg, ~init=(apart, false), ~f=((apart, is_apart), p) =>
      if (Piece.is_whitespace(p)) {
        (apart, true);
      } else if (Piece.is_gap(p)) {
        (apart, is_apart);
      } else {
        let add = (apart, is_apart, shard) =>
          is_apart
            ? Id.Map.add_multi(apart, ~key=Piece.id(p), ~data=shard) : apart;
        let apart = add(apart, is_apart, shard_index(p));
        let apart =
          switch (p) {
          | Tile(t) =>
            List.foldi(
              t.children,
              ~init=apart,
              ~f=(i, apart, child) => {
                let (apart, is_apart) = go(apart, child);
                add(apart, is_apart, List.nth_exn(t.shards, i + 1));
              },
            )
          | Secondary(_)
          | Grout(_)
          | Projector(_) => apart
          };
        (apart, false);
      }
    );
  fst(go(Id.Map.empty, seg));
};

let classify_breaks = (~starts_item, seg: Segment.t) => {
  let blanks = ref(Id.Map.empty);
  let trailing = ref(Id.Map.empty);
  let before = (lines, key, shard) =>
    if (lines >= 2) {
      blanks := Id.Map.add_multi(blanks^, ~key, ~data=shard);
    };
  let rec go = (~first=false, lines, seg: Segment.t) =>
    switch (seg) {
    | [] => lines
    | [p, ...rest] when Piece.is_linebreak(p) => go(lines + 1, rest)
    | [p, ...rest] when Piece.is_space(p) => go(~first, lines, rest)
    /* A blank line at a missing `;` belongs to the item after it. */
    | [Grout({ id, _ }), ...rest]
        when Id.Map.find(starts_item, id) == Some(true) =>
      go(~first, lines, rest)
    | [p, ...rest] =>
      before(lines, Piece.id(p), shard_index(p));
      if (!first && lines == 0 && is_comment(p)) {
        trailing := Id.Map.set(trailing^, ~key=Piece.id(p), ~data=());
      };
      switch (p) {
      | Tile(t) =>
        List.iteri(t.children, ~f=(i, child) =>
          before(go(0, child), t.id, List.nth_exn(t.shards, i + 1))
        )
      | Secondary(_)
      | Grout(_)
      | Projector(_) => ()
      };
      go(0, rest);
    };
  /* The first comment in a file is standalone even without a newline. */
  let end_lines = go(~first=true, 0, seg);
  (blanks^, trailing^, end_lines >= 2);
};

/* Keep two breaks at a blank line even where layout chose a space.
   Also keep a standalone comment on its own line. Otherwise it becomes
   a trailing comment that the next format can absorb. A trailing comment
   stays on the line of its code, and the break goes after it. */
let restore_breaks =
    (blank_ids, trailing, blank_end, formatted: Segment.t): Segment.t => {
  let after_break = acc =>
    switch (List.drop_while(acc, ~f=Piece.is_space)) {
    | [p, ..._] => Piece.is_linebreak(p)
    | [] => false
    };
  /* n breaks before the next piece. A line that is not deep enough can end
     an unfinished part, so keep the indentation if layout broke here, and
     else, in the middle of a row, go deeper than the row. */
  let breaks = (n, acc) => {
    let row = List.take_while(acc, ~f=p => !Piece.is_linebreak(p));
    let indent = List.take_while(List.rev(row), ~f=Piece.is_space);
    let deeper = after_break(acc) ? 0 : indent_unit;
    List.init(List.length(indent) + deeper, ~f=_ =>
      Piece.secondary(Secondary.mk_space(Id.mk()))
    )
    @ List.init(n, ~f=_ => Piece.secondary(Secondary.mk_newline(Id.mk())))
    @ List.drop_while(acc, ~f=Piece.is_whitespace);
  };
  let rec go = (acc, formatted) =>
    switch (formatted) {
    | [] => List.rev(blank_end ? breaks(2, acc) : acc)
    | [p, ...rest] when Piece.is_whitespace(p) => go([p, ...acc], rest)
    | [p, ...rest]
        when Id.Map.mem(trailing, Piece.id(p)) && after_break(acc) =>
      let (break, acc) = List.split_while(acc, ~f=Piece.is_whitespace);
      let (gap, rest) = List.split_while(rest, ~f=Piece.is_whitespace);
      let gap =
        List.exists(gap, ~f=Piece.is_linebreak) ? gap : List.rev(break);
      let space = Piece.secondary(Secondary.mk_space(Id.mk()));
      go([p, space, ...acc], List.is_empty(rest) ? [] : gap @ rest);
    | [p, ...rest] =>
      let pid = Piece.id(p);
      let acc =
        if (List.mem(
              Id.Map.find_multi(blank_ids, pid),
              shard_index(p),
              ~equal=Int.equal,
            )) {
          breaks(2, acc);
        } else if (is_comment(p) && !Id.Map.mem(trailing, pid)) {
          List.for_all(acc, ~f=Piece.is_whitespace) ? [] : breaks(1, acc);
        } else {
          acc;
        };
      go([p, ...acc], rest);
    };
  go([], formatted);
};

/* Absorb leading comment pieces from a piece list.
   Returns (comments, remaining) where comments should stay
   on the same line as the preceding code piece. */
let absorb_comments =
    (trailing, pieces: list(Piece.t)): (list(Piece.t), list(Piece.t)) => {
  let rec go = (acc, pieces) =>
    switch (pieces) {
    | [p, ...rest] when is_comment(p) && Id.Map.mem(trailing, Piece.id(p)) =>
      go([p, ...acc], rest)
    | _ => (List.rev(acc), pieces)
    };
  go([], pieces);
};

let is_infix = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) when Tile.arity(t) == 1 =>
    Mold.is_infix_op(Tile.mold(t))
    && !Piece.is_comma(p)
    && !Piece.is_semi(p)
  | _ => false
  };

/* Keep the projection separate when typing its dot would extend the
   preceding token (e.g. 1.x). Layout and tightening must agree. */
let joins_dot = p =>
  switch (SpaceNormalize.last_token(p)) {
  | Some(token) => SpaceNormalize.joins(token, ".")
  | None => false
  };

/* The minus of a number: the two print as `-5`. Before another sign the
   space stays, since two adjacent minuses form a single operator. */
let is_unary_minus = (p: Piece.t): bool =>
  switch (p) {
  | Tile({ form: Form.Compound(UnaryMinus), _ }) => true
  | _ => false
  };

let is_unsigned_number = (p: Piece.t): bool =>
  switch (p) {
  | Tile({ form: Form.Tok(n), _ }) =>
    !Token.begins_with_potential_operator(n)
    && (Token.is_int(n) || Token.is_float(n))
  | _ => false
  };

/* Label binding = in records/labeled tuples (not ==) */
let is_label_eq = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) => Tile.is_tuple_label_eq(t)
  | _ => false
  };

/* Get precedence from an infix piece's left nib */
let infix_precedence = (p: Piece.t): option(int) =>
  switch (p) {
  | Tile(t) =>
    let (l, _) = Tile.nibs(t);
    switch (l.shape) {
    | Concave(prec) => Some(prec)
    | Convex => None
    };
  | _ => None
  };

/* Get effective precedence: infix ops + commas (for chain splitting) */
let piece_precedence = (p: Piece.t): option(int) =>
  if (is_infix(p)) {
    infix_precedence(p);
  } else if (Piece.is_comma(p)) {
    Some(Precedence.comma);
  } else {
    None;
  };

/* Find the loosest (highest int) precedence among operators in pieces */
let find_loosest_prec = (pieces: list(Piece.t)): option(int) =>
  List.filter_map(pieces, ~f=piece_precedence)
  |> List.max_elt(~compare=Int.compare);

/* Split pieces into operands at operators matching the given precedence.
   Returns (operands, operators) where len(operands) == len(operators) + 1. */
let split_infix_chain =
    (prec: int, pieces: list(Piece.t), tail: list(Piece.t))
    : (list(list(Piece.t)), list(Piece.t)) => {
  let rec go = (operands_rev, ops_rev, current_rev, pieces) =>
    switch (pieces) {
    | [] => (
        List.rev([List.rev_append(current_rev, tail), ...operands_rev]),
        List.rev(ops_rev),
      )
    | [p, ...rest] =>
      switch (piece_precedence(p)) {
      | Some(p_prec) when p_prec == prec =>
        go(
          [List.rev(current_rev), ...operands_rev],
          [p, ...ops_rev],
          [],
          rest,
        )
      | _ => go(operands_rev, ops_rev, [p, ...current_rev], rest)
      }
    };
  go([], [], [], pieces);
};

/* Single-token prefix operator (e.g., leading + in sum types) */
let is_single_prefix = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) => Tile.arity(t) == 1 && Mold.is_prefix_op(Tile.mold(t))
  | _ => false
  };

let is_compound_prefix = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) =>
    Tile.arity(t) >= 2
    && Tile.is_complete(t)
    && (
      switch (Tile.shapes(t)) {
      | (Convex, Concave(_)) => true
      | _ => false
      }
    )
  | _ => false
  };

/* A "trailing hole" is either an implicit empty hole (Convex Grout) or
   an explicit hole (Tile with label `?`). When one of these appears as
   the sole body of a block-like form (e.g., `let x = 1 in ?`), we emit
   a HardBreak before it so it lands on its own line. */
let is_trailing_hole = (p: Piece.t): bool =>
  switch (p) {
  | Grout({ shape: Convex, _ }) => true
  | Tile(t) when Tile.is_explicit_hole(t) => true
  | _ => false
  };

/* A "block form" is a compound expression whose layout naturally spans
   multiple lines: compound prefixes (let/fun/if/...) and compound operand
   forms ending in "end" (case/end, test/end, ...). We use
   this to decide when to force a HardBreak before an expression so that
   block-like expressions always land on their own line. */
let is_block_form = (p: Piece.t): bool =>
  is_compound_prefix(p)
  || (
    switch (p) {
    | Tile(t) =>
      Tile.is_complete(t)
      && Tile.is_multidelimiter(t)
      && Tile.ends_with_end(t)
    | _ => false
    }
  );

/* Does this segment start with a block-form piece (possibly after whitespace)?
   Used to decide whether to force a HardBreak before the segment. */
let segment_starts_with_block = (seg: Segment.t): bool =>
  switch (strip_whitespace(seg)) {
  | [p, ..._] => is_block_form(p)
  | [] => false
  };

/* Match opening parens/brackets/type-application for tighten_applications.
   After decomposition, closing shards (e.g., ")") should not match —
   we only want to tighten f (x) → f(x), not remove breaks before ")". */
let is_paren_or_bracket = (p: Piece.t): bool =>
  switch (p) {
  | Tile({
      form: Form.Compound(Parens | Ap | ListLit | ApExpTyp),
      shards,
      children,
      _,
    }) =>
    /* Complete tile (has children) or opening shard (index 0) */
    !List.is_empty(children) || shards == [0]
  /* nullary application: f() */
  | Tile(t) when Tile.is_empty_tuple_shaped(t) => true
  | _ => false
  };

let is_right_convex = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) =>
    switch (Tile.shapes(t)) {
    | (_, Convex) => true
    | _ => false
    }
  | Grout({ shape: Convex, _ }) => true
  | Projector(_) => true
  | _ => false
  };

/* Split pieces at the next case rule tile */
let split_at_next_rule =
    (pieces: list(Piece.t)): (list(Piece.t), list(Piece.t)) => {
  let rec go = (body_rev, pieces) =>
    switch (pieces) {
    | [] => (List.rev(body_rev), [])
    | [p, ..._] when Piece.is_case_rule(p) => (List.rev(body_rev), pieces)
    | [p, ...rest] => go([p, ...body_rev], rest)
    };
  go([], pieces);
};

/* What follows such a tile may still belong to it. */
let is_unclosed = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) => !List.is_empty(Tile.right_missing_shards(t))
  | Secondary(_)
  | Grout(_)
  | Projector(_) => false
  };

/* As in Skel, an incoming comma ends a tighter prefix (if, fun),
   but stays inside a looser one (let). */
let takes_comma = (p: Piece.t) =>
  switch (p) {
  | Tile(t) =>
    Nib.Shape.right_takes_operand(
      ~right=Precedence.comma,
      snd(Tile.shapes(t)),
    )
  | Secondary(_)
  | Grout(_)
  | Projector(_) => false
  };

let split_at_comma =
    (pieces: list(Piece.t))
    : option((list(Piece.t), Piece.t, list(Piece.t))) => {
  let rec go = (before_rev, pieces) =>
    switch (pieces) {
    | [] => None
    /* A comma beyond an unfinished opener may still belong to it.
       Leave it with the operand so its continuation nests there. */
    | [p, ..._] when is_unclosed(p) => None
    | [p, ...rest] when Piece.is_comma(p) =>
      Some((List.rev(before_rev), p, rest))
    | [p, ..._] when takes_comma(p) => None
    | [p, ...rest] => go([p, ...before_rev], rest)
    };
  go([], pieces);
};

/* === Doc construction from segment content === */

let piece_doc = (p: Piece.t): doc => Piece(p, piece_width(p));

/* A line no deeper than an unfinished tile can end its partition.
   Start its content on the same line, and nest any further breaks
   within that content. child_doc puts the next partition outside. */
let following = (p: Piece.t, rest: doc): doc =>
  Piece.is_complete(p)
    ? Cat(Break, Group(rest)) : Cat(Space, Nest(indent_unit, Group(rest)));

/* Build doc for a piece followed by trailing comments (Space-separated) */
let piece_with_comments = (p: Piece.t, comments: list(Piece.t)): doc =>
  List.fold_left(
    ~f=(acc, c) => Cat(acc, Cat(Space, piece_doc(c))),
    ~init=piece_doc(p),
    comments,
  );

/* The lines of a module's items that lack their `;`. As at a `;`, the hole there
   and a comment on its line stay with the item before. */
let split_at_items = (s: doc_context, child: Segment.t): list(Segment.t) => {
  let rec go = (lines, line, seg: Segment.t) =>
    switch (seg) {
    | [] => List.rev([List.rev(line), ...lines])
    | [Grout({ id, _ }) as hole, ...rest]
        when Id.Map.find(s.starts_item, id) == Some(true) =>
      let (gap, next) = List.split_while(rest, ~f=Piece.is_secondary);
      let is_trailing = p =>
        is_comment(p) && Id.Map.mem(s.trailing, Piece.id(p));
      let (after, comments) =
        List.split_while(List.rev(gap), ~f=p => !is_trailing(p));
      /* Print a missing separator with its item, before the first
         line note. Otherwise the saved marker would be swallowed by
         the note or become the first token on a standalone line. */
      let (before, item) = List.split_while(line, ~f=Piece.is_secondary);
      let (own, beside) = List.split_while(before, ~f=p => !is_trailing(p));
      let finish = line =>
        List.rev_append(line, [hole, ...List.rev(comments)]);
      let (beside, own) =
        if (List.exists(before, ~f=Piece.ends_line)) {
          let finished =
            List.rev_append(
              item,
              [hole, ...List.rev_append(beside, List.rev(comments))],
            );
          (finished, List.rev(own));
        } else if (List.exists(own, ~f=is_comment)) {
          (
            /* A marker after a block stays on that side of it. */
            List.rev_append(item, List.rev(beside)),
            finish(own),
          );
        } else {
          (finish(line), []);
        };
      let lines =
        List.exists(own, ~f=is_comment)
          ? [own, beside, ...lines] : [beside, ...lines];
      go(lines, after, next);
    | [p, ...rest] => go(lines, [p, ...line], rest)
    };
  go([], [], child);
};

/* Ask completion before stripping whitespace, including in a tile's
   children. A boundary ends the preceding form even when its two sides
   fit on one line. Give each side its own width decision. */
let rec child_doc = (s: doc_context, child: Segment.t): doc =>
  switch (split_at_items(s, child)) {
  | [_]
  | [] => partitions_doc(s, child)
  | lines =>
    lines
    |> List.map(~f=line => Group(partitions_doc(s, line)))
    |> List.intersperse(~sep=HardBreak)
    |> cats
  }

and partitions_doc = (s: doc_context, child: Segment.t): doc => {
  let part = seg =>
    switch (strip_whitespace(seg)) {
    /* Completion can drop a leading operator hole. A space after it
       would then indent the line and change which partition owns it. */
    | [Grout({ shape: Concave, _ }) as hole, ...rest] =>
      Cat(piece_doc(hole), Group(segment_to_doc(s, rest)))
    | pieces => segment_to_doc(s, pieces)
    };
  switch (CanonicalCompletion.partition_segment(child)) {
  | [] => Empty
  | [(_, _)] => part(child)
  | parts =>
    parts
    /* A newline before the closing shard can be a partition by itself.
       The enclosing form supplies its break. restore_breaks keeps any
       actual blank line before the shard. */
    |> List.filter_map(~f=((seg, _)) =>
         switch (part(seg)) {
         | Empty => None
         | doc => Some(Group(doc))
         }
       )
    |> List.intersperse(~sep=HardBreak)
    |> cats
  };
}

/* As in #3959, a rule starts a line regardless of how the scrutinee
   ends. An unfinished case has a bare opener in an existing partition. */
and case_body_doc = (render, s, pieces) =>
  switch (split_at_next_rule(pieces)) {
  | ([], _) => render(s, pieces)
  | (before, []) => Group(render(s, before))
  | (before, rules) =>
    /* A comment on its own line before the rule need not fit beside
       the scrutinee. Keep same-line comments with the preceding token. */
    let (gap, body) =
      List.split_while(List.rev(before), ~f=Piece.is_secondary);
    let (beside, own) =
      List.split_while(List.rev(gap), ~f=p =>
        !is_comment(p) || Id.Map.mem(s.trailing, Piece.id(p))
      );
    let head =
      switch (body, own) {
      | ([], _)
      | (_, []) => Group(render(s, before))
      | _ =>
        cats([
          Group(render(s, List.rev_append(body, beside))),
          HardBreak,
          render(s, own),
        ])
      };
    cats([head, HardBreak, render(s, rules)]);
  }

/* On-demand tile decomposition: when segment_to_doc encounters a tile
   with children, decompose it into shards + child segments and build
   a doc that interleaves keyword doc nodes with child docs. This lets
   the layout algorithm make coordinated decisions across tile boundaries.

   After layout, Segment.reassemble reconstructs the full tiles from
   the single-shard pieces in the output segment. */
and build_tile_doc = (s: doc_context, t: Tile.t, rest: list(Piece.t)): doc => {
  let triples = Tile.contained_children(t);
  let last_shard_idx = Tile.arity(t) - 1;
  /* Shard doc: extract a single shard from this tile as a doc node */
  let shard = i => piece_doc(Tile.to_piece(Tile.shard_of(t, i)));
  /* Build the body doc (content after the tile in the segment).
     For binding forms (let/type/theorem/in, filter/use-in) we always
     HardBreak before the body so the expression after a trailing `in`
     lands on its own line. seg_loop already separated outer commas. */
  let body_doc = (~in_on_own_line=false, is_binding): doc =>
    switch (rest) {
    | [] => Empty
    /* Single trailing hole body: always break onto its own line */
    | [p] when is_trailing_hole(p) => cats([HardBreak, piece_doc(p)])
    | _ when is_binding =>
      /* keep trailing comments on the `in` line: `... in # 1` */
      let (comments, rest_after) = absorb_comments(s.trailing, rest);
      let comment_suffix =
        List.fold_left(
          ~f=(acc, c) => Cat(acc, cats([Space, piece_doc(c)])),
          ~init=Empty,
          comments,
        );
      switch (rest_after) {
      | [] => comment_suffix
      | _ when in_on_own_line && List.is_empty(comments) =>
        /* The note has already made a fresh line for the body. */
        Group(cats([Break, Group(segment_to_doc(s, rest_after))]))
      | _ =>
        cats([
          comment_suffix,
          HardBreak,
          Group(segment_to_doc(s, rest_after)),
        ])
      };
    | _ => Group(cats([Break, Group(segment_to_doc(s, rest))]))
    };

  /* Ordinary and hanging delimiters share the same interior. Multiple
     module items always get separate lines. Keep comma sequences vertical
     when the delimiters break, but let a single entry fit independently. */
  let delimited_body = (tile: Tile.t, body) => {
    let { edge, soft_semis } = delimited_breaks(tile, body);
    let inner = child_doc(with_soft_semis(s, soft_semis), body);
    let content =
      switch (inner) {
      | Empty => Empty
      | _ when !soft_semis || List.exists(body, ~f=Piece.is_comma) => inner
      | _ => Group(inner)
      };
    (edge, content);
  };

  /* Try hanging delimiter: when content is a single paren/bracket,
     keep the opener on the current line with SoftBreaks for content.
     Returns None if hanging doesn't apply. */
  let try_hanging_delim =
      (content: list(Piece.t), ~suffix: doc=Empty, ()): option(doc) =>
    switch (content) {
    | [
        Tile(
          { form: Form.Compound(Parens | Ap | ListLit | ModBody), _ } as dt,
        ),
      ]
        when s.settings.hanging_delimiters && !List.is_empty(dt.children) =>
      let open_s = Tile.to_piece(Tile.shard_of(dt, 0));
      let close_s = Tile.to_piece(Tile.shard_of(dt, Tile.arity(dt) - 1));
      switch (Tile.contained_children(dt)) {
      | [(_, inner_child, _)] =>
        let (edge, inner) = delimited_body(dt, inner_child);
        Some(
          Group(
            cats([
              piece_doc(open_s),
              Nest(indent_unit, cats([edge, inner])),
              edge,
              piece_doc(close_s),
              suffix,
            ]),
          ),
        );
      | _ => None
      };
    | _ => None
    };

  let tile_with_rest = (tile_doc: doc): doc =>
    switch (rest) {
    | [] => tile_doc
    | _ =>
      cats([
        tile_doc,
        following(Tile.to_piece(t), segment_to_doc(s, rest)),
      ])
    };

  /* Use the actual shards on both sides of each child. A partial tile
     may start in the middle of its label or lack its final delimiter. */
  let interleave = (before, after) => {
    let children =
      List.map(triples, ~f=((_, child, right)) =>
        cats([
          before,
          Nest(indent_unit, Group(child_doc(s, child))),
          after,
          piece_doc(Tile.to_piece(right)),
        ])
      );
    cats([shard(Tile.l_shard(t)), ...children]);
  };
  let fallback = () => {
    /* Keep partial headers together even when the body breaks. Punctuation
       alone (as in a substitution) does not need keyword spacing. */
    let gap =
      List.exists(Tile.label(t), ~f=SpaceNormalize.spaced(~sort=t.sort))
        ? Space : Empty;
    tile_with_rest(Group(interleave(gap, gap)));
  };

  switch (t.form) {
  /* Definition forms: let/=/in, type/=/in, theorem/=/in, module/=/in */
  | _ when Tile.is_definition_form(t) =>
    switch (triples) {
    | [(_, pat_child, _), (_, binding_child, _)] =>
      let prefix =
        cats([
          shard(0),
          Space,
          Group(child_doc(s, pat_child)),
          Space,
          shard(1),
        ]);
      /* Hanging style: let x = (\n...\n) in
         Otherwise:      let x =\n  (...) in */
      let binding_content = strip_whitespace(binding_child);
      let in_suffix = cats([Space, shard(last_shard_idx)]);
      /* Hanging lambda: keep `= fun ... ->` on the binding line when
         prefix + fun header fit the width budget (static decision —
         the greedy fits lookahead cannot express this preference
         without collapsing the params group). The body then breaks
         after the arrow; a short whole binding still inlines via the
         enclosing group. */
      let hang_header =
        switch (List.drop_while(binding_child, ~f=Piece.is_whitespace)) {
        | [Tile(ft), ...fun_body]
            when
              Tile.is_prefix_arrow_form(ft)
              && List.length(ft.children) == 1
              && !s.settings.break_fun_params
              && Tile.is_complete(ft) =>
          let header =
            cats([
              piece_doc(Tile.to_piece(Tile.shard_of(ft, 0))),
              Space,
              Group(child_doc(s, List.hd_exn(ft.children))),
              Space,
              piece_doc(
                Tile.to_piece(Tile.shard_of(ft, Tile.arity(ft) - 1)),
              ),
            ]);
          flat_width(cats([prefix, Space, header])) <= s.settings.width - 15
            ? Some((header, fun_body)) : None;
        | _ => None
        };
      let binding_doc =
        switch (try_hanging_delim(binding_content, ~suffix=in_suffix, ())) {
        | Some(hanging) => cats([Space, hanging])
        | None =>
          switch (hang_header) {
          | Some((header, fun_body)) =>
            cats([
              Space,
              header,
              Nest(
                indent_unit,
                cats([Break, Group(child_doc(s, fun_body))]),
              ),
              in_suffix,
            ])
          | None =>
            cats([
              Nest(
                indent_unit,
                cats([Break, Group(child_doc(s, binding_child))]),
              ),
              in_suffix,
            ])
          }
        };
      let let_in_doc = Group(cats([prefix, binding_doc]));
      let in_on_own_line =
        Option.exists(List.last(binding_content), ~f=Piece.ends_line);
      Group(cats([let_in_doc, body_doc(~in_on_own_line, true)]));
    | _ => fallback()
    }

  /* if/then/else */
  | Form.Compound(If) =>
    switch (triples) {
    | [(_, cond_child, _), (_, conseq_child, _)] =>
      /* If conseq is a block-like expression (let/case/fun/if/...), force
         a HardBreak after `then` so the block lands on its own line, and
         indent the body. Otherwise keep `then <conseq>` on one line. */
      let conseq_starts_block = segment_starts_with_block(conseq_child);
      let then_sep = conseq_starts_block ? HardBreak : Space;
      let conseq_inner =
        cats([then_sep, Group(child_doc(s, conseq_child))]);
      let conseq_doc =
        conseq_starts_block ? Nest(indent_unit, conseq_inner) : conseq_inner;
      /* Alt: indent if block form (else <block>). Included inside the
         tile_doc Group so its HardBreak (when block) forces the whole
         if/then/else to break, not just the alt. */
      let alt_doc =
        switch (rest) {
        | [] => Empty
        | _ =>
          let alt_starts_block = segment_starts_with_block(rest);
          let alt_sep = alt_starts_block ? HardBreak : Space;
          let alt_inner = cats([alt_sep, Group(segment_to_doc(s, rest))]);
          alt_starts_block ? Nest(indent_unit, alt_inner) : alt_inner;
        };
      let tile_doc =
        Group(
          cats([
            shard(0),
            Space,
            Group(child_doc(s, cond_child)),
            Break,
            shard(1),
            conseq_doc,
            Break,
            shard(last_shard_idx),
            alt_doc,
          ]),
        );
      tile_doc;
    | _ => fallback()
    }

  /* Prefix arrow forms: fun/->, fix/->, typfun/->, poly/->, forall/->, rec/-> */
  | _ when Tile.is_prefix_arrow_form(t) =>
    switch (triples) {
    | [(_, param_child, _)] =>
      let param_doc = child_doc(s, param_child);
      let header =
        cats([shard(0), Space, param_doc, Space, shard(last_shard_idx)]);
      if (s.settings.break_fun_params) {
        cats([header, body_doc(false)]);
      } else {
        switch (rest) {
        | [] => Group(header)
        | [p] when is_trailing_hole(p) =>
          cats([
            Group(header),
            Nest(indent_unit, cats([HardBreak, piece_doc(p)])),
          ])
        | _ =>
          switch (try_hanging_delim(rest, ())) {
          | Some(hanging) => Group(cats([Group(header), Space, hanging]))
          | None =>
            Group(
              cats([
                Group(header),
                Nest(
                  indent_unit,
                  cats([Break, Group(segment_to_doc(s, rest))]),
                ),
              ]),
            )
          }
        };
      };
    | _ => fallback()
    }

  /* Delimiter pairs: (...), [...], {...} */
  | Form.Compound(Parens | Ap | ListLit | ModBody) =>
    switch (triples) {
    | [(_, content_child, _)] =>
      let (edge, inner) = delimited_body(t, content_child);
      let delim_doc =
        switch (inner) {
        | Empty => cats([shard(0), shard(last_shard_idx)])
        | _ =>
          Group(
            cats([
              shard(0),
              Nest(indent_unit, cats([edge, inner])),
              edge,
              shard(last_shard_idx),
            ]),
          )
        };
      switch (rest) {
      | [] => delim_doc
      | [next, ..._] when is_paren_or_bracket(next) =>
        /* curried application: (f)(x) stays attached */
        cats([delim_doc, segment_to_doc(s, rest)])
      | _ => cats([delim_doc, Break, Group(segment_to_doc(s, rest))])
      };
    | _ => fallback()
    }

  /* Type application: @<...> — tight delimiters, no internal spacing */
  | Form.Compound(ApExpTyp) =>
    switch (triples) {
    | [(_, content_child, _)] =>
      let inner = child_doc(s, content_child);
      let delim_doc = cats([shard(0), inner, shard(last_shard_idx)]);
      switch (rest) {
      | [] => delim_doc
      | [next, ..._] when is_paren_or_bracket(next) =>
        /* application args stay attached: f@<T>(x), f@<T>@<U> */
        cats([delim_doc, segment_to_doc(s, rest)])
      | _ => cats([delim_doc, Break, Group(segment_to_doc(s, rest))])
      };
    | _ => fallback()
    }

  /* case/end */
  | Form.Compound(Case) =>
    switch (triples) {
    | [(_, body_child, _)] =>
      let inner = case_body_doc(child_doc, s, body_child);
      let tile_doc =
        Group(
          cats([shard(0), Space, inner, Break, shard(last_shard_idx)]),
        );
      tile_with_rest(tile_doc);
    | _ => fallback()
    }

  /* test/end: flat when it fits; otherwise break after "test" with
     "end" trailing the last body line */
  | Form.Compound(Test) =>
    switch (triples) {
    | [(_, body_child, _)] =>
      let inner = child_doc(s, body_child);
      let tile_doc =
        Group(
          cats([
            shard(0),
            Nest(
              indent_unit,
              cats([
                Break,
                Group(cats([inner, Space, shard(last_shard_idx)])),
              ]),
            ),
          ]),
        );
      tile_with_rest(tile_doc);
    | _ => fallback()
    }

  /* hint/test/end: hint message on first line, test on own line, end trails body */
  | Form.Compound(HintedTest) =>
    switch (triples) {
    | [(_, msg_child, _), (_, body_child, _)] =>
      let msg = Group(child_doc(s, msg_child));
      let inner = child_doc(s, body_child);
      let tile_doc =
        cats([
          shard(0),
          Space,
          msg,
          HardBreak,
          shard(1),
          Nest(
            indent_unit,
            cats([
              HardBreak,
              Group(cats([inner, Space, shard(last_shard_idx)])),
            ]),
          ),
        ]);
      tile_with_rest(tile_doc);
    | _ => fallback()
    }

  /* Other operand forms ending in "end". Same treatment as case/end
     (Space after keyword, Break before end). */
  | _ when Tile.ends_with_end(t) =>
    switch (triples) {
    | [(_, body_child, _)] =>
      let inner = Group(child_doc(s, body_child));
      let tile_doc =
        Group(
          cats([shard(0), Space, inner, Break, shard(last_shard_idx)]),
        );
      tile_with_rest(tile_doc);
    | _ => fallback()
    }

  /* Rule |/=> (case rule tiles with children) */
  | Form.Compound(Rule) =>
    switch (triples) {
    | [(_, pat_child, _)] =>
      cats([
        shard(0),
        Space,
        child_doc(s, pat_child),
        Space,
        shard(last_shard_idx),
      ])
    | _ => piece_doc(Tile.to_piece(t))
    }

  /* Filter/use forms: hide/eval/pause/debug/use expr in body.
     Simple binding-like prefix: chains with HardBreak like let-chains. */
  | _ when Tile.ends_with_in(t) =>
    switch (triples) {
    | [(_, expr_child, _)] =>
      let tile_doc =
        Group(
          cats([
            shard(0),
            Space,
            Group(child_doc(s, expr_child)),
            Space,
            shard(last_shard_idx),
          ]),
        );
      Group(cats([tile_doc, body_doc(true)]));
    | _ => fallback()
    }

  /* Prefix binding forms with no trailing delimiter (module items
     let/= and type/=): header stays together, body nests after = */
  | Form.Compound(ModLet | ModType | ModuleMod) =>
    switch (triples) {
    | [(_, pat_child, _)] =>
      let prefix =
        cats([
          shard(0),
          Space,
          Group(child_doc(s, pat_child)),
          Space,
          shard(1),
        ]);
      switch (rest) {
      | [] => Group(prefix)
      | _ =>
        switch (try_hanging_delim(rest, ())) {
        | Some(hanging) => Group(cats([prefix, Space, hanging]))
        | None =>
          Group(
            cats([
              prefix,
              Nest(
                indent_unit,
                cats([Break, Group(segment_to_doc(s, rest))]),
              ),
            ]),
          )
        }
      };
    | _ => fallback()
    }

  | _ when !Tile.is_complete(t) => fallback()

  /* Generic multi-keyword tile: interleave shards and children with Break.
     Children get Nest so multi-line children indent relative to keywords. */
  | _ =>
    let tile_doc = interleave(Space, Break);
    switch (rest) {
    | [] => tile_doc
    | _ => cats([tile_doc, body_doc(false)])
    };
  };
}

/* Group a semi tail only when it is the final (semi-less) item: the
   trailing item needs its own group (else its infix chains inherit the
   broken mode), but grouping a tail that still contains semis would
   let multiple items re-pack onto one line mid-block */
and semi_tail_doc = (s: doc_context, after: list(Piece.t)): doc => {
  let has_semi = List.exists(~f=Piece.is_semi, after);
  has_semi ? segment_to_doc(s, after) : Group(segment_to_doc(s, after));
}

/* Split at the first top-level semicolon, but only when the item
   before it has 2+ pieces (single-piece items keep their specialized
   handling below) */
and split_at_semi_multi =
    (ps: list(Piece.t)): option((list(Piece.t), Piece.t, list(Piece.t))) => {
  let rec go = (acc, ps: list(Piece.t)) =>
    switch (ps) {
    | [] => None
    /* As in split_at_comma: what follows the semicolon may still belong to
       the unfinished opener, and has to stay deeper than it. */
    | [p, ..._] when is_unclosed(p) => None
    | [p, ...rest] when Piece.is_semi(p) =>
      List.length(acc) >= 2 ? Some((List.rev(acc), p, rest)) : None
    | [p, ...rest] => go([p, ...acc], rest)
    };
  go([], ps);
}

/* Build a doc from a list of content pieces (whitespace already stripped).
   Uses all-or-nothing for infix/comma chains, waterfall for compound forms.
   Tiles with children are decomposed on-demand via build_tile_doc.

   Implemented as a tail-recursive loop (seg_loop): branches whose doc is
   <prefix> ⧺ <doc of rest> push the prefix onto a reversed accumulator
   and tail-call, so segment length (e.g. the long comma chains of large
   list/tuple values) doesn't grow the call stack under js_of_ocaml.
   seg_finish folds the accumulator back into the right-nested Cat spine
   the naive recursion would have built. Branches that wrap the remainder
   in Group (waterfall layout) still recurse, but their depth is bounded
   by term nesting rather than segment length. */
and segment_to_doc = (s: doc_context, pieces: list(Piece.t)): doc =>
  seg_loop(s, [], pieces)

/* Wrap accumulated prefix docs (reversed) around the terminal doc */
and seg_finish = (acc_rev: list(doc), last: doc): doc =>
  List.fold_left(~f=(acc, d) => Cat(d, acc), ~init=last, acc_rev)

/* Keep the comma and its trailing comments with the preceding item.
   Keep comma breaks together, but fit the final item on its own line. */
and after_comma = (s, acc_rev, item, comma, rest) => {
  let (comments, rest) = absorb_comments(s.trailing, rest);
  let left = Cat(item, piece_with_comments(comma, comments));
  switch (rest) {
  | [] => seg_finish(acc_rev, left)
  | _ when List.exists(rest, ~f=Piece.is_comma) =>
    seg_loop(s, [Cat(left, Break), ...acc_rev], rest)
  | _ =>
    seg_finish(
      acc_rev,
      cats([left, Break, Group(segment_to_doc(s, rest))]),
    )
  };
}

and seg_loop =
    (s: doc_context, acc_rev: list(doc), pieces: list(Piece.t)): doc =>
  switch (pieces) {
  | [] => seg_finish(acc_rev, Empty)
  | [p] =>
    switch (p) {
    /* Single tile with children: decompose */
    | Tile(t) when !List.is_empty(t.children) =>
      seg_finish(acc_rev, build_tile_doc(s, t, []))
    | _ => seg_finish(acc_rev, piece_doc(p))
    }

  /* Semicolon sequence with a multi-piece item: the item is an
     independent layout group, so hard breaks after later semis can't
     force it to explode. (Without this, the first tile's body-doc
     swallows the whole remaining item list.) */
  | _ when Option.is_some(split_at_semi_multi(pieces)) =>
    let (item, semi, after) = Option.value_exn(split_at_semi_multi(pieces));
    seg_finish(
      acc_rev,
      cats([
        Group(segment_to_doc(s, item)),
        piece_doc(semi),
        switch (after) {
        | [] => Empty
        | _ =>
          cats([
            s.settings.soft_semis ? Break : HardBreak,
            semi_tail_doc(s, after),
          ])
        },
      ]),
    );

  /* Piece followed by semicolon: keep semi with left operand; break is
     soft inside braces (soft_semis), hard at top level. A final semi-less
     tail gets its own Group (semi_tail_doc, inlined to keep the semi
     chain tail-recursive). */
  | [p, semi, ...rest] when Piece.is_semi(semi) =>
    let left = cats([segment_to_doc(s, [p]), piece_doc(semi)]);
    let brk = s.settings.soft_semis ? Break : HardBreak;
    switch (rest) {
    | [] => seg_finish(acc_rev, left)
    | _ when List.exists(~f=Piece.is_semi, rest) =>
      seg_loop(s, [Cat(left, brk), ...acc_rev], rest)
    | _ =>
      seg_finish(
        acc_rev,
        cats([left, brk, Group(segment_to_doc(s, rest))]),
      )
    };

  /* Semicolon at start: hard break after */
  | [p, ...rest] when Piece.is_semi(p) =>
    seg_finish(
      acc_rev,
      cats([piece_doc(p), HardBreak, Group(segment_to_doc(s, rest))]),
    )

  | [p, comma, ...rest] when Piece.is_comma(comma) =>
    after_comma(s, acc_rev, segment_to_doc(s, [p]), comma, rest)

  /* Case rule (|...=>): group rule with its body, HardBreak between rules
     so case rules always appear on separate lines */
  | [p, ...rest] when Piece.is_case_rule(p) =>
    let (body, remaining) = split_at_next_rule(rest);
    let body_doc =
      switch (body) {
      | [] => Empty
      | _ =>
        Nest(indent_unit, cats([Break, Group(segment_to_doc(s, body))]))
      };
    let header = Group(segment_to_doc(s, [p]));
    let rule_doc = Group(cats([header, body_doc]));
    switch (remaining) {
    | [] => seg_finish(acc_rev, rule_doc)
    | _ => seg_loop(s, [Cat(rule_doc, HardBreak), ...acc_rev], remaining)
    };

  /* Keep a projection on one line, while formatting compound left operands
     such as tuples and modules via segment_to_doc. */
  | [p, op, ...rest] when is_infix(op) && Piece.is_dot(op) =>
    let sep = joins_dot(p) ? Space : Empty;
    seg_loop(
      s,
      [cats([segment_to_doc(s, [p]), sep, piece_doc(op)]), ...acc_rev],
      rest,
    );

  /* Infix operator: precedence-aware chain splitting.
     Find the loosest operator, split the whole expression there,
     and wrap each operand in a Group so tight sub-expressions stay flat. */
  | [p, op, ...rest] when is_infix(op) && Piece.is_complete(p) =>
    /* Neither an unfinished call nor a looser binding lets its commas
       split the surrounding chain, even after a label's equals sign. */
    let (chain, tail) =
      List.split_while(pieces, ~f=p =>
        Piece.is_complete(p) && (Piece.is_comma(p) || !takes_comma(p))
      );
    let chain_doc =
      switch (find_loosest_prec(chain)) {
      | Some(prec) =>
        let (operands, operators) = split_infix_chain(prec, chain, tail);
        build_infix_chain_doc(s, operands, operators);
      | None =>
        cats([
          piece_doc(p),
          Break,
          piece_doc(op),
          switch (rest) {
          | [] => Empty
          | _ => cats([Space, segment_to_doc(s, rest)])
          },
        ])
      };
    seg_finish(acc_rev, chain_doc);

  /* Tile with children: decompose on-demand */
  | [Tile(t) as p, ...rest] when !List.is_empty(t.children) =>
    let split = is_compound_prefix(p) ? split_at_comma(pieces) : None;
    switch (split) {
    | None => seg_finish(acc_rev, build_tile_doc(s, t, rest))
    | Some((item, comma, after)) =>
      after_comma(s, acc_rev, segment_to_doc(s, item), comma, after)
    };

  /* The sign hugs the digits in a number. */
  | [minus, number, ...rest]
      when is_unary_minus(minus) && is_unsigned_number(number) =>
    seg_loop(s, [piece_doc(minus), ...acc_rev], [number, ...rest])

  /* Single-token prefix (leading +): keep attached via Space */
  | [p, ...rest] when is_single_prefix(p) =>
    seg_loop(s, [Cat(piece_doc(p), Space), ...acc_rev], rest)

  /* Infix operator at start of piece list (e.g., + between sum type
     constructors after preceding piece was processed): keep attached
     to the following piece with Space, since there's nothing to its left. */
  | [p, ...rest] when is_infix(p) =>
    seg_loop(s, [Cat(piece_doc(p), Space), ...acc_rev], rest)

  /* Default: space between pieces, Group for independent breaking.
     Trailing comments stay attached to the preceding piece.
     HardBreak before case rules so they always start on a new line.
     Application tightening: when a right-convex piece is followed by
     a paren/bracket, concatenate directly (no Break) so layout sees
     the correct combined width (e.g., RecordHarvest(Harvest) as a unit). */
  | [p, ...rest] =>
    let (comments, rest_after) =
      if (is_comment(p)) {
        (
          /* Don't absorb: standalone comment shouldn't grab following comments */
          [],
          rest,
        );
      } else {
        absorb_comments(s.trailing, rest);
      };
    let p_doc = piece_with_comments(p, comments);
    switch (rest_after) {
    | [] => seg_finish(acc_rev, p_doc)
    | _ when is_comment(p) =>
      /* a standalone comment owns its line */
      seg_finish(
        acc_rev,
        cats([p_doc, HardBreak, Group(segment_to_doc(s, rest_after))]),
      )
    | [next, ..._] when Piece.is_case_rule(next) =>
      seg_loop(s, [Cat(p_doc, HardBreak), ...acc_rev], rest_after)
    | [next, ..._] when is_right_convex(p) && is_paren_or_bracket(next) =>
      seg_loop(s, [p_doc, ...acc_rev], rest_after)
    | _ =>
      let tail =
        Segment.is_open_case(p)
          ? case_body_doc(segment_to_doc, s, rest_after)
          : segment_to_doc(s, rest_after);
      seg_finish(acc_rev, Cat(p_doc, following(p, tail)));
    };
  }

/* Build doc for an infix chain: operands joined by Break+op+Space.
   Comma operators stay with the left operand (trailing comma style).
   Label = operators stay with the left operand (break before value).
   Leading comments in each operand are moved to the preceding line
   so that trailing comments stay with their code (e.g., after commas). */
and build_infix_chain_doc =
    (
      s: doc_context,
      operands: list(list(Piece.t)),
      operators: list(Piece.t),
    )
    : doc =>
  switch (operands) {
  | [] => Empty
  | [first, ...rest_operands] =>
    let first_doc = Group(segment_to_doc(s, first));
    /* Fill mode for long non-comma chains (e.g. wide sum types): the
       all-or-nothing layout below would put one operand per line, so
       instead pack greedily. Leave room for indentation when packing,
       but use Break so a chain that fits in full can still go flat. */
    /* Fill only operator chains where breaking mid-chain reads well
       (sums, arithmetic, arrows); never split label = value, x : T,
       or comma sequences */
    let no_fill = (op: Piece.t) =>
      Piece.is_comma(op)
      || is_label_eq(op)
      || (
        switch (op) {
        | Tile(t) => Tile.has_label(t, ["="]) || Tile.has_label(t, [":"])
        | _ => false
        }
      );
    let is_comma_chain = List.exists(~f=no_fill, operators);
    /* Absorb leading comments from the next operand and keep them
       on the previous line (after the operator/comma). This preserves
       trailing comment style: `x, # comment\ny` instead of `x,\n# comment\ny`.
       Each operand's doc is built once: twice would double the work at
       every level of nesting. */
    let steps =
      List.map2_exn(
        operators,
        rest_operands,
        ~f=(op, operand) => {
          let (comments, operand) = absorb_comments(s.trailing, operand);
          let op_doc = piece_with_comments(op, comments);
          (op, op_doc, operand, Group(segment_to_doc(s, operand)));
        },
      );
    let step_width = ((_, op_doc, _, operand_doc)) =>
      flat_width(op_doc) + flat_width(operand_doc) + 2;
    let chain_w =
      flat_width(first_doc) + List.sum((module Int), steps, ~f=step_width);
    let budget = s.settings.width - 8;
    if (!is_comma_chain && chain_w > budget) {
      let (doc, _) =
        List.fold_left(
          ~f=
            ((acc, line_w), (_, op_doc, _, operand_doc) as step) => {
              let step_w = step_width(step);
              line_w + step_w > budget
                ? (cats([acc, Break, op_doc, Space, operand_doc]), step_w)
                : (
                  cats([acc, Space, op_doc, Space, operand_doc]),
                  line_w + step_w,
                );
            },
          ~init=(first_doc, flat_width(first_doc)),
          steps,
        );
      doc;
    } else {
      let join = (acc, (op, op_doc, operand: list(Piece.t), operand_doc)) => {
        /* An operand that is a single delimited tile hangs: keep
           the operator on the current line and let the delimiters
           break internally (`module M : {` ... `} = {` ... `}`,
           `... == {` ... `} end`) */
        let hangable =
          switch (operand) {
          | [Tile({ form: Form.Compound(ModBody), children, _ })]
              when !List.is_empty(children) =>
            true
          | _ => false
          };
        if (Piece.is_comma(op)) {
          cats([acc, op_doc, Break, operand_doc]);
        } else if (is_label_eq(op)) {
          cats([acc, Space, op_doc, Break, operand_doc]);
        } else if (hangable) {
          cats([acc, Space, op_doc, Space, operand_doc]);
        } else {
          cats([acc, Break, op_doc, Space, operand_doc]);
        };
      };
      List.fold_left(steps, ~init=first_doc, ~f=join);
    };
  };

/* === Post-processing: tight function application === */

/* Remove spaces/newlines between convex-right pieces and following parens/brackets.
   e.g., f (5) → f(5), f\n(5) → f(5), but let x = 5 in (x) stays unchanged.
   Also remove spaces around dot accessor: g . width → g.width
   Tail-recursive (reversed accumulator) so output length doesn't
   grow the call stack. */
let tighten_applications = (outputs: list(output)): list(output) => {
  let rec go = (acc, outputs) =>
    switch (outputs) {
    | [OPiece(prev), OSpace, OPiece(next), ...rest]
        when is_right_convex(prev) && is_paren_or_bracket(next) =>
      go([OPiece(prev), ...acc], [OPiece(next), ...rest])
    | [OPiece(prev), ONewline, OPiece(next), ...rest]
        when is_right_convex(prev) && is_paren_or_bracket(next) =>
      go([OPiece(prev), ...acc], [OPiece(next), ...rest])
    /* Remove space before dot */
    | [OPiece(prev), OSpace, OPiece(dot), ...rest]
        when Piece.is_dot(dot) && !joins_dot(prev) =>
      go([OPiece(prev), ...acc], [OPiece(dot), ...rest])
    /* Remove space after dot */
    | [OPiece(dot), OSpace, OPiece(next), ...rest] when Piece.is_dot(dot) =>
      go([OPiece(dot), ...acc], [OPiece(next), ...rest])
    | [out, ...rest] => go([out, ...acc], rest)
    | [] => List.rev(acc)
    };
  go([], outputs);
};

/* A new line at a hole among a module's pieces would start an item, with
   comments between them too (Segment.is_item_gap). */
let keep_items = (s: doc_context, outputs: list(output)): list(output) => {
  let hole = (out: output) =>
    switch (out) {
    | OPiece(p) => Id.Map.find(s.starts_item, Piece.id(p))
    | OSpace
    | ONewline => None
    };
  let is_space = out => out == OSpace;
  let beside_comments = outputs =>
    List.find(outputs, ~f=out =>
      switch (out) {
      | OPiece(p) => !Piece.is_secondary(p)
      | OSpace
      | ONewline => false
      }
    )
    |> Option.bind(~f=hole);
  let rec go = (acc, outputs) =>
    switch (outputs) {
    | [ONewline, ...rest] =>
      let (indent, next) = List.split_while(rest, ~f=is_space);
      let starts_no_item =
        beside_comments(acc) == Some(false)
        || beside_comments(next) == Some(false)
        /* The hole for a `;` stays on the line of the item before it. */
        || Option.is_some(Option.bind(List.hd(next), ~f=hole));
      starts_no_item
        ? go([OSpace, ...List.drop_while(acc, ~f=is_space)], next)
        : go(List.rev_append(indent, [ONewline, ...acc]), next);
    | [out, ...rest] => go([out, ...acc], rest)
    | [] => List.rev(acc)
    };
  go([], outputs);
};

/* === Main formatting === */

/* Take out the whitespace between each minus and its number before layout.
   Widths count the whitespace inside a tile, so left in, it would make the
   next Format measure less than this one and break lines elsewhere. */
let hug_signs: Segment.t => Segment.t =
  Segment.map_deep(seg =>
    List.fold_right(seg, ~init=[], ~f=(p, after) =>
      if (is_unary_minus(p)) {
        switch (List.drop_while(after, ~f=Piece.is_whitespace)) {
        | [n, ..._] as next when is_unsigned_number(n) => [p, ...next]
        | _ => [p, ...after]
        };
      } else {
        [p, ...after];
      }
    )
  );

let format_segment = (~settings: settings, seg: Segment.t): Segment.t => {
  /* Step 1: Detect blank lines in original segment before stripping */
  let starts_item = Id.Map.of_list(item_holes(seg));
  let (blank_lines, trailing, blank_end) =
    classify_breaks(~starts_item, seg);

  /* Step 2: Strip whitespace, build doc */
  let context = {
    settings,
    trailing,
    starts_item,
  };
  let doc = Group(child_doc(context, hug_signs(seg)));
  /* Step 3: Layout */
  let outputs = layout(settings.width, 0, [(0, Breaking, doc)]);
  /* Step 4: Post-process (holes among items, tight application) */
  let outputs = outputs |> keep_items(context) |> tighten_applications;
  /* Step 5: Convert to segment */
  let apart = lazy(shards_apart(seg));
  let was_apart = p =>
    List.mem(
      Id.Map.find_multi(Lazy.force(apart), Piece.id(p)),
      shard_index(p),
      ~equal=Int.equal,
    );
  let seg = output_to_segment(~was_apart, outputs);
  /* Step 6: Restore blank lines and standalone comments */
  let seg = restore_breaks(blank_lines, trailing, blank_end, seg);
  /* Step 7: Reassemble tiles from single-shard pieces */
  Segment.reassemble(seg);
};

/* A new break or different indentation can *create* a boundary. Missing
   openers also depend on lines within a partition. Check the completed
   pieces that MakeTerm would see, including nested tiles and hole shapes.
   Grout.equal already disregards the fresh ids from regrouting. The lines
   that start an item in a module without its closing brace are known only in
   the completed pieces, so they are compared as well. */
let same_completion = (seg1, seg2) => {
  let completed = seg => CanonicalCompletion.for_make_term(seg).completed_seg;
  let pieces =
    Segment.map_deep(
      List.filter(~f=(p: Piece.t) =>
        switch (p) {
        /* Layout keeps every comment. Only its place beside a completed
           closer can change, which nobody reads. */
        | Secondary(_) => false
        | Tile(_)
        | Grout(_)
        | Projector(_) => true
        }
      ),
    );
  let item_lines = seg => List.map(item_holes(seg), ~f=snd);
  let (seg1, seg2) = (completed(seg1), completed(seg2));
  Segment.equal(pieces(seg1), pieces(seg2))
  && List.equal(Bool.equal, item_lines(seg1), item_lines(seg2));
};

/* Check the actual result of the command, including any movement of
   comment lines. Finished syntax does not depend on the line breaks, but for
   those at a hole among a module's pieces. */
let try_layout = (~segment, render, input) => {
  let seg = segment(input);
  let out = render(input);
  if (Segment.deep_tile_complete(seg) && List.is_empty(item_holes(seg))) {
    Some(out);
  } else {
    /* The indent of a contentless line, for example, can change which
       partition owns a hole without changing the completed program. Use
       the proposed lines only if they are themselves stable. */
    let layout =
      Segment.map_deep(
        List.map(~f=(p: Piece.t) =>
          switch (p) {
          | Secondary(w) =>
            Piece.Secondary({
              ...w,
              id: Id.invalid,
            })
          | Tile(_)
          | Grout(_)
          | Projector(_) => p
          }
        ),
      );
    let proposed = segment(out);
    if (same_completion(seg, proposed)
        && Segment.equal(layout(proposed), layout(segment(render(out))))) {
      Some(out);
    } else {
      None;
    };
  };
};

/* Main entry point: pretty-print a segment to fit within width columns */
let try_prettify =
    (~width: option(int)=?, ~settings=default_settings, seg: Segment.t)
    : option(Segment.t) => {
  let width = Option.value(width, ~default=settings.width);
  let render = seg => {
    let out =
      format_segment(
        ~settings={
          ...settings,
          width,
        },
        seg,
      );
    Indentation.fix_indentation_in_segment(Indentation.level_map(out), out)
    |> Indentation.follow_comments(~before=Indentation.comment_columns(seg));
  };
  try_layout(~segment=Fn.id, render, seg);
};

let prettify = (~width=?, ~settings=?, seg) =>
  try_prettify(~width?, ~settings?, seg) |> Option.value(~default=seg);

/* === One line === */

/* Whether prettify, where nothing has to break, puts a space between two
   neighbors in a segment. */
let spaced = (prev: Piece.t, next: Piece.t): bool =>
  !(
    is_unary_minus(prev)
    && is_unsigned_number(next)
    || Piece.is_comma(next)
    || Piece.is_semi(next)
    || Piece.is_dot(next)
    || Piece.is_dot(prev)
    /* applied to what is in the brackets */
    || is_right_convex(prev)
    && is_paren_or_bracket(next)
  );

/* The segment as prettify gives it where nothing has to break, and with a
   space for each break it always makes. One walk, as nothing has to be fitted:
   a doc would look through the rest of a segment at each `let`, which is
   quadratic for a chain of them. A token's own line breaks, a string's, are
   all that remain. */
let rec on_one_line = (seg: Segment.t): Segment.t => one_line_in(seg)
/* [before] and [after]: the delimiters that touch the line. */
and one_line_in = (~before=?, ~after=?, seg: Segment.t): Segment.t => {
  let joins = (last, first) =>
    Option.map2(last, first, ~f=SpaceNormalize.joins)
    |> Option.value(~default=false);
  /* [last]: the token before, if no space is after it, and [apart]: whether
     there was whitespace since. As in output_to_segment, that stays a space
     where the two tokens would be read as one. */
  let rec go = (acc, ~prev, ~last, ~apart, pieces: list(Piece.t)) =>
    switch (pieces) {
    | [] =>
      List.rev(
        apart && joins(last, after) ? [SpaceNormalize.space(), ...acc] : acc,
      )
    | [p, ...rest] when Piece.is_whitespace(p) =>
      go(acc, ~prev, ~last, ~apart=true, rest)
    | [p, ...rest] =>
      let space =
        apart
        && joins(last, SpaceNormalize.first_token(p))
        || Option.exists(prev, ~f=spaced(_, p));
      let acc = space ? [SpaceNormalize.space(), ...acc] : acc;
      /* a hole without text leaves the token before it next to what follows */
      let (last, apart) =
        Piece.is_gap(p)
          ? (space ? None : last, apart)
          : (SpaceNormalize.last_token(p), false);
      go(
        [tile_on_one_line(p), ...acc],
        ~prev=Some(p),
        ~last,
        ~apart,
        rest,
      );
    };
  go([], ~prev=None, ~last=before, ~apart=false, seg);
}
and tile_on_one_line = (p: Piece.t): Piece.t =>
  switch (p) {
  | Tile({ children: [_, ..._], _ } as t) =>
    let padded = (child: Segment.t): Segment.t =>
      [SpaceNormalize.space(), ...child] @ [SpaceNormalize.space()];
    let delims = Tile.effective_label(t);
    let child = (i, seg: Segment.t): Segment.t => {
      let inside = () =>
        one_line_in(
          ~before=?List.nth(delims, i),
          ~after=?List.nth(delims, i + 1),
          seg,
        );
      switch (t.form) {
      | Compound(Parens | Ap | ListLit | ApExpTyp) => inside()
      | Compound(ModBody) =>
        switch (delimited_breaks(t, seg).edge) {
        | HardBreak => padded(on_one_line(seg))
        | _ => inside()
        }
      /* airtight: any other form has words around its children */
      | _ => padded(on_one_line(seg))
      };
    };
    Tile({
      ...t,
      children: List.mapi(t.children, ~f=child),
    });
  | Tile({ children: [], _ })
  | Grout(_)
  | Secondary(_)
  | Projector(_) => p
  };

/* === Legacy API (used by ExpToSegment.re) === */

type pretty = Segment.t;

let p_just = (segment: Segment.t): pretty => segment;

let (let+) = (pretty, f) => f(pretty);
let (and+) = (pretty1, pretty2) => (pretty1, pretty2);

let ( let* ) = (pretty, f) => f(pretty);
let ( and* ) = (pretty1, pretty2) => (pretty1, pretty2);

let all = x => x;

let select: pretty => Segment.t = x => x;
