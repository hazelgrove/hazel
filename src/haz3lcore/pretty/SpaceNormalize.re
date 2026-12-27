/* Insert spacing at bare token junctions in a printed segment.
 *
 * In pasted source, preserve authored spacing except where typing
 * would join tokens that the file parser read separately. Generated
 * code also gets spaces around keywords and between symbols.
 *
 * With ~canonicalize=true the pass additionally rewrites pure-space
 * runs between two tokens to policy width (one space or none). Runs
 * touching linebreaks (indentation, line-trailing spaces), comments,
 * or grout are left alone, so line structure and comments are never
 * affected. Canonicalize is opt-in (explicit Format action only). */

let tight_after = ["(", "[", "^^", "@<", "."];
let tight_before = [")", "]", ",", ";", ">", "."];

/* Self-delimiting punctuation: adjacency without spacing is normal in
 * user code (`(a)(b)`, `f(x)`), so never treat it as synthesized */
let self_delim = ["(", ")", "[", "]", ",", ";", "{", "}"];

let is_symbolic = (t: Token.t): bool =>
  !Token.is_wordish(t) && !List.mem(self_delim, t, ~equal=String.equal);

let sort_of_piece = (p: Piece.t): Sort.t =>
  switch (p) {
  | Tile({ sort, _ }) => sort
  | Grout(_)
  | Secondary(_)
  | Projector(_) => Sort.Exp
  };

/* Tokens that always deserve surrounding space when synthesized next
 * to something (keyword forms, rule delimiters). Type-position-only
 * keywords (`poly`, `abs`, `rec`) are only spaced when on a `Typ` tile. */
let spaced = (~sort: Sort.t=Sort.Exp, t: Token.t): bool =>
  Token.is_keyword_for_sort(sort, t)
  || List.mem(["|", "=>"], t, ~equal=String.equal);

/* Junctions where canonicalization deletes spacing entirely */
let tight_junction = (prev: Token.t, next: Token.t): bool =>
  List.mem(tight_after, prev, ~equal=String.equal)
  || List.mem(tight_before, next, ~equal=String.equal);

/* An application/indexing opener: a `(`/`[` tile that takes a left
 * operand (concave left nib) hugs that operand: `f (x)` -> `f(x)`.
 * Safe because spacing is transparent to molding — the mold already
 * decided this is an Ap, so tightening can't change the parse. */
let is_ap_open = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) =>
    switch (Tile.effective_label(t)) {
    | ["(" | "[", ..._] =>
      switch (fst(Tile.nibs(t)).shape) {
      | Concave(_) => true
      | Convex => false
      }
    | _ => false
    }
  | _ => false
  };

/* Comma/semicolon tiles hug their left operand and take one space on
 * the right */
let is_list_separator = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) =>
    switch (Tile.effective_label(t)) {
    | [","]
    | [";"] => true
    | _ => false
    }
  | _ => false
  };

/* Binary operators (concave on both sides) get one space around */
let is_infix_op = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) =>
    let (l, r) = Tile.nibs(t);
    switch (l.shape, r.shape) {
    | (Concave(_), Concave(_)) => true
    | _ => false
    };
  | _ => false
  };

/* Canonical spacing for a token junction, where the policy is
 * confident; None = preserve what the user authored (collapse runs
 * to one). */
let canonical_sep =
    (p1: Piece.t, a: Token.t, p2: Piece.t, b: Token.t): option(bool) =>
  if (tight_junction(a, b)) {
    Some(false);
  } else if (is_ap_open(p2)) {
    Some(false);
  } else if (is_list_separator(p1)) {
    Some(true);
  } else if (spaced(~sort=sort_of_piece(p1), a)
             || spaced(~sort=sort_of_piece(p2), b)) {
    Some(true);
  } else if (is_infix_op(p1) || is_infix_op(p2)) {
    Some(true);
  } else {
    None;
  };

/* Typing the first character of the next token can already join it to
   the previous one, even for punctuation such as the comma in [1,-2]. */
let joins = (prev, next) =>
  Token.is_potential_token(
    Token.append(prev, fst(Token.split_nth(next, 1))),
  );

let needs_space =
    (
      ~sort_prev: Sort.t=Sort.Exp,
      ~sort_next: Sort.t=Sort.Exp,
      prev: Token.t,
      next: Token.t,
    )
    : bool =>
  if (List.mem(tight_after, prev, ~equal=String.equal)
      || List.mem(tight_before, next, ~equal=String.equal)) {
    false;
  } else if (spaced(~sort=sort_prev, prev) || spaced(~sort=sort_next, next)) {
    true;
  } else if (Token.is_wordish(prev) && Token.is_wordish(next)) {
    true;
        /* would lex as one token */
  } else if (is_symbolic(prev) && is_symbolic(next)) {
    true;
        /* could lex as a longer operator */
  } else {
    joins(prev, next);
  };

let space = () => Piece.secondary(Secondary.mk_space(Id.mk()));

/* Last/first token of a piece, textually */
let last_token = (p: Piece.t): option(Token.t) =>
  switch (p) {
  | Tile(t) => List.last(Tile.effective_label(t))
  | _ => None
  };
let first_token = (p: Piece.t): option(Token.t) =>
  switch (p) {
  | Tile(t) => List.hd(Tile.effective_label(t))
  | _ => None
  };

let separate = (~only_joins, sort_prev, sort_next, a, b) =>
  only_joins
    ? Token.is_symbolic(a) && Token.is_symbolic(b) && joins(a, b)
    : needs_space(~sort_prev, ~sort_next, a, b);

/* Normalize one level: insert a space between adjacent tile pieces
 * whose junction has no secondary (and, canonicalizing, collapse
 * token-to-token space runs to policy width); recurse into children,
 * including the shard<->child junctions (a tile's child segment sits
 * between two shard tokens) */
let rec go =
        (~only_joins=false, ~canonicalize=false, seg: Segment.t): Segment.t =>
  switch (seg) {
  | [] => []
  | [p] => [normalize_piece(~only_joins, ~canonicalize, p)]
  | [p1, ...rest] =>
    let p1 = normalize_piece(~only_joins, ~canonicalize, p1);
    let (run, rest) =
      canonicalize ? Segment.split_space_run(rest) : ([], rest);
    switch (last_token(p1), rest) {
    | (Some(a), [p2, ..._]) =>
      switch (first_token(p2)) {
      | Some(b) =>
        /* canonicalize: policy-confident junctions get exactly their
           canonical spacing (inserting or deleting); elsewhere an
           existing run collapses to one space and a bare junction is
           preserved as authored (gaining a space only for glom
           repair). Repair mode (run always []) only ever inserts. */
        let policy = canonicalize ? canonical_sep(p1, a, p2, b) : None;
        let sep =
          switch (policy, run) {
          | (Some(false), _) => []
          | (_, [first, ..._]) => [first]
          | (Some(true), []) => [space()]
          | (None, []) =>
            separate(
              ~only_joins,
              sort_of_piece(p1),
              sort_of_piece(p2),
              a,
              b,
            )
              ? [space()] : []
          };
        [p1] @ sep @ go(~only_joins, ~canonicalize, rest);
      | None => [p1] @ run @ go(~only_joins, ~canonicalize, rest)
      }
    | _ => [p1] @ run @ go(~only_joins, ~canonicalize, rest)
    };
  }
and normalize_piece =
    (~only_joins=false, ~canonicalize=false, p: Piece.t): Piece.t =>
  switch (p) {
  | Tile(t) =>
    let shards = Tile.effective_label(t);
    /* Work from either end of the child, putting the tokens back in
       reading order for the same spacing rule as between siblings. */
    let pad = (~left, shard, child) => {
      let (run, rest) =
        canonicalize ? Segment.split_space_run(child) : ([], child);
      let token = left ? first_token : last_token;
      switch (List.nth(shards, shard), rest) {
      | (Some(s), [Piece.Tile(hd) as p, ..._]) =>
        switch (token(p)) {
        | None => child
        | Some(b) =>
          let (prev, next, a, b) =
            left ? (t.sort, hd.sort, s, b) : (hd.sort, t.sort, b, s);
          !List.is_empty(run)
          && !tight_junction(a, b)
          || separate(~only_joins, prev, next, a, b)
            ? [space(), ...rest] : rest;
        }
      | _ => child
      };
    };
    let children =
      List.mapi(t.children, ~f=(i, child) =>
        go(~only_joins, ~canonicalize, child)
        |> pad(~left=true, i)
        |> List.rev
        |> pad(~left=false, i + 1)
        |> List.rev
      );
    Tile({
      ...t,
      children,
    });
  | p => p
  };

/* For a program that is formatted: a space in front of a comment's `#`
   moves its first row, and the other rows follow. */
let go_with_comments = (~canonicalize=?, seg: Segment.t): Segment.t =>
  go(~canonicalize?, seg)
  |> Indentation.follow_comments(~before=Indentation.comment_columns(seg));
