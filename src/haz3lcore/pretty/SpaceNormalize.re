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

let separate = (~only_joins, ~sort_prev, ~sort_next, a, b) =>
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
        let sep =
          if (canonicalize) {
            switch (canonical_sep(p1, a, p2, b), run) {
            | (Some(true), []) => [space()]
            | (Some(true), [first, ..._]) => [first]
            | (Some(false), _) => []
            | (None, []) =>
              separate(
                ~only_joins,
                ~sort_prev=sort_of_piece(p1),
                ~sort_next=sort_of_piece(p2),
                a,
                b,
              )
                ? [space()] : []
            | (None, [first, ..._]) => [first]
            };
          } else {
            separate(
              ~only_joins,
              ~sort_prev=sort_of_piece(p1),
              ~sort_next=sort_of_piece(p2),
              a,
              b,
            )
              ? [space()] : [];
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
    let shards_tokens = Tile.effective_label(t);
    let children =
      t.children
      |> List.mapi(~f=(i, child) => {
           let child = go(~only_joins, ~canonicalize, child);
           /* pad the child against its surrounding shards */
           let left = List.nth(shards_tokens, i);
           let right = List.nth(shards_tokens, i + 1);
           let child =
             if (canonicalize) {
               /* collapse a leading space run against the left shard */
               switch (Segment.split_space_run(child), left) {
               | (([_, ..._], [Piece.Tile(_) as hd, ...tl]), Some(l)) =>
                 switch (first_token(hd)) {
                 | Some(b) =>
                   (tight_junction(l, b) ? [] : [space()]) @ [hd, ...tl]
                 | None => child
                 }
               | _ => child
               };
             } else {
               child;
             };
           let child =
             switch (child, left) {
             | ([Piece.Tile(hd), ..._], Some(l)) =>
               switch (first_token(Piece.Tile(hd))) {
               | Some(b)
                   when
                     separate(
                       ~only_joins,
                       ~sort_prev=t.sort,
                       ~sort_next=hd.sort,
                       l,
                       b,
                     ) => [
                   space(),
                   ...child,
                 ]
               | _ => child
               }
             | _ => child
             };
           let child =
             if (canonicalize) {
               /* collapse a trailing space run against the right shard */
               switch (Segment.split_space_run(List.rev(child)), right) {
               | (
                   ([_, ..._], [Piece.Tile(_) as lastp, ...revrest]),
                   Some(r),
                 ) =>
                 switch (last_token(lastp)) {
                 | Some(a) =>
                   List.rev(
                     (tight_junction(a, r) ? [] : [space()])
                     @ [lastp, ...revrest],
                   )
                 | None => child
                 }
               | _ => child
               };
             } else {
               child;
             };
           switch (List.rev(child), right) {
           | ([Piece.Tile(lastp), ...revrest], Some(r)) =>
             switch (last_token(Piece.Tile(lastp))) {
             | Some(a)
                 when
                   separate(
                     ~only_joins,
                     ~sort_prev=lastp.sort,
                     ~sort_next=t.sort,
                     a,
                     r,
                   ) =>
               List.rev([space(), Piece.Tile(lastp), ...revrest])
             | _ => child
             }
           | _ => child
           };
         });
    Tile({
      ...t,
      children,
    });
  | p => p
  };
