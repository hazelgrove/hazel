/* Insert spacing at bare token junctions in a printed segment.
 *
 * In a PARSED buffer, two adjacent tokens with nothing between them
 * are ones that typing keeps apart (Form.is_potential_token), and stay
 * as they were written. Generated code (refactorings, agent edits) gets
 * spaces around keywords and between symbols, which this pass can be
 * generous with.
 *
 * With ~canonicalize=true the pass additionally rewrites pure-space
 * runs between two tokens to policy width (one space or none). Runs
 * touching linebreaks (indentation, line-trailing spaces), comments,
 * or grout are left alone, so line structure and comments are never
 * affected. Canonicalize is opt-in (explicit Format action only). */

let tight_after = ["(", "[", "^^", "@<", ".", ".."];
let tight_before = [")", "]", ",", ";", ">", ".", ".."];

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

/* The mold distinguishes f() from a unit literal and f(x) from
   grouping. Only the opening shard hugs the function. */
let is_ap_open = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) =>
    Tile.has_end(Left, t)
    && (
      Form.equal(t.form, Compound(Ap))
      || Form.equal(t.form, Compound(ApEmpty))
    )
  | Secondary(_)
  | Grout(_)
  | Projector(_) => false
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

/* Typing the first character of the next token can already join it to
   the previous one, as the dot in `1 . x` joins the number. */
let joins = (prev, next) =>
  Form.is_potential_token(
    Token.append(prev, fst(Token.split_nth(next, 1))),
  );

/* Canonical spacing for a token junction, where the policy is
 * confident; None = preserve what the user authored (collapse runs
 * to one). */
let canonical_sep =
    (p1: Piece.t, a: Token.t, p2: Piece.t, b: Token.t): option(bool) =>
  /* A type application's closing > is tight. The comparison has the
     same spelling but takes an operand on each side. */
  if (tight_junction(a, b) && !(String.equal(b, ">") && is_infix_op(p2))) {
    Some(joins(a, b));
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

let needs_space =
    (
      ~sort_prev: Sort.t=Sort.Exp,
      ~sort_next: Sort.t=Sort.Exp,
      prev: Token.t,
      next: Token.t,
    )
    : bool =>
  if (tight_junction(prev, next)) {
    !List.mem(self_delim, prev, ~equal=String.equal) && joins(prev, next);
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

/* Normalize one level: insert a space between adjacent tile pieces
 * whose junction has no secondary (and, canonicalizing, collapse
 * token-to-token space runs to policy width); recurse into children,
 * including the shard<->child junctions (a tile's child segment sits
 * between two shard tokens) */
let rec go = (~canonicalize=false, seg: Segment.t): Segment.t =>
  List.rev(rev_go(~canonicalize, [], seg))
/* What is done, last piece first: a list can be longer than the stack. */
and rev_go = (~canonicalize, done_: Segment.t, seg: Segment.t) =>
  switch (seg) {
  | [] => done_
  | [p] => [normalize_piece(~canonicalize, p), ...done_]
  | [p1, ...rest] =>
    let p1 = normalize_piece(~canonicalize, p1);
    let (run, rest) =
      canonicalize ? Segment.split_space_run(rest) : ([], rest);
    /* A hole has no text: the tokens on either side of it touch. */
    let (holes, after) = List.split_while(rest, ~f=Piece.is_gap);
    let sep =
      switch (last_token(p1), after) {
      /* A materialized shard after a line note would disappear
         on reload. A hole has no text and needs no such break. */
      | (_, [p2, ..._]) when Piece.ends_line(p1) && !Piece.is_linebreak(p2) => [
          Piece.secondary(Secondary.mk_newline(Util.Id.mk())),
          ...run,
        ]
      | _ when !List.is_empty(holes) && !List.is_empty(run) => run
      | (Some(a), [p2, ..._]) =>
        switch (first_token(p2)) {
        | Some(b) =>
          /* canonicalize: policy-confident junctions get exactly their
             canonical spacing (inserting or deleting); elsewhere an
             existing run collapses to one space and a bare junction is
             preserved as authored (gaining a space only for glom
             repair). Repair mode (run always []) only ever inserts. */
          let policy =
            canonicalize && List.is_empty(holes)
              ? canonical_sep(p1, a, p2, b) : None;
          switch (policy, run) {
          | (Some(false), _) => []
          | (_, [first, ..._]) => [first]
          | (Some(true), []) => [space()]
          | (None, []) =>
            needs_space(
              ~sort_prev=sort_of_piece(p1),
              ~sort_next=sort_of_piece(p2),
              a,
              b,
            )
              ? [space()] : []
          };
        | None => run
        }
      | _ => run
      };
    rev_go(~canonicalize, List.rev_append(sep, [p1, ...done_]), rest);
  }
and normalize_piece = (~canonicalize, p: Piece.t): Piece.t =>
  switch (p) {
  | Tile(t) =>
    let shards = Tile.effective_label(t);
    /* Work from either end of the child, putting the tokens back in
       reading order for the same spacing rule as between siblings. */
    let pad = (~left, shard, child) => {
      let (run, rest) =
        canonicalize ? Segment.split_space_run(child) : ([], child);
      /* A hole has no text: look past edge holes so child-ending keywords
         still separate from the enclosing shard. */
      let (holes, after) = List.split_while(rest, ~f=Piece.is_gap);
      let token = left ? first_token : last_token;
      if (!List.is_empty(holes) && !List.is_empty(run)) {
        child;
      } else {
        switch (List.nth(shards, shard), after) {
        | (Some(s), [Piece.Tile(hd) as p, ..._]) =>
          switch (token(p)) {
          | None => child
          | Some(b) =>
            let (prev, next, a, b) =
              left ? (t.sort, hd.sort, s, b) : (hd.sort, t.sort, b, s);
            if (List.is_empty(holes)) {
              !List.is_empty(run)
              && !tight_junction(a, b)
              || needs_space(~sort_prev=prev, ~sort_next=next, a, b)
                ? [space(), ...rest] : rest;
            } else {
              needs_space(~sort_prev=prev, ~sort_next=next, a, b)
                ? [space(), ...rest] : child;
            };
          }
        | (None, _)
        | (_, [] | [Grout(_) | Secondary(_) | Projector(_), ..._]) => child
        };
      };
    };
    let children =
      List.mapi(t.children, ~f=(i, child) =>
        (
          /* Its own delimiters touch, as `|` and `=>` with a hole between. */
          List.for_all(child, ~f=Piece.is_gap)
          && !
               List.mem(
                 self_delim,
                 List.nth_exn(shards, i),
                 ~equal=String.equal,
               )
          && joins(List.nth_exn(shards, i), List.nth_exn(shards, i + 1))
            ? [space(), ...child] : go(~canonicalize, child)
        )
        |> Segment.before_close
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
