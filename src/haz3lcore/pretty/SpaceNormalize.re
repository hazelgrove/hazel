/* Insert spacing at bare token junctions in a printed segment.
 *
 * In a PARSED buffer, two adjacent tokens with nothing between them
 * cannot occur — the lexer would have merged them at typing time. So
 * any junction with no secondary in roundtrip-printed output is
 * provably a boundary of SYNTHESIZED syntax (refactorings, agent
 * edits), and this pass can be generous there without ever touching
 * user-authored spacing.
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

/* Tokens that always deserve surrounding space when synthesized next
 * to something (keyword forms, rule delimiters) */
let spaced = (t: Token.t): bool =>
  Token.is_keyword(t) || List.mem(["|", "=>"], t, ~equal=String.equal);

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
  | Grout(_)
  | Secondary(_)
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
  | Grout(_)
  | Secondary(_)
  | Projector(_) => false
  };

/* Binary operators (concave on both sides) get one space around */
let is_infix_op = (p: Piece.t): bool =>
  switch (p) {
  | Tile(t) =>
    let (l, r) = Tile.nibs(t);
    switch (l.shape, r.shape) {
    | (Concave(_), Concave(_)) => true
    | (Concave(_), Convex)
    | (Convex, Concave(_) | Convex) => false
    };
  | Grout(_)
  | Secondary(_)
  | Projector(_) => false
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
  } else if (spaced(a) || spaced(b)) {
    Some(true);
  } else if (is_infix_op(p1) || is_infix_op(p2)) {
    Some(true);
  } else {
    None;
  };

/* Adjacent tokens that would lex as one: a longer word, or a longer
   operator */
let would_merge = (prev: Token.t, next: Token.t): bool =>
  Token.is_wordish(prev)
  && Token.is_wordish(next)
  || is_symbolic(prev)
  && is_symbolic(next);

let needs_space = (prev: Token.t, next: Token.t): bool =>
  if (List.mem(tight_after, prev, ~equal=String.equal)
      || List.mem(tight_before, next, ~equal=String.equal)) {
    false;
  } else if (spaced(prev) || spaced(next)) {
    true;
  } else {
    would_merge(prev, next);
  };

let space = () => Piece.secondary(Secondary.mk_space(Id.mk()));

/* Last/first token of a piece, textually */
let last_token = (p: Piece.t): option(Token.t) =>
  switch (p) {
  | Tile(t) => List.last(Tile.effective_label(t))
  | Grout(_)
  | Secondary(_)
  | Projector(_) => None
  };
let first_token = (p: Piece.t): option(Token.t) =>
  switch (p) {
  | Tile(t) =>
    switch (Tile.effective_label(t)) {
    | [tok, ..._] => Some(tok)
    | [] => None
    }
  | Grout(_)
  | Secondary(_)
  | Projector(_) => None
  };

/* A token's identity across an edit: its tile's id and shard number */
type token_key = (Id.t, int);
let shard_key = (t: Tile.t, i: int): token_key => (
  t.id,
  List.nth_exn(t.shards, i),
);
let last_key = (p: Piece.t): option(token_key) =>
  switch (p) {
  | Tile(t) => Some(shard_key(t, List.length(t.shards) - 1))
  | Grout(_)
  | Secondary(_)
  | Projector(_) => None
  };
let first_key = (p: Piece.t): option(token_key) =>
  switch (p) {
  | Tile(t) => Some(shard_key(t, 0))
  | Grout(_)
  | Secondary(_)
  | Projector(_) => None
  };

/* A token junction `go` inspects. The gap just inside a delimiter
   belongs to the delimiter, whatever token now sits next to it. */
type junction =
  | Between(token_key, token_key) /* sibling pieces */
  | After_shard(token_key) /* a shard and its child's first piece */
  | Before_shard(token_key); /* a child's last piece and the next shard */

/* The bare junctions of a segment: those with nothing between the two
   tokens */
let rec bare_junctions = (seg: Segment.t): list(junction) =>
  switch (seg) {
  | [] => []
  | [p, ...rest] =>
    let next =
      switch (rest) {
      | [q, ..._] =>
        Option.both(last_key(p), first_key(q))
        |> Option.map(~f=((a, b)) => Between(a, b))
        |> Option.to_list
      | [] => []
      };
    next @ junctions_in(p) @ bare_junctions(rest);
  }
and junctions_in = (p: Piece.t): list(junction) =>
  switch (p) {
  | Tile(t) =>
    List.concat_mapi(
      t.children,
      ~f=(i, child) => {
        let opening =
          Option.bind(List.hd(child), ~f=first_key)
          |> Option.map(~f=_ => After_shard(shard_key(t, i)));
        let closing =
          Option.bind(List.last(child), ~f=last_key)
          |> Option.map(~f=_ => Before_shard(shard_key(t, i + 1)));
        Option.to_list(opening)
        @ Option.to_list(closing)
        @ bare_junctions(child);
      },
    )
  | Grout(_)
  | Secondary(_)
  | Projector(_) => []
  };

/* Whether a bare junction gets a space. One the text already had
   (`authored`) was lexed, so `{let` or `;let` is the author's layout,
   not a glom: it gets a space only if its tokens, which may have been
   replaced by the edit, would now lex as one. */
let needs_space_at = (~authored: bool, a: Token.t, b: Token.t): bool =>
  needs_space(a, b) && (!authored || would_merge(a, b));

/* Normalize one level: insert a space between adjacent tile pieces
 * whose junction has no secondary (and, canonicalizing, collapse
 * token-to-token space runs to policy width); recurse into children,
 * including the shard<->child junctions (a tile's child segment sits
 * between two shard tokens). ~skip: pieces whose interior is left as
 * is (still judged at their outer junctions). ~kept: bare junctions
 * the text already had before an edit; they were lexed, so they are
 * authored (`{let`, `;let`), not gloms, and are left bare. */
let rec go =
        (
          ~canonicalize=false,
          ~skip=_ => false,
          ~kept=_ => false,
          seg: Segment.t,
        )
        : Segment.t =>
  switch (seg) {
  | [] => []
  | [p] => [normalize_piece(~canonicalize, ~skip, ~kept, p)]
  | [p1, ...rest] =>
    let p1 = normalize_piece(~canonicalize, ~skip, ~kept, p1);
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
        let needs_space_here =
          needs_space_at(
            ~authored=
              Option.both(last_key(p1), first_key(p2))
              |> Option.exists(~f=((k1, k2)) => kept(Between(k1, k2))),
          );
        let sep =
          if (canonicalize) {
            switch (canonical_sep(p1, a, p2, b), run) {
            | (Some(true), []) => [space()]
            | (Some(true), [first, ..._]) => [first]
            | (Some(false), _) => []
            | (None, []) => needs_space_here(a, b) ? [space()] : []
            | (None, [first, ..._]) => [first]
            };
          } else {
            needs_space_here(a, b) ? [space()] : [];
          };
        [p1] @ sep @ go(~canonicalize, ~skip, ~kept, rest);
      | None => [p1] @ run @ go(~canonicalize, ~skip, ~kept, rest)
      }
    | (None, _)
    | (Some(_), []) => [p1] @ run @ go(~canonicalize, ~skip, ~kept, rest)
    };
  }
and normalize_piece =
    (~canonicalize=false, ~skip=_ => false, ~kept=_ => false, p: Piece.t)
    : Piece.t =>
  switch (p) {
  | _ when skip(p) => p
  | Tile(t) =>
    let shards_tokens = Tile.effective_label(t);
    let children =
      t.children
      |> List.mapi(~f=(i, child) => {
           let child = go(~canonicalize, ~skip, ~kept, child);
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
               /* no space run, nothing after it, a non-tile next to the
                  shard, or no shard: nothing to collapse */
               | (([], _), _)
               | (([_, ..._], []), _)
               | (
                   (
                     [_, ..._],
                     [Piece.Grout(_) | Secondary(_) | Projector(_), ..._],
                   ),
                   _,
                 )
               | (([_, ..._], [Piece.Tile(_), ..._]), None) => child
               };
             } else {
               child;
             };
           /* first_token is None unless the child starts with a tile */
           let pad_left =
             switch (Option.bind(List.hd(child), ~f=first_token), left) {
             | (Some(b), Some(l)) =>
               needs_space_at(
                 ~authored=kept(After_shard(shard_key(t, i))),
                 l,
                 b,
               )
             | (None, Some(_) | None)
             | (Some(_), None) => false
             };
           let child = pad_left ? [space(), ...child] : child;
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
               | (([], _), _)
               | (([_, ..._], []), _)
               | (
                   (
                     [_, ..._],
                     [Piece.Grout(_) | Secondary(_) | Projector(_), ..._],
                   ),
                   _,
                 )
               | (([_, ..._], [Piece.Tile(_), ..._]), None) => child
               };
             } else {
               child;
             };
           let pad_right =
             switch (Option.bind(List.last(child), ~f=last_token), right) {
             | (Some(a), Some(r)) =>
               needs_space_at(
                 ~authored=kept(Before_shard(shard_key(t, i + 1))),
                 a,
                 r,
               )
             | (None, Some(_) | None)
             | (Some(_), None) => false
             };
           pad_right ? child @ [space()] : child;
         });
    Tile({
      ...t,
      children,
    });
  | (Grout(_) | Secondary(_) | Projector(_)) as p => p
  };
