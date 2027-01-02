open Zipper;
open Util;
open OptUtil.Syntax;
open Poly;

let place = Zipper.place;

let insert_indentation_spaces = (~present=0, ~linebreak_id: Id.t, z: t): t => {
  let seg = Zipper.unselect_and_zip(z);
  let indent_level =
    Indentation.level_of(~local=true, ~target_id=linebreak_id, seg);
  let spaces =
    Indentation.make_indent_spaces(max(0, indent_level - present));
  if (List.is_empty(spaces)) {
    z;
  } else {
    Zipper.put_down_seg(Left, spaces, z);
  };
};

/* Shared core for insert_shard and insert_shard_inplace.
 * The only difference is the put_down function used.
 * auto_indent applies only to linebreak insertion; the inplace
 * variant passes false since indentation insertion reassembles. */
let insert_shard_core =
    (
      ~put_down: (Segment.t, t) => t,
      ~auto_indent: bool,
      ~id: Id.t,
      t: Token.t,
      z: t,
      ~root,
    )
    : t => {
  let z = destroy_selection(z);
  let z = put_down([Zipper.typed_piece(~id, t, z, ~root)], z);
  auto_indent && t == Token.linebreak
    ? insert_indentation_spaces(~linebreak_id=id, z) : z;
};

/* Insert a new shard based on token `t` on the `d`-side of the caret */
let insert_shard =
    (
      ~auto_indent: bool=true,
      ~id: Id.t,
      ~d: Direction.t,
      t: Token.t,
      z: t,
      ~root,
    )
    : t => {
  let (l, r) = z.relatives.siblings;
  let z =
    switch (t == "in" ? Segment.take_in(List.rev(l)) : None) {
    | Some((_, before)) => update_siblings(_ => (List.rev(before), r), z)
    | None => z
    };
  if (Option.is_some(Zipper.find_missing_shard(t, z))) {
    let z = destroy_selection(z);
    let target = Zipper.find_missing_shard(t, z) |> Option.value_exn;
    let pieces = [Piece.Tile(target)];
    let pieces =
      d == Left && Tile.l_shard(target) > 0
        ? Zipper.restore_pinned_hole(z, id, pieces) : pieces;
    Zipper.put_down_seg(d, pieces, z);
  } else {
    insert_shard_core(
      ~put_down=Zipper.put_down_seg(d),
      ~auto_indent,
      ~id,
      t,
      z,
      ~root,
    );
  };
};

/* Replace `d`-neighbor shard with a new one based on token `t`.
 * `~id` overrides the default id choice (adjacent monotile or fresh);
 * used by merge to keep a tile's id through a shard merge. */
let replace_shard =
    (~auto_indent: bool=true, ~id=?, d: Direction.t, t: Token.t, z: t, ~root)
    : option(t) => {
  let id =
    switch (id) {
    | Some(id) => id
    | None
        when
          Token.is_empty_tuple(t)
          || Token.is_empty_list(t)
          || Token.is_empty_module(t) =>
      /* Retyping either end of an empty pair replaces its sole remaining
         shard. A partner elsewhere must keep its own id. */
      switch (Siblings.neighbor(d, z.relatives.siblings)) {
      | Some(Tile(old))
          when
            Zipper.has_manual(z, old.id)
            && List.count(Segment.ids(Zipper.zip(z)), ~f=Id.equal(old.id))
            == 1 =>
        old.id
      | _ => Zipper.adjacent_monotile_or_new_id(d, z)
      }
    | None => Zipper.adjacent_monotile_or_new_id(d, z)
    };
  let+ z = delete(d, z);
  insert_shard(~auto_indent, ~id, ~d, t, z, ~root);
};

/* Like insert_shard but uses put_down_no_reassemble (no adj_pos,
 * no reassembly). For Inner caret edits where adj_pos would flatten
 * ancestors and reassembly would absorb the token back. */
let insert_shard_inplace = (~id: Id.t, t: Token.t, z: t, ~root): t =>
  insert_shard_core(
    ~put_down=Zipper.put_down_no_reassemble,
    ~auto_indent=false,
    ~id,
    t,
    z,
    ~root,
  );

/* Like replace_shard but without cursor position adjustment.
 * Used when caret is Inner — the token is replaced in-place
 * and the caret stays inside the right neighbor.
 * For secondary pieces (comments, whitespace), directly swaps
 * the piece in siblings to avoid reassembly introducing grout. */
let replace_shard_inplace =
    (d: Direction.t, t: Token.t, z: t, ~root): option(t) => {
  let neighbor = Siblings.neighbor(d, z.relatives.siblings);
  switch (neighbor) {
  | Some(Secondary(w)) when Token.is_secondary(t) =>
    /* Direct replacement: swap the secondary piece in siblings */
    let new_piece = Piece.Secondary(Secondary.mk(w.id, t));
    let (l, r) = z.relatives.siblings;
    let siblings =
      switch (d) {
      | Right =>
        switch (r) {
        | [_, ...rest] => (l, [new_piece, ...rest])
        | _ => (l, r)
        }
      | Left =>
        switch (List.rev(l)) {
        | [_, ...rest] => (List.rev([new_piece, ...rest]), r)
        | _ => (l, r)
        }
      };
    Some({
      ...z,
      relatives: {
        ...z.relatives,
        siblings,
      },
    });
  | _ =>
    let id = Zipper.adjacent_monotile_or_new_id(d, z);
    let+ z = delete(d, z);
    insert_shard_inplace(~id, t, z, ~root);
  };
};

/* True unless the caret is at a bare segment edge (no left neighbor, no
 * ancestor). At a bare edge, a token-merge may need the reassemble/rescan
 * that the general insert path provides; everywhere else the merged token
 * has an enclosing tile/form the caret must not escape. */
let keep_caret_inside_on_append = (z: t): bool =>
  Option.is_some(Siblings.neighbor(Left, z.relatives.siblings))
  || !List.is_empty(z.relatives.ancestors);

[@deriving (show({ with_path: false }), sexp, yojson)]
type appendability = option((Direction.t, Token.t));

/* At f(g|) leave the closing delimiter on the outer call while
   the inner one is typed. If a spare closer follows, the nearer
   one can already join the new opener as an empty pair. */
let parens_edge_case = (char: string, z: t): bool =>
  switch (
    char,
    Zipper.neighbor_token(Right, z),
    Siblings.neighbor(Right, z.relatives.siblings),
  ) {
  | ("[", Some("]" as closer), None)
  | ("(", Some(")" as closer), None) =>
    switch (z.relatives.ancestors) {
    | [(_, (_, right)), ..._] =>
      !
        List.exists(
          right,
          ~f=
            fun
            | Piece.Tile(t) => Tile.effective_label(t) == [closer]
            | Grout(_)
            | Secondary(_)
            | Projector(_) => false,
        )
    | [] => true
    }
  | _ => false
  };

/* Check if the RIGHT sibling (without disassembly) is a multi-shard
 * tile that has its form's leading delimiter, complete or not
 * (`let x = 1` before its `in` is typed). Only block rightward merges
 * (where a new token would steal that delimiter and cause shard theft
 * during rescan). A tile that lost it starts with a later one, such as
 * the `=` of a deleted `let`, and `!` typed before that makes `!=`.
 * A trailing word can still be extended, as `in` to make `inner`. */
let has_multishard_right_sibling = (z: t): bool =>
  switch (Siblings.neighbor(Right, z.relatives.siblings)) {
  | Some(Tile(t)) => Tile.has_end(Left, t) && List.length(t.shards) > 1
  | Some(Grout(_) | Secondary(_) | Projector(_))
  | None => false
  };

/* Check before popping the neighbor: once it has been taken apart its
   delimiter looks like an operator free to join the one beside it. */
let symbolic_edge = (d, token, z: t) =>
  Token.is_potential_operator(token)
  && (
    switch (Siblings.neighbor(d, z.relatives.siblings)) {
    | Some(Tile(t)) => Tile.is_multidelimiter(t) && Tile.is_complete(t)
    | Some(Grout(_) | Secondary(_) | Projector(_))
    | None => false
    }
  );

/* A closing bracket typed after the hole of its empty pair closes it: `[(` typed
 * before a `]` leaves the caret after the hole in the `(`, and the `)` makes
 * `()`. Symbols join across a hole in Settle. */
let step_over_hole = (char: string, z: t): t =>
  switch (z.caret, Siblings.neighbor(Left, z.relatives.siblings)) {
  /* A probe on the hole is on what the brackets hold. */
  | (Outer, Some(Grout({ shape: Convex, _ }) as p))
      when
        Token.is_closing_bracket(char)
        && Piece.is_gap(p)
        && !Zipper.has_manual(z, Piece.id(p)) =>
    let left = move(Left, z) |> Option.value(~default=z);
    Option.exists(neighbor_token(Left, left), ~f=t =>
      Form.is_potential_token(Token.append(t, char))
    )
      ? left : z;
  | (Outer | Inner(_), _) => z
  };

/* Merging into a right token that begins with a combining mark would fuse
   the new character with that mark, advancing an Inner(0) caret past it
   before the rest of a paste is read. Leave such joins for Reassociate. */
let fuses = (l, r) =>
  Token.length(Token.append(l, r)) < Token.length(l) + Token.length(r);

/* Prefer the left sibling unless a quote or trigger just ended it.
   The next character can still join the token on the right. */
let sibling_appendability = (~apart, char: string, z: t): appendability =>
  switch (neighbor_tokens(z)) {
  | (Some(t), _)
      when
        !apart
        && Form.is_potential_token(Token.append(t, char))
        && !parens_edge_case(char, z)
        && !symbolic_edge(Left, t, z) =>
    Some((Left, Token.append(t, char)))
  | (_, Some(t))
      when
        !Token.is_comment(char)
        && !fuses(char, t)
        && Form.is_potential_token(Token.append(char, t))
        && !parens_edge_case(char, z)
        && !has_multishard_right_sibling(z) =>
    Some((Right, Token.append(char, t)))
  | _ => None
  };

/* Fill the adjacent hole and put back any spaces it stood for.
   Typing reuses the id. A pasted operand already has an id of its own. */
let take_grout = (~apart=false, ~accept, z: t) => {
  let owed = g => List.map(Grout.owed_spaces(g), ~f=Piece.secondary);
  switch (Siblings.neighbors(z.relatives.siblings)) {
  | (Some(Grout(g)), _) when !apart && accept(g.id) =>
    Some((
      g.id,
      update_siblings(
        ((l, r)) => (List.drop_last_exn(l) @ owed(g), r),
        z,
      ),
    ))
  | (_, Some(Grout(g))) when accept(g.id) =>
    Some((
      g.id,
      update_siblings(((l, r)) => (l, owed(g) @ List.tl_exn(r)), z),
    ))
  | _ => None
  };
};

let preserve_grout_id = (~apart, char: string, z: t): (Id.t, t) => {
  /* An operator or a delimiter taken by an open form leaves a probed
     operand empty. insert_shard uses the form's id for the delimiter. */
  let accept = id =>
    !Zipper.has_manual(z, id)
    || !(
         Token.is_potential_operator(char)
         || Option.is_some(Zipper.find_missing_shard(char, z))
       );
  if (Token.is_secondary(char)) {
    (Id.mk(), z);
  } else {
    take_grout(~apart, ~accept, z)
    |> Option.value_or_thunk(~default=() => (Id.mk(), z));
  };
};

/* A missing operator comes just before the second operand, even when
   a newline or comment splits one word into two. Restore any typed space
   before the separator and leave a new comment next to the caret. */
let insert_at_caret = (~auto_indent, ~id, char, z: t, ~root) => {
  /* Pair an opening quote only when inserting it. Rereading the pieces
     left by a split must not supply partners for existing delimiters. */
  let token = Token.is_quote_delim(char) ? char ++ char : char;
  let put = insert_shard(~auto_indent, ~id, ~d=Left, token, _, ~root);
  let gap =
    char == Token.linebreak || Token.is_comment(char)
      ? Siblings.neighbor(Left, z.relatives.siblings) : None;
  switch (gap) {
  | Some(Grout({ shape: Concave, _ })) =>
    let (id, z) = take_grout(~accept=_ => true, z) |> Option.value_exn;
    let side: Direction.t = char == Token.linebreak ? Left : Right;
    Zipper.put_down_seg(
      side,
      [Piece.Grout(Grout.mk(~id, Concave))],
      put(z),
    );
  | None
  | Some(Grout({ shape: Convex, _ }) | Tile(_) | Projector(_) | Secondary(_)) =>
    put(z)
  };
};

/* This is special-case logic for advancing the caret to between
 * the quotes in newly-created stringlits. This should be done
 * before regrouting to avoid annoying edge cases. */
let move_into_quote = (char: string, z: t): t =>
  Token.is_quote_delim(char)
    ? switch (move(Left, z)) {
      | None => z
      | Some(z) => z |> Caret.set(Inner(0))
      }
    : z;

/* An edit can give the token right of the caret another beginning: a word that
 * is split or cut leaves a number, a symbol leaves the rest of it, or a digit is
 * typed before a dot. From there on the tokens that touch come apart as when
 * read from left to right: with a space after the `a`, `a1.2` ends in one
 * number, not in the field `2` of `1`, and `>=<` without its `>` is `=<`. The
 * rest of a token need not be one: `1.b.2` is, as a number that is not finished,
 * and `b.2` is the field `2` of `b`. */
let read_on = (z: t, ~root): t => {
  let token_alone = (p: Piece.t) =>
    switch (p) {
    | Tile({ shards: [shard], _ } as t) => Some((t, Tile.token(t, shard)))
    | Tile(_)
    | Grout(_)
    | Secondary(_)
    | Projector(_) => None
    };
  /* It can open a form, as `@<` does. */
  let typed = (id, token) => Zipper.typed_piece(~id, token, z, ~root);
  /* A hole that only stands for a missing operand keeps no symbols apart. */
  let is_gap = p => Piece.is_gap(p) && !Zipper.has_manual(z, Piece.id(p));
  let goes_on = (token, next) =>
    Token.is_potential_operator(token)
      ? Token.is_potential_operator(next)
      : String.equal(next, ".") || String.is_suffix(token, ~suffix=".");
  let rec go = (seg: Segment.t): Segment.t =>
    switch (seg) {
    | [] => []
    | [first, ...tl] =>
      let (gaps, rest) = List.split_while(tl, ~f=is_gap);
      switch (
        token_alone(first),
        Option.bind(List.hd(rest), ~f=token_alone),
      ) {
      | (Some((t, token)), Some((t', next)))
          when !Zipper.has_manual(z, t'.id) && goes_on(token, next) =>
        switch (Form.tokens_of_run(Token.append(token, next))) {
        | [joined] => go([typed(t.id, joined), ...List.tl_exn(rest)])
        | [token', next'] when !String.equal(token, token') => [
            typed(t.id, token'),
            ...go([typed(t'.id, next'), ...List.tl_exn(rest)]),
          ]
        | [_, _]
        | [_, _, _, ..._]
        | [] => [first, ...gaps] @ rest
        }
      | (Some(_) | None, _) => seg
      };
    };
  let apart = (seg: Segment.t): Segment.t =>
    switch (seg) {
    | [] => []
    | [first, ...rest] =>
      switch (token_alone(first)) {
      | Some((t, token)) when !Form.is_potential_token(token) =>
        List.mapi(Form.tokens_of_run(token), ~f=(i, token) =>
          typed(i == 0 ? t.id : Id.mk(), token)
        )
        @ rest
      | Some(_)
      | None => seg
      }
    };
  let (l, r) = z.relatives.siblings;
  let tokens = go(apart(r));
  let z = Zipper.update_siblings(_ => (l, tokens), z);
  /* A cut can leave a fragment that reads as several tokens. Its text
     is unchanged, so count from its start to put the caret back. */
  switch (z.caret) {
  | Inner(n) when !phys_equal(r, tokens) =>
    let z = Caret.set(Outer, z);
    Zipper.move_over(Right, n + 1, z) |> Option.value(~default=z);
  | Inner(_)
  | Outer => z
  };
};

/* Place the typed character between the two token fragments. If the
 * character joins the left part (for any token class, not only operators),
 * that makes two tokens; otherwise three, with the character as a new
 * single-character token (or grout) in the middle, which Settle joins to the
 * right part if it can. */
let split =
    (~auto_indent: bool, z: t, char: string, l: Token.t, r: Token.t, ~root)
    : option(t) => {
  let insert_shard = insert_shard(~root);
  /* Join on the left as at an outer caret. Inserting = in >|= gives
     >= followed by =. Inserting a in _|. makes _a followed by a dot. */
  let prefix = Token.append(l, char);
  let joined =
    Form.is_potential_token(prefix)
    && (
      Token.is_potential_operator(prefix)
      || Token.is_potential_operand(prefix)
      || Token.is_empty_tuple(prefix)
      || Token.is_empty_list(prefix)
      || Token.is_empty_module(prefix)
    );
  let l = joined ? prefix : l;
  let id = Zipper.adjacent_monotile_or_new_id(Right, z);
  let+ z = z |> Caret.set(Outer) |> Zipper.delete(Right);
  let (_, label, _) = Form.Expansion.typed(place(z, ~root), l);
  let z =
    /* If both are leading expanders and r is not a delimiter of l (as `test`
     * is of `hint`), put r down first to prevent possible theft of trailing
     * delimiters; see Issue #1907. Otherwise process ltr so l can claim r. */
    Form.Expansion.is_leading(l)
    && Form.Expansion.is_leading(r)
    && !List.mem(label, r, ~equal=String.equal)
      ? z
        |> insert_shard(~auto_indent, ~id=Id.mk(), ~d=Right, r)
        |> insert_shard(~auto_indent, ~id, ~d=Left, l)
      : {
        let put_down = (d, ~id, t, z) =>
          insert_shard_core(
            ~put_down=Zipper.put_down_seg(d),
            ~auto_indent,
            ~id,
            t,
            z,
            ~root,
          );
        /* The halves of a pair of brackets are one another's, whatever follows:
         * `f () a)`. But `test` and `end` are the `hint`'s, if it waits. */
        let is_pair =
          label == [l, r]
          && !
               Option.exists(Zipper.find_missing_shard(l, z), ~f=t =>
                 Tile.l_shard(t) > 0
               );
        let left =
          is_pair
            ? put_down(Left, ~id, l, z)
            : insert_shard(~auto_indent, ~id, ~d=Left, l, z);
        if (Form.Expansion.is_leading(l)
            && List.length(label) > 2
            && List.mem(label, r, ~equal=String.equal)) {
          /* The right one is a delimiter of the left one, which takes all that
           * it can from what follows before the two are put together: with the
           * right one in its place, it can stand around the caret, and what
           * follows is out of its reach (the `else` of `ifthen a else 1`). */
          left |> put_down(Right, ~id=Id.mk(), r) |> Zipper.rescan;
        } else {
          /* A form that waits for the right one takes it before what follows:
           * in `let xin a, b = a`, the `let` gets the `in`, not the `=` after
           * it. */
          left |> insert_shard(~auto_indent, ~id=Id.mk(), ~d=Right, r);
        };
      };
  /* The character reads what the halves make: which form it opens
   * (Relatives.sort), and a new line's indentation. So the forms are matched
   * again before it is there: a bracket closed by what follows would stand
   * around the caret then, and the forms outside it are out of reach (the last
   * `in` of `let x = 1 in )= 1 in`, with a `(` typed into the first). */
  let halves = z |> read_on(~root) |> Zipper.rescan;
  let z = Zipper.remold_regrout(Right, halves, ~root);
  switch (Siblings.neighbor(Left, z.relatives.siblings)) {
  | _ when joined => z
  /* A hole takes the place of the space typed. */
  | Some(Grout(g)) when String.equal(Token.space, char) =>
    let hole =
      Piece.Grout({
        ...g,
        spaces: 1,
      });
    Zipper.put_down_seg(Left, [hole], halves);
  | None
  | Some(Grout(_) | Tile(_) | Secondary(_) | Projector(_)) =>
    z
    |> insert_at_caret(~auto_indent, ~id=Id.mk(), char, ~root)
    |> move_into_quote(char)
  };
};

/* If the caret is precisely between two tokens, which
 * can become a valid token if merged, merge those tokens.
 * A form to the right is not taken apart for a word that is only typed before
 * its first delimiter, as `ty` before `fun`: a space may follow. But `typfun`
 * opens a form itself, and takes over what the `fun` had. */
let merge = (z: t, ~root): option(t) => {
  let (left, right) = Zipper.generalized_neighbors(z);
  /* The invocation keeps the probed word separate when a deletion
     exposes its neighbour. Merging here would discard the boundary
     before Reassociate.cut_runs can see it. Two shards of the same
     tile can still collapse into one and keep their id. */
  let probed =
    fun
    | Some(Piece.Tile(t)) =>
      Tile.arity(t) == 1 && Zipper.has_manual(z, t.id)
    | Some(Piece.Grout(_) | Secondary(_) | Projector(_))
    | None => false;
  let token = Option.bind(~f=Piece.token_of);
  switch (token(left), token(right)) {
  | (Some(l), Some(r))
      when
        !fuses(l, r)
        && Form.is_potential_token(Token.append(l, r))
        /* The whole comment is read together in Reassociate. Taking
           one adjacent tile here would drop its probe first. */
        && !Token.is_comment(l)
        && z.caret == Outer
        && !probed(left)
        && !probed(right)
        && !symbolic_edge(Left, l, z)
        && !symbolic_edge(Right, r, z)
        && (
          !has_multishard_right_sibling(z)
          || Form.Expansion.is_leading(Token.append(l, r))
        ) =>
    /* The merged token takes the place of both neighbors. When they are the
     * two shards of one tile (e.g. the `(` and `)` of an ap collapsing into
     * the nullary-ap token `()` when its argument is deleted), it keeps that
     * tile's id, so state keyed on the term's id (e.g. probes) survives. A
     * longer tile has another shard still holding the id (`if` and `then`
     * merging into `ifthen` leave `else`), and reassembly would take two
     * pieces sharing an id for one tile, so there replace_shard picks. */
    let id =
      switch (left, right) {
      | (Some(Tile(lt)), Some(Tile(rt)))
          when lt.id == rt.id && Tile.arity(lt) == 2 =>
        Some(lt.id)
      /* Only two shards of one binary tile keep their shared id on merge;
         every other pair needs a fresh id from replace_shard. */
      | _ => None
      };
    /* We remove the left manually, and then replace the right */
    let z = Zipper.delete(Left, z) |> Option.value_exn;
    let z =
      replace_shard(~id?, Right, Token.append(l, r), z, ~root)
      |> Option.value_exn;
    Some(Caret.set(Inner(Token.length(l) - 1), z));
  /* Only two adjacent tokens passing the merge guards above can merge;
     every other pair stays separate. */
  | _ => None
  };
};

/* Append char to a neighboring token if possible (biasing left, see
 * sibling_appendability), else insert it as a new token. */
let insert_or_append =
    (~auto_indent: bool, ~apart, char: string, z: t, ~root): option(t) => {
  let z = apart ? z : step_over_hole(char, z);
  switch (sibling_appendability(~apart, char, z)) {
  | Some((Right, t))
      when
        Option.is_some(Zipper.adjacent_monotile_id(Right, z))
        && keep_caret_inside_on_append(z) =>
    /* Prepend to a right monotile, keeping the caret Inner(0) inside the
     * merged token. The in-place insert skips adj_pos, whose move(Left)
     * would escape the enclosing tile/form (e.g. length(¦oo) + f). */
    Caret.set(Inner(0), z) |> replace_shard_inplace(Right, t, ~root)
  | appendability =>
    let z =
      Caret.set(
        switch (appendability) {
        | Some((Right, _)) => Inner(0)
        | None
        | Some((Left, _)) => Outer
        },
        z,
      );
    let+ z =
      switch (appendability) {
      | None =>
        let (id, z') = preserve_grout_id(~apart, char, z);
        let z' = insert_at_caret(~auto_indent, ~id, char, z', ~root);
        /* What the bracket is to hold keeps it apart from the one there */
        let hole = [Piece.mk_grout(Convex)];
        Some(
          parens_edge_case(char, z)
            ? Zipper.update_siblings(((l, r)) => (l, hole @ r), z') : z',
        );
      | Some((d, t)) => replace_shard(~auto_indent, d, t, z, ~root)
      };
    let z = Option.is_none(appendability) ? move_into_quote(char, z) : z;
    Option.value(merge(z, ~root), ~default=z);
  };
};

/* === SELECTION WRAPPING ===
 * When the user types an opening delimiter with an active selection,
 * wrap the selection in that delimiter rather than replacing it.
 * Balanced delimiters (parens, brackets, braces) create a wrapping
 * tile with the selection as child. Quote delimiters (double-quote,
 * backtick, hash) serialize the selection to text and create a
 * token or secondary piece. */

let is_opening_delimiter = Token.is_opening_bracket;

let delimiter_label = (char: string): FormLabel.t =>
  switch (Token.label_of_opening_bracket(char)) {
  | Some(lbl) => lbl
  | None => failwith("not a delimiter: " ++ char)
  };

/* Wrap selection in balanced delimiters. Creates the wrapping tile
 * as an ancestor with the content inside, retaining the selection. */
let wrap_balanced = (char: string, z: t, ~root): option(t) => {
  /* Sort is read before the remainders move: they are fragments of the
   * tokens already at this position, so the wrapping tile's mold is the
   * one it would get without them. */
  let sort = Relatives.sort(~root, z.relatives);
  /* A char-level selection holds whole boundary pieces; only the selected
   * characters go inside the new tile, the rest stay outside it. */
  let+ (left_rem, content, right_rem) =
    Zipper.split_char_selection(z, ~root);
  /* The offsets have been consumed by the split. The outside and
     the wrapped content are both read from a token boundary. */
  let z = Caret.set(Outer, z);
  /* Taking the selection out takes forms and tokens apart, and lets others
   * come together around it: the `let` and `in` that had the `=` between. And
   * what is left of a word can be a delimiter that a form there waits for: the
   * `in` of `let x = 1 inx`. So before the new form is put there: it stands
   * between them then, where they do not find one another. */
  let outside =
    (
      {
        ...z,
        selection: Selection.empty,
        relatives:
          z.relatives
          |> Relatives.prepend(Left, left_rem)
          |> Relatives.prepend(Right, right_rem),
      }
      |> read_on(~root)
      |> Zipper.rescan
    ).
      relatives;
  /* Wrapping an opener frees its closing symbol outside the new brackets. */
  let (pre, suf) = outside.siblings;
  let outside = {
    ...outside,
    siblings: (
      pre,
      Reassociate.join_run(~is_probed=Zipper.has_manual(z), suf),
    ),
  };
  let label = delimiter_label(char);
  let (form, sort) = Form.classify_label(sort, label);
  let ancestor: Ancestor.t = {
    id: Id.mk(),
    form,
    sort,
    shards: ([0], [1]),
    children: ([], []),
  };
  /* Re-ID incomplete shards in the content whose counterparts remain
   * outside, beside or around it. Wrapping places these at different nesting
   * levels, and shared IDs would cause MakeTerm to create duplicate
   * terms, leading to infinite recursion in the elaborator. */
  let outer_ids =
    (
      /* A tile completed by rescan has just taken a replacement for
         the selected shard. Its id still belongs to the outside. */
      Siblings.zip(z.relatives.siblings)
      @ Siblings.zip(outside.siblings)
      |> Segment.incomplete_tiles
      |> List.map(~f=(t: Tile.t) => t.id)
    )
    @ List.map(outside.ancestors, ~f=((a, _)) => a.id);
  let content =
    List.map(
      ~f=
        fun
        | Piece.Tile(t)
            when
              !Tile.is_complete(t)
              && List.mem(outer_ids, t.id, ~equal=Poly.equal) =>
          switch (Tile.effective_label(t)) {
          | [token] => Zipper.typed_piece(~id=Id.mk(), token, z, ~root)
          | _ =>
            Piece.Tile({
              ...t,
              id: Id.mk(),
            })
          }
        | p => p,
      content,
    );
  /* Recut only after separating the ids. A closing delimiter can join
     the next symbol, but the form it belonged to still owns its id. */
  let content =
    snd(
      read_on(
        {
          ...z,
          relatives: {
            siblings: ([], content),
            ancestors: [],
          },
        },
        ~root,
      ).
        relatives.
        siblings,
    );
  {
    /* Keep the protective newline outside the selected text. */

    ...z,
    caret: Outer,
    selection: Selection.mk(~focus=Right, content),
    relatives: {
      siblings: ([], Segment.closing_padding(content)),
      ancestors: [(ancestor, outside.siblings), ...outside.ancestors],
    },
  };
};

/* Get the text of a segment for wrapping in the given quote. A string's or a
 * label's is what was typed, with nothing for a hole; a comment has a space
 * for each hole. */
let quote_selection = (delim: string, z: t) => {
  let comment = Token.is_comment_delim(delim);
  let hole = comment ? " " : "";
  let (refractors, z) =
    comment ? Zipper.take_manuals(z.selection.content, z) : ([], z);
  let (text, _) =
    Printer.selected_text(~holes=hole, ~concave_holes=hole, ~refractors, z);
  (text, z);
};

let selected_text = (delim, z) => fst(quote_selection(delim, z));

/* Check if text is valid for wrapping in the given delimiter.
 * Comments allow linebreaks; strings and labels remain single-line. */
let wrapped_text = (delim, text) =>
  Token.is_comment_delim(delim)
    ? "#(" ++ text ++ ")#" : delim ++ text ++ delim;

let closed_comment = t =>
  switch (Token.comment(t)) {
  | Some(Comment(_)) => true
  | Some(UnclosedComment(_) | Whitespace(_))
  | None => false
  };

let is_valid_quote_content = (delim: string, text: string): bool =>
  Token.is_comment_delim(delim)
    ? closed_comment(wrapped_text(delim, text))
    : !String.contains(text, '\n') && !String.contains(text, delim.[0]);

/* Only a selection wholly inside one literal's body can wrap its contents.
   Across pieces or touching an opening/closing delimiter either cut can
   change the literal boundary. Returns half-open grapheme bounds (lo, hi). */
let literal_range = (z: t) => {
  let literal = (p, range) => {
    let* tok = Piece.token_of(p);
    Token.is_string_or_comment(tok) ? Some((p, tok, range)) : None;
  };
  switch (z.selection.content, Zipper.char_selection_offsets(z)) {
  | ([], _)
  | (_, (None, None)) => None
  | ([p], (left, right)) =>
    let* tok = Piece.token_of(p);
    if (!Token.is_string_or_comment(tok)) {
      None;
    } else {
      let len = Token.length(tok);
      let body =
        if (Token.is_comment(tok)) {
          let open_len = Token.is_block(tok) ? 2 : 1;
          let close_len = Token.is_block(tok) && closed_comment(tok) ? 2 : 0;
          switch (left, right) {
          | (Some(l), Some(r))
              when l + 1 >= open_len && r + 1 <= len - close_len =>
            Some((l + 1, r + 1))
          | (Some(l), None) when close_len == 0 && l + 1 >= open_len =>
            Some((l + 1, len))
          | (Some(_), Some(_) | None)
          | (None, Some(_) | None) => None
          };
        } else {
          switch (left, right) {
          | (Some(l), Some(r)) => Some((l + 1, r + 1))
          | (Some(_), None)
          | (None, Some(_) | None) => None
          };
        };
      Some((p, tok, body));
    };
  | ([first, ..._] as pieces, (left, right)) =>
    let start =
      Option.bind(left, ~f=_ => literal(Piece.l_shard_of(first), None));
    switch (start, right) {
    | (Some(_), _)
    | (None, None) => start
    | (None, Some(_)) =>
      literal(Piece.r_shard_of(List.last_exn(pieces)), None)
    };
  };
};

let unsafe_comment_wrap = (z: t) =>
  !Selection.is_empty(z.selection)
  && !Selection.is_buffer(z.selection)
  && Option.is_none(literal_range(z))
  && !is_valid_quote_content("#", selected_text("#", z));

/* Inserting a wrapped selection follows the same rule as typing at an
   inner caret. In particular, #b# inside "ac" is still one string. */
let insert_inside = (~auto_indent, z, text, (before, after), ~root) => {
  let prefix = before ++ text;
  let new_token = prefix ++ after;
  if (Form.is_potential_token(new_token)) {
    /* A leading combining mark merges into the preceding cluster. */
    let prefix_len = Token.length(prefix);
    let total_len = Token.length(new_token);
    if (prefix_len >= total_len) {
      z
      |> replace_shard_inplace(Right, new_token, ~root)
      |> Option.bind(~f=z => z |> Caret.set(Outer) |> Zipper.move(Right));
    } else {
      z
      |> Caret.set(Inner(max(0, prefix_len - 1)))
      |> replace_shard_inplace(Right, new_token, ~root);
    };
  } else if (Option.exists(
               Zipper.neighbor_token(Right, z),
               ~f=Token.is_comment,
             )) {
    let+ z = Zipper.delete(Right, Caret.set(Outer, z));
    let pieces = Zipper.exposed(new_token, z, ~root);
    let z = Zipper.replace_selected(Left, pieces, z);
    let target = min(Token.length(prefix), Token.length(new_token));
    let z = Zipper.move_over(Right, target, z) |> Option.value(~default=z);
    switch (Siblings.neighbor(Left, z.relatives.siblings)) {
    | Some(p)
        when auto_indent && text == Token.linebreak && Piece.is_linebreak(p) =>
      /* Releasing the rest of a comment may already have put the
         row's indentation back, for example after a forward Delete. */
      insert_indentation_spaces(
        ~present=Token.leading_spaces(after),
        ~linebreak_id=Piece.id(p),
        z,
      )
    | None
    | Some(_) => z /* Other cuts keep the literal text on both sides. */
    };
  } else {
    split(~auto_indent, z, text, before, after, ~root);
  };
};

/* Wrap selection in a quote delimiter (string, label, or comment).
 * Returns None if the text contains invalid characters, causing
 * fallthrough to normal insert behavior (selection replacement). */
let wrap_quote = (~auto_indent: bool, char: string, z: t, ~root): option(t) => {
  let original = z;
  let (text, z) = quote_selection(char, z);
  if (!is_valid_quote_content(char, text)) {
    Token.is_comment_delim(char) ? Some(original) : None;
  } else {
    let token = wrapped_text(char, text);
    let (z, parts) =
      Zipper.normalize_and_destroy_selection(z, ~replacement=token, ~root);
    switch (z.caret, Zipper.neighbor_tokens(z)) {
    | (Inner(idx), (_, Some(t))) =>
      let parts =
        Option.value_or_thunk(parts, ~default=() =>
          Token.split_nth(t, idx + 1)
        );
      insert_inside(~auto_indent, z, token, parts, ~root);
    | _ =>
      let piece =
        if (Token.is_comment_delim(char)) {
          Piece.mk_secondary(Id.mk(), token);
        } else {
          let sort = Relatives.sort(~root, z.relatives);
          let (form, sort) = Form.classify_label(sort, [token]);
          Piece.Tile({
            id: Id.mk(),
            form,
            sort,
            shards: [0],
            children: [],
          });
        };
      Some(Zipper.insert_segment(z, [piece]));
    };
  };
};

let is_quote = s =>
  s == "'" || Token.is_string_delim(s) || Token.is_quoted_label_delim(s);

/* Insert plain characters. As in wrap_balanced, keep the original text
 * selected with the caret at its right edge, even for a backwards drag. */
let wrap_inside_literal = (char, z: t, (p, tok, lo, hi), ~root) => {
  let (head, rest) = Token.split_nth(tok, lo);
  let (middle, tail) = Token.split_nth(rest, hi - lo);
  if (String.for_all(middle, ~f=c => c == ' ' || c == '\t')
      || is_quote(char)
      && is_quote(middle)) {
    None;
  } else {
    let close =
      is_quote(char) ? char : List.last_exn(delimiter_label(char));
    let prefix = head ++ char;
    let through = prefix ++ middle;
    let token = through ++ close ++ tail;
    /* Both insertions are at grapheme boundaries. If either sign joins
     * its neighbor, fall through to replacement instead of splitting it. */
    if (Token.length(token) != Token.length(tok) + 2) {
      None;
    } else if (Token.is_comment(tok)) {
      /* An inserted bracket next to a hash can form or break a raw pair.
         Keep the selection in the resulting comment and return any
         released suffix to the code on the right. */
      let end_ = Token.length(through);
      switch (Language.QuotedText.split(token)) {
      | [note, ...rest]
          when Token.is_comment(note) && Token.length(note) > end_ =>
        let wrapped = Piece.mk_secondary(Piece.id(p), note);
        let suffix =
          Zipper.exposed_pieces(Form.exposed_tokens(rest), z, ~root);
        Some({
          ...z,
          relatives: Relatives.prepend(Right, suffix, z.relatives),
          caret: Inner(end_ - 1),
          selection:
            Selection.mk(
              ~focus=Right,
              ~anchor_caret=Inner(Token.length(prefix) - 1),
              [wrapped],
            ),
        });
      | []
      | [_, ..._] => None
      };
    } else {
      let piece = Zipper.typed_piece(~id=Piece.id(p), token, z, ~root);
      Some({
        ...z,
        caret: Inner(Token.length(through) - 1),
        selection:
          Selection.mk(
            ~focus=Right,
            ~anchor_caret=Inner(Token.length(prefix) - 1),
            [piece],
          ),
      });
    };
  };
};

/* Try to wrap selection in a delimiter. Returns Some if wrapping
 * occurred, None to fall through to normal insert behavior. */
let try_wrap_selection =
    (~auto_indent: bool=true, char: string, z: t, ~root): option(t) =>
  if (is_opening_delimiter(char)) {
    wrap_balanced(char, z, ~root);
  } else if (Token.is_string_or_comment_delim(char)) {
    wrap_quote(~auto_indent, char, z, ~root);
  } else {
    None;
  };

/* Only typing a key has text-field behavior. An explicit comment command
 * still calls try_wrap_selection directly. */
let wrap_typed = (~auto_indent, ~split_literal, char, z: t, ~root) =>
  switch (literal_range(z)) {
  /* Wrapping the selected delimiter would put it back a second time. */
  | Some((_, _, None)) => None
  | Some((p, tok, Some((lo, hi)))) =>
    if (Token.closing_quote(char, tok)) {
      Option.bind(split_literal, ~f=split => split(char, z, ~root));
    } else if (Token.is_quoted_label(tok)) {
      try_wrap_selection(~auto_indent, char, z, ~root);
    } else if (lo < hi && (is_opening_delimiter(char) || is_quote(char))) {
      wrap_inside_literal(char, z, (p, tok, lo, hi), ~root);
    } else {
      None;
    }
  /* Outside one partial literal the selection wraps as code. */
  | None => try_wrap_selection(~auto_indent, char, z, ~root)
  };

let go =
    (
      ~auto_indent: bool,
      ~apart,
      ~keyboard,
      ~split_literal=?,
      char: string,
      z: t,
      ~root,
    )
    : option(t) => {
  switch (
    !List.is_empty(z.selection.content)
      ? wrap_typed(~auto_indent, ~split_literal, char, z, ~root) : None
  ) {
  | Some(z) => Some(z)
  | None =>
    let (z, parts) =
      List.is_empty(z.selection.content)
        ? (z, None)
        : Zipper.normalize_and_destroy_selection(z, ~replacement=char, ~root);
    let closes = t => Token.closing_quote(char, t);
    switch (z.caret, neighbor_tokens(z)) {
    | (Inner(0), (_, Some(t)))
        when
          keyboard
          && char == "("
          && Token.is_comment_delim(fst(Token.split_nth(t, 1)))
          && Token.is_comment(t)
          && !Token.is_block(t) =>
      let parts =
        Option.value_or_thunk(parts, ~default=() => Token.split_nth(t, 1));
      let* z = insert_inside(~auto_indent, z, "()#", parts, ~root);
      let+ z = Zipper.move(Left, z);
      Caret.set(Inner(1), z);
    | (Outer, (Some("#"), _)) when keyboard && char == "(" =>
      let* z = replace_shard(Left, "#()#", z, ~root);
      let+ z = Zipper.move(Left, z);
      Caret.set(Inner(1), z);
    | (_, (_, Some(t))) when closes(t) =>
      let* z =
        switch (parts) {
        | None => Some(z)
        | Some((l, r)) => replace_shard_inplace(Right, l ++ r, z, ~root)
        };
      z |> Caret.set(Outer) |> Zipper.move(Right);
    | (Outer, (Some(t), _)) when !apart && closes(t) => Some(z)
    | (Inner(idx), (_, Some(t)))
        when
          keyboard
          && char == "\n"
          && Token.is_comment(t)
          && !Token.is_block(t) =>
      /* Keep the entire continuation in one note. Reading the suffix
         on its own would let a later hash start a separate note. */
      let (before, after) =
        Option.value_or_thunk(parts, ~default=() =>
          Token.split_nth(t, idx + 1)
        );
      let+ z = replace_shard_inplace(Right, "# " ++ after, z, ~root);
      Zipper.replace_selected(
        Right,
        Zipper.exposed(before ++ "\n", z, ~root),
        z,
      )
      |> Caret.set(Inner(1));
    | (Inner(idx), (_, Some(t))) =>
      let (prefix, _) as parts =
        Option.value_or_thunk(parts, ~default=() =>
          Token.split_nth(t, idx + 1)
        );
      let char =
        /* Only continuation rows take the comment's indentation.
           Enter ends an unfinished comment and returns to code. */
        if (auto_indent
            && char == "\n"
            && closed_comment(t)
            && Token.is_block(t)) {
          let lines = String.split(prefix, ~on='\n');
          let indent =
            if (List.length(lines) == 1) {
              let measured =
                Measured.of_segment(
                  Zipper.unselect_and_zip(z),
                  Id.Map.empty,
                  Id.Map.empty,
                );
              switch (Zipper.generalized_neighbor(Right, z)) {
              | Some(p) => Measured.find_p(p, measured).origin.col
              | None => 0
              };
            } else {
              Token.leading_spaces(List.last_exn(lines));
            };
          "\n" ++ String.make(indent, ' ');
        } else {
          char;
        };
      insert_inside(~auto_indent, z, char, parts, ~root);
    | (Inner(_), (_, None)) => None
    | (Outer, (left, _)) =>
      /* Across a zero-width hole the first key is still text, so
         decide whether to pair a quote only at the actual seam. */
      let z =
        Option.is_none(left)
          ? Option.value(Zipper.in_comment(z), ~default=z) : z;
      insert_or_append(~auto_indent, ~apart, char, z, ~root);
    };
  };
};

/* What it leaves is not settled, and may trigger something then: see
 * Settle.trigger. */
let insert =
    (
      ~keyboard,
      ~auto_indent: bool=true,
      ~apart=false,
      ~split_literal=?,
      char: string,
      z: t,
      ~root,
    )
    : option(t) => {
  let char =
    switch (char, z.caret, Zipper.caret_token(z)) {
    /* Grapheme segmentation keeps a CRLF pair together during paste. */
    | ("\r\n", _, _) => Token.linebreak
    | ("\t", Inner(_), Some(t)) when Token.is_string_or_comment(t) => char
    /* The end of an unfinished comment is still in its text. */
    | ("\t", Outer, _) when Option.is_some(Zipper.in_comment(z)) => char
    | ("\t", _, _) => Token.in_code(char)
    | _ => char
    };
  go(~auto_indent, ~apart, ~keyboard, ~split_literal?, char, z, ~root);
};

let go = insert(~keyboard=false);
let key = (~split_literal=?, c, z, ~root) =>
  insert(~keyboard=true, ~split_literal?, c, z, ~root);
