open Zipper;
open Util;
open OptUtil.Syntax;
open Poly;

/* Captures the UUID of a single grout or tile about to be deleted
 * so as to transfer that id to its replacement if possible. See
 * also Insert.preserve_grout_id */
let capture = (z): t => {
  let junk_id =
    switch (z.selection.content) {
    | [Tile(t)] when Tile.arity(t) == 1 => Some(t.id)
    | [Tile(t)]
        when
          List.length(Tile.effective_label(t)) == 1
          && !
               List.exists(
                 ~f=(tt: Tile.t) => tt.id == t.id,
                 Relatives.local_missing_shards(z.relatives),
               ) =>
      /* Don't want to capture the UUID if there are other shards
       * that will persist with that id. This is a subtle condition,
       * reliant on the selection being length 1 */
      Some(t.id)
    | [Grout(g)] => Some(g.id)
    | _ => None
    };
  Grout.cache_id(junk_id);
  z;
};

/* Caret sits in a line's leading whitespace: only spaces between it
   and an actual linebreak (segment start doesn't count). Returns the
   space count and the linebreak's id. */
let leading_whitespace_context = (z: t): option((int, Id.t)) =>
  if (!List.is_empty(z.selection.content) || z.caret != Outer) {
    None;
  } else {
    let (left_sibs, _) = z.relatives.siblings;
    let rec count_spaces = (sibs, n) =>
      switch (sibs) {
      | [] => None /* Start of segment is not a line start */
      | [p, ...rest] when Piece.is_space(p) => count_spaces(rest, n + 1)
      | [Piece.Secondary(w), ..._] when Piece.is_linebreak(Secondary(w)) =>
        Some((n, w.id))
      | _ => None
      };
    count_spaces(List.rev(left_sibs), 0);
  };

let left_neighbor_is_whitespace = (z: t): bool =>
  Zipper.generalized_neighbor(Left, z)
  |> Option.exists(~f=Piece.is_whitespace);

let delete = (d: Direction.t, z: t): option(t) => {
  let+ z = select(d, z);
  let z = capture(z);
  destroy_selection(z);
};

/* Insert the characters `cs` one by one, as if the user had typed them. */
let type_chars = (cs: list(Token.t), z: t, ~root): option(t) =>
  OptUtil.fold_left_opt((z, c) => Insert.go(c, z, ~root), cs, z);

/* Unwrap a string/comment/label: delete the token and retype its content.
 * This is the inverse of selection wrapping for quote delimiters. */
let unwrap_quote = (d: Direction.t, t: Token.t, z: t, ~root): option(t) => {
  let content = String.sub(t, ~pos=1, ~len=String.length(t) - 2);
  let* z = delete(d, z);
  type_chars(Token.to_list(content), z, ~root);
};

/* Replace the `d`-neighbor token with `t`, a shortened form of it. Operator
 * characters may no longer make one token (e.g. `>>` from `=>>`), and shard
 * replacement would keep them as one malformed token, so instead delete the
 * neighbor and retype `t`, letting it re-lex (`>` `>`). Other remainders
 * stay whole, so that what is typed next can complete them (`.5` from
 * `1.5`). `caret_at` is the number of characters of `t` that should end up
 * left of the caret. */
let replace_token =
    (d: Direction.t, ~caret_at: int, t: Token.t, z: t, ~root): option(t) =>
  if (Token.is_potential_operator(t) && !Token.is_potential_token(t)) {
    let left_len = (z: t) => List.length(fst(z.relatives.siblings));
    let chars = Token.to_list(t);
    let* z = delete(d, z);
    /* Typing the characters left of the caret shows where the caret
     * belongs; typing the rest (which may add grout) overshoots it. */
    let* z_caret =
      type_chars(fst(ListUtil.split_n(caret_at, chars)), z, ~root);
    let* z = type_chars(chars, z, ~root);
    let rec back_to = (z: t) =>
      left_len(z) <= left_len(z_caret)
        ? Some(z) : Option.bind(Zipper.move(Left, z), ~f=back_to);
    back_to(z);
  } else {
    Insert.replace_shard(d, t, z, ~root);
  };

let outer = (d: Direction.t, z: t, ~root): option(t) =>
  switch (Zipper.neighbor_token(d, z)) {
  | None => delete(d, z)
  | Some(t) when Token.is_string_or_comment(t) =>
    unwrap_quote(d, t, z, ~root)
  | Some(t) when Token.length(t) > 1 =>
    let t' = Token.rm_edge(d, t);
    replace_token(
      d,
      ~caret_at=d == Left ? Token.length(t') : 0,
      t',
      z,
      ~root,
    );
  | Some(_) => delete(d, z)
  };

/* Remove the nth character of the right-neighbor token, caret at the
 * token's start. The caret ends up after the first `idx` characters. */
let rm_nth_right = (idx, t, z, ~root) =>
  replace_token(Right, ~caret_at=idx, Token.rm_nth(t, idx), z, ~root);

let inner_left = (idx: int, z: t, ~root): option(t) =>
  switch (Zipper.neighbor_token(Right, z)) {
  | Some(t) when Token.is_string_or_comment(t) && idx == 0 =>
    unwrap_quote(Right, t, z |> Caret.set(Outer), ~root)
  | Some(t) =>
    let z = Caret.set(idx == 0 ? Outer : Inner(idx - 1), z);
    let+ z_init = rm_nth_right(idx, t, z, ~root);
    let z_final = Zipper.remold_regrout(Left, z_init, ~root);
    Insert.adjust_caret_pos(~z_final, ~z_init);
  | None => z |> Caret.set(Outer) |> delete(Right)
  };

let is_last_inner_pos = (t, idx) => Token.length(t) - 2 == idx;

let inner_right = (idx: int, z: t, ~root): option(t) =>
  switch (Zipper.neighbor_token(Right, z)) {
  | Some(t) when Token.is_string_or_comment(t) && is_last_inner_pos(t, idx) =>
    unwrap_quote(Right, t, z |> Caret.set(Outer), ~root)
  | Some(t) =>
    let* z = rm_nth_right(idx + 1, t, z, ~root);
    is_last_inner_pos(t, idx)
      ? z |> Caret.set(Outer) |> Zipper.move(Right) : Some(z);
  | None => z |> Caret.set(Outer) |> delete(Left)
  };

let destruct = (d: Direction.t, z: t, ~root): option(t) =>
  switch (z.caret) {
  | _ when !List.is_empty(z.selection.content) =>
    let z = Zipper.normalize_char_selection(z);
    Some(z |> capture |> destroy_selection);
  | Outer => outer(d, z, ~root)
  | Inner(idx) =>
    switch (d) {
    | Left => inner_left(idx, z, ~root)
    | Right => inner_right(idx, z, ~root)
    }
  };

/* Delete multiple spaces (for indent-level backspace) */
let rec delete_spaces = (n: int, z: t): option(t) =>
  if (n <= 0) {
    Some(z);
  } else {
    switch (delete(Left, z)) {
    | None => Some(z)
    | Some(z) => delete_spaces(n - 1, z)
    };
  };

/* Hungry delete: delete all contiguous whitespace to the left,
   including at most one linebreak. Stops at non-whitespace or
   after consuming one linebreak. */
let rec hungry_delete = (z: t, seen_linebreak: bool): option(t) =>
  switch (Zipper.generalized_neighbor(Left, z)) {
  | Some(p) when Piece.is_space(p) =>
    let* z = delete(Left, z);
    hungry_delete(z, seen_linebreak);
  | Some(p) when Piece.is_linebreak(p) && !seen_linebreak =>
    let* z = delete(Left, z);
    hungry_delete(z, true);
  | _ => Some(z)
  };

/* An Inner caret belongs to the token on the right. Replace it from
   the side where the caret should end up, so re-lexing can leave more
   than one token. Inside quotes both delimiters stay in the token. */
let delete_token = (d: Direction.t, z: t, ~root): option(t) =>
  switch (z.caret) {
  | Outer when d == Left && left_neighbor_is_whitespace(z) =>
    hungry_delete(z, false)
  | Outer => delete(d, z)
  | Inner(idx) =>
    let* token = Zipper.caret_token(z);
    let pos = idx + 1;
    if (Token.is_string_or_comment(token)) {
      let edge = Move.text_word_edge(d, token, pos);
      let lo = min(pos, edge);
      let (before, _) = Token.split_nth(token, lo);
      let (_, after) = Token.split_nth(token, max(pos, edge));
      Insert.replace_shard_inplace(Right, before ++ after, z, ~root)
      |> Option.map(~f=Caret.set(Inner(lo - 1)));
    } else {
      let (before, after) = Token.split_nth(token, pos);
      let z = Caret.set(Outer, z);
      switch (d) {
      | Left => replace_token(Right, ~caret_at=0, after, z, ~root)
      | Right =>
        let* z = move(Right, z);
        replace_token(Left, ~caret_at=pos, before, z, ~root);
      };
    };
  };

/* Regrouting can expose a second merge. */
let cleanup = (d: Direction.t, z: t, ~root): t =>
  z
  |> Insert.merge_or_noop(~root)
  |> remold_regrout(d, ~root)
  |> Insert.merge_or_noop(~root)
  |> Zipper.rescan_reassemble(d, ~root);

/* Delete to the same boundary as Shift+Home/End. On the first row of
   a multiline comment, Cmd+Backspace stops at its opening #. From just
   inside it, continue as from before the comment. Ctrl+K at the end of
   the line takes the newline itself. */
let delete_to_linebreak = (d: Direction.t, z: t, ~root): option(t) => {
  let* selected =
    switch (d, z.caret, Zipper.caret_token(z)) {
    | (Left, Inner(i), Some(token))
        when
          Zipper.multiline_step(Left, z)
          && !String.contains(fst(Token.split_nth(token, i + 1)), '\n') =>
      if (i == 0) {
        Select.to_linebreak(Left, Caret.set(Outer, z));
      } else {
        let+ z = Select.local_by_char(Left, z);
        Caret.set(Inner(0), z);
      }
    | (Right, _, _) when Zipper.text_linebreak_on(Right, z) =>
      Select.local_by_char(Right, z)
    | _ => Select.to_linebreak(d, z)
    };
  Selection.is_empty(selected.selection)
    ? Some(z)
    : destruct(d, selected, ~root) |> Option.map(~f=cleanup(d, ~root));
};

let go_local =
    (d: Direction.t, chunk: Action.chunkiness, z: t, ~root): option(t) => {
  /* a projector is taken away by backspace right after it, not by deleting
     what comes next */
  let stripped = d == Left && z.caret == Outer ? Triggers.destruct(z) : None;
  switch (stripped) {
  | Some(z) => Some(z)
  | None =>
    let+ z =
      switch (chunk) {
      | Action.ByToken => delete_token(d, z, ~root)
      /* BySmart is only meaningful for selection; destruct treats it as ByChar */
      | Action.ByChar
      | Action.BySmart =>
        /* Indent-level backspace: within the line's AUTO-INDENT width,
           delete an indent unit (2 spaces) per press; spaces the user
           typed beyond the indent are real material, one per press */
        switch (d, leading_whitespace_context(z)) {
        | (Left, Some((n, lb_id))) when n > 0 =>
          let level =
            Indentation.level_of(
              ~target_id=lb_id,
              Zipper.unselect_and_zip(z),
            );
          let to_delete = n > level ? 1 : min(2, n);
          delete_spaces(to_delete, z);
        | _ => destruct(d, z, ~root)
        }
      };
    cleanup(d, z, ~root);
  };
};

let go = (action: Action.destruct, z: t, ~root): option(t) => {
  Grout.suppressed_space := None;
  switch (action) {
  /* a selection is what gets deleted, by every key */
  | Local(d, _)
  | Line(d) when !Selection.is_empty(z.selection) =>
    destruct(d, z, ~root) |> Option.map(~f=cleanup(d, ~root))
  | Local(d, chunk) => go_local(d, chunk, z, ~root)
  | Line(d) => delete_to_linebreak(d, z, ~root)
  };
};
