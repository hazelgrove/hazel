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
  if (Token.is_potential_operator(t) && !Form.is_potential_token(t)) {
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

/* In quoted text words are runs of letters, marks, digits and underscores.
   Classify a grapheme by its first code point, so the variation selector
   of a symbol cannot turn it into a letter. */
let word_char =
  StringUtil.(unicode_match(unicode_regexp({|^[\p{L}\p{M}\p{N}_]|})));

let text_word_edge = (d: Direction.t, content: string, pos: int) => {
  let chars = Unicode.to_array(content);
  let step = d == Left ? (-1) : 1;
  let rec skip = (words, i) => {
    let j = d == Left ? i - 1 : i;
    j >= 0 && j < Array.length(chars) && word_char(chars[j]) == words
      ? skip(words, i + step) : i;
  };
  skip(true, skip(false, pos));
};

/* An Inner caret belongs to the token on the right. Replace it from
   the side where the caret should end up, so re-lexing can leave more
   than one token. Inside quotes both delimiters stay in the token. */
let delete_token = (d: Direction.t, z: t, ~root): option(t) =>
  switch (z.caret) {
  | Outer => delete(d, z)
  | Inner(idx) =>
    let* token = Zipper.caret_token(z);
    let pos = idx + 1;
    if (Token.is_string_or_comment(token)) {
      /* Cut the 1-byte ASCII delimiters from each side before segmenting
         content, so a combining mark after the opener or a Prepend char
         before the closer is treated as content rather than delimiter. */
      let (open_d, close_d) = Token.delims(token);
      let (left_of_caret, right_of_caret) = Token.split_nth(token, pos);
      let left_content =
        String.sub(
          left_of_caret,
          ~pos=1,
          ~len=String.length(left_of_caret) - 1,
        );
      let right_content =
        String.sub(
          right_of_caret,
          ~pos=0,
          ~len=String.length(right_of_caret) - 1,
        );
      let (kept_left, kept_right) =
        switch (d) {
        | Left =>
          let edge =
            text_word_edge(Left, left_content, Unicode.length(left_content));
          (fst(Token.split_nth(left_content, edge)), right_content);
        | Right =>
          let edge = text_word_edge(Right, right_content, 0);
          (left_content, snd(Token.split_nth(right_content, edge)));
        };
      let before = open_d ++ kept_left;
      let next = before ++ kept_right ++ close_d;
      /* Concatenating around the cut can merge adjacent clusters (e.g. a
         Prepend code point joining the closing delimiter), shortening the
         token by one grapheme. */
      let caret_idx =
        max(0, min(Token.length(before) - 1, Token.length(next) - 2));
      Insert.replace_shard_inplace(Right, next, z, ~root)
      |> Option.map(~f=Caret.set(Inner(caret_idx)));
    } else {
      let (before, after) = Token.split_nth(token, pos);
      let z = Caret.set(Outer, z);
      switch (d) {
      | Left
          when
            Form.is_potential_token(token) && !Form.is_potential_token(after) =>
        /* A suffix like >> or .23 needs more than one piece. Read only
           that suffix so partially typed pieces cannot absorb a neighbor. */
        let* z = Zipper.delete(Right, z);
        let+ typed = type_chars(Token.to_list(after), Zipper.init(), ~root);
        let pieces =
          Zipper.zip(typed) |> List.filter(~f=p => !Piece.is_grout(p));
        put_down_no_reassemble(pieces, z);
      | Left => replace_token(Right, ~caret_at=0, after, z, ~root)
      | Right =>
        let* z = move(Right, z);
        replace_token(Left, ~caret_at=pos, before, z, ~root);
      };
    };
  };

/* Destruct plus cleanup: merge, remold_regrout, merge again (grout
 * removed by remold_regrout can expose a second merge), then
 * rescan_reassemble. */
let destruct_with_cleanup = (d: Direction.t, z: t, ~root): option(t) => {
  let+ z = destruct(d, z, ~root);
  let z =
    z
    |> Insert.merge_or_noop(~root)
    |> remold_regrout(d, ~root)
    |> Insert.merge_or_noop(~root);
  Zipper.rescan_reassemble(d, z, ~root);
};

let is_multiline_comment: option(Piece.t) => bool =
  fun
  | Some(Secondary(w))
      when
        Secondary.is_comment(w)
        && String.contains(Secondary.get_string(w.content), '\n') =>
    true
  | Some(Secondary(_) | Tile(_) | Grout(_) | Projector(_))
  | None => false;

let destroy_line_selection = (z: t, ~root): t =>
  if (Selection.is_empty(z.selection)) {
    z;
  } else {
    let z = Zipper.normalize_char_selection(z);
    let z = capture(z);
    let z = destroy_selection(z);
    let z =
      z
      |> Insert.merge_or_noop(~root)
      |> remold_regrout(Left, ~root)
      |> Insert.merge_or_noop(~root);
    Zipper.rescan_reassemble(Left, z, ~root);
  };

/* Delete from caret to start of line (Cmd+Backspace). Inside a multiline
 * comment, Select.to_linebreak steps by character and stops at the
 * comment's internal linebreak; normalizing keeps the rest of the comment.
 * On the comment's first row, delete back to its opening delimiter; from
 * just after it, continue as from before the comment. Elsewhere select
 * by token, stopping at a multiline comment that ends on this row, then
 * delete that comment's part of the row, keeping its closing delimiter. */
let delete_to_line_start = (z: t, ~root): option(t) => {
  let in_multiline_comment =
    switch (z.caret, Zipper.caret_token(z)) {
    | (Inner(idx), Some(token)) when Zipper.multiline_step(Left, z) =>
      Some((idx, fst(Token.split_nth(token, idx + 1))))
    | (Inner(_) | Outer, _) => None
    };
  let row_start = ((left, _) as neighbors) =>
    Zipper.linebreak_on(Left, neighbors) || is_multiline_comment(left);
  let rec select_chars = (n, z) =>
    n <= 0
      ? Some(z)
      : Option.bind(Select.local_by_char(Left, z), ~f=select_chars(n - 1));
  let* z =
    switch (in_multiline_comment) {
    | Some((_, before)) when String.contains(before, '\n') =>
      Select.to_linebreak(Left, z)
    | Some((idx, _)) when idx > 0 => select_chars(idx, z)
    | Some(_)
    | None =>
      let z =
        Option.is_some(in_multiline_comment)
          ? Zipper.Caret.set(Outer, z) : z;
      row_start(Zipper.generalized_neighbors(z))
        ? Some(z) : Zipper.do_until(Select.local(Left), row_start, z);
    };
  let z = destroy_line_selection(z, ~root);
  switch (z.caret, Zipper.generalized_neighbor(Left, z)) {
  | (Outer, left) when is_multiline_comment(left) =>
    let* z = Move.by_char(Left, z);
    let* z = Select.to_linebreak(Left, z);
    Some(destroy_line_selection(z, ~root));
  | (Outer | Inner(_), _) => Some(z)
  };
};

let go_local =
    (d: Direction.t, chunk: Action.chunkiness, z: t, ~root): option(t) => {
  /* a projector is taken away by backspace right after it, not by deleting
     what comes next */
  let stripped = d == Left && z.caret == Outer ? Triggers.destruct(z) : None;
  switch (stripped) {
  | Some(z) => Some(z)
  | None =>
    switch (chunk) {
    /* BySmart is only meaningful for selection; destruct treats it as ByChar */
    | Action.ByChar
    | Action.BySmart =>
      /* Indent-level backspace: within the line's AUTO-INDENT width,
         delete an indent unit (2 spaces) per press; spaces the user
         typed beyond the indent are real material, one per press */
      switch (d, leading_whitespace_context(z)) {
      | (Left, Some((n, lb_id))) when n > 0 =>
        let level =
          Indentation.level_of(~target_id=lb_id, Zipper.unselect_and_zip(z));
        let to_delete = n > level ? 1 : min(2, n);
        let+ z = delete_spaces(to_delete, z);
        let z =
          z
          |> Insert.merge_or_noop(~root)
          |> remold_regrout(d, ~root)
          |> Insert.merge_or_noop(~root);
        Zipper.rescan_reassemble(d, z, ~root);
      | _ => destruct_with_cleanup(d, z, ~root)
      }
    | Action.ByToken =>
      if (z.caret == Outer && d == Left && left_neighbor_is_whitespace(z)) {
        let+ z = hungry_delete(z, false);
        let z =
          z
          |> Insert.merge_or_noop(~root)
          |> remold_regrout(d, ~root)
          |> Insert.merge_or_noop(~root);
        Zipper.rescan_reassemble(d, z, ~root);
      } else {
        let+ z = delete_token(d, z, ~root);
        let z =
          z
          |> Insert.merge_or_noop(~root)
          |> remold_regrout(d, ~root)
          |> Insert.merge_or_noop(~root);
        Zipper.rescan_reassemble(d, z, ~root);
      }
    }
  };
};

let go = (destruct: Action.destruct, z: t, ~root): option(t) => {
  Grout.suppressed_space := None;
  switch (destruct) {
  /* a selection is what gets deleted, by every key */
  | Local(d, _)
  | Line(d) when !Selection.is_empty(z.selection) =>
    destruct_with_cleanup(d, z, ~root)
  | Local(d, chunk) => go_local(d, chunk, z, ~root)
  | Line(Left) => delete_to_line_start(z, ~root)
  | Line(Right) => None /* Not yet implemented */
  };
};
