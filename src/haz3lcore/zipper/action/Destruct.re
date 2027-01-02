open Zipper;
open Util;
open OptUtil.Syntax;
open Poly;

/* Only a replacement at this deletion can inherit the piece's id.
   Filling the hole transfers it back (Insert.preserve_grout_id). */
let remove_selection = (z: t) => {
  let grout_id =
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
      /* A shard left in the program still owns the form's id. */
      Some(t.id)
    | [Grout(g)] => Some(g.id)
    | []
    | [Tile(_) | Secondary(_) | Projector(_)]
    | [_, _, ..._] => None
    };
  (destroy_selection(z), grout_id);
};

let delete_selection = (z: t, ~root) =>
  switch (z.selection.content, z.relatives) {
  /* A deletion of nothing must leave both history stacks alone. The
     sole implicit hole in an empty editor will only be put back. */
  | ([], _)
  | ([Grout({ spaces: 0, _ })], { siblings: ([], []), ancestors: [] }) =>
    None
  | ([_, ..._], _) =>
    /* Normalizing a range within one token can consume the entire
       selection, leaving only the characters that are to be kept. */
    let z = Zipper.normalize_char_selection(z, ~root);
    Some(remove_selection(z));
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

let remove_neighbor = (d, z, ~root) =>
  select(d, z) |> Option.bind(~f=delete_selection(~root));

let without_id = z => (z, None);

/* Unwrap a string/comment/label: delete the token and retype its content.
 * This is the inverse of selection wrapping for quote delimiters. */
let unwrap_quote = (d: Direction.t, t: Token.t, z: t, ~root): option(t) => {
  let content = String.sub(t, ~pos=1, ~len=String.length(t) - 2);
  let was = z;
  let* z = delete(d, z);
  Settle.type_text(~was, Token.to_list(content), z, ~root);
};

let outer = (d: Direction.t, z: t, ~root) =>
  switch (Zipper.neighbor_token(d, z)) {
  | None => remove_neighbor(d, z, ~root)
  | Some(t) when Token.is_string_or_comment(t) =>
    unwrap_quote(d, t, z, ~root) |> Option.map(~f=without_id)
  | Some(t) when Token.length(t) > 1 =>
    let t' = Token.rm_edge(d, t);
    Insert.replace_shard(d, t', z, ~root) |> Option.map(~f=without_id);
  | Some(_) => remove_neighbor(d, z, ~root)
  };

/* Remove the nth character of the right-neighbor token. */
let rm_nth_right = (idx, t, z, ~root) =>
  Insert.replace_shard(Right, Token.rm_nth(t, idx), z, ~root);

let inner_left = (idx: int, z: t, ~root): option(t) =>
  switch (Zipper.neighbor_token(Right, z)) {
  | Some(t) when Token.is_string_or_comment(t) && idx == 0 =>
    unwrap_quote(Right, t, z |> Caret.set(Outer), ~root)
  | Some(t) =>
    let z = Caret.set(idx == 0 ? Outer : Inner(idx - 1), z);
    rm_nth_right(idx, t, z, ~root);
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

let destruct = (d: Direction.t, z: t, ~root) =>
  switch (z.caret) {
  | _ when !List.is_empty(z.selection.content) => delete_selection(z, ~root)
  | Outer => outer(d, z, ~root)
  | Inner(idx) =>
    (d == Left ? inner_left : inner_right)(idx, z, ~root)
    |> Option.map(~f=without_id)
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
   the side where the caret should end up; Settle then re-lexes split
   operators and reconnects exposed keywords. Inside quotes keep both
   delimiters. */
let delete_token = (d: Direction.t, z: t, ~root) =>
  switch (z.caret) {
  | Outer when d == Left && left_neighbor_is_whitespace(z) =>
    hungry_delete(z, false) |> Option.map(~f=without_id)
  | Outer => remove_neighbor(d, z, ~root)
  | Inner(idx) =>
    let* token = Zipper.caret_token(z);
    let pos = idx + 1;
    if (Token.is_string_or_comment(token)) {
      let edge = Move.text_word_edge(d, token, pos);
      if (edge == pos) {
        None;
      } else {
        let lo = min(pos, edge);
        let (before, _) = Token.split_nth(token, lo);
        let (_, after) = Token.split_nth(token, max(pos, edge));
        Insert.replace_shard_inplace(Right, before ++ after, z, ~root)
        |> Option.map(~f=z => without_id(Caret.set(Inner(lo - 1), z)));
      };
    } else {
      let (before, after) = Token.split_nth(token, pos);
      let z = Caret.set(Outer, z);
      switch (d) {
      | Left =>
        Insert.replace_shard(Right, after, z, ~root)
        |> Option.map(~f=without_id)
      | Right =>
        let* z = move(Right, z);
        Insert.replace_shard(Left, before, z, ~root)
        |> Option.map(~f=without_id);
      };
    };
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

/* Delete from caret to start of line (Cmd+Backspace). Inside a multiline
 * comment, Select.to_linebreak steps by character and stops at the
 * comment's internal linebreak; normalizing keeps the rest of the comment.
 * On the comment's first row, delete back to its opening delimiter; from
 * just after it, continue as from before the comment. Elsewhere select
 * by token, stopping at a multiline comment that ends on this row, then
 * delete that comment's part of the row, keeping its closing delimiter. */
let delete_to_line_start = (z: t, ~root) => {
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
      z.caret == Outer && row_start(Zipper.generalized_neighbors(z))
        ? Some(z) : Zipper.do_until(Select.local(Left), row_start, z);
    };
  let removed = delete_selection(z, ~root);
  let z = Option.value_map(removed, ~default=z, ~f=fst);
  let removed_in_comment =
    switch (z.caret, Zipper.generalized_neighbor(Left, z)) {
    | (Outer, left) when is_multiline_comment(left) =>
      let* z = Move.by_char(Left, z);
      let* z = Select.to_linebreak(Left, z);
      delete_selection(z, ~root);
    | (Outer | Inner(_), _) => None
    };
  /* A row starting with the closing # has no comment text to delete. */
  Option.first_some(removed_in_comment, removed);
};

/* Delete from caret to end of line (Ctrl+K). At the end of the line,
   take the newline itself. */
let delete_to_line_end = (z: t, ~root) => {
  let* selected =
    Zipper.text_linebreak_on(Right, z)
      ? Select.local_by_char(Right, z) : Select.to_linebreak(Right, z);
  delete_selection(selected, ~root);
};

let go_local = (d: Direction.t, chunk: Action.chunkiness, z: t, ~root) => {
  /* a projector is taken away by backspace right after it, not by deleting
     what comes next */
  let stripped = d == Left && z.caret == Outer ? Triggers.destruct(z) : None;
  switch (stripped) {
  | Some(z) => Some(without_id(z))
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
        delete_spaces(n > level ? 1 : min(2, n), z)
        |> Option.map(~f=without_id);
      | (Left | Right, None | Some(_)) => destruct(d, z, ~root)
      }
    | Action.ByToken => delete_token(d, z, ~root)
    }
  };
};
/* What it leaves is not settled: see Settle. */
let go = (action: Action.destruct, z: t, ~root) =>
  switch (action) {
  /* a selection is what gets deleted, by every key */
  | Local(d, _)
  | Line(d) when !Selection.is_empty(z.selection) => destruct(d, z, ~root)
  | Local(d, chunk) => go_local(d, chunk, z, ~root)
  | Line(Left) => delete_to_line_start(z, ~root)
  | Line(Right) => delete_to_line_end(z, ~root)
  };
