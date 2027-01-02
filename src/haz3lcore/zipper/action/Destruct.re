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

/* VS Code's default wordSeparators, applied to graphemes. */
let word_class = c => {
  let in_set = chars => String.contains(chars, c.[0]);
  in_set(" \t")
    ? `Space
    : in_set("\r\n")
        ? `Break
        : in_set({|`~!@#$%^&*()-=+[{]}\|;:'",.<>/?|}) ? `Separator : `Word;
};

let cut_text = (d: Direction.t, content) => {
  let orient = cs => d == Left ? List.rev(cs) : cs;
  let skip = (kind, cs) =>
    List.drop_while(cs, ~f=c => word_class(c) == kind);
  /* Backspace takes a single space with the preceding run. Forward
     delete at a line break joins up to the next line's first word. */
  let rest =
    switch (orient(Token.to_list(content))) {
    | [] => []
    | [c, ...cs] when word_class(c) == `Break =>
      d == Left ? cs : skip(`Space, cs)
    | [c, x, ...cs]
        when d == Left && word_class(c) == `Space && word_class(x) != `Break =>
      skip(word_class(x), cs)
    | [c, ...cs] => skip(word_class(c), cs)
    };
  Token.of_list(orient(rest));
};

/* Delimiters are single bytes, even when sharing a grapheme. Count
   only positions before the rebuilt token's closing cluster. */
let cut_quoted = (d: Direction.t, token, pos, z, ~root) => {
  let (l, r) = Token.delims(token);
  let (before, after) = Token.split_nth(token, pos);
  let (before, after) =
    switch (d) {
    | Left => (l ++ cut_text(d, String.drop_prefix(before, 1)), after)
    | Right => (before, cut_text(d, String.drop_suffix(after, 1)) ++ r)
    };
  let next = before ++ after;
  /* Decline an empty cut before it can record history and clear redo. */
  let* () = next == token ? None : Some();
  let+ z = Insert.replace_shard_inplace(Right, next, z, ~root);
  let pos = min(Token.length(before), Token.length(next) - 1);
  Caret.set(Inner(pos - 1), z);
};

/* An inner caret belongs to the right token. A word cut always
   reaches the edge in code, a character cut only sometimes. */
let inner = (~word, d: Direction.t, i, z, ~root) =>
  switch (Zipper.caret_token(z)) {
  | None =>
    z
    |> Caret.set(Outer)
    |> delete(Direction.toggle(d))
    |> Option.map(~f=without_id)
  | Some(t) when word && Token.is_string_or_comment(t) =>
    cut_quoted(d, t, i + 1, z, ~root) |> Option.map(~f=without_id)
  | Some(t) =>
    let left = d == Left;
    let edge = word || (left ? i == 0 : Token.length(t) == i + 2);
    if (edge && Token.is_string_or_comment(t)) {
      unwrap_quote(Right, t, Caret.set(Outer, z), ~root)
      |> Option.map(~f=without_id);
    } else {
      let kept =
        word
          ? (left ? snd : fst)(Token.split_nth(t, i + 1))
          : Token.rm_nth(t, left ? i : i + 1);
      /* A suffix such as .234 would split on the next edit, leaving
         the caret in the wrong piece. Delete the entire token instead. */
      if (word && !Form.is_potential_token(kept)) {
        remove_neighbor(Right, Caret.set(Outer, z), ~root);
      } else {
        let z = left ? Caret.set(edge ? Outer : Inner(i - 1), z) : z;
        let* z = Insert.replace_shard(Right, kept, z, ~root);
        let+ z =
          !left && edge
            ? move(Right, Caret.set(Outer, z))
            /* Longer left cuts bypass intermediate repairs of the form. */
            : Some(word && i > 0 ? Zipper.rescan(z) : z);
        without_id(z);
      };
    };
  };

let destruct = (d: Direction.t, z: t, ~root) =>
  switch (z.caret) {
  | _ when !List.is_empty(z.selection.content) => delete_selection(z, ~root)
  | Outer => outer(d, z, ~root)
  | Inner(idx) => inner(~word=false, d, idx, z, ~root)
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
    | Action.ByToken =>
      switch (z.caret) {
      | Inner(i) => inner(~word=true, d, i, z, ~root)
      | Outer =>
        d == Left && left_neighbor_is_whitespace(z)
          ? hungry_delete(z, false) |> Option.map(~f=without_id)
          : remove_neighbor(d, z, ~root)
      }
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
  | Line(Right) => None /* Not yet implemented */
  };
