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

let split_operator = t =>
  Token.is_potential_operator(t) && !Form.is_potential_token(t);

/* Replace the `d`-neighbor token with `t`, a shortened form of it. Operator
 * characters may no longer make one token (e.g. `>>` from `=>>`), and shard
 * replacement would keep them as one malformed token, so instead delete the
 * neighbor and retype `t`, letting it re-lex (`>` `>`). Other remainders
 * stay whole, so that what is typed next can complete them (`.5` from
 * `1.5`). `caret_at` is the number of characters of `t` that should end up
 * left of the caret. */
let replace_token =
    (d: Direction.t, ~caret_at: int, t: Token.t, z: t, ~root): option(t) =>
  if (split_operator(t)) {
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

/* VS Code's default wordSeparators, applied to graphemes. */
let word_class = c =>
  switch (c.[0]) {
  | ' '
  | '\t' => `Space
  | '\n'
  | '\r' => `Break
  | ch =>
    String.contains({|`~!@#$%^&*()-=+[{]}\|;:'",.<>/?|}, ch)
      ? `Separator : `Word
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

/* An Inner caret belongs to the token on the right. Replace it from
   the side where the caret should end up, so re-lexing can leave more
   than one token. Inside quotes both delimiters stay in the token. */
let delete_token = (d: Direction.t, z: t, ~root): option(t) =>
  switch (z.caret) {
  | Outer => delete(d, z)
  | Inner(idx) =>
    let* token = Zipper.caret_token(z);
    let pos = idx + 1;
    let (before, after) = Token.split_nth(token, pos);
    if (Token.is_string_or_comment(token)) {
      /* Each delimiter is one byte, even if it shares a grapheme with
         the content. The cut can also join the prefix to the closer. */
      let (l, r) = Token.delims(token);
      let (before, after) =
        switch (d) {
        | Left => (l ++ cut_text(d, String.drop_prefix(before, 1)), after)
        | Right => (before, cut_text(d, String.drop_suffix(after, 1)) ++ r)
        };
      let next = before ++ after;
      let+ z = Insert.replace_shard_inplace(Right, next, z, ~root);
      let pos = min(Token.length(before), Token.length(next) - 1);
      Caret.set(Inner(pos - 1), z);
    } else {
      let z = Caret.set(Outer, z);
      let+ z =
        switch (d) {
        | Left when split_operator(after) =>
          /* Type only the suffix so closing an open form cannot carry
             the caret along with the reassembled pieces. */
          let* z = Zipper.delete(Right, z);
          let+ typed =
            type_chars(Token.to_list(after), Zipper.init(), ~root);
          let pieces =
            Zipper.zip(typed) |> List.filter(~f=p => !Piece.is_grout(p));
          put_down_no_reassemble(pieces, z);
        | Left => Insert.replace_shard(Right, after, z, ~root)
        | Right =>
          let* z = move(Right, z);
          replace_token(Left, ~caret_at=pos, before, z, ~root);
        };
      /* Repair the shortened form before a merge can consume its
         neighbor, as character edits do while still inside the token. */
      let side = Direction.toggle(d);
      let multi = (d == Left ? pos : Token.length(after)) > 1;
      let z = d == Left || multi ? remold_regrout(side, z, ~root) : z;
      multi ? rescan_reassemble(side, z, ~root) : z;
    };
  };

/* Destruct plus cleanup: merge, remold_regrout, merge again (grout
 * removed by remold_regrout can expose a second merge), then
 * rescan_reassemble. */
let cleanup = (d: Direction.t, z: t, ~root): t => {
  let z =
    z
    |> Insert.merge_or_noop(~root)
    |> remold_regrout(d, ~root)
    |> Insert.merge_or_noop(~root);
  Zipper.rescan_reassemble(d, z, ~root);
};

let destruct_with_cleanup = (d: Direction.t, z: t, ~root): option(t) =>
  Option.map(destruct(d, z, ~root), ~f=cleanup(d, ~root));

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
    z |> capture |> destroy_selection |> cleanup(Left, ~root);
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
        cleanup(d, z, ~root);
      | _ => destruct_with_cleanup(d, z, ~root)
      }
    | Action.ByToken =>
      /* Keep the caret beside a surviving fragment. A new hole goes
         on the side that was deleted. */
      let side = z.caret == Outer ? d : Direction.toggle(d);
      let+ z =
        z.caret == Outer && d == Left && left_neighbor_is_whitespace(z)
          ? hungry_delete(z, false) : delete_token(d, z, ~root);
      cleanup(side, z, ~root);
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
