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

let delete_selection = (~prefix_id=?, z: t, ~root) =>
  switch (z.selection.content, z.relatives) {
  /* A deletion of nothing must leave both history stacks alone. The
     sole implicit hole in an empty editor will only be put back. */
  | ([], _)
  | ([Grout({ spaces: 0, _ })], { siblings: ([], []), ancestors: [] }) =>
    None
  | ([_, ..._], _) =>
    /* Normalizing a range within one token can consume the entire
       selection, leaving only the characters that are to be kept. */
    let z = Zipper.normalize_char_selection(~prefix_id?, z, ~root);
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

/* Delimiters are single bytes, even when sharing a grapheme. Count
   only positions before the rebuilt token's closing cluster. Return
   None when nothing was removed so Redo history stays intact. */
let cut_quoted = (d: Direction.t, token, pos, z, ~root) => {
  let (before, after) = Token.cut_quoted_word(d, token, pos);
  let next = before ++ after;
  if (String.equal(next, token)) {
    None;
  } else {
    let+ z = Insert.replace_shard_inplace(Right, next, z, ~root);
    let pos = min(Token.length(before), Token.length(next) - 1);
    Caret.set(Inner(pos - 1), z);
  };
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
      /* Only empty brackets straddle the caret as one unit. Leave
         other fragments for Insert.read_on during settling. */
      if (word && Token.is_empty_pair(t)) {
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

/* VS Code Option+Backspace after whitespace:
   - a linebreak deletes only that linebreak;
   - a single space preceded by a non-whitespace piece deletes both
     the space and that piece;
   - multiple spaces, or a space at a line/document start, delete
     only the contiguous spaces. */
let delete_whitespace_left = (z: t, ~root): option((t, option(Id.t))) => {
  let rec eat_spaces = (n, z) =>
    switch (Zipper.generalized_neighbor(Left, z)) {
    | Some(p) when Piece.is_space(p) =>
      Option.value_map(
        delete(Left, z),
        ~default=(n, z),
        ~f=eat_spaces(n + 1),
      )
    | Some(_)
    | None => (n, z)
    };
  switch (Zipper.generalized_neighbor(Left, z)) {
  | Some(p) when Piece.is_linebreak(p) =>
    delete(Left, z) |> Option.map(~f=without_id)
  | Some(p) when Piece.is_space(p) =>
    let (n, z) = eat_spaces(0, z);
    switch (n == 1, Zipper.generalized_neighbor(Left, z)) {
    | (true, Some(p)) when !Piece.is_linebreak(p) =>
      Some(
        Option.value(
          remove_neighbor(Left, z, ~root),
          ~default=without_id(z),
        ),
      )
    | (true, Some(_) | None)
    | (false, Some(_) | None) => Some(without_id(z))
    };
  | Some(_)
  | None => None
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
  let* z =
    switch (in_multiline_comment) {
    | Some((_, before)) when String.contains(before, '\n') =>
      Select.to_linebreak(Left, z)
    | Some((idx, _)) when idx > 0 => Select.to_inner(Left, 0, z)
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

/* Delete from caret to end of line (macOS Ctrl+K). At a linebreak,
   take that linebreak (joining the next line). When only implicit holes
   sit before the linebreak, include the linebreak too; at EOF return
   None so Redo stays intact. */
let delete_to_line_end = (z: t, ~root) => {
  let* selected =
    if (Zipper.text_linebreak_on(Right, z)) {
      Select.local_by_char(Right, z);
    } else {
      let* sel = Select.to_linebreak(Right, z);
      List.for_all(sel.selection.content, ~f=Piece.is_grout)
      && Zipper.text_linebreak_on(Right, sel)
        ? Select.local_by_char(Right, sel) : Some(sel);
    };
  /* Check before normalizing. An implicit hole after a comment turns
     this into a multi-piece selection whose repaired caret is Outer. */
  switch (z.caret, Zipper.caret_token(z), selected.selection.content) {
  | (Inner(i), Some(t), [_, ...rest])
      when
        Token.is_string_or_comment(t)
        && List.for_all(rest, ~f=Piece.is_gap)
        && snd(Token.split_nth(t, i + 1)) == snd(Token.delims(t)) =>
    None
  | (Inner(_), None | Some(_), [] | [_, ..._]) =>
    /* The range is synthesized here. Unlike a clipboard cut, its probe
       belongs to the token left behind. */
    let prefix_id = Zipper.adjacent_monotile_id(Right, z);
    delete_selection(~prefix_id?, selected, ~root);
  | (Outer, None | Some(_), [] | [_, ..._]) =>
    delete_selection(selected, ~root)
  };
};

let at_eol = (z: t): bool =>
  Zipper.text_linebreak_on(Right, z)
  || z.caret == Outer
  && (
    switch (Zipper.generalized_neighbor(Right, z)) {
    | Some(Grout(_)) =>
      Move.local(ByToken, Right, z)
      |> Option.exists(~f=Zipper.text_linebreak_on(Right))
    | Some(Tile(_) | Secondary(_) | Projector(_))
    | None => false
    }
  );

let char_on = (d: Direction.t, z: t): option(string) => {
  let ch =
    switch (z.caret) {
    | Inner(i) =>
      let* t = Zipper.caret_token(z);
      let (before, after) = Token.split_nth(t, i + 1);
      d == Left
        ? List.last(Token.to_list(before)) : List.hd(Token.to_list(after));
    | Outer =>
      let* t = Zipper.neighbor_token(d, z);
      if (Token.is_string_or_comment(t) || String.equal(t, Token.linebreak)) {
        None;
      } else {
        let cs = Token.to_list(t);
        d == Left ? List.last(cs) : List.hd(cs);
      };
    };
  Option.filter(ch, ~f=c =>
    !String.equal(c, Token.linebreak) && !Token.is_string_or_comment_delim(c)
  );
};

/* Retype across a token boundary, or when swapping changes tokenization. */
let transpose_across = (z, ~root) => {
  let* left_c = char_on(Left, z);
  let* right_c = char_on(Right, z);
  switch (z.caret, Zipper.neighbor_token(Right, z)) {
  | (Outer, Some(t)) when Token.length(t) > 1 =>
    /* Move the first character around its left neighbor. Putting it
       back beside its suffix before the swap would take the suffix's ID. */
    let* (z, _) = destruct(Right, z, ~root);
    let* z = Move.by_char(Left, z);
    let* z = Settle.type_text(~auto_indent=false, [right_c], z, ~root);
    /* Settling can put an implicit hole before the displaced character.
       Cross the character itself, even when the hole takes a caret step. */
    switch (z.caret) {
    | Outer => Zipper.move_over(Right, 1, z)
    | Inner(_) => Move.by_char(Right, z)
    };
  | (Outer | Inner(_), None | Some(_)) =>
    let* (z1, _) = destruct(Left, z, ~root);
    let* (z2, _) = destruct(Right, z1, ~root);
    /* Settling the temporary gap would merge the neighbors and discard
       their IDs before the swapped characters separate them again. */
    Settle.type_text(~auto_indent=false, [right_c, left_c], z2, ~root);
  };
};

let transpose = (z: t, ~root): option(t) =>
  if (!Selection.is_empty(z.selection) || Zipper.text_linebreak_on(Left, z)) {
    None;
  } else {
    let* z =
      at_eol(z)
        ? Option.filter(Move.by_char(Left, z), ~f=z =>
            !Zipper.text_linebreak_on(Left, z)
          )
        : Some(z);
    switch (z.caret, Zipper.caret_token(z)) {
    | (Inner(i), Some(t)) =>
      let quoted = Token.is_string_or_comment(t);
      if (quoted && (i == 0 || i + 2 == Token.length(t))) {
        None;
      } else {
        let (pre, rest) = Token.split_nth(t, i);
        let (c1, rest) = Token.split_nth(rest, 1);
        let (c2, post) = Token.split_nth(rest, 1);
        let prefix = pre ++ c2 ++ c1;
        let next = prefix ++ post;
        if (c1 == Token.linebreak
            || c2 == Token.linebreak
            || quoted
            && !Token.is_string_or_comment(next)) {
          None;
        } else if (next == t) {
          /* Retyping an unchanged operator would retire its probe. */
          Move.by_char(
            Right,
            z,
          );
        } else if (!quoted
                   && (
                     !Form.is_potential_token(next)
                     || Option.is_none(
                          Zipper.adjacent_monotile_id(Right, z),
                        )
                     || List.mem(Form.delims, next, ~equal=String.equal)
                   )) {
          transpose_across(z, ~root);
        } else {
          let* z = Insert.replace_shard_inplace(Right, next, z, ~root);
          /* The swap may have joined a flag or a Hangul syllable. */
          let pos = Token.length(prefix);
          let pos = quoted ? min(pos, Token.length(next) - 1) : pos;
          Zipper.move_over(Right, pos, Caret.set(Outer, z));
        };
      };
    | (Inner(_), None)
    | (Outer, _) => transpose_across(z, ~root)
    };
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
          ? delete_whitespace_left(z, ~root) : remove_neighbor(d, z, ~root)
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
  | Line(Right) => delete_to_line_end(z, ~root)
  };
