open Zipper;
open Util;
open Poly;

/* Classification of a line's content with respect to comments */
type line_class =
  | Code
  | Comment
  | Mixed
  | Empty;

/* Classify a segment's pieces: all code, all comment, mixed, or empty.
 * Whitespace (spaces) is ignored for classification purposes. */
let classify = (seg: Segment.t): line_class => {
  let has_code = ref(false);
  let has_comment = ref(false);
  List.iter(
    ~f=
      fun
      | Piece.Secondary(s) when Secondary.is_comment(s) => has_comment := true
      | Piece.Secondary(s) when Secondary.is_linebreak(s) => ()
      | Piece.Secondary(_) => ()
      | Piece.Grout(_) => () /* Grout is structural padding, not code */
      | _ => has_code := true,
    seg,
  );
  switch (has_code^, has_comment^) {
  | (false, false) => Empty
  | (true, false) => Code
  | (false, true) => Comment
  | (true, true) => Mixed
  };
};

/* A multiline comment has continuation rows to reindent. A comment
   per line already carries the exact spaces of the original lines,
   either side of the opening delimiter. */
let uncommented_text = (seg: Segment.t) => {
  let auto_indent =
    List.exists(
      seg,
      ~f=
        fun
        | Piece.Secondary({ content: Comment(text), _ }) =>
          String.contains(text, '\n')
        | Secondary({ content: Whitespace(_) | UnclosedComment(_), _ })
        | Grout(_)
        | Tile(_)
        | Projector(_) => false,
    );
  let dedent_rows = text =>
    String.split(text, ~on='\n')
    |> List.mapi(~f=(i, line) =>
         i == 0 ? line : String.lstrip(~drop=Char.equal(' '), line)
       )
    |> String.concat(~sep="\n");
  let (_, parts) =
    List.fold_map(seg, ~init=false, ~f=(row_start, p: Piece.t) =>
      switch (p) {
      | Secondary({ content: Language.Secondary.Comment(text), _ }) => (
          false,
          dedent_rows(
            String.sub(text, ~pos=1, ~len=String.length(text) - 2),
          ),
        )
      | Secondary({ content: UnclosedComment(text), _ }) => (
          false,
          String.drop_prefix(text, 1),
        )
      | Secondary({ content: Whitespace(ws), _ })
          when String.equal(ws, Token.linebreak) => (
          true,
          ws,
        )
      | Secondary({ content: Whitespace(_), _ }) when row_start && auto_indent => (
          true,
          "",
        )
      | Secondary({ content: Whitespace(ws), _ }) => (false, ws)
      | Tile(_)
      | Grout(_)
      | Projector(_) => (row_start, "")
      }
    );
  (auto_indent, String.concat(parts, ~sep=""));
};

/* Select the current line's content, excluding line breaks.
 * Unselects first, moves to line start, then selects to line end.
 * Uses to_linebreak_raw to land at the literal line edge so the
 * subsequent Select.to_linebreak (which doesn't skip whitespace)
 * covers any leading indent. */
let select_line = (z: t): t => {
  let z = Zipper.unselect(z);
  z
  |> OptUtil.replace(Move.to_linebreak_raw(Left))
  |> OptUtil.replace(Select.to_linebreak(Right));
};

/* Type these keys in place of the selected pieces, whole. A line selection can end inside a
 * multiline comment; the caret must not keep that inner offset. */
let retype = (~auto_indent, z: t, keys, ~root): option(t) =>
  Settle.type_text(
    ~was=z,
    ~auto_indent,
    keys,
    Zipper.destroy_selection(z) |> Zipper.Caret.set(Outer),
    ~root,
  );

/* A blank row inside a multiline comment selects nothing; take the
 * whole comment instead. */
let select_blank_comment_row = (z: t): t =>
  switch (z.selection.content, z.caret, Zipper.caret_token(z)) {
  | ([], Inner(_), Some(token)) when Token.is_comment(token) =>
    Select.whole_piece(z) |> Option.value(~default=z)
  | _ => z
  };

/* Classify all lines in a segment split by linebreaks.
 * Returns the uniform class if all lines agree, or Mixed. */
let classify_lines = (seg: Segment.t): line_class => {
  /* Split segment on linebreaks into per-line groups */
  let lines =
    List.fold_left(
      ~f=
        (acc, piece) =>
          switch (piece) {
          | Piece.Secondary(s) when Secondary.is_linebreak(s) => [[], ...acc]
          | _ =>
            switch (acc) {
            | [current, ...rest] => [[piece, ...current], ...rest]
            | [] => [[piece]]
            }
          },
      ~init=[[]],
      seg,
    )
    |> List.map(~f=List.rev)
    |> List.rev;
  /* Classify each non-empty line and check uniformity */
  let classes =
    lines |> List.map(~f=classify) |> List.filter(~f=c => c != Empty);
  switch (classes) {
  | [] => Empty
  | [first, ...rest] =>
    List.for_all(~f=c => c == first, rest) ? first : Mixed
  };
};

/* After retype, cursor is at end of last line with no selection.
 * Move back to start of first line, then select forward to end of
 * last line, so the toggled region remains selected. */
let reselect_lines = (z: t, num_newlines: int): t => {
  let or_stay = OptUtil.replace;
  /* Move to start of current (last) line. Use raw variant so we land
   * at the literal line edge (not past leading indent), keeping the
   * subsequent Select.to_linebreak symmetric. */
  let z = or_stay(Move.to_linebreak_raw(Left), z);
  /* Cross linebreaks going left to reach start of first line */
  let z =
    List.fold_left(
      ~f=
        (z, _) =>
          z
          |> or_stay(Move.by_char(Left))
          |> or_stay(Move.to_linebreak_raw(Left)),
      ~init=z,
      List.init(num_newlines, ~f=Fn.id),
    );
  /* Select to end of current (first) line */
  let z = or_stay(Select.to_linebreak(Right), z);
  /* Cross linebreaks going right, selecting each subsequent line */
  List.fold_left(
    ~f=
      (z, _) =>
        z
        |> or_stay(Select.local(Right))
        |> or_stay(Select.to_linebreak(Right)),
    ~init=z,
    List.init(num_newlines, ~f=Fn.id),
  );
};

/* Toggle comment for multiple lines spanned by the current selection.
 * Extends selection to cover full lines, then processes each line
 * individually from top to bottom. Result remains selected. */
let select_lines = (z: t) => {
  /* Extend selection to cover full lines.
   * Must set focus to match the extension direction,
   * since to_linebreak moves the focus end. */
  let z = z.selection.focus == Left ? z : Zipper.toggle_focus(z);
  let z = OptUtil.replace(Select.to_linebreak(Left), z);
  let z = Zipper.toggle_focus(z);
  OptUtil.replace(Select.to_linebreak(Right), z);
};

let toggle = (kind, ~multi, z: t, ~root): option(t) => {
  open OptUtil.Syntax;
  let content = z.selection.content;
  switch (kind) {
  | Empty
  | Mixed => Some(Move.unselect_at_focus(z))
  | Code when !multi =>
    Insert.try_wrap_selection(Token.comment_delim, z, ~root)
    |> Option.map(~f=Settle.go(~was=z, ~d=Left, ~root))
  | Code =>
    /* Comment each line: destroy selection, split on newlines,
     * wrap each line in #...#, re-insert with newlines between */
    let text =
      Segment.to_string(
        ~refractor_seg_to_seg=Triggers.refractor_seg_to_seg,
        ~projector_to_segment=Triggers.projector_to_invoke,
        content,
      );
    let* () =
      Insert.is_valid_quote_content(Token.comment_delim, text)
        ? Some() : None;
    let lines = String.split(text, ~on='\n');
    let num_newlines = List.length(lines) - 1;
    let commented =
      lines
      |> List.map(~f=line =>
           Token.comment_delim ++ line ++ Token.comment_delim
         )
      |> List.intersperse(~sep=Token.linebreak);
    let+ z = retype(~auto_indent=false, z, commented, ~root);
    reselect_lines(z, num_newlines);
  | Comment =>
    /* Uncomment each line: destroy selection, extract content
     * from each comment, re-insert with newlines between */
    let (auto_indent, text) = uncommented_text(content);
    let+ z = retype(~auto_indent, z, Token.to_list(text), ~root);
    multi ? reselect_lines(z, String.count(text, ~f=Char.equal('\n'))) : z;
  };
};

/* An earlier unfinished comment would take the first hash meant
   for the selected code. Only this prefix can need a close. */
let earlier_open = (rs: Relatives.t) => {
  let rec find = (seg: Segment.t) =>
    List.find_map(seg, ~f=p =>
      switch (p) {
      | Tile(t) => List.find_map(t.children, ~f=find)
      | Grout(_)
      | Projector(_)
      | Secondary(_) =>
        Piece.is_unclosed_comment(p) ? Some(Piece.id(p)) : None
      }
    );
  let (before, _) =
    Segment.split_tokens(Relatives.tokens_before(rs), Relatives.zip(rs));
  find(before);
};

let change_end = (id, f) =>
  MapPiece.go(p =>
    switch (p) {
    | Secondary(s) when Id.equal(s.id, id) => [
        Piece.mk_secondary(id, f(Secondary.get_string(s.content))),
      ]
    | Secondary(_)
    | Tile(_)
    | Projector(_)
    | Grout(_) => [p]
    }
  );

let go = (~previous, z: t, ~root): option(t) => {
  open OptUtil.Syntax;
  let multi = !List.is_empty(z.selection.content);
  let z =
    multi ? select_lines(z) : select_line(z) |> select_blank_comment_row;
  let content = z.selection.content;
  let kind = multi ? classify_lines(content) : classify(content);
  let toggle = toggle(kind, ~multi, _, ~root);
  switch (previous, kind) {
  | (Some(Uncommented(original)), _) =>
    /* Even an empty body or just indentation can be toggled back. */
    let after =
      Zipper.replace_selected(Right, original, z)
      |> Settle.go(~was=z, ~root, ~d=Left);
    Some(
      multi
        ? reselect_lines(after, List.count(original, ~f=Piece.is_linebreak))
        : after,
    );
  | (_, Code) =>
    switch (earlier_open(z.relatives)) {
    | None => toggle(z)
    | Some(id) =>
      let+ z =
        toggle(change_end(id, text => text ++ Token.comment_delim, z));
      {
        ...z,
        comment_edit: Some(ClosedForToggle(id)),
      };
    }
  | (Some(ClosedForToggle(id)), Comment) =>
    let+ z = toggle(z);
    change_end(id, text => String.drop_suffix(text, 1), z);
  | (_, Comment) when List.exists(content, ~f=Piece.is_unclosed_comment) =>
    let+ z = toggle(z);
    {
      ...z,
      comment_edit: Some(Uncommented(content)),
    };
  | (_, Comment | Empty | Mixed) => toggle(z) /* No unmatched end changed. */
  };
};
