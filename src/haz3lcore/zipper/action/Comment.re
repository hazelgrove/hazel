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
  let auto_indent = List.exists(seg, ~f=Piece.is_multiline_comment);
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

/* A hash here would close the earlier comment and hide intervening code. */
let earlier_open = (rs: Relatives.t) => {
  let (before, _) =
    Segment.split_tokens(Relatives.tokens_before(rs), Relatives.zip(rs));
  Segment.exists_deep(~f=Piece.is_unclosed_comment, before);
};

let legacy = (original: t, ~root): option(t) => {
  open OptUtil.Syntax;
  let multi = !List.is_empty(original.selection.content);
  let z =
    multi
      ? select_lines(original)
      : select_line(original) |> select_blank_comment_row;
  let content = z.selection.content;
  let kind = multi ? classify_lines(content) : classify(content);
  switch (kind) {
  | Empty
  | Mixed => Some(Move.unselect_at_focus(z))
  | Code when earlier_open(z.relatives) => Some(original)
  | Code when !multi =>
    Insert.try_wrap_selection(Token.comment_delim, z, ~root)
    |> Option.map(~f=Settle.go(~was=z, ~d=Left, ~root))
  | Code =>
    /* Comment each line: destroy selection, split on newlines,
     * wrap each line in #...#, re-insert with newlines between */
    let (text, z) = Insert.quote_selection(Token.comment_delim, z);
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

/* Like #2970, expand at whole pieces. A token that crosses a line
   break belongs to the selection in its entirety. */
let whole_rows = (z: t) => {
  let last_break =
    Option.exists(List.last(z.selection.content), ~f=Piece.is_linebreak);
  let z = {
    ...z,
    caret: Outer,
    selection: {
      ...z.selection,
      anchor_caret: Outer,
      smart_rounded: false,
    },
  };
  let extend = (d, z) =>
    OptUtil.replace(
      do_until_text_linebreak(Select.local, d),
      set_focus(z, d),
    );
  let z = extend(Left, z);
  let z = set_focus(z, Right);
  last_break ? OptUtil.replace(Select.local(Left), z) : extend(Right, z);
};

let without_marker = line => {
  let rest = String.lstrip(line, ~drop=c => c == ' ' || c == '\t');
  let spaces =
    String.prefix(line, String.length(line) - String.length(rest));
  String.is_prefix(rest, ~prefix="#") && !Token.is_block(rest)
    ? Some(
        spaces
        ++ String.drop_prefix(
             rest,
             String.is_prefix(rest, ~prefix="# ") ? 2 : 1,
           ),
      )
    : None;
};

let toggle = text => {
  let lines = String.split(text, ~on='\n');
  let lines =
    switch (Option.all(List.map(lines, ~f=without_marker))) {
    | Some(code) => code
    | None => List.map(lines, ~f=s => "# " ++ s)
    };
  (String.concat(~sep="\n", lines), List.length(lines) - 1);
};

let rows = (z: t, ~root) => {
  open OptUtil.Syntax;
  let selected = whole_rows(z);
  let (refractors, cut) =
    Zipper.take_manuals(selected.selection.content, selected);
  let (text, _) =
    Printer.selected_text(~holes="", ~concave_holes="", ~refractors, cut);
  let (text, breaks) = toggle(text);
  let start = Zipper.destroy_selection(cut) |> Caret.set(Outer);
  let+ z = Parser.to_zipper(~root, ~was=selected, ~zipper_init=start, text);
  let z = Settle.go(~was=selected, ~root, z);
  reselect_lines(z, breaks);
};

let go = (z, ~root) =>
  Language.QuotedText.two_comments^ ? rows(z, ~root) : legacy(z, ~root);
