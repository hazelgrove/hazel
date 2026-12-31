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

/* Strip only the comment delimiters. Both the indentation inside a
 * comment and whitespace between comments belong to the text. */
let uncommented_text = (seg: Segment.t): string =>
  seg
  |> List.map(~f=(p: Piece.t) =>
       switch (p) {
       | Secondary({ content: Language.Secondary.Comment(text), _ }) =>
         Token.strip_quotes(~quote="#", text)
       | Secondary({ content: Whitespace(ws), _ }) => ws
       | Tile(_)
       | Grout(_)
       | Projector(_) => ""
       }
     )
  |> String.concat;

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

/* Type `text` in place of the selected pieces, whole. A line selection can end inside a
 * multiline comment; the caret must not keep that inner offset. */
let retype = (z: t, text: string, ~root): option(t) =>
  Settle.type_text(
    ~was=z,
    ~auto_indent=false,
    Token.to_list(text),
    Zipper.destroy_selection(z) |> Zipper.Caret.set(Outer),
    ~root,
  );

/* Uncomment: extract content from comment pieces, destroy
 * selection, and re-insert the content as code. */
let uncomment = (z: t, ~root): option(t) =>
  retype(z, uncommented_text(z.selection.content), ~root);

/* A blank row inside a multiline comment selects nothing; take the
 * whole comment instead. */
let select_blank_comment_row = (z: t): t =>
  switch (z.selection.content, z.caret, Zipper.caret_token(z)) {
  | ([], Inner(_), Some(token)) when Token.is_comment(token) =>
    Select.whole_piece(z) |> Option.value(~default=z)
  | _ => z
  };

/* Toggle comment for a single line at the caret position */
let toggle_single = (z: t, ~root): option(t) => {
  let z = select_line(z) |> select_blank_comment_row;
  if (List.is_empty(z.selection.content)) {
    Some(Zipper.unselect(z));
  } else {
    switch (classify(z.selection.content)) {
    | Code =>
      Insert.try_wrap_selection("#", z, ~root)
      |> Option.map(~f=Settle.go(~was=z, ~d=Left, ~root))
    | Comment => uncomment(z, ~root)
    | Empty
    | Mixed => Some(Move.unselect_at_focus(z))
    };
  };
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
let toggle_multi = (z: t, ~root): option(t) => {
  open OptUtil.Syntax;
  /* Extend selection to cover full lines.
   * Must set focus to match the extension direction,
   * since to_linebreak moves the focus end. */
  let z = z.selection.focus == Left ? z : Zipper.toggle_focus(z);
  let z = OptUtil.replace(Select.to_linebreak(Left), z);
  let z = Zipper.toggle_focus(z);
  let z = OptUtil.replace(Select.to_linebreak(Right), z);
  let content = z.selection.content;
  switch (classify_lines(content)) {
  | Empty
  | Mixed => Some(Move.unselect_at_focus(z))
  | Code =>
    /* Comment each line: destroy selection, split on newlines,
     * wrap each line in #...#, re-insert with newlines between */
    let text = Insert.selected_text(z);
    let* () = Insert.is_valid_quote_content("#", text) ? Some() : None;
    let lines = String.split(text, ~on='\n');
    let num_newlines = List.length(lines) - 1;
    let commented =
      lines
      |> List.map(~f=line => "#" ++ line ++ "#")
      |> String.concat(~sep="\n");
    let+ z = retype(z, commented, ~root);
    reselect_lines(z, num_newlines);
  | Comment =>
    /* Uncomment each line: destroy selection, extract content
     * from each comment, re-insert with newlines between */
    let text = uncommented_text(content);
    let num_newlines = List.length(String.split(text, ~on='\n')) - 1;
    let+ z = retype(z, text, ~root);
    reselect_lines(z, num_newlines);
  };
};

/* Main entry point: toggle line comment.
 * No selection → toggle current line.
 * With selection → toggle all lines the selection spans. */
let go = (z: t, ~root): option(t) =>
  !List.is_empty(z.selection.content)
    ? toggle_multi(z, ~root) : toggle_single(z, ~root);
