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

/* Extract text from a comment-classified selection, stripping comment
 * delimiters. replace_selected_content auto-indents each linebreak it inserts, so row
 * indentation after a linebreak is dropped: both the space pieces and the
 * leading spaces of a multiline comment's continuation rows. Spaces just
 * inside a delimiter are content and stay. */
let uncommented_text = (seg: Segment.t): string => {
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
      | Secondary({ content: Whitespace(ws), _ })
          when String.equal(ws, Token.linebreak) => (
          true,
          ws,
        )
      | Secondary({ content: Whitespace(_), _ }) when row_start => (true, "")
      | Secondary({ content: Whitespace(ws), _ }) => (false, ws)
      | Tile(_)
      | Grout(_)
      | Projector(_) => (row_start, "")
      }
    );
  String.concat(parts, ~sep="");
};

/* The old caret may point inside a piece that the replacement removes. */
let replace_selected_content =
    (~before="", ~after="", ~auto_indent_text=true, z: t, text: string, ~root)
    : t => {
  let z = Zipper.destroy_selection(z) |> Caret.set(Outer);
  /* Retained comment fragments already contain their original indentation. */
  [(before, false), (text, auto_indent_text), (after, false)]
  |> List.fold_left(~init=Some(z), ~f=(state, (chunk, auto_indent)) =>
       Token.to_list(chunk)
       |> List.fold_left(~init=state, ~f=(state, c) =>
            Option.bind(state, ~f=z => Insert.go(~auto_indent, c, z, ~root))
          )
     )
  |> Option.value(~default=z);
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

/* Uncomment: extract content from comment pieces, destroy
 * selection, and re-insert the content as code. */
let uncomment = (z: t, ~root): option(t) => {
  let text = uncommented_text(z.selection.content);
  Some(replace_selected_content(z, text, ~root));
};

/* A blank row inside a multiline comment selects nothing; take the
 * whole comment instead. */
let select_blank_comment_row = (z: t): t =>
  switch (z.selection.content, z.caret, Zipper.caret_token(z)) {
  | ([], Inner(_), Some(token)) when Token.is_comment(token) =>
    Zipper.select(Right, Zipper.Caret.set(Outer, z))
    |> Option.value(~default=z)
  | _ => z
  };

/* Drop a line selection, caret at its end. The selection may end inside
 * a multiline comment, so its inner caret must be re-anchored there. */
let unselect_line = (z: t): t => Move.pre_unselect(Line(Right), z);

/* Toggle comment for a single line at the caret position */
let toggle_single = (z: t, ~root): option(t) => {
  let z = select_line(z) |> select_blank_comment_row;
  if (List.is_empty(z.selection.content)) {
    Some(Zipper.unselect(z));
  } else {
    switch (classify(z.selection.content)) {
    | Code => Insert.try_wrap_selection("#", z, ~root)
    | Comment => uncomment(z, ~root)
    | Empty
    | Mixed => Some(unselect_line(z))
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

/* After replacing the lines, the caret is at the end of the last line.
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

/* Keep the surrounding rows commented when both ends are inside a comment. */
let uncomment_interior_rows = (z: t, ~root): option(t) =>
  switch (z.selection.content, Zipper.char_selection_offsets(z)) {
  | (
      [Piece.Secondary({ content: Language.Secondary.Comment(token), _ })],
      (Some(left), Some(right)),
    ) =>
    let (before, rest) = Token.split_nth(token, left + 1);
    let (selected, after) = Token.split_nth(rest, right - left);
    switch (
      String.rsplit2(before, ~on='\n'),
      String.lsplit2(after, ~on='\n'),
    ) {
    | (Some((head, start)), Some((finish, tail))) =>
      let rows = start ++ selected ++ finish;
      let z = Zipper.destroy_selection(z) |> Caret.set(Outer);
      let z =
        Zipper.insert_segment(
          z,
          [Piece.mk_secondary(Id.mk(), head ++ "#")],
          ~root,
        );
      let z =
        replace_selected_content(
          ~auto_indent_text=false,
          z,
          "\n" ++ rows ++ "\n",
          ~root,
        );
      let z =
        Zipper.insert_segment(
          z,
          [Piece.mk_secondary(Id.mk(), "#" ++ tail)],
          ~root,
        )
        |> Reassociate.go;
      /* Move back over the retained comment before selecting the code rows. */
      let z =
        String.split(tail, ~on='\n')
        |> List.fold_left(~init=z, ~f=(z, _) =>
             Move.to_linebreak_raw(Left, z)
             |> Option.bind(~f=Move.by_char(Left))
             |> Option.value(~default=z)
           );
      Some(
        reselect_lines(z, List.length(String.split(rows, ~on='\n')) - 1),
      );
    | _ => None
    };
  | _ => None
  };

/* Toggle comment for multiple lines spanned by the current selection.
 * Extends selection to cover full lines, then processes each line
 * individually from top to bottom. Result remains selected. */
let toggle_multi = (z: t, ~root): option(t) => {
  let maybe_reassoc = Reassociate.go;
  /* Expand from whole pieces so character offsets cannot collapse the
   * selection during expansion or leave an invalid caret after unselecting. */
  let z = {
    ...z,
    caret: Outer,
    selection: {
      ...z.selection,
      anchor_caret: Outer,
      smart_rounded: false,
    },
  };
  /* Extend selection to cover full lines.
   * Must set focus to match the extension direction,
   * since to_linebreak moves the focus end. */
  let z = Zipper.set_focus(z, Left);
  let z = OptUtil.replace(Select.to_linebreak(Left), z);
  let z = Zipper.set_focus(z, Right);
  let z = OptUtil.replace(Select.to_linebreak(Right), z);
  let content = z.selection.content;
  switch (classify_lines(content)) {
  | Empty
  | Mixed => Some(unselect_line(z))
  | Code =>
    /* Comment each line: destroy selection, split on newlines,
     * wrap each line in #...#, re-insert with newlines between */
    let text =
      Segment.to_string(
        ~refractor_seg_to_seg=Triggers.refractor_seg_to_seg,
        ~projector_to_segment=Triggers.projector_to_invoke,
        content,
      );
    let lines = String.split(text, ~on='\n');
    let num_newlines = List.length(lines) - 1;
    let commented =
      lines
      |> List.map(~f=line => "#" ++ line ++ "#")
      |> String.concat(~sep="\n");
    let z = replace_selected_content(z, commented, ~root);
    let z = maybe_reassoc(z);
    Some(reselect_lines(z, num_newlines));
  | Comment =>
    /* Uncomment each line: destroy selection, extract content
     * from each comment, re-insert with newlines between */
    let text = uncommented_text(content);
    let num_newlines = List.length(String.split(text, ~on='\n')) - 1;
    let z = replace_selected_content(z, text, ~root);
    let z = maybe_reassoc(z);
    Some(reselect_lines(z, num_newlines));
  };
};

/* Main entry point: toggle line comment.
 * No selection → toggle current line.
 * With selection → toggle all lines the selection spans. */
let go = (z: t, ~root): option(t) =>
  if (List.is_empty(z.selection.content)) {
    toggle_single(z, ~root);
  } else {
    switch (uncomment_interior_rows(z, ~root)) {
    | Some(_) as result => result
    | None => toggle_multi(z, ~root)
    };
  };
