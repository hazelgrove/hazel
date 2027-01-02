open Alcotest;
open Haz3lcore;
open Base;
open Poly;

let print_seg = Printer.of_segment(~holes="?", ~refractors=[]);

/* Splice the unselected characters into the original text. A partially
   selected string or comment keeps its enclosing delimiters. */
let without_selection = (z: Zipper.t) => {
  let (left, right) = Zipper.char_selection_offsets(z);
  let content = z.selection.content;
  let outside = (edge, shard, offset, keep, close) => {
    let token =
      Option.bind(edge(content), ~f=p => Piece.token_of(shard(p)));
    switch (token, offset) {
    | (Some(tok), Some(i)) =>
      let chars = keep(Token.split_nth(tok, i + 1));
      Token.is_string_or_comment(tok)
        ? close(chars, Token.delims(tok)) : chars;
    | _ => ""
    };
  };
  let shared = List.length(content) == 1;
  let head =
    outside(List.hd, Piece.l_shard_of, left, fst, (s, (_, end_)) =>
      shared && Option.is_some(right) ? s : s ++ end_
    );
  let tail =
    outside(List.last, Piece.r_shard_of, right, snd, (s, (start, _)) =>
      shared && Option.is_some(left) ? s : start ++ s
    );
  let sel = [Piece.mk_tile((Tok(head ++ tail), Exp), [])];
  Printer.of_segment(
    ~holes="",
    ~concave_holes="",
    ~refractors=[],
    Relatives.zip(~sel, z.relatives),
  );
};

/* The tokens of a text and where they start, as Menhir's lexer has them, and a
   character of which it makes none as it is. */
let tokens_at = (text: string): list((int, string)) => {
  open MenhirParser;
  Lexer.reset();
  let lexbuf = Lexing.from_string(text);
  let rec go = tokens =>
    switch (Lexer.raw_token(lexbuf)) {
    | EOF => List.rev(tokens)
    /* Every other token, one added later too, is kept as its text. */
    | _
    | exception (Failure(_)) =>
      go([(Lexing.lexeme_start(lexbuf), Lexing.lexeme(lexbuf)), ...tokens])
    };
  go([]);
};

/* Where a hole stands among spaces is not part of what was typed, nor is
   whether it stands in for one of them: a space typed between two operators
   makes the hole there, and one typed before the second does not. */
let rec holes_first_at = (sort, seg: Segment.t): Segment.t => {
  let boundary = p => !(Piece.is_space(p) || Piece.is_grout(p));
  /* Between two items either side of the line break denotes the
     very same missing semicolon. Keep its shape and all the secondary
     in order, and compare it before the whole run. */
  let item_gaps_first = seg =>
    if ((sort == Sort.Mod || sort == Sort.Sig)
        && List.exists(seg, ~f=Piece.is_linebreak)) {
      let pieces = Array.of_list(seg);
      let boundary = ((i, p)) =>
        !Piece.is_secondary(p) && !Segment.is_item_gap(pieces, i);
      List.mapi(seg, ~f=(i, p) => (i, p))
      |> List.group(~break=(p, q) => boundary(p) || boundary(q))
      |> List.concat_map(~f=run => {
           let (gaps, rest) =
             List.partition_tf(List.map(run, ~f=snd), ~f=Piece.is_grout);
           gaps @ rest;
         });
    } else {
      seg;
    };
  seg
  |> List.concat_map(~f=(p: Piece.t) =>
       switch (p) {
       | Grout(g) => [
           Piece.Grout({
             ...g,
             spaces: 0,
           }),
           ...List.map(Grout.owed_spaces(g), ~f=Piece.secondary),
         ]
       | Tile(_)
       | Secondary(_)
       | Projector(_) => [p]
       }
     )
  |> item_gaps_first
  |> List.group(~break=(p, q) => boundary(p) || boundary(q))
  |> List.concat_map(~f=run => {
       let (holes, rest) = List.partition_tf(run, ~f=Piece.is_grout);
       holes @ List.map(rest, ~f=normalize_piece);
     });
}
and normalize_piece = (p: Piece.t) =>
  switch (p) {
  | Tile(t) =>
    Piece.Tile({
      ...t,
      children:
        List.map(Tile.sorted_children(t), ~f=((s, child)) =>
          holes_first_at(s, child)
        ),
    })
  | Projector(pr) =>
    Piece.Projector({
      ...pr,
      syntax: normalize_piece(pr.syntax),
    })
  | Grout(_)
  | Secondary(_) => p
  };

let holes_first = holes_first_at(Exp);

// Id ignoring equality for tiles
let rec equal_segment = (a: segment, b: segment) => {
  List.equal(equal_piece, a, b);
}
and equal_piece = (a: piece, b: piece) => {
  switch (a, b) {
  | (Tile(t1), Tile(t2)) =>
    t1.form == t2.form
    && Tile.label(t1) == Tile.label(t2)
    && List.equal(equal_segment, t1.children, t2.children)
    && Tile.mold(t1) == Tile.mold(t2)
    && t1.shards == t2.shards
  | (Grout(g1), Grout(g2)) => g1.shape == g2.shape
  | (Secondary(s1), Secondary(s2)) => s1.content == s2.content
  | (Projector(p1), Projector(p2)) =>
    p1.kind == p2.kind
    && String.equal(p1.model, p2.model)
    && equal_piece(p1.syntax, p2.syntax)
  | _ => false
  };
};

let segment = testable(Fmt.using(Segment.show, Fmt.string), equal_segment);

/* Recursively find all tiles with a given label in a segment. */
let rec find_tiles = (pred: Tile.t => bool, seg: Segment.t): list(Tile.t) =>
  List.concat_map(
    ~f=
      fun
      | Piece.Tile(t) => {
          let matches = pred(t) ? [t] : [];
          let child_matches =
            List.concat_map(~f=find_tiles(pred), t.children);
          matches @ child_matches;
        }
      /* only tiles are looked for, and only they have children */
      | _ => [],
    seg,
  );

/* What the laws about unfinished programs ask for: operands, names and at most
   one form's ending may be missing. Where two forms lack a delimiter at once, no
   print can say which goes where: on one line, `test case 1 => ()` does not tell
   whether the `case` ends before the `()`. */
let one_form_lacks_a_delimiter_at_most = (seg: Segment.t): bool =>
  List.length(find_tiles(t => !Tile.is_complete(t), seg)) <= 1;

/* The invariant of the Label sort, after any edit: a tile molded as a label is
   read as one, and the tiles molded as labels are those that molding the
   program again would. Otherwise the editor shows a label as inconsistent in
   its sort, or offers the forms of another. What breaks it. */
let misread_label_tiles =
    (~root=Language.Sort.Exp, z: Zipper.t): list(string) => {
  let syntax = CachedSyntax.init(z);
  let shown = (t: Tile.t) => String.concat(~sep=" ", Tile.label(t));
  let labels = find_tiles(t => Language.Sort.equal(Tile.mold(t).out, Label));
  let seg = Zipper.zip(z);
  let misread =
    List.filter_map(labels(seg), ~f=t =>
      switch (Util.Id.Map.find(syntax.terms, t.id)) {
      | Some(Label(_)) =>
        Language.Sort.equal(TermData.sort(t.id, syntax.term_data), Label)
          ? None : Some(shown(t) ++ " in a term of another sort")
      /* any other term is no label */
      | Some(any) => Some(shown(t) ++ " as " ++ Language.Any.show(any))
      | None => Some(shown(t) ++ " in no term")
      }
    );
  let not_in = (ts: list(Tile.t), t: Tile.t) =>
    !List.exists(ts, ~f=t' => Util.Id.equal(t.id, t'.id));
  let now = labels(seg);
  let again = labels(Segment.remold(seg, root));
  misread
  @ List.map(List.filter(now, ~f=not_in(again)), ~f=t =>
      shown(t) ++ " is a label only until it is molded again"
    )
  @ List.map(List.filter(again, ~f=not_in(now)), ~f=t =>
      shown(t) ++ " is a label only once it is molded again"
    );
};
