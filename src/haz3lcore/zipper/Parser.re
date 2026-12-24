open Util.OptUtil.Syntax;
open Poly;

/* Segment cache for paste optimization. When a copy/cut captures a
   complete segment, it's cached here. On paste, if the clipboard text
   matches the cached text, we splice the segment directly instead of
   reparsing. Cache is set from Page.re on copy/cut. */
let segment_cache: ref(option((string, Segment.t))) = ref(None);

/* Clipboard preprocessing must retain indentation in text bodies,
   including fragments pasted at an existing comment's inner caret. */
let prepare_clipboard = (z: Zipper.t, text: string): string =>
  switch (z.caret, Zipper.caret_token(z)) {
  | (Inner(_), Some(token))
      when Token.is_comment(token) || Token.is_string(token) => text
  | _ => Token.trim_leading_code_whitespace(text)
  };

let set_segment_cache = (seg: option(Segment.t), str: string): unit =>
  switch (seg) {
  | Some(seg) when Segment.deep_tile_complete(seg) =>
    segment_cache := Some((str, seg))
  | _ => ()
  };

/* Would splicing [text] at the caret merge with a neighboring token
   (e.g. pasting `+2` right after `x1`)? Shared by the segment-cache
   paste, the FastParse paste gate and the splice-paste gate. A whole-piece
   selection is replaced by the paste, so its own edge tokens are not
   neighbors. A char-level selection (an edge inside a token) cannot be
   spliced over at all — replacing its pieces would drop their unselected
   characters — so it counts as a merge; Perform's Paste splits such a
   selection off (normalize_char_selection) before any path runs. */
let boundary_merges = (text: string, z: Zipper.t): bool => {
  switch (Token.to_list(text)) {
  | _ when Zipper.has_char_selection(z) => true
  | [] => false
  | [first_char, ..._] as chars =>
    let z = Zipper.destroy_selection(z);
    let last_char = List.last_exn(chars);
    let left =
      Option.exists(Zipper.neighbor_token(Left, z), ~f=t =>
        Token.is_potential_token(Token.append(t, first_char))
      );
    let right =
      Option.exists(Zipper.neighbor_token(Right, z), ~f=t =>
        Token.is_potential_token(Token.append(last_char, t))
      );
    left || right;
  };
};

/* Try pasting from segment cache. Returns Some if cache hits and
   guards pass (caret Outer, no token merging at boundaries).
   The segment gets fresh IDs to support multiple pastes. */
let try_segment_paste =
    (clipboard: string, z: Zipper.t, ~root): option(Zipper.t) => {
  let trim = Token.trim_leading_code_whitespace;
  switch (segment_cache^) {
  | Some((cached, seg)) when String.equal(trim(cached), trim(clipboard)) =>
    if (z.caret != Outer) {
      None;
    } else if (!String.equal(trim(clipboard), "")
               && !boundary_merges(trim(clipboard), z)) {
      let seg = Segment.IDs.replace(seg);
      Some(Zipper.insert_segment(z, seg, ~root));
    } else {
      None;
    }
  | _ => None
  };
};

/* Insert characters one-by-one into a zipper. Used for paste and
   other operations that start from an existing zipper state. */
let to_zipper =
    (~root, ~zipper_init=Zipper.init(), str: string): option(Zipper.t) => {
  let insert = (z: option(Zipper.t), c: string): option(Zipper.t) => {
    let* z = z;
    /* Disable auto_indent so Parser faithfully reproduces input without adding spaces */
    try(
      String.equal(c, "\r")
        ? Some(z) : Insert.go(~auto_indent=false, c, z, ~root)
    ) {
    | exn =>
      print_endline("WARN: Parser.to_zipper: " ++ Exn.to_string(exn));
      None;
    };
  };
  let+ z =
    str
    |> Token.to_list
    |> List.fold_left(~f=insert, ~init=Some(zipper_init));
  Zipper.rescan_reassemble(~with_parent=true, Left, z, ~root);
};

/* What has to hold at a cut. Reading goes on after a cut with the same zipper,
   only without the settled pieces at its left. So the caret's place (between
   tokens, or inside an unclosed string or comment), all that is right of it
   (the quote that closes a string), and the pieces just left of it are as
   they would be, and the cut has to be right only where it is made, somewhere
   in the left siblings. What comes later depends on the pieces before that
   place in three ways:

   - Delimiters are matched to tiles that wait for them. So the caret is at the
     top level, and all tiles before the cut are complete.
   - A character joins, replaces or closes the token next to the caret, or
     fills the hole there. A blank or a comment stays where it is, so nothing
     is done past one: there is one between the cut and the caret.
   - Remolding and regrouting go left to right, with a sort and a shape. A
     piece is read from the root sort and a concave shape. So the cut is where
     that is their state, or where the state's shape makes no difference:
     + after a tile of the root sort that expects an operand of it (`in`, `;`,
       `+`), and after the blanks and comments that follow that tile, up to a
       hole: a hole's place among the blanks is settled from the tile on;
     + before an operand of the root sort, if the tile before it also has that
       sort, and expects nothing or something of it. A projector is such an
       operand at any sort: it is convex, and remolding does not change it.
       The same operand after an operand of another sort, as in
       `x : (T) ... U`, is not one: there the sort is another.
     The shape does make a difference to a name after the cut that may still
     become a tuple's label: an `=` after it takes `a` as one at the start or
     after a `,`, but not after a `+`. See [reads_alike].

   The left siblings must also be as remolding and regrouting leave them, which
   is not so just after a `)` that expanded a `^^probe(...)`. They are after a
   blank, however it was inserted: [to_pieces] cuts only then. */

/* Whether what is after a cut is read the same with [shape] before it as with
   the concave shape that reading starts from. If only one of them lets an `=`
   have the first operand as its label, what follows that operand has to show
   that it is none. */
let reads_alike = (shape: Nib.Shape.t, seg: Segment.t): bool => {
  let rec first_piece = (seg: Segment.t) =>
    switch (seg) {
    | [Secondary(_) | Grout(_), ...rest] => first_piece(rest)
    | [(Tile(_) | Projector(_)) as p, ...rest] => Some((p, rest))
    | [] => None
    };
  Segment.label_fits_after(shape)
  || (
    switch (first_piece(seg)) {
    | None => false
    | Some((Tile(t), rest)) =>
      Option.is_none(Segment.remold_tile(Label, Nib.Shape.concave(), t))
      || (
        switch (first_piece(rest)) {
        | None => false
        | Some((Tile(next), _)) => !Tile.has_label_of(next, TupleLabeled)
        | Some((Projector(_) | Secondary(_) | Grout(_), _)) => true
        }
      )
    | Some((Projector(_) | Secondary(_) | Grout(_), _)) => true
    }
  );
};

/* The last place for a cut in the left siblings: the settled pieces, and the
   zipper without them. None if there is none, or no piece before it. */
let split_settled =
    (~root: Sort.t, z: Zipper.t): option((Segment.t, Zipper.t)) => {
  let has_root_sort = (t: Tile.t) =>
    Sort.equal(t.sort, root) && Sort.equal(snd(Tile.nibs(t)).sort, root);
  let is_operand = (t: Tile.t) =>
    Nib.Shape.equal(fst(Tile.shapes(t)), Convex)
    && (
      switch (Segment.remold_tile(root, Nib.Shape.concave(), t)) {
      | Some(t') => t'.form == t.form && Sort.equal(t'.sort, t.sort)
      | None => false
      }
    );
  /* [before] is what is left of [seg], reversed. [cut] is the last place that
     has a blank or a comment after it, and [next] a later one still without.
     [at_root]: the state's sort is the root's. [due]: its shape is also
     concave, with no hole since. [shape]: that shape. */
  let rec go =
          (
            ~cut,
            ~next,
            ~at_root,
            ~due,
            ~shape,
            before: Segment.t,
            seg: Segment.t,
          ) =>
    switch (seg) {
    | [] => cut
    | [Secondary(_) as p, ...rest] =>
      let before = [p, ...before];
      go(
        ~cut=Option.is_some(next) ? next : cut,
        ~next=due && reads_alike(shape, rest) ? Some((before, rest)) : None,
        ~at_root,
        ~due,
        ~shape,
        before,
        rest,
      );
    | [Grout(_) as p, ...rest] =>
      go(~cut, ~next, ~at_root, ~due=false, ~shape, [p, ...before], rest)
    | [Projector(pr) as p, ...rest] =>
      let (l, r) = ProjectorCore.shapes(pr);
      let is_operand =
        Nib.Shape.equal(l, Convex) && Nib.Shape.equal(r, Convex);
      let next = at_root && is_operand ? Some((before, seg)) : next;
      go(~cut, ~next, ~at_root, ~due=false, ~shape=r, [p, ...before], rest);
    | [Tile(t), ..._] when !Tile.is_complete(t) => cut
    | [Tile(t) as p, ...rest] =>
      let next =
        at_root && is_operand(t) && reads_alike(shape, seg)
          ? Some((before, seg)) : next;
      let before = [p, ...before];
      let at_root = has_root_sort(t);
      let shape = snd(Tile.shapes(t));
      let due = at_root && !Nib.Shape.equal(shape, Convex);
      go(
        ~cut,
        ~next=due && reads_alike(shape, rest) ? Some((before, rest)) : next,
        ~at_root,
        ~due,
        ~shape,
        before,
        rest,
      );
    };
  switch (z.relatives) {
  | { ancestors: [_, ..._], _ } => None
  | { ancestors: [], siblings: (l, r) } =>
    switch (
      go(
        ~cut=None,
        ~next=None,
        ~at_root=true,
        ~due=true,
        ~shape=Nib.Shape.concave(),
        [],
        l,
      )
    ) {
    | None
    | Some(([], _)) => None
    | Some((settled, l)) =>
      Some((
        List.rev(settled),
        {
          ...z,
          relatives: {
            ancestors: [],
            siblings: (l, r),
          },
        },
      ))
    }
  };
};

/* Each inserted character goes over all the pieces read so far several times,
   so the time would grow with the square of the length. The settled pieces are
   put aside at the first blank [min_segment_size] characters or more after the
   last time. */
let read_pieces =
    (~min_segment_size=100, str: string, ~root)
    : option((list(Segment.t), Zipper.t)) => {
  let segments = ref([]);
  let current_z = ref(Some(Zipper.init()));
  let chars_since_split = ref(0);

  let insert_char = (z: option(Zipper.t), c: string): option(Zipper.t) => {
    let* z = z;
    /* Disable auto_indent so Parser faithfully reproduces input without
     * adding spaces. Matches to_zipper's behavior. */
    try(
      String.equal(c, "\r")
        ? Some(z) : Insert.go(~auto_indent=false, c, z, ~root)
    ) {
    | exn =>
      print_endline("WARN: Parser.to_segment: " ++ Exn.to_string(exn));
      None;
    };
  };
  /* A CRLF pair is one character here, and read as a linebreak. */
  let is_blank = c =>
    List.mem([Token.space, Token.linebreak, "\r\n"], c, ~equal=String.equal);

  List.iter(
    ~f=
      c => {
        current_z := insert_char(current_z^, c);
        incr(chars_since_split);
        if (chars_since_split^ >= min_segment_size && is_blank(c)) {
          switch (Option.bind(current_z^, ~f=split_settled(~root))) {
          | None => ()
          | Some((settled, z)) =>
            segments := [settled, ...segments^];
            current_z := Some(z);
            chars_since_split := 0;
          };
        };
      },
    Token.to_list(str),
  );

  let+ z = current_z^;
  let z = Zipper.remold_regrout(Left, z, ~root);
  let final_seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  (List.rev([final_seg, ...segments^]), z);
};

let to_pieces = (~min_segment_size=?, str: string, ~root) =>
  Option.map(read_pieces(~min_segment_size?, str, ~root), ~f=fst);

/* The pieces, concatenated, with a final top-level regrout to make shapes
   consistent across the boundaries. */
let join_pieces = (pieces: list(Segment.t)): Segment.t =>
  Segment.regrout(Nib.Shape.(concave(), concave()), List.concat(pieces));

let to_segment = (~min_segment_size=?, str: string, ~root): option(Segment.t) =>
  Option.map(to_pieces(~min_segment_size?, str, ~root), ~f=join_pieces);

/* Quick O(n) check that clipboard has balanced parens/brackets/braces
   outside strings, comments and quoted labels, with no unclosed string,
   comment or label (matching Token.re's lexical rules). Used as a pre-filter
   for FastParse and relied on by [may_close_open_tile] so no closing bracket
   in the clipboard can match an open bracket in the zipper. */
let has_balanced_delimiters = (s: string): bool => {
  let len = String.length(s);
  let rec go = (i, mode, stack) =>
    if (i >= len) {
      mode == `Code && List.is_empty(stack);
    } else {
      let c = s.[i];
      switch (mode) {
      | `String =>
        switch (c) {
        | '"' => go(i + 1, `Code, stack)
        | '\n'
        | '\r' => false
        | _ => go(i + 1, `String, stack)
        }
      | `Label =>
        switch (c) {
        | '`' => go(i + 1, `Code, stack)
        | '\n'
        | '\r' => false
        | _ => go(i + 1, `Label, stack)
        }
      | `Comment =>
        switch (c) {
        | '#' => go(i + 1, `Code, stack)
        | _ => go(i + 1, `Comment, stack)
        }
      | `Code =>
        switch (c) {
        | '"' => go(i + 1, `String, stack)
        | '`' => go(i + 1, `Label, stack)
        | '#' => go(i + 1, `Comment, stack)
        | '(' => go(i + 1, `Code, [')', ...stack])
        | '[' => go(i + 1, `Code, [']', ...stack])
        | '{' => go(i + 1, `Code, ['}', ...stack])
        | ')'
        | ']'
        | '}' =>
          switch (stack) {
          | [top, ...rest] when Char.equal(top, c) => go(i + 1, `Code, rest)
          | []
          | [_, ..._] => false
          }
        | _ => go(i + 1, `Code, stack)
        }
      };
    };
  go(0, `Code, []);
};

/* Could typing this text, whose brackets are balanced, interact with a tile
   that is still open at the caret? Its closing brackets all match its own
   opening ones, so an open bracket is safe. Any other missing delimiter
   counts as soon as its characters occur in the text, even inside a longer
   word. So does text that would merge with a token beside it (`i` before `n`
   makes an `in`), also across a hole, which typing would fill. */
let may_close_open_tile = (text: string, z: Zipper.t): bool =>
  switch (Zipper.local_missing_shards(z)) {
  | [] => false
  | missing =>
    let drop_grout = List.filter(~f=p => !Piece.is_grout(p));
    let without_holes =
      Zipper.update_siblings(
        ((l, r)) => (drop_grout(l), drop_grout(r)),
        z,
      );
    boundary_merges(text, without_holes)
    || List.exists(missing, ~f=shard =>
         List.exists(Tile.effective_label(shard), ~f=tok =>
           !Token.is_closing_bracket(tok)
           && String.is_substring(text, ~substring=tok)
         )
       );
  };

/* Items such as `1, 2, 3` are no program by themselves, so also try them as
   the contents of a list, with an item beside a comma at either end, and take
   all that off again. The text's own brackets must be balanced, or these could
   match one of them. */
let parse_items_or_program =
    (text: string, ~root): result(FastParse.parsed, string) => {
  let parse =
    FastParse.parsed_of_text(
      ~materialize=Triggers.invoked_projector,
      ~collect_refractors=true,
      ~root,
    );
  switch (parse(text)) {
  | Error(why) when String.contains(text, ',') =>
    let item = affix_is => affix_is ? "0" : "";
    let l = item(String.is_prefix(String.lstrip(text), ~prefix=","));
    let r = item(String.is_suffix(String.rstrip(text), ~suffix=","));
    switch (parse("[" ++ l ++ text ++ r ++ "]")) {
    | Ok({ segment: [Tile({ children: [items], _ } as t)], refractors })
        when Tile.has_label(t, ["[", "]"]) =>
      let items = String.is_empty(l) ? items : List.drop(items, 1);
      let items = String.is_empty(r) ? items : List.drop_last_exn(items);
      Ok({
        segment: items,
        refractors,
      });
    | Ok(_)
    | Error(_) => Error(why)
    };
  | (Ok(_) | Error(_)) as parsed => parsed
  };
};

/* The text read by itself, and how to put its probes into a zipper that has
   it. FastParse reads whole programs and items, by far the fastest. What it
   refuses, such as a `let` without its body, the typing parser reads. */
let read_apart =
    (text: string, ~root): option((Segment.t, Zipper.t => Zipper.t)) =>
  switch (parse_items_or_program(text, ~root)) {
  | Ok({ segment, refractors }) =>
    Some((segment, Triggers.apply_refractors(refractors)))
  | Error(_) =>
    let+ (pieces, { refractors: { manuals, _ }, _ }) =
      read_pieces(text, ~root);
    (join_pieces(pieces), Zipper.update_manuals(ms => manuals @ ms));
  };

let rec has_tile = (~f: Tile.t => bool, seg: Segment.t): bool =>
  List.exists(
    seg,
    ~f=
      fun
      | Piece.Tile(t) => f(t) || List.exists(t.children, ~f=has_tile(~f))
      | Grout(_)
      | Secondary(_)
      | Projector(_) => false,
  );

/* THE CONDITION for putting a text in as one piece, and all of it: the text
   stands by itself, that is, neither it nor what is around the caret would be
   read otherwise for being typed next to the other. Then what it reads as by
   itself can go in at the caret, and one remolding there gives what typing it
   does (the law in Test_Paste). Whether a form around the caret is open or
   closed makes no difference, nor how deep the caret is.

   A text does not stand by itself if
   - the caret is inside a token, which the text splits. Not so for `[]`, `()`
     and `{}`: only the brackets are left of those, so they are opened first;
   - the caret is where no expression goes, as the text is read as one;
   - it closes a bracket, string or comment that it did not open, or leaves one
     open that would take in what follows;
   - it has a word that a form around the caret waits for, or that is right
     at the caret as part of one and belongs to nothing in the text;
   - its first or last token joins with the one beside it;
   - it has a `|` outside its own `case`s, and the caret is in one: that makes
     a rule (Insert.expansion). So does a `;` in a module make a new item.

   Gives the zipper to put it in, the text read, and its probes. */
let stands_alone =
    (text: string, z: Zipper.t, ~root)
    : result((Zipper.t, Segment.t, Zipper.t => Zipper.t), string) => {
  let z =
    Option.value(Insert.open_empty_brackets(z, ~root), ~default=z);
  if (String.is_empty(text)) {
    Error("it is empty");
  } else if (z.caret != Outer) {
    Error("the caret is inside a token");
  } else if (Relatives.sort(~root, z.relatives) != Sort.Exp) {
    Error("the caret is not at an expression");
  } else if (!has_balanced_delimiters(text)) {
    Error("its brackets, strings or comments are not balanced");
  } else if (may_close_open_tile(text, z)) {
    Error("a form at the caret may wait for part of it");
  } else if (boundary_merges(text, z)) {
    Error("it joins with a token beside it");
  } else {
    let parent = Ancestors.parent(z.relatives.ancestors);
    let in_case =
      Option.exists(parent, ~f=a => Form.has_label_of(a.form, Case))
      || List.exists(
           fst(z.relatives.siblings),
           ~f=
             fun
             | Piece.Tile({ shards: [0], _ } as t) => Tile.is_case(t)
             | _ => false,
         );
    let in_module =
      switch (Ancestors.sort(root, z.relatives.ancestors)) {
      | Mod
      | Sig => true
      | _ => false
      };
    /* A delimiter right at the caret, such as an `end`, is one that its form
       waits for again while the text's first letters are joined with it. */
    let at_caret =
      switch (Zipper.generalized_neighbor(Right, Zipper.destroy_selection(z))) {
      | Some(Tile(t)) when Tile.is_multidelimiter(t) => Piece.token_of(Tile(t))
      | Some(Tile(_) | Grout(_) | Secondary(_) | Projector(_))
      | None => None
      };
    let read_otherwise = (t: Tile.t) =>
      Option.exists(at_caret, ~f=word => Tile.has_label(t, [word]))
      || in_case
      && Tile.has_label(t, ["|"])
      || in_module
      && Tile.has_label(t, [";"])
      && t.sort == Exp;
    switch (read_apart(text, ~root=Exp)) {
    | None => Error("it cannot be read by itself")
    | Some((seg, _)) when has_tile(~f=read_otherwise, seg) =>
      Error("a form at the caret changes how it is read")
    | Some((seg, with_probes)) => Ok((z, seg, with_probes))
    };
  };
};

/* Drop grout from the trailing whitespace/grout trim of a segment so that
   [remold_regrout(Left)] places any hole the text ends on to the right of
   the caret even when the zipper had no hole there before. */
let strip_trailing_grout = (seg: Segment.t): Segment.t => {
  let rec go = (trail, rev_seg) =>
    switch (rev_seg) {
    | [Piece.Grout(_), ...rest] => go(trail, rest)
    | [Piece.Secondary(_) as p, ...rest] => go([p, ...trail], rest)
    | []
    | [Piece.Tile(_) | Piece.Projector(_), ..._] =>
      List.rev_append(rev_seg, trail)
    };
  go([], List.rev(seg));
};

/* The last tokens of a segment, up to [n] of them, last one first. */
let rec last_tokens = (n: int, seg: Segment.t): list(Token.t) => {
  let of_tile = (n, t: Tile.t) => {
    let rec go = (n, shards, kids) =>
      switch (shards, kids) {
      | _ when n <= 0 => []
      | ([], _) => []
      | ([i, ...shards], kids) =>
        let token = Tile.token(t, i);
        switch (kids) {
        | [] => [token]
        | [kid, ...kids] =>
          let inner = last_tokens(n - 1, kid);
          [token, ...inner]
          @ go(n - 1 - List.length(inner), shards, kids);
        };
      };
    go(n, List.rev(t.shards), List.rev(t.children));
  };
  let rec go = (n, rev_seg) =>
    switch (rev_seg) {
    | _ when n <= 0 => []
    | [] => []
    | [Piece.Grout(_), ...rest] => go(n, rest)
    | [Tile(t), ...rest] =>
      let tokens = of_tile(n, t);
      tokens @ go(n - List.length(tokens), rest);
    | [(Secondary(_) | Projector(_)) as p, ...rest] => [
        Option.value(Piece.token_of(p), ~default=""),
        ...go(n - 1, rest),
      ]
    };
  go(n, List.rev(seg));
};

/* The side of the caret that a hole after the text belongs on. Typing leaves
   it at the right, unless the text's last token joined for a while with the
   one at the caret's right, as the `x` of `x ` does before a `y`: the next
   character then splits the two, which puts the hole between them and so at
   the left of the caret (Insert.split). A delimiter that completes a form does
   not, as it goes in where the form waits for it. */
let hole_side = (seg: Segment.t, z: Zipper.t): Util.Direction.t => {
  let joins = token =>
    !String.is_empty(token) && Insert.will_join_right(token, z);
  let code = List.rev(List.drop_while(List.rev(seg), ~f=Piece.is_secondary));
  let before_last_char =
    switch (List.last(code), last_tokens(2, code)) {
    | (Some(Tile(t)), _) when Tile.r_shard(t) > 0 => ""
    | (_, []) => ""
    | (_, [last, ...before]) =>
      switch (Token.length(last) - 1) {
      | 0 => Option.value(List.hd(before), ~default="")
      | k => fst(Token.split_nth(last, k))
      }
    };
  let last_before_blank =
    List.length(code) < List.length(seg)
      ? Option.value(List.hd(last_tokens(1, code)), ~default="") : "";
  joins(before_last_char) || joins(last_before_blank) ? Right : Left;
};

let paste_apart =
    (text: string, z: Zipper.t, ~root): result(Zipper.t, string) =>
  stands_alone(text, z, ~root)
  |> Result.map(~f=((z, seg, with_probes)) => {
       let seg = strip_trailing_grout(seg);
       let side = hole_side(seg, Zipper.destroy_selection(z));
       z
       |> Zipper.replace_selection(Right, seg)
       |> Zipper.unselect
       |> Zipper.remold_regrout(side, ~root)
       |> Zipper.rescan_reassemble(~with_parent=true, Left, ~root)
       |> with_probes;
     });

let to_term = (s: string, ~root): option(Language.Exp.t) => {
  let+ seg = to_segment(s, ~root);
  let z = Zipper.unzip(seg);
  MakeTerm.from_zip_for_sem(z, ~root).term;
};
