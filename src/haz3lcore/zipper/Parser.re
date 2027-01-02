open Util.OptUtil.Syntax;
open Poly;

/* Segment cache for paste optimization. When a copy/cut captures a
   complete segment, it's cached here. On paste, if the clipboard text
   matches the cached text, we splice the segment directly instead of
   reparsing. CodeEditable caches whole selections without probes. */
let segment_cache: ref(option((string, Segment.t))) = ref(None);

/* Clipboard preprocessing must retain indentation in text bodies,
   including at the end of an unfinished comment. */
let prepare_clipboard = (z: Zipper.t, text: string): string =>
  Option.is_some(Zipper.in_comment(z))
  || z.caret != Outer
  && Option.exists(Zipper.caret_token(z), ~f=Token.is_string)
    ? text
    : {
      let trimmed = Token.trim_leading_code_whitespace(text);
      String.is_empty(trimmed) ? text : trimmed;
    };

let set_segment_cache = (seg: option(Segment.t), str: string): unit =>
  switch (seg) {
  | Some(seg) when Segment.deep_tile_complete(seg) =>
    segment_cache := Some((str, seg))
  | _ => ()
  };

/* Would splicing [text] at the caret merge with a neighboring token
   (e.g. pasting `+2` right after `x1`), as if typed there? Shared by the
   segment-cache paste, the FastParse paste gate and the splice-paste gate. A whole-piece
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
    /* Typed, it would join what is on the other side of a hole too, where that
       is all there is between them. */
    let z =
      Zipper.update_siblings(
        ((l, r)) =>
          (
            List.rev(l) |> List.drop_while(~f=Piece.is_gap) |> List.rev,
            List.drop_while(r, ~f=Piece.is_gap),
          ),
        z,
      );
    let left =
      Option.exists(Zipper.neighbor_token(Left, z), ~f=t =>
        Form.is_potential_token(
          Token.append(Token.operand_edge(Right, t), first_char),
        )
      );
    let right =
      Option.exists(Zipper.neighbor_token(Right, z), ~f=t =>
        Form.is_potential_token(
          Token.append(last_char, Token.operand_edge(Left, t)),
        )
      );
    left || right;
  };
};

/* The operand that would fill a hole, were [seg] typed there: the first one,
   as typing an operator, or the minus in `- 1`, leaves a probed hole. */
let rec first_operand = (seg: Segment.t): option(Id.t) =>
  switch (seg) {
  | [] => None
  | [Secondary(_) | Grout(_), ...rest] => first_operand(rest)
  | [Projector(pr), ..._] => Some(pr.id)
  | [Tile(t), ...rest] =>
    let is_operand =
      Nib.Shape.equal(fst(Tile.shapes(t)), Convex)
      && !Token.is_potential_operator(Tile.token(t, Tile.l_shard(t)));
    is_operand ? Some(t.id) : first_operand(rest);
  };

/* Regrouting protects a probed hole. Transfer its probe before splicing. */
let splice = (z: Zipper.t, seg: Segment.t): Zipper.t => {
  let filled = {
    let* (hole, z) = Insert.take_grout(~accept=Zipper.has_manual(z), z);
    let+ id = first_operand(seg);
    ProjectorPerform.migrate_refractor(hole, id, z);
  };
  Zipper.insert_segment(Option.value(filled, ~default=z), seg);
};

/* Look ahead before typing a comment. A later )# can close a block even
   across a cut in read_in_pieces. With no partner only its opening
   line belongs to it. Keep the usual key stream for everything else. */
let keys_of = text => {
  /* Preserve graphemes across every other boundary. A combining mark
     just after a quote, for instance, belongs to that key. */
  let rec go = (rev, parts) => {
    let (plain, rest) =
      List.split_while(parts, ~f=s => !Token.is_comment(s));
    let rev = List.rev_append(Token.to_list(String.concat(plain)), rev);
    switch (rest) {
    | [] => List.rev(rev)
    | [comment, ...rest] => go([comment, ...rev], rest)
    };
  };
  go([], Language.QuotedText.split(Util.StringUtil.unix_linebreaks(text)));
};

/* Whether the key ends the string or quoted label [t]. A grapheme cluster
   can hold the quote with combining marks. */
let ends_quoted = (t, key) =>
  String.contains(key, Token.is_string(t) ? '"' : '`');

/* Until the first close, a paste continues the comment, string or quoted
   label at the caret. Starting the lexer in code would treat that close as an
   opener, and take a # in a string for a comment. */
let keys_at = (z, text) => {
  let text = Util.StringUtil.unix_linebreaks(text);
  switch (Zipper.in_comment(z), Zipper.caret_token(z)) {
  | (Some(z), _) =>
    let prefix =
      switch (z.caret, Zipper.neighbor_tokens(z)) {
      | (Inner(i), (_, Some(t))) => fst(Token.split_nth(t, i + 1))
      | (Outer, (Some(t), _)) => t
      | (Inner(_), (_, None))
      | (Outer, (None, _)) => "#"
      };
    let part = Language.QuotedText.next(Lexing.from_string(prefix ++ text));
    let body = String.drop_prefix(part, String.length(prefix));
    let rest = keys_of(String.drop_prefix(text, String.length(body)));
    (z, String.is_empty(body) ? rest : [body, ...rest]);
  | (None, Some(t)) when Zipper.within_string_or_label(z) =>
    let (body, rest) =
      List.split_while(Token.to_list(text), ~f=c => !ends_quoted(t, c));
    switch (rest) {
    | [] => (z, body)
    | [close, ...code] => (
        z,
        body @ [close, ...keys_of(String.concat(code))],
      )
    };
  | (None, _) => (z, keys_of(text))
  };
};

/* Read a run of characters together when it can only lengthen a token.
   In a string or quoted label this also avoids walking the
   whole rest of the program for each key after an odd quote. */
let next_keys = (z: Zipper.t, cs: list(string)) => {
  let continues =
    switch (z.caret, z.selection.content, Zipper.neighbor_token(Right, z)) {
    | (Inner(_), [], Some(t)) when Token.is_quoted(t) => (
        c => !ends_quoted(t, c)
      )
    /* Before existing code, a prefix of a pasted name must not claim a
       delimiter to its right (`forall2` before `->`). Where a character
       can join the right token, insertion must still place the caret
       inside it one character at a time. */
    | (Outer, [], Some(right))
        when
          !Token.is_potential_operand(right)
          && !String.is_prefix(right, ~prefix=".") =>
      /* A decimal can take only a prefix of a name. Pasting 2^x
         after 1. must let the 2 finish the number before ^ starts
         another word. */
      switch (Zipper.neighbor_token(Left, z)) {
      | Some(left)
          when String.contains(left, '.') && Token.is_potential_operand(left) => (
          c =>
            Token.is_potential_operand(c)
            && Token.is_potential_operand(Token.append(left, c))
        )
      | Some(_)
      | None => Token.is_potential_operand
      }
    | (Outer | Inner(_), _, _) => (_ => false)
    };
  switch (List.split_while(cs, ~f=continues), cs) {
  /* A minus on its own would end the operand. Look through the next
     word, including a possible decimal point, before taking it. */
  | (_, ["-", digit, ...rest])
      when
        z.caret == Outer
        && List.is_empty(z.selection.content)
        && String.length(digit) == 1
        && Char.is_digit(digit.[0])
        && Option.exists(Zipper.neighbor_token(Left, z), ~f=left =>
             Token.has_negative_exponent(left ++ "-" ++ digit)
           ) =>
    let (digits, after) =
      List.split_while(rest, ~f=c =>
        String.length(c) == 1 && Char.is_digit(c.[0])
      );
    Option.exists(List.hd(after), ~f=c =>
      Token.is_potential_operand(digit ++ c)
    )
      ? (["-"], [digit, ...rest]) : (["-", digit, ...digits], after);

  /* A delimiter the surrounding form awaits has to fill the hole at
     the caret on its first key, before the form closes. */
  | (([_, _, ..._] as keys, _), [c, ...rest])
      when
        z.caret == Outer
        && Option.is_some(Zipper.find_missing_shard(String.concat(keys), z)) => (
      [c],
      rest,
    )
  | (([_, ..._], _) as run, _) => run
  | (([], _), [c, ...cs]) => ([c], cs)
  | (([], _), []) => ([], [])
  };
};

/* A quoted run reaching EOF without its delimiter would carry the
   editor's automatic closing quote past every following line. When
   recovering a file, type that quote before the first newline instead.
   A real closing quote, even on another line, ends the run before EOF. */
let file_keys = (z: Zipper.t, cs) =>
  switch (next_keys(z, cs)) {
  | (_, []) as run =>
    switch (z.caret, Zipper.neighbor_token(Right, z)) {
    | (Inner(_), Some(t)) when Token.is_string_or_comment(t) =>
      switch (List.split_while(cs, ~f=c => !String.equal(c, "\n"))) {
      | (_, []) => run
      | (before, lines) =>
        let quote = snd(Token.delims(t));
        List.is_empty(before)
          ? ([quote], lines) : (before, [quote, ...lines]);
      }
    | (Outer | Inner(_), None | Some(_)) => run
    }
  | run => run
  };

/* On disk a trigger also separates its argument on the left (Lexer.gap_matters).
   Look ahead before the first caret can join a name, as in `in^^probe((x))`. */
let starts_trigger = cs =>
  switch (cs) {
  | ["^", "^", ...rest] =>
    switch (List.split_while(rest, ~f=Token.is_wordish)) {
    | (body, ["(", ..._]) =>
      let token = "^^" ++ String.concat(body);
      Token.is_projector_invoke(token)
      || Triggers.is_refractor_trigger(token);
    | _ => false
    }
  | _ => false
  };

/* Whether the first of `cs`, after `last`, is typed apart from what is before */
let is_apart = (~loading, ~last, z: Zipper.t, cs) =>
  /* An unfinished comment also has an Outer caret. A quote or trigger
     there is still ordinary text on that line. */
  (
    Settle.ended_operand(~last, z)
    || loading
    && z.caret == Outer
    && starts_trigger(cs)
  )
  && Option.is_none(Zipper.in_comment(z));

/* Only the first trigger in a file, and only one wrapping a comma,
   needs to look ahead. Use the fast reader's lexer for comments. */
let only_trivia = keys =>
  switch (
    List.drop_while(keys, ~f=k =>
      Token.is_secondary(k) || String.equal(k, "\t")
    )
  ) {
  | [] => true
  | [key, ..._] as suffix when Token.is_comment_delim(key) =>
    switch (FastParse.lex_with_gaps(String.concat(suffix))) {
    | Some({ toks: [], _ }) => true
    | Some({ toks: [_, ..._], _ })
    | None => false
    }
  | [_, ..._] => false
  };
let type_run =
    (~on_projector=?, ~uncut, ~loading, ~last, z, keys, (run, rest), ~root) =>
  Settle.type_text(
    ~on_projector?,
    ~file_end=() => loading && uncut() && only_trivia(rest),
    ~loading,
    ~auto_indent=false,
    ~apart=is_apart(~loading, ~last, z, keys),
    [String.concat(run)],
    z,
    ~root,
  );

/* Type the first of `cs`, after `last`, without auto_indent, so that the input
   is reproduced faithfully, with no spaces added. Also what was typed and what is
   left. */
let type_keys =
    (
      ~uncut,
      ~on_projector=?,
      ~keys_of_run,
      ~loading,
      ~name: string,
      ~root,
      ~last: string,
      ~comment_quotes: (bool, bool),
      z: Zipper.t,
      cs: list(string),
    ) => {
  let (keys, rest) = keys_of_run(z, cs);
  let key = String.concat(keys);
  /* A comment cut can swallow a literal's opening quote and leave its
     closing quote unpaired after intervening text. Keep that quote bare
     unless a later mate pairs it. */
  let (has_dquote, has_bquote) = comment_quotes;
  let swallowed =
    Token.is_string_delim(key)
    && has_dquote
    || Token.is_quoted_label_delim(key)
    && has_bquote;
  let exposed =
    swallowed
    && !Zipper.within_string_or_label(z)
    && Option.is_none(Zipper.in_comment(z))
    && !List.exists(rest, ~f=s => String.contains(s, key.[0]));
  let z =
    try(
      if (exposed) {
        Some(
          Settle.step(
            ~was=z,
            Zipper.insert_segment(z, Zipper.exposed(key, z, ~root)),
            ~root,
          ),
        );
      } else {
        type_run(
          ~on_projector?,
          ~uncut,
          ~loading,
          ~last,
          z,
          cs,
          (keys, rest),
          ~root,
        );
      }
    ) {
    | exn =>
      print_endline("WARN: Parser." ++ name ++ ": " ++ Exn.to_string(exn));
      None;
    };
  /* split kept the tail of an unmatched quote together for typing
     into a literal. After a bare tile it starts in code instead. */
  let rest = exposed ? keys_of(String.concat(rest)) : rest;
  Option.map(z, ~f=z => (z, keys, rest));
};

/* What has to hold at a cut. Reading goes on after a cut with the same zipper,
   only without the settled pieces at its left. So the caret's place (between
   tokens, or inside an unclosed string or comment), all that is right of it
   (the quote that closes a string, or the hole that the next operand fills),
   and the pieces just left of it are as they would be, and the cut has to be
   right only where it is made, somewhere in the left siblings. What comes later
   depends on the pieces before that place in three ways:

   - Delimiters are matched to tiles that wait for them. Keep any that
     still wait in the zipper. Tiles put aside have their last delimiter, and
     that ends the wait of what is inside them (`rescan`).
   - A character joins, replaces or closes the token next to the caret, or
     fills the hole there or takes it away, which can join two tokens. A blank
     or a comment stays where it is, so nothing is done past one: there is one
     between the cut and the caret. A blank that a hole took the place of, and
     owes, is none.
   - Each key is settled (Settle): remolded from the first tile that it changed,
     and regrouted. Both go left to right, with a sort and a shape, and where
     they start makes no difference to what they give. A piece is read from the
     root sort and a concave shape. So the cut is where that is their state, or
     where the state's shape makes no difference:
     + after a tile of the root sort that expects an operand of it (`in`, `;`,
       `+`), and after the blanks and comments that follow that tile, up to a
       hole: a hole's place among the blanks is settled from the tile on;
     + before an operand of the root sort, if the tile before it also has that
       sort, and expects nothing or something of it. A projector is such an
       operand at any sort: it is convex, and remolding does not change it.
       The same operand after an operand of another sort, as in
       `x : (T) ... U`, is not one: there the sort is another. Nor is it after
       a token that no sort has a form for, as in `x : ^w^ T`, where the run of
       another sort goes on.
     The shape does make a difference to a name after the cut that may still
     become a tuple's label: an `=` after it takes `a` as one at the start or
     after a `,`, but not after a `+`. See [reads_alike].

   The left siblings are as remolding and regrouting leave them, as each key is
   settled, and what it triggers (a `)` that expands a `^^probe(...)`) too. */

/* Whether what is after a cut is read the same with [shape] before it as with
   the concave shape [start] that reading starts from. If only one of them lets an `=`
   have the first operand as its label, what follows that operand has to show
   that it is none. A `^^probe` does not show it: when its `)` comes, it goes,
   and what it was applied to takes its place. */
let reads_alike = (~start, shape: Nib.Shape.t, seg: Segment.t): bool => {
  let rec first_piece = (seg: Segment.t) =>
    switch (seg) {
    | [Secondary(_) | Grout(_), ...rest] =>
      TypingWork.add(1);
      first_piece(rest);
    | [(Tile(_) | Projector(_)) as p, ...rest] =>
      TypingWork.add(1);
      Some((p, rest));
    | [] => None
    };
  Bool.equal(
    Segment.label_fits_after(start),
    Segment.label_fits_after(shape),
  )
  || (
    switch (first_piece(seg)) {
    | None => false
    | Some((Tile(t), _)) when Triggers.is_refractor_invoke(t) => false
    | Some((Tile(t), rest)) =>
      Option.is_none(Segment.remold_tile(Label, Nib.Shape.concave(), t))
      || (
        switch (first_piece(rest)) {
        | None => false
        | Some((Tile(next), _)) =>
          !Tile.has_label_of(next, TupleLabeled)
          && !Triggers.is_refractor_invoke(next)
        | Some((Projector(_) | Secondary(_) | Grout(_), _)) => true
        }
      )
    | Some((Projector(_) | Secondary(_) | Grout(_), _)) => true
    }
  );
};

/* Cut as if starting from the root, with the shape [start] before it, or just
   after a particular operator. In the latter case cut only after another
   occurrence of the same form in the same sort. Its right nib and the run it
   starts are the same. */
let cut_at_blank =
    (~root, ~start=Nib.Shape.concave(), ~after: option(Tile.t)=?, l) => {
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
     [at_root]: the state's sort is the root's. [shape]: the preceding
     shape. [due]: we can cut after each following blank until a hole
     or another primary piece. [reads_alike] skips secondary pieces,
     so its answer holds throughout that run. */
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
        ~next=due ? Some((before, rest)) : None,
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
    | [Tile(t), ..._] when !Tile.has_end(Right, t) => cut
    | [Tile(t) as p, ...rest] =>
      /* When due, [next] already tested this very cut after the
         preceding piece. */
      let next =
        !due && at_root && is_operand(t) && reads_alike(~start, shape, seg)
          ? Some((before, seg)) : next;
      let before = [p, ...before];
      let at_root = has_root_sort(t);
      let shape = snd(Tile.shapes(t));
      let due =
        switch (after) {
        | None => at_root && !Nib.Shape.equal(shape, Convex)
        | Some(a) =>
          Sort.equal(t.sort, root) && t.form == a.form && Tile.is_complete(t)
        };
      let due = due && reads_alike(~start, shape, rest);
      go(
        ~cut,
        ~next=due ? Some((before, rest)) : next,
        ~at_root,
        ~due,
        ~shape,
        before,
        rest,
      );
    };
  let at_root = Option.is_none(after);
  switch (
    go(~cut=None, ~next=None, ~at_root, ~due=at_root, ~shape=start, [], l)
  ) {
  | None
  | Some(([], _)) => None
  | Some((settled, rest)) => Some((List.rev(settled), rest))
  };
};

/* Keep the delimiter before the child visible to insertion and rescan.
   For an unfinished form it is among the left siblings, where remold_after
   restarts. Inside existing brackets it is part of the parent instead.
   Both start a child with the sort of that delimiter's right nib. */
type opener =
  | Sibling(int, Tile.t)
  /* None at the top of the program */
  | Parent(option(Ancestor.t));

type cut = {
  opener,
  /* A cut after an operator also depends on that operator staying
     immediately before the cut. */
  operator: option(Tile.t),
  offset: int,
  piece: Segment.t,
  /* Whether an `in` could turn a module definition into an expression
     in this cut or any older one, with or without the piece. Popping a cut
     restores the old answer. */
  in_member: bool,
};

let in_member = cuts =>
  switch (cuts) {
  | [] => false
  | [cut, ..._] =>
    TypingWork.check_cut();
    cut.in_member;
  };

let inside = (~root, ancestors, cuts, l) => {
  let (opener, root, prefix, child) =
    switch (Segment.last_unclosed(l)) {
    | Some((before_rev, t, child)) =>
      let prefix = List.rev([Piece.Tile(t), ...before_rev]);
      (
        Sibling(List.length(before_rev), t),
        snd(Tile.nibs(t)).sort,
        prefix,
        child,
      );
    | None => (
        Parent(Ancestors.parent(ancestors)),
        Ancestors.sort(root, ancestors),
        [],
        l,
      )
    };
  let cut = (~operator=?, prefix, (piece, rest)) => {
    let offset = List.length(prefix);
    let in_member =
      in_member(cuts)
      /* In `{let=,)= in` the stray `)` hides the member from take_in.
         Putting it aside exposes the member to an `in` across the cut. */
      || {
        let before = List.rev(prefix);
        Option.is_some(Segment.take_in(before))
        || Option.is_some(Segment.take_in(List.rev_append(piece, before)));
      };
    (
      {
        opener,
        operator,
        offset,
        piece,
        in_member,
      },
      prefix @ rest,
    );
  };
  /* A leading blank alone saves no work on the contents, but would
     still make us redo the closing key. */
  let saves_work = ((piece, _)) =>
    !List.for_all(piece, ~f=Piece.is_secondary);
  let tile_where = (f, p) => Option.exists(Piece.is_tile(p), ~f);
  let is_infix_or_prefix = t =>
    !Nib.Shape.equal(snd(Tile.shapes(t)), Convex);
  /* Keep [prefix] and the first tile after it that [f] accepts, and cut after
     that. */
  let after_first = (~f, cut_after, prefix, seg) =>
    switch (List.split_while(seg, ~f=p => !tile_where(f, p))) {
    | (pre, [Tile(t) as p, ...rest])
        when Tile.is_complete(t) && is_infix_or_prefix(t) =>
      cut_after(t, rest)
      |> Option.filter(~f=saves_work)
      |> Option.map(~f=cut(~operator=t, prefix @ pre @ [p]))
    | (_, [Tile(_) | Grout(_) | Secondary(_) | Projector(_), ..._] | []) =>
      None
    };
  let of_root = (t: Tile.t) => Sort.equal(t.sort, root);
  /* Expressions in a rule or in a module's member, or where they have no
     place, as in a type. Nothing there returns to [root]'s sort. But all that
     go on with an expression leave the same state: an expression's run, of the
     same parent, or [root]'s own, which has no form for them. So keep the first
     such one. A token that no sort has a form for is not one of them: its sort
     is Any. */
  let among_expressions = () =>
    Sort.equal(root, Exp)
      ? None
      : after_first(
          ~f=
            t =>
              Sort.equal(t.sort, Exp)
              && Sort.equal(snd(Tile.nibs(t)).sort, Exp)
              && is_infix_or_prefix(t),
          (t, rest) =>
            cut_at_blank(~root=Exp, ~start=snd(Tile.shapes(t)), rest),
          prefix,
          child,
        );
  let at_root = () =>
    cut_at_blank(~root, child)
    |> Option.filter(~f=saves_work)
    |> Option.map(~f=cut(prefix));
  /* Some sorts have no separator returning to that sort. Keep the
     first operator too, e.g. the first rule in a case. */
  let after_same_operator = () =>
    after_first(
      ~f=of_root,
      (t, rest) => cut_at_blank(~root, ~after=t, rest),
      prefix,
      child,
    );
  List.find_map([at_root, after_same_operator, among_expressions], ~f=look =>
    look()
  );
};

let split_left = (z: Zipper.t, split) => {
  let (l, r) = z.relatives.siblings;
  let+ (piece, l) = split(l);
  (piece, Zipper.update_siblings(_ => (l, r), z));
};

let split_settled = (~root, z: Zipper.t) =>
  switch (z.relatives.ancestors) {
  | [_, ..._] => None
  | [] => split_left(z, l => cut_at_blank(~root, l))
  };

let put_back_left = (l, cuts) =>
  List.fold(
    cuts,
    ~init=l,
    ~f=(l, cut) => {
      let (pre, rest) = List.split_n(l, cut.offset);
      pre @ cut.piece @ rest;
    },
  );

let put_back = (z, cuts) =>
  List.is_empty(cuts)
    ? z
    : Zipper.update_siblings(((l, r)) => (put_back_left(l, cuts), r), z);

/* A piece settled at the top takes with it the cuts made in it. */
let split = (~root, settled, cuts, z) => {
  let in_piece = (piece, cut) => {
    TypingWork.check_cut();
    switch (cut.opener) {
    | Parent(None) => cut.offset <= List.length(piece)
    | Parent(Some(_))
    | Sibling(_) => false
    };
  };
  switch (split_settled(~root, z)) {
  | Some((piece, rest)) when List.for_all(cuts, ~f=in_piece(piece)) =>
    Some(([put_back_left(piece, cuts), ...settled], [], rest))
  | Some(_)
  | None =>
    let+ (cut, z) =
      split_left(z, inside(~root, z.relatives.ancestors, cuts));
    (settled, [cut, ...cuts], z);
  };
};

/* Keys inside a child remold from after its opener. A delimiter can
   keep the same id while gaining a shard, even a missing middle shard
   of a parent (the '=' of a 'let ... in'). */
let still_open = (z: Zipper.t, cut) => {
  TypingWork.check_cut();
  let unchanged = (index, opener: Tile.t) =>
    switch (List.nth(fst(z.relatives.siblings), index)) {
    | Some(Tile(t)) =>
      Util.Id.equal(t.id, opener.id) && t.shards == opener.shards
    | Some(Grout(_) | Secondary(_) | Projector(_))
    | None => false
    };
  /* Splitting a word can put down an `in` and then a space in one key.
     The module stays open, but the operator is now inside the definition. */
  Option.for_all(cut.operator, ~f=unchanged(cut.offset - 1))
  && (
    switch (cut.opener) {
    | Parent(a) =>
      Option.equal(
        (a: Ancestor.t, b: Ancestor.t) =>
          Util.Id.equal(a.id, b.id) && a.shards == b.shards,
        a,
        Ancestors.parent(z.relatives.ancestors),
      )
    | Sibling(index, opener) => unchanged(index, opener)
    }
  );
};

/* Whether the `)` just typed completed a `^^probe(...)` or a `^^fold(...)`. Its
   invocation is gone then, and the whole program is read again (Settle.trigger):
   what is on the two sides of a cut would join. */
let expanded = (~before: Zipper.t, z: Zipper.t): bool =>
  !phys_equal(before.refractors.manuals, z.refractors.manuals)
  || (
    switch (List.last(fst(z.relatives.siblings))) {
    | Some(Projector(_)) => true
    | Some(Tile(_) | Grout(_) | Secondary(_))
    | None => false
    }
  );

type read_error =
  | Budget_exceeded
  | Typing_failed;

let is_blank = c =>
  List.mem([Token.space, Token.linebreak], c, ~equal=String.equal);

/* Keep settled pieces in reverse order. Outer pieces stay aside until
   the end. Inner cuts last as long as their opener is unchanged. Restore
   newest first so each offset refers to the zipper that made the cut. */
let read =
    (
      ~keys_of_run=next_keys,
      ~loading=false,
      ~name,
      ~spans=?,
      ~within_budget=() => true,
      ~min_segment_size,
      ~root,
      z,
      str,
    ) => {
  let record = Option.map(spans, ~f=SourceSpans.start);
  /* A key can be retried after restoring a cut. Transfer the invocation
     span only when its closing key is committed. */
  let projector = ref(None);
  let on_projector =
    Option.map(record, ~f=(_, trigger, wrapper) =>
      projector := Some((trigger, wrapper))
    );
  /* A word can change IDs as it grows, for instance when "let" becomes
     "letter". Commit the token once, under the ID of its final spelling. */
  let pending = ref(None);
  let flush = () => {
    Option.iter(Option.both(record, pending^), ~f=((write, (id, text))) =>
      write(~id, text)
    );
    pending := None;
  };
  /* A refractor's ')' belongs to no adjacent piece. A hole inserted just
     before a token has a position but consumes no input. */
  let record_keys = (~closes_trigger, keys, next: Zipper.t) =>
    Option.iter(
      record,
      ~f=write => {
        let side: Util.Direction.t =
          switch (next.caret) {
          | Outer => Left
          | Inner(_) => Right
          };
        let text = String.concat(keys);
        let landed =
          closes_trigger ? None : Relatives.pop(side, next.relatives);
        switch (landed) {
        | None =>
          flush();
          let id = Option.map(projector^, ~f=fst);
          write(~id?, text);
        | Some((piece, before)) =>
          let token =
            switch (pending^, Piece.token_of(piece)) {
            | (Some((_, prefix)), Some(token))
                when String.equal(token, prefix ++ text) => token
            | (None | Some(_), None | Some(_)) =>
              flush();
              text;
            };
          switch (Siblings.neighbor(Left, before.siblings)) {
          | Some(Grout(g)) => write(~id=g.id, "")
          | Some(Tile(_) | Secondary(_) | Projector(_))
          | None => ()
          };
          pending := Some((Piece.id(piece), token));
        };
        Option.iter(
          Option.both(spans, projector^), ~f=((spans, (trigger, wrapper))) =>
          SourceSpans.materialize(spans, trigger, wrapper)
        );
      },
    );
  let rec go = (~last, ~comment_quotes, settled, cuts, chars, z: Zipper.t, cs) =>
    switch (cs) {
    | _ when !within_budget() => Error(Budget_exceeded)
    | [] =>
      flush();
      Ok((settled, put_back(z, cuts)));
    | [_, ..._] =>
      projector := None;
      switch (
        type_keys(
          ~uncut=
            () =>
              List.is_empty(cuts)
              && List.for_all(
                   settled,
                   ~f=List.for_all(~f=Piece.is_secondary),
                 ),
          ~on_projector?,
          ~comment_quotes,
          ~keys_of_run,
          ~loading,
          ~name,
          ~root,
          ~last,
          z,
          cs,
        )
      ) {
      | None => Error(Typing_failed)
      | Some((next, keys, rest)) =>
        /* Let the ordinary insertion decide which delimiter this is. If
           it took in a cut, or the whole is read again, settle that key with
           its full contents. */
        let last_key = List.last_exn(keys);
        let closes_trigger =
          String.equal(last_key, ")")
          && (!loading || Option.is_some(record))
          && expanded(~before=z, next);
        let closed =
          !loading
          && closes_trigger
          /* Only a lone `in` can belong to a saved member. Look at the
             assembled sibling: neighbor_token would also select the last
             shard of an inner binding that already took this `in`. */
          || in_member(cuts)
          && Option.exists(
               Option.bind(
                 Siblings.neighbor(Left, next.relatives.siblings),
                 ~f=Piece.token_of,
               ),
               ~f=String.equal("in"),
             )
            ? (cuts, [])
            : List.split_while(cuts, ~f=c => !still_open(next, c));
        switch (closed) {
        | ([_, ..._] as closed, cuts) =>
          go(
            ~last,
            ~comment_quotes,
            settled,
            cuts,
            chars,
            put_back(z, closed),
            cs,
          )
        | ([], _) =>
          record_keys(~closes_trigger, keys, next);
          let chars = chars + List.length(keys);
          let last = last_key;
          let (has_dquote, has_bquote) = comment_quotes;
          let comment_quotes =
            Token.is_comment(last)
              ? (
                has_dquote || String.contains(last, '"'),
                has_bquote || String.contains(last, '`'),
              )
              : comment_quotes;
          let split =
            chars >= min_segment_size && is_blank(last)
              ? split(~root, settled, cuts, next) : None;
          switch (split) {
          | None =>
            go(~last, ~comment_quotes, settled, cuts, chars, next, rest)
          | Some((settled, cuts, z)) =>
            go(~last, ~comment_quotes, settled, cuts, 0, z, rest)
          };
        };
      };
    };
  let (z, keys) = keys_at(z, str);
  go(~last="", ~comment_quotes=(false, false), [], [], 0, z, keys);
};

/* A cut was made at the top level. Put the pieces back there, even if
   typing has since taken the caret inside a form. Zipping and unzipping
   would lose that place, including which side of a hole the caret is on. */
let restore = ((settled, z: Zipper.t)) =>
  switch (settled) {
  | [] => z
  | [_, ..._] =>
    let prepend = ((l, r)) => (
      List.fold(settled, ~init=l, ~f=(l, piece) => piece @ l),
      r,
    );
    let { siblings, ancestors }: Relatives.t = z.relatives;
    switch (Util.ListUtil.split_last_opt(ancestors)) {
    | None => Zipper.update_siblings(prepend, z)
    | Some((inner, (a, outer))) =>
      let ancestors = inner @ [(a, prepend(outer))];
      {
        ...z,
        relatives: {
          siblings,
          ancestors,
        },
      };
    };
  };

/* Insert characters one-by-one into a zipper. Used for paste and
   other operations that start from an existing zipper state. `was` is the
   settled code before, if some of it is gone from `zipper_init`. */
let to_zipper =
    (
      ~recover_quotes=false,
      ~root,
      ~spans=?,
      ~loading=false,
      ~was: option(Zipper.t)=?,
      ~zipper_init=Zipper.init(),
      str: string,
    )
    : option(Zipper.t) => {
  let z =
    Option.value_map(was, ~default=zipper_init, ~f=was =>
      Settle.step(~was, zipper_init, ~root)
    );
  read(
    ~spans?,
    ~keys_of_run=recover_quotes ? file_keys : next_keys,
    ~loading,
    ~name="to_zipper",
    ~min_segment_size=1,
    ~root,
    z,
    str,
  )
  |> Result.ok
  |> Option.map(~f=restore);
};

let read_in_pieces =
    (
      ~min_segment_size=100,
      ~loading=false,
      ~within_budget=?,
      str: string,
      ~root,
    )
    : result((list(Segment.t), Refractors.t), read_error) => {
  open Util.Result.Syntax;
  let+ (settled, z) =
    read(
      ~name="to_segment",
      ~loading,
      ~min_segment_size,
      ~within_budget?,
      ~root,
      Zipper.init(),
      str,
    );
  let final_seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  (List.rev([final_seg, ...settled]), z.refractors);
};

[@for_tests]
let to_pieces = (~min_segment_size=?, str, ~root) =>
  read_in_pieces(~min_segment_size?, str, ~root)
  |> Result.ok
  |> Option.map(~f=fst);

let read_segment =
    (~min_segment_size=?, ~loading=false, ~within_budget=?, str, ~root) => {
  open Util.Result.Syntax;
  let+ (pieces, refractors) =
    read_in_pieces(~min_segment_size?, ~loading, ~within_budget?, str, ~root);
  /* Regrout across cuts with the pins still protecting their holes. */
  (
    Zipper.regrout_segment(refractors, List.concat(pieces)),
    refractors.manuals,
  );
};

let to_segment = (~min_segment_size=?, str, ~root) =>
  read_segment(~min_segment_size?, str, ~root)
  |> Result.ok
  |> Option.map(~f=fst);

/* About five seconds of visits on the recovery examples. Check after
   each attempt (including a retry and the last key), before splicing.
   Try every blank: a temporary cut inside an item can otherwise keep
   displacing the lasting cut between items. */
let recovery_limit = 17000000;
let recover = (~limit=recovery_limit, ~observe=ignore, str, ~root) => {
  let start = TypingWork.total^;
  let within_budget = () => {
    let spent = TypingWork.total^ - start;
    observe(spent);
    spent <= limit;
  };
  open Util.Result.Syntax;
  let* read =
    read_segment(
      ~loading=true,
      ~within_budget,
      ~min_segment_size=1,
      str,
      ~root,
    );
  /* Joining the pieces is work too. */
  within_budget() ? Ok(read) : Error(Budget_exceeded);
};

/* An open quote or bracket needs typing at the caret: splicing a
   segment parsed in isolation leaves the caret after its closing quote. */
let has_balanced_delimiters = (~has_hash, s: string): bool => {
  /* Only comments need grouping into a single key. Without a hash,
     keep the ordinary graphemes without lexing and rejoining them. */
  let chars = has_hash ? keys_of(s) : Token.to_list(s);
  let stack = ref([]);
  let ok = ref(true);
  /* What closes the text that the character is in */
  let quote = ref(None);
  List.iter(
    ~f=
      c =>
        switch (c) {
        | c when quote^ == Some(c) => quote := None
        | _ when Option.is_some(quote^) => () /* Inside a quote. */
        | c when Token.is_quote_delim(c) => quote := Some(c)
        | "(" => stack := [")", ...stack^]
        | "[" => stack := ["]", ...stack^]
        | "{" => stack := ["}", ...stack^]
        | ")"
        | "]"
        | "}" =>
          switch (stack^) {
          | [top, ...rest] when String.equal(top, c) => stack := rest
          | []
          | [_, ..._] => ok := false
          }
        | _ => () /* Other keys have no closing delimiter. */
        },
    chars,
  );
  ok^ && List.is_empty(stack^) && Option.is_none(quote^);
};

/* Gate for the FastParse paste attempt (segment splice at the caret).
   Requires: caret between tokens, no incomplete tiles, Exp sort, no
   token merging at boundaries, and balanced delimiters in the clipboard.
   Unlike dev's can_fast_paste this does NOT require a top-level caret:
   the splice + remold doesn't depend on ancestors beyond the sort check,
   so nested pastes (inside parens, case arms) take the fast path too.
   Returns the first failing condition (console telemetry), or None when
   the splice is safe. */
let fast_paste_blocker =
    (~has_hash, clipboard: string, z: Zipper.t, ~root): option(string) =>
  if (String.length(clipboard) == 0) {
    Some("empty clipboard");
  } else if (z.caret != Outer || Option.is_some(Zipper.in_comment(z))) {
    Some("caret is inside a token");
  } else if (!List.is_empty(Zipper.local_missing_shards(z))) {
    Some("incomplete tiles (missing shards) at the caret");
  } else if (Relatives.sort(~root, z.relatives) != Sort.Exp) {
    Some("caret sort is not Exp");
  } else if (!has_balanced_delimiters(~has_hash, clipboard)) {
    Some("clipboard delimiters unbalanced");
  } else if (boundary_merges(clipboard, z)) {
    Some("clipboard would merge with a token at the caret boundary");
  } else {
    None;
  };

/* Fast paste: linear Menhir zip of the clipboard spliced at the caret.
   A failed attempt costs ~1ms, and a hit turns the worst paste case (a
   whole external program) into milliseconds with formatting kept
   verbatim. Error carries why the fast path lost — a gate refusal or the
   parser's bail note — so the call site can report it; the failure POLICY
   (falling back to the slower typing parser) lives there too. */
let fast_paste =
    (~blocker, clipboard: string, z: Zipper.t, ~root)
    : result(Zipper.t, string) =>
  switch (Lazy.force(blocker)) {
  | Some(why) => Error("gate refused — " ++ why)
  | None =>
    /* untrimmed: an edge linebreak is pasted text, and the gate's
       boundary check was made on these edges */
    switch (
      FastParse.parsed_of_text(
        ~materialize=Triggers.invoked_projector,
        ~collect_refractors=true,
        ~root,
        clipboard,
      )
    ) {
    | Error(why) => Error("parse bailed — " ++ why)
    | Ok({ segment, refractors }) =>
      switch (FastParse.as_typed(~place=Insert.place(z, ~root), segment)) {
      | None => Error("typed, it has other tokens")
      | Some(segment) =>
        Ok(splice(z, segment) |> Triggers.apply_refractors(refractors))
      }
    }
  };

/* Typing-parser splice paste: parse the clipboard in isolation with the
   segmented typing parser, then splice the segment and regrout. Slower
   than fast_paste's Menhir path but handles INCOMPLETE forms (flush
   let chains, dangling defs) that Menhir rejects, while producing the
   splice-shaped grout layout the partition-aware auto-indent reads as
   evidence (Test_Indentation flush pins). Sits between fast_paste and
   the char-by-char to_zipper fallback. */
let can_splice_paste = (~blocker, z: Zipper.t): bool =>
  List.is_empty(z.relatives.ancestors)
  && Option.is_none(Lazy.force(blocker));

/* Reuse a copy only where its text would be spliced even if the file
   parser refused it. Otherwise the intermediate keys matter: the `-`
   of `->` can end a type and change the forms to its right. */
let try_segment_paste =
    (~blocker=?, clipboard: string, z: Zipper.t, ~root)
    : option((Zipper.t, Segment.t)) => {
  let blocker =
    Option.value(
      blocker,
      ~default=lazy(fast_paste_blocker(~has_hash=true, clipboard, z, ~root)),
    );
  let* (cached, seg) = segment_cache^;
  /* Paste reindents the lines after each new line break. The first
     line goes at the caret, so its leading spaces must match exactly. */
  let matches =
    String.equal(cached, clipboard)
    || Option.exists(String.index(cached, '\n'), ~f=n =>
         String.is_prefix(clipboard, ~prefix=String.prefix(cached, n))
         && String.equal(prepare_clipboard(z, cached), clipboard)
       );
  if (!matches || !can_splice_paste(~blocker, z)) {
    None;
  } else {
    let+ seg = FastParse.as_typed(~place=Insert.place(z, ~root), seg);
    let (seg, _) = Segment.IDs.replace(seg);
    (splice(z, seg), seg);
  };
};

let splice_paste = (clipboard: string, z: Zipper.t, ~root): option(Zipper.t) => {
  let+ (segment, manuals) = read_segment(clipboard, ~root) |> Result.ok;
  /* A probe pasted on the operand that fills a probed hole replaces its own. */
  List.fold_right(
    manuals, ~init=splice(z, segment), ~f=((id, entry: Refractors.entry), z) =>
    ZipperBase.add_manual(~model=entry.model, id, entry.kind, z)
  );
};

let to_term = (s: string, ~root): option(Language.Exp.t) => {
  let+ seg = to_segment(s, ~root);
  let z = Zipper.unzip(seg);
  MakeTerm.from_zip_for_sem(z, ~root).term;
};
