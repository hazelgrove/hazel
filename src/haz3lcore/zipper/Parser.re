open Util.OptUtil.Syntax;
open Poly;

/* Segment cache for paste optimization. When a copy/cut captures a
   complete segment, it's cached here. On paste, if the clipboard text
   matches the cached text, we splice the segment directly instead of
   reparsing. CodeEditable caches whole selections without probes. */
let segment_cache: ref(option((string, Segment.t))) = ref(None);

/* A partial literal keeps its delimiters even when the moving end of
   the selection is outside. Its pasted indentation is still content. */
let prepare_clipboard = (z: Zipper.t, text: string): string => {
  let inside =
    switch (z.caret, z.selection.content) {
    | (Inner(_), _) => true
    | (Outer, [_]) => Zipper.has_char_selection(z)
    | (Outer, [])
    | (Outer, [_, _, ..._]) => false
    };
  if (inside
      && Option.exists(Zipper.caret_token(z), ~f=token =>
           Token.is_comment(token) || Token.is_string(token)
         )) {
    text;
  } else {
    Token.trim_leading_code_whitespace(text);
  };
};

let set_segment_cache = (seg: option(Segment.t), str: string): unit =>
  switch (seg) {
  | Some(seg) when Segment.deep_tile_complete(seg) =>
    segment_cache := Some((str, seg))
  | _ => ()
  };

/* Would splicing [text] at the caret merge with a neighboring token
   (e.g. pasting `+2` right after `x1`), as if typed there? A whole-piece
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
        Form.is_potential_token(Token.append(t, first_char))
      );
    let right =
      Option.exists(Zipper.neighbor_token(Right, z), ~f=t =>
        Form.is_potential_token(Token.append(last_char, t))
      );
    left || right;
  };
};

/* The keys that type a text. */
let keys_of = (text: string): list(string) =>
  Token.to_list(Util.StringUtil.unix_linebreaks(text));

/* Read a run of characters together when it can only lengthen a token.
   In a string, comment or quoted label this also avoids walking the
   whole rest of the program for each key after an odd quote. */
let next_keys = (z: Zipper.t, cs: list(string)) => {
  let continues =
    switch (z.caret, z.selection.content, Zipper.neighbor_token(Right, z)) {
    | (Inner(_), [], Some(t)) when Token.is_string_or_comment(t) =>
      /* A grapheme cluster can hold the closing delimiter with combining marks
         (e.g. `#️⃣`), which also breaks the token's regexp if batched. */
      let delim =
        if (Token.is_comment(t)) {
          '#';
        } else if (Token.is_string(t)) {
          '"';
        } else {
          '`';
        };
      (c => !String.contains(c, delim));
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

/* Whether the key typed last ended an operand that the next one would go on
   with, or be taken for the end of. A `)` did if it is gone from the left of the
   caret, with the `^^probe` that it completed: the `in` of `^^probe(1)in` is no
   part of the `1`. A quote did if the caret is not between quotes: another one
   opens the `"b"` of `"a""b"`. */
let ended = (~last: string, z: Zipper.t): bool =>
  z.caret == Outer
  && (
    Token.is_string_or_comment_delim(last)
    || String.equal(last, ")")
    && !
         Option.exists(
           Zipper.neighbor_token(Left, z),
           ~f=String.is_suffix(~suffix=")"),
         )
  );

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

/* Whether the first of `cs` opens a string, comment or quoted label beside an
   existing closed one of the same kind: pasting `"b"` next to `"a"` must open
   `"b"`, not swallow or skip over the quote. */
let starts_same_literal = (z: Zipper.t, cs: list(string)): bool =>
  switch (cs) {
  | [("\"" | "#" | "`") as c, ..._] when z.caret == Outer =>
    Option.exists(Zipper.neighbor_token(Left, z), ~f=t =>
      Token.closing_stringlit_or_comment(c, t)
    )
    || Option.exists(Zipper.neighbor_token(Right, z), ~f=t =>
         Token.closing_stringlit_or_comment(c, t)
       )
  | []
  | [_, ..._] => false
  };

/* Whether the first of `cs`, after `last`, is typed apart from what is before */
let is_apart = (~loading, ~last, z: Zipper.t, cs) =>
  ended(~last, z)
  || starts_same_literal(z, cs)
  || loading
  && z.caret == Outer
  && starts_trigger(cs);

/* Type the first of `cs`, after `last`, without auto_indent, so that the input
   is reproduced faithfully, with no spaces added. Also what was typed and what is
   left. */
let type_keys =
    (
      ~loading,
      ~name: string,
      ~root,
      ~last: string,
      z: Zipper.t,
      cs: list(string),
    ) => {
  let (keys, rest) = next_keys(z, cs);
  let z =
    try(
      Settle.type_text(
        ~loading,
        ~auto_indent=false,
        ~apart=is_apart(~loading, ~last, z, cs),
        [String.concat(keys)],
        z,
        ~root,
      )
    ) {
    | exn =>
      print_endline("WARN: Parser." ++ name ++ ": " ++ Exn.to_string(exn));
      None;
    };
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
      ~last="",
      ~loading=false,
      ~name,
      ~within_budget=() => true,
      ~min_segment_size,
      ~root,
      z,
      str,
    ) => {
  let rec go = (~last, settled, cuts, chars, z: Zipper.t, cs) =>
    switch (cs) {
    | _ when !within_budget() => Error(Budget_exceeded)
    | [] => Ok((settled, put_back(z, cuts)))
    | [_, ..._] =>
      switch (type_keys(~loading, ~name, ~root, ~last, z, cs)) {
      | None => Error(Typing_failed)
      | Some((next, keys, rest)) =>
        /* Let the ordinary insertion decide which delimiter this is. If
           it took in a cut, or the whole is read again, settle that key with
           its full contents. */
        let closed =
          !loading
          && String.equal(List.last_exn(keys), ")")
          && expanded(~before=z, next)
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
          go(~last, settled, cuts, chars, put_back(z, closed), cs)
        | ([], _) =>
          let chars = chars + List.length(keys);
          let last = List.last_exn(keys);
          let split =
            chars >= min_segment_size && is_blank(last)
              ? split(~root, settled, cuts, next) : None;
          switch (split) {
          | None => go(~last, settled, cuts, chars, next, rest)
          | Some((settled, cuts, z)) => go(~last, settled, cuts, 0, z, rest)
          };
        };
      }
    };
  go(~last, [], [], 0, z, keys_of(str));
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
      ~root,
      ~loading=false,
      ~was: option(Zipper.t)=?,
      ~zipper_init=Zipper.init(),
      ~last=?,
      str: string,
    )
    : option(Zipper.t) => {
  let z =
    Option.value_map(was, ~default=zipper_init, ~f=was =>
      Settle.step(~was, zipper_init, ~root)
    );
  read(
    ~last?,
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
  read_segment(
    ~loading=true,
    ~within_budget,
    ~min_segment_size=1,
    str,
    ~root,
  );
};

/* An open quote or bracket needs typing at the caret: splicing a
   segment parsed in isolation leaves the caret after its closing quote. */
let has_balanced_delimiters = (s: string): bool => {
  let chars = Token.to_list(s);
  let stack = ref([]);
  let ok = ref(true);
  /* What closes the text that the character is in */
  let quote = ref(None);
  List.iter(
    ~f=
      c =>
        switch (c) {
        | _ when quote^ == Some(c) => quote := None
        | _ when Option.is_some(quote^) => ()
        | _ when Token.is_string_or_comment_delim(c) => quote := Some(c)
        | "(" => stack := [")", ...stack^]
        | "[" => stack := ["]", ...stack^]
        | "{" => stack := ["}", ...stack^]
        | ")"
        | "]"
        | "}" =>
          switch (stack^) {
          | [top, ...rest] when String.equal(top, c) => stack := rest
          | _ => ok := false
          }
        | _ => ()
        },
    chars,
  );
  ok^ && List.is_empty(stack^) && Option.is_none(quote^);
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
  | Error(why) when root == Sort.Exp && String.contains(text, ',') =>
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
    (~place, text: string, ~root): option((Segment.t, Zipper.t => Zipper.t)) => {
  let by_typing = () => {
    let+ (segment, manuals) = read_segment(text, ~root) |> Result.ok;
    (
      segment,
      z =>
        List.fold_right(
          manuals, ~init=z, ~f=((id, entry: Refractors.entry), z) =>
          ZipperBase.add_manual(~model=entry.model, id, entry.kind, z)
        ),
    );
  };
  switch (parse_items_or_program(text, ~root)) {
  | Ok({ segment, refractors }) =>
    switch (FastParse.as_typed(~place, segment)) {
    | Some(segment) =>
      Some((segment, Triggers.apply_refractors(refractors)))
    | None => by_typing()
    }
  | Error(_) => by_typing()
  };
};

/* Whether settling after splicing [pasted] into [before] left the pasted
   pieces and their surroundings as they were: same ancestors, same pieces
   (id, form, sort, shards, children) on both sides of the caret, no probed
   hole stranded against a new grout, and no tokens joining at either seam. */
let seam_unchanged =
    (
      ~root,
      ~before: Zipper.t,
      ~before_sort: Sort.t,
      ~pasted: Segment.t,
      ~pasted_starts_trigger: bool,
      ~after: Zipper.t,
    )
    : bool => {
  let unprobed_grout = (z: Zipper.t) =>
    fun
    | Piece.Grout(g) => !Zipper.has_manual(z, g.id)
    | Tile(_)
    | Secondary(_)
    | Projector(_) => false;
  let rec same_seg = (a: Segment.t, b: Segment.t): bool =>
    phys_equal(a, b) || List.equal(same_piece, a, b)
  and same_piece = (p: Piece.t, q: Piece.t): bool =>
    phys_equal(p, q)
    || (
      switch (p, q) {
      | (Tile(t), Tile(u)) =>
        Id.equal(t.id, u.id)
        && Poly.equal(t.form, u.form)
        && Sort.equal(t.sort, u.sort)
        && List.equal(Int.equal, t.shards, u.shards)
        && List.equal(same_seg, t.children, u.children)
      | (Secondary(s1), Secondary(s2)) =>
        Id.equal(s1.id, s2.id) && Poly.equal(s1.content, s2.content)
      | (Projector(p1), Projector(p2)) =>
        Id.equal(p1.id, p2.id)
        && Poly.equal(p1.kind, p2.kind)
        && String.equal(p1.model, p2.model)
        && same_piece(p1.syntax, p2.syntax)
      | (Grout(g1), Grout(g2)) =>
        Id.equal(g1.id, g2.id) && Poly.equal(g1.shape, g2.shape)
      /* Every same-constructor pair is handled above, and listing every
         Piece.t constructor on the left keeps this exhaustive if one is added. */
      | (Tile(_) | Secondary(_) | Projector(_) | Grout(_), _) => false
      }
    );
  let same_ancestor =
      ((a: Ancestor.t, (al, ar)), (b: Ancestor.t, (bl, br))) =>
    Id.equal(a.id, b.id)
    && Poly.equal(a.form, b.form)
    && Sort.equal(a.sort, b.sort)
    && List.equal(Int.equal, fst(a.shards), fst(b.shards))
    && List.equal(Int.equal, snd(a.shards), snd(b.shards))
    && List.equal(same_seg, fst(a.children), fst(b.children))
    && List.equal(same_seg, snd(a.children), snd(b.children))
    && same_seg(al, bl)
    && same_seg(ar, br);
  let rec same_non_gap = (xs, extra, ys) =>
    switch (xs, extra, ys) {
    | ([], [], []) => true
    | (xs, [], ys) when phys_equal(xs, ys) => true
    | ([p, ...xs], extra, ys) when unprobed_grout(before, p) =>
      same_non_gap(xs, extra, ys)
    | ([], [p, ...extra], ys) when unprobed_grout(after, p) =>
      same_non_gap([], extra, ys)
    | (xs, extra, [q, ...ys]) when unprobed_grout(after, q) =>
      same_non_gap(xs, extra, ys)
    | ([p, ...xs], extra, [q, ...ys]) =>
      same_piece(p, q) && same_non_gap(xs, extra, ys)
    | ([], [p, ...extra], [q, ...ys]) =>
      same_piece(p, q) && same_non_gap([], extra, ys)
    | ([], [], [_, ..._])
    | ([_, ..._], _, [])
    | ([], [_, ..._], []) => false
    };
  /* Regrouting never puts two unprobed grouts side by side; two grouts
     separated only by secondary mean a probed hole was kept instead of filled. */
  let rec probed_grout_clash = (prev, prev_probed) =>
    fun
    | [] => false
    | [Piece.Secondary(_), ...rest] =>
      probed_grout_clash(prev, prev_probed, rest)
    | [Piece.Grout(g), ...rest] => {
        let p = Zipper.has_manual(after, g.id);
        prev && (prev_probed || p) || probed_grout_clash(true, p, rest);
      }
    | [Piece.Tile(_) | Piece.Projector(_), ...rest] =>
      probed_grout_clash(false, false, rest);
  /* Tokens touching across a seam without whitespace or owed spaces:
     Reassociate.cut_runs stops at probed tokens and join_loose does not
     open complete tiles, so check both edges directly. */
  let zero_grout =
    fun
    | Piece.Grout({ spaces: 0, _ }) => true
    | Grout(_)
    | Tile(_)
    | Secondary(_)
    | Projector(_) => false;
  let token_of = (~pasted_left=false, d: Util.Direction.t) =>
    fun
    | Some(Piece.Tile(t)) =>
      Some(
        Tile.token(
          t,
          Util.Direction.equal(d, Left) ? Tile.l_shard(t) : Tile.r_shard(t),
        ),
      )
    | Some(Piece.Projector(_)) => pasted_left ? Some("^") : None
    | Some(Piece.Grout(_) | Piece.Secondary(_))
    | None => None;
  let edge_token = (d: Util.Direction.t, seg: Segment.t) =>
    List.find(Util.Direction.equal(d, Left) ? seg : List.rev(seg), ~f=p =>
      !zero_grout(p)
    )
    |> token_of(~pasted_left=Util.Direction.equal(d, Left), d);
  let neighbor_at = (d: Util.Direction.t) => {
    let (l, r) = before.relatives.siblings;
    let z =
      switch (d) {
      | Left =>
        let last =
          List.fold(l, ~init=None, ~f=(acc, p) =>
            zero_grout(p) ? acc : Some(p)
          );
        Zipper.update_siblings(_ => (Option.to_list(last), r), before);
      | Right =>
        Zipper.update_siblings(
          _ => (l, List.drop_while(r, ~f=zero_grout)),
          before,
        )
      };
    token_of(Util.Direction.toggle(d), Zipper.generalized_neighbor(d, z));
  };
  let joins = (a, b) =>
    switch (a, b) {
    | (Some(a), Some(b)) =>
      let literal = t =>
        Token.is_string_or_comment(t) || Token.is_quoted_label(t);
      !literal(a)
      && !literal(b)
      && (
        Form.is_potential_token(Token.append(a, b))
        || !List.equal(String.equal, Form.tokens_of_run(a ++ b), [a, b])
      );
    | (None, _)
    | (Some(_), None) => false
    };
  let left_edge =
    pasted_starts_trigger ? Some("^") : edge_token(Left, pasted);
  let (l_b, r_b) = before.relatives.siblings;
  let (l_a, r_a) = after.relatives.siblings;
  let probed_hole_right =
    switch (r_b) {
    | [Piece.Grout(g), ..._] => Zipper.has_manual(before, g.id)
    | []
    | [Piece.Tile(_) | Piece.Secondary(_) | Piece.Projector(_), ..._] => false
    };
  after.caret == Outer
  && Selection.is_empty(after.selection)
  && List.equal(
       same_ancestor,
       before.relatives.ancestors,
       after.relatives.ancestors,
     )
  && same_non_gap(l_b, pasted, l_a)
  && same_non_gap(r_b, [], r_a)
  && (
    List.for_all(r_b, ~f=unprobed_grout(before))
    || Sort.equal(before_sort, Relatives.sort(~root, after.relatives))
  )
  && !probed_hole_right
  && !probed_grout_clash(false, false, l_a @ r_a)
  && !joins(neighbor_at(Left), left_edge)
  && !joins(edge_token(Right, pasted), neighbor_at(Right));
};

/* Read [text] by itself, splice its pieces at the caret, and settle once.
   Accept when settling left the pasted pieces and their surroundings as they
   were; otherwise leave the caller to type [text] in. Only what prevents
   reading [text] by itself is refused up front. */
let paste_with =
    (~read, ~ci=None, text: string, z: Zipper.t, ~root)
    : result(Zipper.t, string) => {
  let z_open =
    Option.value(Insert.open_empty_brackets(z, ~root), ~default=z);
  if (String.is_empty(text)) {
    Error("it is empty");
  } else if (z_open.caret != Outer || Zipper.has_char_selection(z_open)) {
    Error("the caret is inside a token");
  } else if (!has_balanced_delimiters(text)) {
    Error("its brackets, strings or comments are not balanced");
  } else {
    let z0 = Zipper.destroy_selection(z_open);
    let place = Insert.place(z0, ~root);
    switch (read(~place, text, ~root=place.local)) {
    | None => Error("it cannot be read by itself")
    | Some((seg, with_probes)) =>
      let spliced: Zipper.t = Zipper.insert_segment(z0, seg) |> with_probes;
      let settled =
        Settle.go(
          ~was=z_open,
          ~settled=fst(spliced.relatives.siblings),
          spliced,
          ~root,
        )
        |> Settle.trigger(~ci, ~root);
      let pasted_starts_trigger =
        String.is_prefix(text, ~prefix="^^")
        && Option.exists(String.index(text, '('), ~f=i =>
             starts_trigger(keys_of(String.prefix(text, i + 1)))
           );
      if (seam_unchanged(
            ~root,
            ~before=z0,
            ~before_sort=place.local,
            ~pasted=seg,
            ~pasted_starts_trigger,
            ~after=settled,
          )) {
        Ok(settled);
      } else {
        Error("settling changed a form or token at the seam");
      };
    };
  };
};

/* Reuse a copy only when splicing and settling it leaves its pieces and
   surroundings intact. */
let try_segment_paste =
    (~ci=None, clipboard: string, z: Zipper.t, ~root): option(Zipper.t) => {
  let* (cached, seg) = segment_cache^;
  /* Paste reindents the lines after each new line break. The first
     line goes at the caret, so its leading spaces must match exactly. */
  let matches =
    String.equal(cached, clipboard)
    || Option.exists(String.index(cached, '\n'), ~f=n =>
         String.is_prefix(clipboard, ~prefix=String.prefix(cached, n))
         && String.equal(prepare_clipboard(z, cached), clipboard)
       );
  if (!matches) {
    None;
  } else {
    let read = (~place, _, ~root as _) => {
      let+ seg = FastParse.as_typed(~place, seg);
      let (seg, _) = Segment.IDs.replace(seg);
      (seg, Fn.id);
    };
    paste_with(~read, ~ci, clipboard, z, ~root) |> Result.ok;
  };
};

let paste_apart =
    (~ci=None, text: string, z: Zipper.t, ~root): result(Zipper.t, string) =>
  paste_with(~read=read_apart, ~ci, text, z, ~root);

let to_term = (s: string, ~root): option(Language.Exp.t) => {
  let+ seg = to_segment(s, ~root);
  let z = Zipper.unzip(seg);
  MakeTerm.from_zip_for_sem(z, ~root).term;
};
