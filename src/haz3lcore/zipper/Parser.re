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
   (e.g. pasting `+2` right after `x1`), as if typed there? Used by
   stands_alone. A whole-piece selection is replaced by the paste, so its own
   edge tokens are not neighbors. A char-level selection (an edge inside a
   token) cannot be spliced over at all — replacing its pieces would drop their
   unselected characters — so it counts as a merge; Perform's Paste splits such
   a selection off (normalize_char_selection) before any path runs. */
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

/* An unprobed hole in the right trim is dropped when typing [seg] if any piece
   of [seg] supplies a right nib of the hole's shape (which fits what follows).
   Drop it before splicing so regrouting places any new hole at the caret and
   redeems any owed spaces. */
let drop_filled_right_grout = (seg: Segment.t, z: Zipper.t): Zipper.t => {
  let has_right_shape = (shape: Grout.shape) =>
    Segment.exists_deep(
      ~f=
        fun
        | Piece.Tile(t) =>
          Poly.equal(
            Nib.Shape.equal(snd(Tile.shapes(t)), Convex)
              ? Grout.Convex : Grout.Concave,
            shape,
          )
        | Projector(pr) =>
          Poly.equal(
            Nib.Shape.equal(snd(ProjectorCore.shapes(pr)), Convex)
              ? Grout.Convex : Grout.Concave,
            shape,
          )
        | Grout(_)
        | Secondary(_) => false,
      seg,
    );
  let (l, r) = z.relatives.siblings;
  let rec clean = (acc, r: Segment.t): Segment.t =>
    switch (r) {
    | [Piece.Secondary(_) as p, ...rest] => clean([p, ...acc], rest)
    | [Piece.Grout(g), ...rest]
        when !Zipper.has_manual(z, g.id) && has_right_shape(g.shape) =>
      let spaces = List.map(Grout.owed_spaces(g), ~f=Piece.secondary);
      clean(List.rev_append(spaces, acc), rest);
    | [Piece.Grout(_) | Piece.Tile(_) | Piece.Projector(_), ..._]
    | [] => List.rev_append(acc, r)
    };
  Zipper.update_siblings(_ => (l, clean([], r)), z);
};

let splice = (z: Zipper.t, seg: Segment.t): Zipper.t =>
  drop_filled_right_grout(seg, z) |> Zipper.insert_segment(_, seg);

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

/* Drop leading and trailing unprobed gap grout from a segment read in
   isolation: neither edge had real surroundings, so regrouting after splicing
   places any needed hole against the neighbors at the caret. */
let strip_edge_grout =
    (~manuals: Refractors.RefractorList.t=[], seg: Segment.t): Segment.t => {
  let is_probed = id =>
    List.exists(manuals, ~f=((pid, _)) => Id.equal(pid, id));
  let strip_leading = seg => {
    let rec go = (lead, seg) =>
      switch (seg) {
      | [Piece.Grout(g) as p, ...rest]
          when Piece.is_gap(p) && !is_probed(g.id) =>
        go(lead, rest)
      | [Piece.Secondary(_) as p, ...rest] => go([p, ...lead], rest)
      | []
      | [Piece.Grout(_) | Piece.Tile(_) | Piece.Projector(_), ..._] =>
        List.rev_append(lead, seg)
      };
    go([], seg);
  };
  let strip_trailing = seg => {
    let rec go = (trail, rev_seg) =>
      switch (rev_seg) {
      | [Piece.Grout(g) as p, ...rest]
          when Piece.is_gap(p) && !is_probed(g.id) =>
        go(trail, rest)
      | [Piece.Secondary(_) as p, ...rest] => go([p, ...trail], rest)
      | []
      | [Piece.Grout(_) | Piece.Tile(_) | Piece.Projector(_), ..._] =>
        List.rev_append(rev_seg, trail)
      };
    go([], List.rev(seg));
  };
  seg |> strip_leading |> strip_trailing;
};

/* The text read by itself, and how to put its probes into a zipper that has
   it. FastParse reads whole programs and items, by far the fastest. What it
   refuses, such as a `let` without its body, the typing parser reads. */
let read_apart =
    (~place, text: string, ~root): option((Segment.t, Zipper.t => Zipper.t)) => {
  let by_typing = () => {
    let+ (segment, manuals) = read_segment(text, ~root) |> Result.ok;
    /* A probe pasted on the operand that fills a probed hole replaces its own. */
    (
      strip_edge_grout(~manuals, segment),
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
      Some((
        strip_edge_grout(segment),
        Triggers.apply_refractors(refractors),
      ))
    | None => by_typing()
    }
  | Error(_) => by_typing()
  };
};

/* Walk [seg] to see whether any code token right before a hole (or at the end
   of [seg]) can join [r]: typing that token before [r] merges them and the
   following blank splits them via Insert.split, shifting the hole or turning a
   space into an owed space. Only top-level pieces and children of incomplete
   tiles face [r] while typing. */
let merges_right_at_hole_or_end = (seg: Segment.t, z: Zipper.t): bool => {
  let z =
    Zipper.destroy_selection(z)
    |> Zipper.update_siblings(((l, r)) =>
         (l, List.drop_while(r, ~f=Piece.is_gap))
       );
  switch (Zipper.neighbor_token(Right, z)) {
  | None => false
  | Some(r) =>
    let joins = tok => Form.is_potential_token(Token.append(tok, r));
    let rec go = (last, seg) =>
      switch (seg) {
      | [] => (false, last)
      | [Piece.Grout(_), ...rest] =>
        if (Option.exists(last, ~f=joins)) {
          (true, None);
        } else {
          go(None, rest);
        }
      | [Piece.Secondary(_), ...rest] => go(last, rest)
      | [Piece.Projector(_), ...rest] => go(None, rest)
      | [Piece.Tile(t), ...rest] =>
        /* Check inside incomplete tiles, whose children are still open to [r]
           until closed, and after each tile's last shard. */
        let hit =
          !Tile.is_complete(t)
          && List.exists(t.children, ~f=child => fst(go(None, child)));
        if (hit) {
          (true, None);
        } else {
          go(Some(Tile.token(t, Tile.r_shard(t))), rest);
        };
      };
    let (hit, last) = go(None, seg);
    hit || Option.exists(last, ~f=joins);
  };
};

/* Insert.insert_at_caret moves a concave grout immediately left of the caret
   past a leading linebreak or comment. */
let moves_left_grout = (text: string, z: Zipper.t): bool =>
  switch (
    Siblings.neighbor(Left, Zipper.destroy_selection(z).relatives.siblings)
  ) {
  | Some(Piece.Grout({ shape: Concave, _ })) =>
    String.is_prefix(text, ~prefix=Token.linebreak)
    || String.is_prefix(text, ~prefix="#")
  | Some(Grout({ shape: Convex, _ }) | Tile(_) | Secondary(_) | Projector(_))
  | None => false
  };

let is_unprobed_gap = (z: Zipper.t, p: Piece.t): bool =>
  Piece.is_gap(p) && !Zipper.has_manual(z, Piece.id(p));

/* Typing `^^fold(...)` before a probed token that joins `^` (e.g. `¦^^probe(a)`)
   temporarily merges `^^fold` with `a`, stealing `a`'s probe ID when `(` splits
   them and turning it into a probed hole. */
let right_probed_joins_trigger = (z: Zipper.t): bool => {
  let z = Zipper.destroy_selection(z);
  let (_, r) = z.relatives.siblings;
  switch (List.drop_while(r, ~f=is_unprobed_gap(z))) {
  | [Piece.Tile(t), ..._]
      when
        Zipper.has_manual(z, t.id)
        && Form.is_potential_token(
             Token.append("^", Tile.token(t, Tile.l_shard(t))),
           ) =>
    true
  | [Piece.Tile(_) | Grout(_) | Secondary(_) | Projector(_), ..._]
  | [] => false
  };
};

/* Whether the caret touches a probed hole (across any unprobed gap on the
   right): which operand receives the probe depends on the key-by-key typing
   sequence (e.g. a left unprobed grout, brackets, or a pasted trigger). */
let has_probed_hole_at_caret = (z: Zipper.t): bool => {
  let z = Zipper.destroy_selection(z);
  let (l, r) = z.relatives.siblings;
  let probed_grout =
    fun
    | Piece.Grout(g) => Zipper.has_manual(z, g.id)
    | Tile(_)
    | Secondary(_)
    | Projector(_) => false;
  Option.exists(List.last(l), ~f=probed_grout)
  || Option.exists(
       List.hd(List.drop_while(r, ~f=is_unprobed_gap(z))),
       ~f=probed_grout,
     );
};

/* THE CONDITION for putting a text in as one piece, and all of it: the text
   stands by itself, that is, neither it nor what is around the caret would be
   read otherwise for being typed next to the other. Then what it reads as by
   itself can go in at the caret, and settling there gives what typing it
   does (the law in Test_Paste). Whether a form around the caret is open or
   closed makes no difference, nor how deep the caret is.

   A text does not stand by itself if
   - the caret is inside a token, which the text splits. Not so for `[]`, `()`
     and `{}`: only the brackets are left of those, so they are opened first;
   - the caret is where no expression goes, as the text is read as one;
   - it closes a bracket, string or comment that it did not open, or leaves one
     open that would take in what follows;
   - it has a word that a form around the caret waits for, or that matches a
     non-bracket closing delimiter of the parent form, or that glues onto a
     non-bracket multidelimiter flush at the caret's right;
   - its first or last token (or a token before a hole) joins with the one
     beside it;
   - a concave grout on the left moves past its leading linebreak or comment,
     or a probed hole or probed token at the caret interacts with typing it;
   - it has a `|` outside its own `case`s while the caret is in one, or a `;`
     or loose `in` while the caret is in a module.

   Gives the zipper to put it in, the text read, and its probes. */
let stands_alone =
    (~read=read_apart, text: string, z: Zipper.t, ~root)
    : result((Zipper.t, Segment.t, Zipper.t => Zipper.t), string) => {
  let z = Option.value(Insert.open_empty_brackets(z, ~root), ~default=z);
  let place = Insert.place(z, ~root);
  if (String.is_empty(text)) {
    Error("it is empty");
  } else if (z.caret != Outer) {
    Error("the caret is inside a token");
  } else if (place.local != Sort.Exp) {
    Error("the caret is not at an expression");
  } else if (!has_balanced_delimiters(text)) {
    Error("its brackets, strings or comments are not balanced");
  } else if (may_close_open_tile(text, z)) {
    Error("a form at the caret may wait for part of it");
  } else if (boundary_merges(text, z)) {
    Error("it joins with a token beside it");
  } else if (moves_left_grout(text, z)) {
    Error("a missing operator at the caret moves past it");
  } else if (has_probed_hole_at_caret(z)) {
    Error("a probed hole at the caret waits to be filled");
  } else {
    let in_case = Lazy.force(place.in_case);
    let in_module = place.parent == Sort.Mod || place.parent == Sort.Sig;
    /* Typing a `case ... end` before a bare `|` promotes that `|` into a
       1-shard Rule while the `case` is temporarily open, and Segment's
       keep_forms keeps it a Rule after `end` closes the `case`. */
    let right_has_bar =
      lazy(
        List.exists(
          snd(Zipper.destroy_selection(z).relatives.siblings),
          ~f=
            fun
            | Piece.Tile(t) => Tile.has_label(t, ["|"])
            | Grout(_)
            | Secondary(_)
            | Projector(_) => false,
        )
      );
    /* A non-bracket delimiter that the parent form closes with (e.g. `in` of
       `let`, `end` of `case`) can be matched by a loose or incomplete tile in
       the pasted text. And a non-bracket multidelimiter flush at the caret's
       right is temporarily broken open if any pasted token can glue onto it
       while typing. */
    let parent_closers =
      switch (Ancestors.parent(z.relatives.ancestors)) {
      | None => []
      | Some(a) =>
        let lbl = Ancestor.label(a);
        List.filter_map(snd(a.shards), ~f=i =>
          List.nth(lbl, i)
          |> Option.filter(~f=w => !Token.is_closing_bracket(w))
        );
      };
    let at_caret =
      switch (
        Zipper.generalized_neighbor(Right, Zipper.destroy_selection(z))
      ) {
      | Some(Tile(t)) when Tile.is_multidelimiter(t) =>
        Piece.token_of(Tile(t))
        |> Option.filter(~f=w => !Token.is_closing_bracket(w))
      | Some(Tile(_) | Grout(_) | Secondary(_) | Projector(_))
      | None => None
      };
    let closers = Option.to_list(at_caret) @ parent_closers;
    let read_otherwise = (t: Tile.t) =>
      List.exists(closers, ~f=word =>
        Tile.has_label(t, [word])
        || !Tile.is_complete(t)
        && List.exists(Tile.right_missing_shards(t), ~f=shard =>
             Tile.has_label(shard, [word])
           )
      )
      || Option.exists(at_caret, ~f=word =>
           List.exists(Tile.effective_label(t), ~f=tok =>
             Form.is_potential_token(Token.append(tok, word))
           )
         )
      || in_case
      && Tile.has_label(t, ["|"])
      || !in_case
      && Tile.is_case(t)
      && Lazy.force(right_has_bar)
      || in_module
      && (
        Tile.has_label(t, [";"])
        && t.sort == Exp
        || Tile.has_label(t, ["in"])
      );
    let has_read_otherwise =
      Segment.exists_deep(
        ~f=
          fun
          | Piece.Tile(t) => read_otherwise(t)
          | Grout(_)
          | Secondary(_)
          | Projector(_) => false,
      );
    let has_projector =
      Segment.exists_deep(
        ~f=
          fun
          | Piece.Projector(_) => true
          | Tile(_)
          | Grout(_)
          | Secondary(_) => false,
      );
    switch (read(~place, text, ~root=Exp)) {
    | None => Error("it cannot be read by itself")
    | Some((seg, _)) when merges_right_at_hole_or_end(seg, z) =>
      Error(
        "a token before a hole or its end joins with a token to its right",
      )
    | Some((seg, _))
        when right_probed_joins_trigger(z) && has_projector(seg) =>
      Error("a trigger interacts with a probe to the right of the caret")
    | Some((seg, _)) when has_read_otherwise(seg) =>
      Error("a form at the caret changes how it is read")
    | Some((seg, with_probes)) => Ok((z, seg, with_probes))
    };
  };
};

/* Reuse a copy only where its text stands by itself at the caret. */
let try_segment_paste =
    (clipboard: string, z: Zipper.t, ~root): option(Zipper.t) => {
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
      (strip_edge_grout(seg), Fn.id);
    };
    switch (stands_alone(~read, clipboard, z, ~root)) {
    | Ok((z, seg, _)) => Some(splice(z, seg))
    | Error(_) => None
    };
  };
};

let paste_apart =
    (text: string, z: Zipper.t, ~root): result(Zipper.t, string) =>
  stands_alone(text, z, ~root)
  |> Result.map(~f=((z, seg, with_probes)) => splice(z, seg) |> with_probes);

let to_term = (s: string, ~root): option(Language.Exp.t) => {
  let+ seg = to_segment(s, ~root);
  let z = Zipper.unzip(seg);
  MakeTerm.from_zip_for_sem(z, ~root).term;
};
