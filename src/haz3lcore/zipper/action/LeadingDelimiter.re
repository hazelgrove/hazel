/* A typed leading delimiter dedents its line.
 *
 * Indentation.re keeps a line inside the block it is typed in until a
 * delimiter is actually typed (pending delimiters come last), so Enter
 * puts the caret at the block's level. When typing then makes the first
 * token of a line a delimiter of an enclosing tile (`in`, `end`, `then`,
 * `else`, a closing paren or bracket, a case rule's `|` once its `=>` is
 * typed, a tuple or list's `,`), that line moves to the level
 * Indentation.re gives it: the enclosing tile's level (for `,`, its
 * elements' level). Lines typed after it follow from there.
 *
 * Only lines whose leading delimiter changes with this edit move, so a
 * line the user has re-indented by hand is not moved back on the next
 * keystroke. That includes a delimiter going away: typing `input` at the
 * start of a line makes `in` a delimiter for one keystroke, and the
 * line returns to the block's level when it becomes `inp`. With auto_reindent
 * off only the caret line is targeted. Comment rows follow their opening row. */

/* The first token of a line, when it is a delimiter of a tile that
   started before it: (tile id, shard index). */
type key = option((Id.t, int));

let is_delimiter = (t: Tile.t, shard: int): bool =>
  switch (t.shards) {
  | [] => false
  | [first, ..._] when shard != first => true
  | [_, ..._] => Tile.is_comma(t) || Indentation.is_rule_delimiter(t)
  };

/* Each linebreak's line's first token (textual order through tiles:
   shard 0, child 0, shard 1, ...). Grout is not typed, so it is
   skipped; blank lines and lines starting with anything else map to
   None. Record each opening line's indentation on the same walk. */
let first_tokens = (~opening=(_, _) => (), seg: Segment.t): Id.Map.t(key) => {
  let indent = ref(0);
  let leading = ref(true);
  let map = ref(Id.Map.empty);
  let open_lb = ref(None);
  let see = (k: key) => {
    leading := false;
    switch (open_lb^) {
    | Some(id) =>
      map := Id.Map.set(map^, ~key=id, ~data=k);
      open_lb := None;
    | None => ()
    };
  };
  let piece = (p: Piece.t) =>
    switch (p) {
    | Secondary(w) when Secondary.is_linebreak(w) =>
      see(None);
      open_lb := Some(w.id);
      leading := true;
      indent := 0;
    | Secondary(w) when Secondary.is_space(w) =>
      if (leading^) {
        incr(indent);
      }
    | Grout(_) => ()
    | Tile(t) =>
      if (Tile.is_multidelimiter(t) || Tile.is_comma(t)) {
        opening(t.id, indent^);
      }
    | Secondary({ content: Comment(text), _ }) =>
      /* An opener after the closing # is on the comment's last row. */
      Option.iter(String.rsplit2(text, ~on='\n'), ~f=((_, row)) =>
        indent := Token.leading_spaces(row)
      );
      see(None);
    | Secondary({ content: Whitespace(_), _ })
    | Projector(_) => see(None)
    };
  Indentation.iter_layout(
    ~piece,
    ~shard=
      (t, index) =>
        if (leading^) {
          see(is_delimiter(t, index) ? Some((t.id, index)) : None);
        },
    seg,
  );
  see(None);
  map^;
};

/* Normal typing inside a token cannot change a leading delimiter.
   Inspect both sides of the edit: an opener or a completed rule can
   change a delimiter on a distant line. Skip whitespace and grout so
   deleting whitespace after a leading delimiter (merging `in ¦x` or
   `in\n¦x` into `inx`) still sees the delimiter. At a child boundary
   the neighboring shard is in the parent, outside the siblings. */
let touches_delimiter = (z: Zipper.t) => {
  let content = (p: Piece.t) =>
    switch (p) {
    | Secondary({ content: Whitespace(_), _ })
    | Grout(_) => false
    | Tile(_)
    | Secondary({ content: Comment(_), _ })
    | Projector(_) => true
    };
  let candidate = (p: option(Piece.t)) =>
    switch (p) {
    | Some(Tile(t)) => Tile.is_multidelimiter(t) || Tile.is_comma(t)
    | Some(Grout(_) | Secondary(_) | Projector(_)) => false
    | None => !List.is_empty(z.relatives.ancestors)
    };
  let (l, r) = z.relatives.siblings;
  !Selection.is_empty(z.selection)
  || candidate(
       List.fold(l, ~init=None, ~f=(last, p) =>
         content(p) ? Some(p) : last
       ),
     )
  || candidate(List.find(r, ~f=content));
};

/* Undo a clamped shift only if the same comment is moving back and
   its contents have not been edited in the meantime. Keep clamped
   entries for comments that did not move on this edit, so an unrelated
   delimiter edit elsewhere does not drop them. */
let follow_comments = (~before_seg, z: Zipper.t) => {
  let clamped = ref(z.clamped_comments);
  let shift = (id, delta, text) => {
    let move = Token.shift_continuation_rows;
    let rest =
      List.filter(clamped^, ~f=((other, _, _)) => !Id.equal(id, other));
    if (delta < 0) {
      let shifted = move(delta, text);
      clamped :=
        String.equal(move(- delta, shifted), text)
          ? rest : [(id, delta, text), ...rest];
      shifted;
    } else {
      let prev =
        List.find(clamped^, ~f=((other, _, _)) => Id.equal(id, other));
      clamped := rest;
      switch (prev) {
      | Some((_, d, original))
          when d == - delta && String.equal(move(d, original), text) => original
      | Some(_)
      | None => move(delta, text)
      };
    };
  };
  let z = LocalReformat.follow_comments_seg(~shift, ~before_seg, z);
  {
    ...z,
    clamped_comments: clamped^,
  };
};

type edit =
  | Typing
  | Deletion
  | Paste
  | Completion;

/* Backspace on inp forms in at the caret. Backspace on the y of
   yin leaves both letters to the right, so it only exposes in. */
let corrected = (z: Zipper.t, (id, index)) => {
  let side: Util.Direction.t =
    switch (z.caret) {
    | Inner(_) => Right
    | Outer => Left
    };
  switch (Zipper.generalized_neighbor(side, z)) {
  | Some(Tile(t)) =>
    Id.equal(id, t.id) && List.mem(t.shards, index, ~equal=Int.equal)
  | _ => false
  };
};

/* Share one level map with the optional completion reformat. Only the
   region trigger owns new lines in a paste; its first line often starts
   at a linebreak already in the buffer. Deletion can reopen a tile but
   merely exposing an existing delimiter should not move it. */
let after_edit =
    (~enabled: bool, ~edit: edit, ~before: Zipper.t, z: Zipper.t): Zipper.t => {
  let check_leading =
    switch (edit) {
    | Completion
    | Paste => true
    | Typing
    | Deletion => touches_delimiter(before) || touches_delimiter(z)
    };
  if (!enabled && !check_leading) {
    z;
  } else {
    let before = Zipper.unselect_and_zip(before);
    let full = Zipper.unselect_and_zip(z);
    let openings = ref(Id.Map.empty);
    let opening = (id, indent) =>
      if (!enabled) {
        openings := Id.Map.set(openings^, ~key=id, ~data=indent);
      };
    let changed =
      if (!check_leading) {
        Id.Map.empty;
      } else {
        let old = first_tokens(before);
        let current = first_tokens(~opening, full);
        Id.Map.filteri(current, ~f=(~key as lb, ~data as k) =>
          switch (k, Id.Map.find(old, lb)) {
          | (Some(_), None) when Poly.equal(edit, Paste) => false
          | (Some(key), was) =>
            !Poly.equal(was, Some(k))
            && (!Poly.equal(edit, Deletion) || corrected(z, key))
          | (None, Some(Some(_))) => true
          | (None, Some(None) | None) => false
          }
        );
      };
    /* A newly completed form may pair with a closer many rows away. */
    let changed =
      if (enabled || Id.Map.is_empty(changed)) {
        changed;
      } else {
        switch (LocalReformat.governing_lb(z)) {
        | None => Id.Map.empty
        | Some(id) =>
          Id.Map.filteri(changed, ~f=(~key, ~data as _) => Id.equal(key, id))
        };
      };
    /* A lost delimiter left its line at the enclosing level. That
       temporary indentation cannot be evidence of a sibling partition,
       even when the previous line was the opener itself. */
    let lost = Id.Map.filter(changed, ~f=Option.is_none);
    let opening_indent = (id, level) =>
      Id.Map.find(openings^, id) |> Option.value(~default=level);
    let levels =
      lazy(
        Indentation.level_map(
          ~ignore_indent=Id.Map.mem(lost),
          ~opening_indent,
          full,
        )
      );
    let updated =
      LocalReformat.go_with_seg(
        ~before=LocalReformat.snapshot_seg(~enabled, before),
        ~full,
        ~levels,
        z,
      );
    if (Id.Map.is_empty(changed)) {
      phys_equal(updated, z)
        ? z : LocalReformat.follow_comments_seg(~before_seg=full, updated);
    } else {
      let targets =
        Id.Map.filter_mapi(changed, ~f=(~key as lb, ~data as _) =>
          Id.Map.find(Lazy.force(levels), lb)
        );
      ZipperBase.MapSegment.go(
        LocalReformat.set_lb_indents(targets),
        updated,
      )
      |> follow_comments(~before_seg=full);
    };
  };
};
