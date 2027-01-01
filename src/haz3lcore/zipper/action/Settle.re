open Util;

/* Whether the token to the right of the caret opens a form of several
 * delimiters, or is a delimiter that a form around the caret is missing, or has
 * later only (the first `then` of `if a then b then c`, when its `h` is typed
 * again): see Zipper.reopen_pair. Asks
 * the tile, not the token: `<=` is a leading delimiter to Form.Expansion,
 * but of a form with no other delimiter. */
let at_form_delimiter = (z: Zipper.t): bool =>
  switch (Siblings.neighbor(Right, z.relatives.siblings)) {
  | None
  | Some(Grout(_) | Secondary(_) | Projector(_)) => false
  | Some(Tile(t)) =>
    switch (Tile.label(t)) {
    | [] => false
    | [token] =>
      String.equal(token, "->")
      || Option.is_some(Zipper.find_missing_shard(token, z))
      || Option.exists(Zipper.next_delimiter(z), ~f=String.equal(token))
    | [_, _, ..._] => Tile.has_end(Left, t)
    }
  };

/* What is selected is code, but a suggestion is only shown. */
let selected_code = (z: Zipper.t): Segment.t =>
  Zipper.clear_buffer(z).selection.content;

let program = (z: Zipper.t): Segment.t =>
  Relatives.zip(~sel=selected_code(z), z.relatives);

/* Put together, with the delimiters that lost their form set free (the `=`,
 * where the `let` before it became `letter`), molded and grouted around the
 * caret. New holes go to the `d` side of it. */
let around_caret =
    (
      ~grout_id=?,
      ~deleted=false,
      ~was: Segment.t,
      ~settled,
      ~d: Direction.t,
      z: Zipper.t,
      ~root,
    )
    : Zipper.t => {
  let z =
    switch (z.caret) {
    /* Only a delimiter there can have a form to join: a character may have just
       broken one on the way to another token (the `2` of `1 + 2 in`, typed right
       before the `in`), and its form would then take a later token instead. But
       what a deletion breaks stays broken: with the `in` of `1 in y in 2` joined
       to the `y`, the `let` takes the other. */
    | Inner(_) => deleted || at_form_delimiter(z) ? Zipper.rescan(z) : z
    | Outer => Zipper.rescan(z)
    };
  Zipper.settle(~grout_id?, ~was, ~settled, ~root, ~d, z);
};

/* A deletion may have removed one side of a hole. Test
   whether the tokens now join across it. Never cross a typed space. */
let without_gap = (~was, z: Zipper.t) => {
  /* Only an old gap can have lost a neighbor. Introduce, for
     example, puts the caret at a new hole inside Wrap(?). */
  let gap = p =>
    Piece.is_gap(p)
    && !Zipper.has_manual(z, Piece.id(p))
    && List.exists(Segment.holes(was), ~f=(g: Grout.t) =>
         Id.equal(g.id, Piece.id(p))
       );
  let (l, r) = z.relatives.siblings;
  switch (Siblings.neighbors((l, r))) {
  | (Some(p), _) when gap(p) =>
    Zipper.update_siblings(_ => (List.drop_last_exn(l), r), z)
  | (_, Some(p)) when gap(p) =>
    Zipper.update_siblings(_ => (l, List.tl_exn(r)), z)
  | _ => z
  };
};

/* Not `^x` */
let is_symbol = (t: Token.t): bool =>
  Token.is_potential_operator(fst(Token.split_nth(t, 1)));

/* The tokens that touch at the caret on its `d` side, the nearest first: the
 * symbols, and the word on their right, if any. Insert has already
 * decided whether to extend a word on the left: in ^^probe(1).x it
 * ended at the invocation's closing bracket. A hole that only stands
 * for a missing operand or operator does not keep symbols apart. */
let rec touching = (d: Direction.t, z: Zipper.t): list(Token.t) =>
  switch (Relatives.pop(d, z.relatives)) {
  | None => []
  | Some((p, relatives)) =>
    let rest = () =>
      touching(
        d,
        {
          ...z,
          relatives,
        },
      );
    switch (Piece.token_of(p)) {
    | Some(t) when is_symbol(t) =>
      Insert.symbolic_edge(d, t, z) ? [] : [t, ...rest()]
    | Some(t) when Direction.equal(d, Right) && Token.is_potential_operand(t) => [
        t,
      ]
    | None when Piece.is_gap(p) && !Zipper.has_manual(z, Piece.id(p)) =>
      rest()
    | Some(_)
    | None => []
    };
  };

/* Delete the next `n` tokens and the holes before each. */
let rec delete_tokens = (n: int, z: Zipper.t): option(Zipper.t) =>
  if (n == 0) {
    Some(z);
  } else {
    let is_token = Option.is_some(Zipper.neighbor_token(Right, z));
    Option.bind(
      Zipper.delete(Right, z),
      ~f=delete_tokens(is_token ? n - 1 : n),
    );
  };

/* Of two ways to cut the same run, the length of the tokens that they begin
 * with alike, and what each has instead of the other. The word at the end
 * stays too, if there is one, so that it keeps its id and its form: no symbol
 * typed before it joins it. */
let difference =
    (olds: list(Token.t), news: list(Token.t))
    : (int, list(Token.t), list(Token.t)) => {
  let rec go = (kept, olds, news) =>
    switch (olds, news) {
    | ([old, ...olds], [new_, ...news]) when String.equal(old, new_) =>
      go(kept + Token.length(old), olds, news)
    | _ => (kept, olds, news)
    };
  let (kept, olds, news) = go(0, olds, news);
  switch (List.rev(olds), List.rev(news)) {
  | ([old, ...olds], [new_, ...news])
      when String.equal(old, new_) && List.for_all(news, ~f=is_symbol) => (
      kept,
      List.rev(olds),
      List.rev(news),
    )
  | _ => (kept, olds, news)
  };
};

/* A single key in a paste or load must be ready for the next one
 * before the whole reading runs. Retype across an incomplete form
 * here: a second `=` across the hole in `let x =` takes its first
 * one away, and `<` after `+@` opens a type application. */
let recut = (~d: Direction.t, z: Zipper.t, ~root): Zipper.t => {
  let (left, right) = (List.rev(touching(Left, z)), touching(Right, z));
  let tokens = left @ right;
  let is_run =
    switch (tokens) {
    | [] => false
    | [t] => is_symbol(t)
    | [_, _, ..._] => List.exists(tokens, ~f=is_symbol)
    };
  let wanted = is_run ? Form.tokens_of_run(String.concat(tokens)) : tokens;
  /* Reassociate joins the number with its first tile's id. Retyping
     the minus here would only split the number again and lose that id. */
  if (List.equal(String.equal, tokens, wanted)
      || (
        switch (wanted) {
        | [word] => Token.has_negative_exponent(word)
        | _ => false
        }
      )) {
    z;
  } else {
    let length = List.sum((module Int), ~f=Token.length);
    let (kept, olds, news) = difference(tokens, wanted);
    let into_token =
      switch (z.caret) {
      | Inner(i) => i + 1
      | Outer => 0
      };
    let type_ = ((was, z), char) =>
      Insert.go(~auto_indent=false, char, z, ~root)
      |> Option.map(~f=z => {
           let z = around_caret(~was, ~settled=[], ~d=Right, z, ~root);
           (program(z), z);
         });
    let recut = {
      open OptUtil.Syntax;
      let* start =
        Zipper.move_over(
          Left,
          length(left) - kept,
          {
            ...z,
            caret: Outer,
          },
        );
      let* start = delete_tokens(List.length(olds), start);
      let* (_, typed) =
        OptUtil.fold_left_opt(
          type_,
          List.concat_map(news, ~f=t =>
            String.equal(t, "@<") ? [t] : Token.to_list(t)
          ),
          (program(z), start),
        );
      let+ z =
        Zipper.move_over(
          Left,
          kept + length(news) - length(left) - into_token,
          typed,
        );
      /* A hole goes to the `d` side of the caret, as in go. */
      switch (d, z.caret, Siblings.neighbor(Left, z.relatives.siblings)) {
      | (Right, Outer, Some(p)) when Piece.is_gap(p) =>
        Zipper.move(Left, z) |> Option.value(~default=z)
      | (Left | Right, Outer | Inner(_), _) => z
      };
    };
    /* With a number before a symbol (cut the space in `1 ./x`),
       difference may have to retype even the unchanged final word. */
    switch (recut) {
    | None => z
    | Some(typed) => Reassociate.preserve_ids(~was=z, `Recut, typed)
    };
  };
};

/* Merge adjacent tokens, if possible, before settling the edit. */
let merging =
    (~grout_id=?, ~deleted, ~was: Segment.t, ~settled, ~d, z: Zipper.t, ~root)
    : Zipper.t => {
  let seam = deleted ? without_gap(~was, z) : z;
  (
    switch (Insert.will_merge(seam)) {
    | Some(_) =>
      seam
      |> Insert.merge_or_noop(~root)
      |> Insert.read_on(~root)
      |> around_caret(~deleted, ~was, ~settled, ~d=Left, ~root)
    | None =>
      around_caret(
        ~grout_id?,
        ~deleted,
        ~was,
        ~settled,
        ~d,
        Insert.read_on(z, ~root),
        ~root,
      )
    }
  )
  |> recut(~d, ~root);
};

/* Settle with nothing selected, and select again what is left of what was. */
let around_selection =
    (~was: Segment.t, z: Zipper.t, ~reassociate, ~root): Zipper.t => {
  let { selection, caret, _ }: Zipper.t = z;
  let z: Zipper.t =
    {
      ...z,
      caret: Outer,
      selection: Selection.empty,
      relatives: Relatives.prepend(Right, selection.content, z.relatives),
    }
    |> around_caret(~was, ~settled=[], ~d=Left, ~root)
    |> reassociate;
  /* Words and symbols can split or join, and a space can become a
     hole or come back out of one. An empty pair formed at the edge
     still stands for one selected bracket. */
  let width = (p: Piece.t) =>
    switch (p) {
    | Grout(g) => g.spaces
    | Tile(t) =>
      let token = Tile.token(t, Tile.l_shard(t));
      Token.is_potential_operator(token) || Token.is_potential_operand(token)
        ? Token.length(token) : 1;
    | Secondary(_)
    | Projector(_) => 1
    };
  let rec length = (n, old) =>
    switch (Siblings.pop(Right, old)) {
    | None => n
    | Some((p, rest)) => length(n + width(p), rest)
    };
  let rec take = (n, rs, acc) =>
    switch (n > 0 ? Relatives.pop(Right, rs) : None) {
    | None => (rs, Segment.reassemble(List.rev(acc)))
    | Some((p, rest)) when Piece.is_gap(p) && List.is_empty(acc) =>
      take(n, Relatives.push(Left, p, rest), acc)
    | Some((p, rest)) => take(n - width(p), rest, [p, ...acc])
    };
  let (relatives, content) =
    take(length(0, ([], selection.content)), z.relatives, []);
  {
    ...z,
    caret,
    selection: {
      ...selection,
      content,
    },
    relatives,
  };
};

/* A bracket and a hole can stand between two others that now belong together
   (the `(` typed into `f(g)`, until its `)` comes). Two with nothing else
   between are an empty pair, which is one token however it was typed. */
let close_empty_pairs = (z: Zipper.t): Zipper.t =>
  Zipper.MapPiece.go(
    fun
    | Tile({ children: [[Grout(hole) as p]], sort, _ } as t)
        when
          Tile.is_complete(t)
          && Piece.is_gap(p)
          && Token.is_opening_bracket(Tile.token(t, 0))
          && !Zipper.has_manual(z, hole.id) => {
        let (form, sort) =
          Form.classify_label(sort, [String.concat(Tile.label(t))]);
        let token: Piece.t =
          Tile({
            ...t,
            form,
            sort,
            shards: [0],
            children: [],
          });
        [token];
      }
    | (Tile(_) | Grout(_) | Secondary(_) | Projector(_)) as p => [p],
    z,
  );

let settle =
    (
      ~is_step: bool,
      ~was: Zipper.t,
      ~settled: Segment.t=[],
      ~d: Direction.t=Right,
      ~merge_tokens=true,
      ~grout_id=?,
      ~deleted=false,
      z: Zipper.t,
      ~root: Sort.t,
    )
    : Zipper.t =>
  if (phys_equal(z.relatives, was.relatives)
      && List.equal(phys_equal, selected_code(z), selected_code(was))
      /* Losing its probe can make an operand hole redundant even
         when no piece has changed. */
      && (
        phys_equal(was.refractors.manuals, z.refractors.manuals)
        || List.is_empty(was.refractors.manuals)
        || List.for_all(Segment.holes(program(z)), ~f=(g: Grout.t) =>
             !Zipper.has_manual(was, g.id) || Zipper.has_manual(z, g.id)
           )
      )) {
    z;
  } else {
    /* Removing a probe invocation exposes its argument to a neighbor.
       Keep the two tokens distinct, whether pasted or typed. Regrouting
       supplies the missing operator when one is needed. */
    let merge_tokens =
      merge_tokens
      && (
        phys_equal(was.refractors.manuals, z.refractors.manuals)
        || List.is_empty(z.refractors.manuals)
      );
    let deleted = deleted || !List.is_empty(selected_code(was));
    let was = program(was);
    let reassociate = z =>
      is_step ? z : Reassociate.go(~was, ~join=merge_tokens, ~root, z);
    switch (selected_code(z)) {
    | [_, ..._] => around_selection(~was, z, ~reassociate, ~root)
    | [] =>
      let selection = z.selection;
      let local =
        merge_tokens
          ? merging(~grout_id?, ~deleted)
          : around_caret(~grout_id?, ~deleted);
      let z =
        {
          ...z,
          selection: Selection.empty,
        }
        |> local(~was, ~settled, ~d, ~root)
        |> reassociate;
      {
        ...z,
        selection,
      };
    };
  };

let go = settle(~is_step=false);
let step = (~was, z, ~root) => settle(~is_step=true, ~was, z, ~root);

let trigger =
    (~on_projector=?, ~loading=false, ~ci=None, z: Zipper.t, ~root): Zipper.t =>
  if (!Selection.is_empty(z.selection)) {
    z;
  } else {
    let expanded = Triggers.insert(~on_projector?, ~ci, z);
    loading ? step(~was=z, expanded, ~root) : go(~was=z, expanded, ~root);
  };

/* Whether the key typed last ended an operand that the next one would go on
   with, or be taken for the end of. A `)` did if it is gone from the left of the
   caret, with the `^^probe` that it completed: the `in` of `^^probe(1)in` is no
   part of the `1`. A quote did if the caret is not between quotes: another one
   opens the `"b"` of `"a""b"`. */
let ended_operand = (~last: string, z: Zipper.t): bool =>
  Poly.(z.caret == Outer)
  && (
    Token.is_string_or_comment_delim(last)
    || String.equal(last, ")")
    && !
         Option.exists(
           Zipper.neighbor_token(Left, z),
           ~f=String.is_suffix(~suffix=")"),
         )
  );

let type_text =
    (
      ~loading=false,
      ~was: option(Zipper.t)=?,
      ~auto_indent=true,
      ~apart=false,
      ~defer_triggers=false,
      ~on_projector=?,
      cs,
      z: Zipper.t,
      ~root,
    )
    : option(Zipper.t) => {
  let rec type_keys = (~apart, z, cs) =>
    switch (cs) {
    | [] => Some(z)
    | [c, ...rest] =>
      /* A direct tail call keeps long restores off the JS stack. */
      switch (Insert.go(~auto_indent, ~apart, c, z, ~root)) {
      | None => None
      | Some(next) =>
        let next = step(~was=z, next, ~root);
        let next =
          defer_triggers
            ? next : trigger(~on_projector?, ~loading, next, ~root);
        /* Text restored from a comment or a quote has the same word
           boundaries as text pasted key by key. */
        let apart = !List.is_empty(rest) && ended_operand(~last=c, next);
        type_keys(~apart, next, rest);
      }
    };
  let start =
    Option.value_map(was, ~default=z, ~f=was => step(~was, z, ~root));
  let typed = type_keys(~apart, start, cs);
  switch (was) {
  | None => typed
  | Some(was) => Option.map(typed, ~f=z => go(~was, z, ~root))
  };
};
