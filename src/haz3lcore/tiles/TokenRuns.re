open Util;
open Poly;

/* The tokens of the program, its forms taken apart */
let taken_apart = (seg: Segment.t): Segment.t => {
  let rec go = (acc, seg: Segment.t) =>
    List.fold(seg, ~init=acc, ~f=(acc, p) =>
      switch (p) {
      | Piece.Tile({ shards: [_, _, ..._], _ } as t) =>
        shards_of(acc, t, t.shards, t.children)
      | Tile(_)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => [p, ...acc]
      }
    )
  and shards_of = (acc, t, shards, children) =>
    switch (shards) {
    | [] => acc
    | [i, ...shards] =>
      let acc = [Piece.Tile(Tile.shard_of(t, i)), ...acc];
      switch (children) {
      | [] => acc
      | [child, ...children] =>
        shards_of(go(acc, child), t, shards, children)
      };
    };
  List.rev(go([], seg));
};

/* The id of a token that gets a form of its own: that of the form whose first it
   was, so that a form that is read again is the same. */
let own_id = (t: Tile.t): Id.t => Tile.has_end(Left, t) ? t.id : Id.mk();

/* A place among tokens and gaps: before the `index`-th, or so many characters into
   it. */
type place = {
  index: int,
  into: int,
};

/* What cut_runs makes */
type joined = {
  tokens: Segment.t,
  caret: place,
  is_changed: bool,
};

/* The place `into` characters into these tokens, of which the first is the
   `index`-th */
let rec place_in = (index, into, words) =>
  switch (words) {
  | [word, ...words] when into >= Token.length(word) =>
    place_in(index + 1, into - Token.length(word), words)
  | [_, ..._]
  | [] => {
      index,
      into,
    }
  };

/* A run is bounded by whitespace, a quoted token, a projector or a probe.
   In a whole reading the forms have been taken apart. In unfinished code
   a form still together is also a boundary. */
let runs_cut = ref(0);
let cut = {
  let known = Hashtbl.create((module String));
  text => {
    incr(runs_cut);
    switch (Hashtbl.find(known, text)) {
    | Some(words) => words
    | None => Form.remember(known, text, Form.tokens_of_run(text))
    };
  };
};

/* A hole contributes just the spaces it stands for. A projector has
   no text that can join the surrounding tokens. */
let run_text = (p: Piece.t) =>
  switch (p) {
  | Grout(g) => Some(String.make(g.spaces, ' '))
  | Tile(_)
  | Secondary(_)
  | Projector(_) => Piece.token_of(p)
  };

/* A waiting delimiter can cut a word again: in `=>|` the bar must
   recover its id even though it was briefly part of the arrow.
   Count the same text on both sides of the cut. Spaces exposed by
   splitting a quote were part of a tile and are now secondary pieces.
   Skipping them would lend an earlier tile's id to a later one. */
let byte_length = p =>
  Option.value_map(run_text(p), ~default=0, ~f=String.length);
let original_at = (source: Segment.t) => {
  let rec skip = ((n, pieces)) =>
    switch (pieces) {
    | [Piece.Tile(t), ..._] when n == 0 => (Some(t), n, pieces)
    | [p, ...tl] when n >= 0 => skip((n - byte_length(p), tl))
    | [_, ..._]
    | [] => (None, n, pieces)
    };
  let cursor = ref((0, source));
  length => {
    let (tile, n, pieces) = skip(cursor^);
    cursor := (n + length, pieces);
    tile;
  };
};

let recut = (sort, run, words) => {
  let original = original_at(run);
  List.map(words, ~f=s =>
    switch (original(String.length(s))) {
    | Some(t) when String.equal(Tile.token(t, Tile.l_shard(t)), s) =>
      Piece.Tile(t)
    | old =>
      let id =
        Option.value_or_thunk(Option.map(old, ~f=own_id), ~default=Id.mk);
      /* Splitting a quoted token can expose whitespace or a comment.
         Give it the same representation as typing it outside the quotes. */
      if (Token.is_secondary(s)) {
        Piece.mk_secondary(id, s);
      } else {
        let (form, sort) = Form.classify_label(sort, [s]);
        Piece.Tile({
          id,
          form,
          sort,
          shards: [0],
          children: [],
        });
      };
    }
  );
};

/* Keep the caret on the same character when a run changes its cut. */
let recut_caret = (caret: place, start, stop, run, news) =>
  if (caret.index < start) {
    caret;
  } else if (caret.index >= stop) {
    {
      ...caret,
      index: caret.index - (stop - start) + List.length(news),
    };
  } else {
    let width = p =>
      Option.value_map(run_text(p), ~default=0, ~f=Token.length);
    let left = List.take(run, caret.index - start);
    place_in(
      start,
      List.sum((module Int), left, ~f=width) + caret.into,
      news,
    );
  };

let cut_runs =
    (~at_edit=false, ~is_probed, ~caret: place, tokens: Segment.t): joined => {
  let free =
    fun
    | Piece.Tile({ shards: [i], _ } as t) =>
      !Token.is_string_or_comment(Tile.token(t, i))
      && !(Tile.has_end(Left, t) && is_probed(t.id))
    | Grout(g) => g.spaces == 0 && !is_probed(g.id)
    | Tile(_)
    | Secondary(_)
    | Projector(_) => false;
  let word = t => Tile.token(t, Tile.l_shard(t));
  /* A correction can reunite a probed mantissa with its exponent.
     Only the first tile keeps its id. Never absorb a second probe, or
     change an unrelated probe boundary away from the edit. */
  let reforms_number = (start, caret: place, t, tail: Segment.t) =>
    at_edit
    && caret.index >= start
    && (
      caret.index < start + 3 || caret.index == start + 3 && caret.into == 0
    )
    && Tile.arity(t) == 1
    && is_probed(t.id)
    && (
      switch (tail) {
      | [Tile(minus) as m, Tile(digits) as d, ..._] =>
        String.equal(word(minus), "-")
        && free(m)
        && free(d)
        && Token.has_negative_exponent(word(t) ++ "-" ++ word(digits))
      /* Only adjacent tiles supply the two tokens. Skipping any other
         piece would move the probe across a boundary in the source. */
      | _ => false
      }
    );
  let rec go = (start, before, caret: place, changed, rest: Segment.t) =>
    switch (rest) {
    | [] => {
        tokens: changed ? List.rev(before) : tokens,
        caret,
        is_changed: changed,
      }
    | [Tile(t) as p, ...tl]
        when
          (free(p) || reforms_number(start, caret, t, tl))
          && (
            Option.exists(List.hd(tl), ~f=free)
            || String.contains(word(t), '-')
            && !Form.is_potential_token(word(t))
          ) =>
      let (more, rest) = List.split_while(tl, ~f=free);
      let run = [p, ...more];
      let tiles = Segment.tiles(run);
      let olds = List.map(tiles, ~f=word);
      let news = cut(String.concat(olds));
      let stop = start + List.length(run);
      if (List.equal(String.equal, olds, news)) {
        go(stop, List.rev_append(run, before), caret, changed, rest);
      } else {
        go(
          start + List.length(news),
          List.rev_append(recut(t.sort, run, news), before),
          recut_caret(caret, start, stop, run, news),
          true,
          rest,
        );
      };
    | [p, ...rest] => go(start + 1, [p, ...before], caret, changed, rest)
    };
  go(0, [], caret, false, tokens);
};

/* Join the loose tokens in a segment away from the caret. */
let join_run = (~is_probed, suffix) =>
  cut_runs(
    ~is_probed,
    ~caret={
      index: 0,
      into: 0,
    },
    suffix,
  ).
    tokens;

/* A proposed change of sort can free delimiters as well as operands.
   Examine the same runs as finish, including across child boundaries. */
let keeps_tokens = seg => {
  let apart = taken_apart(seg);
  phys_equal(apart, join_run(~is_probed=_ => false, apart));
};
