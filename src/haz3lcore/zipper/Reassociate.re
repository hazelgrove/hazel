open Util;
open Poly;

type t = ZipperBase.t;

/* The delimiters of the forms that have several */
let is_owned: Token.t => bool = {
  let tokens =
    List.concat_map(Form.forms, ~f=((_, { label, _ }: Form.def)) =>
      List.length(label) > 1 ? label : []
    )
    |> String.Set.of_list;
  Set.mem(tokens);
};

/* A delimiter without a form, as a lone `in`. A word that opens a form elsewhere,
   as `val`, is a name where it opens none. */
let is_alone = (t: Tile.t): bool => {
  let token = Tile.token(t, 0);
  switch (t.form) {
  | Compound(_) => false
  | Tok(_)
  | TokInfix(_) => is_owned(token) && !Form.Expansion.is_leading(token)
  };
};

/* Whether every delimiter is of a finished form */
let rec is_finished = (seg: Segment.t): bool =>
  List.for_all(
    Segment.tiles(seg),
    ~f=t => {
      incr(Segment.pieces_searched);
      Tile.is_complete(t)
      && !is_alone(t)
      && List.for_all(t.children, ~f=is_finished);
    },
  );

/* Whether two operands are side by side with no operator between them, as in
   `fu x -> x` */
let rec lacks_an_operator = (seg: Segment.t): bool =>
  List.exists(
    seg,
    ~f=
      fun
      | Piece.Grout({ shape: Concave, _ }) => true
      | Tile(t) => List.exists(t.children, ~f=lacks_an_operator)
      | Grout({ shape: Convex, _ })
      | Secondary(_)
      | Projector(_) => false,
  );

/* The tokens of the program, its forms taken apart. A form's first token keeps
   its id, so a form that is put together again is the same. */
let rec taken_apart = (seg: Segment.t): Segment.t =>
  List.concat_map(
    seg,
    ~f=
      fun
      | Piece.Tile(t) when Tile.is_multidelimiter(t) =>
        Aba.mk(t.shards, List.map(t.children, ~f=taken_apart))
        |> Aba.join(
             i =>
               if (i == 0) {
                 [Piece.Tile(Tile.shard_of(t, i))];
               } else {
                 let (form, sort) =
                   Form.classify_label(t.sort, [Tile.token(t, i)]);
                 [
                   Piece.Tile({
                     id: Id.mk(),
                     form,
                     sort,
                     shards: [0],
                     children: [],
                   }),
                 ];
               },
             Fn.id,
           )
        |> List.concat
      | (Tile(_) | Grout(_) | Secondary(_) | Projector(_)) as p => [p],
  );

/* A place among tokens and gaps: before the `index`-th, or so many characters into
   it. */
type place = {
  index: int,
  into: int,
};

/* Whether two tokens that touch are read as others: the first goes on into the
   second, unless one is closed in itself, as a string is. */
let joins = (left: Token.t, right: Token.t): bool => {
  let is_closed = token =>
    Token.is_string_or_comment(token) || Token.is_quoted_label(token);
  !is_closed(left) && !is_closed(right) && SpaceNormalize.joins(left, right);
};

/* What join_touching makes */
type joined = {
  tokens: Segment.t,
  caret: place,
  is_changed: bool,
  /* Whether a delimiter became a part of another word */
  delimiter_is_lost: bool,
};

/* The tokens, joined and cut where they touch as they are when they are typed
   from left to right (Form.tokens_of_run): `typ` and `fun` that have met are a
   `typfun`, and a `(` and `)` with nothing between them a `()`. `caret` is moved
   along. What is probed stays apart, as a hole that stands for spaces keeps apart
   what is around it. A form that has several of its delimiters here is no token. */
let join_touching =
    (~is_probed: Id.t => bool, ~caret: place, tokens: Segment.t): joined => {
  let is_token = (t: Tile.t) =>
    List.length(t.shards) == 1 && !is_probed(t.id);
  /* The token that these, last one first, end in, with the holes after it */
  let rec last = (holes, before: Segment.t) =>
    switch (before) {
    | [Tile(t), ...before] when is_token(t) => Some((t, holes, before))
    | [Grout(g), ...before]
        when !is_probed(g.id) && List.is_empty(Grout.owed_spaces(g)) =>
      last(holes + 1, before)
    | [Tile(_) | Grout(_) | Secondary(_) | Projector(_), ..._]
    | [] => None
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
  let word = (t: Tile.t) => Tile.token(t, Tile.l_shard(t));
  /* `length` is that of `before`, which has the last one first. */
  let rec go = (acc, length, before: Segment.t, tokens: Segment.t) =>
    switch (tokens) {
    | [] => {
        ...acc,
        tokens: List.rev(before),
      }
    | [p, ...tl] =>
      let touching =
        switch (p) {
        | Tile(t) when is_token(t) =>
          Option.bind(last(0, before), ~f=((l, holes, before)) =>
            joins(word(l), word(t)) ? Some((l, holes, before, t)) : None
          )
        | Tile(_)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => None
        };
      let joined =
        Option.bind(
          touching,
          ~f=((l, holes, before, t)) => {
            let olds = [word(l), word(t)];
            let news = Form.tokens_of_run(String.concat(olds));
            let is_lost =
              List.exists(olds, ~f=old =>
                is_owned(old)
                && Token.is_wordish(old)
                && !List.mem(news, old, ~equal=String.equal)
              );
            List.equal(String.equal, olds, news)
              ? None : Some((l, holes, before, t, news, is_lost));
          },
        );
      switch (joined) {
      | None => go(acc, length + 1, [p, ...before], tl)
      | Some((l, holes, before, t, news, is_lost)) =>
        let start = length - holes - 1;
        let caret =
          if (acc.caret.index < start) {
            acc.caret;
          } else if (acc.caret.index > length) {
            {
              ...acc.caret,
              index: acc.caret.index - length - 1 + start + List.length(news),
            };
          } else {
            let is_in_the_first = acc.caret.index == start;
            place_in(
              start,
              acc.caret.into + (is_in_the_first ? 0 : Token.length(word(l))),
              news,
            );
          };
        let pieces =
          List.mapi(
            news,
            ~f=(i, token) => {
              let (form, sort) = Form.classify_label(l.sort, [token]);
              Piece.Tile({
                id: i == 0 ? l.id : i == 1 ? t.id : Id.mk(),
                form,
                sort,
                shards: [0],
                children: [],
              });
            },
          );
        go(
          {
            tokens: [],
            caret,
            is_changed: true,
            delimiter_is_lost: acc.delimiter_is_lost || is_lost,
          },
          start + List.length(news),
          List.rev_append(pieces, before),
          tl,
        );
      };
    };
  go(
    {
      tokens: [],
      caret,
      is_changed: false,
      delimiter_is_lost: false,
    },
    0,
    [],
    tokens,
  );
};

/* The code that typing these tokens from left to right makes, or None if that
   leaves something unfinished. Each opens what it opens in its place, or is a
   delimiter of the form that takes it, by the rule of Zipper.find_missing_shard.
   The sorts are only as right as the molds are; settling sees to the rest. */
let read_tokens = (~root, tokens: Segment.t): option(Segment.t) => {
  let can_start = token =>
    Form.is_ambiguous_polymorph(token) || Form.Expansion.is_leading(token);
  let after = (place: Form.Expansion.place, t: Tile.t) => {
    ...place,
    local: Segment.next_sort(place.local, t),
  };
  /* `waiting` are the missing delimiters of the forms before, the innermost
     form first, each with its place. */
  let rec go =
          (
            waiting: list((list(Tile.t), Form.Expansion.place)),
            place: Form.Expansion.place,
            acc: Segment.t,
            seg: Segment.t,
          ) =>
    switch (seg) {
    | [] => List.is_empty(waiting) ? Some(List.rev(acc)) : None
    | [(Grout(_) | Secondary(_) | Projector(_)) as p, ...tl] =>
      go(waiting, place, [p, ...acc], tl)
    | [Tile(t), ...tl] =>
      incr(Segment.pieces_searched);
      let token = Tile.token(t, Tile.l_shard(t));
      let is_it = shard =>
        String.equal(Tile.token(shard, Tile.l_shard(shard)), token);
      /* A delimiter of a form that stands at `place` */
      let next = (shard: Tile.t, place, around) => {
        let acc = [Piece.Tile(shard), ...acc];
        Tile.has_end(Right, shard)
          ? go(around, after(place, shard), acc, tl)
          : go(
              [(Tile.right_missing_shards(shard), place), ...around],
              Segment.place_inside(
                ~in_case=place.in_case,
                shard,
                Tile.l_shard(shard),
              ),
              acc,
              tl,
            );
      };
      switch (waiting) {
      | [([first, ..._], outside), ...around] when is_it(first) =>
        next(first, outside, around)
      /* Typed, it goes to that form, and leaves out what is waiting before. */
      | _
          when
            !can_start(token)
            && List.exists(waiting, ~f=((missing, _)) =>
                 List.exists(missing, ~f=is_it)
               ) =>
        None
      | _ =>
        let (sort, label, d) = Form.Expansion.typed(place, token);
        let label = Direction.equal(d, Left) ? label : [token];
        let t =
          if (List.equal(String.equal, label, Tile.label(t))) {
            t;
          } else {
            let (form, sort) = Form.classify_label(sort, label);
            {
              ...t,
              form,
              sort,
              shards: [0],
            };
          };
        next(t, place, waiting);
      };
    };
  let place: Form.Expansion.place = {
    local: root,
    parent: root,
    in_case: lazy(false),
  };
  go([], place, [], tokens) |> Option.map(~f=Segment.reassemble);
};

let read = (~root, code: Segment.t): option(Segment.t) =>
  join_touching(
    ~is_probed=_ => false,
    ~caret={
      index: 0,
      into: 0,
    },
    taken_apart(code),
  ).
    tokens
  |> read_tokens(~root);

/* Whether the same tokens are in the same places of the same forms: which of its
   two `=` the `let` of `let x = y = 1 in 2` has is seen in what is before it. */
let rec same_forms = (a: Segment.t, b: Segment.t): bool => {
  List.equal(
    (a: Tile.t, b: Tile.t) =>
      Id.equal(a.id, b.id)
      && List.equal(String.equal, Tile.label(a), Tile.label(b))
      && List.equal(Int.equal, a.shards, b.shards)
      && List.equal(same_forms, a.children, b.children),
    Segment.tiles(a),
    Segment.tiles(b),
  );
};

let caret_at = ({ into, _ }: place): CaretBase.t =>
  into == 0 ? Outer : Inner(into - 1);
let place_of = (~index, z: t): place => {
  index,
  into:
    switch (z.caret) {
    | Outer => 0
    | Inner(i) => i + 1
    },
};

/* What is finished holds together as its text is read, not as its forms were
   before: of `(a, c)` with a pair of brackets around its `(a`, the first `)` is
   the inner one's. So the whole text is read, and if that finishes it, the code is
   what was read. Forms that are the same in it keep their ids (taken_apart), and
   with these their probes. None if the text is unfinished.

   An unfinished program has hysteresis: what it is depends on how it was typed, as
   its complete forms keep their delimiters until the text is finished. It is
   unfinished as long as a form lacks a delimiter, or two operands an operator: the
   `->` of `fu x -> x` waits for the `n`, and the `let` of `xlet y = 1` for a space.
   `join` is whether tokens that touch become one. */
let finish = (~join: bool, ~root, z: t): option(t) => {
  let code = Zipper.zip(z);
  let is_program = seg => is_finished(seg) && !lacks_an_operator(seg);
  let { tokens, caret, delimiter_is_lost, _ } =
    join_touching(
      ~is_probed=id => !join || Zipper.has_manual(z, id),
      ~caret=place_of(~index=Relatives.tokens_before(z.relatives), z),
      taken_apart(code),
    );
  /* A program from a file can have a delimiter touch a word, as `typfun?`, which
     typing reads as one word. */
  if (delimiter_is_lost && is_program(code)) {
    Some(z);
  } else {
    read_tokens(~root, tokens)
    |> Option.filter(~f=is_finished)
    |> Option.map(~f=read =>
         same_forms(read, code)
           ? z
           : Zipper.settle(
               ~was=code,
               ~root,
               ~d=Right,
               {
                 ...z,
                 caret: caret_at(caret),
                 relatives:
                   Relatives.reassemble({
                     siblings: Segment.split_tokens(caret.index, read),
                     ancestors: [],
                   }),
               },
             )
       )
    |> Option.filter(~f=read => is_program(Zipper.zip(read)));
  };
};

/* Tokens on the level of the caret that an edit let touch, as where a paste ends,
   are one in an unfinished program too, but a form keeps its delimiters. */
let join_beside_caret = (~root, z: t): t => {
  let (pre, suf) = z.relatives.siblings;
  let { tokens, caret, is_changed, _ } =
    join_touching(
      ~is_probed=Zipper.has_manual(z),
      ~caret=place_of(~index=List.length(pre), z),
      pre @ suf,
    );
  is_changed
    ? Zipper.settle(
        ~was=Zipper.zip(z),
        ~root,
        ~d=Right,
        {
          ...z,
          caret: caret_at(caret),
          relatives: {
            ...z.relatives,
            siblings: ListUtil.split_n(caret.index, tokens),
          },
        },
      )
    : z;
};

/* A piece of a program, or a token of one that was opened */
type item =
  | Whole(Piece.t)
  | Token(Token.t);

/* What two programs have between the tokens and gaps that both begin with and those
   that both end with, and the last item before that and the first after. What they
   share is not looked into. */
let differences = (a: Segment.t, b: Segment.t) => {
  let opened = (d: Direction.t, t: Tile.t): list(item) => {
    let items =
      Aba.mk(t.shards, List.map(t.children, ~f=List.map(~f=p => Whole(p))))
      |> Aba.join(i => [Token(Tile.token(t, i))], Fn.id)
      |> List.concat;
    Direction.equal(d, Left) ? items : List.rev(items);
  };
  /* From the `d` side, where the items of both start */
  let rec skip_common = (~last=None, d, a, b) => {
    let skip = (item, a, b) => skip_common(~last=Some(item), d, a, b);
    switch (a, b) {
    | ([Whole(Grout(_)), ...a], b)
    | (a, [Whole(Grout(_)), ...b]) => skip_common(~last, d, a, b)
    | ([Whole(p) as item, ...a], [Whole(p'), ...b]) when phys_equal(p, p') =>
      skip(item, a, b)
    | ([Whole(Secondary(s)) as item, ...a], [Whole(Secondary(s')), ...b])
        when s.content == s'.content =>
      skip(item, a, b)
    | ([Token(t) as item, ...a], [Token(t'), ...b])
        when String.equal(t, t') =>
      skip(item, a, b)
    | ([Whole(Tile(t)), ...a], [Whole(Tile(t')), ...b]) =>
      skip_common(~last, d, opened(d, t) @ a, opened(d, t') @ b)
    | ([Whole(Tile(t)), ...a], [_, ..._]) =>
      skip_common(~last, d, opened(d, t) @ a, b)
    | ([_, ..._], [Whole(Tile(t)), ...b]) =>
      skip_common(~last, d, a, opened(d, t) @ b)
    | _ => (last, a, b)
    };
  };
  let items = List.map(~f=p => Whole(p));
  let (before, a, b) = skip_common(Left, items(a), items(b));
  let (after, a, b) = skip_common(Right, List.rev(a), List.rev(b));
  (before, (a, b), after);
};

/* Whether all that an edit changed is inside one name, number, string or comment,
   which is no delimiter, was none, and does not touch what it would be one word
   with. Every other edit can change which delimiters belong together, as Backspace
   over the `x` of `{x let y = 1}`, or over the end of a string, whose text becomes
   code. */
let changes_one_word = (~was: Segment.t, code: Segment.t): bool => {
  let is_word = token =>
    !is_owned(token)
    && !Token.is_potential_operator(token)
    && !List.mem(["()", "[]", "{}"], token, ~equal=String.equal);
  let token_at = (d: Direction.t, item) =>
    switch (item) {
    | Some(Token(token)) => Some(token)
    | Some(Whole(Tile(t))) =>
      Some(
        Tile.token(
          t,
          Direction.equal(d, Left) ? Tile.l_shard(t) : Tile.r_shard(t),
        ),
      )
    | Some(Whole(Grout(_) | Secondary(_) | Projector(_)))
    | None => None
    };
  switch (differences(was, code)) {
  | (before, ([Token(a)], [Token(b)]), after) =>
    is_word(a)
    && is_word(b)
    && !Option.exists(token_at(Right, before), ~f=joins(_, b))
    && !Option.exists(token_at(Left, after), ~f=joins(b))
  | (_, ([Whole(Secondary(a))], [Whole(Secondary(b))]), _) =>
    Secondary.is_comment(a) && Secondary.is_comment(b)
  | _ => false
  };
};

/* `was` is the program before the edit, and `join` whether tokens that touch become
   one. The whole text is read, after every edit but one inside a word. */
let go = (~was: Segment.t, ~join: bool, ~root, z: t): t =>
  if (changes_one_word(~was, Zipper.zip(z))) {
    z;
  } else {
    switch (finish(~join, ~root, z)) {
    | Some(z) => z
    | None => join ? join_beside_caret(~root, z) : z
    };
  };
