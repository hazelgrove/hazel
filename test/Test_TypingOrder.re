open Haz3lcore;
open Language;

/* Code typed in any order reads like the same text read whole. A random
   program is cut at one or two places, and the pieces are typed or pasted in
   any order, each where it belongs; then one character is deleted and typed
   again. After both, the segment and the term must be those of the text read
   from left to right. */

/* --- Programs --- */

/* What a program is made of, by the sort of its place, so that a
   counterexample shrinks to a smaller program of the same kind. */
type kind =
  | E
  | P
  | T
  | TP
  | M
  | S
  | DE
  | DT
  | DP
  /* Of a `case`, which has it for the known exceptions only. */
  | Rule;

type tree =
  | Node(kind, list(part))
and part =
  | Text(string)
  | Sub(tree);

let rec text_of = (Node(_, parts): tree): string =>
  String.concat(
    List.map(
      parts,
      ~f=
        fun
        | Text(s) => s
        | Sub(t) => text_of(t),
    ),
  );

let leaves = {
  let literals = [
    "?",
    "??",
    "\"b\"",
    "`a-b`",
    "1.2",
    "true",
    "^x",
    "undefined",
    "[]",
    "()",
  ];
  fun
  | E => ["a", "1"] @ literals @ ["{}", "_", "A"]
  | P => ["x", "_", "1"] @ literals @ ["A"]
  | T => ["Int", "a", "?", "??", "_", "`a-b`", "()", "{}"]
  | TP => ["t", "?", "??"]
  | M => ["1", "let x = 1"]
  | S => ["let x : Int", "type t = Int"]
  | DE => ["a", "1", "true", "_", "[]", "()"]
  | DT => ["a", "1", "?"]
  | DP => ["x"]
  | Rule => [];
};

/* `%e` and the like stand for a part of that kind. */
let forms =
  fun
  | E => [
      "%e ** %e",
      "%e **. %e",
      "%e / %e",
      "%e == %e",
      "%e ++ %e",
      "%e < %e",
      "%e != %e",
      "%e >= %e",
      "%e <= %e",
      "%e +. %e",
      "%e -. %e",
      "%e *. %e",
      "%e /. %e",
      "%e ==. %e",
      "%e <. %e",
      "%e >. %e",
      "%e !=. %e",
      "%e >=. %e",
      "%e <=. %e",
      "%e && %e",
      "%e \\/ %e",
      "%e || %e",
      "%e @ %e",
      "%e ... %e",
      "%e |> %e",
      "!%e",
      "f()",
      "proof_object %e end",
      "forall %p -> %e",
      "theorem %p = %e in %e",
      "module M : %t = {%m} in %e",
      "of_alfa_tpat a end",
      "(? = %e)",
      "(?? = %e)",
      "hide %e in %e",
      "eval %e in %e",
      "pause %e in %e",
      "debug %e in %e",
      "of_prop %d end",
      "of_ctx %d end",
      "of_jdmt %d end",
      "(%e)",
      "(%e, %e)",
      "[%e, %e]",
      /* Labels: a name is one by the `=` after it, or the dot before. */
      "(a = %e, b = %e)",
      "(`a-b` = %e)",
      "(_ = %e, %e)",
      "( = %e)",
      "f(a = %e)",
      /* And one that begins with a keyword is that word on the way. */
      "(letter = %e, types = %e)",
      "f(modules = %e)",
      "(%e) . theorems",
      "(%e) . a",
      "%e + %e",
      "%e - %e",
      "%e * %e",
      "- %e",
      "%e > %e",
      "%e::%e",
      "%e; %e",
      "f(%e)",
      "f @< %t >",
      "%e : %t",
      "if %e then %e else %e",
      "let %p = %e in %e",
      "type %q = %t in %e",
      "fun %p -> %e",
      "fix %p -> %e",
      "typfun %q -> %e",
      "case %e | %p => %e end",
      "case %e | %p => %e | %p => %e end",
      "test %e end",
      /* A part between the two would lose its own `test` to the `hint`. */
      "hint a test %e end",
      "{%m}",
      "{%m; %m}",
      "module M = {%m} in %e",
      "use %t in %e",
      "of_alfa_exp %d end",
      "of_alfa_typ %u end",
      "of_alfa_pat %v end",
    ]
  | P => [
      "-1",
      "A()",
      "(%p)",
      "(%p, %p)",
      "(a = %p, `a-b` = %p)",
      "(_ = %p)",
      "(letter = %p, theorems = %p)",
      "[%p, %p]",
      "%p::%p",
      "%p : %t",
      "A(%p)",
    ]
  | T => [
      "%t ... %t",
      "abs %q -> %t",
      "proof_of %e end",
      "(%t)",
      "(%t, %t)",
      "(a = %t, `a-b` = %t)",
      "(types = %t, modules = %t)",
      "(%t) . a",
      "[%t]",
      "%t -> %t",
      "+ A(%t) + B",
      "rec %q -> %t",
      "poly %q -> %t",
      "{%s}",
      "{%s; %s}",
    ]
  | TP => ["(%q)", "%q, %q", "T(%q)"]
  | M => [
      "module M : %t = {%m}",
      "let %p = %e",
      "type %q = %t",
      "module M = {%m}",
      "%e",
    ]
  | S => ["module M : %t", "let %p : %t", "type %q = %t"]
  | DE => [
      "%d - %d",
      "%d * %d",
      "%d == %d",
      "%d < %d",
      "%d > %d",
      "%d \\/ %d",
      "%d @ %d",
      "%d :: %d",
      "%d . %d",
      "%d , %d",
      "%d \\=/ %d",
      "%d |- %d",
      "%d /\\ %d",
      "%d ==> %d",
      "%d <= %u",
      "!%d",
      "-%d",
      "[%d]",
      "a()",
      "val %d end",
      "|- %d",
      "consistent %u ~ %u",
      "valid %u end",
      "%d => %u",
      "matched_arrow %u with %u",
      "matched_prod %u with %u",
      "matched_sum %u with %u",
      "(%d)",
      "%d + %d",
      /* Not `%d`, which can end in a type that takes the parens. */
      "a (%d)",
      "fun %v -> %d",
      "fix %v -> %d",
      "let %v = %d in %d",
      "if %d then %d else %d",
      "%d : %u",
      "case %d | L(x) => %d | R(y) => %d end",
    ]
  | DT => ["(%u)", "%u -> %u", "%u + %u", "%u * %u", "rec a -> %u"]
  | DP => ["(%v)", "A(%v)", "(%v, %v)", "%v : %u"]
  | Rule => [];

let kind_of_letter =
  fun
  | 'e' => E
  | 'p' => P
  | 't' => T
  | 'q' => TP
  | 'm' => M
  | 's' => S
  | 'd' => DE
  | 'u' => DT
  | 'v' => DP
  | c => failwith("kind_of_letter: " ++ String.of_char(c));

let gen_tree: (kind, int) => QCheck.Gen.t(tree) = {
  open QCheck.Gen;
  let rec go = (kind, size): t(tree) => {
    let leaf = oneof_list(leaves(kind)) >|= (s => Node(kind, [Text(s)]));
    switch (forms(kind)) {
    | [] => leaf
    | forms when size > 0 =>
      let* form = oneof_list(forms);
      switch (String.split(form, ~on='%')) {
      | [] => leaf
      | [first, ...rest] =>
        let size = (size - 1) / Int.max(1, List.length(rest));
        let+ parts =
          rest
          |> List.map(~f=s =>
               go(kind_of_letter(s.[0]), size)
               >|= (t => [Sub(t), Text(String.drop_prefix(s, 1))])
             )
          |> flatten_list;
        Node(kind, [Text(first), ...List.concat(parts)]);
      };
    | _ => leaf
    };
  };
  go;
};

/* --- Typing --- */

let settings = CoreSettings.on;
let syntax = lazy(CachedSyntax.init(Zipper.init()));

let perform_at = (~root, ~syntax, z: Zipper.t, a: Action.t): Zipper.t =>
  switch (
    Perform.go(
      ~settings,
      ~statics=CachedStatics.empty,
      ~syntax,
      ~root,
      a,
      {
        zipper: z,
        col_target: None,
      },
    )
  ) {
  | Ok(z) => z
  | Error(_) => z
  };

let perform = (z, a) =>
  perform_at(~root=Exp, ~syntax=Lazy.force(syntax), z, a);

/* What is projected, as its code. */
let print =
  Printer.of_segment(
    ~holes="", ~concave_holes="", ~refractors=[], ~projector_to_segment=pr =>
    Piece.unparenthesize(pr.syntax)
  );

/* How many characters of the text are left of the caret. */
let offset = (z: Zipper.t): int => {
  let left_of = ((a, (pre, _)): Ancestors.generation): Segment.t =>
    pre
    @ [
      Piece.Tile({
        id: a.id,
        form: a.form,
        sort: a.sort,
        shards: fst(a.shards),
        children: fst(a.children),
      }),
    ];
  let whole =
    List.map(~f=left_of, z.relatives.ancestors)
    @ [fst(z.relatives.siblings)]
    |> List.concat;
  let inner =
    switch (z.caret) {
    | Outer => 0
    | Inner(n) => n + 1
    };
  String.length(print(whole)) + inner;
};

/* To the left of any hole there: what is typed next then joins the token
   before it. */
let rec move_to = (~tries=1000, target, z) => {
  let step = d => perform(z, Move(Local(d, ByChar)));
  let after_hole =
    switch (z.caret, Zipper.generalized_neighbor(Left, z)) {
    | (Outer, Some(Grout(g))) => g.spaces == 0
    | (Outer, Some(Tile(_) | Secondary(_) | Projector(_)) | None)
    | (Inner(_), _) => false
    };
  if (tries == 0) {
    z;
  } else if (offset(z) < target) {
    move_to(~tries=tries - 1, target, step(Right));
  } else if (offset(z) > target || after_hole) {
    move_to(~tries=tries - 1, target, step(Left));
  } else {
    z;
  };
};

type entry =
  | Typed
  | Pasted;

let enter = (entry, z, piece) =>
  switch (entry) {
  | _ when String.is_empty(piece) => z
  | Pasted => perform(z, Paste(piece))
  | Typed =>
    String.fold(piece, ~init=z, ~f=(z, c) =>
      perform(z, Insert(String.of_char(c)))
    )
  };

/* --- Cases --- */

type case = {
  tree,
  /* As fractions of the text, in thousandths, so that they keep their place
     when it shrinks. */
  cuts: list(int),
  /* The pieces in the order they are entered, by any total order. */
  ranks: list(int),
  entry,
  retyped: int,
};

/* After a quoted label or string, and not inside or right before it.
   The quotes come in pairs: one typed alone makes both, also where it touches
   another, and one deleted takes the other along. */
let at = (text, thousandths) => {
  let i = String.length(text) * thousandths / 1000;
  let outside = (i, quote) => {
    let quotes = String.count(String.prefix(text, i), ~f=Char.equal(quote));
    if (quotes
        % 2 == 1
        || i < String.length(text)
        && Char.equal(text.[i], quote)) {
      String.index_from(text, quotes % 2 == 1 ? i : i + 1, quote)
      |> Option.value_map(~default=i, ~f=i => i + 1);
    } else {
      i;
    };
  };
  outside(outside(i, '`'), '"');
};

/* From left to right, each with its rank. */
let pieces = ({ tree, cuts, ranks, _ }: case): list((int, string)) => {
  let text = text_of(tree);
  let cuts = List.map(cuts, ~f=at(text)) |> List.sort(~compare=Int.compare);
  let stops = cuts @ [String.length(text)];
  let starts = [0, ...cuts];
  List.map2_exn(starts, stops, ~f=(start, stop) =>
    String.sub(text, ~pos=start, ~len=stop - start)
  )
  |> List.zip_exn(List.take(ranks, List.length(stops)));
};

let entered = (case: case): Zipper.t => {
  let pieces = pieces(case);
  List.sort(pieces, ~compare=((r, _), (r', _)) => Int.compare(r, r'))
  |> List.fold(
       ~init=Zipper.init(),
       ~f=(z, (rank, piece)) => {
         let before =
           List.take_while(pieces, ~f=((r, _)) => r != rank)
           |> List.filter(~f=((r, _)) => r < rank)
           |> List.sum((module Int), ~f=((_, p)) => String.length(p));
         enter(case.entry, move_to(before, z), piece);
       },
     );
};

let show_case = (case: case): string => {
  let pieces = pieces(case);
  let list = (~sep, f) => String.concat(~sep, List.map(pieces, ~f));
  Printf.sprintf(
    "%s, %s as %s, then character %d retyped",
    list(~sep=" ~ ", ((_, p)) => "\"" ++ p ++ "\""),
    switch (case.entry) {
    | Typed => "typed"
    | Pasted => "pasted"
    },
    list(~sep=",", ((r, _)) => Int.to_string(r + 1)),
    at(text_of(case.tree), case.retyped),
  );
};

type difference =
  | In_text
  /* The first token that is read otherwise, or "" if only holes differ */
  | In_segment(string)
  | Split_atom(string)
  | In_term
  | Raised(string);

let read_whole = text =>
  Option.value_exn(Parser.to_segment(text, ~root=Exp));

/* The segment with ids that depend only on where each first occurs, so that the
   terms of equal segments have the same ones. */
let canonical_ids = (seg: Segment.t): Segment.t => {
  let ids = ref(Id.Map.empty);
  let canonical = id =>
    switch (Id.Map.find(ids^, id)) {
    | Some(id) => id
    | None =>
      let id' =
        Id.derive(~salt=Int.to_string(Id.Map.length(ids^)), Id.invalid);
      ids := Id.Map.set(ids^, ~key=id, ~data=id');
      id';
    };
  let rec go = seg => List.map(~f=go_piece, seg)
  and go_piece = (p: Piece.t): Piece.t =>
    switch (p) {
    | Tile(t) =>
      let id = canonical(t.id);
      Tile({
        ...t,
        id,
        children: List.map(~f=go, t.children),
      });
    | Grout(g) =>
      Grout({
        ...g,
        id: canonical(g.id),
      })
    | Secondary(w) =>
      Secondary({
        ...w,
        id: canonical(w.id),
      })
    | Projector(_) => p
    };
  go(seg);
};

/* Where a hole stands among spaces is not part of what was typed, nor is
   whether it stands in for one of them: a space typed between two operators
   makes the hole there, and one typed before the second does not. */
let rec holes_first = (seg: Segment.t): Segment.t => {
  let is_token = (p: Piece.t) => !Segment.skip_secondary_and_grout(p);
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
  |> List.group(~break=(p, q) => is_token(p) || is_token(q))
  |> List.concat_map(~f=run => {
       let (holes, rest) = List.partition_tf(run, ~f=Piece.is_grout);
       holes
       @ List.map(rest, ~f=(p: Piece.t) =>
           switch (p) {
           | Tile(t) =>
             Piece.Tile({
               ...t,
               children: List.map(t.children, ~f=holes_first),
             })
           | Grout(_)
           | Secondary(_)
           | Projector(_) => p
           }
         );
     });
};

/* Each token, and as what it is read. */
let rec readings =
        (seg: Segment.t): list((string, (Form.t, Sort.t, list(int)))) =>
  List.concat_map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      Util.Aba.mk(t.shards, t.children)
      |> Util.Aba.join(
           shard =>
             [
               (
                 List.nth_exn(Tile.label(t), shard),
                 (t.form, t.sort, t.shards),
               ),
             ],
           readings,
         )
      |> List.concat
    | Grout(_)
    | Secondary(_)
    | Projector(_) => []
    }
  );

let read_otherwise = (read, seg) =>
  fst(List.zip_with_remainder(readings(read), readings(seg)))
  |> List.find(~f=((a, b)) => !Poly.equal(a, b));

let difference =
    (~except=_ => false, text, read: Segment.t, z: Zipper.t)
    : option(difference) => {
  let read = holes_first(read);
  let seg = holes_first(Zipper.unselect_and_zip(~erase_buffer=true, z));
  if (!String.equal(print(seg), text)) {
    Some(In_text);
  } else if (!EditingPrelude.equal_segment(read, seg)) {
    switch (read_otherwise(read, seg)) {
    | Some(pair) when except(pair) => None
    | Some(((token, _), (first, _)))
        when
          !String.equal(token, first)
          && String.is_prefix(token, ~prefix=first)
          && (
            Token.is_empty_tuple(token)
            || Token.is_empty_list(token)
            || Token.is_empty_module(token)
            || Token.is_float(token)
          ) =>
      Some(Split_atom(token))
    | Some(((token, _), _)) => Some(In_segment(token))
    | None => Some(In_segment(""))
    };
  } else {
    let term = seg =>
      MakeTerm.from_zip_for_sem(Zipper.unzip(canonical_ids(seg)), ~root=Exp).
        term;
    Exp.fast_equal(term(read), term(seg)) ? None : Some(In_term);
  };
};

type stage =
  | Entering
  | Retyping;

let show_failure = ((stage, difference)): string =>
  (
    switch (stage) {
    | Entering => "entered, "
    | Retyping => "retyped, "
    }
  )
  ++ (
    switch (difference) {
    | In_text => "it has another text"
    | Split_atom(token) => "split token " ++ token
    | In_segment(token) => "the first read otherwise is `" ++ token ++ "`"
    | In_term => "it has another term"
    | Raised(e) => "it raised " ++ e
    }
  );

let check = (case: case): option((stage, difference)) => {
  let text = text_of(case.tree);
  let read = read_whole(text);
  switch (entered(case)) {
  | exception e => Some((Entering, Raised(Exn.to_string(e))))
  | z =>
    switch (difference(text, read, z)) {
    | Some(d) => Some((Entering, d))
    | None =>
      let i = at(text, case.retyped);
      if (i >= String.length(text)) {
        None;
      } else {
        switch (
          z
          |> move_to(i + 1)
          |> perform(_, Destruct(Local(Left, ByChar)))
          |> perform(_, Insert(String.of_char(text.[i])))
          |> difference(text, read)
        ) {
        | exception e => Some((Retyping, Raised(Exn.to_string(e))))
        | Some(d) => Some((Retyping, d))
        | None => None
        };
      };
    }
  };
};

/* --- Known exceptions --- */

/* A word or symbol of a form: its text, and where it starts. */
type token = {
  word: string,
  start: int,
  /* When it was entered, and since when it is there to stay: the rank of the
     piece, then the place of the character that was entered then. */
  first: (int, int),
  since: (int, int),
};

type form = {
  kind,
  /* Its own, without those of its parts. */
  tokens: list(token),
  /* What stands before it and decides which forms there are in its place: the
     `{` of a module's items, the `:` before a type, the `type` and `=`. */
  deciders: list(token),
};

let words_in = (words, tokens) =>
  List.filter(tokens, ~f=({ word, _ }: token) =>
    List.mem(words, word, ~equal=String.equal)
  );

/* When the character at `i` is entered: the rank of its piece, then its place
   in it. */
let entered_at = (case: case, i: int): (int, int) => {
  let rec go = (start, pieces) =>
    switch (pieces) {
    | [] => failwith("entered_at: past the end of the text")
    | [(rank, piece), ...pieces] =>
      let stop = start + String.length(piece);
      i < stop ? (rank, i) : go(stop, pieces);
    };
  go(0, pieces(case));
};

let is_word = c => Char.is_alphanum(c) || Char.equal(c, '_');
let is_symbol = c => String.mem("+-*:=<>|@", c);

/* A token is there once all its characters are, and while no neighbor makes
   another token of it, as the `f` of `casef(1)` does until a space comes
   between. */
let token = (case: case, word, start): token => {
  let text = text_of(case.tree);
  let times = Array.init(String.length(text), ~f=entered_at(case));
  let stop = start + String.length(word);
  let joins = (c, d) =>
    is_word(c)
      ? is_word(d)
      : List.for_all([c, d], ~f=c =>
          !is_word(c) && !Char.is_whitespace(c) && !String.mem("()[]{}", c)
        );
  let whole_at = time => {
    let there = i => Poly.(times[i] <= time);
    let rec free = (i, d) =>
      i < 0
      || i >= String.length(text)
      || (
        there(i)
          ? !joins(text.[i], word.[d < 0 ? 0 : String.length(word) - 1])
          : free(i + d, d)
      );
    List.for_all(List.range(start, stop), ~f=there)
    && free(start - 1, -1)
    && free(stop, 1);
  };
  let letters =
    List.range(start, stop)
    |> List.map(~f=i => times[i])
    |> List.sort(~compare=Poly.compare);
  let own = List.last_exn(letters);
  let whole =
    Array.to_list(times)
    |> List.filter(~f=time => Poly.(time >= own))
    |> List.sort(~compare=Poly.compare)
    |> List.map(~f=time => (time, whole_at(time)));
  {
    word,
    start,
    /* When its letters are there, also inside another word: a keyword that is
       set free is not read again. What is pasted with the start of one is not
       there yet when it is read. */
    first:
      switch (case.entry) {
      | Typed => own
      | Pasted => List.hd_exn(letters)
      },
    /* Two symbols side by side, as in `:-`, are told apart by what they are. */
    since:
      List.take_while(List.rev(whole), ~f=snd)
      |> List.last
      |> Option.value_map(~default=own, ~f=fst),
  };
};
/* A token that leaves and comes back counts as either. */
let may_precede = (a: token, b: token): bool => Poly.(a.first < b.since);
let precedes = (a: token, b: token): bool => Poly.(a.since < b.first);

let forms_of = (case: case): list(form) => {
  let words = (text, start): list(token) =>
    String.split(text, ~on=' ')
    |> List.folding_map(~init=start, ~f=(start, word) =>
         (start + String.length(word) + 1, (word, start))
       )
    |> List.filter(~f=((word, _)) => !String.is_empty(word))
    |> List.map(~f=((word, start)) => token(case, word, start));
  let rec go = (~deciders, start, Node(kind, parts): tree) => {
    let (_, tokens, inner) =
      List.fold(
        parts, ~init=(start, [], []), ~f=((start, tokens, inner), part) =>
        switch (part) {
        | Text(s) => (
            start + String.length(s),
            tokens @ words(s, start),
            inner,
          )
        | Sub(t) =>
          let before =
            switch (parts, tokens) {
            /* An item is one because of the brace and of a complete one before.
               The left part of an operator can end in an open form, which then
               has the right one inside it: `type t = Int in a > b`. */
            | (_, [{ word: "{", _ }, ..._])
            | ([Text(""), ..._], _) =>
              tokens @ List.concat_map(inner, ~f=form => form.tokens)
            /* Nor is a definition's `type` closed until its `in` is there: in
               `(type t = a in 1, {let x = 1})` the braces are a type's. So they
               are in `fix (x)::x -> {let x = 1}` after the first `:`. */
            | _ =>
              tokens
              @ List.concat_map(inner, ~f=form =>
                  List.is_empty(words_in(["type", "::"], form.tokens))
                    ? [] : form.tokens
                )
            };
          (
            start + String.length(text_of(t)),
            tokens,
            inner @ go(~deciders=before @ deciders, start, t),
          );
        }
      );
    let form = (kind, tokens, deciders) => {
      kind,
      tokens,
      deciders,
    };
    let (rules, own) =
      switch (tokens) {
      | [{ word: "case", _ } as case, ...rest] =>
        let (rules, last) = List.split_n(rest, List.length(rest) - 1);
        (
          words_in(["|", "=>"], rules)
          |> List.chunks_of(~length=2)
          |> List.map(~f=rule => form(Rule, rule, [case])),
          [case, ...last],
        );
      | _ => ([], tokens)
      };
    let own =
      switch (own) {
      | [{ word: "f", _ }, ...own] => own
      | _ => own
      };
    [form(kind, own, deciders), ...rules] @ inner;
  };
  go(~deciders=[], 0, case.tree);
};

/* 2888/F18: which form a token belongs to is chosen when it is typed, by what
   is before it then, and not again. */
let chosen_when_typed = (case: case): bool =>
  List.exists(
    forms_of(case),
    ~f=({ kind, tokens, deciders }) => {
      /* Use the same expansion table for type keywords like proof_of
         as for derivations. An opener shared with Exp needs no context. */
      let specific = sort =>
        List.filter(tokens, ~f=t =>
          Form.Expansion.is_leading(t.word)
          && Option.is_some(Form.Expansion.try_get(sort, t.word))
          && Option.is_none(Form.Expansion.try_get(Exp, t.word))
        );
      let (chosen, deciders) =
        switch (kind) {
        | T => (specific(Typ), deciders)
        | DT => (specific(Drv(Typ)), deciders)
        | DE => (specific(Drv(Exp)), deciders)
        | M
        | S => (words_in(["let", "type", "module"], tokens), deciders)
        | Rule => (words_in(["|"], tokens), deciders)
        | E =>
          switch (tokens) {
          | [{ word: "hint", _ } as t, ...rest] => (
              words_in(["test"], rest),
              [t],
            )
          | _ => ([], [])
          }
        | P
        | TP
        | DP => ([], [])
        };
      List.exists(chosen, ~f=c =>
        List.exists(deciders, ~f=d => may_precede(c, d))
      );
    },
  );

/* A form may still take another form's delimiter when entered in
   fragments. For instance, both ends can precede both openers, or
   one fragment can supply only the last half of an operator. */
let delimiter_taken = (case: case): bool => {
  let forms = forms_of(case);
  let rule_between = (a: token, b: token) =>
    List.exists(forms, ~f=({ kind, tokens, _ }) =>
      Poly.equal(kind, Rule)
      && List.exists(tokens, ~f=t => a.start < t.start && t.start < b.start)
    );
  /* Each form's `own` delimiter, and a like one `t` of the form that `owner`
     opens. */
  let takes = (~opener, ~own, ~owner, ~t) => {
    let owner_open = precedes(owner, opener) || precedes(owner, t);
    if (t.start == own.start || t.start < opener.start) {
      false;
    } else if (t.start < own.start) {
      /* Unless it is complete by then. But if `t` opens nothing, it is the
         form's own in the text read whole, as the first arrow is in
         `fun x : a -> a -> a`. */
      !owner_open
      && (
        owner.start == t.start || !(precedes(own, t) && precedes(opener, t))
      );
    } else {
      may_precede(t, own)
      && (
        !owner_open
        || owner.start == t.start
        || Char.is_alpha(t.word.[0])
        || rule_between(own, t)
      );
    };
  };
  /* The `=` of a label is no delimiter of the brackets around it: it is there by
     itself, whether they are open or not. But the form does not get it past a
     later delimiter of its own that was there first: `let x` and `in a, b = a`. */
  let is_label_eq = (~owner: token, t: token) =>
    String.equal(t.word, "=")
    && List.is_empty(words_in(["let", "type", "module"], [owner]));
  let out_of_reach = (~opener: token, ~own: token, rest, t: token) =>
    List.exists(rest, ~f=(d: token) =>
      own.start < d.start && d.start < t.start && precedes(d, opener)
    );
  let held_by_two_around = (~opener: token, ~own: token) =>
    List.count(forms, ~f=({ tokens, _ }) =>
      switch (tokens) {
      | [] => false
      | [owner, ...rest] =>
        owner.start < opener.start
        && List.exists(words_in([own.word], rest), ~f=t =>
             own.start < t.start && may_precede(t, own)
           )
      }
    )
    >= 2;
  let takes_half = (~opener, ~own, t: token) =>
    opener.start < t.start
    && String.length(own.word) < String.length(t.word)
    && String.is_suffix(t.word, ~suffix=own.word)
    && is_symbol(own.word.[0])
    && fst(entered_at(case, t.start + String.length(t.word) - 1))
    < fst(entered_at(case, t.start));
  List.exists(forms, ~f=taker =>
    switch (taker.tokens) {
    | [] => false
    | [opener, ...rest] =>
      List.exists(rest, ~f=own =>
        held_by_two_around(~opener, ~own)
        || List.exists(forms, ~f=({ tokens, _ }) =>
             List.exists(tokens, ~f=takes_half(~opener, ~own))
             || (
               switch (tokens) {
               | [] => false
               | [owner, ..._] =>
                 List.exists(words_in([own.word], tokens), ~f=t =>
                   takes(~opener, ~own, ~owner, ~t)
                   || is_label_eq(~owner, t)
                   && !out_of_reach(~opener, ~own, rest, t)
                   && takes(~opener, ~own, ~owner=t, ~t)
                 )
               }
             )
           )
      )
    }
  );
};

/* Where two pieces meet inside a token, the right one entered first. */
let split_tokens = (case: case): list((string, string)) =>
  List.concat_map(forms_of(case), ~f=({ tokens, _ }) =>
    List.concat_map(tokens, ~f=({ word, start, _ }: token) =>
      List.range(1, String.length(word))
      |> List.filter(~f=i =>
           Poly.(
             fst(entered_at(case, start + i))
             < fst(entered_at(case, start + i - 1))
           )
         )
      |> List.map(~f=i =>
           (String.prefix(word, i), String.drop_prefix(word, i))
         )
    )
  );

/* `typ` before a complete `fun`, or `pa` before `use`, stays separate as joining
   would take the form apart. */
let keyword_before_form = (case: case): bool =>
  List.exists(split_tokens(case), ~f=((_, right)) =>
    String.equal(right, "fun") || String.equal(right, "use")
  );

/* `type t = a in 1` as a module's item is a definition with a stray `in`, or an
   expression, or its `in` is a form's around it. */
let has_definition_with_in_as_item = (tree: tree): bool => {
  let rec is_definition = (Node(kind, parts): tree) =>
    Poly.equal(kind, E)
    && (
      switch (parts) {
      | [Text(s), Sub(_), ..._] when !String.is_empty(s) =>
        List.exists(["let ", "type ", "module "], ~f=prefix =>
          String.is_prefix(s, ~prefix)
        )
      /* An item too in `{a; let x = a in a}`. */
      | _ =>
        List.exists(
          parts,
          ~f=
            fun
            | Text(_) => false
            | Sub(t) => is_definition(t),
        )
      }
    );
  let rec has = (Node(kind, parts): tree) =>
    List.exists(
      parts,
      ~f=
        fun
        | Text(_) => false
        | Sub(t) => Poly.equal(kind, M) && is_definition(t) || has(t),
    );
  has(tree);
};
let definition_with_in_as_item = (case: case): bool =>
  has_definition_with_in_as_item(case.tree);

type exception_ = {
  name: string,
  covers: (case, difference) => bool,
  /* When it shows. All that it can do is that some token is read otherwise. */
  shows: list(stage),
  /* The smallest that differ, and how. */
  examples: list((case, (stage, difference))),
};

let node = (kind, form, parts): tree => {
  let texts =
    switch (String.split(form, ~on='%')) {
    | [first, ...rest] => [
        first,
        ...List.map(rest, ~f=String.drop_prefix(_, 1)),
      ]
    | [] => []
    };
  Node(
    kind,
    List.mapi(texts, ~f=(i, text) =>
      i == 0
        ? [Text(text)] : [Sub(List.nth_exn(parts, i - 1)), Text(text)]
    )
    |> List.concat,
  );
};
let leaf = (kind, text) => Node(kind, [Text(text)]);

/* Read each template with its holes filled by leaves. Checking the resulting
   tiles catches a forgotten sort even when another sort spells it identically. */
let samples = kind => {
  let fill = template => {
    let parts =
      String.split(template, ~on='%')
      |> List.drop(_, 1)
      |> List.map(~f=s => {
           let k = kind_of_letter(s.[0]);
           leaf(k, List.hd_exn(leaves(k)));
         });
    text_of(node(kind, template, parts));
  };
  leaves(kind) @ List.map(forms(kind), ~f=fill);
};

let generated_tiles = () =>
  List.concat_map(
    [
      (E, Sort.Exp),
      (P, Pat),
      (T, Typ),
      (TP, TPat),
      (M, Mod),
      (S, Sig),
      (DE, Drv(Exp)),
      (DT, Drv(Typ)),
      (DP, Drv(Pat)),
    ],
    ~f=((kind, root)) =>
    List.concat_map(samples(kind), ~f=text =>
      Parser.to_segment(text, ~root) |> Option.value_exn |> readings
    )
  );

/* Only typed syntax. The non-expanding derivation forms have no
   keystroke that makes their delimiters into a single tile. */
let excluded = (family: Form.family, sort: Sort.t) =>
  switch (family, sort) {
  | (Subst, Drv(Exp | Typ)) /* [ opens a list */
  | (Glb, Drv(Typ)) /* glb and ( are two tokens */
  | (Parens, Drv(Prop)) => true /* of_prop takes Drv(Exp) */
  | _ => false
  };

let internal = (atom: Form.atomic_form) =>
  switch (atom) {
  | ImplicitHoleMarker /* serialized operand hole */
  | ConcaveHoleMarker /* serialized operator hole */
  | InfixDelimiterPrefix /* temporary mold of a partial delimiter */
  | ProjectorInvoke => true /* editor trigger, exercised by projected */
  | _ => false
  };

let missing_atoms = missing =>
  List.concat_map(
    Form.all_of_atomic_form,
    ~f=atom => {
      let (accepts, molds) = Form.get_atomic_form(atom);
      let matches = (form: Form.t) =>
        switch (form) {
        | Tok(word) => accepts(word)
        | Compound(_)
        | TokInfix(_) => false
        };
      internal(atom)
        ? []
        : List.concat_map(molds, ~f=(mold: Mold.t) =>
            missing(Form.show_atomic_form(atom), mold.out, matches)
          );
    },
  );

let check_forms = () => {
  let tiles = generated_tiles();
  let missing = (name, sort, matches) =>
    List.exists(tiles, ~f=((_, (form, s, _))) =>
      Sort.equal(s, sort) && matches(form)
    )
      ? [] : [name ++ " at " ++ Sort.show(sort)];
  let compounds =
    List.concat_map(Form.forms, ~f=((family, def: Form.def)) =>
      excluded(family, def.mold.out)
        ? []
        : missing(
            Form.show_family(family),
            def.mold.out,
            Form.equal(Compound(family)),
          )
    );
  Alcotest.(check(list(string)))(
    "forms missing from typing orders",
    [],
    compounds @ missing_atoms(missing),
  );
};

/* `ranks` are the pieces' places in the order of entering, from 1. */
let example = (~entry=Typed, ~retyped=0, tree, pieces, ranks): case => {
  let n = String.length(text_of(tree));
  assert(String.equal(text_of(tree), String.concat(pieces)));
  let thousandths = i => (i * 1000 + n - 1) / n;
  {
    tree,
    cuts:
      List.drop_last_exn(pieces)
      |> List.folding_map(
           ~init=0,
           ~f=(start, piece) => {
             let stop = start + String.length(piece);
             (stop, thousandths(stop));
           },
         ),
    ranks: List.map(ranks, ~f=r => r - 1),
    entry,
    retyped: thousandths(retyped),
  };
};

let in_segment = (covers, case, difference) =>
  switch (difference) {
  | In_segment(_) => covers(case)
  | _ => false
  };

let known_exceptions: list(exception_) = [
  {
    /* An empty pair beside a hole can still leave two shards. */

    name: "a literal entered as separate tokens",
    covers: (_, difference) =>
      switch (difference) {
      | Split_atom(_) => true
      | _ => false
      },
    shows: [Entering],
    examples: [
      (
        example(leaf(E, "!()*"), ["!()", "*"], [2, 1]),
        (Entering, Split_atom("()")),
      ),
    ],
  },
  {
    name: "chosen when typed (2888/F18)",
    covers: in_segment(chosen_when_typed),
    shows: [Entering],
    examples: [
      (
        example(
          node(
            E,
            "of_jdmt %d end",
            [
              node(
                DE,
                "consistent %u ~ %u",
                [leaf(DT, "a"), leaf(DT, "a")],
              ),
            ],
          ),
          ["of_jdmt ", "consistent a ~ a end"],
          [2, 1],
        ),
        (Entering, In_segment("consistent")),
      ),
      (
        example(
          node(
            E,
            "case %e | %p => %e end",
            [leaf(E, "a"), leaf(P, "b"), leaf(E, "c")],
          ),
          ["case ", "a | b => c end"],
          [2, 1],
        ),
        (Entering, In_segment("|")),
      ),
      (
        example(
          node(E, "hint 1 test %e end", [leaf(E, "2")]),
          ["hint ", "1 test 2 end"],
          [2, 1],
        ),
        (Entering, In_segment("hint")),
      ),
      (
        example(
          node(
            E,
            "of_alfa_typ %u end",
            [node(DT, "rec a -> %u", [leaf(DT, "a + 1")])],
          ),
          ["of_alfa_typ ", "rec a -> a + 1 end"],
          [2, 1],
        ),
        (Entering, In_segment("rec")),
      ),
      (
        example(
          node(
            E,
            "%e : %t",
            [
              leaf(E, "1"),
              node(
                T,
                "{ %s; %s }",
                [leaf(S, "let x : Int"), leaf(S, "type T = Int -> Int")],
              ),
            ],
          ),
          ["1 : ", "{ let x : Int; type T = Int -> Int }"],
          [2, 1],
        ),
        (Entering, In_segment("let")),
      ),
    ],
  },
  {
    name: "a delimiter taken by another form",
    covers: in_segment(delimiter_taken),
    shows: [Entering],
    examples: [
      (
        example(
          node(
            E,
            "of_ctx %d end",
            [node(DE, "valid %u end", [leaf(DT, "a * 1")])],
          ),
          ["of_ctx valid a * 1 ", "end end"],
          [2, 1],
        ),
        (Entering, In_segment("of_ctx")),
      ),
    ],
  },
  {
    name: "the start of a keyword before a whole form",
    covers: in_segment(keyword_before_form),
    shows: [Entering],
    examples: [
      (
        example(
          node(E, "typfun %q -> %e", [leaf(TP, "t"), leaf(E, "1")]),
          ["typ", "fun t -> 1"],
          [2, 1],
        ),
        (Entering, In_segment("typfun")),
      ),
    ],
  },
  {
    name: "a definition with an `in` as a module's item",
    covers: in_segment(definition_with_in_as_item),
    shows: [Entering, Retyping],
    examples: [
      (
        example(
          node(
            E,
            "{%m}",
            [
              node(
                M,
                "%e",
                [
                  node(
                    E,
                    "type %q = %t in %e",
                    [leaf(TP, "t"), leaf(T, "a"), leaf(E, "1")],
                  ),
                ],
              ),
            ],
          ),
          ["{", "ty", "pe t = a in 1}"],
          [3, 1, 2],
        ),
        (Entering, In_segment("type")),
      ),
    ],
  },
];

/* Whether an exception covers the case, and it fails as that one does. */
let excused = (case: case, (stage, difference)): bool =>
  List.exists(known_exceptions, ~f=({ covers, shows, _ }) =>
    List.mem(shows, stage, ~equal=Poly.equal) && covers(case, difference)
  );

/* --- The check --- */

let gen_case = (~size): QCheck.Gen.t(case) => {
  open QCheck.Gen;
  let* n = int_bound(size);
  let* tree = gen_tree(E, n);
  let* two = bool;
  let* cuts = list_size(return(two ? 2 : 1), int_bound(1000));
  let* ranks = shuffle_list(two ? [0, 1, 2] : [0, 1]);
  let* typed = bool;
  let+ retyped = int_bound(999);
  {
    tree,
    cuts,
    ranks,
    entry: typed ? Typed : Pasted,
    retyped,
  };
};

/* One part replaced by a leaf, or by a smaller one of its own. */
let rec shrink_tree = (Node(kind, parts): tree): list(tree) => {
  let is_sub =
    fun
    | Sub(_) => true
    | Text(_) => false;
  let to_leaf =
    List.exists(parts, ~f=is_sub)
      ? List.take(leaves(kind), 1) |> List.map(~f=leaf(kind)) : [];
  let to_part =
    List.filter_map(
      parts,
      ~f=
        fun
        | Sub(Node(k, _) as t) when Poly.equal(k, kind) => Some(t)
        | Sub(_)
        | Text(_) => None,
    );
  let within =
    List.concat_mapi(parts, ~f=(i, part) =>
      switch (part) {
      | Text(_) => []
      | Sub(t) =>
        List.map(shrink_tree(t), ~f=t =>
          Node(kind, List.mapi(parts, ~f=(j, p) => i == j ? Sub(t) : p))
        )
      }
    );
  to_leaf @ to_part @ within;
};

let arb_case = (~size) =>
  QCheck.make(gen_case(~size), ~print=show_case, ~shrink=(case, yield) =>
    List.iter(shrink_tree(case.tree), ~f=tree =>
      yield({
        ...case,
        tree,
      })
    )
  );

let any_order = {
  let cases = size => arb_case(~size);
  QuickAndSlow.law(
    ~quick=5,
    ~count=2000,
    ~slow_cases=cases(5),
    "reads as the text read whole",
    cases(3),
    case =>
    switch (check(case)) {
    | None => true
    | Some(failure) =>
      excused(case, failure)
      || QCheck.Test.fail_reportf("%s", show_failure(failure))
    }
  );
};

let example_case = (~speed=`Quick, { name, covers, examples, _ }: exception_) =>
  Alcotest.test_case(name, speed, () =>
    List.iter(
      examples,
      ~f=((example, failure)) => {
        let shown = show_case(example);
        Alcotest.(check(bool))(
          "covered: " ++ shown,
          true,
          covers(example, snd(failure)),
        );
        Alcotest.(check(option(string)))(
          "fails so, or strike it from the exceptions if it does not: "
          ++ shown,
          Some(show_failure(failure)),
          Option.map(check(example), ~f=show_failure),
        );
        Alcotest.(check(bool))(
          "is excused: " ++ shown,
          true,
          excused(example, failure),
        );
      },
    )
  );

/* --- Edits to a program that may be broken --- */

type folded =
  /* Backspace or Delete, on the left or right of it. */
  | Key_beside(Util.Direction.t, Util.Direction.t)
  | Unfold;

/* One edit of a program that was typed in order, by offsets in its text. */
type edit =
  | Type(int, string)
  /* Select from the one offset to the other, and type the opening bracket. */
  | Wrap(int, int, string)
  /* Select from the one offset to the other, and delete it. */
  | Cut(int, int)
  /* Backspace or Delete at the offset. */
  | Key(int, Util.Direction.t)
  /* Select from the one offset to the other, and type or paste over it. */
  | Over(entry, int, int, string)
  /* Copy from the one offset to the other, and paste that at the third. */
  | Copied(int, int, int)
  /* Fold what is between the two, and do this to the projector. */
  | Folded(int, int, folded)
  /* Accept the completion that is offered at the offset, or all there are. */
  | Complete(int)
  | Complete_all(int)
  /* Accept a suggestion of the assistant's. */
  | Suggested(int, string);

let without = (text, from, until) =>
  String.prefix(text, from) ++ String.drop_prefix(text, until);

let closing =
  fun
  | "(" => ")"
  | "[" => "]"
  | "{" => "}"
  | c => failwith("closing: " ++ c);

let text_after = (text, edit): string => {
  let insert = (s, i, text) =>
    String.prefix(text, i) ++ s ++ String.drop_prefix(text, i);
  switch (edit) {
  | Type(i, s) => insert(s, i, text)
  | Suggested(i, s) => insert(s, i, text)
  | Copied(from, until, i) =>
    insert(String.slice(text, from, until), i, text)
  /* `completed` and `one_of` say what they do. */
  | Complete(_)
  | Complete_all(_)
  | Key(_)
  | Folded(_) => text
  | Wrap(from, until, c) =>
    text |> insert(closing(c), until) |> insert(c, from)
  | Cut(from, until) => without(text, from, until)
  | Over(entry, from, until, s) =>
    /* A quote typed over a selection goes around it. */
    let s =
      Poly.equal(entry, Typed) && String.equal(s, "\"")
        ? s ++ String.slice(text, from, until) ++ s
        : Util.StringUtil.unix_linebreaks(s);
    insert(s, from, without(text, from, until));
  };
};

let rec select_until = (~tries=1000, from, until, z) =>
  tries == 0
  || String.length(
       Printer.copied(~shown=false, ~holes="", ~concave_holes="", z).text,
     )
  >= until
  - from
    ? z
    : select_until(
        ~tries=tries - 1,
        from,
        until,
        perform(z, Select(Resize(Local(Right, ByChar)))),
      );

/* The text that a completion should give: whichever it does, if that has all of
   `text`, else `text`. One completion adds to a single place. */
let completed = (~all: bool, text, z): string => {
  let after = print(Zipper.unselect_and_zip(~erase_buffer=true, z));
  let rec is_within = (text, after) =>
    switch (text, after) {
    | ([], _) => true
    | ([_, ..._], []) => false
    | ([c, ...text], [d, ...after]) =>
      is_within(Char.equal(c, d) ? text : [c, ...text], after)
    };
  let length = String.length(text);
  let in_one_place = i =>
    String.is_prefix(after, ~prefix=String.prefix(text, i))
    && String.is_suffix(after, ~suffix=String.drop_prefix(text, i));
  let kept =
    String.length(after) >= length
    && (
      all
        ? is_within(String.to_list(text), String.to_list(after))
        : List.exists(List.range(0, length + 1), ~f=in_one_place)
    );
  kept ? after : text;
};

/* The text among `texts` that there is, or else the first. */
let one_of = (texts, z): string => {
  let after = print(Zipper.unselect_and_zip(~erase_buffer=true, z));
  List.find(texts, ~f=String.equal(after))
  |> Option.value(~default=List.hd_exn(texts));
};

/* `text` with its lines indented as the editor did. */
let indented = (text, z): string => {
  let after = print(Zipper.unselect_and_zip(~erase_buffer=true, z));
  let flush = Util.StringUtil.(replace(regexp("\n *"), _, "\n"));
  String.equal(flush(text), flush(after)) ? after : text;
};

/* What a Backspace or a Delete at the offset can leave: it deletes the character
   there, if not a hole. */
let after_key = (text, i, d: Util.Direction.t): list(string) =>
  switch (d) {
  | Left when i > 0 => [without(text, i - 1, i), text]
  | Right when i < String.length(text) => [without(text, i, i + 1), text]
  | Left
  | Right => [text]
  };

/* Fold what is selected, and do this to the projector, which stands for a part
   of the text. None if it is no term. */
let fold_and = (text, z, then_): option((string, Zipper.t)) => {
  open Util.OptUtil.Syntax;
  let ids = z => {
    let found = ref([]);
    let _ =
      ZipperBase.MapPiece.go(
        p => {
          switch (p) {
          | Projector(pr) => found := [pr, ...found^]
          | Tile(_)
          | Grout(_)
          | Secondary(_) => ()
          };
          [p];
        },
        z,
      );
    found^;
  };
  let z = perform(z, Project(SetIndicated(Specific(Fold))));
  let z = perform(z, Unselect);
  let* pr = List.hd(ids(z));
  let at = side => Move.jump_to_side_of_id(side, z, pr.id);
  let* start = at(Left);
  let from = offset(start);
  let until = from + String.length(print(Piece.unparenthesize(pr.syntax)));
  let+ (z, action, texts) =
    switch (then_) {
    | Unfold =>
      let+ z = Zipper.select(Right, start);
      (z, Action.Project(RemoveIndicated), [text]);
    | Key_beside(side, d) =>
      let+ z = at(side);
      let texts =
        switch (side, d) {
        | (Right, Left) => [text]
        | (Left, Right) => [without(text, from, until)]
        | (Left, Left) => after_key(text, from, Left)
        | (Right, Right) => after_key(text, until, Right)
        };
      (z, Action.Destruct(Local(d, ByChar)), texts);
    };
  let z = perform(z, action);
  (one_of(texts, z), z);
};

/* The zipper keeps the whole boundary tokens of a partial selection.
   Compare what would actually be copied, including both inner offsets. */
let selected = z =>
  Printer.copied(~shown=false, ~holes="", ~concave_holes="", z).text;

let check_ids = seg => {
  let ids =
    EditingPrelude.find_tiles(_ => true, seg)
    |> List.map(~f=(t: Tile.t) => t.id);
  if (List.contains_dup(ids, ~compare=Id.compare)) {
    failwith("two tiles share an id in " ++ print(seg));
  };
};

let check_selection = (before: Zipper.t, a: Action.t, after) => {
  let words = String.filter(~f=c => !Char.is_whitespace(c));
  let check = (f, expected) => {
    let got = selected(after);
    if (!String.equal(f(expected), f(got))) {
      failwith(
        Printf.sprintf(
          "%s selected %S instead of %S",
          Action.show(a),
          got,
          expected,
        ),
      );
    };
  };
  switch (a) {
  | Insert(c) when Token.is_opening_bracket(c) =>
    /* A boundary inside a literal rounds out to keep it closed. */
    let literal = p =>
      Option.exists(Piece.token_of(p), ~f=Token.is_string_or_comment);
    let content = before.selection.content;
    if (!(
          Zipper.has_char_selection(before)
          && (
            Option.exists(List.hd(content), ~f=literal)
            || Option.exists(List.last(content), ~f=literal)
          )
        )) {
      check(Fn.id, selected(before));
    };
  | AdjustIndent(_)
  | Format(_) => check(words, selected(before))
  | _ => ()
  };
};

/* What there is after each key of the edit, with the text it should have. */
let steps_from = (z, text, edit): list((string, Zipper.t)) => {
  let selected = (from, until) =>
    z |> move_to(from) |> select_until(from, until);
  let after = z => [(indented(text_after(text, edit), z), z)];
  switch (edit) {
  | Type(i, s)
  | Over(Typed, i, _, s) when !String.is_empty(s) =>
    let (init, prefix) =
      switch (edit) {
      | Over(Typed, _, until, _) => (
          selected(i, until),
          (s => Over(Typed, i, until, s)),
        )
      | _ => (move_to(i, z), (s => Type(i, s)))
      };
    List.folding_map(
      List.range(1, String.length(s) + 1),
      ~init,
      ~f=(z, n) => {
        let z = enter(Typed, z, String.of_char(s.[n - 1]));
        (z, (text_after(text, prefix(String.prefix(s, n))), z));
      },
    );
  | Wrap(from, until, c) =>
    let before = selected(from, until);
    let z = perform(before, Insert(c));
    check_selection(before, Insert(c), z);
    after(z);
  | Cut(from, until) =>
    after(
      selected(from, until) |> perform(_, Destruct(Local(Left, ByChar))),
    )
  | Key(i, d) =>
    let z = perform(move_to(i, z), Destruct(Local(d, ByChar)));
    [(one_of(after_key(text, i, d), z), z)];
  | Type(_, _)
  | Over(Typed, _, _, _) => after(z)
  | Over(Pasted, from, until, s) =>
    after(selected(from, until) |> perform(_, Paste(s)))
  | Copied(from, until, i) =>
    let copied = selected(from, until);
    let s =
      Printer.copied(~shown=false, ~holes="", ~concave_holes="", copied).text;
    /* As CodeEditable does: not for a part of a token. */
    let content = copied.selection.content;
    let cache = Parser.segment_cache^;
    if (String.equal(print(content), s)) {
      Parser.set_segment_cache(Some(content), s);
    };
    Exn.protect(
      ~f=() => after(perform(move_to(i, z), Paste(s))),
      ~finally=() => Parser.segment_cache := cache,
    );
  | Folded(from, until, then_) => [
      fold_and(text, selected(from, until), then_)
      |> Option.value(~default=(text, z)),
    ]
  | Complete(i) =>
    let z = perform(move_to(i, z), ApplyCompletion(Next));
    [(completed(~all=false, text, z), z)];
  | Complete_all(i) =>
    let z = perform(move_to(i, z), ApplyCompletion(All));
    [(completed(~all=true, text, z), z)];
  | Suggested(i, s) =>
    let z = move_to(i, z);
    switch (z.caret) {
    /* Inside a token there is no place for one. */
    | Inner(_) => [(text, z)]
    | Outer =>
      let shown = perform(z, Buffer(Set(LLM(s))));
      ignore(MakeTerm.from_zip_for_sem(shown, ~root=Exp));
      after(perform(shown, Buffer(Accept)));
    };
  };
};

let steps = (text, edit) =>
  steps_from(enter(Typed, Zipper.init(), text), text, edit);

[@deriving show]
type fault =
  | Raises(string)
  | Other_text(string)
  | Stale_molds
  | Stale_holes
  | Read_otherwise;

/* A second pass on the same pieces must preserve even the sorts, the
   placement of holes among spaces and the spaces owed. Only the IDs of
   newly made holes can differ. */
let unsettled = (~root, ~z: Zipper.t, seg) => {
  let without_grout_ids =
    Zipper.MapPiece.of_segment(
      fun
      | Grout(g) => [
          Grout({
            ...g,
            id: Id.invalid,
          }),
        ]
      | p => [p],
    );
  /* A probe on an empty operand makes it explicit, as when saved. */
  let operands =
    Zipper.MapPiece.of_segment(
      fun
      | Grout({ shape: Convex, _ } as g)
          when List.Assoc.mem(z.refractors.manuals, g.id, ~equal=Id.equal) => [
          Piece.mk_tile((Tok(Token.implicit_hole_marker), Exp), []),
        ]
      | p => [p],
      seg,
    );
  let outside = Nib.Shape.concave();
  /* The missing operator before a probed group is significant too.
     Spell it as in a saved program so the bare remold cannot read
     the group as a call. Check the actual holes separately below. */
  let marked =
    List.is_empty(z.refractors.manuals)
      ? seg
      : Segment.map_deep(
          scope =>
            List.mapi(scope, ~f=(i, p) =>
              switch ((p: Piece.t)) {
              | Grout({ shape: Concave, _ }) =>
                switch (
                  Segment.next_content(
                    ~skip=Segment.skip_secondary,
                    scope,
                    i + 1,
                  )
                ) {
                | Some((_, Tile({ id, sort, form, _ })))
                    when
                      (
                        Poly.equal(form, Form.Compound(Parens))
                        || Poly.equal(form, Form.Tok(Token.empty_tuple))
                      )
                      && List.Assoc.mem(
                           z.refractors.manuals,
                           id,
                           ~equal=Id.equal,
                         ) =>
                  Piece.mk_tile((Tok(Token.concave_hole_marker), sort), [])
                | _ => p
                }
              | _ => p
              }
            ),
          seg,
        );
  if (!Poly.equal(marked, Segment.remold_deep(marked, root))) {
    Some(Stale_molds);
  } else if (!
               Poly.equal(
                 without_grout_ids(operands),
                 without_grout_ids(
                   Segment.regrout((outside, outside), operands),
                 ),
               )) {
    Some(Stale_holes);
  } else {
    None;
  };
};

let fault_of = (text, z): option(fault) => {
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  check_ids(seg);
  if (!String.equal(print(seg), text)) {
    Some(Other_text(print(seg)));
  } else {
    let _: MakeTerm.t = MakeTerm.from_zip_for_sem(z, ~root=Exp);
    unsettled(~root=Exp, ~z, seg);
  };
};

let rec tokens_in = (seg: Segment.t): list(string) =>
  List.concat_map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      List.concat_mapi(t.shards, ~f=(i, shard) =>
        [
          List.nth_exn(Tile.label(t), shard),
          ...Option.value_map(
               List.nth(t.children, i),
               ~default=[],
               ~f=tokens_in,
             ),
        ]
      )
    | Grout(_)
    | Secondary(_)
    | Projector(_) => []
    }
  );

/* Whether what is between the offsets has or touches a delimiter of a form of
   several, or without it there is one that only typing makes one: the first of
   its form. */
let takes_delimiter = (text, from, until): bool => {
  let rec delimiters = (start, seg: Segment.t): (int, list((int, int))) =>
    List.fold(seg, ~init=(start, []), ~f=((start, found), p: Piece.t) =>
      switch (p) {
      | Tile(t) =>
        List.foldi(
          t.shards,
          ~init=(start, found),
          ~f=(i, (start, found), shard) => {
            let stop =
              start + String.length(List.nth_exn(Tile.label(t), shard));
            let found =
              List.length(Tile.label(t)) > 1
                ? [(start, stop), ...found] : found;
            switch (List.nth(t.children, i)) {
            | None => (stop, found)
            | Some(child) =>
              let (stop, inside) = delimiters(stop, child);
              (stop, inside @ found);
            };
          },
        )
      | Grout(_)
      | Secondary(_)
      | Projector(_) => (start + String.length(print([p])), found)
      }
    );
  let kept = without(text, from, until);
  let start =
    String.rfindi(String.prefix(kept, from), ~f=(_, c) => !is_word(c))
    |> Option.value_map(~default=0, ~f=i => i + 1);
  let stop =
    String.lfindi(kept, ~pos=from, ~f=(_, c) => !is_word(c))
    |> Option.value(~default=String.length(kept));
  Form.Expansion.is_leading(String.slice(kept, start, stop))
  || List.exists(snd(delimiters(0, read_whole(text))), ~f=((start, stop)) =>
       start <= until && from <= stop
     );
};

/* Whether the program reads otherwise than its text read whole, where the text
   had all its delimiters before the edit and has them after it. An edit is not
   the text typed anew, so it may where:
   - two tokens came to touch, or one letter was put before a word: they stay
     two until something is typed at their end;
   - a delimiter was deleted, or typed or wrapped into: the form's others stay
     its own, and so do the two of a form that a wrapping comes between;
   - deleting made a keyword of a longer word: only typing expands one;
   - an `=`, an arrow, an `else` or an `end` was put before a form's own, or a
     `>` before that of an `@<`, as when an arrow is taken apart;
   - a form or a symbol got another place, which would not have read as that
     there: a `rec` where no type is, the `|` of what is now a `case`. */
let reads_otherwise = (~before: string, edit, text, z): bool => {
  let whole = seg => List.is_empty(Segment.incomplete_tiles_deep(seg));
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  let read = read_whole(text);
  let touches = i =>
    List.exists([i - 1, i], ~f=i =>
      i >= 0 && i < String.length(before) && !Char.is_whitespace(before.[i])
    );
  let has = List.exists(~f=List.mem(tokens_in(read), ~equal=String.equal));
  let again = word =>
    List.count(tokens_in(read), ~f=String.equal(word)) > 1;
  let read_by_place = ["|", "=>", "@<", "rec", "poly"];
  let read_by_order =
    has(["=", "in"]) || List.exists(["->", "end", "then", "else"], ~f=again);
  let else_ = (from, until) =>
    read_by_order || !whole(seg) && takes_delimiter(before, from, until);
  let may =
    has(read_by_place)
    || (
      switch (edit) {
      | Type(i, _) => touches(i) && !whole(seg)
      | Cut(from, until)
      | Over(_, from, until, _)
      | Wrap(from, until, _) => else_(from, until)
      | Key(i, Left) => else_(Int.max(0, i - 1), i)
      | Key(i, Right) => else_(i, i + 1)
      | Suggested(i, _)
      | Copied(_, _, i) => else_(i, i)
      | Complete(_)
      | Complete_all(_)
      | Folded(_) => read_by_order
      }
    );
  whole(read)
  && whole(read_whole(before))
  && List.equal(String.equal, tokens_in(seg), tokens_in(read))
  && Option.is_some(
       FastParse.as_typed(
         ~place={
           local: Exp,
           parent: Exp,
           in_case: lazy(false),
         },
         seg,
       ),
     )
  && !may
  && Option.is_some(
       difference(
         ~except=
           fun
           /* Like chosen_when_typed: a test entered before its hint already
              owns the end. Only the incomplete hint may differ here. */
           | (
               ("hint", (Compound(HintedTest), _, [0, 1, 2])),
               ("hint", (Compound(HintedTest), _, [0])),
             ) =>
             switch (edit) {
             | Type(_, "hint ") => true
             | _ => false
             }
           /* A copied delimiter goes before the one already paired.
              Reading from scratch pairs the first instead. */
           | (
               ("~" as word, (Compound(Consistent), _, [0, 1])),
               ("~", (Tok("~"), _, [0])),
             )
           | (
               (
                 "with" as word,
                 (
                   Compound(MatchedSum | MatchedProd | MatchedArrow),
                   _,
                   [0, 1],
                 ),
               ),
               ("with", (Tok("with"), _, [0])),
             ) =>
             switch (edit) {
             | Copied(_, _, _) => again(word)
             | _ => false
             }
           | _ => false,
         text,
         read,
         z,
       ),
     );
};

/* After each key, and as the caret leaves the place, which takes what was
   edited apart and puts it together again. */
let fault_after = (text, edit): option(fault) =>
  switch (
    {
      let steps = steps(text, edit);
      let (last_text, last) = List.last_exn(steps);
      let left =
        List.folding_map(
          List.range(0, 3),
          ~init=last,
          ~f=(z, _) => {
            let z = perform(z, Move(Local(Right, ByToken)));
            (z, (last_text, z));
          },
        );
      List.find_map(steps @ left, ~f=((now, z)) =>
        switch (fault_of(now, z)) {
        | Some(fault) => Some(fault)
        | None =>
          reads_otherwise(~before=text, edit, now, z)
            ? Some(Read_otherwise) : None
        }
      );
    }
  ) {
  | exception e => Some(Raises(Exn.to_string(e)))
  | fault => fault
  };

let show_edit = ((text, edit)): string =>
  switch (edit) {
  | Type(i, s) => Printf.sprintf("\"%s\", at %d type \"%s\"", text, i, s)
  | Wrap(from, until, c) =>
    Printf.sprintf(
      "\"%s\", select \"%s\" (%d) and type \"%s\"",
      text,
      String.slice(text, from, until),
      from,
      c,
    )
  | Cut(from, until) =>
    Printf.sprintf(
      "\"%s\", delete \"%s\" (%d)",
      text,
      String.slice(text, from, until),
      from,
    )
  | Key(i, d) =>
    Printf.sprintf(
      "\"%s\", at %d press %s",
      text,
      i,
      Util.Direction.equal(d, Left) ? "Backspace" : "Delete",
    )
  | Copied(from, until, i) =>
    Printf.sprintf(
      "\"%s\", copy \"%s\" (%d) and paste it at %d",
      text,
      String.slice(text, from, until),
      from,
      i,
    )
  | Folded(from, until, then_) =>
    Printf.sprintf(
      "\"%s\", fold \"%s\" (%d) and %s",
      text,
      String.slice(text, from, until),
      from,
      switch (then_) {
      | Unfold => "unfold it"
      | Key_beside(side, d) =>
        (Util.Direction.equal(d, Left) ? "press Backspace" : "press Delete")
        ++ (Util.Direction.equal(side, Left) ? " before it" : " after it")
      },
    )
  | Over(entry, from, until, s) =>
    Printf.sprintf(
      "\"%s\", select \"%s\" (%d) and %s \"%s\"",
      text,
      String.slice(text, from, until),
      from,
      switch (entry) {
      | Typed => "type"
      | Pasted => "paste"
      },
      s,
    )
  | Complete(i) =>
    Printf.sprintf("\"%s\", at %d accept the completion", text, i)
  | Complete_all(i) =>
    Printf.sprintf("\"%s\", at %d accept all completions", text, i)
  | Suggested(i, s) =>
    Printf.sprintf("\"%s\", at %d accept the suggested \"%s\"", text, i, s)
  };

/* The text's words, spaces and symbols. */
let tokens_of = (text): list(string) =>
  String.to_list(text)
  |> List.group(~break=(a, b) =>
       !(is_word(a) && is_word(b) || is_symbol(a) && is_symbol(b))
     )
  |> List.map(~f=String.of_char_list);

/* A program with, more often than not, two of its delimiters swapped or one of
   them missing; then a form opened in it, or a part of it, whole tokens or not,
   wrapped, deleted, typed or pasted over, copied, or folded, with something done
   to the projector; or a completion or a suggestion accepted. */
let gen_edit = (~size): QCheck.Gen.t((string, edit)) => {
  open QCheck.Gen;
  let is_delimiter = t => String.length(t) > 1 || !is_word(t.[0]);
  let break_ = (tokens): t(list(string)) => {
    let places =
      List.filter_mapi(tokens, ~f=(i, t) =>
        is_delimiter(t) && !String.equal(t, " ") ? Some(i) : None
      );
    switch (places) {
    | [] => return(tokens)
    | [_, ..._] =>
      let* i = oneof_list(places);
      let* j = oneof_list(places);
      let nth = List.nth_exn(tokens);
      oneof_list([
        List.filteri(tokens, ~f=(k, _) => k != i),
        List.mapi(tokens, ~f=(k, t) =>
          k == i ? nth(j) : k == j ? nth(i) : t
        ),
      ]);
    };
  };
  let* tree = int_bound(size) >>= gen_tree(E);
  /* No quoted label or string: an edit in one is an edit of its quotes (see `at`). */
  let tokens =
    text_of(tree)
    |> String.substr_replace_all(~pattern="`a-b`", ~with_="c")
    |> String.substr_replace_all(~pattern={|"b"|}, ~with_="b")
    |> tokens_of;
  let* times = int_bound(2);
  let* tokens =
    List.fold(List.range(0, times), ~init=return(tokens), ~f=(tokens, _) =>
      tokens >>= break_
    );
  /* The caret does not stop between the spaces that indent a line. */
  let tokens = List.drop_while(tokens, ~f=String.equal(" "));
  let text = String.concat(tokens);
  let stops =
    List.folding_map(
      tokens,
      ~init=0,
      ~f=(start, t) => {
        let stop = start + String.length(t);
        (stop, stop);
      },
    );
  let stop = oneof_list([0, ...stops]);
  let opener =
    oneof_list([
      "let ",
      "if ",
      "test ",
      "hint ",
      "case ",
      "fun ",
      "type ",
      "(",
      "[",
      "{",
      "of_alfa_exp ",
      "of_alfa_typ ",
      "of_alfa_pat ",
    ]);
  let anywhere = int_bound(String.length(text));
  let* by_char = bool;
  let* i = by_char ? anywhere : stop;
  let* j = by_char ? anywhere : stop;
  let (from, until) = (Int.min(i, j), Int.max(i, j));
  let typed = opener >|= (s => Type(i, s));
  /* What a type or a signature has in it is not what an expression has. */
  let pasted =
    oneof_list([
      "Int",
      "Int -> Int",
      "1 : proof_of",
      "1 : Int",
      "(1 : A + B)",
      "1 : {let x : Int; type t = Int}",
      "{let x = 1; type t = Int}",
      "type t = Int in 1",
      "\"a b\"",
    ]);
  let suggested =
    oneof_list([
      "Int",
      "1",
      "1 + 2",
      "= 1 in",
      "end",
      "-> 1",
      ") + (",
      "{1}",
      "| 1 => 2",
      "x",
    ]);
  let direction = oneof_list([Util.Direction.Left, Right]);
  let accepted =
    oneof([
      return(Complete(i)),
      return(Complete_all(i)),
      oneof([pasted, suggested]) >|= (s => Suggested(i, s)),
      oneof([pasted, return("a\r\nb")])
      >|= (s => Over(Pasted, from, until, s)),
    ]);
  let+ edit =
    from == until
      ? oneof([typed, accepted, direction >|= (d => Key(i, d))])
      : oneof([
          typed,
          accepted,
          direction >|= (d => Key(i, d)),
          {
            let* k = anywhere;
            let+ at = stop;
            Copied(from, until, by_char ? k : at);
          },
          {
            let* side = direction;
            let* d = direction;
            oneof_list([Key_beside(side, d), Unfold])
            >|= (then_ => Folded(from, until, then_));
          },
          oneof_list(["(", "[", "{"]) >|= (c => Wrap(from, until, c)),
          return(Cut(from, until)),
          {
            /* A quote pasted by itself is closed, as one typed is. */
            let* (entry, over) =
              oneof_list([
                (Typed, ["x", "1", "=", "\""]),
                (Pasted, ["", "x", "1", "="]),
              ]);
            oneof_list(over) >|= (s => Over(entry, from, until, s));
          },
        ]);
  (text, edit);
};

/* A later edit can change a tile before the caret. Start some runs
   beside such a tile, then allow further edits on the same zipper. */
let before_caret: list((Sort.t, string, list(Action.t))) = {
  let point = (row, col) =>
    Action.Move(Point(Util.Point.mk(~row, ~col), None));
  let delete = Action.Destruct(Local(Right, ByChar));
  [
    /* DeepReassociate keeps the outer let complete as the inner
       one is typed. Both close when the i goes before the n. */
    (
      Exp,
      "let a = 1 in n",
      [point(0, 8)]
      @ Test_Editing.string_to_ltr_actions("let b = ")
      @ [point(0, 21), Insert("i"), Insert("z")],
    ),
    (
      Exp,
      "f",
      [
        Buffer(Set(LLM("(1, 2)"))),
        Select(Resize(Local(Right, ByToken))),
        Buffer(Clear),
        Move(Local(Left, ByChar)),
      ],
    ),
    (
      Exp,
      "1 + ^^probe(x)",
      List.init(4, ~f=_ => Action.Destruct(Local(Left, ByChar)))
      @ [Probe(RemoveAll)],
    ),
    (Exp, "(", [Buffer(Set(LLM("1)"))), Buffer(Accept)]),
    (Sort.Exp, "(a\n1)", [point(1, 0), Insert("=")]),
    (Exp, "(a\n= 1)", [point(1, 2), delete]),
    (
      Exp,
      "x\nth 2",
      [point(1, 0), Insert("#"), Insert("c"), Insert("#")],
    ),
    (
      Exp,
      "module M : { module N : { type T; let x : T le } }",
      [point(0, 47), Insert("t")],
    ),
    (
      Mod,
      "let f = 1 in f(2)",
      [
        point(0, 10),
        Select(Resize(Line(Right))),
        Select(Resize(Local(Left, ByChar))),
        delete,
      ],
    ),
  ];
};

let gen_actions = (~size) => {
  open QCheck.Gen;
  let* (root, text, first) =
    oneof([
      oneof_list(before_caret),
      {
        let* (kind, root) = oneof_list([(M, Sort.Mod), (E, Exp)]);
        let* tree = gen_tree(kind, size);
        let+ left = int_bound(12);
        (
          root,
          text_of(tree),
          List.init(left, ~f=_ => Action.Move(Local(Left, ByToken))),
        );
      },
    ]);
  let+ edits = list_size(int_range(1, 8), int_bound(1000000));
  (
    root,
    text,
    first @ List.map(edits, ~f=Test_RoundtripFuzz.wide_action_of),
  );
};

/* Run the same observations on every prefix, including the one before
   another edit could accidentally repair it. A quote may step over its
   matching closer and a key can replace the same selected text. */
let observe = (~root, before: Zipper.t, a: Action.t, z: Zipper.t) => {
  let seg = Zipper.unselect_and_zip(Buffer.buffer_clear(z));
  let fail = what =>
    QCheck.Test.fail_reportf(
      "%s after %s in %S",
      what,
      Action.show(a),
      print(seg),
    );
  check_ids(seg);
  ignore(MakeTerm.from_zip_for_sem(z, ~root));
  if (!Selection.is_empty(before.selection)
      && !Selection.is_buffer(before.selection)) {
    check_selection(before, a, z);
  };
  switch (a) {
  | Insert(c)
      when
        !Token.is_string_or_comment_delim(c)
        && Selection.is_empty(before.selection)
        && !String.equal(c, " ")
        && !String.equal(c, "\n")
        && String.equal(print(seg), print(Zipper.unselect_and_zip(before))) =>
    fail("lost printed key")
  | _ => ()
  };
  let ids = List.map(z.refractors.manuals, ~f=fst);
  /* Moving or formatting may not discard a live manual probe, even
     when it is on a hole. Deleting its target is a different action. */
  switch (a) {
  | Move(_)
  | Format(_)
  | AdjustIndent(_)
  | Select(_)
  | Unselect when !List.is_empty(before.refractors.manuals) =>
    let live =
      Segment.ids(Zipper.unselect_and_zip(Buffer.buffer_clear(before)));
    List.iter(before.refractors.manuals, ~f=((id, _)) =>
      if (List.mem(live, id, ~equal=Id.equal)
          && !(
               List.mem(ids, id, ~equal=Id.equal)
               && List.mem(Segment.ids(seg), id, ~equal=Id.equal)
             )) {
        fail("lost a probe");
      }
    );
  | _ => ()
  };

  if (List.contains_dup(ids, ~compare=Id.compare)) {
    fail("duplicate probe");
  };
  switch (unsettled(~root, ~z, seg)) {
  | None => ()
  | Some(Stale_molds) => fail("stale molds")
  | Some(_) => fail("stale holes")
  };
  z;
};

let check_actions = ((root, text, actions)) => {
  let step = (z, a) =>
    perform_at(~root, ~syntax=CachedSyntax.init(z), z, a)
    |> observe(~root, z, a);
  let z =
    String.fold(text, ~init=Zipper.init(), ~f=(z, c) =>
      step(z, Insert(String.of_char(c)))
    );
  ignore(List.fold(actions, ~init=z, ~f=step));
  true;
};

/* Histories not obtained by editing a tree just once. An edit can expose
   another delimiter of a form, then a second edit changes its owner.
   Offsets are those of the current text, so reuse steps and its oracle. */
let gen_history = {
  open QCheck.Gen;
  let* bracket = oneof_list(["(", "[", "{"]);
  let* word = oneof_list(["a", "x", "y"]);
  let* digit = oneof_list(["1", "2", "3"]);
  let* binder = oneof_list(["fun", "fix"]);
  let* declaration = oneof_list(["let", "type"]);
  let* entry = oneof_list([Typed, Pasted]);
  let* tail = oneof_list(["z", "x", "b"]);
  let prefix = declaration ++ " x = ";
  let i = String.length(prefix);
  let start = prefix ++ word ++ " in " ++ word;
  let pair = bracket ++ closing(bracket);
  let name = binder ++ " f : ";
  oneof_list([
    (
      start,
      [
        Over(Typed, i, i + 1, "1 in " ++ digit),
        Wrap(i + 5, i + 9, bracket),
      ],
    ),
    (start, [Wrap(i - 2, i - 1, bracket)]),
    (
      "(let x 1, " ++ word ++ " = 2)",
      [Type(7, "= "), Over(Pasted, 10, 10, " in z")],
    ),
    ("f((a " ++ word ++ "))", [Type(4, ")"), Key(9, Left)]),
    (pair, [Cut(1, 2), Type(1, digit ++ closing(bracket))]),
    ("let" ++ tail, [Cut(3, 4), Type(3, " x = 1 in x")]),
    ("let x = . " ++ digit ++ " in 2", [Key(8, Left), Type(7, "=")]),
    ("f(1)" ++ word, [Over(entry, 1, 4, tail)]),
    (name ++ " -> 3", [Over(entry, 8, 8, "Int -> Int")]),
    (name ++ " -> (1 : Int -> Int)", [Copied(17, 27, 8)]),
    (name ++ "Int > Int -> 3", [Type(12, "-")]),
    ("fun " ++ word ++ " : Int -> a) -> x", [Type(4, "(")]),
    ("let " ++ word ++ " in a)", [Over(entry, 4, 4, "(")]),
    (
      "(test (if " ++ digit ++ " then 1) else " ++ word ++ ") end)",
      [Over(entry, 17, 17, "(")],
    ),
    ("case" ++ tail ++ " || 1 => " ++ digit ++ " end", [Cut(4, 7)]),
    ("x : M.fun " ++ word ++ " -> 1", [Cut(6, 10)]),
    ("(e." ++ word ++ " let x = 3)", [Cut(5, 10)]),
    ("case let x = 1 | 2 => " ++ digit ++ " end", [Cut(5, 10)]),
    ("(r." ++ word ++ "(x) let (y) = 3)", [Cut(6, 14)]),
  ]);
};

let check_history = ((text, edits)) => {
  /* Construct the whole history before comparing. An earlier difference
     in ownership must not hide a duplicate id on the following wrap. */
  let step = ((text, z), edit) => {
    let results = steps_from(z, text, edit);
    List.iter(results, ~f=((_, z)) =>
      check_ids(Zipper.unselect_and_zip(z))
    );
    (List.last_exn(results), (text, edit, results));
  };
  let states =
    List.folding_map(
      edits,
      ~init=(text, enter(Typed, Zipper.init(), text)),
      ~f=step,
    );
  List.iter(states, ~f=((text, edit, results)) => {
    List.iter(
      results,
      ~f=((now, z)) => {
        let fail = reason =>
          QCheck.Test.fail_reportf(
            "%s after %s in %S",
            reason,
            show_edit((text, edit)),
            now,
          );
        switch (fault_of(now, z)) {
        | Some(_) => fail("changed text, stale mold or hole")
        | None => ()
        };
        switch (difference(now, read_whole(now), z)) {
        | None => ()
        | Some(d) => fail(show_failure((Entering, d)))
        };
      },
    )
  });
  true;
};

let histories = {
  let show = ((text, edits)) =>
    String.concat(~sep=", ", List.map(edits, ~f=e => show_edit((text, e))));
  QuickAndSlow.law(
    ~quick=4,
    ~count=200,
    "read each edit as a whole",
    QCheck.make(~print=show, gen_history),
    check_history,
  );
};

let no_faults = {
  let cases = size => {
    QCheck.Gen.(
      QCheck.make(
        oneof_weighted([
          (5, gen_edit(~size) >|= (e => `Edit(e))),
          (1, gen_actions(~size) >|= (a => `Actions(a))),
        ]),
        ~print=
          fun
          | `Edit(e) => show_edit(e)
          | `Actions(root, text, actions) =>
            Printf.sprintf(
              "%s %S: %s",
              Sort.show(root),
              text,
              Test_RoundtripFuzz.show_actions(actions),
            ),
      )
    );
  };
  QuickAndSlow.law(
    ~quick=4,
    ~count=6000,
    ~slow_cases=cases(6),
    "leave no stale molds or holes",
    cases(3),
    fun
    | `Edit(text, edit) =>
      switch (fault_after(text, edit)) {
      | None => true
      | Some(fault) => QCheck.Test.fail_reportf("%s", show_fault(fault))
      }
    | `Actions(a) => check_actions(a),
  );
};

/* A crossing is refused even if an extra opener would balance it.
   Keep the exact counterexamples visible until both routes agree. */
let crossing_case = edit => {
  let text = "(test (if 1 then) else a) end)";
  Alcotest.test_case(
    show_edit((text, edit)),
    `Quick,
    () => {
      let (now, z) = List.last_exn(steps(text, edit));
      Alcotest.(check(bool))(
        "text and molds",
        true,
        Option.is_none(fault_after(text, edit)),
      );
      Alcotest.(check(option(string)))(
        "crossed form",
        Some(show_failure((Entering, In_segment("test")))),
        Option.map(difference(now, read_whole(now), z), ~f=d =>
          show_failure((Entering, d))
        ),
      );
    },
  );
};

let no_fault_case = (~speed=`Slow, text, edit) =>
  Alcotest.test_case(show_edit((text, edit)), speed, () =>
    Alcotest.(check(bool))(
      text_after(text, edit),
      true,
      Option.is_none(fault_after(text, edit)),
    )
  );

/* Without a fault, and the same as the text read whole. */
let edit_case = (speed, (text, edit)) =>
  Alcotest.test_case(
    show_edit((text, edit)),
    speed,
    () => {
      let (after, z) = List.last_exn(steps(text, edit));
      Alcotest.(check(bool))(
        "text and molds",
        true,
        Option.is_none(fault_after(text, edit)),
      );
      Alcotest.(check(EditingPrelude.segment))(
        after,
        holes_first(read_whole(after)),
        holes_first(Zipper.unselect_and_zip(~erase_buffer=true, z)),
      );
    },
  );

/* --- Words that are changed --- */

/* A word of a program that was typed in order, at an offset. */
type change = {
  text: string,
  at: int,
  word: string,
  into: string,
};

let show_change = ({ text, at, word, into }: change): string =>
  Printf.sprintf(
    "\"%s\", \"%s\" (%d) into \"%s\" and back",
    text,
    word,
    at,
    into,
  );

/* The word becomes the other one, by a Backspace for each letter that differs
   and then the other's letters. */
let retype_word = (z, ~at, ~word, ~into): Zipper.t => {
  let same = String.length(String.common_prefix2(word, into));
  List.fold(
    List.range(same, String.length(word)),
    ~init=move_to(at + String.length(word), z),
    ~f=(z, _) =>
    perform(z, Destruct(Local(Left, ByChar)))
  )
  |> enter(Typed, _, String.drop_prefix(into, same));
};

let replacements =
  fun
  | ")" => ["]", "}"]
  | "]" => [")", "}"]
  | "}" => [")", "]"]
  | "(" => ["[", "{"]
  | "[" => ["(", "{"]
  | "{" => ["(", "["]
  | "->" => ["=>"]
  | "=" => ["=="]
  | _ => [];

/* With a wrong bracket a form may keep its delimiter where a fresh
   read leaves it open (the `let` in `let x : [a} = 1 in x`), or another
   form takes it (the outer parens in `((1])`). Check the shards of the
   first token read otherwise. An unmatched bracket, arrow or `=` can also put
   a module item or a type binder in a different sort of place. */
let delimiter_taken_for_change =
    (
      { text, word, into, _ }: change,
      ((token, (_, sort, shards)), (other, (_, kept_sort, kept))),
    ) =>
  !is_word(word.[0])
  && String.equal(token, other)
  && (
    !Poly.equal(shards, kept)
    || !Sort.equal(sort, kept_sort)
    && (
      switch (token) {
      | "let"
      | "module"
      | "type" => String.mem(text, '{') || String.equal(into, "{")
      | "rec"
      | "poly" => String.equal(word, "=") || String.equal(word, "->")
      | _ => false
      }
    )
  );

let changed_text = ({ text, at, word, into }: change) =>
  String.prefix(text, at)
  ++ into
  ++ String.drop_prefix(text, at + String.length(word));

/* The program with the other word, and then with its own again, each with what
   differs from its text read whole. */
let differences = ({ text, at, word, into } as change: change) => {
  let changed = changed_text(change);
  let z = retype_word(enter(Typed, Zipper.init(), text), ~at, ~word, ~into);
  let back = retype_word(z, ~at, ~word=into, ~into=word);
  /* A keyword leaves its `in` or `end`, and what was read for the place that
     they made; but no token that is one by itself. */
  let left_over = z => {
    let tiles =
      Segment.incomplete_tiles_deep(
        Zipper.unselect_and_zip(~erase_buffer=true, z),
      );
    List.find_map(tiles, ~f=t =>
      if (List.exists(tiles, ~f=t' =>
            Id.equal(t.id, t'.id) && Tile.has_end(Left, t')
          )) {
        None;
      } else {
        let token = Tile.token(t, Tile.l_shard(t));
        Form.is_compound([token], t.sort) ? Some(In_segment(token)) : None;
      }
    );
  };
  let there =
    is_word(word.[0]) && Form.Expansion.is_leading(word)
      ? left_over(z)
      : difference(
          ~except=delimiter_taken_for_change(change),
          changed,
          read_whole(changed),
          z,
        );
  (there, difference(text, read_whole(text), back));
};

let changed_case = (speed, (text, word, into)) => {
  let change = {
    text,
    at: String.substr_index_exn(text, ~pattern=word),
    word,
    into,
  };
  Alcotest.test_case(
    show_change(change),
    speed,
    () => {
      let (there, back) = differences(change);
      /* Also type the mistake in the first place. The round trip starts
         with the let already complete, so its delimiters can stay paired. */
      if (!is_word(into.[0])) {
        let wrong = changed_text(change);
        let corrected =
          retype_word(
            enter(Typed, Zipper.init(), wrong),
            ~at=change.at,
            ~word=into,
            ~into=word,
          );
        Alcotest.(check(bool))(
          "correct the typed mistake",
          true,
          Option.is_none(difference(text, read_whole(text), corrected)),
        );
      };
      Alcotest.(check(pair(bool, bool)))(
        "each reads as its text read whole",
        (true, true),
        (Option.is_none(there), Option.is_none(back)),
      );
    },
  );
};

/* While it is a keyword, the word takes the `=` or arrow after it. */
let changed_words =
  List.concat_map(["letter", "types", "modules", "theorems"], ~f=into =>
    List.map(
      [
        ("(b = 1)", "b"),
        ("f(b = 1)", "b"),
        ("(a = 1, b = 2)", "b"),
        ("{ b = 1 }", "b"),
        ("type t = (b = Int) in 1", "b"),
        ("type t = + A(b = Int) in 1", "b"),
        ("let (b = x) = 1 in x", "b"),
        ("let A(b = x) = 1 in x", "b"),
        ("fun b = x -> x", "b"),
        ("case 1 | b = x => x end", "b"),
        ("e.b", "b"),
      ],
      ~f=((text, word)) =>
      (text, word, into)
    )
  )
  @ [
    ("a:rec t->a->a", "->", "=>"),
    ("let map : (a -> b, [a]) -> [b] = fun (f, xs) -> x in", "[b]", "[b}"),
    ("let x = 1 in x", "let", "lett"),
    ("let x = 1 in x", "let", "le"),
    ("type t = Int in 1", "type", "types"),
    ("module M : T.a = 1 in 1", "module", "modules"),
    ("module M = {let x = 1} in M.x", "module", "modules"),
    ("fun x -> x", "fun", "fund"),
    ("fix x -> x", "fix", "fixe"),
    ("typfun t -> 1", "typfun", "typfuns"),
    ("1 : poly t -> t", "poly", "polyp"),
    ("(let x = 1 in x, 2)", "let", "letter"),
    ("if a then b else c", "if", "iffy"),
    ("test 1 end", "test", "tests"),
    ("case 1 | a => 2 end", "case", "cases"),
  ];

/* Choose the kind of edit first, so that programs without a delimiter
   don't make delimiter edits rarer. */
let gen_change = (~size): QCheck.Gen.t((tree, change)) => {
  open QCheck.Gen;
  let* delimiter = bool;
  let rec draw = () => {
    let* tree = int_bound(size) >>= gen_tree(E);
    let text = text_of(tree);
    let words =
      /* Change a whole token. The two brackets of () and the digits
         of a float are no more separate words than the letters of a name. */
      tokens_in(read_whole(text))
      |> List.folding_map(
           ~init=0,
           ~f=(pos, t) => {
             let start = String.substr_index_exn(~pos, text, ~pattern=t);
             (start + String.length(t), (start, t));
           },
         )
      |> List.filter(~f=((_, t)) =>
           delimiter
             ? !List.is_empty(replacements(t))
             : (Char.is_lowercase(t.[0]) || Char.equal(t.[0], '1'))
               && !
                    List.mem(
                      ["in", "then", "else", "end"],
                      t,
                      ~equal=String.equal,
                    )
         );
    /* A known exception, in whatever order. */
    if (List.is_empty(words) || has_definition_with_in_as_item(tree)) {
      draw();
    } else {
      let* (at, word) = oneof_list(words);
      let+ into =
        oneof_list(
          delimiter
            ? replacements(word)
            : Form.Expansion.is_leading(word)
                ? [word ++ "s", word ++ "ter"]
                : [
                  "letter",
                  "types",
                  "modules",
                  "theorems",
                  "funny",
                  "iffy",
                  "tests",
                ],
        );
      (
        tree,
        {
          text,
          at,
          word,
          into,
        },
      );
    };
  };
  draw();
};

/* A known exception: while the word is a keyword it takes the delimiter of the
   form that it is in, which takes a later one like it, and keeps that: in
   `f @< rec t -> a -> a >`, with `fun` for the `t`. */
let delimiter_taken_for_word = (tree, { at, _ }: change, difference): bool =>
  switch (difference) {
  | Some(In_text | In_term | Raised(_) | Split_atom(_)) => false
  | None => true
  | Some(In_segment(_)) =>
    let forms =
      forms_of({
        tree,
        cuts: [],
        ranks: [0],
        entry: Typed,
        retyped: 0,
      });
    List.exists(forms, ~f=({ tokens, _ }) =>
      switch (tokens) {
      | [] => false
      | [opener, ...rest] =>
        opener.start < at
        && List.exists(rest, ~f=own =>
             at < own.start
             && List.exists(forms, ~f=({ tokens, _ }) =>
                  List.exists(words_in([own.word], tokens), ~f=t =>
                    own.start < t.start
                  )
                )
           )
      }
    );
  };

let changed_word = {
  let cases = size =>
    QCheck.make(gen_change(~size), ~print=((_, change)) =>
      show_change(change)
    );
  QuickAndSlow.law(
    ~quick=3,
    ~count=3000,
    ~slow_cases=cases(6),
    "read as the text read whole",
    cases(4),
    ((tree, change)) =>
    switch (differences(change)) {
    | (None, None) => true
    | (there, back)
        when
          is_word(change.word.[0])
          && List.for_all(
               [there, back],
               ~f=delimiter_taken_for_word(tree, change),
             ) =>
      true
    | (there, back) =>
      let show =
        Option.value_map(~default="as read whole", ~f=d =>
          show_failure((Retyping, d))
        );
      QCheck.Test.fail_reportf("%s; back: %s", show(there), show(back));
    }
  );
};

/* 2888/F50, F54, F51: what is beside or in a projector, or selected, is kept. */
let probe_triggers = ["^^probe", "^^probe_table", "^^statics"];
let kept = {
  let text = z => print(Zipper.unselect_and_zip(~erase_buffer=true, z));
  let backspace = Action.Destruct(Local(Left, ByChar));
  let folded = () =>
    enter(Typed, Zipper.init(), "1")
    |> perform(_, Select(All))
    |> perform(_, Project(SetIndicated(Specific(Fold))))
    |> perform(_, Unselect);
  let projectors = z =>
    List.count(
      Zipper.unselect_and_zip(z),
      ~f=
        fun
        | Piece.Projector(_) => true
        | Tile(_)
        | Grout(_)
        | Secondary(_) => false,
    );
  let select_right =
    perform(_, Action.Select(Resize(Local(Right, ByChar))));
  /* `[1]== 2`, with the caret after the projector */
  let equals = () => {
    let z = folded();
    List.fold(List.range(0, 4), ~init=enter(Typed, z, "== 2"), ~f=(z, _) =>
      perform(z, Move(Local(Left, ByChar)))
    );
  };
  let case = (name, z, (expected, count)) =>
    Alcotest.test_case(
      name,
      `Quick,
      () => {
        let z = z();
        Alcotest.(check(string))("text", expected, text(z));
        Alcotest.(check(int))("projectors", count, projectors(z));
      },
    );
  [
    case(
      "after a projector: a Delete",
      () => equals() |> perform(_, Destruct(Local(Right, ByChar))),
      ("1= 2", 1),
    ),
    case(
      "after a projector: a part of a token deleted",
      () => equals() |> select_right |> perform(_, backspace),
      ("1= 2", 1),
    ),
    case(
      "after a projector: a token deleted",
      () => equals() |> select_right |> select_right |> perform(_, backspace),
      ("1 2", 1),
    ),
    case(
      "after a projector: a Backspace in a token",
      () =>
        equals()
        |> perform(_, Move(Local(Right, ByChar)))
        |> perform(_, backspace),
      ("1= 2", 1),
    ),
    Alcotest.test_case(
      "a probe on a projector goes to its code",
      `Quick,
      () => {
        let z = folded();
        let id = Piece.id(List.hd_exn(Zipper.unselect_and_zip(z)));
        let z = Zipper.add_manual(id, Probe, z) |> perform(_, backspace);
        Alcotest.(check(list(string)))(
          "the probed terms",
          List.map(Zipper.unselect_and_zip(z), ~f=p =>
            Id.to_string(Piece.id(p))
          ),
          List.map(z.refractors.manuals, ~f=((id, _)) => Id.to_string(id)),
        );
      },
    ),
    Alcotest.test_case(
      "a probe typed around an unfinished operand",
      `Quick,
      () => {
        let z = enter(Typed, Zipper.init(), "^^probe(a +)");
        Alcotest.(check(string))("text", "(a +)", String.strip(text(z)));
        Alcotest.(check(int))(
          "probes",
          1,
          List.length(z.refractors.manuals),
        );
      },
    ),
    Alcotest.test_case(
      "a probe that is pasted, or its argument",
      `Quick,
      () => {
        let probes = (z: Zipper.t) =>
          List.map(z.refractors.manuals, ~f=((_, entry)) =>
            (ProjectorCore.Kind.name(entry.kind), entry.model)
          );
        let same = (typed, pasted) => {
          Alcotest.(check(string))(
            "text",
            String.strip(text(typed)),
            String.strip(text(pasted)),
          );
          Alcotest.(check(int))("one", 1, List.length(probes(pasted)));
          Alcotest.(check(list(pair(string, string))))(
            "probes",
            probes(typed),
            probes(pasted),
          );
        };
        List.iter(
          probe_triggers,
          ~f=trigger => {
            /* Menhir does not read the first */
            List.iter(["(a +)", "(a)"], ~f=argument =>
              same(
                enter(Typed, Zipper.init(), trigger ++ argument),
                enter(Pasted, Zipper.init(), trigger ++ argument),
              )
            );
            let before = enter(Typed, Zipper.init(), trigger);
            same(enter(Typed, before, "(a)"), enter(Pasted, before, "(a)"));
          },
        );
      },
    ),
    Alcotest.test_case(
      "a probe on a hole",
      `Quick,
      () => {
        let probed = (name, z: Zipper.t) => {
          Alcotest.(check(int))(
            name ++ ": probes",
            1,
            List.length(z.refractors.manuals),
          );
          Alcotest.(check(int))(name ++ ": projectors", 0, projectors(z));
        };
        List.iter(
          ["1 + ^^probe()", "1 + ^^probe_table()", "1 + ^^statics()"],
          ~f=src => {
            let z = enter(Typed, Zipper.init(), src);
            probed(src, z);
            probed(src ++ ", reparsed", perform(z, Reparse));
          },
        );
      },
    ),
    Alcotest.test_case(
      "selected when a projector whose code ends in a hole is removed",
      `Quick,
      () => {
        let z =
          enter(Typed, Zipper.init(), "1 + ")
          |> perform(_, Select(All))
          |> perform(_, Project(SetIndicated(Specific(Fold))))
          |> perform(_, Unselect)
          |> enter(Typed, _, "2")
          |> perform(_, Move(Local(Left, ByChar)))
          /* The hole after it, and it */
          |> perform(_, Select(Resize(Local(Left, ByToken))))
          |> perform(_, Select(Resize(Local(Left, ByToken))))
          |> perform(_, Project(RemoveIndicated));
        Alcotest.(check(string))("text", "1 + 2", text(z));
        Alcotest.(check(string))(
          "selected",
          "1 +",
          String.strip(print(z.selection.content)),
        );
      },
    ),
    Alcotest.test_case(
      "selected when a suggestion comes",
      `Quick,
      () => {
        let z =
          enter(Typed, Zipper.init(), "1 + 2") |> perform(_, Select(All));
        let suggested = perform(z, Buffer(Set(LLM("9"))));
        Alcotest.(check(string))(
          "text",
          "1 + 2",
          text(perform(suggested, Buffer(Clear))),
        );
      },
    ),
  ];
};

/* 2888/F26: a form's parts must not be taken out of their order, where it once
   raised. Which part belongs to which form then depends on the order. */
let edits_out_of_order = [
  ("if a else = 1 in then 2", Type(3, "let ")),
  ("hint a end = 1 in test 2", Type(5, "let ")),
  /* Found by the random check. */
  ("module M = let{ x in 1} = a", Type(11, "hint ")),
  ("module M let {= x in 1} = 1", Wrap(16, 17, "(")),
  ("let [_, xlet = let _ = a in a in ] x = 1 in a", Type(36, "if ")),
  /* A form around the caret gets its end when another loses its own. */
  ("let 1 typfun a in = t -> a", Type(15, "let ")),
  ("let 1 typfun a in = t -> a", Cut(15, 17)),
  /* 2888/F36: a delimiter that is wrapped, and the form it was of. */
  ("let x = 1 in f(2)", Wrap(6, 7, "(")),
  ("if a then 1 else f(2)", Wrap(5, 9, "(")),
  /* 2888/F37: a part of a delimiter, deleted or typed over. */
  ("let 1 typfun a in = t -> a", Cut(15, 16)),
  ("let 1 typfun ab in = t -> a", Cut(14, 17)),
  ("let 1 typfun a in = t -> a", Over(Typed, 15, 16, "x")),
  ("let 1 typfun a in = t -> a", Over(Pasted, 15, 16, "x")),
  ("let 1 typfun a in = t -> a", Over(Typed, 15, 16, "\"")),
  /* Its term once raised: the form's middle put before its beginning. */
  ("let x = 1", Type(3, "l")),
  /* 2888/F48: a suggestion beside a hole. */
  ("1 : ", Suggested(0, "Int")),
  /* Completed: a child is split between two slots, or goes in brackets. */
  ("type t  a in 1", Complete_all(6)),
  ("let x : Int} in a", Complete_all(4)),
];

let edits = [
  ("f(1)b", Cut(1, 4)),
  ("f(1)b", Over(Typed, 1, 4, "o")),
  ("let a in a)", Type(4, "(")),
  ("if a else b)", Type(3, "(")),
  ("fun f :  -> 3", Over(Pasted, 8, 8, "Int -> Int")),
  ("fun f : Int > Int -> 3", Type(12, "-")),
  ("f()", Over(Typed, 2, 3, "1)")),
  ("letzz", Over(Typed, 3, 5, " x = 1 in x")),
  ("if_ a then b else c", Over(Typed, 2, 3, " ")),
  ("letzz = 1 in 2", Wrap(3, 5, "(")),
  ("()", Cut(1, 2)),
  ("[]", Cut(1, 2)),
  ("{}", Cut(1, 2)),
  ("letx", Cut(3, 4)),
  /* A delimiter displaced by reassociation, and one left beyond the
     caret, its parent or a label. */
  ("fun x : Int -> a) -> x", Type(4, "(")),
  ("(e.a let x = 3)", Cut(5, 10)),
  ("(r.a(x) let (y) = 3)", Cut(6, 14)),
  ("case (x) let (y) = 1 end", Cut(7, 15)),
  ("case let x = 1 | 2 => 3 end", Cut(5, 10)),
  /* A label that is a keyword on the way, typed before its `=`. */
  ("(= 1)", Type(1, "letter")),
  ("f(= 1)", Type(2, "types")),
  ("(b = 1, = 2)", Type(8, "modules")),
  ("let A(= x) = 1 in x", Type(6, "letter")),
  ("type t = (= Int) in 1", Type(10, "theorems")),
  /* A label's `=` goes or comes, and nothing else is there to remold. */
  ("(a =", Key(4, Left)),
  ("(a = 1)", Key(4, Left)),
  ("(a = 1)", Cut(3, 5)),
  ("(1, `a-b` = 1)", Key(11, Left)),
  ("(a + b = 1)", Cut(2, 5)),
  ("(e.a = 1)", Key(3, Left)),
  ("(e.b + a)", Cut(3, 6)),
  ("(a = 1)", Wrap(1, 2, "(")),
  ("1 : (a = Int)", Wrap(5, 6, "{")),
  ("(a = 1)", Folded(1, 2, Key_beside(Right, Left))),
  /* 2888/F29: what follows a wrapped selection. */
  ("1 + - 2", Wrap(2, 3, "(")),
  ("1 + (2)", Wrap(2, 3, "(")),
  ("1 : A + B", Wrap(0, 3, "(")),
  ("let x f(1)", Wrap(0, 5, "(")),
  /* 2888/F30: a form without its middle, but with its end. */
  ("let x in y end", Type(0, "test ")),
  /* 2888/F31: its sort changes, and so does its child's. */
  ("let x : Int in y end", Type(0, "of_alfa_exp ")),
  /* 2888/F32: a token of no sort. */
  ("1 : rec t -> t", Type(4, "^w^ ")),
  /* Part of a token, and of a form, found by the random check. */
  ("1a", Wrap(1, 2, "(")),
  ("{let x  1; 1}", Wrap(11, 12, "(")),
  /* A hole is no space of the text in quotes. */
  ("1 a", Over(Typed, 0, 3, "\"")),
  /* 2888/F46: what is left of a word is a delimiter. */
  ("let x = 1 inx", Wrap(12, 13, "(")),
  ("test 1 endx", Wrap(10, 11, "(")),
  ("if 1 then 2 elsex", Wrap(16, 17, "(")),
  ("if 1 thenx else 2", Wrap(9, 10, "(")),
  ("let x =y in 1", Wrap(7, 8, "(")),
  ("let x =(y : Int) in 1", Wrap(7, 16, "{")),
  /* What is pasted replaces what is selected, also a bracket or a quote. */
  ("f(1, 2)", Over(Pasted, 2, 6, "\"a b\"")),
  ("[a, 1", Over(Pasted, 4, 5, "\"a b\"")),
  /* A part of a word, with a bracket after it. */
  ("{module M = {module M }}", Over(Pasted, 3, 20, "{let x = 1")),
  /* 2888/F49: nothing is pasted. */
  ("1 : Int + 2", Over(Pasted, 2, 3, "")),
  ("let x = 1 - 2 in x", Over(Pasted, 6, 7, "")),
  ("1 + x", Over(Pasted, 4, 5, "")),
  /* 2888/F50: a projector's code is given back by a Backspace after it. */
  ("1 == 2", Folded(0, 1, Key_beside(Right, Left))),
  ("1== 2", Folded(0, 1, Key_beside(Right, Left))),
  /* 2888/F51: a suggestion is read where it stands. */
  ("(1)", Suggested(2, "x")),
  ("case a | 1 => 2  end", Suggested(16, "| 3 => 4")),
  /* 2888/F52: the word that is left is a delimiter. */
  ("if 1 thenx else 2", Cut(9, 10)),
  ("if 1 thenx else 2", Key(10, Left)),
  ("if 1 thenx else 2", Key(9, Right)),
  ("hint a testx 1 end", Cut(11, 12)),
  /* 2888/F53: a copied piece. */
  ("(a = 1); let x  1 in x", Copied(3, 4, 15)),
];

/* What is projected is an operand, so what follows an `x : Int` is no type's
   while that is projected (2888/F48). */
let projected =
  Alcotest.test_case(
    "projected, and not any more",
    `Quick,
    () => {
      let fold = Action.Project(SetIndicated(Specific(Fold)));
      let sound = (name, z) => {
        let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
        Alcotest.(check(EditingPrelude.segment))(
          name,
          Segment.remold_deep(seg, Exp),
          seg,
        );
      };
      let text = "1 : Int -> Bool";
      let before = enter(Typed, Zipper.init(), text);
      let z =
        before |> move_to(0) |> select_until(0, 7) |> perform(_, fold);
      sound("projected", z);
      let has_projector =
        List.exists(
          ~f=
            fun
            | Piece.Projector(_) => true
            | Tile(_)
            | Grout(_)
            | Secondary(_) => false,
        );
      Alcotest.(check(bool))(
        "there is a projector",
        true,
        has_projector(Zipper.unselect_and_zip(z)),
      );
      let z =
        z
        |> perform(_, Select(Resize(Local(Left, ByToken))))
        |> perform(_, Project(RemoveIndicated));
      sound("not projected", z);
      Alcotest.(check(string))(
        "the text",
        text,
        print(Zipper.unselect_and_zip(z)),
      );
    },
  );

/* 2888/F31: the `rec` is no derivation's any more, and its child neither. */
let keyword_deleted =
  Alcotest.test_case(
    "a derivation's keyword deleted",
    `Quick,
    () => {
      let keyword = "of_alfa_typ ";
      let rest = "rec t -> a + 1 end";
      let z =
        enter(Typed, Zipper.init(), keyword ++ rest)
        |> move_to(String.length(keyword));
      let z =
        List.fold(String.to_list(keyword), ~init=z, ~f=(z, _) =>
          perform(z, Destruct(Local(Left, ByChar)))
        );
      let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
      Alcotest.(check(string))("text", rest, print(seg));
      Alcotest.(check(EditingPrelude.segment))(
        "molds",
        Segment.remold_deep(seg, Exp),
        seg,
      );
    },
  );

/* 2888/F27: a type's run in a derivation ends where the type outside does. */
let subtracts_in_a_derivation = text =>
  Alcotest.test_case(
    text,
    `Quick,
    () => {
      let rec sorts = (seg: Segment.t): list(Sort.t) =>
        List.concat_map(seg, ~f=(p: Piece.t) =>
          switch (p) {
          | Tile(t) =>
            (Poly.equal(Tile.label(t), ["-"]) ? [t.sort] : [])
            @ List.concat_map(t.children, ~f=sorts)
          | Grout(_)
          | Secondary(_)
          | Projector(_) => []
          }
        );
      Alcotest.(check(bool))(
        "the `-` is an expression's",
        true,
        Poly.equal(sorts(read_whole(text)), [Sort.Drv(Exp)]),
      );
      Alcotest.(check(int))(
        "no holes",
        0,
        List.length(Segment.holes(read_whole(text))),
      );
    },
  );

/* 2888/F28: a space that a hole stands in for is given back when the hole is
   filled or not needed any more, whatever was deleted elsewhere, and goes with
   the hole when that is deleted. */
let owed_spaces = {
  let owed = z =>
    List.sum(
      (module Int),
      Segment.holes(Zipper.unselect_and_zip(~erase_buffer=true, z)),
      ~f=g =>
      g.spaces
    );
  let split = () =>
    enter(Typed, Zipper.init(), "ab") |> move_to(1) |> enter(Typed, _, " ");
  let text = z => print(Zipper.unselect_and_zip(~erase_buffer=true, z));
  [
    Alcotest.test_case(
      "given back after a deletion elsewhere",
      `Quick,
      () => {
        let z = split() |> move_to(3) |> enter(Typed, _, "c");
        let z = perform(z, Destruct(Local(Left, ByChar)));
        Alcotest.(check(int))("owed", 1, owed(z));
        Alcotest.(check(string))(
          "filled",
          "a +b",
          text(z |> move_to(2) |> enter(Typed, _, "+")),
        );
      },
    ),
    /* 2888/F38 */
    Alcotest.test_case(
      "stays where it stood",
      `Quick,
      () => {
        let typed_left = (text', s) =>
          enter(Typed, Zipper.init(), text')
          |> move_to(1)
          |> enter(Typed, _, " ")
          |> move_to(1)
          |> enter(Typed, _, s)
          |> text;
        Alcotest.(check(string))("words", "a+ b", typed_left("ab", "+"));
        Alcotest.(check(string))("symbols", "+1 +", typed_left("++", "1"));
      },
    ),
    /* 2888/F44 */
    Alcotest.test_case(
      "kept when a completion is accepted",
      `Quick,
      () => {
        let z =
          enter(Typed, Zipper.init(), "if ++")
          |> move_to(4)
          |> enter(Typed, _, " ")
          |> move_to(6)
          |> perform(_, ApplyCompletion(Next));
        Alcotest.(check(int))("owed", 1, owed(z));
        Alcotest.(check(string))(
          "filled",
          "if +1 +  then ",
          text(z |> move_to(4) |> enter(Typed, _, "1")),
        );
      },
    ),
    Alcotest.test_case(
      "gone with the hole",
      `Quick,
      () => {
        let z = perform(split(), Select(All)) |> enter(Typed, _, "x");
        Alcotest.(check(string))("text", "x", text(z));
        Alcotest.(check(int))("owed", 0, owed(z));
      },
    ),
    Alcotest.test_case(
      "two holes that become one, or none",
      `Quick,
      () => {
        let hole = (): Piece.t => Grout(Grout.mk(~spaces=1, Concave));
        let concave = Nib.Shape.concave();
        let regrouted = shapes =>
          print(Segment.regrout(shapes, [hole(), hole()]));
        Alcotest.(check(string))("one", "  ", regrouted((Convex, Convex)));
        Alcotest.(check(string))(
          "none",
          "  ",
          regrouted((Convex, concave)),
        );
      },
    ),
  ];
};

/* A piece typed last, in the middle. */
let entered_case = (~speed=`Slow, ~entry=Typed, ~retyped=0, pieces, ranks) => {
  let case =
    example(
      ~entry,
      ~retyped,
      leaf(E, String.concat(pieces)),
      pieces,
      ranks,
    );
  Alcotest.test_case(show_case(case), speed, () =>
    Alcotest.(check(bool))(
      "reads as the text read whole",
      true,
      Option.is_none(check(case)),
    )
  );
};

/* Once exceptions (2888/F35). */
let in_any_order = [
  entered_case(["test test", " a end", " end"], [1, 3, 2]),
  entered_case(["(let ", "x = 1 in 1", ", b = 2)"], [1, 3, 2]),
  entered_case(["((fix (x", ")", " -> a))"], [1, 3, 2]),
  entered_case(~retyped=9, ["", "f @< Int > > a"], [1, 2]),
  entered_case(["f @< a -", "> a >"], [2, 1]),
  entered_case(~speed=`Quick, ~retyped=2, ["(())"], [1]),
  entered_case(~speed=`Quick, ["((", ")", ")"], [1, 3, 2]),
  entered_case(~speed=`Quick, [">= ", "="], [2, 1]),
  entered_case(~speed=`Quick, [">. ", "."], [2, 1]),
  entered_case(~speed=`Quick, ["(", "()", ")"], [3, 2, 1]),
  entered_case(~speed=`Quick, ~entry=Pasted, ["[", "[]", "]"], [3, 2, 1]),
  entered_case(["a >= 1 ", "+ 1"], [2, 1]),
  /* A space typed between two symbols, where a hole stands in for it. */
  entered_case(["a : ", "+ A(a) + B"], [2, 1]),
  /* A symbol that another joins for a while. */
  entered_case(["let (x, x) ", "= a in a"], [2, 1]),
  /* A keyword typed right before its own delimiter, with a label's `=` later. */
  entered_case(["(a ", "= let x = a ", "in a, b = a)"], [1, 3, 2]),
  entered_case(["(a ", "= type t = a ", "in a, types = a)"], [1, 3, 2]),
  entered_case(["(let ", "x = a ", "in a, b = a)"], [3, 1, 2]),
  entered_case(["if 1 ", "then a else 1"], [2, 1]),
  entered_case(~speed=`Quick, ["1", ".2"], [2, 1]),
  entered_case(~speed=`Quick, ["(f(", "))"], [2, 1]),
  entered_case(["hint a test a ", "end"], [2, 1]),
  entered_case(["hint a hint ", "test"], [2, 1]),
  /* Two symbols that make one, with a hole between them. */
  entered_case(["fix _ ", "-", "> 1"], [3, 2, 1]),
  entered_case(["test 1::1 ", "end"], [2, 1]),
  entered_case(~entry=Pasted, ["1:", ":1"], [2, 1]),
  /* A bracket of a type, and an expression in one. */
  entered_case(["let x : [Int, a", "]", " = 1 in x"], [1, 3, 2]),
  entered_case(["a : (", "fun x -> 1", ")"], [1, 3, 2]),
  entered_case(~entry=Pasted, ["type t = {let", " x : Int} in a"], [2, 1]),
  /* A letter typed into `()`, with another `)` after it. */
  entered_case(["(i", "n (x", ") a)"], [3, 2, 1]),
  /* What the fast parser reads otherwise. */
  entered_case(~entry=Pasted, ["of_alfa_exp ", "a end"], [2, 1]),
  /* And a word that is a derivation's keyword. */
  entered_case(~entry=Pasted, ["of_prop ", "a end"], [2, 1]),
  entered_case(~entry=Pasted, ["of_ctx ", "a end"], [2, 1]),
  entered_case(~entry=Pasted, ["of_jdmt ", "a end"], [2, 1]),
  /* 2888/F42: and one that is a type's. */
  entered_case(~entry=Pasted, ["", "1 : proof_of"], [1, 2]),
  entered_case(~entry=Pasted, ["", "type t = proof_of in 1"], [1, 2]),
  /* A sort that the fast parser gives an operator, and typing does not. */
  entered_case(~entry=Pasted, ["", "(1 : A + B)"], [1, 2]),
  /* 2888/F43 */
  entered_case(~entry=Pasted, ["", "1 : { let x : Int; type t }"], [1, 2]),
];

/* Paste preserves the reading of the supplied text. */
let pasted_strings = {
  let check_paste = (text, expected) => {
    let z = enter(Pasted, Zipper.init(), text);
    Alcotest.(check(EditingPrelude.segment))(
      expected,
      holes_first(read_whole(expected)),
      holes_first(Zipper.unselect_and_zip(~erase_buffer=true, z)),
    );
  };
  let pasted_case = (name, text, expected) =>
    Alcotest.test_case(name, `Quick, () => check_paste(text, expected));
  /* #2884 rejects operators the editor would join. The unspaced text
     falls back to typing. With a space Menhir reads both operators. */
  let operator_case = (name, joined, apart) =>
    Alcotest.test_case(
      name,
      `Quick,
      () => {
        check_paste(joined, joined);
        check_paste(apart, apart);
      },
    );
  [
    operator_case("negative definition", "let x=-1 in x", "let x= -1 in x"),
    operator_case("negative list item", "[1,-2]", "[1, -2]"),
    operator_case("negative tuple item", "(1,-2)", "(1, -2)"),
    operator_case(
      "negative function body",
      "(fun x->-x)(2)",
      "(fun x-> -x)(2)",
    ),
    operator_case(
      "negative case body",
      "case 1|x=>-x end",
      "case 1|x=> -x end",
    ),
    operator_case("negative summand", "1+-2", "1+ -2"),
    operator_case("negative factor", "1*-2", "1* -2"),
    operator_case("negation", "a&&!b", "a&& !b"),
    operator_case("negative tail", "a::- b", "a:: - b"),
    pasted_case("with an escaped quote: as typed", {|"a\"b"|}, {|"a\"b"|}),
    pasted_case(
      "over two lines: no string, as typed",
      "let s = \"a\nb\" in s",
      "let s = \"a\nb\" in s",
    ),
    /* 2888/F55 */
    pasted_case(
      "over two lines, from Windows",
      "let s = \"a\r\nb\" in s",
      "let s = \"a\nb\" in s",
    ),
    pasted_case(
      "over two lines, from an old Mac",
      "let s = \"a\rb\" in s",
      "let s = \"a\nb\" in s",
    ),
    pasted_case(
      "with an escaped line break, as the editor writes it",
      {|let s = "a\nb" in s|},
      {|let s = "a\nb" in s|},
    ),
    Alcotest.test_case("read alike when loaded", `Quick, () =>
      List.iter(
        [
          "let s = \"a\nb\" in s",
          {|let s = "a\nb" in s|},
          "test true end; \"a; test false end\n\"; test true end",
          {|"a\"b"|},
          {|"a\"|},
        ],
        ~f=text => {
          let z =
            PersistentZipper.parse_text(~source="test", ~root=Exp, text)
            |> Option.value_exn;
          Alcotest.(check(EditingPrelude.segment))(
            text,
            holes_first(read_whole(text)),
            holes_first(Zipper.unselect_and_zip(z)),
          );
        },
      )
    ),
  ];
};

/* Read whole, the inside of a string, a comment or a quoted label is typed at
   once (Parser.next_keys); so also one never closed, with all that follows. */
let read_at_once = text =>
  Alcotest.test_case(
    "read at once, as key by key: " ++ String.escaped(text),
    `Quick,
    () => {
      let keys =
        Token.to_list(text) |> List.filter(~f=c => !String.equal(c, "\r"));
      let z =
        Settle.type_text(~auto_indent=false, keys, Zipper.init(), ~root=Exp);
      Alcotest.(check(EditingPrelude.segment))(
        text,
        holes_first(
          Zipper.unselect_and_zip(~erase_buffer=true, Option.value_exn(z)),
        ),
        holes_first(read_whole(text)),
      );
    },
  );

/* Inserting a combining mark inside a string, comment or quoted label merges
   it into the preceding grapheme cluster, so the inner caret must stay before
   the closing delimiter. */
let combining_in_text =
  Alcotest.test_case("combining mark pasted inside text token", `Quick, () =>
    List.iter(
      [
        ("\"e\"", "\"e\xcc\x81xy\"", "\"e\xcc\x81\""),
        ("#e#", "#e\xcc\x81xy#", "#e\xcc\x81#"),
        ("`e`", "`e\xcc\x81xy`", "`e\xcc\x81`"),
      ],
      ~f=((init_text, after_y, after_bs)) => {
        let z0 = enter(Typed, Zipper.init(), init_text) |> move_to(2);
        let zp = perform(z0, Paste("\xcc\x81x"));
        let z_kbk =
          Settle.type_text(
            ~auto_indent=false,
            Token.to_list("\xcc\x81x"),
            z0,
            ~root=Exp,
          )
          |> Option.value_exn;
        Alcotest.(check(EditingPrelude.segment))(
          init_text ++ " paste vs key by key",
          holes_first(Zipper.unselect_and_zip(~erase_buffer=true, z_kbk)),
          holes_first(Zipper.unselect_and_zip(~erase_buffer=true, zp)),
        );
        Alcotest.(check(string))(
          init_text ++ " insert after paste",
          after_y,
          perform(zp, Insert("y"))
          |> Zipper.unselect_and_zip(~erase_buffer=true)
          |> print,
        );
        Alcotest.(check(string))(
          init_text ++ " backspace after paste",
          after_bs,
          perform(zp, Destruct(Local(Left, ByChar)))
          |> Zipper.unselect_and_zip(~erase_buffer=true)
          |> print,
        );
      },
    )
  );

/* 2888/F56: what the agent writes is read as if typed. */
let agent_wrote = text =>
  Alcotest.test_case(
    "the agent: " ++ text,
    `Quick,
    () => {
      let z =
        CompositionGo.Local.PerformUtils.introduce(
          ~fast=true,
          Zipper.init(),
          text,
        )
        |> Result.ok
        |> Option.value_exn;
      let text = Util.StringUtil.unix_linebreaks(text);
      Alcotest.(check(EditingPrelude.segment))(
        text,
        holes_first(read_whole(text)),
        holes_first(Zipper.unselect_and_zip(~erase_buffer=true, z)),
      );
    },
  );

/* A binding can be inserted on either side of a member. Make its value
   longer than the recovery limit so a silent fallback cannot pass. */
let agent_members = {
  open QCheck.Gen;
  let cases = lists => {
    let gen = triple(oneof_list(["a", "b"]), bool, lists);
    QCheck.make(gen, ~print=QCheck.Print.(triple(string, bool, bool)));
  };
  QuickAndSlow.law(
    ~quick=3,
    ~count=12,
    ~slow_cases=cases(bool),
    "a large member goes on either side of another",
    cases(return(false)),
    ((target, before, list)) => {
      let size = CompositionGo.Local.PerformUtils.max_chunk_chars;
      let value =
        list
          ? "["
            ++ String.concat(
                 ~sep=", ",
                 List.init(size / 5 + 1, ~f=i => Int.to_string((-100) - i)),
               )
            ++ "]"
          : "\"" ++ String.make(size, 'x') ++ "\"";
      let member = "let c = " ++ value;
      let code =
        Test_AgentTools.apply_and_render(
          "let M = { let a = 1; let b = 2 } in M.a",
          Insert(before ? Before : After, "M/" ++ target, member),
        );
      let compact = String.filter(~f=c => !Char.is_whitespace(c));
      let at = part =>
        String.substr_index_exn(compact(code), ~pattern=compact(part));
      let c = at(member);
      let a = at("let a");
      let b = at("let b");
      a < b
      && (
        String.equal(target, "a")
          ? before ? c < a : a < c && c < b : before ? a < c && c < b : b < c
      );
    },
  );
};

/* Menhir now rejects adjacent operators that typing joins. Supply
   the gap required to read both operators in an agent edit. */
let agent_expression = {
  open QCheck.Gen;
  let* i = int_bound(99);
  let* j = int_bound(99);
  let* op = oneof_list(["+", "-", "==", "*", ",", "!"]);
  let+ flag = bool;
  let left = Int.to_string(i);
  let right = "-" ++ Int.to_string(j);
  switch (op) {
  | "," => "[" ++ left ++ ", " ++ right ++ "]"
  | "!" => "! !" ++ Bool.to_string(flag)
  | _ => left ++ op ++ " " ++ right
  };
};

let agent_expressions =
  QuickAndSlow.law(
    ~quick=5,
    ~count=100,
    "the agent's tokens survive typing the edited program",
    QCheck.make(agent_expression, ~print=Fn.id),
    text => {
      let z =
        switch (
          Test_AgentTools.run_agent_action(
            "let a = 1 in a",
            Update(Definition, "a", text),
          )
        ) {
        | Error(err) =>
          QCheck.Test.fail_reportf("%s", Action.Failure.show(err))
        | Ok(z) => z
        };
      let written = Test_AgentTools.render_zipper(z);
      let expected =
        Test_MenhirFuzz.menhir_parse("let a = " ++ text ++ " in a")
        |> Option.value_exn;
      let typed = read_whole(written);
      Option.is_none(difference(written, typed, z))
      && Test_MenhirFuzz.equal_terms(
           expected,
           MakeTerm.from_zip_for_sem(z, ~root=Exp).term,
         )
      || QCheck.Test.fail_reportf("written as %s", written);
    },
  );

let agent_previews = {
  open QCheck.Gen;
  let gen = {
    let* text = agent_expression;
    oneof_list([
      (Sort.Mod, "let x = " ++ text),
      (Exp, "let x = " ++ text ++ " in"),
      (Exp, "type T = Int in let a = (1 : T + ?) in a"),
    ]);
  };
  QuickAndSlow.law(
    ~quick=8,
    ~count=100,
    "the preview shows exactly the submitted fragment",
    QCheck.make(gen, ~print=snd),
    ((root, text)) => {
      let preview = AgentToolResult.segment_of_diff_text(text);
      let shown =
        preview
        |> Indentation.shallow_complete_segment
        |> CompositionView.Public.print_segment;
      String.equal(text, shown)
      && Poly.equal(
           readings(preview),
           readings(Segment.remold_deep(preview, root)),
         )
      || QCheck.Test.fail_reportf(
           "shown as %s with different text or sorts",
           shown,
         );
    },
  );
};

/* A closing quote supplied by the editor is still to the right of the
   caret. Continue typing to distinguish that from a closed token. */
let open_quotes = {
  open QCheck.Gen;
  let gen = {
    let* quote = oneof_list(["\"", "`", "#"]);
    let* bracket = oneof_list(["", "(", "[", "{", ")", "]", "}"]);
    let* word = oneof_list(leaves(DE));
    let* reopen = bool;
    let+ newline = bool;
    let start =
      newline && !Token.is_comment_delim(quote)
        ? quote ++ "a\n" ++ (reopen ? bracket ++ quote : "1")
        : quote ++ bracket;
    (start, word ++ quote);
  };
  QuickAndSlow.law(
    ~quick=6,
    ~count=100,
    "typing continues inside a pasted open quote",
    QCheck.make(gen, ~print=QCheck.Print.(pair(string, string))),
    ((start, rest)) => {
      let z = enter(Typed, Zipper.init(), "1 + ");
      let pasted = enter(Pasted, z, start) |> enter(Typed, _, rest);
      let read = read_whole("1 + " ++ start ++ rest);
      Option.is_none(difference(print(read), read, pasted))
      || QCheck.Test.fail_reportf("got %s", Test_Editing.printer(pasted));
    },
  );
};

/* A probe's closing bracket goes away. Its argument still ends there. */
let before_token = (name, prefix) => {
  open QCheck.Gen;
  let atom = oneof_list(List.filter(leaves(E), ~f=Token.is_wordish));
  let gen = {
    let* trigger = oneof_list(probe_triggers);
    let* argument = atom;
    let+ neighbor = atom;
    (prefix ++ trigger ++ "(" ++ argument ++ ")", neighbor);
  };
  QuickAndSlow.law(
    ~quick=4,
    ~count=60,
    "the probe stays on its own argument in a pasted " ++ name,
    QCheck.make(gen, ~print=QCheck.Print.(pair(string, string))),
    ((clipboard, neighbor)) => {
      let z = enter(Typed, Zipper.init(), "1 + " ++ neighbor) |> move_to(4);
      let pasted = enter(Pasted, z, clipboard);
      let shown = Printer.of_zipper(~holes="?", ~concave_holes="~", pasted);
      String.equal(shown, "1 + " ++ clipboard ++ "~" ++ neighbor)
      || QCheck.Test.fail_reportf("got %s", shown);
    },
  );
};

/* A whole fragment copied from another sort: even after typing more,
   using the cache must agree with pasting the same text without it. */
let cached_copy = {
  open QCheck.Gen;
  let typ = oneof_list(Token.base_typs);
  let gen = {
    let* t = typ;
    let* u = typ;
    oneof_list([
      (Sort.Sig, "let x : " ++ t, "", 0, " = 1 in x"),
      (Sort.Typ, t ++ " -> " ++ u, "fun  -> 1", 4, ""),
      (Sort.Typ, "(rec t -> " ++ t ++ ")", "(a = 1)", 2, ""),
      (Sort.Exp, "test b end", "hint a ", 7, ""),
    ]);
  };
  QuickAndSlow.law(
    ~quick=5,
    ~count=100,
    "a copy reads at the sort of its destination",
    QCheck.make(gen, ~print=((_, text, _, _, _)) => text),
    ((root, text, target, at, rest)) => {
      let z = enter(Typed, Zipper.init(), target) |> move_to(at);
      let finish = entry => enter(entry, z, text) |> enter(Typed, _, rest);
      let typed = Zipper.unselect_and_zip(finish(Typed));
      Parser.segment_cache := None;
      let cold = finish(Pasted);
      Parser.set_segment_cache(Parser.to_segment(~root, text), text);
      let warm =
        Exn.protect(
          ~finally=() => Parser.segment_cache := None,
          ~f=
            () => {
              ignore(Option.value_exn(Parser.segment_cache^));
              finish(Pasted);
            },
        );
      let result =
        String.prefix(target, at)
        ++ text
        ++ rest
        ++ String.drop_prefix(target, at);
      Option.is_none(difference(result, typed, cold))
      && Option.is_none(difference(result, typed, warm))
      || QCheck.Test.fail_reportf(
           "cold %s, warm %s",
           Test_Editing.printer(cold),
           Test_Editing.printer(warm),
         );
    },
  );
};

let typed_last_case = pieces =>
  Alcotest.test_case(
    String.concat(~sep=" ~ ", pieces),
    `Slow,
    () => {
      let case =
        example(leaf(E, String.concat(pieces)), pieces, [1, 3, 2]);
      Alcotest.(check(bool))(
        show_case(case),
        true,
        Option.is_none(check(case)),
      );
    },
  );

let typed_last = [
  /* The insertion completes a form beside the caret, and what is inside it
     now was read for the place it had before. */
  ["1 + ", "l", "et x = f(1) in x"],
  ["1 + ", "l", "et x = (1, 2) in x"],
  ["1 + ", "l", "et x = 1 : Int - 2 in x"],
  ["1 + ", "t", "ype T = [Int] in 1"],
  ["fun (", "a)", "x -> 1"],
  ["1 : [", "Int]", "x"],
  ["fun (a, ", "b)", "x -> a"],
  /* An operator with no form in a derivation's brackets. */
  ["of_alfa_typ (a", " > b", ") end"],
  ["of_alfa_exp (a", " != b", ") end"],
  ["of_alfa_pat (a", " > b", ") end"],
  ["of_alfa_typ (1", " - 2", ") end"],
  /* An expression between a signature's braces. */
  ["1 : { ", "(9; 8)", " }"],
  ["1 : { ", "if a then b else c", " }"],
  /* A bracket's last half does not hide the form around it. */
  ["", "test f(", "1) end"],
  ["", "if a ", "then a else 1"],
  /* Typed into a delimiter, whose form gets a later one instead. */
  ["let x = 1 i", "(", "n )= 1 in 2"],
  ["let x=1 i", "(", "n )=1 in"],
  ["let x = 1 i", "[", "n ]= 1 in 2"],
  ["if a the", "(", "n ) then b else c"],
  /* A tuple's label is one by the `=` after it, or the dot before it. */
  ["(a ", "=", " 1)"],
  ["(1, `a-b` ", "=", " 1)"],
  ["(_ ", "=", " 1)"],
  ["(", "a", " = 1)"],
  ["(1, ", "`a-b`", " = 1)"],
  ["(b = 1, ", "a", " = 1)"],
  ["(1 ", "+", " a = 1)"],
  ["(a = 1", ", ", "b = 2)"],
  ["(a ", "=", "= 1)"],
  ["fun (a ", "=", " x) -> x"],
  ["let (", "a", " = x) = (a = 1) in x"],
  ["1 : (a ", "=", " Int)"],
  ["1 : (", "a", " = Int, b = Int)"],
  ["f(", "a", " = 1)"],
  ["{ (a ", "=", " 1); 2 }"],
  ["e", ".", "a"],
  ["e.", "a", " - 1"],
  ["(e.", "`a-b`", " = 1)"],
  ["1 : (e", ".", "a)"],
  ["case x | A =", ">", " 1 end"],
];

/* A prefix and suffix can be in place before the last part of an
   invocation. The trigger must be gone and its actual target still live. */
let gen_trigger = {
  open QCheck.Gen;
  let* name = oneof_list(["^^probe", "^^statics", "^^fold"]);
  let* arg = oneof_list(["x", "1", "1 + 2"]);
  let* tail = oneof_list(["b", "2", ""]);
  let* hole = bool;
  let arg = hole && !String.equal(name, "^^fold") ? "" : arg;
  let whole = name ++ "(" ++ arg ++ ")";
  let keys = Test_Editing.string_to_ltr_actions;
  let* missing = int_range(2, String.length(name) - 1);
  let prefix = String.prefix(name, missing);
  let suffix = String.drop_prefix(name, missing);
  let+ (left, right, actions) =
    oneof_list([
      ("", tail, keys(whole)),
      ("", "(" ++ arg ++ ")", keys(name)),
      (prefix, "(" ++ arg ++ ")", keys(suffix)),
      (
        prefix,
        String.drop_prefix(suffix, 1) ++ "(" ++ arg ++ ")",
        keys(String.prefix(suffix, 1)),
      ),
      (name ++ "q", "(" ++ arg ++ ")", [Destruct(Local(Left, ByChar))]),
      ("", arg ++ ")", keys(name ++ "(")),
      ("(", " + 3", keys(name ++ "(" ++ arg) @ [Put_down]),
      ("", "", keys(name ++ "(" ++ arg) @ [ApplyCompletion(All)]),
      ("", "", [Paste(whole)]),
      ("let a = ", "", keys(whole ++ " in a")),
      ("f(", "", keys(whole ++ ")")),
    ]);
  (left, right, actions, name, arg);
};

let check_trigger = ((left, right, actions, name, arg)) => {
  let z =
    enter(Typed, Zipper.init(), left ++ right)
    |> move_to(String.length(left));
  let z =
    List.fold(
      actions,
      ~init=z,
      ~f=(z, a) => {
        let after = perform(z, a);
        let seg = Zipper.unselect_and_zip(after);
        check_ids(seg);
        ignore(MakeTerm.from_zip_for_sem(after, ~root=Exp));
        List.iter(after.refractors.manuals, ~f=((id, _)) =>
          if (!List.mem(Segment.ids(seg), id, ~equal=Id.equal)) {
            QCheck.Test.fail_reportf("lost target after %s", Action.show(a));
          }
        );
        after;
      },
    );
  let seg = Zipper.unselect_and_zip(z);
  let target = String.is_empty(arg) ? Token.implicit_hole_marker : arg;
  let target =
    String.equal(arg, "1 + 2") && !String.equal(name, "^^fold")
      ? "(" ++ arg ++ ")" : target;
  let expected = name ++ "(" ++ target ++ ")";
  !List.mem(tokens_in(seg), name, ~equal=String.equal)
  && String.is_substring(MarkerParse.to_text(z), ~substring=expected)
  && (String.equal(name, "^^fold") || List.length(z.refractors.manuals) == 1);
};

/* An invocation decorates the same operand even beside a tighter
   operator. Compare the terms both while pinned and after removal. */
let probe_term = z => MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
let load_probe = s =>
  PersistentZipper.parse_text(~source="probe", ~root=Exp, s)
  |> Option.value_exn;
/* Compare two copies of the very same edit, including intermediate
   states such as the unit left when the name in f() is deleted. */
let probe_edit = {
  open QCheck.Gen;
  let* tree = int_bound(2) >>= gen_tree(E);
  let arg = text_of(tree);
  let* atom = oneof_list(["x", "abc", "1", "12"]);
  let* target =
    oneof_list([
      atom,
      "",
      "f()",
      "[]",
      "{}",
      "f(" ++ arg ++ ")",
      "(" ++ arg ++ ")",
    ]);
  let* prefix = oneof_list(["let x = ", "if ", ""]);
  let* paste = bool;
  let keys = s =>
    paste ? [Action.Paste(s)] : Test_Editing.string_to_ltr_actions(s);
  let n = String.length(target);
  let replace = s => [Action.Destruct(Local(Left, ByChar)), ...keys(s)];
  let choices =
    n == 0
      ? [(0, keys("true")), (0, keys("idx"))]
      : [
        (0, keys("a")),
        (n, keys("3")),
        (n, replace(String.suffix(target, 1))),
        ...String.is_prefix(target, ~prefix="f(")
             ? [(1, replace("f")), (2, replace("("))]
             : n > 1 && String.mem("([{", target.[0])
                 ? [(1, replace(String.prefix(target, 1)))] : [],
      ];
  let+ (i, actions) = oneof_list(choices);
  (prefix, target, i, actions);
};

let compare_probe_edit = (~saved, (prefix, target, i, actions)) => {
  let z = enter(Typed, Zipper.init(), prefix ++ target);
  let id =
    if (String.is_empty(target)) {
      List.last_exn(Segment.holes(Zipper.zip(z))).id;
    } else {
      Zipper.generalized_neighbor(Left, z) |> Option.value_exn |> Piece.id;
    };
  let z = move_to(String.length(prefix) + i, z);
  let (_, final) =
    List.fold(
      actions,
      ~init=(z, Zipper.add_manual(id, Probe, z)),
      ~f=((bare, pinned), action) => {
        let bare = perform(bare, action);
        let pinned = perform(pinned, action);
        if (!
              EditingPrelude.equal_segment(
                Zipper.zip(bare),
                Zipper.zip(pinned),
              )
            || !
                 Test_MenhirFuzz.equal_terms(
                   probe_term(bare),
                   probe_term(pinned),
                 )) {
          QCheck.Test.fail_reportf(
            "after %s, plain %s, probed %s",
            Action.show(action),
            Test_Editing.printer(bare),
            Test_Editing.printer(pinned),
          );
        };
        (bare, pinned);
      },
    );
  saved(final);
};

let check_probe_save = (z: Zipper.t) => {
  let saved = MarkerParse.to_text(z);
  let loaded = load_probe(saved);
  List.length(z.refractors.manuals) == List.length(loaded.refractors.manuals)
  && String.equal(saved, MarkerParse.to_text(loaded))
  && EditingPrelude.equal_segment(
       holes_first(Zipper.zip(z)),
       holes_first(Zipper.zip(loaded)),
     )
  && Test_MenhirFuzz.equal_terms(probe_term(z), probe_term(loaded))
  || QCheck.Test.fail_reportf(
       "saved %s (%d), reloaded %s (%d)",
       saved,
       List.length(z.refractors.manuals),
       MarkerParse.to_text(loaded),
       List.length(loaded.refractors.manuals),
     );
};

let probe_edits = {
  let cases =
    QCheck.make(probe_edit, ~print=((prefix, target, i, actions)) =>
      Printf.sprintf(
        "%s[%s] at %d %s",
        prefix,
        target,
        i,
        Test_RoundtripFuzz.show_actions(actions),
      )
    );
  QuickAndSlow.law(
    ~quick=10,
    ~count=250,
    "a probe leaves the same code after every key",
    cases,
    compare_probe_edit(~saved=_ => true),
  )
  @ QuickAndSlow.law(
      ~quick=6,
      ~count=150,
      "save and load preserve the edited code and its probes",
      cases,
      compare_probe_edit(~saved=check_probe_save),
    );
};

/* File decoration is transparent, including in ambiguous handwritten
   input. The second column is the program without its decoration. */
let probe_files = [
  ("[^^probe(1, 2)]", "[1, 2]"),
  ("[^^probe(a=1, b=2)]", "[a=1, b=2]"),
  ("1 : ^^probe(A + B)", "1 : A + B"),
  (
    "let g = fun f : ^^probe(Int -> Int) -> f(1) in g(fun x -> x)",
    "let g = fun f : Int -> Int -> f(1) in g(fun x -> x)",
  ),
  ("let ^^probe(a=x, b=y) = 1 in 2", "let a=x, b=y = 1 in 2"),
  ("let x = 1 in^^probe(x + 1)", "let x = 1 in^^probe(x + 1)"),
  ("if^^probe(a && b)then 1 else 2", "if^^probe(a && b)then 1 else 2"),
  ("-^^probe(1 + 2)", "-1 + 2"),
  ("^^fold(^^probe(1 + 2))", "^^fold(1 + 2)"),
  ("(a : I + A)", "(a : I + A)"),
];

let probe_examples = {
  let read = text => enter(Typed, Zipper.init(), text);
  /* Surroundings, invocation and the plain operand on entry. */
  let sum = "^^probe(a + b)";
  let inner = "^^probe(a + ^^probe(b * c))";
  let outer = "^^statics(^^probe(1 + 2) + 3)";
  let entries = [
    ("[", "^^probe(1, 2)", "]", "(1, 2)"),
    ("[", "^^probe(a=1, b=2)", "]", "(a=1, b=2)"),
    ("1 : ", "^^probe(A + B)", "", "(A + B)"),
    (
      "let g = fun f : ",
      "^^probe(Int -> Int)",
      " -> f(1) in g(fun x -> x)",
      "(Int -> Int)",
    ),
    ("let ", "^^probe(a=x, b=y)", " = 1 in 2", "(a=x, b=y)"),
    ("", "^^probe(a=1, b=2)", ".a", "(a=1, b=2)"),
    ("", "^^probe(fun x -> x + 1)", "(3)", "(fun x -> x + 1)"),
    ("", sum, "(3)", "(a + b)"),
    ("", sum, " (3)", "(a + b)"),
    ("let g = ", "^^probe(fun x -> x + 1)", "(3) in g", "(fun x -> x + 1)"),
    ("", sum, " * 3", "(a + b)"),
    ("", sum, ".x", "(a + b)"),
    ("", sum, "**3", "(a + b)"),
    ("", sum, ": Int", "(a + b)"),
    ("", sum, "@<Int>", "(a + b)"),
    ("", "^^probe(1 + 2)", " * 3", "(1 + 2)"),
    ("let x = ", "^^probe(1 + 2)", "in x", "(1 + 2)"),
    ("if ", "^^probe(a == b)", "then 1 else 2", "(a == b)"),
    ("case x | _ => ", "^^probe(x + 1)", "end", "(x + 1)"),
    ("", "^^probe(1 + 2)", "4", "(1 + 2)"),
    ("", sum, " && c", "(a + b)"),
    ("", sum, " |> c", "(a + b)"),
    ("", sum, " :: c", "(a + b)"),
    ("", "^^probe(a :: b)", " ++ c", "(a :: b)"),
    ("let x = ", "^^probe(-a)", "", "(-a)"),
    ("", inner, ".y", "(a + (b * c))"),
    ("", inner, "(3)", "(a + (b * c))"),
    ("", inner, "**d", "(a + (b * c))"),
    ("1 + ", "^^probe(2 * 3)", "", "(2 * 3)"),
    ("", "^^probe(1 + 2)", "(y)", "(1 + 2)"),
    ("", "^^probe(fun x -> x)", "(y)", "(fun x -> x)"),
    ("", "^^probe(1 + 2)", ".x", "(1 + 2)"),
    ("", "^^probe(1 + 2)", "()", "(1 + 2)"),
    ("let f : ", "^^probe(A -> B)", "(C) = 1 in f", "(A -> B)"),
    ("1, ", "^^probe(2, 3)", " ", "(2, 3)"),
    ("2 * ", outer, "", "((1 + 2) + 3)"),
    ("5 - ", outer, "", "((1 + 2) + 3)"),
    ("g ", "^^probe(())", "", "()"),
    ("f ", "^^probe(())", "", "()"),
    ("", "^^probe(f(2))", "(3)", "f(2)"),
    ("", "^^probe(f())", " * 3", "f()"),
    ("", "^^probe(a + f(2))", "(3)", "(a + f(2))"),
    ("(", "^^probe(p=[8])", ", q=2)", "p=[8]"),
    ("f ", "^^probe((1))", "", "(1)"),
    ("f ", "^^probe(23 + 4)", "", "(23 + 4)"),
    ("", "^^probe((1 + 2))", "", "(1 + 2)"),
    ("let y = f ", "^^probe(1 + 2)", " in let ", "(1 + 2)"),
    ("[f ", "^^probe(1 + 2)", ", ", "(1 + 2)"),
  ];
  List.map(
    entries,
    ~f=((before, probe, after, written)) => {
      let text = before ++ probe ++ after;
      Alcotest.test_case(
        text,
        `Quick,
        () => {
          let typed = read(text);
          let check = (via, z) => {
            if (String.equal(after, "4")
                || List.mem(["f ", "g "], before, ~equal=String.equal)) {
              Alcotest.(check(bool))(
                "missing operator",
                true,
                String.is_substring(
                  MarkerParse.to_text(z),
                  ~substring=Token.concave_hole_marker,
                ),
              );
            };
            Alcotest.(check(bool))(
              via ++ " pinned " ++ MarkerParse.to_text(z),
              true,
              !List.is_empty(z.refractors.manuals),
            );
            let removed = perform(z, Probe(RemoveAll));
            Alcotest.(check(string))(
              via,
              MarkerParse.to_text(typed),
              MarkerParse.to_text(z),
            );
            Alcotest.(check(string))(
              via,
              before ++ written ++ after,
              print(Zipper.zip(removed)),
            );
            Alcotest.(check(bool))(
              "same term",
              true,
              Test_MenhirFuzz.equal_terms(probe_term(typed), probe_term(z)),
            );
            Alcotest.(check(bool))(
              "removal",
              true,
              Exp.fast_equal(probe_term(z), probe_term(removed)),
            );
          };
          check("type", typed);
          check("paste", enter(Pasted, Zipper.init(), text));
          check(
            "paste suffix",
            enter(Pasted, read(before ++ probe), after),
          );
          check("reload", load_probe(MarkerParse.to_text(typed)));
          if (String.equal(text, "g ^^probe(())")) {
            check(
              "delete +",
              read("g + ^^probe(())")
              |> move_to(2)
              |> select_until(2, 4)
              |> perform(_, Destruct(Local(Left, ByChar))),
            );
          };
          if (String.equal(text, "f ^^probe(23 + 4)")) {
            check(
              "reclose",
              perform(typed, Destruct(Local(Left, ByChar)))
              |> perform(_, Insert(")")),
            );
          };
          if (String.equal(text, "^^probe(1 + 2) * 3")) {
            check(
              "over +",
              read("^^probe(1 + 2) + 3")
              |> move_to(8)
              |> select_until(8, 9)
              |> enter(Pasted, _, "*"),
            );
          };
          if (String.equal(text, "let x = ^^probe(-a)")) {
            check(
              "before",
              read(probe) |> move_to(0) |> enter(Typed, _, before),
            );
          };
        },
      );
    },
  );
};

let probe_operands = {
  open QCheck.Gen;
  let gen = {
    let* name = oneof_list(["^^probe", "^^statics"]);
    let* (l, arg, r) =
      oneof_weighted([
        (
          3,
          {
            let* arg = oneof_list(["1 + 2", "1 - 2", "1 * 2"]);
            let+ (l, r) =
              oneof_list([
                ("-", ""),
                ("2 * ", ""),
                ("", "*3"),
                ("5 - ", ""),
                ("1 + ", ""),
                ("f ", ""),
                ("", ""),
                ("", " + 3"),
                ("", "(3)"),
                ("", " (3)"),
                ("", ".x"),
                ("", "**3"),
                ("", " && c"),
                ("", " |> c"),
                ("", " :: c"),
                ("", " ++ c"),
                ("", "word"),
                ("let x = ", "in x"),
                ("if ", "then 1 else 2"),
              ]);
            (l, arg, r);
          },
        ),
        (
          1,
          oneof_list([
            ("let x = ", "a", " in x"),
            ("let f = fun ", "a : Int", " -> a in f(2)"),
            ("case [1] | ", "a::b", " => a | _ => 0 end"),
            ("let ", "x :: y", " = [1] in x"),
            ("let x : ", "Int -> Int", " = fun a -> a in x(3)"),
          ]),
        ),
      ]);
    let text = l ++ name ++ "(" ++ arg;
    let keys = Test_Editing.string_to_ltr_actions;
    let+ (before, after, actions) =
      oneof_list([
        ("", "", keys(text ++ ")" ++ r)),
        ("", "", [Action.Paste(text ++ ")" ++ r)]),
        (text ++ ")", "", String.is_empty(r) ? [] : [Action.Paste(r)]),
        (l, r, [Action.Paste(name ++ "(" ++ arg ++ ")")]),
        (l, "(" ++ arg ++ ")" ++ r, keys(name)),
        (text, "", [Action.Put_down] @ keys(r)),
      ]);
    ((l, arg, r), text ++ ")" ++ r, before, after, actions);
  };
  let show = ((_, _, l, r, actions)) =>
    l ++ "¦" ++ r ++ " " ++ Test_RoundtripFuzz.show_actions(actions);
  QuickAndSlow.law(
    ~quick=5,
    ~count=100,
    "a probe preserves its operand",
    QCheck.make(gen, ~print=show),
    (((prefix, arg, suffix), invoked, l, r, actions)) => {
      let read = text => enter(Typed, Zipper.init(), text);
      let grouped = "(" ++ arg ++ ")";
      let adjacent = String.equal(prefix, "f ");
      let grouped =
        adjacent
          ? Zipper.unzip(
              Zipper.zip(read(prefix))
              @ [Piece.mk_grout(Concave)]
              @ Zipper.zip(read(grouped)),
            )
          : read(prefix ++ grouped ++ suffix);
      let expected =
        String.equal(arg, "a") ? read(prefix ++ arg ++ suffix) : grouped;
      let z = read(l ++ r) |> move_to(String.length(l));
      let z = List.fold(actions, ~init=z, ~f=perform);
      let removed = perform(z, Probe(RemoveAll));
      List.length(z.refractors.manuals) == 1
      && check_probe_save(z)
      && EditingPrelude.equal_segment(Zipper.zip(expected), Zipper.zip(z))
      && List.is_empty(removed.refractors.manuals)
      && EditingPrelude.equal_segment(
           Zipper.zip(expected),
           Zipper.zip(removed),
         )
      && Test_MenhirFuzz.equal_terms(probe_term(expected), probe_term(z))
      && Exp.fast_equal(probe_term(z), probe_term(removed))
      && Option.is_none(unsettled(~root=Exp, ~z, Zipper.zip(z)))
      || QCheck.Test.fail_reportf(
           "expected %s in %s, got %s, removed %s",
           MarkerParse.to_text(expected),
           invoked,
           MarkerParse.to_text(z),
           MarkerParse.to_text(removed),
         );
    },
  );
};

let triggers = {
  let show = ((l, r, actions, _, _)) =>
    Printf.sprintf(
      "%s¦%s %s",
      l,
      r,
      Test_RoundtripFuzz.show_actions(actions),
    );
  QuickAndSlow.law(
    ~quick=5,
    ~count=150,
    "expand completed invocations",
    QCheck.make(~print=show, gen_trigger),
    check_trigger,
  );
};

/* Cut the selection across a declaration in either direction. A
   comment selects full lines. Layout keeps the chosen characters. */
let layout = {
  open QCheck.Gen;
  let gen = {
    let* decl = oneof_list(["let", "type"]);
    let* name = oneof_list(["x", "foo", "a"]);
    let* backwards = bool;
    let+ action =
      oneof_list([
        Action.Format(Indent),
        Format(Spacing),
        Format(Pretty),
        AdjustIndent(Right, Always),
        AdjustIndent(Left, Always),
        ToggleLineComment,
      ]);
    let (a, b) = backwards ? ("¦", "§") : ("§", "¦");
    (decl ++ a ++ " " ++ name ++ " =\n  1 in" ++ b ++ "\n" ++ name, action);
  };
  let check = ((initial, a)) => {
    let before = Test_Editing.parse_zipper(initial);
    let z = Test_Editing.perform(before, [a]);
    check_selection(before, a, z);
    check_ids(Zipper.unselect_and_zip(z));
    let text = print(Zipper.unselect_and_zip(z));
    switch (a) {
    | ToggleLineComment =>
      let lines = List.take(String.split(text, ~on='\n'), 2);
      String.equal(selected(z), String.concat(~sep="\n", lines))
      && List.for_all(lines, ~f=s =>
           String.is_prefix(s, ~prefix="#")
           && String.is_suffix(s, ~suffix="#")
         );
    | _ => Option.is_none(difference(text, read_whole(text), z))
    };
  };
  let show = ((s, a)) => s ++ " " ++ Action.show(a);
  QuickAndSlow.law(
    ~quick=3,
    ~count=60,
    "keep a range across delimiters",
    QCheck.make(~print=show, gen),
    check,
  );
};

let range_tests = {
  let check = (initial, actions, expected) =>
    Alcotest.test_case(
      initial,
      `Quick,
      () => {
        let z = Test_Editing.parse_zipper(initial);
        let after =
          List.fold(
            actions,
            ~init=z,
            ~f=(z, action) => {
              let after = Test_Editing.perform(z, [action]);
              check_ids(Zipper.unselect_and_zip(after));
              check_selection(z, action, after);
              after;
            },
          );
        Alcotest.(check(string))("selection", expected, selected(after));
      },
    );
  [
    Alcotest.test_case(
      "extend a delimiter across its hole",
      `Quick,
      () => {
        let z =
          enter(Typed, Zipper.init(), "let x =")
          |> perform(_, Move(End))
          |> perform(_, Insert("="));
        Alcotest.(check(EditingPrelude.segment))(
          "equals",
          read_whole("let x =="),
          Zipper.unselect_and_zip(z),
        );
      },
    ),
    Alcotest.test_case(
      "the nearer closer replaces the old one",
      `Quick,
      () => {
        let z =
          enter(Typed, Zipper.init(), "f((a b))")
          |> move_to(4)
          |> perform(_, Insert(")"))
          |> perform(_, Move(End))
          |> perform(_, Destruct(Local(Left, ByChar)));
        Alcotest.(check(EditingPrelude.segment))(
          "balanced",
          read_whole("f((a) b)"),
          Zipper.unselect_and_zip(z),
        );
      },
    ),
    Alcotest.test_case(
      "free two different delimiters from the same form",
      `Quick,
      () => {
        let text = "let x = 1 in a";
        let last =
          List.fold(
            [Cut(0, 3), Type(0, " y ="), Type(0, "let"), Cut(0, 3)],
            ~init=(text, enter(Typed, Zipper.init(), text)),
            ~f=((text, z), edit) => {
              let (text, z) = List.last_exn(steps_from(z, text, edit));
              check_ids(Zipper.unselect_and_zip(z));
              (text, z);
            },
          );
        ignore(MakeTerm.from_zip_for_sem(snd(last), ~root=Exp));
      },
    ),
    Alcotest.test_case(
      "a loose in does not own a label's equals",
      `Quick,
      () => {
        let (_, z) =
          List.last_exn(steps("(a = 2, let x = 1 in z)", Cut(8, 17)));
        let seg = Zipper.unselect_and_zip(z);
        Alcotest.(check(string))("text", "(a = 2,  in z)", print(seg));
        let labels =
          EditingPrelude.find_tiles(
            Tile.is_tuple_label_eq,
            CanonicalCompletion.for_make_term(seg).completed_seg,
          );
        Alcotest.(check(int))("label preserved", 1, List.length(labels));
      },
    ),
    Alcotest.test_case(
      "the next key inside the new in",
      `Quick,
      () => {
        let z =
          enter(Typed, Zipper.init(), "let a = 1 in n")
          |> move_to(8)
          |> enter(Typed, _, "let b = ")
          |> move_to(21)
          |> enter(Typed, _, "iz");
        Alcotest.(check(string))(
          "key",
          "let a = let b = 1 in izn",
          print(Zipper.unselect_and_zip(z)),
        );
      },
    ),
    Alcotest.test_case(
      "comment pasted over part of a token",
      `Quick,
      () => {
        let z = Test_Editing.parse_zipper("let abcdef§gh¦");
        let z = perform(z, Paste("#p\n q#\n1"));
        let line =
          List.nth_exn(
            String.split(print(Zipper.unselect_and_zip(z)), ~on='\n'),
            1,
          );
        Alcotest.(check(int))(
          "continuation",
          11,
          Token.leading_spaces(line),
        );
      },
    ),
    check("iz§n¦", [AdjustIndent(Left, Always), Format(Spacing)], "n"),
    check("let x §=¦ 1 in x", [Insert("(")], "="),
    check(
      "let§ x =\n  1 in¦\nx",
      [AdjustIndent(Right, Always), AdjustIndent(Left, Always)],
      " x =\n  1 in",
    ),
    check("let§ x =\n  1 in¦\nx", [Format(Indent)], " x =\n  1 in"),
    check(
      "let x =\n§1 in\nx¦",
      [ToggleLineComment, ToggleLineComment],
      "1 in\nx",
    ),
    Alcotest.test_case(
      "refuse a nested comment across lines",
      `Quick,
      () => {
        let z = Test_Editing.parse_zipper("§let x = \"#\" in\nx¦");
        switch (Test_Editing.perform_one(ToggleLineComment, z)) {
        | Error(Cant_destruct) => ()
        | _ => Alcotest.fail("comment contains a delimiter")
        };
      },
    ),
    check(
      "case x§\n| 1 =¦> 2\n| y => 3\nend",
      [ToggleLineComment],
      "#case x#\n#| 1 => 2#",
    ),
    check("ab¦c +\n§x", [ToggleLineComment], "#abc +#\n#x#"),
    Alcotest.test_case(
      "wrap a displaced closer, then remove the wrapper",
      `Quick,
      () => {
        let (_, z) =
          List.last_exn(
            steps("let x = a in x", Over(Typed, 8, 9, "1 in 2")),
          );
        let z = z |> move_to(13) |> select_until(13, 17);
        Alcotest.(check(string))("before", "2 in", selected(z));
        let z = perform(z, Insert("("));
        check_ids(Zipper.unselect_and_zip(z));
        Alcotest.(check(string))("after", "2 in", selected(z));
        let z = perform(z, Move(Local(Left, ByChar)));
        let z = perform(z, Destruct(Local(Left, ByChar)));
        ignore(Test_Editing.statics_of(~settings, z));
      },
    ),
  ];
};

let suggestions = {
  let suggest = (start, text) => {
    let z =
      Test_Editing.parse_zipper(start)
      |> perform(_, Buffer(Set(LLM(text))));
    ignore(MakeTerm.from_zip_for_sem(z, ~root=Exp));
    z;
  };
  let resize = d => Action.Select(Resize(Local(d, ByToken)));
  let after = (z, actions) =>
    List.fold(
      actions,
      ~init=z,
      ~f=(z, a) => {
        let z = perform_at(~root=Exp, ~syntax=CachedSyntax.init(z), z, a);
        ignore(MakeTerm.from_zip_for_sem(z, ~root=Exp));
        z;
      },
    );
  [
    Alcotest.test_case(
      "accept part of a suggestion",
      `Quick,
      () => {
        let z =
          after(suggest("f¦", "(1, 2)"), [resize(Right), Buffer(Clear)]);
        Alcotest.(check(string))("accepted", "f(", print(Zipper.zip(z)));
        Alcotest.(check(bool))(
          "settled",
          true,
          Option.is_none(unsettled(~root=Exp, ~z, Zipper.zip(z))),
        );
        ignore(after(z, [Move(Local(Left, ByChar))]));
      },
    ),
    Alcotest.test_case(
      "suggestion is separate from the program",
      `Quick,
      () => {
        let z =
          after(suggest("1 + a¦", " * 2"), [resize(Left), Buffer(Clear)]);
        Alcotest.(check(string))("kept", "1 + a", print(Zipper.zip(z)));
        let z =
          after(
            suggest("1 + ¦", "foo"),
            [
              Select(Resize(Local(Right, ByChar))),
              Buffer(Clear),
              Insert("x"),
            ],
          );
        Alcotest.(check(string))(
          "caret after dismissal",
          "1 + x",
          print(Zipper.zip(z)),
        );
        let z = after(suggest("(¦", "1)"), [Buffer(Accept)]);
        Alcotest.(check(string))("accepted", "(1)", print(Zipper.zip(z)));
        let compound = "^^probe(1 + 2) * 3";
        let z = after(suggest("¦", compound), [Buffer(Accept)]);
        Alcotest.(check(string))(
          "accepted group",
          "(1 + 2) * 3",
          print(Zipper.zip(z)),
        );
        Alcotest.(check(string))(
          "accepted probe",
          "^^probe((1 + 2)) * 3",
          MarkerParse.to_text(z),
        );
        let z = after(suggest("¦", "^^probe(1) + 2"), [Buffer(Accept)]);
        Alcotest.(check(string))(
          "probe",
          "^^probe(1) + 2",
          MarkerParse.to_text(z),
        );
      },
    ),
  ];
};

let tests = [
  (
    "Typing Order: Probe Edits",
    probe_edits
    @ [
      Alcotest.test_case(
        "a program can splice beside a probed hole",
        `Quick,
        () => {
          let z = enter(Typed, Zipper.init(), "^^probe()");
          Alcotest.(check(bool))(
            "one token",
            true,
            Parser.boundary_merges("idx", z),
          );
          Alcotest.(check(bool))(
            "program",
            false,
            Parser.boundary_merges("let x = 1 in x", z),
          );
        },
      ),
    ]
    @ QuickAndSlow.law(
        ~quick=5,
        ~count=60,
        "Reparse preserves saved probe syntax",
        QCheck.make(
          ~print=Fn.id,
          QCheck.Gen.(
            let* op = oneof_list(["+", ";", "*", ","]);
            let* n = int_bound(100);
            let probe = "^^probe(" ++ Int.to_string(n) ++ op ++ " 3)";
            oneof_list(["1; " ++ probe, "f(" ++ probe ++ ")", probe])
          ),
        ),
        text => {
          let z = load_probe(text);
          let saved = MarkerParse.to_text(z);
          let parsed = perform(z, Reparse) |> MarkerParse.to_text;
          String.equal(saved, parsed)
          || QCheck.Test.fail_reportf("%s became %s", saved, parsed);
        },
      ),
  ),
  (
    "Typing Order: Probe Files",
    List.map(probe_files, ~f=((text, plain)) =>
      Alcotest.test_case(
        text,
        `Quick,
        () => {
          let z = load_probe(text) |> perform(_, Probe(RemoveAll));
          Alcotest.(check(string))(
            "plain program",
            plain,
            Printer.of_zipper(~holes="", ~concave_holes="", z),
          );
        },
      )
    )
    @ [
      /* The lexer now agrees with typing. A space after the keyword
         lets the trigger stand on its own. */
      Alcotest.test_case("paste a probe beside a keyword", `Quick, () =>
        List.iter(
          [
            ("let x = 1 in^^probe(x + 1)", "let x = 1 in^^probe(x + 1)"),
            ("let x = 1 in ^^probe(x + 1)", "let x = 1 in (x + 1)"),
            (
              "if^^probe(a && b)then 1 else 2",
              "if^^probe(a && b)then 1 else 2",
            ),
            ("if ^^probe(a && b)then 1 else 2", "if (a && b)then 1 else 2"),
          ],
          ~f=((text, expected)) => {
            let z = enter(Pasted, Zipper.init(), text);
            Alcotest.(check(string))(
              "plain",
              expected,
              print(Zipper.zip(z)),
            );
            Alcotest.(check(bool))("reload", true, check_probe_save(z));
          },
        )
      ),
      Alcotest.test_case(
        "reuse unchanged probed code in an update", `Quick, () => {
        List.iter(
          [
            ("let f = a in f", "^^probe(a)", "let f = a in f", 0),
            (
              "let f = fun x -> x + 1 in f",
              "fun x -> ^^probe(x) + 2",
              "let f = fun x -> x + 2 in f",
              0,
            ),
            (
              "let f = ^^probe(a) + b in f",
              "a + ^^probe(b)",
              "let f = ^^probe(a) + b in f",
              1,
            ),
          ],
          ~f=((text, code, expected, count)) => {
            let z =
              Test_AgentTools.run_agent_action(
                text,
                Update(Definition, "f", code),
              )
              |> Result.ok
              |> Option.value_exn;
            Alcotest.(check(string))(
              "as on dev",
              expected,
              MarkerParse.to_text(z),
            );
            Alcotest.(check(int))(
              "no stale pins",
              count,
              List.length(z.refractors.manuals),
            );
          },
        )
      }),
    ],
  ),
  ("Typing Order: Histories", histories),
  ("Typing Order: Suggestions", suggestions),
  ("Typing Order: Ranges", range_tests @ layout),
  (
    "Typing Order: Triggers",
    triggers
    @ probe_operands
    @ probe_examples
    @ [
      Alcotest.test_case(
        "a module probe sees its whole expression", `Quick, () =>
        List.iter(
          [("let x = 2 * ", ""), ("let x = ", " * 5")],
          ~f=((l, r)) => {
            let probe = "^^probe(1 + 3)";
            let source = l ++ probe ++ r;
            let read = text =>
              Parser.to_zipper(~root=Mod, text) |> Option.value_exn;
            let start = read(l ++ r) |> move_to(String.length(l));
            let paste = (z, s) =>
              perform_at(
                ~root=Mod,
                ~syntax=CachedSyntax.init(z),
                z,
                Paste(s),
              );
            let loaded =
              PersistentZipper.parse_text(
                ~root=Mod,
                ~source="module",
                MarkerParse.to_text(read(source)),
              )
              |> Option.value_exn;
            List.iter(
              [
                read(source),
                paste(Zipper.init(), source),
                paste(start, probe),
                loaded,
              ],
              ~f=z => {
                Alcotest.(check(string))(
                  "target",
                  l ++ "^^probe((1 + 3))" ++ r,
                  MarkerParse.to_text(z),
                );
                Alcotest.(check(string))(
                  "pair",
                  l ++ "(1 + 3)" ++ r,
                  print(Zipper.zip(z)),
                );
              },
            );
          },
        )
      ),
      Alcotest.test_case(
        "the assistant reads saved probe syntax on both paths",
        `Quick,
        () => {
          let code = "^^probe(1 + 2)";
          let slow =
            CompositionGo.Local.PerformUtils.introduce(
              ~fast=false,
              Zipper.init(),
              code,
            )
            |> Result.ok
            |> Option.value_exn;
          Alcotest.(check(string))("slow", code, MarkerParse.to_text(slow));
          let text = "let f = " ++ code ++ " in f";
          let z =
            Test_Editing.perform_one(
              ~settings,
              Structural(Update(Definition, "f", code)),
              load_probe(text),
            )
            |> Result.ok
            |> Option.value_exn;
          Alcotest.(check(string))("update", text, MarkerParse.to_text(z));
          Alcotest.(check(int))(
            "one probe",
            1,
            List.length(z.refractors.manuals),
          );
        },
      ),
      Alcotest.test_case(
        "a changed operator keeps its group",
        `Quick,
        () => {
          let z =
            enter(Typed, Zipper.init(), "^^probe(1 + 2)")
            |> move_to(3)
            |> select_until(3, 4)
            |> enter(Pasted, _, "*");
          Alcotest.(check(string))(
            "saved",
            "^^probe((1 * 2))",
            MarkerParse.to_text(z),
          );
        },
      ),
      Alcotest.test_case(
        "a copy of a probed group prints the same text",
        `Quick,
        () => {
          let z = enter(Typed, Zipper.init(), "^^probe(1 + 2)");
          Alcotest.(check(string))(
            "copy",
            MarkerParse.to_text(z),
            MarkerParse.to_text(Zipper.refresh_ids(z)),
          );
        },
      ),
      Alcotest.test_case(
        "a single labeled entry keeps its group on reload",
        `Quick,
        () => {
          let z =
            enter(Typed, Zipper.init(), "^^probe(a=1, b=2).a")
            |> move_to(4)
            |> select_until(4, 9)
            |> perform(_, Destruct(Local(Left, ByChar)));
          let saved = MarkerParse.to_text(z);
          Alcotest.(check(string))("group", "^^probe((a=1)).a", saved);
          Alcotest.(check(bool))(
            "reload",
            true,
            Test_MenhirFuzz.equal_terms(
              probe_term(z),
              probe_term(load_probe(saved)),
            ),
          );
        },
      ),
      Alcotest.test_case("holes and nested probe arguments", `Quick, () =>
        List.iter(
          [
            ("^^probe(1 + ¿)*3", "^^probe((1+¿))*3", "(1+¿)*3"),
            ("^^probe(1 + )*3", "^^probe((1+¿))*3", "(1+¿)*3"),
            ("^^probe(1 ⧖ 2)*3", "^^probe((1⧖2))*3", "(1⧖2)*3"),
            ("^^probe(^^statics(1+2))*3", "^^probe((1+2))*3", "(1+2)*3"),
            ("^^statics(^^probe(x))", "^^statics(x)", "x"),
            ("^^probe(^^statics(x))", "^^probe(x)", "x"),
          ],
          ~f=((text, pinned, plain)) => {
            let check = (via, z) => {
              let compare = (expected, z) =>
                Alcotest.(check(string))(
                  text ++ via,
                  expected,
                  String.filter(MarkerParse.to_text(z), ~f=c =>
                    !Char.equal(c, ' ')
                  ),
                );
              compare(pinned, z);
              compare(plain, perform(z, Probe(RemoveAll)));
            };
            check(" typed", enter(Typed, Zipper.init(), text));
            check(" pasted", enter(Pasted, Zipper.init(), text));
            check(
              " loaded",
              load_probe(
                MarkerParse.to_text(enter(Typed, Zipper.init(), text)),
              ),
            );
          },
        )
      ),
      Alcotest.test_case(
        "a probe after a deleted operator stays an operand",
        `Quick,
        () => {
          let z =
            enter(Typed, Zipper.init(), "g + ^^probe(23 + 4)")
            |> move_to(2)
            |> select_until(2, 4)
            |> perform(_, Destruct(Local(Left, ByChar)));
          Alcotest.(check(string))(
            "group",
            "g ^^probe((23 + 4))",
            Printer.of_zipper(~concave_holes="", z),
          );
          Alcotest.(check(int))(
            "missing operator",
            1,
            List.length(Segment.holes(Zipper.zip(z))),
          );
        },
      ),
      Alcotest.test_case(
        "the name precedes an empty argument and another application",
        `Quick,
        () =>
        List.iter(
          ["^^probe", "^^fold"],
          ~f=name => {
            let z =
              enter(Typed, Zipper.init(), name ++ ")(1)")
              |> move_to(String.length(name))
              |> perform(_, Insert("("));
            Alcotest.(check(bool))(
              "expanded",
              false,
              List.mem(tokens_in(Zipper.zip(z)), name, ~equal=String.equal),
            );
            Alcotest.(check(int))(
              "one probe or fold",
              1,
              List.length(z.refractors.manuals)
              + Id.Map.length(
                  MakeTerm.from_zip_for_sem(z, ~root=Exp).projectors,
                ),
            );
          },
        )
      ),
      Alcotest.test_case(
        "the operator after a hole does not take its probe", `Quick, () =>
        List.iter(
          [
            "(^^probe(), 1)",
            "^^probe()+ 1",
            "let x = ^^probe()in x",
            "if ^^probe()then 1 else 2",
            "fun ^^probe()-> 1",
          ],
          ~f=text => {
            let z = enter(Typed, Zipper.init(), text);
            Alcotest.(check(string))(
              text,
              String.substr_replace_all(text, ~pattern="()", ~with_="(¿)"),
              MarkerParse.to_text(z),
            );
          },
        )
      ),
      Alcotest.test_case(
        "a probe releases its hole",
        `Quick,
        () => {
          let z = enter(Typed, Zipper.init(), "1 + ^^probe(x)");
          Alcotest.(check(int))(
            "probed",
            1,
            List.length(z.refractors.manuals),
          );
          let z =
            Test_Editing.perform(
              z,
              List.init(4, ~f=_ => Action.Destruct(Local(Left, ByChar)))
              @ [Probe(RemoveAll)],
            );
          Alcotest.(check(EditingPrelude.segment))(
            "unprobed",
            read_whole("1"),
            Zipper.zip(z),
          );
        },
      ),
      Alcotest.test_case(
        "a probe that would lose its target stays visible", `Quick, () =>
        List.iter(
          [
            ("fun x ^^probe(-> 2)", "fun x ^^probe((-> 2))"),
            ("let x ^^probe(= 1) in 2", "let x ^^probe(= 1) in 2"),
          ],
          ~f=((text, saved)) => {
            let z = enter(Typed, Zipper.init(), text);
            Alcotest.(check(string))(
              "invocation",
              saved,
              Printer.of_zipper(~holes="", ~concave_holes="", z),
            );
          },
        )
      ),
      Alcotest.test_case(
        "a livelit before an operand",
        `Quick,
        () => {
          let z =
            Test_Editing.perform(
              Test_Editing.parse_zipper("¦2"),
              Test_Editing.string_to_ltr_actions("^slider "),
            );
          Alcotest.(check(bool))(
            "slider",
            true,
            String.is_prefix(MarkerParse.to_text(z), ~prefix="^^livelit("),
          );
        },
      ),
      Alcotest.test_case("a probe stays on its hole", `Quick, () =>
        List.iter(
          [
            "let x = ^^probe() in x",
            "f(^^probe())",
            "if ^^statics() then 1 else 2",
          ],
          ~f=text =>
          List.iter(
            [Typed, Pasted],
            ~f=entry => {
              let z = enter(entry, Zipper.init(), text);
              let expected =
                String.substr_replace_all(text, ~pattern="()", ~with_="(¿)");
              Alcotest.(check(string))(
                text,
                expected,
                MarkerParse.to_text(z),
              );
            },
          )
        )
      ),
      Alcotest.test_case(
        "unfolding leaves one probe on the root",
        `Quick,
        () => {
          let z =
            enter(Typed, Zipper.init(), "^^statics(^^fold(^^probe(x)))")
            |> perform(_, Destruct(Local(Left, ByChar)));
          Alcotest.(check(int))(
            "one probe",
            1,
            List.length(z.refractors.manuals),
          );
          Alcotest.(check(string))(
            "outer probe",
            "^^statics(x)",
            MarkerParse.to_text(z),
          );
        },
      ),
    ],
  ),
  (
    "Typing Order: Forms",
    [Alcotest.test_case("all forms by sort", `Slow, check_forms)],
  ),
  (
    "Typing Order: Edits",
    [
      /* The text read whole attaches else to if and leaves the
         derivation open. A later end must not tear the if in two. */
      edit_case(`Quick, ("if 1 a else a end", Type(5, "of_alfa_exp "))),
      edit_case(`Quick, ("let a in a)", Type(4, "("))),
      edit_case(`Quick, ("(test (if 1 then) else a) end)", Type(16, " 2"))),
      edit_case(`Quick, ("(test (if 1 then) else a) end)", Type(16, "="))),
      edit_case(`Quick, ("let x = (1 in x)", Over(Pasted, 11, 11, "+ 2 "))),
      edit_case(
        `Quick,
        ("if (a then b) else c", Over(Pasted, 6, 6, "+ d ")),
      ),
      edit_case(
        `Quick,
        ("if a then (b else c)", Over(Pasted, 13, 13, "+ d ")),
      ),
      edit_case(`Quick, ("casex || 1 => 2 end", Cut(4, 7))),
      edit_case(`Quick, ("x : M.fun T -> 1", Cut(6, 10))),
      edit_case(`Quick, ("^x", Wrap(0, 1, "{"))),
      edit_case(`Quick, ("&&", Wrap(0, 1, "{"))),
    ]
    @ List.map(edits, ~f=edit_case(`Slow, _))
    @ List.map(edits_out_of_order, ~f=((text, edit)) =>
        no_fault_case(text, edit)
      )
    @ [
      no_fault_case(
        ~speed=`Quick,
        "of_prop consistent ~ end",
        Copied(19, 20, 18),
      ),
      no_fault_case(
        ~speed=`Quick,
        "of_jdmt matched_sum with end",
        Copied(19, 24, 19),
      ),
      keyword_deleted,
      subtracts_in_a_derivation("of_alfa_exp 1 : Int - 2 end"),
      subtracts_in_a_derivation("of_alfa_exp 1 : a - 2 end"),
    ]
    @ [projected]
    @ owed_spaces
    @ kept
    @ no_faults,
  ),
  (
    "Typing Order: Changed Words",
    List.map(changed_words, ~f=changed_case(`Slow, _))
    @ changed_word
    @ List.map(["matched_sum", "matched_prod", "matched_arrow"], ~f=name =>
        changed_case(
          `Quick,
          ("of_jdmt a:a+" ++ name ++ " with end", name, name ++ "s"),
        )
      )
    @ List.map(["matched_prod", "matched_arrow", "matched_sum"], ~f=name =>
        changed_case(
          `Quick,
          (
            "of_jdmt matched_prod with == " ++ name ++ " with end",
            "with",
            "types",
          ),
        )
      ),
  ),
  ("Typing Order: Typed Last", List.map(typed_last, ~f=typed_last_case)),
  (
    "Typing Order: Pieces In Any Order",
    in_any_order
    @ pasted_strings
    @ List.map(
        ~f=read_at_once,
        [
          "let s = \"a (\nb\" in let x = 1 in\nlet y = 2 in s",
          {|{ let s = "a\"b"; let x = 1 }|},
          "let s = # 1 \"a\" ` in\nlet y = 2 in s",
          "1 # a \"b\n c # + \"# d\" # e",
          "(`a b` = 1, `c\n = 2) + `d",
          "\"é ^^ ⟦1⟧ \\n\" ++ \"\"",
          "# step #\xef\xb8\x8f\xe2\x83\xa31 #",
          "\"a\"\xcc\x81b\"",
          "`a`\xcc\x81b`",
          "\"a\r\xcc\x81b\" + 1",
          "#a\r\xcc\x81b# + 1",
        ],
      )
    @ [combining_in_text]
    @ List.map(
        ~f=agent_wrote,
        [
          "(1 : A + B)",
          {|"a\"b"|},
          "1 : proof_of",
          "let s = \"a\r\nb\" in s",
        ],
      ),
  ),
  ("Typing Order: Agent", agent_members @ agent_expressions @ agent_previews),
  (
    "Typing Order: Paste",
    open_quotes
    @ before_token("term", "")
    @ before_token("fragment", "let y = 2 + ")
    @ cached_copy,
  ),
  ("Typing Order: Any Order", any_order),
  (
    "Typing Order: Known Exceptions",
    List.map(known_exceptions, ~f=e => example_case(e))
    @ [
      crossing_case(Type(16, " (")),
      crossing_case(Over(Pasted, 16, 16, " (")),
      example_case(
        ~speed=`Quick,
        {
          name: "proof_of before the type that makes it a keyword",
          covers: in_segment(chosen_when_typed),
          shows: [Entering],
          examples: [
            (
              example(
                node(E, "type t = %t", [leaf(T, "proof_of")]),
                ["type t ", "= proof_of"],
                [2, 1],
              ),
              (Entering, In_segment("proof_of")),
            ),
          ],
        },
      ),
    ],
  ),
];
