/* Helpers for the read-back tests: printing Defensively, reading text as
   the editor and the CLI do, and print_reads_back, which checks that a print
   reads back as the term printed. */

open Alcotest;
open Haz3lcore;
open Language;
open EditingPrelude;

let exp_to_segment_settings = ExpToSegment.Settings.editable(~inline=true);

let exp_to_segment =
  ExpToSegment.exp_to_segment(~settings=exp_to_segment_settings);

let defensive_print = (exp: Exp.t): string =>
  print_seg(exp_to_segment(exp));

/* Type the text through the editor, one character at a time. */
let defensive_reprint = (text: string): option(string) =>
  Parser.to_term(text, ~root=Exp) |> Option.map(~f=defensive_print);

/* Defensive printing reaches a fixpoint: reparsing what it prints gives a
   term that prints the same, so the parens it adds don't pile up. */
let defensive_print_stable_test = (name: string, text: string) =>
  test_case(name, `Slow, () =>
    switch (defensive_reprint(text)) {
    | None => Alcotest.fail("Failed to parse " ++ text)
    | Some(once) =>
      check(
        option(string),
        "Defensive print is stable: " ++ once,
        Some(once),
        defensive_reprint(once),
      )
    }
  );

module Typed = {
  let parse = text =>
    PersistentZipper.parse_text(~source="property", ~root=Exp, text)
    |> Option.map(~f=z =>
         MakeTerm.from_zip_for_sem_with_completion(z, ~root=Exp)
       );

  let read = text =>
    Option.map(parse(text), ~f=((parsed, _)) => parsed.term);
};

let some_annotation = (~f: IdTagged.IdTag.t => bool, e: Exp.t): bool => {
  let found = ref(false);
  let _ =
    Grammar.map_exp_annotation(
      ann => {
        if (f(ann)) {
          found := true;
        };
        ann;
      },
      e,
    );
  found^;
};

/* Whether some tile in the term is missing a shard. */
let is_incomplete = some_annotation(~f=ann => !List.is_empty(ann.incomplete));

/* Whether a program is finished and every piece of it stands where it belongs:
   no delimiter is missing, no hole holds pieces, no operand is missing and no
   piece is a text that is no token, as one that begins with a combining accent. A
   word that is no name, `1x`, is a token. An operator that Hazel lacks makes a hole that holds its operands. A
   `?` that somebody wrote is an operand like any other, and a type error is no
   matter of place. */
let is_in_place = (e: Exp.t): bool => {
  let found = ref(false);
  let ask = (is_out_of_place, continue, x: IdTagged.t(_)) => {
    if (is_out_of_place(x.term)) {
      found := true;
    };
    continue(x);
  };
  let is_no_token = text => !Form.is_potential_token(text);
  /* The holes that one writes in a derivation are `_` and a type's `?`, which
     are terms of their own. A `Hole` there is something that has no place. */
  let derivation = (d: Drv.Any.t) => {
    let _: Drv.Any.t =
      Drv.Any.map_term(
        ~f_exp=
          ask(
            fun
            | (Hole(_): DrvTermBase.exp_term) => true
            | _ => false,
          ),
        ~f_pat=
          ask(
            fun
            | (Hole(_): DrvTermBase.pat_term) => true
            | _ => false,
          ),
        ~f_typ=
          ask(
            fun
            | (Hole(_): DrvTermBase.typ_term) => true
            | _ => false,
          ),
        ~f_tpat=
          ask(
            fun
            | (Hole(_): DrvTermBase.tpat_term) => true
            | _ => false,
          ),
        d,
      );
    ();
  };
  let _: Exp.t =
    Exp.map_term(
      /* Of all terms only a hole has parts of any sort, its pieces. */
      ~f_any=
        (_, piece) => {
          found := true;
          piece;
        },
      ~f_exp=
        ask(
          fun
          | (DrvQuote(d, _): Exp.term) => {
              derivation(d);
              false;
            }
          | Invalid(text) => is_no_token(text)
          /* The others have no derivation in them. */
          | _ => false,
        ),
      ~f_pat=
        ask(
          fun
          | (Invalid(text): Pat.term) => is_no_token(text)
          | _ => false,
        ),
      ~f_typ=
        ask(
          fun
          | (Unknown(Hole(Invalid(text))): Typ.term) => is_no_token(text)
          | _ => false,
        ),
      ~f_tpat=
        ask(
          fun
          | (Invalid(text): TPat.term) => is_no_token(text)
          | _ => false,
        ),
      ~f_hyp=
        ask(
          fun
          | (Invalid(text): Hyp.term) => is_no_token(text)
          | _ => false,
        ),
      ~f_mpat=
        ask(
          fun
          | (Invalid(text): MPat.term) => is_no_token(text)
          | _ => false,
        ),
      ~f_mod=
        ask(
          fun
          | (Invalid(text): Mod.term) => is_no_token(text)
          | _ => false,
        ),
      ~f_label=
        ask(
          fun
          | (Invalid(text): Label.term) => is_no_token(text)
          | _ => false,
        ),
      ~f_sig=
        ask(
          fun
          | (Invalid(text): Sig.term) => is_no_token(text)
          | _ => false,
        ),
      e,
    );
  /* The token of a hole that nobody wrote: the space where an operand is
     missing, or a mark for it */
  let is_missing = token =>
    String.equal(token, " ")
    || Token.is_implicit_hole_marker(token)
    || Token.is_concave_hole_marker(token);
  ! found^
  && !
       some_annotation(e, ~f=ann =>
         !List.is_empty(ann.incomplete)
         || Option.exists(ann.lexeme, ~f=is_missing)
       );
};

/* The same, asked of the types of a program only */
let types_are_in_place = (e: Exp.t): bool => {
  let in_place = ref(true);
  let _: Exp.t =
    Exp.map_term(
      ~f_typ=
        (_, t) => {
          if (!is_in_place(Exp.fresh(Asc(Exp.fresh(Tuple([])), t)))) {
            in_place := false;
          };
          t;
        },
      e,
    );
  in_place^;
};

/* Load text through PersistentZipper, trying the fast parser first. */
let reprint = (text: string): option(string) =>
  Typed.read(text) |> Option.map(~f=defensive_print);

/* Whether a hole's later piece prints opening with `(`. The reader takes
   that paren as an argument to the piece before it, on any line, so no
   text reads back as the hole. Evaluation makes these: it substitutes
   `(1, 2)` for `x` in a hole `w x`.
   TODO(#2856): read these back. */
let rec paren_after_hole_piece = (seg: Segment.t): bool =>
  switch (seg) {
  | [] => false
  | [Grout({ shape: Concave, _ }), ...rest] =>
    let opens_paren =
      switch (List.drop_while(rest, ~f=Piece.is_secondary)) {
      | [Tile(t), ..._] =>
        switch (Tile.label(t)) {
        | [token, ..._] => String.is_prefix(token, ~prefix="(")
        | [] => false
        }
      | []
      | [Grout(_) | Secondary(_) | Projector(_), ..._] => false
      };
    opens_paren || paren_after_hole_piece(rest);
  | [Tile(t), ...rest] =>
    List.exists(t.children, ~f=paren_after_hole_piece)
    || paren_after_hole_piece(rest)
  | [Grout(_) | Secondary(_) | Projector(_), ...rest] =>
    paren_after_hole_piece(rest)
  };

/* Whether a module has an item that is a hole without an expression in it. The
   reader splits a hole that holds items into its items, so that they still bind
   (MakeTerm.flatten_mod), and a piece of another sort left between them (the
   type `SInt` of `{ let x = 9 : w SInt }`) becomes an item of its own, as
   `Void ... ()` does in `{ type t = w Void ... () }`. Alone after a `;` its
   print reads back as an expression, so no text reads back as that item. In a
   signature it is a labeled entry (`x === = ()` in `{ a x === = () }`), whose
   `=` after a `;` is no entry's. Only these two shapes lose their sort. Nested
   modules and signatures are looked through too.
   TODO: read these back. */
let has_split_piece = (e: Exp.t): bool => {
  let found = ref(false);
  let _ =
    Exp.map_term(
      ~f_mod=
        (continue, item: Mod.t) => {
          switch (item.term) {
          | ModExp({ term: MultiHole([_, ..._] as pieces), _ })
              when
                !
                  List.exists(pieces, ~f=piece =>
                    Option.is_some(Any.is_exp(piece))
                  ) =>
            found := true
          | _ => ()
          };
          continue(item);
        },
      ~f_sig=
        (continue, item: Sig.t) => {
          switch (item.term) {
          | MultiHole([Exp({ term: Tuple([Labeled(_)]), _ })]) =>
            found := true
          | _ => ()
          };
          continue(item);
        },
      e,
    );
  found^;
};

/* === What printing promises, whatever was typed === */

/* A term, its print, what that reads as, and the two prints after it */
type prints = {
  term: Exp.t,
  first: string,
  argument_after_hole: bool,
  reread: Exp.t,
  second: string,
  third: string,
};

/* Every print can be read. */
let prints = (term: Exp.t): prints => {
  let read = text =>
    switch (Typed.read(text)) {
    | Some(term) => term
    | None => QCheck.Test.fail_reportf("A print can't be read: %s", text)
    };
  let segment = exp_to_segment(term);
  let first = print_seg(segment);
  let reread = read(first);
  let second = defensive_print(reread);
  {
    term,
    first,
    argument_after_hole: paren_after_hole_piece(segment),
    reread,
    second,
    third: defensive_print(read(second)),
  };
};

/* Menhir's lexer cuts a symbol that it doesn't know: `===` is `==` and `=`. */
let whole_symbols = text =>
  tokens_at(text)
  |> List.fold(~init=[], ~f=(tokens, (start, token)) =>
       switch (tokens) {
       | [(prev_start, prev), ...rest]
           when
             prev_start
             + String.length(prev) == start
             && Token.is_potential_operator(prev)
             && Token.is_potential_operator(prev ++ token) => [
           (prev_start, prev ++ token),
           ...rest,
         ]
       | _ => [(start, token), ...tokens]
       }
     )
  |> List.rev_map(~f=snd);

/* The lexer skips comments and whitespace. Ignore grouping and hole
   markers only as tokens, keeping everything inside a string or label. */
let ungrouped_tokens = text =>
  whole_symbols(text)
  |> List.concat_map(~f=token =>
       switch (token) {
       | "?"
       | "¿"
       | "⧖"
       | "("
       | ")"
       | "()" => []
       /* A run such as `===;` or a name containing a nonbreaking space
          is several tokens to the editor. */
       | _ =>
         Form.is_potential_token(token)
           ? [token] : Form.tokens_of_run(token)
       }
     );

/* MakeTerm.split_items gives the enclosing term the ids of the gaps
   where flatten_mod or flatten_sig split a multihole. Other gaps, even
   across lines, cannot acquire a separator. */
let item_separator = (terms: TermMap.t, p: Piece.t) =>
  switch (p) {
  | Grout({ shape: Concave, id, _ }) =>
    let semi = sort =>
      Some(
        Piece.Tile({
          id,
          sort,
          form: Compound(CellJoin),
          shards: [0],
          children: [],
        }),
      );
    switch (Id.Map.find(terms, id)) {
    | Some(Exp({ term: Module(_), _ })) => semi(Mod)
    | Some(Typ({ term: Sig(_), _ })) => semi(Sig)
    /* No other term is an item list. */
    | _ => None
    };
  | Grout(_)
  | Tile(_)
  | Secondary(_)
  | Projector(_) => None
  };

/* Completion can close a bracket and put fresh grout on the other
   side of the newline. Locate the separator beside the same whitespace
   or comment in the source. Within a line only the gap may be there. */
let recovered_items = (~include_splits, terms, completed, seg: Segment.t) => {
  let separators = ref(Id.Map.empty);
  let collect = level => {
    let pieces = Array.of_list(level);
    Array.iteri(pieces, ~f=(i, p) =>
      if (include_splits || Segment.is_item_gap(pieces, i)) {
        Option.iter(
          item_separator(terms, p),
          ~f=semi => {
            let (next, before) =
              i
              + 1 < Array.length(pieces)
              && Piece.is_secondary(pieces[i + 1])
                ? (pieces[i + 1], true)
                : i > 0 && Piece.is_secondary(pieces[i - 1])
                    ? (pieces[i - 1], false) : (p, true);
            separators :=
              Id.Map.set(
                separators^,
                ~key=Piece.id(next),
                ~data=(before, semi),
              );
          },
        );
      }
    );
    level;
  };
  ignore(Segment.map_deep(collect, completed));
  let insert = p =>
    switch (Id.Map.find(separators^, Piece.id(p))) {
    | Some((true, semi)) => [semi, p]
    | Some((false, semi)) => [p, semi]
    | None => [p]
    };
  Id.Map.is_empty(separators^)
    ? seg : Segment.map_deep(List.concat_map(~f=insert), seg);
};

let unquote_label = Token.strip_quotes(~quote=Token.label_delim);

/* Count a separator by the characters before it, an empty label as one, so
   that a separator cannot cross it. A semicolon inside a quoted label or
   string belongs to the token, never to the item list. */
let words_and_separators = text => {
  let (_, words, semis) =
    List.fold(
      ungrouped_tokens(text),
      ~init=(0, [], []),
      ~f=((at, words, semis), token) =>
      switch (token) {
      | ";" => (at, words, [at, ...semis])
      | _ =>
        let word = unquote_label(token);
        (at + Int.max(1, String.length(word)), [word, ...words], semis);
      }
    );
  (List.rev(words), semis);
};

/* Every written separator stays in place, even when several are adjacent. */
let rec contains_separators = (all, required) =>
  switch (all, required) {
  | (_, []) => true
  | ([], [_, ..._]) => false
  | ([x, ...xs], [y, ...ys]) =>
    contains_separators(xs, x == y ? ys : required)
  };

let same_characters = (a, b) =>
  String.equal(String.concat(a), String.concat(b));

/* Segment.map_deep stops at a projector. Expose its contents as the
   printer does so the gaps inside a fold count too. */
let unfold =
  ZipperBase.MapPiece.of_segment(
    fun
    | Projector(pr) => Triggers.projector_to_invoke(pr)
    | p => [p],
  );

/* An added separator must stand between recovered items of the source. */
let only_recovered = (typed, words, printed) =>
  Option.exists(
    Typed.parse(typed),
    ~f=((parsed, snapshot)) => {
      let expanded =
        recovered_items(
          ~include_splits=true,
          parsed.terms,
          unfold(snapshot.completed),
          unfold(snapshot.source),
        );
      let (source, allowed) = words_and_separators(print_seg(expanded));
      same_characters(words, source) && contains_separators(allowed, printed);
    },
  );

let keeps = (~same, typed, print) => {
  let (words, written) = words_and_separators(typed);
  let (back, printed) = words_and_separators(print);
  same(words, back)
  && (
    List.equal(Int.equal, written, printed)
    || contains_separators(printed, written)
    && only_recovered(typed, words, printed)
  );
};

/* The print keeps the characters in order and adds only recovered separators. */
let keeps_the_text = keeps(~same=same_characters);

/* A term with each multihole replaced by its tokens, for comparing terms
   up to how a hole reads back: MakeTerm sorts and groups a hole's pieces
   by the forms beside them (`^w^:Void x` reads `x` as a type, `"s":Nat w`
   reads the `:` as an operator in a type hole), so the same tokens can
   group differently inside a hole without anything outside it changing.
   The tokens are compared, parens, spacing and the holes between them
   aside (grout prints as `?`, and where it falls is the grouping too).
   An item of a module or a signature that is a multihole compares the
   same way: the items a hole is split into (MakeTerm.flatten_mod,
   flatten_sig) are holes of one piece, which read back as the piece
   (`{ let w x }` in a signature is `let w` and a hole holding the pattern
   `x`; its print `{ let w; x }` reads `x` as an item no form reads, and a
   hole holding only a `?` as an empty item). An item that is a token no
   form reads, or empty, is compared as it is. */
let holes_as_text = (e: Exp.t): Exp.t => {
  let text = (hole: Any.t) =>
    print_seg(
      ExpToSegment.any_to_segment(~settings=exp_to_segment_settings, hole),
    )
    |> ungrouped_tokens
    |> String.concat(~sep=" ");
  /* An item's hole may get parentheses (`{ x y }` prints as `{ (x y) }`). */
  let rec is_hole = (e: Exp.t): bool =>
    switch (e.term) {
    | MultiHole(_) => true
    | Parens(e) => is_hole(e)
    | _ => false
    };
  let item_as_text = (m: Mod.t): Mod.t =>
    switch (text(Mod(m))) {
    | "" => Mod.fresh(EmptyHole)
    | tokens => Mod.fresh(Invalid(tokens))
    };
  /* Replace only holes. For every other form, continue rebuilds the form
     from its children so that holes deeper inside it are checked too. */
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | MultiHole(_) => Exp.fresh(Invalid(text(Exp(e))))
        | _ => continue(e)
        },
    ~f_pat=
      (continue, p) =>
        switch (p.term) {
        | MultiHole(_) => Pat.fresh(Invalid(text(Pat(p))))
        | _ => continue(p)
        },
    ~f_typ=
      (continue, t) =>
        switch (t.term) {
        | Unknown(Hole(MultiHole(_))) =>
          Typ.fresh(Unknown(Hole(Invalid(text(Typ(t))))))
        | _ => continue(t)
        },
    ~f_tpat=
      (continue, tp) =>
        switch (tp.term) {
        | MultiHole(_) => TPat.fresh(Invalid(text(TPat(tp))))
        | _ => continue(tp)
        },
    ~f_hyp=
      (continue, h) =>
        switch (h.term) {
        | MultiHole(_) => Hyp.fresh(Invalid(text(Hyp(h))))
        | _ => continue(h)
        },
    ~f_mpat=
      (continue, mp) =>
        switch (mp.term) {
        | MultiHole(_) => MPat.fresh(Invalid(text(MPat(mp))))
        | _ => continue(mp)
        },
    ~f_mod=
      (continue, m) =>
        switch (m.term) {
        | MultiHole(_) => item_as_text(m)
        | ModExp(e) when is_hole(e) => item_as_text(m)
        | _ => continue(m)
        },
    ~f_sig=
      (continue, s) =>
        switch (s.term) {
        | MultiHole(_) =>
          switch (text(Sig(s))) {
          | "" => Sig.fresh(EmptyHole)
          | tokens => Sig.fresh(Invalid(tokens))
          }
        | _ => continue(s)
        },
    e,
  );
};

/* Whether two terms are the same reading, a hole compared as its text, at
   whatever sort its pieces are read. */
let same_reading = (a: Exp.t, b: Exp.t): bool =>
  Printed.equal.exp(holes_as_text(a), holes_as_text(b));

/* The print reads as the term that was printed. */
let same_term = ({ term, reread, _ }: prints): bool =>
  same_reading(term, reread);

/* Printing what a print reads as gives that print again. */
let same_print = ({ first, second, _ }: prints): bool =>
  String.equal(first, second);

/* From the second print on, nothing changes. */
let holds_still = ({ second, third, _ }: prints): bool =>
  String.equal(second, third);

/* A finished program is printed as a text that reads as the same term and
   prints as itself. Of the two kinds of hole above, one is another term when
   read, and one changes until the second print. An unfinished program (with a
   delimiter missing) is completed by where its lines break, and this print is
   on one line: of it only the text is compared here (see also
   same_term_over_lines and holds_still). */
let check_prints = (~typed: option(string)=?, p: prints): bool => {
  let promised = (what, holds) =>
    holds
    || QCheck.Test.fail_reportf(
         "Not so: %s.\nTyped:   %s\nPrinted: %s\nAgain:   %s\nAgain:   %s",
         what,
         Option.value(typed, ~default="(a term)"),
         p.first,
         p.second,
         p.third,
       );
  let { term, argument_after_hole: argument, _ } = p;
  promised(
    "the print keeps the text",
    Option.for_all(typed, ~f=typed => keeps_the_text(typed, p.first)),
  )
  && (
    is_incomplete(term)
    || promised(
         "the print reads as the same term",
         argument || has_split_piece(term) || same_term(p),
       )
    && promised("the print prints as itself", argument || same_print(p))
    && promised("the second print holds still", holds_still(p))
  );
};

let print_reads_back = (~typed=?, term: Exp.t): bool =>
  check_prints(~typed?, prints(term));

/* An unfinished program printed over several lines reads as the same term. */
let same_term_over_lines = (term: Exp.t): bool => {
  let print =
    ExpToSegment.exp_to_segment(
      ~settings=ExpToSegment.Settings.editable(~inline=false),
      term,
    )
    |> print_seg;
  Option.exists(Typed.read(print), ~f=reread => same_reading(term, reread));
};

/* WHAT A DISPLAY SHOWS (the properties are stated in Test_ShownReadsBack) */

/* Some spellings stand for two terms, which only statics tells apart, or only
   evaluation makes one of them. Each is taken as the reader takes it:
   - a minus before a float is read as that of the integers,
   - a capital name is read as a constructor,
   - the literal -1, which evaluation makes, is the negation of 1. */
let as_read =
  Exp.map_term(
    ~f_exp=
      (continue, e) => {
        let negated = (a: Atom.t) => {
          ...e,
          term: (UnOp(Int(Minus), Exp.fresh(Atom(a))): Exp.term),
        };
        switch (e.term) {
        | UnOp(Float(Minus), x) =>
          continue({
            ...e,
            term: UnOp(Int(Minus), x),
          })
        | Var(name) when Token.is_ctr(name) => {
            ...e,
            term: Constructor(name, None),
          }
        | Atom(Int(n)) when Bigint.(n < zero) =>
          negated(Int(Bigint.neg(n)))
        | Atom(SInt(n)) when n < 0 => negated(SInt(- n))
        | Atom(Float(x)) when Float.ieee_negative(x) && !Float.is_nan(x) =>
          negated(Float(Float.neg(x)))
        /* Other forms must survive the round trip. */
        | _ => continue(e)
        };
      },
    _,
  );

/* Elaboration has made each module definition a let. The reader knows
   module names as such only at the binder. Use the conversion statics uses
   there, keeping both the name and any type it has. */
let module_bindings =
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | ModuleExp(mp, def, body) =>
          continue({
            ...e,
            term: Let(MPat.to_pat(mp), def, body),
          })
        /* No other form defines a module for a body. */
        | _ => continue(e)
        },
    _,
  );

/* A derivation with `!A` and `|- A` written out, as `A ==> Falsity` and
   `[] |- A`: in a short form it does not show how much of the text it takes. */
let without_short_forms =
  Drv.Any.map_term(
    ~f_exp=
      (continue, e: Drv.Exp.t) =>
        switch (e.term) {
        | Falsity => {
            ...e,
            term: Var("Falsity"),
          }
        | Ctx([]) => {
            ...e,
            term: Var(Token.empty_list),
          }
        /* No other form is left out of a print. */
        | _ => continue(e)
        },
    _,
  );

/* TODO: a quotation in which evaluation has put another prints without the
   parentheses that it needs (see "A quotation put in another loses its
   grouping"). With each quotation as its words in their order, two terms differ
   in nothing else. */
let quotations_as_text =
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | DrvQuote(d, sort) => {
            ...e,
            term:
              Invalid(
                defensive_print({
                  ...e,
                  term: DrvQuote(without_short_forms(d), sort),
                }),
              ),
          }
        /* No other form holds a derivation term. */
        | _ => continue(e)
        },
    _,
  );

/* In a program with a type error statics puts holes of its own into types, which
   print as `?` or as the name that they are for. With each type as its text,
   two terms differ in nothing else. */
let types_as_text = {
  let f_typ = (_, t: Typ.t) => {
    ...t,
    term: (
      Unknown(
        Hole(
          Invalid(
            ExpToSegment.any_to_segment(
              ~settings=exp_to_segment_settings,
              Typ(t),
            )
            |> print_seg,
          ),
        ),
      ): Typ.term
    ),
  };
  Exp.map_term(~f_typ, _);
};

let without_projectors = {
  let rec f_exp = (continue: Exp.t => Exp.t, e: Exp.t): Exp.t =>
    switch (e.term) {
    | Projector(_, x) => f_exp(continue, x)
    /* No other form folds what is in it. */
    | _ => continue(e)
    };
  Exp.map_term(~f_exp, _);
};

/* The text of a display. One that folds bodies would fold a body again that is
   folded already, so it gets the program without its folds. */
let shown_text = (display: ExpToSegment.Settings.t, program: Exp.t): string => {
  let folds =
    display.fold_case_clauses || Poly.equal(display.fold_fn_bodies, `Fold);
  ExpToSegment.exp_to_segment(
    ~settings=display,
    folds ? without_projectors(program) : program,
  )
  |> (seg => display.inline ? seg : PrettySegment.prettify(seg))
  |> print_seg;
};

/* The program without what the display hides, as the printer has it */
let shown_program = (display, program: Exp.t): Exp.t =>
  ExpToSegment.displayed(~settings=display, Exp(program))
  |> Any.is_exp
  |> Option.value_exn;

type reader = {
  name: string,
  read: string => option(Exp.t),
  /* Menhir's bare AST forgets spellings such as the leading `+` of a sum, so
     only its term is compared. */
  keeps_spelling: bool,
};
let readers = [
  {
    name: "editor",
    /* As typed, or as pasted: typing takes the square of the length. */
    read: text =>
      String.length(text) > 1500
        ? Typed.read(text) : Test_MenhirFuzz.make_term_parse(text),
    keeps_spelling: true,
  },
  {
    name: "FastParse",
    /* Programs can include folded values. Use the same projector reader
       as PersistentZipper.parse_text. */
    read: text =>
      FastParse.of_text(
        ~materialize=Triggers.invoked_projector,
        ~root=Exp,
        text,
      )
      |> Option.map(~f=seg => MakeTerm.go(seg).term),
    keeps_spelling: true,
  },
  {
    name: "Menhir",
    read: Test_MenhirFuzz.menhir_parse,
    keeps_spelling: false,
  },
];

/* Only the editor has to read a quotation, or a program with a type error, in
   which there can be tokens that no form has. */
let may_decline = (~well_typed, reader, program) =>
  !String.equal(reader.name, "editor")
  && (!well_typed || Programs.has_quotation(program));

/* Typed key by key this is not folded (see "a folded () is no fold when it is
   typed"), so only the other readers are asked about a text with it. */
let folded_unit = "^^fold(())";

/* What a display shows of a program is read, by every reader, as the program
   without what the display hides, and that prints the same again. */
let reads_back =
    (
      ~on_read_by_all=ignore,
      ~on_regrouped_quotation=ignore,
      ~on_type_as_text=ignore,
      ~on_folded_unit=ignore,
      ~well_typed=true,
      display,
      program,
    ) => {
  let text = shown_text(display, program);
  let expected = as_read(shown_program(display, program));
  let is_expected = read => {
    let same_but_for = (as_text, excused) =>
      Printed.equal.exp(as_text(expected), as_text(read))
      && {
        excused();
        true;
      };
    Printed.equal.exp(expected, read)
    || Programs.has_quotation(expected)
    && same_but_for(quotations_as_text, on_regrouped_quotation)
    || !well_typed
    && same_but_for(types_as_text, on_type_as_text);
  };
  let prints_the_same = read =>
    String.equal(shown_text(display, read), text);
  let fail = (reader, what) =>
    QCheck.Test.fail_reportf("%s %s:\n%s", reader.name, what, text);
  let has_read = reader =>
    switch (reader.read(text)) {
    | None =>
      may_decline(~well_typed, reader, expected)
        ? false : fail(reader, "does not read what is shown")
    | Some(read) =>
      if (!is_expected(module_bindings(read))) {
        fail(reader, "reads another program in what is shown");
      };
      if (reader.keeps_spelling && !prints_the_same(read)) {
        fail(
          reader,
          "reads what then prints as " ++ shown_text(display, read),
        );
      };
      true;
    };
  if (String.is_substring(text, ~substring=folded_unit)) {
    on_folded_unit();
    List.filter(readers, ~f=reader => !String.equal(reader.name, "editor"))
    |> List.iter(~f=reader => ignore(has_read(reader)));
  } else if (List.for_all(List.map(readers, ~f=has_read), ~f=Fn.id)) {
    on_read_by_all();
  };
  true;
};

/* The program without what the switches of a display are for:
   - casts: every ascription, and the argument type that a function records,
   - fixpoints: one around a definition that binds the same names,
   - filters: `pause`, `hide` and so on,
   - quantifiers: what implicit quantification adds.
   Hidden in any display is a constructor's cast to its own type. This is
   written apart from ExpToSegment.displayed, which it judges. */
let without_hidden = (display: ExpToSegment.Settings.t, program: Exp.t): Exp.t => {
  /* Two patterns that differ only in their types bind the same. */
  let without_types =
    Pat.map_term(~f_pat=(continue, p: Pat.t) =>
      switch (p.term) {
      | Asc(x, _) => continue(x)
      | _ => continue(p)
      }
    );
  let f_exp = (continue, e: Exp.t) => {
    let e: Exp.t = continue(e);
    switch (e.term) {
    | Asc(x, _) when !display.show_ascriptions => x
    | Asc(x, t) when Ascriptions.says_nothing_new(x, t) => x
    | Fun(p, body, Some(_), name) when !display.show_ascriptions => {
        ...e,
        term: Fun(p, body, None, name),
      }
    | Let(p, { term: FixF(bound, def, _), _ }, body)
        when
          display.hide_fixpoints
          && Printed.equal.pat(without_types(p), without_types(bound)) => {
        ...e,
        term: Let(p, def, body),
      }
    | Filter(Filter(_), x) when !display.show_filters => x
    /* -. x can be shown as -0.0 -. x, the same number. */
    | BinOp(
        Float(Minus),
        { term: UnOp(Int(Minus), { term: Atom(Float(0.0)), _ }), _ },
        x,
      ) => {
        ...e,
        term: UnOp(Int(Minus), x),
      }
    /* No switch is for any other form. */
    | _ => e
    };
  };
  let f_pat = (continue, p: Pat.t) => {
    let p: Pat.t = continue(p);
    switch (p.term) {
    | Asc(x, _) when !display.show_ascriptions => x
    /* as in an expression */
    | _ => p
    };
  };
  (
    display.show_implicit_quantifiers
      ? program : ImplicitQuantification.strip_exp(program)
  )
  |> (e => Any.written_apart(Exp(e)))
  |> Any.is_exp
  |> Option.value_exn
  |> Exp.map_term(~f_exp, ~f_pat)
  |> as_read;
};

/* A display hides of a program only what its switches say. */
let hides_only_what_is_switched_off = (display, program) => {
  let display = {
    ...display,
    ExpToSegment.Settings.cut_types: false,
  };
  let shown = shown_program(display, program);
  Printed.equal.exp(
    without_hidden(display, program),
    without_hidden(display, shown),
  )
  || QCheck.Test.fail_reportf(
       "More than the switches say is hidden in:\n%s\nof:\n%s",
       defensive_print(shown),
       defensive_print(program),
     );
};
