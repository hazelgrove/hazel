/* Helpers for the read-back tests: printing Defensively, reading text as
   the editor and the CLI do, and print_reads_back, which checks that a print
   reads back as the term printed. */

open Alcotest;
open Haz3lcore;
open Language;
open EditingPrelude;

let exp_to_segment_settings = ExpToSegment.Settings.editable(~inline=true);

let exp_to_segment =
  ExpToSegment.exp_to_segment(
    ~ctx=ExpToSegment.in_scope_everywhere,
    ~settings=exp_to_segment_settings,
  );

let defensive_print = (exp: Exp.t): string =>
  print_seg(exp_to_segment(exp));

/* Type the text through the editor, one character at a time. */
let defensive_reprint = (text: string): option(string) =>
  Parser.to_segment(text, ~root=Exp)
  |> Option.map(~f=seg => defensive_print(AtOnce.written(seg)));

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
    Option.map(parse(text), ~f=((_, snapshot)) =>
      AtOnce.written(snapshot.source)
    );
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

/* Whether a tile in the term is missing a shard. A missing separator
   between items is a gap, not an unfinished tile: still check every
   promise for those programs. */
let is_incomplete =
  some_annotation(~f=ann =>
    List.exists(ann.incomplete, ~f=((id, mask)) =>
      Id.equal(id, IdTagged.IdTag.rep_id(ann))
      || !List.is_empty(mask.present)
    )
  );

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
        Grammar.map_written(
          ask(
            fun
            | (Unknown(Hole(Invalid(text))): Typ.term) => is_no_token(text)
            | _ => false,
          ),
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
          /* The AST generator can attach a parameter to an ascribed
             binder. In M:A(x) or M:A@<a> it belongs to the type. */
          | Arguments({ term: Asc(_), _ }, _)
          | TypeParams({ term: Asc(_), _ }, _) => true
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
  tokens_with_projections(text)
  |> List.fold(~init=[], ~f=(tokens, ((start, token), projects)) =>
       switch (tokens) {
       /* In M@<T>.x the lexer gives the grammar one token for the closing
          bracket and projection dot. Only there do the two words survive. */
       | _ when projects && String.equal(token, ">.") => [
           (start + 1, "."),
           (start, ">"),
           ...tokens,
         ]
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
    | Some(Typ(t)) when Typ.written_sig(t) => semi(Sig)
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

/* Ignore word boundaries except at empty labels. Keep each empty label
   as its own group, even when two are adjacent. */
let same_characters = (a, b) => {
  let runs = words =>
    words
    |> List.group(~break=(x, y) =>
         String.is_empty(x) || String.is_empty(y)
       )
    |> List.map(~f=words => String.concat(words));
  List.equal(String.equal, runs(a), runs(b));
};

/* An added separator must stand between recovered items of the source. */
let only_recovered = (typed, words, printed) =>
  Option.exists(
    Typed.parse(typed),
    ~f=((parsed, snapshot)) => {
      /* Expand both segments so gaps inside a fold count too. */
      let expanded =
        recovered_items(
          ~include_splits=true,
          parsed.terms,
          Printer.invocations(snapshot.completed),
          Printer.invocations(snapshot.source),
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
      ExpToSegment.any_to_segment(
        ~ctx=ExpToSegment.in_scope_everywhere,
        ~settings=exp_to_segment_settings,
        hole,
      ),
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
        switch (Typ.written_term(t)) {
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

/* Whether two terms agree under Printed.equal everywhere outside the subtrees
   that the caller's predicates excuse. Excused subtrees are replaced with a
   unique sentinel before normalization so only those subtrees may differ;
   everything around and beside them is compared in full. */
let same_outside_excused =
    (
      ~normalize=Fn.id,
      ~excused_exp=_ => false,
      ~excused_pat=_ => false,
      ~excused_typ=_ => false,
      ~excused_tpat=_ => false,
      ~excused_mpat=_ => false,
      ~excused_mod=_ => false,
      ~excused_sig=_ => false,
      a: Exp.t,
      b: Exp.t,
    )
    : bool => {
  let sentinel = "__hazel_excused__";
  let mark =
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          excused_exp(e) ? Exp.fresh(Invalid(sentinel)) : continue(e),
      ~f_pat=
        (continue, p) =>
          excused_pat(p) ? Pat.fresh(Invalid(sentinel)) : continue(p),
      ~f_typ=
        (continue, t) =>
          excused_typ(t)
            ? Typ.fresh(Unknown(Hole(Invalid(sentinel)))) : continue(t),
      ~f_tpat=
        (continue, tp) =>
          excused_tpat(tp) ? TPat.fresh(Invalid(sentinel)) : continue(tp),
      ~f_mpat=
        (continue, mp) =>
          excused_mpat(mp) ? MPat.fresh(Invalid(sentinel)) : continue(mp),
      ~f_mod=
        (continue, m) =>
          excused_mod(m) ? Mod.fresh(Invalid(sentinel)) : continue(m),
      ~f_sig=
        (continue, s) =>
          excused_sig(s) ? Sig.fresh(Invalid(sentinel)) : continue(s),
    );
  let to_sexp = (~mark_it, e: Exp.t) => {
    let any = Any.written_apart(Exp(e));
    let e' =
      switch (any) {
      | Exp(e') => e'
      /* Any.written_apart preserves the Exp sort. */
      | _ => e
      };
    let e' = normalize(mark_it ? mark(e') : e');
    Grammar.sexp_of_any_t(
      Tuple2.sexp_of_t(Option.sexp_of_t(String.sexp_of_t), Bool.sexp_of_t),
      Grammar.map_any_annotation(
        Printed.annotation_key,
        Printed.form(Exp(e')),
      ),
    );
  };
  let is_sentinel = (s: Sexp.t) =>
    switch (s) {
    | List([List([Atom("term"), List([Atom("Invalid"), Atom(tok)])]), _])
        when String.equal(tok, sentinel) =>
      true
    | List([
        List([
          Atom("term"),
          List([
            Atom("Unknown"),
            List([Atom("Hole"), List([Atom("Invalid"), Atom(tok)])]),
          ]),
        ]),
        _,
      ])
        when String.equal(tok, sentinel) =>
      true
    | _ => false
    };
  let rec match_sexp = (sa: Sexp.t, sb: Sexp.t): bool =>
    if (is_sentinel(sa)) {
      true;
    } else {
      switch (sa, sb) {
      | (Atom(x), Atom(y)) => String.equal(x, y)
      | (List(xs), List(ys)) =>
        List.length(xs) == List.length(ys)
        && List.for_all2_exn(xs, ys, ~f=match_sexp)
      | (Atom(_), List(_))
      | (List(_), Atom(_)) => false
      };
    };
  match_sexp(to_sexp(~mark_it=true, a), to_sexp(~mark_it=false, b));
};

/* Whether a single hole prints with a `(` immediately after a concave grout,
   which reads back as a call instead of a hole. */
let hole_has_paren_after_piece = (any: Any.t): bool =>
  paren_after_hole_piece(
    ExpToSegment.any_to_segment(
      ~ctx=ExpToSegment.in_scope_everywhere,
      ~settings=exp_to_segment_settings,
      any,
    ),
  );

/* Compare two terms everywhere outside any multihole whose print puts `(`
   after a concave grout. */
let same_outside_argument_holes = (a: Exp.t, b: Exp.t): bool =>
  same_outside_excused(
    ~normalize=holes_as_text,
    ~excused_exp=
      (e: Exp.t) =>
        switch (e.term) {
        | MultiHole(_) => hole_has_paren_after_piece(Exp(e))
        | _ => false
        },
    ~excused_pat=
      (p: Pat.t) =>
        switch (p.term) {
        | MultiHole(_) => hole_has_paren_after_piece(Pat(p))
        | _ => false
        },
    ~excused_typ=
      (t: Typ.t) =>
        switch (Typ.written_term(t)) {
        | Unknown(Hole(MultiHole(_))) => hole_has_paren_after_piece(Typ(t))
        | _ => false
        },
    ~excused_tpat=
      (tp: TPat.t) =>
        switch (tp.term) {
        | MultiHole(_) => hole_has_paren_after_piece(TPat(tp))
        | _ => false
        },
    ~excused_mpat=
      (mp: MPat.t) =>
        switch (mp.term) {
        | MultiHole(_) => hole_has_paren_after_piece(MPat(mp))
        | _ => false
        },
    ~excused_mod=
      (m: Mod.t) =>
        switch (m.term) {
        | MultiHole(_) => hole_has_paren_after_piece(Mod(m))
        | _ => false
        },
    ~excused_sig=
      (s: Sig.t) =>
        switch (s.term) {
        | MultiHole(_) => hole_has_paren_after_piece(Sig(s))
        | _ => false
        },
    a,
    b,
  );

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
   read (only that hole is excused; everything outside it is still compared),
   and one changes until the second print. An unfinished program (with a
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
         argument
           ? same_outside_argument_holes(term, p.reread) : same_term(p),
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
      ~ctx=ExpToSegment.in_scope_everywhere,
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
   - an evaluated module member reads as a binding of that name
     (a capital name via module_bindings),
   - the literal -1, which evaluation makes, is the negation of 1. */
let as_read =
  /* Only statics closes a signature. The reader sees the sibling
     paths and the exact hole token and pieces. The inputs a filling
     could mention are computed when the signature closes again. */
  Exp.map_term(
    ~f_sig=
      (continue, item) =>
        switch (item.term) {
        | SigHole(pieces, _) =>
          continue({
            ...item,
            term: Sig.hole(pieces),
          })
        | _ => continue(item)
        },
    ~f_mod=
      (continue, item) =>
        switch (item.term) {
        | ModVal(x, def) =>
          continue({
            ...item,
            term: ModLet(Pat.fresh(Var(x)), def),
          })
        /* Items yet to run still have their binders. */
        | _ => continue(item)
        },
    ~f_typ=
      (continue, t) =>
        switch (Typ.written_term(t)) {
        | Sig(Closed(items)) =>
          continue(Typ.with_term(t, Sig(Open(ClosedSig.items(items)))))
        | TypeMember(r) => Typ.member_as_written(r)
        /* All other types retain their written form. */
        | _ => continue(t)
        },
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
    ~f_mod=
      (continue, item) =>
        switch (item.term) {
        | ModuleMod(mp, def) =>
          continue({
            ...item,
            term: ModLet(MPat.to_pat(mp), def),
          })
        /* Other items keep their form through elaboration. */
        | _ => continue(item)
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

/* Some derivation forms still lose grouping when evaluation puts one
   quotation inside another. Compare their printed words, including the
   parentheses the printer restores around binary expressions. */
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
  let f_typ = (_, t: Typ.t) =>
    Typ.with_term(
      t,
      Unknown(
        Hole(
          Invalid(
            ExpToSegment.any_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings=exp_to_segment_settings,
              Typ(t),
            )
            |> print_seg,
          ),
        ),
      ): Typ.term,
    );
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
let text_in = (ctx, display: ExpToSegment.Settings.t, program: Exp.t): string => {
  let folds =
    display.fold_case_clauses || Poly.equal(display.fold_fn_bodies, `Fold);
  ExpToSegment.exp_to_segment(
    ~ctx,
    /* This text spells each operand hole as `?`. Tell layout before it
       decides which tokens need separating. With an invisible hole the
       space in `[ ]` is significant, whereas `[?]` needs none. */
    ~settings={
      ...display,
      hole_tiles: true,
    },
    folds ? without_projectors(program) : program,
  )
  |> (seg => display.inline ? seg : PrettySegment.prettify(seg))
  |> print_seg;
};

let shown_text = text_in(ExpToSegment.in_scope_everywhere);

/* The program without what the display hides, as the printer has it */
let shown_program = (~ctx=?, display, program: Exp.t): Exp.t =>
  ExpToSegment.displayed(~ctx?, ~settings=display, Exp(program))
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

/* What a display shows of a program is read, by every reader, as the program
   without what the display hides, and that prints the same again. */
let reads_back =
    (
      ~ctx=ExpToSegment.in_scope_everywhere,
      ~print=text_in(ctx),
      ~on_read_by_all=ignore,
      ~on_regrouped_quotation=ignore,
      ~on_type_as_text=ignore,
      ~well_typed=true,
      display,
      program,
    ) => {
  let text = print(display, program);
  let expected = as_read(shown_program(~ctx, display, program));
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
  let prints_the_same = read => String.equal(print(display, read), text);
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
        fail(reader, "reads what then prints as " ++ print(display, read));
      };
      true;
    };
  let results = List.map(readers, ~f=has_read);
  if (!List.exists(results, ~f=Fn.id)) {
    QCheck.Test.fail_reportf("no reader checked what is shown:\n%s", text);
  };
  if (List.for_all(results, ~f=Fn.id)) {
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
let without_hidden =
    (~shown, display: ExpToSegment.Settings.t, program: Exp.t): Exp.t => {
  /* Two patterns that differ only in their types bind the same. */
  let without_types =
    Pat.map_term(~f_pat=(continue, p: Pat.t) =>
      switch (p.term) {
      | Asc(x, _) => continue(x)
      | _ => continue(p)
      }
    );
  /* Elaboration can insert the same fixpoint at a module item as at
     a let. Substitution can also rename the binder of that item. */
  let hides_fix = (p, bound) =>
    display.hide_fixpoints
    && Printed.equal.pat(without_types(p), without_types(bound));
  let f_mod = (continue, item: Mod.t) => {
    let item: Mod.t = continue(item);
    switch (item.term) {
    | ModLet(p, { term: FixF(bound, def, _), _ })
    | ModRenamed(_, p, { term: FixF(bound, def, _), _ })
        when hides_fix(p, bound) =>
      Mod.with_def(item, def)
    | _ => item
    };
  };
  let definition = (continue, e: Exp.t): Exp.t => {
    let e: Exp.t = continue(e);
    switch (e.term) {
    | Let(p, { term: FixF(bound, def, _), _ }, body)
        when hides_fix(p, bound) => {
        ...e,
        term: Let(p, def, body),
      }
    | _ => e
    };
  };
  let f_exp = (continue, e: Exp.t) => {
    let e: Exp.t = continue(e);
    switch (e.term) {
    | Asc(x, _) when !display.show_ascriptions => x
    | Asc(x, t) when Ascriptions.says_nothing_new(x, t) => x
    | Fun(p, body, Some(_), name) when !display.show_ascriptions => {
        ...e,
        term: Fun(p, body, None, name),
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
  /* Decide which implicit binders are needed once, in their original
     scope. The display has made that choice already. After it hides an
     outer binder a second pass could hide the inner one it protected. */
  let quantifiers = e =>
    shown
      ? e
      : ImplicitQuantification.as_written(
          ~ctx=ExpToSegment.in_scope_everywhere,
          ~show_ascriptions=display.show_ascriptions,
          ~show_implicit_quantifiers=display.show_implicit_quantifiers,
          Exp(e),
        )
        |> Any.is_exp
        |> Option.value_exn;
  program
  |> Exp.map_term(~f_exp=definition, ~f_mod)
  |> quantifiers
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
  /* Judge what the cast adds while the constructor and the cast
     still carry their full types. Giving just the latter its name
     (e.g. Option) can make the same type look different. Count only
     the type arguments of the constructor that will be visible. */
  let visible = x =>
    display.show_implicit_quantifiers
      ? x : ImplicitQuantification.strip_exp_head(x);
  let f_exp = (continue, e: Exp.t) =>
    switch (e.term) {
    | Asc(x, t) when Ascriptions.says_nothing_new(visible(x), t) =>
      continue(x)
    | _ => continue(e)
    };
  /* Even a hidden binder can name part of a shown type argument. */
  let named =
    program
    |> Exp.map_term(~f_exp)
    |> Naming.exp(ExpToSegment.in_scope_everywhere);
  Printed.equal.exp(
    without_hidden(~shown=false, display, named),
    without_hidden(~shown=true, display, shown),
  )
  || QCheck.Test.fail_reportf(
       "More than the switches say is hidden in:\n%s\nof:\n%s",
       defensive_print(shown),
       defensive_print(program),
     );
};
