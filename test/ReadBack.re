/* What the read-back tests share: printing Defensively, reading text as the
   editor and the CLI do, and checking that a print reads back as the term it
   was printed from (print_reads_back), with the kinds of input it only
   checks for crashes so far. Used by Test_ReadBack, Test_Evaluator_ReadBack,
   Test_MakeTerm and Test_ExpToSegment; no suites of its own. */

open Alcotest;
open Haz3lcore;
open Language;
open Base;
open EditingPrelude;

let exp_to_segment_settings: ExpToSegment.Settings.t = {
  secondary: AutoFormat,
  parenthesization: Defensive,
  label_format: QuoteWhenNecessary,
  inline: true,
  fold_case_clauses: false,
  fold_fn_bodies: `NoFold,
  hide_fixpoints: false,
  show_ascriptions: true,
  show_filters: true,
  show_unknown_as_hole: true,
  use_literal_lexemes: true,
  hole_tiles: false,
  project_tables: false,
};

let exp_to_segment =
  ExpToSegment.exp_to_segment(~settings=exp_to_segment_settings);

/* Defensive printing reaches a fixpoint: reparsing what it prints gives a
   term that prints the same, so the parens it adds don't pile up. */
let defensive_print = (exp: Exp.t): string =>
  print_seg(exp_to_segment(exp));

let defensive_reprint = (text: string): option(string) =>
  Parser.to_term(text, ~root=Exp) |> Option.map(~f=defensive_print);

let defensive_print_stable_test = (name: string, text: string) =>
  test_case(name, `Quick, () =>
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

/* Invalid forms as they arise. A user types them: a generated program,
   printed with line breaks, with the edits a person makes in the middle of
   typing (a delimiter not typed yet, a stray name or literal, an operator
   the grammar doesn't know, an extra operand, an unbalanced paren), read
   back as the editor and the CLI read text. Evaluation makes more from
   those: values put in for their free variables and holes, stepped a few
   times. */
module Typed = {
  let delimiters = [
    ")",
    "]",
    "}",
    "in",
    "then",
    "else",
    "=",
    "->",
    "=>",
    "end",
  ];
  let strays = ["zz", "7", {|"s"|}, "true"];

  let read = (text: string): option(Exp.t) =>
    PersistentZipper.parse_text(~source="property", ~root=Exp, text)
    |> Option.map(~f=z => MakeTerm.from_zip_for_sem(z, ~root=Exp).term);

  /* The program as typed: laid out the way `hazel format` lays it out, or
     with line breaks at some spaces, then edited one to three times. */
  let text = (seed: int, exp: Exp.t): string => {
    let st = Stdlib.Random.State.make([|seed|]);
    let int = n => Stdlib.Random.State.int(st, max(n, 1));
    let printed =
      int(2) == 0
        ? Printer.of_segment(
            ~holes="?",
            PrettySegment.prettify(
              ~width=20 + int(60),
              exp_to_segment(exp),
            ),
          )
        : defensive_print(exp);
    switch (FastParse.lex_with_gaps(printed)) {
    | None => printed
    | Some((tokens, trailing)) =>
      let tokens =
        List.map(tokens, ~f=(t: FastParse.tok) =>
          String.equal(t.gap, " ") && int(4) == 0
            ? {
              ...t,
              gap: "\n",
            }
            : t
        );
      let token = (text): FastParse.tok => {
        gap: " ",
        text,
      };
      let insert_at = (i, tok, tokens) =>
        List.take(tokens, i) @ [tok] @ List.drop(tokens, i);
      let edit = (tokens: list(FastParse.tok)) => {
        let n = List.length(tokens);
        switch (int(5)) {
        | 0 =>
          let at =
            List.filter_mapi(tokens, ~f=(i, t) =>
              List.mem(delimiters, t.text, ~equal=String.equal)
                ? Some(i) : None
            );
          switch (at) {
          | [] => tokens
          | _ =>
            let i = List.nth_exn(at, int(List.length(at)));
            List.filteri(tokens, ~f=(j, _) => j != i);
          };
        | 1 =>
          insert_at(
            int(n + 1),
            token(List.nth_exn(strays, int(List.length(strays)))),
            tokens,
          )
        | 2 => insert_at(int(n + 1), token("!!!"), tokens)
        | 3 => insert_at(int(n) + 1, token("w"), tokens)
        | _ =>
          insert_at(int(n + 1), token(int(2) == 0 ? "(" : ")"), tokens)
        };
      };
      let rec edits = (k, tokens) =>
        k == 0 ? tokens : edits(k - 1, edit(tokens));
      String.concat(
        List.map(edits(1 + int(3), tokens), ~f=(t: FastParse.tok) =>
          t.gap ++ t.text
        ),
      )
      ++ trailing;
    };
  };
};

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
    |> String.filter(~f=c => !Char.equal(c, '(') && !Char.equal(c, ')'))
    |> String.split(~on=' ')
    |> List.filter(~f=w => !String.is_empty(w) && !String.equal(w, "?"))
    |> String.concat(~sep=" ");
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
    ~f_mpat=
      (continue, mp) =>
        switch (mp.term) {
        | MultiHole(_) => MPat.fresh(Invalid(text(MPat(mp))))
        | _ => continue(mp)
        },
    ~f_mod=
      (continue, m) =>
        switch (m.term) {
        | MultiHole(_)
        | ModExp({term: MultiHole(_), _}) =>
          switch (text(Mod(m))) {
          | "" => Mod.fresh(EmptyHole)
          | tokens => Mod.fresh(Invalid(tokens))
          }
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

let some_annotation = (~f: IdTagged.IdTag.t => bool, e: Exp.t): bool => {
  let found = ref(false);
  let note = (ann: IdTagged.IdTag.t) =>
    if (f(ann)) {
      found := true;
    };
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, x) => {
          note(x.annotation);
          continue(x);
        },
      ~f_pat=
        (continue, x) => {
          note(x.annotation);
          continue(x);
        },
      ~f_typ=
        (continue, x) => {
          note(x.annotation);
          continue(x);
        },
      ~f_tpat=
        (continue, x) => {
          note(x.annotation);
          continue(x);
        },
      ~f_rul=
        (continue, x) => {
          note(x.annotation);
          continue(x);
        },
      ~f_mod=
        (continue, x) => {
          note(x.annotation);
          continue(x);
        },
      ~f_sig=
        (continue, x) => {
          note(x.annotation);
          continue(x);
        },
      ~f_mpat=
        (continue, x) => {
          note(x.annotation);
          continue(x);
        },
      e,
    );
  found^;
};

/* Whether some tile in the term is missing a shard. */
let is_incomplete = some_annotation(~f=ann => !List.is_empty(ann.incomplete));

/* Whether a hole is joined by a keyword that continues a form (`in`,
   `then`, `end`). The reader pairs it with an enclosing form that uses
   it, even across parens (`let _ = (1 in 2) in 3` reads as an unfinished
   `let`), so no text reads back as the hole (#2856). Only the no-crash
   half is checked for these until `stray_keywords_read_back` can be
   switched on. */
let has_stray_keyword = {
  let keywords =
    List.concat_map(Form.forms, ~f=((_, def: Form.def)) =>
      switch (def.label) {
      | [_, ...rest] => List.filter(rest, ~f=Token.is_potential_operand)
      | [] => []
      }
    );
  some_annotation(~f=ann =>
    switch (ann.lexeme) {
    | Some(l) => List.mem(keywords, l, ~equal=String.equal)
    | None => false
    }
  );
};
let stray_keywords_read_back = false;

/* Reading text and printing what was read, Defensively. */
let reprint = (text: string): option(string) =>
  Typed.read(text) |> Option.map(~f=defensive_print);

/* What printing an invalid form guarantees. Nothing crashes. A form with
   nothing missing (stray tokens, an unknown operator, an extra operand)
   prints stably, and its text reads back as the same term, holes compared
   as text: printing doesn't change what the complete parts around a hole
   mean (`f x + 1` printed as `f(x + 1)` reads back as an application).

   A form missing a delimiter is completed by where its line breaks and
   indentation put the closer, and Defensive printing doesn't keep layout,
   so its first print may group it otherwise. That is the completion
   reading layout as it should, not printing losing anything: from the
   first print on, reading and printing again should hold still. It
   doesn't yet (#2856: case rules in an unclosed paren, pinned in Test_ReadBack), so
   for these only the no-crash half is checked until
   `incomplete_reprints_hold` can be switched on. */
let incomplete_reprints_hold = false;

/* Whether a hole's later piece prints opening with `(`. The reader takes
   that paren as an argument to the piece before it, on any line, so no
   text reads back as the hole (#2856). Evaluation makes these: it
   substitutes `(1, 2)` for `x` in a hole `w x`. Only the no-crash half is
   checked for these until `paren_pieces_read_back` can be switched on. */
let rec paren_after_hole_piece = (seg: Segment.t): bool =>
  switch (seg) {
  | [] => false
  | [Grout({shape: Concave, _}), ...rest] =>
    let opens_paren =
      switch (List.drop_while(rest, ~f=Piece.is_secondary)) {
      | [Tile(t), ..._] =>
        switch (Tile.label(t)) {
        | [token, ..._] => String.is_prefix(token, ~prefix="(")
        | [] => false
        }
      | _ => false
      };
    opens_paren || paren_after_hole_piece(rest);
  | [Tile(t), ...rest] =>
    List.exists(t.children, ~f=paren_after_hole_piece)
    || paren_after_hole_piece(rest)
  | [_, ...rest] => paren_after_hole_piece(rest)
  };
let paren_pieces_read_back = false;

/* Whether a module has an item that is a hole of one piece which is not an
   expression. The reader splits a hole that holds items into its items, so
   that they still bind (MakeTerm.flatten_mod), and a piece of another sort
   left between them (the type `SInt` of `{ let x = 9 : w SInt }`) becomes
   an item of its own. Alone after a `;` its print reads back as an
   expression, so no text reads back as that item. Only the no-crash half
   is checked for these until `split_pieces_read_back` can be switched on
   (pinned in Test_ReadBack: "Known gap: a type split out of a module
   item"). */
let has_split_piece = (e: Exp.t): bool => {
  let found = ref(false);
  let _ =
    Exp.map_term(
      ~f_mod=
        (continue, item: Mod.t) => {
          switch (item.term) {
          | ModExp({term: MultiHole([Exp(_)]), _}) => ()
          | ModExp({term: MultiHole([_]), _}) => found := true
          | _ => ()
          };
          continue(item);
        },
      e,
    );
  found^;
};
let split_pieces_read_back = false;

/* Whether a labeled field holds a bare `_=` field. Elaboration makes one
   of `(_=1) : (a=Int)`: the entry's label is filled in around the `_=`
   field, and its print, `(a=(_=1))`, reads back as `a` holding a
   one-tuple. Only the no-crash half is checked for these until
   `filled_labels_read_back` can be switched on (pinned in
   Test_Evaluator_ReadBack: "Known gap: a label filled in around a `_=`
   field"). */
let has_filled_label = (e: Exp.t): bool => {
  let found = ref(false);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (e.term) {
          | TupLabel(
              {term: Label(_), _},
              {term: TupLabel({term: ExplicitNonlabel, _}, _), _},
            ) =>
            found := true
          | _ => ()
          };
          continue(e);
        },
      e,
    );
  found^;
};
let filled_labels_read_back = false;

/* Runs of spaces as one. The Defensive print writes its own spacing, and
   the grout between a hole's pieces shows as a space of its own (`x  y`),
   so where a hole's pieces group differently on the second read (see
   holes_as_text) the same tokens are spaced differently: `rec  ?` as two
   pieces, `rec ?` as the start of a `rec` type. */
let single_spaced = (text: string): string => {
  /* outside string literals and quoted labels, neither of which has
     escapes; `quote` is the one that is open */
  let (kept, _, _) =
    String.fold(
      text,
      ~init=([], None, ' '),
      ~f=((kept, quote, prev), c) => {
        let quote =
          switch (quote) {
          | Some(q) when Char.equal(c, q) => None
          | Some(_) => quote
          | None when Char.equal(c, '"') || Char.equal(c, '`') => Some(c)
          | None => None
          };
        Char.equal(c, ' ') && Char.equal(prev, ' ') && Option.is_none(quote)
          ? (kept, quote, c) : ([c, ...kept], quote, c);
      },
    );
  String.of_char_list(List.rev(kept));
};

/* Whether what was typed is still there in the print of what was read: the
   typed text's characters, in order, all occur in it. Spaces, parens and
   `?` aside: printing adds those. holes_as_text takes a hole's text from
   the printer, so a token the reader or the printer dropped inside a hole
   would be missing on both sides of that comparison. */
let typed_text_survives = (~typed: string, printed: string): bool => {
  let skeleton = (text: string): list(char) =>
    String.to_list(text)
    |> List.filter(~f=c =>
         !(
           Char.is_whitespace(c)
           || List.mem(['(', ')', '?'], c, ~equal=Char.equal)
         )
       );
  let rec occurs_in = (small: list(char), big: list(char)): bool =>
    switch (small, big) {
    | ([], _) => true
    | ([_, ..._], []) => false
    | ([s, ...rest], [b, ...big]) =>
      Char.equal(s, b) ? occurs_in(rest, big) : occurs_in(small, big)
    };
  occurs_in(skeleton(typed), skeleton(printed));
};

/* Evaluation drops the marks of missing shards, so a term evaluated from an
   incomplete parse says `~from_incomplete`. An elaborated term is compared
   in the shape it is written in (`~as_written=Canonicalize.elaborated`). */
let print_reads_back =
    (
      ~from_incomplete=false,
      ~as_written=(e: Exp.t) => e,
      ~typed: option(string)=?,
      term: Exp.t,
    )
    : bool => {
  let text = defensive_print(term);
  switch (Typed.read(text)) {
  | None => QCheck.Test.fail_reportf("Printed text doesn't read: %s", text)
  | Some(reread) =>
    let text' = defensive_print(reread);
    if (from_incomplete
        || is_incomplete(term)
        || !stray_keywords_read_back
        && has_stray_keyword(term)
        || !paren_pieces_read_back
        && paren_after_hole_piece(exp_to_segment(term))
        || !split_pieces_read_back
        && has_split_piece(term)
        || !filled_labels_read_back
        && has_filled_label(term)) {
      switch (reprint(text')) {
      | Some(text'') when incomplete_reprints_hold =>
        String.equal(text', text'')
        || QCheck.Test.fail_reportf("Reprinted %s as %s", text', text'')
      | Some(_) => true
      | None =>
        QCheck.Test.fail_reportf("Reprinted text doesn't read: %s", text')
      };
    } else {
      let same_term =
        Canonicalize.roundtrip_eq.exp(
          holes_as_text(as_written(term)),
          holes_as_text(reread),
        );
      (
        switch (typed) {
        | Some(typed) =>
          typed_text_survives(~typed, text)
          || QCheck.Test.fail_reportf(
               "Typed %s, and its print has lost some of it: %s",
               typed,
               text,
             )
        | None => true
        }
      )
      && (
        String.equal(single_spaced(text), single_spaced(text'))
        && same_term
        || QCheck.Test.fail_reportf(
             "%s%s as %s",
             same_term ? "Reprinted " : "Read back as another term: ",
             text,
             text',
           )
      )
      /* From the reprint on, the text holds still exactly, unless the
         second read is itself of a kind whose reprints don't yet (above). */
      && (
        switch (reprint(text')) {
        | Some(text'') =>
          String.equal(text', text'')
          || is_incomplete(reread)
          || !stray_keywords_read_back
          && has_stray_keyword(reread)
          || !paren_pieces_read_back
          && paren_after_hole_piece(exp_to_segment(reread))
          || QCheck.Test.fail_reportf(
               "Reprinted %s a second time as %s",
               text',
               text'',
             )
        | None =>
          QCheck.Test.fail_reportf("Reprinted text doesn't read: %s", text')
        }
      );
    };
  };
};
