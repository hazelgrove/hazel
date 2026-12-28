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
  let read = (text: string): option(Exp.t) =>
    PersistentZipper.parse_text(~source="property", ~root=Exp, text)
    |> Option.map(~f=z => MakeTerm.from_zip_for_sem(z, ~root=Exp).term);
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

/* The characters of a program that a print has to keep. It sets its own
   whitespace, parentheses, marks of holes, `;` between items and backquotes of
   labels, and a term holds no comments (`#c#` is the one that Mistyped
   draws). */
let characters = (text: string): string =>
  List.fold(
    ["#c#", "?", "¿", "⧖", "(", ")", ";", "`", " ", "\n", "\t", "\r"],
    ~init=text,
    ~f=(text, mark) =>
    String.substr_replace_all(text, ~pattern=mark, ~with_="")
  );

/* The print has the characters that were typed, all of them and no others, in
   the same order. */
let keeps_the_text = (typed: string, print: string): bool =>
  String.equal(characters(typed), characters(print));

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
    |> String.split_on_chars(~on=[' ', '\n', '\r', '\t'])
    |> List.filter(~f=w => !String.is_empty(w) && !String.equal(w, "?"))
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

/* Whether two terms are the same reading, a hole compared as its text: a
   missing operand in one is read at another sort than the `?` that print_seg
   writes for it (`fun (a === = _) -> 1`). */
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
