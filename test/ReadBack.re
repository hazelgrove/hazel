/* Helpers for the read-back tests: printing Defensively, reading text as
   the editor and the CLI do, and print_reads_back, which checks that a print
   reads back as the term printed. */

open Alcotest;
open Haz3lcore;
open Language;
open Base;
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

let holes_as_text = PrintedHoles.holes_as_text;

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

/* Whether a hole is joined by a keyword that continues a form (`in`,
   `then`, `end`). The reader pairs it with an enclosing form that uses
   it, even across parens (`let _ = (1 in 2) in 3` reads as an unfinished
   `let`), so no text reads back as the hole.
   TODO(#2856): check that these read back, not only that they don't
   crash. */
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

/* Load text through PersistentZipper, trying the fast parser first. */
let reprint = (text: string): option(string) =>
  Typed.read(text) |> Option.map(~f=defensive_print);

/* Whether a hole's later piece prints opening with `(`. The reader takes
   that paren as an argument to the piece before it, on any line, so no
   text reads back as the hole. Evaluation makes these: it substitutes
   `(1, 2)` for `x` in a hole `w x`.
   TODO(#2856): check that these read back, not only that they don't
   crash. */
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

/* Whether a module has an item that is a hole without an expression in it. The reader splits a hole that holds items into its items, so
   that they still bind (MakeTerm.flatten_mod), and a piece of another sort
   left between them (the type `SInt` of `{ let x = 9 : w SInt }`) becomes
   an item of its own, as `Void ... ()` does in `{ type t = w Void ... () }`.
   Alone after a `;` its print reads back as an expression, so no text reads
   back as that item. In a signature it is a labeled entry (`x !!! = ()` in
   `{ a x !!! = () }`), whose `=` after a `;` is no entry's.
   TODO: check that these read back, not only that they don't crash. */
/* Only the two shapes above lose their sort here. For every other item
   continue into its children to check nested modules and signatures. */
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

/* Whether what was typed is still there in the print of what was read: the
   typed text's characters, in order, all occur in it. Spaces, parens and
   `?` aside: printing adds those. holes_as_text takes a hole's text from
   the printer, so a token the reader or the printer dropped inside a hole
   would be missing on both sides of that comparison. */
let typed_text_survives = (~typed: string, printed: string): bool => {
  let skeleton = (text: string): list(char) =>
    /* MarkerParse loads these as missing operands and operators.
       The display spells them with a question mark or a gap. */
    text
    |> String.substr_replace_all(
         ~pattern=Token.implicit_hole_marker,
         ~with_="",
       )
    |> String.substr_replace_all(
         ~pattern=Token.concave_hole_marker,
         ~with_="",
       )
    |> String.to_list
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

/* What printing an invalid form guarantees. Nothing crashes. A form with
   nothing missing (stray tokens, an unknown operator, an extra operand)
   prints stably, and its text reads back as the same term, holes compared
   as text: printing doesn't change what the complete parts around a hole
   mean (`f x + 1` printed as `f(x + 1)` reads back as an application).

   A form missing a delimiter is completed by where its line breaks and
   indentation put the closer, and Defensive printing doesn't keep layout,
   so its first print may group it otherwise: that is the completion
   reading layout as it should. For these, and the kinds of hole above
   that don't read back, only the no-crash half is checked. */
let print_reads_back = (~typed: option(string)=?, term: Exp.t): bool => {
  let segment = exp_to_segment(term);
  let text = print_seg(segment);
  switch (Typed.read(text)) {
  | None => QCheck.Test.fail_reportf("Printed text doesn't read: %s", text)
  | Some(reread) =>
    let text' = defensive_print(reread);
    if (is_incomplete(term)
        || has_stray_keyword(term)
        || paren_after_hole_piece(segment)
        || has_split_piece(term)) {
      /* TODO(#2856): from the first print on, check that reading and
         printing again holds still. Case rules in an unclosed paren don't
         yet. */
      switch (reprint(text')) {
      | Some(_) => true
      | None =>
        QCheck.Test.fail_reportf("Reprinted text doesn't read: %s", text')
      };
    } else {
      let same_term =
        Printed.equal.exp(holes_as_text(term), holes_as_text(reread));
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
        String.equal(text, text')
        && same_term
        || QCheck.Test.fail_reportf(
             "%s%s%s as %s",
             Option.value_map(typed, ~default="", ~f=typed =>
               "Typed " ++ typed ++ "\n"
             ),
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
          || has_stray_keyword(reread)
          || paren_after_hole_piece(exp_to_segment(reread))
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

/* TODO: a quotation in which evaluation has put another prints without the
   parentheses that it needs (see "A quotation put in another loses its
   grouping"). With each quotation as its text, two terms differ in nothing
   else. */
let quotations_as_text =
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | DrvQuote(_) => {
            ...e,
            term: Invalid(defensive_print(e)),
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
  let readers =
    if (String.is_substring(text, ~substring=folded_unit)) {
      on_folded_unit();
      List.filter(readers, ~f=reader => !String.equal(reader.name, "editor"));
    } else {
      readers;
    };
  if (List.for_all(List.map(readers, ~f=has_read), ~f=Fn.id)) {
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
          && Printed.equal.pat(
               Pat.without_types(p),
               Pat.without_types(bound),
             ) => {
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
