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

/* The reader takes a unary minus as integer negation and a capitalized
   name as a constructor until statics resolves them. */
let as_read =
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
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
        /* Other forms must survive the round trip. */
        | _ => continue(e)
        },
    _,
  );

/* Evaluation makes the literal -1, which is written as the negation of 1. */
let negative_literals =
  Exp.map_term(
    ~f_exp=
      (continue, e) => {
        let negated = (a: Atom.t) => {
          ...e,
          term: (UnOp(Int(Minus), Exp.fresh(Atom(a))): Exp.term),
        };
        switch (e.term) {
        | Atom(Int(n)) when Bigint.(n < zero) =>
          negated(Int(Bigint.neg(n)))
        | Atom(SInt(n)) when n < 0 => negated(SInt(- n))
        | Atom(Float(x)) when Float.ieee_negative(x) && !Float.is_nan(x) =>
          negated(Float(Float.neg(x)))
        /* No other literal has a sign. */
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

let without_projectors = {
  let rec f_exp = (continue: Exp.t => Exp.t, e: Exp.t): Exp.t =>
    switch (e.term) {
    | Projector(_, x) => f_exp(continue, x)
    | _ => continue(e)
    };
  Exp.map_term(~f_exp, _);
};

let all_bodies = {
  ...CoreSettings.Evaluation.init,
  show_fn_bodies: true,
  show_stepper_filters: true,
};

/* As in CodeWithStatics and EvalResult, with bodies expanded so the
   whole program is there to read. */
let shown_settings =
    (
      ~inline=false,
      ~evaluation=all_bodies,
      ~show_ascriptions,
      ~show_fixpoints,
      ~show_implicit_quantifiers,
      (),
    ) =>
  ExpToSegment.Settings.of_core(
    ~inline,
    {
      ...CoreSettings.on,
      show_implicit_quantifiers,
      evaluation: {
        ...evaluation,
        show_ascriptions,
        show_fixpoints,
      },
    },
  );

let elaboration_reads_back =
    (
      ~inline=?,
      ~evaluation=?,
      ~show_ascriptions,
      ~show_fixpoints,
      ~show_implicit_quantifiers,
      elab: Exp.t,
    ) => {
  let settings =
    shown_settings(
      ~inline?,
      ~evaluation?,
      ~show_ascriptions,
      ~show_fixpoints,
      ~show_implicit_quantifiers,
      (),
    );
  /* A display that folds bodies folds one again that is folded already, so
     the second print gets the program without its folds, as the first. */
  let folds =
    settings.fold_case_clauses || Poly.equal(settings.fold_fn_bodies, `Fold);
  let elab = folds ? without_projectors(elab) : elab;
  let print = e =>
    ExpToSegment.exp_to_segment(~settings, folds ? without_projectors(e) : e)
    |> (seg => settings.inline ? seg : PrettySegment.prettify(seg))
    |> print_seg;
  let text = print(elab);
  let expected =
    ExpToSegment.displayed(~settings, Exp(elab))
    |> Any.is_exp
    |> Option.value_exn
    |> negative_literals
    |> as_read;
  let check = (parser, read) => {
    let again = print(read);
    let same = Printed.equal.exp(expected, module_bindings(read));
    if (!(same && String.equal(again, text))) {
      let first_difference = {
        let (a, b) = (String.split_lines(text), String.split_lines(again));
        let rec go = (i, a, b) =>
          switch (a, b) {
          | ([x, ...a], [y, ...b]) when String.equal(x, y) =>
            go(i + 1, a, b)
          | ([], []) => "none"
          | _ =>
            let few = xs => String.concat(~sep="\n", List.take(xs, 4));
            Printf.sprintf(
              "line %d\n%s\n-- against --\n%s",
              i,
              few(a),
              few(b),
            );
          };
        go(1, a, b);
      };
      QCheck.Test.fail_reportf(
        "%s (same term %b), first difference: %s\nin\n%s",
        parser,
        same,
        first_difference,
        text,
      );
    };
  };
  let editor =
    switch (
      String.length(text) > 1500
        ? Typed.read(text) : Test_MenhirFuzz.make_term_parse(text)
    ) {
    | Some(e) => e
    | None => QCheck.Test.fail_reportf("Editor cannot read %s", text)
    };
  check("editor", editor);
  /* Menhir's bare AST forgets spellings such as the leading + of a
     sum. Check its meaning even when the fast reader gives up. For the
     second print use that reader, which restores them from the text. */
  let menhir = Test_MenhirFuzz.menhir_parse(text);
  if (Option.is_none(menhir) && !Programs.has_quotation(editor)) {
    QCheck.Test.fail_reportf("Menhir declined quotation-free print %s", text);
  };
  Option.iter(menhir, ~f=ast =>
    if (!Printed.equal.exp(editor, ast)) {
      QCheck.Test.fail_reportf("Menhir disagrees on %s", text);
    }
  );
  /* Programs can include folded values. Use the same projector reader
     as PersistentZipper.parse_text. */
  let fast =
    FastParse.of_text(
      ~materialize=Triggers.invoked_projector,
      ~root=Exp,
      text,
    );
  Option.iter(fast, ~f=seg => check("FastParse", MakeTerm.go(seg).term));
  (Option.is_some(menhir), Option.is_some(fast));
};
