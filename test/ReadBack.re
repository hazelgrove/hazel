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
  ExpToSegment.exp_to_segment(
    ~ctx=ExpToSegment.in_scope_everywhere,
    ~settings=exp_to_segment_settings,
  );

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

/* Neither the inline nor the multiline printer can preserve the
   grouping of these pieces when read back as text. */
let has_regrouped_piece = (term, segment) =>
  paren_after_hole_piece(segment) || has_split_piece(term);

/* Whether what was typed is still there in the print of what was read: the
   typed text's characters, in order, all occur in it. Spaces, parens and
   holes aside. MarkerParse reads `¿` and `⧖` as grout, which the printer
   can leave implicit. holes_as_text takes a hole's text from
   the printer, so a token the reader or the printer dropped inside a hole
   would be missing on both sides of that comparison. */
let typed_text_survives = (~typed: string, printed: string): bool => {
  let skeleton = (text: string): list(char) =>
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
        || has_regrouped_piece(term, segment)) {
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

/* Cast visibility also controls a function's input type. The fixpoint
   of a recursive binding and implicit quantifiers have their own switches. */
let displayed = (~settings: ExpToSegment.Settings.t, e) => {
  let e =
    settings.show_implicit_quantifiers
      ? e : ImplicitQuantification.strip_exp(e);
  let e = settings.show_ascriptions ? e : DHExp.strip_ascriptions(e);
  /* Choose names while the signature is still closed. An inner member
     can hide an outer one even before its declaration. The naming laws
     check that a name still denotes the type. */
  let e = Naming.exp(ExpToSegment.in_scope_everywhere, e);
  Exp.map_term(
    /* Only statics closes a signature. Its sibling references print as
       paths and the reader leaves the declarations open. */
    ~f_typ=
      (continue, t) =>
        switch (t.term) {
        | Sig(Closed(items)) =>
          continue({
            ...t,
            term: Sig(Open(ClosedSig.items(items))),
          })
        | TypeMember(r) => Typ.member_as_written(r)
        /* All other types retain their written form. */
        | _ => continue(t)
        },
    ~f_exp=
      (continue, e) => {
        let replace = term =>
          continue({
            ...e,
            term,
          });
        switch (e.term) {
        | Fun(p, body, Some(_), n) when !settings.show_ascriptions =>
          replace(Fun(p, body, None, n))
        | Let(p, { term: FixF(bound, def, _), _ }, body)
            when
              settings.hide_fixpoints
              && Pat.fast_equal(
                   StaticsBase.without_inserted_casts(p),
                   StaticsBase.without_inserted_casts(bound),
                 ) =>
          replace(Let(p, def, body))
        | Asc(x, t) when Ascriptions.says_nothing_new(x, t) => continue(x)
        /* Readers take a unary minus as integer negation until statics.
           Where the operand does not tell, the print spells it as subtraction
           from negative zero (including the sign, for 0.0). */
        | UnOp(Float(Minus), x) =>
          if (ExpToSegment.is_float_by_form(x)) {
            replace(UnOp(Int(Minus), x));
          } else {
            let zero =
              IdTagged.FreshGrammar.Exp.(un_op(Int(Minus), float(0.0)));
            replace(BinOp(Float(Minus), zero, x));
          }
        /* A use of a module reads as a constructor until statics. */
        | Var(name) when Token.is_ctr(name) =>
          replace(Constructor(name, None))
        /* Any other form is promised as it stands. One that prints as another
           fails the law until it has a rule here. */
        | _ => continue(e)
        };
      },
    e,
  );
};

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
        | ModuleMod(q, mp, def) =>
          continue({
            ...item,
            term: ModLet(q, MPat.to_pat(mp), def),
          })
        /* Other items keep their form through elaboration. */
        | _ => continue(item)
        },
    _,
  );

let elaboration_reads_back =
    (
      ~show_ascriptions,
      ~show_fixpoints,
      ~show_implicit_quantifiers,
      elab: Exp.t,
    ) => {
  /* As in CodeWithStatics and EvalResult, with bodies expanded so the
     whole program is there to read. */
  let settings =
    ExpToSegment.Settings.of_core(
      ~inline=false,
      {
        ...CoreSettings.on,
        show_implicit_quantifiers,
        evaluation: {
          ...CoreSettings.Evaluation.init,
          show_fn_bodies: true,
          show_ascriptions,
          show_fixpoints,
          show_stepper_filters: true,
        },
      },
    );
  let print = e =>
    ExpToSegment.exp_to_segment(
      ~ctx=ExpToSegment.in_scope_everywhere,
      ~settings,
      e,
    )
    |> PrettySegment.prettify
    |> print_seg;
  let text = print(elab);
  let expected = displayed(~settings, elab);
  let check = (parser, read) => {
    let again = print(read);
    let same = Printed.equal.exp(expected, module_bindings(read));
    if (!(same && String.equal(again, text))) {
      QCheck.Test.fail_reportf(
        "%s (same term %b)\n%s\nReprinted as\n%s",
        parser,
        same,
        text,
        again,
      );
    };
  };
  let editor =
    switch (Test_MenhirFuzz.make_term_parse(text)) {
    | Some(e) => e
    | None => QCheck.Test.fail_reportf("Editor cannot read %s", text)
    };
  check("editor", editor);
  /* Menhir's bare AST forgets spellings such as the leading + of a
     sum. Check its meaning even when the fast reader gives up. For the
     second print use that reader, which restores them from the text. */
  let menhir = Test_MenhirFuzz.menhir_parse(text);
  Option.iter(menhir, ~f=ast =>
    if (!Printed.equal.exp(editor, ast)) {
      QCheck.Test.fail_reportf("Menhir disagrees on %s", text);
    }
  );
  let fast = FastParse.of_text(~root=Exp, text);
  Option.iter(fast, ~f=seg => check("FastParse", MakeTerm.go(seg).term));
  (Option.is_some(menhir), Option.is_some(fast));
};
