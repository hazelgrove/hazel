/* Reading text and printing what was read: the print reads back as the
   same term, and holds still. The reader and the printer together decide
   these. Printer-only tests are in Test_ExpToSegment, reader-only ones in
   Test_MakeTerm. */

open Alcotest;
open Haz3lcore;
open Language;
open ReadBack;

/* A newline also ends an invalid string token. A printed gap instead
   lets the quote consume the next line. This changes tokenization before
   completion, so re-read with just that newline replaced. */
let line_ends_string = (text, term, token) =>
  String.is_prefix(token, ~prefix="\"")
  && !Token.is_string(token)
  && {
    let flat =
      String.substr_replace_first(
        text,
        ~pattern=token ++ "\n",
        ~with_=token ++ " ",
      );
    !String.equal(flat, text)
    && Option.exists(Typed.read(flat), ~f=e =>
         !Printed.equal.exp(holes_as_text(term), holes_as_text(e))
       );
  };

/* A missing delimiter can end at a line break. A display chooses
   its own layout. Check for a change in completion by replacing only
   the editor's line breaks with spaces (keep those inside literals). */
let depends_on_layout = (text, term) =>
  String.contains(text, '\n')
  && Option.exists(
       PersistentZipper.parse_text(~source="property", ~root=Exp, text),
       ~f=z => {
         let ends_string = ref(false);
         let src =
           MakeTerm.semantic_source(z)
           |> List.map(
                ~f=
                  Base.map_piece(~f_piece=(go, p) =>
                    switch (p) {
                    | Secondary(w) when Haz3lcore.Secondary.is_linebreak(w) =>
                      Secondary(Haz3lcore.Secondary.mk_space(w.id))
                    | Tile({ form: Tok(t), _ })
                        when line_ends_string(text, term, t) =>
                      ends_string := true;
                      p;
                    | Tile(_)
                    | Grout(_)
                    | Secondary(_)
                    | Projector(_) => go(p)
                    }
                  ),
              );
         let (masks, completed) = Test_RoundtripFuzz.complete(src);
         let flat = MakeTerm.go_impl(~masks, completed).term;
         !Printed.equal.exp(holes_as_text(term), holes_as_text(flat))
         || ends_string^;
       },
     );

type unfinished_read =
  | Same_program
  /* A line break had ended a form, and the print has its own. */
  | Grouped_by_layout
  /* TODO(#2856): see "Known to fail: grouped otherwise without a delimiter". */
  | Grouped_otherwise;

/* A program with a missing delimiter, printed over several lines, reads back
   with all its tokens, and as the same program. How far the second fails is
   what this returns. */
let unfinished_reads_back = (typed, term): unfinished_read => {
  let printed =
    ExpToSegment.exp_to_segment(
      ~settings=ExpToSegment.Settings.editable(~inline=false),
      term,
    )
    |> EditingPrelude.print_seg;
  let check_tokens = printed =>
    if (!typed_text_survives(~typed, printed)
        && !loses_only_item_keywords(~typed, printed)) {
      QCheck.Test.fail_reportf(
        "Unfinished %S has lost some of it when printed as %S",
        typed,
        printed,
      );
    };
  check_tokens(printed);
  switch (Typed.read(printed)) {
  | None => QCheck.Test.fail_reportf("Unreadable: %s", printed)
  | Some(reread)
      when Printed.equal.exp(holes_as_text(term), holes_as_text(reread)) =>
    Same_program
  | Some(reread) =>
    check_tokens(defensive_print(reread));
    depends_on_layout(typed, term) || depends_on_layout(printed, reread)
      ? Grouped_by_layout : Grouped_otherwise;
  };
};

/* Text typed with mistakes prints as text that reads as the same program. */
let typed_mistakes_read_back =
    (~on_excused=ignore, ~on_read=ignore, text, term) => {
  let read =
    is_incomplete(term) ? Some(unfinished_reads_back(text, term)) : None;
  on_read(read);
  print_reads_back(~on_excused, ~typed=text, term)
  && (
    switch (read) {
    | Some(Grouped_otherwise) =>
      QCheck.Test.fail_reportf(
        "Unfinished %S changed grouping when printed",
        text,
      )
    | Some(Same_program | Grouped_by_layout)
    | None => true
    }
  );
};

let typed_invalid_forms = {
  let reasons = [
    "a missing delimiter",
    "a parenthesis after a hole's piece",
    "lost item keywords",
  ];
  let excused =
    List.map(reasons, ~f=why =>
      (why, QuickAndSlow.aim("excused for " ++ why))
    );
  let count = 200;
  let unfinished = QuickAndSlow.aim("with a missing delimiter");
  let layout = QuickAndSlow.aim("grouped otherwise by its layout");
  /* A display that regroups more than the few known texts is a fault. */
  let grouped =
    QuickAndSlow.aim(
      ~minimum=count * 98 / 100,
      "not grouped otherwise for another reason",
    );
  let on_excused = why =>
    QuickAndSlow.reach(
      List.Assoc.find_exn(excused, why, ~equal=String.equal),
    );
  let on_read = read => {
    if (Option.is_some(read)) {
      QuickAndSlow.reach(unfinished);
    };
    switch (read) {
    | None
    | Some(Same_program) => QuickAndSlow.reach(grouped)
    | Some(Grouped_by_layout) =>
      QuickAndSlow.reach(grouped);
      QuickAndSlow.reach(layout);
    | Some(Grouped_otherwise) => ()
    };
  };
  QuickAndSlow.law(
    ~quick=6,
    ~slow_cases=
      QCheck.pair(QCheck_Util.arb_exp_full(~size=20, ()), QCheck.nat_small),
    ~count,
    ~aims=[unfinished, layout, grouped, ...List.map(excused, ~f=snd)],
    "ReadBack: typed invalid input prints stably and reads back",
    QCheck.pair(
      QCheck_Util.arb_exp_full(~size=3, ~fuel=2, ()),
      QCheck.nat_small,
    ),
    ((exp, seed)) => {
      let text = Mistyped.text(seed, exp);
      switch (Typed.read(text)) {
      /* The reader turns an exception into None. */
      | None => QCheck.Test.fail_reportf("Typed text doesn't read: %s", text)
      | Some(term) =>
        /* Statics must not crash on it either. */
        ignore(
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term),
        );
        typed_mistakes_read_back(~on_excused, ~on_read, text, term);
      };
    },
  );
};

/* In a hole, a form after an ascription. The type ends where the form begins:
   parentheses around the ascription would make it an argument of what comes
   before, be it another piece or a module's name without its `=`. */
let forms_after_a_type = (name, speed, forms) =>
  test_case(name, speed, () =>
    List.iter(forms, ~f=form =>
      List.iter(
        [
          "w ? : x " ++ form,
          "fun w ? : x " ++ form ++ " -> 1",
          "module w ? : `x` " ++ form ++ " in 1",
        ],
        ~f=typed =>
        switch (Typed.read(typed)) {
        | None => Alcotest.fail("Unreadable: " ++ typed)
        | Some(term) =>
          let printed = defensive_print(term);
          check(
            bool,
            typed ++ " reads back from " ++ printed,
            true,
            Option.exists(Typed.read(printed), ~f=Printed.equal.exp(term)),
          );
        }
      )
    )
  );

let print = s =>
  switch (Parser.to_term(s, ~root=Exp)) {
  | Some(term) =>
    ExpToSegment.exp_to_segment(
      ~settings=ExpToSegment.Settings.editable(~inline=true),
      term,
    )
    |> Printer.of_segment(~holes="?")
  | None => Alcotest.fail("Failed to parse " ++ s)
  };

let valid_input_tests = (
  "ReadBack: valid input",
  [
    /* A bare labeled argument of a partial application is an argument,
       not a one-field record: `f(a=1, _)` prints back as written. */
    test_case({|Labeled argument to a partial application|}, `Quick, () =>
      check(string, {|Defensive print|}, {|f(a=1, _)|}, print({|f(a=1, _)|}))
    ),
    /* A hint that could start with `test` takes parens, a literal one none,
       and printing must not add a layer to a hint that already has one. */
    test_case(
      {|Hint stays put through print-parse cycles|},
      `Quick,
      () => {
        let once = print({|hint "x" test true end|});
        check(string, {|First print|}, {|hint "x" test true end|}, once);
        check(string, {|Second print|}, once, print(once));
        let nested = print({|hint (test 1 end) test true end|});
        check(
          string,
          {|Hint starting with test|},
          {|hint (test 1 end) test true end|},
          nested,
        );
        check(string, {|Its second print|}, nested, print(nested));
      },
    ),
    /* A module item's pattern goes through the pattern parenthesizer twice
       (once for the module, once when it is printed), which must not add a
       layer each time. */
    test_case(
      {|Module item ascription stays put through print-parse cycles|},
      `Quick,
      () => {
        let once = print({|{ let x : Int = 1 }|});
        check(string, {|First print|}, {|{ let x:Int = 1 }|}, once);
        check(string, {|Second print|}, once, print(once));
      },
    ),
    /* A constructor's argument is already inside the constructor's parens,
       so a labeled one isn't wrapped again. */
    test_case(
      {|Labeled constructor argument|},
      `Quick,
      () => {
        let once = print({|type T = + A(a=Int) + B(a=Int, b=Bool) in 1|});
        check(
          bool,
          {|Arguments printed as written: |} ++ once,
          true,
          Str.string_match(
            Str.regexp(".*A(a=Int) \\+ B(a=Int, b=Bool)"),
            once,
            0,
          ),
        );
      },
    ),
    /* A sum is parenthesized in a type alias's definition; inside those
       parens it isn't wrapped again. */
    test_case(
      {|Type alias sum stays put through print-parse cycles|},
      `Quick,
      () => {
        let once = print({|type T = + A + B(Int) in 1|});
        check(string, {|Second print|}, once, print(once));
      },
    ),
    defensive_print_stable_test(
      "Module literal as a module's definition",
      "module M = { let x = 1 } in M",
    ),
    defensive_print_stable_test(
      "Parenthesized module literal",
      "module M = ({ let x = 1 }) in M",
    ),
    defensive_print_stable_test(
      "Module literal as a module item",
      "module M = { module N = { let y = 1 }; let x = 1 } in M",
    ),
    test_case("A last item holding a `;` keeps its parens", `Quick, () =>
      check(
        option(string),
        "reprinted",
        Some("module M = { let x = (1; 2) } in M"),
        defensive_reprint("module M = { let x = (1; 2) } in M"),
      )
    ),
    defensive_print_stable_test(
      "A sum with a constructor application first",
      "type T = + A(Int) + B in 1",
    ),
    test_case("Long type extension reprints as it reads", `Quick, () =>
      check(
        bool,
        "the poly keeps its spacing",
        true,
        switch (
          defensive_reprint(
            "x:("
            ++ String.concat(~sep=" + ", List.init(14, ~f=_ => "Bool"))
            ++ ") ... (poly ? -> ())",
          )
        ) {
        | Some(text) =>
          String.is_substring(text, ~substring="(poly ? -> ())")
        | None => false
        },
      )
    ),
    test_case(
      "Constructor application outside a sum keeps its parens", `Quick, () =>
      check(
        option(string),
        "printed",
        Some("1:A(y)"),
        defensive_reprint("1:A(y)"),
      )
    ),
  ],
);

let check_kept = ((text, kept)) => {
  let term = Option.value_exn(Typed.read(text));
  check(
    bool,
    kept ++ " survives in " ++ text,
    true,
    String.is_substring(defensive_print(term), ~substring=kept),
  );
  check(bool, text, true, print_reads_back(term));
};

let check_reprint = ((text, printed)) => {
  check(option(string), text, Some(printed), reprint(text));
  check(option(string), printed, Some(printed), reprint(printed));
};

/* Whether the law above now holds of [text], a program that reads. */
let now_reads_back = (text: string): bool => {
  let term = Option.value_exn(Typed.read(text));
  try(typed_mistakes_read_back(text, term)) {
  /* The law fails by raising as well as by being false. */
  | _ => false
  };
};

/* What the law still finds. It can draw these, so a run at another seed may
   fail on one. */
let known_faults =
  List.map(
    [
      (
        "a `;` missing in a signature changes what follows",
        "y : {let (_ = _) let",
      ),
      ("a string left open across a line break", "x \"a\nb\""),
      (
        "a module's let without `=` takes the next item into parentheses",
        "(type A = { let _ !!!; type o = Void; let _ } in 1",
      ),
    ],
    ~f=((name, text)) =>
    Test_Evaluator_Prelude.known_fault(name, () => now_reads_back(text))
  );

let invalid_input_tests = (
  "ReadBack: invalid input",
  [
    forms_after_a_type(
      "Binders after an ascription in a hole",
      `Quick,
      ["forall y -> 1", "fun y -> 1"],
    ),
    forms_after_a_type(
      "Other forms after an ascription in a hole",
      `Slow,
      [
        "test 1 end",
        "hint \"a\" test 1 end",
        "case 1 | _ => 2 end",
        "if 1 then 2 else 3",
        "typfun a -> 1",
        "fix y -> 1",
        "let y = 1 in 2",
        "type t = Int in 2",
        "use Int in 2",
        "module M = 1 in 2",
        "theorem y = 1 in 2",
        "proof_object 1 end",
        "of_jdmt |- A end",
        "undefined",
        "^slider",
        "true",
        "1",
      ],
    ),
    defensive_print_stable_test(
      "Multihole as a module item's definition",
      "module M = { let x = 1 2 } in M",
    ),
    defensive_print_stable_test("Non-label after a dot", "x. ($_$)"),
    defensive_print_stable_test(
      "Parenthesized multihole pattern in a let",
      "let (x y) = 1 in 2",
    ),
    defensive_print_stable_test(
      "Parenthesized multihole pattern in a fun",
      "fun (x y) -> 1",
    ),
    defensive_print_stable_test(
      "Parenthesized multihole pattern in a case rule",
      "case 1 | (x y) => 2 end",
    ),
    defensive_print_stable_test(
      "Multihole pattern in a let",
      "let x y = 1 in 2",
    ),
    defensive_print_stable_test(
      "Multihole pattern in a module let",
      "module M = { let x y = 1 } in 2",
    ),
    test_case("A module's last item takes no parens", `Slow, () =>
      check(
        option(string),
        "reprinted",
        Some("module M = { x !!! y } in 2"),
        defensive_reprint("module M = { x !!! y } in 2"),
      )
    ),
    test_case("An operator item followed by another", `Slow, () =>
      check(
        option(string),
        "reprinted",
        Some("module M = { x !!! y; 3 } in 2"),
        defensive_reprint("module M = { x !!! y; 3 } in 2"),
      )
    ),
    /* A let-in as a module item parses with crossed braces; the parens
       printed for it must still nest with the delimiters around them. */
    test_case(
      "Parens nest in a module missing a brace",
      `Slow,
      () => {
        let nests = text => {
          let closer = c =>
            switch (c) {
            | ')' => Some('(')
            | '}' => Some('{')
            | ']' => Some('[')
            | _ => None
            };
          let rec go = (stack, chars) =>
            switch (chars, stack) {
            | ([], _) => true
            | ([('(' | '{' | '[') as c, ...rest], _) =>
              go([c, ...stack], rest)
            | ([c, ...rest], [top, ...below]) =>
              switch (closer(c)) {
              | Some(o) when Char.equal(o, top) => go(below, rest)
              | Some(_) => false
              | None => go(stack, rest)
              }
            | ([_, ...rest], []) => go(stack, rest)
            };
          go([], String.to_list(text));
        };
        check(
          option(bool),
          "delimiters nest",
          Some(true),
          defensive_reprint("module M = { let x = 1 in x; 2 } in 2")
          |> Option.map(~f=nests),
        );
      },
    ),
    /* While its `)` is still to be typed, a sum's constructor application
       is still a variant, and printing doesn't supply the `)`. */
    test_case(
      "A constructor with an unclosed argument stays a variant", `Slow, () =>
      List.iter(
        ~f=
          text => {
            let has_variant_a = (ts: list(ConstructorMap.variant(Typ.t))) =>
              List.exists(ts, ~f=v =>
                switch (v) {
                | Variant("A", _, Some(_)) => true
                | Variant(_)
                | BadEntry(_) => false
                }
              );
            switch (Parser.to_term(text, ~root=Exp)) {
            | Some({ term: TyAlias(_, { term: Sum(ts), _ }, _), _ })
                when has_variant_a(ts) =>
              ()
            | Some(e) => Alcotest.fail("A isn't a variant: " ++ Exp.show(e))
            | None => Alcotest.fail("didn't parse: " ++ text)
            };
            /* Parens printing adds come in pairs; an invented `)` would
               change the balance. */
            let unclosed = t =>
              String.count(t, ~f=Char.equal('('))
              - String.count(t, ~f=Char.equal(')'));
            check(
              option(int),
              "unclosed parens: " ++ text,
              Some(unclosed(text)),
              defensive_reprint(text) |> Option.map(~f=unclosed),
            );
          },
        ["type T = + A(Int + B in 1", "type T = B + A(Int in 1"],
      )
    ),
    /* Parens after another piece read back as a postfix `(…)`, so they
       print next to it: `(A x)(x x)`, not `(A x) (x x)`. */
    test_case(
      "Juxtaposed parenthesized pieces",
      `Slow,
      () => {
        let var = (x): Any.t => Typ(Typ.fresh(Var(TyVar.of_written(x))));
        let hole = pieces => Typ.fresh(Unknown(Hole(MultiHole(pieces))));
        let ty =
          hole([
            Typ(hole([var("A"), var("x")])),
            Typ(hole([var("x"), var("x")])),
          ]);
        let text =
          defensive_print(Exp.fresh(Asc(Exp.fresh(EmptyHole), ty)));
        check(
          option(string),
          "reprinted",
          Some(text),
          defensive_reprint(text),
        );
      },
    ),
    /* Grout binds loosest, so a piece after another needs no parens, and
       parens there would read back as an application of the piece before
       it (`f(x + 1)`). */
    test_case("Juxtaposed pieces read back as the same term", `Slow, () =>
      List.iter(
        ~f=
          text => {
            let term = Option.value_exn(Parser.to_term(text, ~root=Exp));
            let printed = defensive_print(term);
            check(
              bool,
              text ++ " reprinted as " ++ printed,
              true,
              Printed.equal.exp(
                term,
                Option.value_exn(Parser.to_term(printed, ~root=Exp)),
              ),
            );
          },
        ["f x + 1", "let x y :: z = 1 in 2", "f fun x -> x", "f x y"],
      )
    ),
    /* A hole as a module binder prints its pieces, not a bare `?`. */
    test_case(
      "A hole as a module binder reads back",
      `Slow,
      () => {
        let term = Option.value_exn(Typed.read("module B x = 1 in 2"));
        check(bool, "binder", true, print_reads_back(term));
      },
    ),
    test_case(
      "An ascription in a hole keeps the next piece out of its type",
      `Slow,
      () => {
        let piece = (text): Any.t =>
          Exp(Option.value_exn(Typed.read(text)));
        let hole =
          Exp.fresh(
            MultiHole([piece("x:[Bool]"), piece("[1, 2]")]): Exp.term,
          );
        check(bool, defensive_print(hole), true, print_reads_back(hole));
        /* A piece whose last operand is the ascription ends in the type
           too. */
        List.iter(
          ["():: x:[Bool]", "fun y -> x:[Bool]", "- x:[Bool]"],
          ~f=first => {
            let hole =
              Exp.fresh(
                MultiHole([piece(first), piece("[1, 2]")]): Exp.term,
              );
            check(
              bool,
              defensive_print(hole),
              true,
              print_reads_back(hole),
            );
          },
        );
      },
    ),
    /* Only the first piece of a hole can take parens: after another piece they
       read as its argument. */
    test_case(
      "A later piece of a hole is no argument",
      `Quick,
      () => {
        let piece = (text): Any.t =>
          Exp(Option.value_exn(Typed.read(text)));
        let hole =
          Exp.fresh(
            MultiHole([piece("w"), piece("x:[Bool]"), piece("[1, 2]")]): Exp.term,
          );
        check(
          string,
          "printed",
          "w  x:[Bool]  [1, 2]",
          defensive_print(hole),
        );
      },
    ),
    /* A hole of one piece inside parens is already enclosed: parens of its
       own would grow by a pair on each reprint. */
    defensive_print_stable_test(
      "An expression form in parens where a type goes",
      "1 : (if a then b else c)",
    ),
    defensive_print_stable_test(
      "An expression form in parens where a pattern goes",
      "fun (if a then b else c) -> 1",
    ),
    /* An operator whose operand is still to be typed, or a token no sort
       has a form for, doesn't change the sort of what follows it: the text
       reads the same with the missing operand written as `?`. */
    test_case(
      "What follows a missing operand or an unknown token keeps its sort",
      `Slow,
      () => {
      List.iter(
        [
          "fun (a !!! = _) -> 1",
          "fun (a + = _) -> 1",
          "fun (x :: = y) -> 1",
          "theorem (_ !!! = _, _) = x in x",
          "1 : !!! (poly\ny -> Int)",
          "fun x : Int !!! Bool -> x",
          "case x | A !!! B => 1 end",
          "forall _ : !!! () -> x",
          "let x : !!! () = 1 in 1",
        ],
        ~f=text =>
        check(
          bool,
          text,
          true,
          print_reads_back(Option.value_exn(Typed.read(text))),
        )
      )
    }),
    test_case("An implicit operand reads like a written hole", `Slow, () =>
      List.iter(
        [
          ("fun (a !!! = _) -> 1", "fun (a !!! ? = _) -> 1"),
          ("fun (a + = _) -> 1", "fun (a + ? = _) -> 1"),
          ("1 : !!! (poly y -> Int)", "1 : ? !!! (poly y -> Int)"),
        ],
        ~f=((implicit, written)) =>
        check(
          bool,
          implicit ++ " reads as " ++ written,
          true,
          Printed.equal.exp(
            holes_as_text(Option.value_exn(Typed.read(implicit))),
            holes_as_text(Option.value_exn(Typed.read(written))),
          ),
        )
      )
    ),
    /* A `-` after an ascription's type subtracts, whatever follows it and
       whether or not parens enclose it. Read as the start of an `->`, it
       would take a token no sort has a form for into the type, and a
       variable only outside parens. */
    test_case("A minus after an ascription's type subtracts", `Slow, () =>
      List.iter(
        [
          "(1 : Int - o^o)",
          "1 : Int - o^o",
          "x\n... (_ :\nString - o^o)",
          "(1 : Int - y)",
          "1 : Int -",
        ],
        ~f=text => {
          let term = Option.value_exn(Typed.read(text));
          check(
            bool,
            "a subtraction from an ascription in " ++ text,
            true,
            {
              let found = ref(false);
              let _ =
                Exp.map_term(
                  ~f_exp=
                    (continue, e) => {
                      switch (e.term) {
                      | BinOp(Int(Minus), { term: Asc(_), _ }, _) =>
                        found := true
                      /* Other nodes can still contain the subtraction. */
                      | _ => ()
                      };
                      continue(e);
                    },
                  term,
                );
              found^;
            },
          );
          check(bool, text, true, print_reads_back(term));
        },
      )
    ),
    /* As text the two are the same, so print_reads_back lets it pass. The stray
       `w` leaves `SInt` outside the ascription's type; the hole joining the
       item and `SInt` is split so that `x` still binds, and `SInt`, a type,
       is an item of its own, which the print writes after a `;`, where it
       reads as the constructor.
       TODO: read the split-out type back as a type. */
    test_case(
      "A type split out of a module item reads back as an expression",
      `Slow,
      () => {
        /* Both checks require exactly the two module items shown below.
           Any other term or item list fails the check. */
        let items = (text: string): list(Mod.term) =>
          switch (Option.value_exn(Typed.read(text)).term) {
          | Module(items) => List.map(items, ~f=(item: Mod.t) => item.term)
          | _ => []
          };
        let typed = "{ let x = 9 : w SInt }";
        check(
          bool,
          "the type is an item of its own",
          true,
          switch (items(typed)) {
          | [ModLet(_), ModExp({ term: MultiHole([Typ(_)]), _ })] => true
          | _ => false
          },
        );
        let printed = Option.value_exn(reprint(typed));
        check(string, "its print", "{ let x = 9:w; SInt }", printed);
        check(
          bool,
          "the print reads back with the type as an expression",
          true,
          switch (items(printed)) {
          | [ModLet(_), ModExp({ term: Constructor("SInt", _), _ })] => true
          | _ => false
          },
        );
      },
    ),
    /* An operator the grammar doesn't know stays in the text whatever the
       sorts of its operands (an expression hole before it and a type after
       it, in `use !!! rec …`). */
    test_case("An unknown operator keeps its token", `Slow, () =>
      List.iter(
        [
          "use !!! rec y -> 7 Nat in ()",
          "use !!! Int in ()",
          "1 : !!! Int",
          "1 : Int !!! Bool",
          "x : y !!! 1",
          "type a !!! b = Int in 1",
          "1 : (poly ? !!! -> ())",
        ],
        ~f=text =>
        check_kept((text, "!!!"))
      )
    ),
    /* Among a module's or a signature's items too, and in a module's name:
       a hole made of an operator is one item, where one of juxtaposed
       pieces is split into items (`{ let w x }` in a signature), which
       read back as the pieces. */
    test_case(
      "An unknown operator among signature items keeps its token", `Slow, () =>
      List.iter(
        [
          ("1 : { a !!! b; let x }", "a !!! b; let x"),
          ("1 : { let a; !!! b }", "!!! b"),
          ("1 : { a; b !!! c; d }", "a; b !!! c; d"),
          ("1 : { truetype\n? =\nFloat; let x }", "? = Float"),
          ("1 : { let w x }", "let w; x"),
        ],
        ~f=check_kept,
      )
    ),
    /* print_reads_back skips term equality for the unfinished binding
       and the split type. Check the whole text on both prints. */
    test_case(
      "Incomplete and split module items print stably",
      `Quick,
      () => {
        let binding = "{ type t = Int !!! let b = 2 }";
        check_reprint((binding, binding));
        check_reprint((
          "{ type !!! ^_^ = SInt\n? }",
          "{ type ? !!! ^_^ = SInt; ? }",
        ));
      },
    ),
    test_case(
      "A missing semicolon leaves a gap and both values",
      `Quick,
      () => {
        let src = "module M = { let x = 10\nlet y = 3 } in (M.x, M.y)";
        let z =
          PersistentZipper.parse_text(~source="test", ~root=Exp, src)
          |> Option.value_exn;
        let (parsed, snapshot) =
          MakeTerm.from_zip_for_sem_with_completion(z, ~root=Exp);
        check(
          bool,
          "missing separator",
          true,
          switch (Segment.holes(snapshot.completed)) {
          | [{ shape: Concave, _ }] => true
          | _ => false
          },
        );
        let (info, elab) = StandaloneProgram.statics_and_elab(parsed.term);
        let (result, _) =
          Evaluator.evaluate(
            ~env=Builtins.env_init,
            ~eval_info=StandaloneProgram.eval_info(info),
            elab,
          );
        check(
          string,
          "both projections",
          "(10, 3)",
          defensive_print(result),
        );
      },
    ),
    test_case("An unknown operator in a module stays in its item", `Slow, () =>
      List.iter(
        [
          ("{ module M !!! N = 1 }", "M !!! N"),
          ("{ module !!! N = 1 }", "!!! N"),
        ],
        ~f=check_kept,
      )
    ),
    test_case(
      "A stray hole or invalid token becomes a separate item", `Slow, () =>
      List.iter(
        [
          ("{ module B = w ? }", "module B = w; ?"),
          ("{ let x = 1 ^w^ }", "let x = 1; ^w^"),
        ],
        ~f=check_kept,
      )
    ),
    /* An expression's form among a signature's items stays whole, with its
       keyword, instead of leaving its operands behind as items. */
    test_case(
      "An expression's let among signature items keeps its keyword", `Slow, () =>
      List.iter(
        [
          "type T = {\n let _; w\n let\ny;\n type x = Float\n} in 1",
          "type T = { let ?; w type\nx = ?; let _ } in 1",
        ],
        ~f=text => {
          let keywords = t =>
            List.length(
              String.substr_index_all(t, ~may_overlap=false, ~pattern="let "),
            )
            + List.length(
                String.substr_index_all(
                  t,
                  ~may_overlap=false,
                  ~pattern="type ",
                ),
              );
          check(
            option(int),
            "keywords in the reprint of " ++ text,
            Some(keywords(String.tr(text, ~target='\n', ~replacement=' '))),
            Option.map(reprint(text), ~f=keywords),
          );
        },
      )
    ),
    /* `rec` and `?` are two pieces after `true`, which no type starts with. */
    test_case(
      "A hole after a type's stray token prints once",
      `Slow,
      () => {
        let term = Option.value_exn(Typed.read("1 : true(rec ? -> Int)"));
        check(bool, "reads back", true, print_reads_back(term));
        let first = defensive_print(term);
        check(option(string), "the reprint", Some(first), reprint(first));
      },
    ),
    test_case(
      "A type pattern hole spaces its pieces evenly",
      `Slow,
      () => {
        check(
          option(string),
          "reprint",
          Some("type x  y  z = Int in 2"),
          reprint("type x y z = Int in 2"),
        );
        let once = reprint("{ type ?    ^o^  Nat w ?:Bool");
        check(bool, "a module item reads", true, Option.is_some(once));
        check(
          option(string),
          "a module item reprints as itself",
          once,
          Option.bind(~f=reprint, once),
        );
      },
    ),
    test_case("A list in a type hole reprints as a list of a tuple", `Slow, () =>
      check(
        option(string),
        "reprint",
        Some("x:(b || [(1, 2)])"),
        reprint("x:(b || [1, 2])"),
      )
    ),
    test_case(
      "An unknown operator before a label's = stays between its operands",
      `Slow,
      () => {
        let once = reprint("let (a w ? = _, b=1) = y in 2");
        check(
          bool,
          Option.value(once, ~default="none"),
          true,
          Option.value_map(
            once,
            ~default=false,
            ~f=String.is_substring(~substring="a w ?"),
          ),
        );
        check(
          option(string),
          "a reprint holds still",
          once,
          Option.bind(~f=reprint, once),
        );
      },
    ),
    /* An operator no form has binds tightest when read, so an operand
       that isn't one token takes parens. */
    test_case("An unknown operator's operands", `Slow, () => {
      List.iter(
        [
          "(1 + x) !!! 2",
          "1 !!! (x + 2)",
          "(f(x)) !!! (y.a)",
          "(- x) !!! 1",
          /* a type's and a pattern's operands likewise */
          "1 : (Int -> Bool) !!! Int",
          "1 : Int !!! (Bool -> Int)",
          "1 : ([Int] -> Bool) !!! (+ A + B)",
          "let (x :: y) !!! z = 1 in 2",
          "let z !!! (x :: y) = 1 in 2",
          "fun (C(x) !!! (y : Int)) -> 1",
        ],
        ~f=text => {
          let term =
            Test_Menhir.strip_wrap(Option.value_exn(Typed.read(text)));
          check(bool, text, true, print_reads_back(term));
        },
      )
    }),
    test_case(
      "An unknown operator beside a prefix operator",
      `Slow,
      () => {
        List.iter(
          [
            "1 + (x !!! 2)",
            "x !!! y",
            "(x !!! y)(z)",
            "1 !!! - x",
            "1 !!! ! y",
          ],
          ~f=text =>
          check(option(string), text, Some(text), reprint(text))
        );
        /* A prefix operator on the right ends a type as it stands, and
           wouldn't inside parens. */
        check(
          bool,
          "(^_^:Int !!!; ! ^y)",
          true,
          print_reads_back(
            Option.value_exn(Typed.read("(^_^:Int !!!; ! ^y)")),
          ),
        );
      },
    ),
    /* A quote right after a string opens another, as does a comment's `#` and
       a label's backquote: what is before it is closed already. */
    test_case("Two strings side by side are both read", `Quick, () =>
      List.iter(
        [
          ({|"s"""|}, {|"s" ""|}),
          ({|"s""a"|}, {|"s" "a"|}),
          ({|"""a"|}, {|"" "a"|}),
          ("`s``a`", "`s` `a`"),
          ("#c##d# 1", "#c# #d# 1"),
        ],
        ~f=((text, apart)) =>
        check(
          bool,
          text ++ " reads as " ++ apart,
          true,
          Printed.equal.exp(
            Option.value_exn(Typed.read(text)),
            Option.value_exn(Typed.read(apart)),
          ),
        )
      )
    ),
    /* Commas between type binders where no form takes a list of them. */
    test_case("A list of type binders in a hole keeps its commas", `Slow, () =>
      List.iter(
        [
          "type A !!! (a, b) = Int in 1",
          "type A !!! (a, b, c) = Int in 1",
          "typfun (B w(a, ?, b, c)) -> y",
        ],
        ~f=text => {
          let commas = String.count(~f=Char.equal(','));
          check(
            option(int),
            "commas of " ++ text,
            Some(commas(text)),
            Option.map(reprint(text), ~f=commas),
          );
          check(
            bool,
            text,
            true,
            print_reads_back(
              ~typed=text,
              Option.value_exn(Typed.read(text)),
            ),
          );
        },
      )
    ),
    /* Without the closing paren a space still sets the next keyword off. */
    test_case("A keyword after an unclosed paren keeps its space", `Slow, () =>
      List.iter(
        ["debug (x in 1", "(if (x then y", "(eval (x in ?", "let (x in y"],
        ~f=text =>
        check(option(string), text, Some(text), reprint(text))
      )
    ),
    test_case("A signature before an operator keeps its braces", `Slow, () => {
      List.iter(
        [
          ("1 : w { x } + 2", "(1:w)  { x } + 2"),
          ("1 : w { x; y } + 2", "(1:w)  { x; y } + 2"),
        ],
        ~f=check_reprint,
      )
    }),
    test_case(
      "A rule inside a rule keeps its delimiters",
      `Slow,
      () => {
        let typed = "case 1 | _ | _ => m => 1 end";
        let term = Option.value_exn(Typed.read(typed));
        let printed = defensive_print(term);
        check(bool, printed, true, typed_text_survives(~typed, printed));
        check(
          bool,
          typed,
          true,
          Printed.equal.exp(term, Option.value_exn(Typed.read(printed))),
        );
      },
    ),
    /* A type hole joined by an operator is no constructor application. */
    test_case("An unknown operator in a sum keeps its token", `Slow, () =>
      check_kept(("type T = + A !!! (Int) + B in 1", "!!!"))
    ),
    /* `->` joins the hole at its own precedence, tighter than `+`. */
    test_case("A hole joined by a known operator reads back", `Slow, () =>
      check(
        bool,
        "reads back",
        true,
        print_reads_back(Option.value_exn(Typed.read("w ? -> 1 + 2"))),
      )
    ),
    /* An atomic value after `.` parses as a one-piece hole; it needs no
       parens, or each reprint adds a pair. A projection stays as it is. */
    test_case("An atomic value after a dot", `Slow, () =>
      List.iter(["(). ()", {|"s" . "s"|}, "$_$ .A", "x. ($_$)"], ~f=text =>
        check(option(string), text, Some(text), reprint(text))
      )
    ),
    /* TODO(#2856): read the hole back, not its paren as an argument. */
    test_case(
      "A hole's piece opening with a paren reads as an argument",
      `Slow,
      () => {
        let piece = (text): Any.t =>
          Exp(Option.value_exn(Typed.read(text)));
        let hole =
          Exp.fresh(MultiHole([piece("w"), piece("(1, 2)")]): Exp.term);
        check(
          bool,
          "the hole reads back",
          false,
          {
            let text = defensive_print(hole);
            Option.equal(String.equal, Some(text), reprint(text));
          },
        );
      },
    ),
    /* A word after a type pattern's piece joins it as an operator the
       grammar doesn't know, and prints back as one. */
    test_case("A word joining a type pattern's pieces survives", `Slow, () =>
      check(
        bool,
        "the w survives",
        true,
        Option.value_map(
          reprint("{ type ? x Nat w }"),
          ~default=false,
          ~f=String.is_substring(~substring=" w "),
        ),
      )
    ),
    test_case(
      "A case rule keeps its arrow after an unclosed parenthesis",
      `Quick,
      () => {
        check_reprint(("case x ( | a => 1 end", "case x(? | a => 1 end"));
        check_reprint(("case x | (a => 1 end", "case x | (a\n\n=> 1 end"));
      },
    ),
    test_case(
      "Parens don't grow around an unclosed paren in a type",
      `Slow,
      () => {
        let once = reprint("fun o^o:(?)  (Bool)(debug(x in ^x) w ?");
        check(
          bool,
          "a reprint holds still",
          true,
          Option.is_some(once)
          && Option.equal(String.equal, once, Option.bind(~f=reprint, once)),
        );
      },
    ),
    test_case(
      "Multihole pattern in a signature item",
      `Quick,
      () => {
        let var = (x): Any.t => Pat(Pat.fresh(Var(x)));
        let sig_let =
          Sig.fresh(SigLet(Pat.fresh(MultiHole([var("x"), var("y")]))));
        let text =
          defensive_print(
            Exp.fresh(
              Asc(Exp.fresh(EmptyHole), Typ.fresh(Sig([sig_let]))),
            ),
          );
        check(
          option(string),
          "reprinted",
          Some(text),
          defensive_reprint(text),
        );
      },
    ),
    test_case("An unmatched closer keeps the start of its operand", `Quick, () =>
      List.iter(["x )\ny ) != z", "fun x -> (a, b) = b, c\n)"], ~f=text =>
        check(
          bool,
          text,
          true,
          !
            Poly.equal(
              unfinished_reads_back(
                text,
                Option.value_exn(Typed.read(text)),
              ),
              Grouped_otherwise,
            ),
        )
      )
    ),
    test_case(
      "A proof in the place of a binder keeps its keywords", `Quick, () =>
      List.iter(
        [
          ("typfun (proof_object x end) -> x", "proof_object"),
          ("typfun (theorem x = 1 in x) -> x", "theorem"),
          ("module proof_object x end = 1 in 1", "proof_object"),
        ],
        ~f=check_kept,
      )
    ),
    test_case("A missing equals before a module body", `Quick, () =>
      List.iter(
        [
          "module x:() {let x=1} in x",
          "module x:() {module x=?} in x",
          "module x:() {let `x` !!! = ()} in x",
        ],
        ~f=text =>
        check(
          bool,
          text,
          true,
          !
            Poly.equal(
              unfinished_reads_back(
                text,
                Option.value_exn(Typed.read(text)),
              ),
              Grouped_otherwise,
            ),
        )
      )
    ),
    test_case(
      "A type's binder among expressions keeps its keyword", `Quick, () =>
      List.iter(
        [
          "f @<\n[Void],\ny (Nat,\n(rec ?\n-> `y`), String, SInt >",
          "( (fun\n_\n-> 1) :\n() -> (poly\n^w^ -> ())",
        ],
        ~f=typed =>
        check(
          bool,
          typed,
          true,
          print_reads_back(~typed, Option.value_exn(Typed.read(typed))),
        )
      )
    ),
    test_case("Known to fail: items after a type without its =", `Quick, () =>
      check(
        option(string),
        "printed without their `let`",
        Some("type T { x; ?; y; ? } in 1"),
        reprint("type T { let x; let y } in 1"),
      )
    ),
    test_case(
      "Known to fail: grouped otherwise without a delimiter",
      `Quick,
      () => {
        let typed = "theorem x ) = 1 in 2";
        let term = Option.value_exn(Typed.read(typed));
        check(
          string,
          "the print of " ++ typed,
          "theoremx) = 1 in\n2",
          ExpToSegment.exp_to_segment(
            ~settings=ExpToSegment.Settings.editable(~inline=false),
            term,
          )
          |> EditingPrelude.print_seg,
        );
        check(
          bool,
          "grouped otherwise: " ++ typed,
          true,
          Poly.equal(unfinished_reads_back(typed, term), Grouped_otherwise),
        );
      },
    ),
    test_case(
      "The line after an unfinished type stays separate",
      `Quick,
      () => {
        let text = "x : w {type\n(?) Void";
        let term = Option.value_exn(Typed.read(text));
        check(bool, text, true, typed_mistakes_read_back(text, term));
        check(
          bool,
          text,
          true,
          Poly.equal(unfinished_reads_back(text, term), Same_program),
        );
      },
    ),
    test_case(
      "The line after an unclosed signature stays outside it",
      `Quick,
      () => {
        let text = "() w : {module\nx : ()";
        check(
          bool,
          text,
          true,
          Poly.equal(
            unfinished_reads_back(text, Option.value_exn(Typed.read(text))),
            Same_program,
          ),
        );
      },
    ),
    test_case("Grouping beside a missing delimiter", `Quick, () => {
      List.iter(
        [
          "1 * let x = 2 ) in 3",
          "1 * let ) = 2",
          "1 * if x ) then 1 else 2",
          "1 * fun ) -> 1",
          "1 * let x = 2 )\nz",
          "1 * module M = 2 )\nz",
          "1 * type T = Int )\nz",
          "!let x = true )\nz",
          "{ let q = let f = | x => 1 ) }",
          "(module ? = x y, x",
          "module x y,",
          "(type t = x y, x",
          "(use Int x, y",
          "(debug x y, x",
          "if f\n1, 2\nelse 3",
          "hint f\n1, 2\nend",
          "type T\nInt, Bool\nin 1",
          "let f\n1, 2\nin 3",
          "(theorem x = x y, x",
          "{module ? \"a\" \"b\"",
          "{module x \"a\" \"b\"",
          "(x zz@<Int>\n==. x",
          "(() zz@<()>\n==. ()",
          "type y = (rec a () () in 1",
        ],
        ~f=text =>
        check(
          bool,
          text,
          true,
          Poly.equal(
            unfinished_reads_back(text, Option.value_exn(Typed.read(text))),
            Same_program,
          ),
        )
      )
    }),
    test_case("Signature items keep their pieces", `Quick, () => {
      List.iter(
        [
          {|x:{module x:"s"(x)}|},
          "x:{type t; let x : Int}",
          "x:{module M y x : Int}",
          "x:{module !!! x : ?}",
          "x:{proof_of 1 end; let y : Int}",
          "x:{rec a -> {let a = 1}}",
          "x:{let x poly; let y : Int}",
          "x:{module _ : Int ()}",
          "x:{module $_$ : Int () ()}",
          "x:{module M : Int () ()}",
          "x:{module x $_$ : (x=Int)}",
          "x:{module M rec a -> b}",
          "x:{module x !}",
          "x:{let x !}",
          "x:{type t=x !}",
        ],
        ~f=text => {
          let term = Option.value_exn(Typed.read(text));
          check(
            bool,
            text,
            true,
            print_reads_back(~typed=text, term)
            && Poly.equal(unfinished_reads_back(text, term), Same_program),
          );
        },
      )
    }),
    test_case(
      "Binary expression following a signature item",
      `Quick,
      () => {
        let text = {|let x : { let a : Int  1 * "a" } = {} in x|};
        let term = Option.value_exn(Typed.read(text));
        check(
          bool,
          text,
          true,
          Exp.fast_equal(
            term,
            Option.value_exn(Typed.read(defensive_print(term))),
          ),
        );
      },
    ),
    ...known_faults @ typed_invalid_forms,
  ],
);

/* Delete one separator, leaving the text of every definition untouched.
   Compare the whole items, including type aliases and nested modules whose
   contents a projection from the outer module would not observe. */
let missing_semicolon = {
  let cases = {
    open QCheck.Gen;
    let* n = int_range(2, 5);
    let* cut = int_range(1, n - 1);
    let* items = list_size(return(n), pair(int_bound(7), int_bound(99)));
    let+ gap = oneof_list([" ", "\n  "]);
    let items =
      List.mapi(
        items,
        ~f=(i, (kind, value)) => {
          let name = Int.to_string(i);
          let rhs = Int.to_string(value);
          switch (kind) {
          | 0 => "type t" ++ name ++ " = Int"
          | 1 => "module N" ++ name ++ " = { let x = " ++ rhs ++ " }"
          | 2 => "let x" ++ name ++ " = " ++ rhs ++ " + 1"
          | 3 => "let x" ++ name ++ " = " ++ rhs ++ " 2"
          | 4 => "let x" ++ name ++ " = fun y -> y + " ++ rhs
          | 5 => "let (x" ++ name ++ ", z" ++ name ++ ") = (1, " ++ rhs ++ ")"
          | 6 => "let x" ++ name ++ " = let y = " ++ rhs ++ " in y"
          | _ => "let x" ++ name ++ " = " ++ rhs
          };
        },
      );
    let (left, right) = List.split_n(items, cut);
    let body = separator =>
      "{ "
      ++ String.concat(~sep="; ", left)
      ++ separator
      ++ gap
      ++ String.concat(~sep="; ", right)
      ++ " }";
    (body(";"), body(""));
  };
  QuickAndSlow.law(
    ~quick=4,
    ~count=150,
    "deleting a semicolon preserves every module definition",
    QCheck.make(~print=snd, cases),
    ((whole, edited)) => {
      let read = text => Option.value_exn(Typed.read(text));
      let expected = read(whole);
      let actual = read(edited);
      if (!Printed.equal.exp(expected, actual)) {
        QCheck.Test.fail_reportf(
          "Expected %s, got %s",
          defensive_print(expected),
          defensive_print(actual),
        );
      };
      true;
    },
  );
};

/* Where an operator is missing between two operands of an item of a module or a
   signature, both stay in that item when the print is read. A labeled entry of
   a signature is an item of its own, so there the holes compare as text. */
let item_gap_reads_back = text => {
  let term = Option.value_exn(Typed.read(text));
  let printed = defensive_print(term);
  let as_items =
    String.is_substring(text, ~substring="a=") ? holes_as_text : Fn.id;
  Printed.equal.exp(
    as_items(term),
    as_items(Option.value_exn(Typed.read(printed))),
  )
  || QCheck.Test.fail_reportf(
       "Read differently after printing as %s",
       printed,
     );
};

let item_gaps = {
  open QCheck.Gen;
  let digit = map(Int.to_string, int_bound(9));
  let operand =
    oneof([
      digit,
      return("y"),
      return("\"s\""),
      map(n => "f(" ++ n ++ ")", digit),
    ]);
  let entry = oneof([digit, map(n => "a=" ++ n, digit)]);
  let gap = (operand, before, after) =>
    map2((l, r) => before ++ l ++ " " ++ r ++ after, operand, operand);
  oneof([
    gap(operand, "{let x=", ",3}"),
    gap(operand, "{let x=", ";let y=2}"),
    gap(operand, "{let x=fun y -> ", ";let z=2}"),
    gap(entry, "x:{", ";let y:Int}"),
    gap(entry, "x:{let y:Int;", "}"),
  ]);
};

let tests = [
  (
    "ReadBack: item gaps",
    QuickAndSlow.law(
      ~quick=5,
      ~count=30,
      "a missing operator stays inside its item on read-back",
      QCheck.make(~print=Fn.id, item_gaps),
      item_gap_reads_back,
    ),
  ),
  ("ReadBack: module definitions", missing_semicolon),
  valid_input_tests,
  invalid_input_tests,
];
