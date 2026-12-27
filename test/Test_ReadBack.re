/* Reading text and printing what was read: the print reads back as the
   same term, and holds still. The reader and the printer together decide
   these. Printer-only tests are in Test_ExpToSegment, reader-only ones in
   Test_MakeTerm. */

open Alcotest;
open Haz3lcore;
open Language;
open ReadBack;

/* Observations belong to one run. In particular the quick sample
   must not contribute to the full law's coverage. */
let with_report = (~reset, ~report, tests) =>
  List.map(tests, ~f=((name, speed, run)) =>
    test_case(
      name,
      speed,
      () => {
        reset();
        run();
        if (Poly.equal(speed, `Slow)) {
          report();
        };
      },
    )
  );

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

/* Completion uses layout. Print over several lines so that an unfinished
   form has the same extent when the editor reads it again. */
let unfinished_reads_back = (~on_layout=ignore, typed, term) => {
  let printed =
    ExpToSegment.exp_to_segment(
      ~settings=ExpToSegment.Settings.editable(~inline=false),
      term,
    )
    |> EditingPrelude.print_seg;
  switch (Typed.read(printed)) {
  | None => QCheck.Test.fail_reportf("Unreadable: %s", printed)
  | Some(reread) =>
    Printed.equal.exp(holes_as_text(term), holes_as_text(reread))
    || (
      depends_on_layout(typed, term) || depends_on_layout(printed, reread)
    )
    && {
      on_layout();
      /* Another grouping is excused, a lost token is not. */
      typed_text_survives(~typed, printed)
      && typed_text_survives(~typed, defensive_print(reread))
      || QCheck.Test.fail_reportf(
           "Unfinished %S has lost some of it when printed as %S",
           typed,
           printed,
         );
    }
    || QCheck.Test.fail_reportf(
         "Unfinished %S changed when printed as %S",
         typed,
         printed,
       )
  };
};

let typed_invalid_forms = {
  let layout = ref(0);
  let total = ref(0);
  QuickAndSlow.law(
    ~quick=3,
    ~slow_cases=
      QCheck.pair(QCheck_Util.arb_exp_full(~size=20, ()), QCheck.nat_small),
    ~count=200,
    "ReadBack: typed invalid input prints stably and reads back",
    QCheck.pair(
      QCheck_Util.arb_exp_full(~size=3, ~fuel=2, ()),
      QCheck.nat_small,
    ),
    ((exp, seed)) => {
      incr(total);
      let text = Mistyped.text(seed, exp);
      switch (Typed.read(text)) {
      /* The reader turns an exception into None. */
      | None => QCheck.Test.fail_reportf("Typed text doesn't read: %s", text)
      | Some(term) =>
        /* Statics must not crash on it either. */
        ignore(
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term),
        );
        print_reads_back(~typed=text, term)
        && (
          !is_incomplete(term)
          || unfinished_reads_back(~on_layout=() => incr(layout), text, term)
        );
      };
    },
  )
  |> with_report(
       ~reset=
         () => {
           total := 0;
           layout := 0;
         },
       ~report=
         () =>
           Printf.printf(
             "Layout changed completion on %d/%d inputs\n%!",
             layout^,
             total^,
           ),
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
    /* The case has_split_piece exempts from print_reads_back. The stray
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
          unfinished_reads_back(text, Option.value_exn(Typed.read(text))),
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
          unfinished_reads_back(text, Option.value_exn(Typed.read(text))),
        )
      )
    ),
    ...typed_invalid_forms,
  ],
);

/* The grammar gives breadth, the stepper recursive type functions
   and constructors, the evaluator casts and quotations. Draw labels
   from programs where the type supplies them and from partial calls.
   Only count programs that statics accepts. */
let shown_programs = (~quick) => {
  open QCheck.Gen;
  let grammar = QCheck_Util.arb_exp_full(~fuel=quick ? 1 : 3, ~size=6, ());
  let named =
    map(
      ((raw, _)) => Test_LabelSoundness.without_unknowns(raw),
      Test_LabelSoundness.raw_named_by_type,
    );
  /* A type argument survives even when casts are hidden. Programs
     normally pairs these types with editor-only quotation syntax. */
  let derivation =
    map(
      sort =>
        "(typfun t -> fun $x : t -> $x)@<" ++ DrvSort.to_string(sort) ++ ">",
      oneof_list(DrvSort.all),
    );
  /* Typing the printed program dominates the cost. Even a single
     recursive definition can expand to a page with casts. */
  let small = [
    (2, derivation),
    (3, Test_Stepper_TypeNames.program(~compact=quick, ~fuel=quick ? 0 : 2)),
    (1, Test_LabelSoundness.builtin_partial_application),
    (4, map(QCheck_Util.show_core_exp, grammar.gen)),
  ];
  /* Programs draws quotation values throughout a program, including
     inside modules. Keep those editor-only forms in the sample, with
     most draws in the language shared by all three readers. */
  let evaluator = st =>
    Programs.gen(
      {
        ...Programs.running,
        quotations: Programs.percent(20, st),
      },
      st,
    );
  let programs =
    quick
      ? small
      : [(2, named), ...small]
        @ [
          (3, evaluator),
          (2, Test_LabelSoundness.program),
          (
            1,
            map(
              Test_LabelSoundness.without_unknowns,
              Test_LabelSoundness.raw_partial_application,
            ),
          ),
          (1, map(snd, Test_LabelSoundness.sums_with_hole)),
        ];
  QCheck.tup4(
    QCheck.make(~print=Fn.id, oneof_weighted(programs)),
    QCheck.bool,
    QCheck.bool,
    QCheck.bool,
  );
};

let elaborated = {
  let cases = shown_programs;
  /* Menhir must read every quotation-free print, even in quick runs.
     Also bound the share of quotations and FastParse declines over the
     full sample so the generator keeps exercising all three readers. */
  let count = 200;
  let reads = ref([]);
  let report = () => {
    let total = List.length(reads^);
    let check_rate = (parser, read) => {
      let missed = List.count(reads^, ~f=result => !read(result));
      Printf.printf("%s declined %d/%d prints\n%!", parser, missed, total);
      if (total < count || 100 * missed > 15 * total) {
        failf(
          "%s declined %d of %d prints (at least %d prints, at most 15%% declined)",
          parser,
          missed,
          total,
          count,
        );
      };
    };
    check_rate("Menhir", fst);
    check_rate("FastParse", snd);
  };
  QuickAndSlow.law(
    ~quick=16,
    ~count,
    ~slow_cases=cases(~quick=false),
    "a displayed elaboration reads back",
    cases(~quick=true),
    ((src, show_ascriptions, show_fixpoints, show_implicit_quantifiers)) => {
      let (info, elab) =
        StandaloneProgram.statics_and_elab(AtOnce.exp(src));
      QCheck.assume(List.is_empty(Test_Statics_Prelude.errors(info)));
      let result =
        elaboration_reads_back(
          ~show_ascriptions,
          ~show_fixpoints,
          ~show_implicit_quantifiers,
          elab,
        );
      reads := [result, ...reads^];
      true;
    },
  )
  |> with_report(~reset=() => reads := [], ~report);
};

/* Forms that a program may begin with, and none of the generators draws. */
let with_a_beginning = programs =>
  QCheck.Gen.(
    map2(
      (beginning, src) => beginning ++ src,
      oneof_weighted([
        (4, return("")),
        (
          4,
          oneof_list([
            "pause $e in ",
            "hide $v + $v in ",
            "debug $e in ",
            "eval $v in ",
            "pause (fun x -> $e) in ",
            "hide $e in pause $v in ",
          ]),
        ),
        (
          2,
          oneof_list([
            "theorem thm = 1 == 1 in ",
            "theorem thm = forall n -> n == n in ",
            "let deferred = undefined in ",
            "let table = [(a=1, b=\"s\"), (a=2, b=\"t\")] in ",
          ]),
        ),
      ]),
      programs,
    )
  );

/* The other switches of the display */
let other_switches = {
  open QCheck.Gen;
  let+ inline = bool
  and+ show_fn_bodies = bool
  and+ show_case_clauses = bool
  and+ show_stepper_filters = bool
  and+ project_tables = bool;
  (
    inline,
    {
      ...CoreSettings.Evaluation.init,
      show_fn_bodies,
      show_case_clauses,
      show_stepper_filters,
      project_tables,
    },
  );
};

/* THE STATES THAT ARE SHOWN. The stepper shows the elaboration and what
   each step leaves of it, the result panel the value at the end. */
type shown =
  | Result
  | After(int);

/* The program's elaboration after [n] steps, the first one offered each
   time, or fewer if there are none left. */
let rec after_steps = (n, exp) =>
  n == 0
    ? exp
    : (
      switch (
        EvaluatorStep.get_status(
          ~settings=CoreSettings.on,
          exp,
          Builtins.env_init,
        )
      ) {
      | AvailableSteps([]) => exp
      | AutoStep(step)
      | AvailableSteps([step, ..._]) =>
        switch (EvaluatorStep.take_step(step)) {
        | Some(exp) => after_steps(n - 1, exp)
        | None => exp
        }
      }
    );

let state = (shown, (info, elab)) =>
  switch (shown) {
  | Result =>
    Evaluator.evaluate(
      ~env=Builtins.env_init,
      ~eval_info=StandaloneProgram.eval_info(info),
      elab,
    )
    |> fst
  | After(n) => after_steps(n, elab)
  };

/* Bodies grow with each copy that evaluation makes, and the editor reads
   in the square of the length: leave out the largest. */
let is_large = (e: Exp.t): bool => {
  let n = ref(0);
  let _ =
    Grammar.map_exp_annotation(
      ann => {
        incr(n);
        ann;
      },
      e,
    );
  n^ > 1500;
};

let wide = (~quick) => {
  let program =
    QCheck.Gen.pair(
      with_a_beginning(
        QCheck.Gen.map(
          ((src, _, _, _)) => src,
          QCheck.gen(shown_programs(~quick)),
        ),
      ),
      other_switches,
    );
  QCheck.tup4(
    QCheck.make(
      ~print=
        ((src, (inline, evaluation))) =>
          src
          ++ "\ninline "
          ++ Bool.to_string(inline)
          ++ CoreSettings.Evaluation.show(evaluation),
      program,
    ),
    QCheck.bool,
    QCheck.bool,
    QCheck.bool,
  );
};

/* What is shown of a running program is read as the term it stands for. */
let shown_state_reads_back = (name, shown) =>
  QuickAndSlow.law(
    ~quick=4,
    ~count=100,
    ~slow_cases=QCheck.pair(wide(~quick=false), shown),
    name,
    QCheck.pair(wide(~quick=true), shown),
    (
      (
        (
          (src, (inline, evaluation)),
          show_ascriptions,
          show_fixpoints,
          show_implicit_quantifiers,
        ),
        shown,
      ),
    ) => {
      let (info, elab) =
        StandaloneProgram.statics_and_elab(AtOnce.exp(src));
      QCheck.assume(List.is_empty(Test_Statics_Prelude.errors(info)));
      let state = state(shown, (info, elab));
      QCheck.assume(!is_large(state));
      ignore(
        elaboration_reads_back(
          ~inline,
          ~evaluation,
          ~show_ascriptions,
          ~show_fixpoints,
          ~show_implicit_quantifiers,
          state,
        ),
      );
      true;
    },
  );

/* A display leaves out only what it is asked to: put the same things aside
   in the elaboration and in what is displayed of it, and they are one
   program. (The read-back law takes the word of ExpToSegment.displayed for
   what is shown, so it cannot see that too much is left out.)
   Always put aside: a cast that repeats a constructor's own type. */
let leaves_out_only =
    (~show_ascriptions, ~show_fixpoints, elab: Exp.t, shown: Exp.t): bool => {
  let rec is_constructor = (e: Exp.t) =>
    switch (e.term) {
    | Constructor(_) => true
    | TypAp(e, _)
    | Asc(e, _)
    | Parens(e) => is_constructor(e)
    | _ => false
    };
  let rec plain_pat = (continue: Pat.t => Pat.t, p: Pat.t): Pat.t =>
    switch (p.term) {
    | Asc(x, _) when !show_ascriptions => plain_pat(continue, x)
    | _ => continue(p)
    };
  let rec without_fix = (e: Exp.t) =>
    switch (e.term) {
    | FixF(_, def, _) => without_fix(def)
    | Asc(def, _) when !show_ascriptions => without_fix(def)
    | _ => e
    };
  let rec plain = (continue: Exp.t => Exp.t, e: Exp.t): Exp.t =>
    switch (e.term) {
    | Asc(x, _) when !show_ascriptions => plain(continue, x)
    | Asc(x, _) when is_constructor(x) => plain(continue, x)
    | Fun(p, body, Some(_), name) when !show_ascriptions =>
      continue({
        ...e,
        term: Fun(p, body, None, name),
      })
    | Let(p, def, body) when !show_fixpoints =>
      continue({
        ...e,
        term: Let(p, without_fix(def), body),
      })
    /* a float's negation, written as a subtraction */
    | BinOp(
        Float(Minus),
        {
          term:
            UnOp(
              Int(Minus) | Float(Minus),
              { term: Atom(Float(0.0)), _ },
            ),
          _,
        },
        x,
      ) =>
      continue({
        ...e,
        term: UnOp(Int(Minus), x),
      })
    | _ => continue(e)
    };
  let plain = e => as_read(Exp.map_term(~f_exp=plain, ~f_pat=plain_pat, e));
  /* a hidden cast still reserves the names of its types */
  let elab = Any.written_apart(Exp(elab)) |> Any.is_exp |> Option.value_exn;
  let (a, b) = (plain(elab), plain(shown));
  Printed.equal.exp(a, b);
};

let nothing_else_left_out = {
  let case = programs => QCheck.tup3(programs, QCheck.bool, QCheck.bool);
  let programs = (~quick) =>
    QCheck.make(
      ~print=Fn.id,
      QCheck.Gen.map(
        ((src, _, _, _)) => src,
        QCheck.gen(shown_programs(~quick)),
      ),
    );
  QuickAndSlow.law(
    ~quick=16,
    ~count=400,
    ~slow_cases=case(programs(~quick=false)),
    "a display leaves out only what it is asked to",
    case(programs(~quick=true)),
    ((src, show_ascriptions, show_fixpoints)) => {
      let (info, elab) =
        StandaloneProgram.statics_and_elab(AtOnce.exp(src));
      QCheck.assume(List.is_empty(Test_Statics_Prelude.errors(info)));
      let shown =
        ExpToSegment.displayed(
          ~settings={
            ...
              shown_settings(
                ~show_ascriptions,
                ~show_fixpoints,
                ~show_implicit_quantifiers=true,
                (),
              ),
            cut_types: false,
          },
          Exp(elab),
        )
        |> Any.is_exp
        |> Option.value_exn;
      leaves_out_only(~show_ascriptions, ~show_fixpoints, elab, shown)
      || QCheck.Test.fail_reportf(
           "editor: casts %b, fixpoints %b: something else is left out of\n%s",
           show_ascriptions,
           show_fixpoints,
           defensive_print(shown),
         );
    },
  );
};

let shown_states =
  shown_state_reads_back(
    "a displayed result reads back",
    QCheck.always(Result),
  )
  @ shown_state_reads_back(
      "a displayed step reads back",
      QCheck.make(
        ~print=
          fun
          | Result => "result"
          | After(n) => Int.to_string(n) ++ " steps",
        QCheck.Gen.(map(n => After(n), int_range(0, 30))),
      ),
    );

/* Delete one separator, leaving the text of every definition untouched.
   Compare the whole items, including type aliases and nested modules whose
   contents a projection from the outer module would not observe. */
let missing_semicolon = {
  let cases = {
    open QCheck.Gen;
    let* n = int_range(2, 5);
    let* cut = int_range(1, n - 1);
    let* items = list_size(return(n), pair(int_bound(4), int_bound(99)));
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

/* A missing operator stays inside its item when the editor rereads the print.
   These complete examples need no layout or hole exceptions. */
let item_gap_reads_back = text => {
  let term = Option.value_exn(Typed.read(text));
  let printed = defensive_print(term);
  Printed.equal.exp(term, Option.value_exn(Typed.read(printed)))
  || QCheck.Test.fail_reportf(
       "Read differently after printing as %s",
       printed,
     );
};

let item_gaps = {
  open QCheck.Gen;
  let* left = int_bound(9);
  let* right = int_bound(9);
  let+ (before, after) =
    oneof_list([
      ("{let x=", ",3}"),
      ("x:{", ";let y:Int}"),
      ("x:{let y:Int;", "}"),
    ]);
  before ++ Int.to_string(left) ++ " " ++ Int.to_string(right) ++ after;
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
  (
    "ReadBack: elaborated",
    [
      test_case(
        "A hidden cast also reserves its type names",
        `Quick,
        () => {
          let (_, elab) =
            StandaloneProgram.statics_and_elab(
              AtOnce.exp(
                "let f : poly t0 -> poly t1 -> t0 -> t1 -> t1 = typfun t1 -> fun x -> fun y -> y in f",
              ),
            );
          ignore(
            elaboration_reads_back(
              ~show_ascriptions=false,
              ~show_fixpoints=false,
              ~show_implicit_quantifiers=false,
              elab,
            ),
          );
        },
      ),
      test_case(
        "Hiding consecutive casts keeps the written pattern",
        `Quick,
        () => {
          let ty = Typ.fresh(Atom(Int));
          let cast = p => StaticsBase.ascribe_pat(Ctx.empty, p, ty);
          let written = Pat.fresh(Asc(Pat.fresh(Var("x")), ty));
          let stripped =
            StaticsBase.without_inserted_casts(cast(cast(written)));
          check(
            bool,
            "only the written ascription remains",
            true,
            Pat.equal(written, stripped),
          );
        },
      ),
      /* Elaboration flattens signatures to products. Exercise the display
         before that happens, while the signature still has a pattern. */
      test_case(
        "A signature keeps its field type when casts are hidden", `Quick, () =>
        ignore(
          elaboration_reads_back(
            ~show_ascriptions=false,
            ~show_fixpoints=false,
            ~show_implicit_quantifiers=false,
            AtOnce.exp("(typfun t -> 1)@<{ let a : Int }>"),
          ),
        )
      ),
      ...elaborated @ shown_states @ nothing_else_left_out,
    ],
  ),
];
