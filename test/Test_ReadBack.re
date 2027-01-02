/* The first print keeps the words in order, even for unfinished input.
   The tests below also ask when a print reads back as the same term and
   holds still. Printer-only tests are in Test_ExpToSegment, reader-only
   ones in Test_MakeTerm. */

open Alcotest;
open Haz3lcore;
open Language;
open ReadBack;

let rec same_words = (typed, printed) =>
  switch (typed, printed) {
  | ([a, ...xs], [b, ...ys]) when String.equal(a, b) => same_words(xs, ys)
  /* A form that waits for the start of a symbol takes it: the first `=` of `===`
     ends the name in `{ type t === 1 }`. */
  | ([a, ...xs], [b, ...ys])
      when
        Token.is_potential_operator(a)
        && !String.is_empty(b)
        && String.is_prefix(a, ~prefix=b) =>
    same_words([String.drop_prefix(a, String.length(b)), ...xs], ys)
  | ([], []) => true
  | _ => false
  };

/* The first print keeps every word in order, even in an unfinished program. */
let keeps_words = keeps(~same=same_words);

let check_words = typed => {
  let printed =
    switch (reprint(typed)) {
    | None => QCheck.Test.fail_reportf("No first print for: %s", typed)
    | Some(printed) => printed
    };
  keeps_words(typed, printed)
  || QCheck.Test.fail_reportf(
       "The first print lost or changed tokens.\nTyped: %s\nPrinted: %s",
       typed,
       printed,
     );
};

let first_print =
  QuickAndSlow.law(
    ~quick=4,
    ~count=200,
    ~slow_cases=Mistyped.programs(~size=20, ()),
    "ReadBack: the first print keeps every word in order",
    Mistyped.programs(~size=3, ~fuel=2, ()),
    check_words,
  );

let cut_symbols =
  List.map(
    ~f=
      typed =>
        test_case("the first print keeps every word, " ++ typed, `Quick, () =>
          check(bool, typed, true, check_words(typed))
        ),
    ["{ type t === 1 }", "type { module x : === y = 1 }"],
  );

/* Programs with a few tokens changed, left out or put in (Mistyped). Of a
   finished one all of print_reads_back holds. Unfinished ones have no such
   rule yet: a few still change at the third print, or read as another term when
   printed over several lines. So these two are counted, and a full run fails if more than those few do. */
let typed_invalid_forms = {
  let finished = QuickAndSlow.aim(~minimum=80, "finished");
  let still =
    QuickAndSlow.aim(~minimum=196, "hold still from the second print on");
  let over_lines =
    QuickAndSlow.aim(~minimum=190, "finished or the same term over lines");
  let argument =
    QuickAndSlow.aim(~maximum=6, "excused, a paren after a hole's piece");
  let count = (aim, holds) =>
    if (holds) {
      QuickAndSlow.reach(aim);
    };
  QuickAndSlow.law(
    ~quick=2,
    ~slow_cases=
      QCheck.pair(QCheck_Util.arb_exp_full(~size=20, ()), QCheck.nat_small),
    ~count=200,
    ~aims=[finished, still, over_lines, argument],
    "ReadBack: typed invalid input prints stably and reads back",
    QCheck.pair(
      QCheck_Util.arb_exp_full(~size=3, ~fuel=2, ()),
      QCheck.nat_small,
    ),
    ((exp, seed)) => {
      let typed = Mistyped.text(seed, exp);
      switch (Typed.read(typed)) {
      /* The reader turns an exception into None. */
      | None => QCheck.Test.fail_reportf("Typed text doesn't read: %s", typed)
      | Some(term) =>
        /* Statics must not crash on it either. */
        ignore(
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term),
        );
        let is_finished = !is_incomplete(term);
        let p = prints(term);
        count(finished, is_finished);
        count(still, holds_still(p));
        count(over_lines, is_finished || same_term_over_lines(term));
        count(argument, is_finished && p.argument_after_hole);
        check_prints(~typed, p);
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
      ~ctx=ExpToSegment.in_scope_everywhere,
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

/* Two or three strings, labels and comments, typed without a space. */
let quoted_pieces: list(list(string)) = {
  let pieces = ["\"s\"", "\"\"", "`a`", "#(c)#"];
  let followed = rests =>
    List.concat_map(pieces, ~f=piece =>
      List.map(rests, ~f=List.cons(piece))
    );
  let two = followed(List.map(pieces, ~f=List.return));
  two @ followed(two);
};

/* A quote typed after a closed string, label or comment opens the next one: the
   program is the one with spaces between them, and no character is lost. */
let side_by_side_as_apart = (pieces: list(string)): bool => {
  let typed = text => Option.value_exn(Parser.to_zipper(text, ~root=Exp));
  let term = z => MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let text = String.concat(pieces);
  let (joined, apart) = (
    typed(text),
    typed(String.concat(~sep=" ", pieces)),
  );
  let shown =
    Printer.of_zipper(~holes="", joined)
    |> String.filter(~f=c => !Char.is_whitespace(c));
  Printed.equal.exp(term(joined), term(apart)) && String.equal(shown, text);
};

/* The program is the same however the print breaks its lines. */
let keeps_its_grouping = (typed: string): unit => {
  let term = Option.value_exn(Typed.read(typed));
  check(
    bool,
    typed,
    true,
    check_prints(~typed, prints(term)) && same_term_over_lines(term),
  );
};

let separators =
  List.map(
    [
      ("{a;``b}", "{``;ab}", false),
      ("{a;``}", "{a``;}", false),
      ("{a``;}", "{a;``}", false),
      ("1;2", "12", false),
      ("{let x=1+\n2}", "{let x=1;+2}", false),
      ("1\n2", "1;2", false),
      ("{let x=1 2}", "{let x=1;2}", false),
      ("{a b}", "{a;b}", false),
      ("{a\nb}", "{a;;b}", false),
      ("{a;b\nc}", "{a b;c}", false),
      ("1;2", "1`;`2", false),
      /* A break between items, including one moved by bracket completion. */
      ("{a;{b\nc}}", "{a;{b;c}}", true),
      ("1:{let x:Int\nlet y:Int}", "1:{let x:Int;let y:Int}", true),
      ("^^fold({a\nb})", "^^fold({a;b})", true),
      ("{[c\na}", "{[c;a}", true),
      /* Recovery splits a multihole into two items on the same line. */
      ("{let x=9:w SInt}", "{let x=9:w;SInt}", true),
      ("1:{let w x}", "1:{let w;x}", true),
    ],
    ~f=((typed, printed, kept)) =>
    test_case(
      Printf.sprintf("separators in %S and %S", typed, printed),
      `Quick,
      () => {
        check(bool, "characters", kept, keeps_the_text(typed, printed));
        check(bool, "words", kept, keeps_words(typed, printed));
      },
    )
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
        Some("module M = { x === y } in 2"),
        defensive_reprint("module M = { x === y } in 2"),
      )
    ),
    test_case("An operator item followed by another", `Slow, () =>
      check(
        option(string),
        "reprinted",
        Some("module M = { x === y; 3 } in 2"),
        defensive_reprint("module M = { x === y; 3 } in 2"),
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
            | Some({ term: TyAlias(_, ty, _), _ })
                when
                  switch (Language.Typ.written_term(ty)) {
                  | Sum(ts) => has_variant_a(ts)
                  | _ => false
                  } =>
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
          "fun (a === = _) -> 1",
          "fun (a + = _) -> 1",
          "fun (x :: = y) -> 1",
          "theorem (_ === = _, _) = x in x",
          "1 : === (poly\ny -> Int)",
          "fun x : Int === Bool -> x",
          "case x | A === B => 1 end",
          "forall _ : === () -> x",
          "let x : === () = 1 in 1",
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
    test_case(
      "A hole keeps what is inside quotes",
      `Quick,
      () => {
        let read = text => Option.value_exn(Typed.read(text));
        List.iter(
          [
            ({|1 "a(b"|}, {|1 "ab"|}),
            ({|1 "a  b"|}, {|1 "a b"|}),
            ({|1 "a ? b"|}, {|1 "a b"|}),
            ({|1 "a;#c#b"|}, {|1 "ab"|}),
            ("1 `a(b`", "1 `ab`"),
          ],
          ~f=((a, b)) => {
            check(
              bool,
              "same reading: " ++ a,
              false,
              same_reading(read(a), read(b)),
            );
            check(bool, "same text: " ++ a, false, keeps_the_text(a, b));
          },
        );
      },
    ),
    test_case("An implicit operand reads like a written hole", `Slow, () =>
      List.iter(
        [
          ("fun (a === = _) -> 1", "fun (a === ? = _) -> 1"),
          ("fun (a + = _) -> 1", "fun (a + ? = _) -> 1"),
          ("1 : === (poly y -> Int)", "1 : ? === (poly y -> Int)"),
        ],
        ~f=((implicit, written)) =>
        check(
          bool,
          implicit ++ " reads as " ++ written,
          true,
          same_reading(
            Option.value_exn(Typed.read(implicit)),
            Option.value_exn(Typed.read(written)),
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
    /* A type the reader splits out still belongs after the ascription.
       Putting it after a semicolon would make it a constructor. */
    test_case(
      "A type split out of a module item reads back as a type",
      `Quick,
      () => {
        let typed = "{ let x = 9 : w SInt }";
        let printed = Option.value_exn(reprint(typed));
        List.iter([typed, printed], ~f=text =>
          check(
            bool,
            text,
            true,
            switch (Option.value_exn(Typed.read(text)).term) {
            | Module([
                { term: ModLet(_), _ },
                { term: ModExp({ term: MultiHole([Typ(_)]), _ }), _ },
              ]) =>
              true
            | _ => false
            },
          )
        );
        List.iter(
          [
            typed,
            "{ let x = 9 : w SInt; let y = x }",
            "{ let x = 1 : Int ? }",
            "1 : { a x === = () }",
          ],
          ~f=text => {
            let term = Option.value_exn(Typed.read(text));
            check(
              bool,
              text,
              true,
              !is_incomplete(term)
              && check_prints(~typed=text, prints(term))
              && same_term_over_lines(term),
            );
          },
        );
      },
    ),
    /* The stray `w` leaves `SInt` outside the ascription's type; the hole
       joining the item and `SInt` is split so that `x` still binds, and `SInt`,
       a type, is an item of its own. The print writes no `;` between two items
       of one line, so it is split alike when it is read. */
    test_case(
      "A type split out of a module item reads back as that type",
      `Slow,
      () => {
        let split = (text: string): bool =>
          switch (Option.value_exn(Typed.read(text)).term) {
          | Module([
              { term: ModLet(_), _ },
              { term: ModExp({ term: MultiHole([Typ(_)]), _ }), _ },
            ]) =>
            true
          | _ => false
          };
        let typed = "{ let x = 9 : w SInt }";
        let printed = Option.value_exn(reprint(typed));
        check(bool, "the type is an item of its own", true, split(typed));
        check(string, "its print", "{ let x = 9:w  SInt }", printed);
        check(bool, "the print reads back alike", true, split(printed));
        check(
          option(string),
          "the print prints itself",
          Some(printed),
          reprint(printed),
        );
      },
    ),
    /* An operator the grammar doesn't know stays in the text whatever the
       sorts of its operands (an expression hole before it and a type after
       it, in `use === rec …`). */
    test_case("An unknown operator keeps its token", `Slow, () =>
      List.iter(
        [
          "use === rec y -> 7 Nat in ()",
          "use === Int in ()",
          "1 : === Int",
          "1 : Int === Bool",
          "x : y === 1",
          "type a === b = Int in 1",
          "1 : (poly ? === -> ())",
        ],
        ~f=text =>
        check_kept((text, "==="))
      )
    ),
    /* Among a module's or a signature's items too, and in a module's name:
       a hole made of an operator is one item, where one of juxtaposed
       pieces is split into items (`{ let w x }` in a signature). They print
       with no `;` that nobody typed, and are split alike when read. */
    test_case(
      "An unknown operator among signature items keeps its token", `Slow, () =>
      List.iter(
        [
          ("1 : { a === b; let x }", "a === b; let x"),
          ("1 : { let a; === b }", "=== b"),
          ("1 : { a; b === c; d }", "a; b === c; d"),
          ("1 : { truetype\n? =\nFloat; let x }", "? = Float"),
          /* The gap is itself written on one line. Only a line
             break prints as a semicolon. */
          ("1 : { let w x }", "let w  x"),
          ("1 : { let w\nx }", "let w; x"),
        ],
        ~f=check_kept,
      )
    ),
    /* Check the whole text on both prints, even for the unfinished binding. */
    test_case(
      "Incomplete and split module items print stably",
      `Quick,
      () => {
        let theorem = "{ let x = 1; theorem p }";
        check_reprint((theorem, theorem));
        check_reprint(("{ let x = 1\ntheorem p }", theorem));
        check_reprint((
          "type S = { let x : Int\ntheorem p } in 1",
          "type S = { let x:Int; theorem p } in 1",
        ));
        let binding = "{ type t = Int === let b = 2 }";
        check_reprint((binding, binding));
        check_reprint((
          "{ type !== ^_^ = SInt\n? }",
          "{ type ? !== ^_^ = SInt; ? }",
        ));
      },
    ),
    test_case(
      "A missing semicolon leaves a gap and preserves projections",
      `Quick,
      () => {
        let check_result = (src, expected) => {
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
          check(string, src, expected, defensive_print(result));
        };
        check_result(
          "module M = { let x = 10\nlet y = 3 } in (M.x, M.y)",
          "(10, 3)",
        );
        check_result("module M = { let x = 1\ntest x == 1 end } in M.x", "1");
      },
    ),
    test_case("An unknown operator in a module stays in its item", `Slow, () =>
      List.iter(
        [
          ("{ module M !== N = 1 }", "M !== N"),
          ("{ module !== N = 1 }", "!== N"),
        ],
        ~f=check_kept,
      )
    ),
    test_case(
      "A stray hole or invalid token becomes a separate item", `Slow, () =>
      List.iter(
        [
          ("{ module B = w ? }", "module B = w  ?"),
          ("{ module B = w\n? }", "module B = w; ?"),
          ("{ let x = 1 ^w^ }", "let x = 1  ^w^"),
          ("{ let x = 1\n^w^ }", "let x = 1; ^w^"),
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
          let keywords = text => {
            let t = String.tr(text, ~target='\n', ~replacement=' ');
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
          };
          check(
            option(int),
            "keywords in the reprint of " ++ text,
            Some(keywords(text)),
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
    test_case("A list in a type hole reprints as it was written", `Slow, () =>
      List.iter(
        ["x:(b || [1, 2])", "x:(b || [(1, 2)])"],
        ~f=text => {
          check(option(string), "reprint", Some(text), reprint(text));
          check(
            bool,
            "reads back",
            true,
            same_print(prints(Option.value_exn(Typed.read(text)))),
          );
        },
      )
    ),
    /* `Void` is a sum with no `+`, so it gets no parentheses, which would be
       the arguments of the type before it. */
    test_case("Void stays a piece of its own", `Quick, () =>
      List.iter(["x:a  Void", "x:a  Void  b"], ~f=text =>
        check_kept((text, text))
      )
    ),
    /* Parentheses after a type's name are its parameters. */
    test_case("A type without its = gets no parentheses", `Quick, () =>
      List.iter(
        ["{ type t  x:Bool", "{ type t  1:Bool", "1:{ type t  x:Bool"],
        ~f=text =>
        check(option(string), "reprint", Some(text), reprint(text))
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
          "(1 + x) === 2",
          "1 === (x + 2)",
          "(f(x)) === (y.a)",
          "(- x) === 1",
          /* a type's and a pattern's operands likewise */
          "1 : (Int -> Bool) === Int",
          "1 : Int === (Bool -> Int)",
          "1 : ([Int] -> Bool) === (+ A + B)",
          "let (x :: y) === z = 1 in 2",
          "let z === (x :: y) = 1 in 2",
          "fun (C(x) === (y : Int)) -> 1",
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
            "1 + (x === 2)",
            "x === y",
            "(x === y)(z)",
            "1 === - x",
            "1 === ! y",
          ],
          ~f=text =>
          check(option(string), text, Some(text), reprint(text))
        );
        /* A prefix operator on the right ends a type as it stands, and
           wouldn't inside parens. */
        check(
          bool,
          "(^_^:Int ===; ! ^y)",
          true,
          print_reads_back(
            Option.value_exn(Typed.read("(^_^:Int ===; ! ^y)")),
          ),
        );
      },
    ),
    test_case(
      "Quoted pieces side by side read as with spaces between", `Quick, () =>
      List.iter(quoted_pieces, ~f=pieces =>
        check(
          bool,
          String.concat(pieces),
          true,
          side_by_side_as_apart(pieces),
        )
      )
    ),
    test_case("A form of another sort keeps its delimiters", `Quick, () =>
      List.iter(
        [
          "{ 5; let a = 1 ) }",
          "{ type t = Int; module M = ) x }",
          "typfun (x @< Int >) -> 1",
          "case 0 | x@<a> | _ => 1 => 2 end",
          "case 0 | `x` @< ? > | _ => y@<a, b> => 2 end",
          "type T(if a then b else c) = Int in 1",
          "use\npoly x -> Int\ntrue",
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
    test_case("Unfinished programs hold still when printed", `Quick, () =>
      List.iter(
        [
          /* a hole for the missing `=` joined the pattern */
          "theorem x y _; _",
          "case\nlet| =>",
          "let (} in 1",
          /* a line break came and went */
          "use Void Int)_",
          "forall [d, _]?)\ny",
          "case\nx| => type\ny",
          "case\n^b:Float\n  let\n  |",
          /* A signature item in the unfinished expression's body. */
          "1 : { p let\nmodule\nN }",
          "1 : { p type\n#(c)# let _ }",
          /* parentheses were added */
          "typfun (x.(y)) -> 1",
        ],
        ~f=typed => {
          let p = prints(Option.value_exn(Typed.read(typed)));
          check(
            bool,
            typed ++ " printed as " ++ p.first,
            true,
            keeps_words(typed, p.first),
          );
          check(bool, typed, true, holds_still(p));
        },
      )
    ),
    test_case(
      "A definition stays out of its pattern's unclosed paren", `Quick, () =>
      check(
        bool,
        "let (, a line break, y in 1",
        true,
        same_term_over_lines(Option.value_exn(Typed.read("let (\ny in 1"))),
      )
    ),
    /* Commas between type binders where no form takes a list of them. */
    test_case("A list of type binders in a hole keeps its commas", `Slow, () =>
      List.iter(
        [
          "type A === (a, b) = Int in 1",
          "type A === (a, b, c) = Int in 1",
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
          ("1 : w { x } + 2", "1:w  { x } + 2"),
          ("1 : w { x; y } + 2", "1:w  { x; y } + 2"),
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
        check(bool, printed, true, keeps_the_text(typed, printed));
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
      check_kept(("type T = + A === (Int) + B in 1", "==="))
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
        check_reprint(("case x ( | a => 1 end", "case x( | a => 1 end"));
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
              Asc(Exp.fresh(EmptyHole), Typ.fresh(Sig(Open([sig_let])))),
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
    test_case("An unfinished program is the same over lines", `Quick, () =>
      List.iter(
        [
          "x )\ny ) != z",
          "fun x -> (a, b) = b, c\n)",
          "{ 7 type ? x;\nx; 1 }",
          "type y = (rec a () () in 1",
          "(() zz@<()>\n==. ()",
        ],
        ~f=text =>
        check(
          bool,
          text,
          true,
          same_term_over_lines(Option.value_exn(Typed.read(text))),
        )
      )
    ),
    test_case(
      "An expression in the place of a binder keeps its keywords", `Quick, () =>
      List.iter(
        [
          ("typfun (test x end) -> x", "test"),
          ("typfun (theorem x = 1 in x) -> x", "theorem"),
          ("module test x end = 1 in 1", "test"),
        ],
        ~f=check_kept,
      )
    ),
    test_case("A missing equals before a module body", `Quick, () =>
      List.iter(
        [
          "module : a { let =",
          "module : a { let = 1",
          "module x:() {let x=1} in x",
          "module x:() {module x=?} in x",
          "module x:() {let `x` === = ()} in x",
          "module:a{let x == b = 1}",
          "module:a{let x == b = 1 in b}",
        ],
        ~f=text =>
        check(
          bool,
          text,
          true,
          same_term_over_lines(Option.value_exn(Typed.read(text))),
        )
      )
    ),
    test_case(
      "The name of a module's item keeps a symbol that starts with =",
      `Quick,
      () =>
      List.iter(
        [
          "{ \"s\" let x === = 1 }",
          "{ \"s\" type t === = Int }",
          "{ \"s\" module x : Int === = 1 }",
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
    test_case("Items after a type without its = keep their let", `Quick, () =>
      check(
        option(string),
        "printed",
        Some("type T  { let x; let y } in 1"),
        reprint("type T { let x; let y } in 1"),
      )
    ),
    test_case(
      "A missing opener keeps the form word apart from its child", `Quick, () =>
      List.iter(
        [
          "theorem x ) = 1 in 2",
          "theorem w _ )(x):Int = (_ @ ^_^) @< Nat > in\n_\n+\n( ===h)",
          "let x ) = 1 in 2",
          "proof_object x ) end",
          "x : proof_of y ) end",
        ],
        ~f=typed => {
          check(bool, typed, true, check_words(typed));
          check(
            bool,
            "the same term over lines: " ++ typed,
            true,
            same_term_over_lines(Option.value_exn(Typed.read(typed))),
          );
        },
      )
    ),
    test_case(
      "An unfinished expression after a gap in a signature stays an expression",
      `Quick,
      () =>
      List.iter(
        ["y : {let (_ = _) let", "y : {let x let y", "y : {let x module N"],
        ~f=typed => {
          let term = Option.value_exn(Typed.read(typed));
          check(
            bool,
            typed,
            true,
            check_prints(~typed, prints(term)) && same_term_over_lines(term),
          );
        },
      )
    ),
    test_case("Unfinished programs keep their grouping", `Quick, () =>
      List.iter(
        [
          /* The next line stays apart from an unfinished item. */
          "x : w {type\n(?) Void",
          "1 * if x ) then 1 else 2",
          "1 : { let x == b = 1 }",
          "x:{type t; let x : Int}",
        ]
        @ QuickAndSlow.in_full_run([
            "x : w {let\n(?) Void",
            "x : w {module\n(?) Void",
            "() w : {module\nx : ()",
            "(type A = { let _ ===; type o = Void; let _ } in 1",
            "x \"a\nb\"",
            "1 * let x = 2 ) in 3",
            "1 * let ) = 2",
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
            /* The items of a signature keep their pieces. */
            {|x:{module x:"s"(x)}|},
            "x:{module M y x : Int}",
            "x:{module === x : ?}",
            "x:{poly a -> a; let y : Int}",
            "x:{rec a -> {let a = 1}}",
            "x:{let x poly; let y : Int}",
            "x:{type ^_^; let y : Bool}",
            "x:{type 1; type T = Int}",
            "{type ^_^; let x = 0}",
            "x:{module _ : Int ()}",
            "x:{module $_$ : Int () ()}",
            "x:{module M : Int () ()}",
            "x:{module x $_$ : (x=Int)}",
            "x:{module M rec a -> b}",
            "x:{module x !}",
            "x:{let x !}",
            "1 : { let x == b = 1; let y : Int }",
            "x:{type t=x !}",
            {|let x : { let a : Int  1 * "a" } = {} in x|},
          ]),
        ~f=keeps_its_grouping,
      )
    ),
    test_case(
      "A projection closes type arguments, a comparison does not",
      `Quick,
      () => {
        check(
          bool,
          "projection",
          true,
          check_words("x\n: w Make@<Bool> .T"),
        );
        check(
          bool,
          "nested",
          true,
          keeps_words("f@<M@<T> .X> .y", "f@<M@<T>.X>.y"),
        );
        check(bool, "comparison", false, keeps_words("x > . y", "x >. y"));
      },
    ),
    ...List.concat([cut_symbols, first_print, typed_invalid_forms]),
  ],
);

/* Jump to the separator itself. A character walk can stop early at a
   missing operator inside another item. */
let delete_separator = (left, right) => {
  let z = Test_Editing.parse_text(left ++ ";" ++ right);
  let semis = z => EditingPrelude.find_tiles(Tile.is_semi, Zipper.zip(z));
  let before = semis(z);
  let separator =
    List.nth_exn(before, String.count(left, ~f=c => Char.equal(c, ';')));
  let at_cut =
    Option.value_exn(Move.jump_to_side_of_id(Right, z, separator.id));
  let edited =
    Test_Editing.perform(at_cut, [Destruct(Local(Left, ByChar))]);
  check(
    int,
    "one semicolon deleted",
    List.length(before) - 1,
    List.length(semis(edited)),
  );
  (z, edited);
};

/* Deleting the semicolon preserves every item, both in the editor and
   when the edited text is read afresh. Compare even the unprojected items. */
let same_items = (~print=false, (left, right)) => {
  let (z, edited) = delete_separator(left, right);
  let term = z => MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let expected = term(z);
  let same = (how, actual) =>
    Printed.equal.exp(expected, actual)
    || QCheck.Test.fail_reportf(
         "%s: expected %s, got %s",
         how,
         defensive_print(expected),
         defensive_print(actual),
       );
  let reread = Option.value_exn(Typed.read(left ++ right));
  same("backspace", term(edited))
  && same("reread", reread)
  && (!print || print_reads_back(reread));
};

let module_definition = (i, (kind, value)) => {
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
};

/* On one line only declarations have an unambiguous boundary. Across lines
   draw all kinds of items. A leading parenthesis can instead become the
   previous expression's argument, leaving no gap to recover. */
let semicolon_cases = {
  open QCheck.Gen;
  let expressions = [
    "``",
    "test true end",
    "f(1)",
    "2",
    "use Int in 1",
    "let x = 1 in x",
    "type T = Int in 1",
    "module N = {} in N",
  ];
  let* n = int_range(2, 5);
  let* cut = int_range(1, n - 1);
  let* gap =
    oneof_list(["\n", "\n  ", " #(before)#\n ", "\n#(after)# ", "\n\n"]);
  let* definitions =
    list_size(return(n), pair(int_bound(7), int_bound(99)));
  let definitions = List.mapi(definitions, ~f=module_definition);
  let rows = (prefix, choices) => {
    let* left = list_size(return(cut), oneof_list(choices));
    let* first =
      oneof_list(
        List.filter(choices, ~f=m => !String.is_prefix(m, ~prefix="(")),
      );
    let+ rest = list_size(return(n - cut - 1), oneof_list(choices));
    (prefix, gap, left @ [first, ...rest]);
  };
  let+ (prefix, gap, items) =
    oneof([
      return(("", " ", definitions)),
      rows("1 : ", Test_ModulePrinting.signature_items),
      rows(
        "",
        expressions @ Test_ModulePrinting.module_members @ definitions,
      ),
      rows("", expressions @ definitions),
    ]);
  let (left, right) = List.split_n(items, cut);
  (
    prefix ++ "{ " ++ String.concat(~sep="; ", left),
    gap ++ String.concat(~sep="; ", right) ++ " }",
  );
};

/* The same separator may be restored when missing but never dropped when written. */
let keeps_separator = ((left, right)) => {
  let written = left ++ ";" ++ right;
  let missing = left ++ right;
  let check = keeps => keeps(missing, written) && !keeps(written, missing);
  check(keeps_the_text) && check(keeps_words);
};

let item_pairs =
  QCheck.make(~print=((l, r)) => l ++ ";¦" ++ r, semicolon_cases);

let separator_law =
  QuickAndSlow.law(
    ~quick=2,
    ~count=150,
    "a print can restore an item separator but cannot lose it",
    item_pairs,
    keeps_separator,
  );

let missing_semicolon =
  [
    /* Keep examples of both separators in a quick run. Exercise the
       Cartesian products of declarations and following forms below. */
    test_case(
      "Neighboring declarations and fresh lines preserve the printed items",
      `Quick,
      () =>
      List.iter(
        [
          ("type S = { type T", " let y : Bool } in 1"),
          ("type S = { module M : {}", " type U } in 1"),
          ("1 : { type T = w", "\nrec u -> Int }"),
          ("1 : { module M : w", "\n{ let x : Int } }"),
          ("{ type T = w", "\nabs u -> u }"),
        ],
        ~f=((left, right) as pair) =>
        check(bool, left ++ right, true, same_items(~print=true, pair))
      )
    ),
    test_case(
      "A declaration begins a signature item on the same line", `Slow, () =>
      List.iter(
        [
          "let x : Int",
          "type T = Int",
          "module M : {}",
          "let z:Int; let x:Int",
          "type T",
          "type T\nlet x:Int",
        ],
        ~f=before =>
        List.iter(
          ["let y : Bool", "type U = Bool", "module N : {}", "type U"],
          ~f=after => {
            let left = "type S = { " ++ before;
            let right = " " ++ after ++ " } in 1";
            check(bool, left ++ right, true, same_items((left, right)));
          },
        )
      )
    ),
    test_case(
      "A fresh line has the same forms as after a semicolon", `Slow, () =>
      List.iter(
        [
          "rec u -> Int",
          "poly u -> u",
          "abs u -> u",
          "rec ^o^ -> Void",
          "{ let x : Int }",
        ],
        ~f=rhs =>
        List.iter(
          [
            "1 : { type T = w",
            "1 : { let x : w",
            "1 : { module M : w",
            "{ type T = w",
          ],
          ~f=left => {
            let right = "\n" ++ rhs ++ " }";
            check(
              bool,
              left ++ right,
              true,
              same_items(~print=true, (left, right)),
            );
          },
        )
      )
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=150,
      "deleting a semicolon preserves module and signature items",
      item_pairs,
      pair =>
      same_items(pair)
    );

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
  ("ReadBack: separators", separators @ separator_law),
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
  (
    "ReadBack: narrowed exceptions",
    [
      test_case(
        "ReadBack.characters keeps blanks and punctuation inside string literals",
        `Quick,
        () => {
          check(
            bool,
            "space inside string matters",
            false,
            keeps_the_text({|"hello world"|}, {|"helloworld"|}),
          );
          check(
            bool,
            "punctuation inside string matters",
            false,
            keeps_the_text({|"a (b)? ; #c#"|}, {|"ab"|}),
          );
          check(
            bool,
            "outside blanks still ignored while string stays intact",
            true,
            keeps_the_text(
              {|let x = "a (b)? ; #c#" in (x)|},
              {|let x="a (b)? ; #c#" in x|},
            ),
          );
          check(
            bool,
            "quote inside a backtick label does not open a string literal",
            true,
            keeps_the_text(
              "{let ) (\n`a\"b`\"s\"\n= _}",
              "{ let)(\n`a\"b`  \"s\"=_ }",
            ),
          );
        },
      ),
      test_case(
        "same_outside_argument_holes still catches changes outside the excused hole",
        `Quick,
        () => {
          let ok_a =
            Option.value_exn(Typed.read("let x = 1 + 2 in w (1, 2)"));
          let ok_b =
            Option.value_exn(Typed.read("let x = 1 + 2 in w(1, 2)"));
          let bad_b =
            Option.value_exn(Typed.read("let x = 1 * 2 in w(1, 2)"));
          /* Build an explicit MultiHole [w, (1, 2)] as evaluation produces. */
          let with_argument_hole = input =>
            Exp.map_term(
              ~f_exp=
                (continue, e) =>
                  switch (e.term) {
                  | Ap(Forward, { term: Var("w"), _ } as f, arg) =>
                    Exp.fresh(MultiHole([Exp(f), Exp(arg)]))
                  /* Only w marks the hole. Walk every other expression
                     unchanged to keep its spelling in the comparison. */
                  | _ => continue(e)
                  },
              input,
            );
          let with_hole = with_argument_hole(ok_a);
          check(
            bool,
            "unchanged sibling passes",
            true,
            same_outside_argument_holes(with_hole, ok_b),
          );
          check(
            bool,
            "broken sibling outside hole is caught",
            false,
            same_outside_argument_holes(with_hole, bad_b),
          );
          let nullary_a = Option.value_exn(Typed.read("(w (1, 2), f())"));
          let unit_b = Option.value_exn(Typed.read("(w(1, 2), f(()))"));
          let nullary_with_hole = with_argument_hole(nullary_a);
          check(
            bool,
            "nullary application vs explicit unit argument is caught",
            false,
            same_outside_argument_holes(nullary_with_hole, unit_b),
          );
        },
      ),
      test_case(
        "reported programs hold still from the second print on", `Quick, () =>
        List.iter(
          [
            "1 : poly a -> 1 : 2() 3",
            "1:{p;\nlet,\nlet,\nx",
            "use x y)z",
            "{7 type x; x}",
            "\"a\nb\"",
          ],
          ~f=src => {
            let term = Option.value_exn(Typed.read(src));
            let p = prints(term);
            check(
              bool,
              src ++ " keeps the text",
              true,
              keeps_the_text(src, p.first),
            );
            check(
              bool,
              src ++ " holds still from second print",
              true,
              holds_still(p),
            );
          },
        )
      ),
    ],
  ),
  ("ReadBack: module and signature items", missing_semicolon),
  valid_input_tests,
  invalid_input_tests,
];
