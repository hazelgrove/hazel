open Alcotest;
open Haz3lcore;

let format = z => Test_Editing.perform(z, [Format(Pretty)]);
let read = z => MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
let text = z => Printer.of_segment(~holes="", MakeTerm.semantic_source(z));

/* Cmd-S never adds or removes parentheses. Even the extent of an
   unfinished pair matters: (1) beside 2 and (1 beside 2) differ only in
   where that pair closes. */
let same = Language.Equality.syntactic.exp;

let example = (~auto_indent=true, ~expected, name, input) =>
  test_case(
    name,
    `Quick,
    () => {
      let z =
        Settle.type_text(
          ~auto_indent,
          Token.to_list(input),
          Zipper.init(),
          ~root=Exp,
        )
        |> Option.value_exn;
      let pretty = format(z);
      check(bool, "same reading", true, same(read(z), read(pretty)));
      check(string, "text", expected, text(pretty));
      check(string, "stable", text(pretty), text(format(pretty)));
    },
  );

/* These unfinished forms end at a flush expression. Exercise the same
   boundary in a tile child, including the body of a hanging function. */
let unfinished = {
  open QCheck.Gen;
  let atom = oneof_list(["1", "2", "x", "true", "foo"]);
  let* a = atom;
  let* b = atom;
  let* next = atom;
  let* (open_, close) =
    oneof_list([
      ("", ""),
      ("(", ")"),
      ("[", "]"),
      ("let v = ", " in v"),
      ("let f = fun x -> ", " in f"),
      ("let f = fun x -> ", ""),
    ]);
  let* start =
    Test_Printed.Law.unfinished_start(
      ~outer=open_,
      pure(["x"]),
      pure(["1"]),
    );
  let prefix = String.concat(~sep=" ", start) ++ " ";
  let* gap = oneof_list(["\n", "\n\n"]);
  let+ n = int_range(2, 5);
  open_
  ++ prefix
  ++ a
  ++ String.make(n, ' ')
  ++ "+   "
  ++ b
  ++ gap
  ++ next
  ++ close;
};

/* When the second element wraps it must stay inside the unfinished
   list or call, even after a prefix or infix operator. */
let wrapped_items = {
  open QCheck.Gen;
  let* start = oneof_list(["[", "fun x -> fun y -> map(", "ys |> map("]);
  let+ n = int_range(40, 60);
  "let xs = "
  ++ start
  ++ String.make(n, 'a')
  ++ ",    "
  ++ String.make(n, 'b')
  ++ " in xs";
};

/* A row occupied by an editor hole is not blank. */
let marked_text = seg =>
  Printer.of_segment(~holes="?", ~concave_holes="~", seg);

let progress = {
  let cases = QCheck.make(~print=Printf.sprintf("%S"));
  QuickAndSlow.law(
    ~quick=7,
    ~count=200,
    "extra spaces disappear even with an unfinished tile",
    ~slow_cases=
      cases(
        QCheck.Gen.oneof_weighted([(4, unfinished), (1, wrapped_items)]),
      ),
    cases(unfinished),
    input => {
      let z = Option.value_exn(Parser.to_zipper(~root=Exp, input));
      let pretty = format(z);
      /* Printing an operator hole as a space would count it as padding. */
      let out = marked_text(MakeTerm.semantic_source(pretty));
      let lines = String.split_lines(out);
      let clean =
        lines
        |> List.for_all(~f=line =>
             !String.is_substring(String.lstrip(line), ~substring="  ")
           );
      let kept_blank =
        !String.is_substring(input, ~substring="\n\n")
        || List.exists(lines, ~f=line => String.is_empty(String.strip(line)));
      clean && kept_blank || QCheck.Test.fail_reportf("%S -> %S", input, out);
    },
  );
};

/* Keep the smaller malformed programs from the printing law, including
   two expressions side by side. A lost final delimiter matters especially
   when there is another line for the unfinished form to swallow. */
let programs = (~size, ~fuel) => {
  open QCheck.Gen;
  let exp = QCheck.gen(QCheck_Util.arb_exp_full(~size, ~fuel, ()));
  let printed = map(ReadBack.defensive_print, exp);
  let changed = map2(Mistyped.text, nat_small, exp);
  let prefix = {
    let* text = printed;
    let chars = Token.to_list(text);
    let+ n = int_bound(List.length(chars));
    String.concat(List.take(chars, n));
  };
  let broken = {
    let* n = oneof([pure(0), int_bound(size)]);
    let* (first, next) = Test_Printed.Law.unfinished(n);
    let gaps = tokens => {
      let+ gaps =
        list_size(
          pure(List.length(tokens)),
          oneof_list([
            " ",
            " ",
            "   ",
            "\n",
            "\n  ",
            "\n\n",
            "\n  \n",
            " #a\n  b# ",
          ]),
        );
      List.map2_exn(tokens, gaps, ~f=(t, gap) => t ++ gap)
      |> String.concat
      |> String.rstrip;
    };
    map2((a, b) => a ++ "\n" ++ b, gaps(first), gaps(next));
  };
  let pieces =
    map(
      Test_ParserPieces.tokens_text,
      QCheck.gen(Test_ParserPieces.arb_tokens),
    );
  /* Vary the width of a hanging header independently of its body. */
  let binding = {
    let* keyword = oneof_list(["fun", "typfun"]);
    let* param = Test_Printed.Law.pat(0);
    let* spaces = int_range(2, 12);
    let+ body = list_size(int_range(3, 8), Test_Printed.Law.exp(0));
    let terms = List.map(body, ~f=String.concat);
    "let f = "
    ++ keyword
    ++ String.make(spaces, ' ')
    ++ String.concat(param)
    ++ " -> "
    ++ String.concat(~sep=" + ", terms)
    ++ " in f";
  };
  /* Let the enclosing delimiter own the last line, with or without an
     unfinished tile before it. Also try the same input on one line. */
  let delimited = {
    let* (left, right) =
      oneof_list([
        ("case x | a => ", "end"),
        ("{let a = ", "}"),
        ("[", "]"),
        ("(", ")"),
      ]);
    let* start = oneof_list(["", String.equal(right, ")") ? "[" : "("]);
    let* atom = Test_Printed.Law.exp(0);
    let+ gap = oneof_list([" ", "\n"]);
    left ++ start ++ String.concat(atom) ++ "+1" ++ gap ++ right;
  };
  /* Whole programs, with comments and blank lines in every gap. Nothing
     but the law checks how these are read: only unfinished ones are
     compared by the formatter itself. */
  let spaced = {
    let* n = int_bound(size + 1);
    let* tokens = Test_Printed.Law.exp(n);
    let+ gaps =
      list_size(
        pure(List.length(tokens)),
        oneof_list([
          " ",
          " ",
          " ",
          "\n",
          "\n\n",
          " #c# ",
          " #c#\n",
          "\n#c#\n",
        ]),
      );
    List.map2_exn(tokens, gaps, ~f=(t, gap) => t ++ gap)
    |> String.concat
    |> String.rstrip;
  };
  /* A module, whole or without its brace before another expression. */
  let modules = {
    let words = map(String.concat(~sep=" "));
    let item =
      oneof([
        map(e => "let a = " ++ e, words(Test_Printed.Law.exp(size))),
        pure("type T = Int"),
      ]);
    let* items = list_size(int_range(1, 3), item);
    let* sep = oneof_list(["; ", ";\n", ";\n\n"]);
    let* next = words(Test_Printed.Law.exp(0));
    let+ close = oneof_list(["}", "\n}", "\n" ++ next, "\n\n" ++ next]);
    "{ " ++ String.concat(~sep, items) ++ close;
  };
  let inputs =
    oneof_weighted([
      (4, spaced),
      (2, modules),
      (2, binding),
      (3, delimited),
      (1, printed),
      (2, changed),
      (1, prefix),
      (2, pieces),
      (5, broken),
      (2, unfinished),
    ]);
  QCheck.make(
    ~print=
      ((input, width)) => Printf.sprintf("%S at width %d", input, width),
    pair(inputs, int_range(6, 32)),
  );
};

let contents = z =>
  MakeTerm.semantic_source(z)
  |> Segment.map_deep(
       List.filter_map(~f=(p: Piece.t) =>
         switch (p) {
         | Secondary({ content: Comment(text), _ } as w) =>
           /* Indentation moves continuation rows along with the opening #. */
           Some(
             Piece.Secondary({
               ...w,
               content:
                 Comment(
                   Token.map_continuation_indents(~f=(_, _) => 0, text),
                 ),
             }),
           )
         | Secondary({ content: Whitespace(_), _ }) => None
         | Tile(_)
         | Grout(_)
         | Projector(_) => Some(p)
         }
       ),
     );

/* The same blank lines at the same places. A place is the amount of
   non-whitespace before it; several blank lines there may become one. */
let same_blanks = (before, after) => {
  let positions = seg => {
    let offset = ref(0);
    String.split_lines(marked_text(seg))
    |> List.filter_map(~f=line => {
         let n = String.count(line, ~f=c => !Char.is_whitespace(c));
         if (n == 0) {
           Some(offset^);
         } else {
           offset := offset^ + n;
           None;
         };
       })
    |> List.dedup_and_sort(~compare=Int.compare);
  };
  List.equal(Int.equal, positions(before), positions(after));
};

let check_format = (format, z) => {
  let once = format(z);
  let twice = format(once);
  let fail = why =>
    QCheck.Test.fail_reportf(
      "%s: %S -> %S -> %S",
      why,
      text(z),
      text(once),
      text(twice),
    );
  (same(read(z), read(once)) || fail("reading"))
  && (
    same_blanks(MakeTerm.semantic_source(z), MakeTerm.semantic_source(once))
    || fail("blank lines")
  )
  && (Segment.equal(contents(z), contents(once)) || fail("pieces"))
  && (
    EditingPrelude.equal_segment(
      MakeTerm.semantic_source(once),
      MakeTerm.semantic_source(twice),
    )
    || fail("layout")
  );
};

/* A formatter that refuses, or does nothing, leaves the program alone and
   would pass every other property. So many must really be formatted. */
let formatted = QuickAndSlow.aim(~minimum=160, "unfinished and formatted");
let changed = QuickAndSlow.aim(~minimum=100, "finished and changed");

let format_or_same = z =>
  switch (Test_Editing.perform_one(Format(Pretty), z)) {
  | Ok(out) => out
  | Error(_) => z
  };

let holds = ((input, width)) => {
  let z = Option.value_exn(Parser.to_zipper(~root=Exp, input));
  let command = (kind, z) =>
    switch (Test_Editing.perform_one(Format(kind), z)) {
    | Ok(out) => Some(out)
    | Error(CantFormat) => None
    | Error(err) => QCheck.Test.fail_report(Action.Failure.message(err))
    };
  /* Also exercise the width parameter that Cmd-S leaves at its default. */
  let narrow = z =>
    CaretPreserving.try_transform(z, seg =>
      seg
      |> SpaceNormalize.go_with_comments
      |> PrettySegment.try_prettify(~width)
    );
  let finished = Segment.deep_tile_complete(MakeTerm.semantic_source(z));
  let refused = Option.(is_none(command(Pretty, z)) || is_none(narrow(z)));
  let or_same = (format, z) => Option.value(format(z), ~default=z);
  if (!finished && !refused) {
    QuickAndSlow.reach(formatted);
  };
  if (finished
      && !String.equal(text(z), text(or_same(command(Pretty), z)))) {
    QuickAndSlow.reach(changed);
  };
  (
    !finished || !refused || QCheck.Test.fail_report("refused a whole program")
  )
  && check_format(or_same(command(Pretty)), z)
  && check_format(or_same(narrow), z)
  /* The other two settings of Cmd-S */
  && check_format(or_same(command(Indent)), z)
  && check_format(or_same(command(Spacing)), z);
};

let law =
  QuickAndSlow.law(
    ~quick=4,
    ~count=400,
    ~slow_cases=programs(~size=3, ~fuel=3),
    ~aims=[formatted, changed],
    "formatting keeps the reading and the blank lines and settles in one pass",
    programs(~size=1, ~fuel=1),
    holds,
  );

/* Formatting leaves the caret at the same character: as much text other
   than whitespace stands before it as did. */
let caret_place = z =>
  String.lsplit2_exn(Printer.of_zipper(~caret="\xc2\xa6", z), ~on='\194')
  |> fst
  |> String.count(~f=c => !Char.is_whitespace(c));

let caret_stays =
  QuickAndSlow.law(
    ~quick=4,
    ~count=200,
    ~slow_cases=QCheck.(pair(programs(~size=3, ~fuel=3), int_bound(1000))),
    "formatting leaves a caret between words where it is",
    QCheck.(pair(programs(~size=1, ~fuel=1), int_bound(1000))),
    (((input, _), n)) => {
      let z = Option.value_exn(Parser.to_zipper(~root=Exp, input));
      /* Printing a caret at a projector is another matter. */
      QCheck.assume(!String.is_substring(input, ~substring="^^"));
      let lines = String.split_lines(text(z));
      let row = n % max(1, List.length(lines));
      let col =
        n
        / 7
        % (
          1
          + Option.value_map(
              List.nth(lines, row),
              ~default=0,
              ~f=String.length,
            )
        );
      let move = Test_Editing.move_point(~row, ~col, ());
      switch (Test_Editing.perform_one(move, z)) {
      | Error(_) => true
      /* A caret inside a word, as in th|en, goes to the word's side. */
      | Ok({ caret: Inner(_), _ }) => true
      | Ok(z) =>
        let out = format_or_same(z);
        caret_place(z) == caret_place(out)
        || QCheck.Test.fail_reportf(
             "%S -> %S",
             Printer.of_zipper(~caret="|", z),
             Printer.of_zipper(~caret="|", out),
           );
      };
    },
  );

/* Read the original indentation as the editor does. Normalizing it
   first masks width decisions that depend on spaces inside tiles. */
let corpus = () => {
  let files =
    Test_MenhirCorpus.corpus_roots
    |> List.concat_map(~f=ParsedCorpus.find_hz)
    |> List.dedup_and_sort(~compare=String.compare);
  if (List.is_empty(files)) {
    fail("no .hz files under hazel-programs");
  };
  List.iter(
    files,
    ~f=path => {
      let z =
        In_channel.read_all(path)
        |> PersistentZipper.parse_text(~source=path, ~root=Exp)
        |> Option.value_exn;
      let format =
        CaretPreserving.transform(_, seg => PrettySegment.prettify(seg));
      if (!check_format(format, z)) {
        fail("formatting changed " ++ path);
      };
    },
  );
};

/* Reindenting a sibling or a continuation across a blank line must
   preserve the extent of an unfinished opener and settle in one pass. */
let reindent_preserves_reading = input => {
  let z = Option.value_exn(Parser.to_zipper(~root=Exp, input));
  check_format(
    z => CaretPreserving.transform(z, Indentation.reindent_segment),
    z,
  );
};

let boundaries = {
  open QCheck.Gen;
  let* (left, right) =
    oneof_list([("", ""), ("[", "]"), ("let v = ", " in v")]);
  let* atom = Test_Printed.Law.exp(0);
  let* nested = oneof_list(["", "\n  (2"]);
  let+ tail = oneof_list(["\n2", "\n  \n  + 2"]);
  left ++ "(" ++ String.concat(atom) ++ nested ++ tail ++ right;
};

let reindent =
  QuickAndSlow.law(
    ~quick=6,
    ~count=100,
    "reindent keeps the reading across unfinished boundaries and settles",
    QCheck.make(~print=Printf.sprintf("%S"), boundaries),
    reindent_preserves_reading,
  );

let tests = [
  (
    "Format reading",
    [
      example(
        ~auto_indent=false,
        ~expected="case 1\n| 0 => ( 2\n| n => 3\nend",
        "the closing end owns its break",
        "case 1\n| 0 => (2\n| n => 3\nend",
      ),
      example(
        ~auto_indent=false,
        ~expected="case 1\n| x => ( 2 + 3\nend",
        "a one-line unfinished rule still formats",
        "case 1 | x => (2+3 end",
      ),
      example(
        ~auto_indent=false,
        ~expected="{let a = ( 2}",
        "closing brace after an unfinished pair",
        "{let a=(2\n}",
      ),
      test_case(
        "format a substitution missing its opening bracket",
        `Quick,
        () => {
          let child = [
            Piece.mk_tile(Form.classify_label(Drv(TPat), ["a"]), []),
          ];
          let seg = [
            Piece.Tile({
              id: Id.mk(),
              form: Compound(Subst),
              sort: Drv(Typ),
              shards: [1, 2],
              children: [child],
            }),
          ];
          switch (PrettySegment.try_prettify(seg)) {
          | None => fail("refused a partial substitution")
          | Some(out) =>
            check(bool, "same shards", true, Segment.equal(seg, out))
          };
        },
      ),
      example(
        ~expected="case x\n| 1 => 2 + 3\n 4",
        "missing end",
        "case x\n| 1 => 2+3\n4",
      ),
      example(
        ~expected="let c = case 1\n| 1 => 2 + 3\nend\n c",
        "missing in after a case",
        "let c = case 1 | 1 => 2+3 end\nc",
      ),
      example(
        ~auto_indent=false,
        ~expected="(\n  case x\n  | 1 => 2 + 3\n   4\n)",
        "unfinished case in parentheses",
        "(case x\n| 1 => 2+3\n4)",
      ),
      example(
        ~auto_indent=false,
        ~expected="[\n  ( 1 + 2\n   3\n]",
        "unfinished parentheses in a list",
        "[(1+2\n3]",
      ),
      example(
        ~auto_indent=false,
        ~expected="let f = fun x ->\n  ( 1 + 2\n   3 in\nf",
        "unfinished parentheses in a function body",
        "let f = fun x -> (1+2\n3 in f",
      ),
      example(
        ~auto_indent=false,
        ~expected="let half = fun x -> if x > 60 then x / 2\n half(85)",
        "the next line stays outside both the if and the definition",
        "let half = fun x -> if x > 60 then x / 2\nhalf(85)",
      ),
      example(
        ~expected="if 1 + 2 == 3 then 4 + 5",
        "format the condition and body of an unfinished if",
        "if 1+2==3 then 4+5",
      ),
      example(
        ~auto_indent=false,
        ~expected="( 1 #a\n     b#",
        "a multiline comment follows an unfinished opener",
        "(1 #a\n    b#",
      ),
      test_case(
        "a closing shard after a blank line stays flush",
        `Quick,
        () => {
          let input = "[(1\n\n]";
          let seg = Option.value_exn(Parser.to_segment(~root=Exp, input));
          check(
            string,
            "closing shard",
            input,
            Printer.of_segment(~holes="", Indentation.reindent_segment(seg)),
          );
        },
      ),
      test_case(
        "intact tiles count spaces at configured and explicit widths",
        `Quick,
        () => {
          let input = "1 + (x          = 1).x";
          let seg = Option.value_exn(Parser.to_segment(~root=Exp, input));
          let settings = {
            ...PrettySegment.default_settings,
            width: 20,
          };
          let show = seg => Printer.of_segment(~holes="", seg);
          let once = PrettySegment.prettify(~settings, seg);
          check(
            string,
            "configured width",
            "1\n+ (x          = 1).x",
            show(once),
          );
          check(
            string,
            "stable",
            show(once),
            show(PrettySegment.prettify(~settings, once)),
          );
          check(
            string,
            "explicit override",
            input,
            show(PrettySegment.prettify(~width=30, ~settings, seg)),
          );
        },
      ),
      test_case(
        "Cmd-S explains a refused layout",
        `Quick,
        () => {
          let z = Option.value_exn(Parser.to_zipper(~root=Exp, "(1; 2"));
          switch (Test_Editing.perform_one(Format(Pretty), z)) {
          | Error(CantFormat as err) =>
            check(
              bool,
              "names the unfinished part",
              true,
              String.is_substring(
                Action.Failure.message(err),
                ~substring="unfinished",
              ),
            )
          | Error(err) => fail(Action.Failure.message(err))
          | Ok(out) => fail("unexpected success: " ++ text(out))
          };
        },
      ),
      test_case("a comma already broke before the next partition", `Quick, () =>
        check(bool, "one break", true, holds(("let: ,\nT )", 6)))
      ),
    ]
    @ reindent
    @ progress
    @ law
    @ caret_stays
    @ [test_case("formatting the corpus twice", `Slow, corpus)],
  ),
];
