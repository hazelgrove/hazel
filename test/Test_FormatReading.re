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
      ("let f = fun x => ", " in f"),
      ("let f = fun x => ", ""),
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
  let* start = oneof_list(["[", "fun x => fun y => map(", "ys |> map("]);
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
          oneof_list([" ", " ", "   ", "\n", "\n  ", "\n\n", " #a\n  b# "]),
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
    ++ " => "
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
  let inputs =
    oneof_weighted([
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

/* Locate blank lines by the amount of non-whitespace before them.
   This also detects a blank line moved from another position. */
let no_new_blanks = (before, after) => {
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
       });
  };
  let rec included = (old, fresh) =>
    switch (old, fresh) {
    | (_, []) => true
    | ([], [_, ..._]) => false
    | ([x, ...xs], [y, ...ys]) =>
      x == y ? included(xs, ys) : included(xs, fresh)
    };
  included(positions(before), positions(after));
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
    no_new_blanks(
      MakeTerm.semantic_source(z),
      MakeTerm.semantic_source(once),
    )
    || fail("added blank line")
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

let holds = ((input, width)) => {
  let z = Option.value_exn(Parser.to_zipper(~root=Exp, input));
  /* Also exercise the width parameter that Cmd-S leaves at its default. */
  let narrow = z =>
    CaretPreserving.transform(z, seg =>
      seg |> SpaceNormalize.go |> PrettySegment.prettify(~width)
    );
  /* A refused command leaves the buffer alone. The progress law and
     examples separately require successful edits. */
  let command = z =>
    switch (Test_Editing.perform_one(Format(Pretty), z)) {
    | Ok(out) => out
    | Error(CantFormat) => z
    | Error(err) => QCheck.Test.fail_report(Action.Failure.message(err))
    };
  check_format(command, z) && check_format(narrow, z);
};

let law =
  QuickAndSlow.law(
    ~quick=4,
    ~count=400,
    ~slow_cases=programs(~size=3, ~fuel=3),
    "pretty keeps the reading, adds no blank lines and settles in one pass",
    programs(~size=1, ~fuel=1),
    holds,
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
      let seg =
        In_channel.read_all(path)
        |> PersistentZipper.parse_text(~source=path, ~root=Exp)
        |> Option.value_exn
        |> Zipper.unselect_and_zip(~erase_buffer=true);
      let once = PrettySegment.prettify(seg);
      let twice = PrettySegment.prettify(once);
      if (!no_new_blanks(seg, once)) {
        fail("formatting added a blank line in " ++ path);
      };
      if (!EditingPrelude.equal_segment(once, twice)) {
        fail("formatting twice changed " ++ path);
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
        ~expected="?a() #a\n  b#",
        "a nullary call keeps the following comment aligned",
        "?a() #a\n  b#",
      ),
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
        ~expected="let f = fun x =>\n  ( 1 + 2\n   3 in\nf",
        "unfinished parentheses in a function body",
        "let f = fun x => (1+2\n3 in f",
      ),
      example(
        ~auto_indent=false,
        ~expected="let half = fun x => if x > 60 then x / 2\n half(85)",
        "the next line stays outside both the if and the definition",
        "let half = fun x => if x > 60 then x / 2\nhalf(85)",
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
            show(PrettySegment.prettify(~width=22, ~settings, seg)),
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
      test_case(
        "a rule's new indent leaves its body on the same line", `Quick, () =>
        check(bool, "stable rule", true, holds(("case x |\ny => 1 end", 8)))
      ),
      test_case("a comma already broke before the next partition", `Quick, () =>
        check(bool, "one break", true, holds(("let: ,\nT )", 6)))
      ),
    ]
    @ reindent
    @ progress
    @ law
    @ [test_case("formatting the corpus twice", `Slow, corpus)],
  ),
];
