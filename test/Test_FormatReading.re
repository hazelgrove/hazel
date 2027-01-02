open Alcotest;
open Haz3lcore;

let read = z => MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
let text = z => Printer.of_segment(~holes="", MakeTerm.semantic_source(z));
let marked_text = z =>
  Printer.of_segment(
    ~holes="?",
    ~concave_holes="~",
    MakeTerm.semantic_source(z),
  );

/* === What the properties compare === */

/* The rows of a comment move along with its opening #. */
let without_whitespace = z =>
  MakeTerm.semantic_source(z)
  |> Segment.map_deep(
       List.filter_map(~f=(p: Piece.t) =>
         switch (p) {
         | Secondary({ content: Comment(text), _ } as w) =>
           let text = Token.map_continuation_indents(~f=(_, _) => 0, text);
           Some(
             Piece.Secondary({
               ...w,
               content: Comment(text),
             }),
           );
         | Secondary({ content: Whitespace(_), _ }) => None
         | Secondary({ content: UnclosedComment(_), _ })
         | Tile(_)
         | Grout(_)
         | Projector(_) => Some(p)
         }
       ),
     );

/* The places of the blank lines: how much text stands before each. Several
   in a row may become one, and one before all text separates nothing. The
   mark of a hole for an operand is text, too. One for an operator is not to be
   seen and may change sides, so it does not count. A line with nothing else is
   blank only if ~holes_blank. */
let blank_lines = (~holes_blank, z) =>
  MakeTerm.semantic_source(z)
  |> Printer.of_segment(~holes="?", ~concave_holes="\001")
  |> String.split_lines
  |> List.folding_map(
       ~init=0,
       ~f=(before, row) => {
         let is_hole = Char.equal('\001');
         let n =
           String.count(row, ~f=c => !Char.is_whitespace(c) && !is_hole(c));
         let blank =
           n == 0 && (holes_blank || !String.exists(row, ~f=is_hole));
         (before + n, blank && before > 0 ? Some(before) : None);
       },
     )
  |> List.filter_opt
  |> List.dedup_and_sort(~compare=Int.compare);

/* For each comment, whether anything stands before it on its line */
let follow_code = z => {
  let after = ref(false);
  let comments = ref([]);
  let rec go = (p: Piece.t) =>
    switch (p) {
    | Secondary({ content: Whitespace(_), _ }) =>
      after := after^ && !Piece.is_linebreak(p)
    | Secondary({ content: Comment(_) | UnclosedComment(_), _ }) =>
      comments := [after^, ...comments^];
      after := true;
    | Tile({ children, _ }) =>
      after := true;
      List.iter(
        children,
        ~f=child => {
          List.iter(child, ~f=go);
          after := true;
        },
      );
    | Grout(_)
    | Projector(_) => after := true
    };
  List.iter(MakeTerm.semantic_source(z), ~f=go);
  comments^;
};

/* How much text stands before the caret. No program has an id's text. */
let caret_place = {
  let caret = Id.to_string(Id.mk());
  z => {
    let text = Printer.of_zipper(~caret, z);
    String.prefix(text, String.substr_index_exn(text, ~pattern=caret))
    |> String.count(~f=c => !Char.is_whitespace(c));
  };
};

/* === What formatting promises, of a program z and the formatted one === */

/* The program is read the same. Added or lost parentheses count: the extent
   of an unfinished pair matters. */
let same_reading = (z, out) =>
  Language.Equality.syntactic.exp(read(z), read(out));

/* Nothing but whitespace is added, lost or moved. */
let same_pieces = (z, out) =>
  Segment.equal(without_whitespace(z), without_whitespace(out));

/* The blank lines stay where they are. */
let same_blank_lines = (z, out) => {
  let kept = (a, b) =>
    List.for_all(
      blank_lines(~holes_blank=false, a),
      ~f=List.mem(blank_lines(~holes_blank=true, b), ~equal=Int.equal),
    );
  kept(z, out) && kept(out, z);
};

/* A comment stays on the line of its code, or on a line of its own. */
let same_comment_lines = (z, out) =>
  List.equal(Bool.equal, follow_code(z), follow_code(out));

/* Formatting twice is the same as once. */
let settles = (format, out) =>
  EditingPrelude.equal_segment(
    MakeTerm.semantic_source(out),
    MakeTerm.semantic_source(format(out)),
  );

/* The caret stays at its character. */
let same_caret = (z, out) => caret_place(z) == caret_place(out);

/* No two spaces stand side by side after the indentation. */
let no_extra_spaces = out =>
  String.split_lines(marked_text(out))
  |> List.for_all(~f=row =>
       !String.is_substring(String.lstrip(row), ~substring="  ")
     );

let formatting_keeps = (format, z) => {
  let out = format(z);
  [
    ("the program is read the same", same_reading(z, out)),
    ("nothing but whitespace changes", same_pieces(z, out)),
    ("the blank lines stay", same_blank_lines(z, out)),
    ("a comment stays with its code", same_comment_lines(z, out)),
    ("formatting twice is the same as once", settles(format, out)),
  ]
  |> List.for_all(~f=((property, holds)) =>
       holds
       || QCheck.Test.fail_reportf(
            "Not true: %s\n%S ->\n%S ->\n%S",
            property,
            text(z),
            text(out),
            text(format(out)),
          )
     );
};

/* === The commands === */

/* None if it refuses */
let command = (kind, z) =>
  switch (Test_Editing.perform_one(Format(kind), z)) {
  | Ok(out) => Some(out)
  | Error(CantFormat) => None
  | Error(err) => QCheck.Test.fail_report(Action.Failure.message(err))
  };
/* Cmd-S has one width, so other ones need a call of their own. */
let at_width = (width, z) =>
  CaretPreserving.try_transform(z, seg =>
    seg
    |> SpaceNormalize.go_with_comments
    |> PrettySegment.try_prettify(~width)
  );
/* A refused program stays as it is. */
let or_same = (format, z) => Option.value(format(z), ~default=z);
let pretty = or_same(command(Pretty));

/* === The programs === */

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

/* A row beside an unfinished opener, also in a child that moves */
let boundaries = {
  open QCheck.Gen;
  let* padding = int_range(2, 5);
  let* (left, right) =
    oneof_list([
      ("", ""),
      ("[", "]"),
      ("let v = ", " in v"),
      ("let v =" ++ String.make(padding, ' '), " in v"),
      ("case\nx | ", " =>\n1\nend"),
    ]);
  let* opener = oneof_list(["(", ")"]);
  let* atom = Test_Printed.Law.exp(0);
  let* nested = oneof_list(["", "\n  (2"]);
  /* The continuation can be just one space deeper than an unfinished
     opener on the first row of a binding's body. */
  let+ tail =
    oneof_list([
      "\n2",
      "\n 2",
      "\n  \n  + 2",
      ";\n" ++ String.make(padding + 1, ' ') ++ "2",
    ]);
  left ++ opener ++ String.concat(atom) ++ nested ++ tail ++ right;
};

/* A label sends the same conditional through the infix layout. Put the
   comma both outside the conditional and inside an else binding. */
let conditional_item = {
  open QCheck.Gen;
  let atom = map(String.concat, Test_Printed.Law.exp(0));
  let* first = atom;
  let* last = atom;
  let* binding = oneof_list(["", "let x = " ++ first ++ " in "]);
  let+ tail = atom;
  "if true then " ++ first ++ " else " ++ binding ++ last ++ ", " ++ tail;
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
            " #(a\n  b)# ",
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
  /* Whole programs, with comments and blank lines in every gap. The
     formatter itself compares only unfinished ones. */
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
          "\n\n\n",
          " #(c)# ",
          " #(c)#\n",
          "\n#(c)#\n",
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
    let* sep = oneof_list(["; ", ";\n", ";\n\n", "\n", "\n\n"]);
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
      (2, boundaries),
      (1, map(item => "(a = " ++ item ++ ")", conditional_item)),
      (
        1,
        map(
          ((start, finish)) => start ++ finish,
          Test_LocalReformat.nested_paste,
        ),
      ),
    ]);
  QCheck.make(
    ~print=
      ((input, width)) => Printf.sprintf("%S at width %d", input, width),
    pair(inputs, int_range(6, 32)),
  );
};

/* === The laws === */

/* A formatter that refuses or does nothing keeps everything. */
let accepted = QuickAndSlow.aim(~minimum=385, "not refused");
let unfinished_drawn = QuickAndSlow.aim(~minimum=150, "unfinished");
let changed = QuickAndSlow.aim(~minimum=300, "changed");

let keeps_program = ((input, width)) => {
  let z = Option.value_exn(Parser.to_zipper(~root=Exp, input));
  let finished = Segment.deep_tile_complete(MakeTerm.semantic_source(z));
  let formats = [
    command(Pretty),
    at_width(width),
    command(Indent),
    command(Spacing),
  ];
  let refused = List.exists(formats, ~f=format => Option.is_none(format(z)));
  if (!finished) {
    QuickAndSlow.reach(unfinished_drawn);
  };
  if (!refused) {
    QuickAndSlow.reach(accepted);
  };
  if (!String.equal(text(z), text(pretty(z)))) {
    QuickAndSlow.reach(changed);
  };
  (
    !(finished && refused)
    || QCheck.Test.fail_report(
         "Not true: a finished program is never refused",
       )
  )
  && List.for_all(formats, ~f=format => formatting_keeps(or_same(format), z));
};

let keeps_law =
  QuickAndSlow.law(
    ~quick=6,
    ~count=400,
    ~slow_cases=programs(~size=3, ~fuel=3),
    ~aims=[accepted, unfinished_drawn, changed],
    "formatting keeps the program and settles in one pass",
    programs(~size=1, ~fuel=1),
    keeps_program,
  );

/* A program without projectors, at which a caret cannot be printed, and a
   place in it */
let with_caret = (~size, ~fuel) =>
  QCheck.(
    pair(
      map(
        ((input, _)) =>
          String.substr_replace_all(input, ~pattern="^^", ~with_=""),
        programs(~size, ~fuel),
      ),
      int_bound(1000),
    )
  );

let inside_word = QuickAndSlow.aim(~minimum=20, "inside a word");

let keeps_caret = ((input, n)) => {
  let z = Option.value_exn(Parser.to_zipper(~root=Exp, input));
  let rows = String.split_lines(text(z));
  let row = n % max(1, List.length(rows));
  let width =
    Option.value_map(List.nth(rows, row), ~default=0, ~f=String.length);
  let col = n / 7 % (width + 1);
  let z =
    Test_Editing.perform(z, [Test_Editing.move_point(~row, ~col, ())]);
  switch (z.caret) {
  | Inner(_) => QuickAndSlow.reach(inside_word)
  | Outer => ()
  };
  List.for_all(
    [Action.Pretty, Indent, Spacing],
    ~f=kind => {
      let out = or_same(command(kind), z);
      same_caret(z, out)
      || QCheck.Test.fail_reportf(
           "Not true: the caret stays at its character\n%S ->\n%S",
           Printer.of_zipper(~caret="|", z),
           Printer.of_zipper(~caret="|", out),
         );
    },
  );
};

let caret_law =
  QuickAndSlow.law(
    ~quick=4,
    ~count=400,
    ~slow_cases=with_caret(~size=3, ~fuel=3),
    ~aims=[inside_word],
    "formatting leaves the caret at its character",
    with_caret(~size=1, ~fuel=1),
    keeps_caret,
  );

/* With room for either header, adding a label leaves the layout from
   the conditional onward unchanged. */
let same_item_layout = item => {
  let layout = label => {
    let input = "(" ++ label ++ item ++ ")";
    let z = Option.value_exn(Parser.to_zipper(~root=Exp, input));
    let out = text(Option.value_exn(at_width(80, z)));
    let start = String.substr_index_exn(out, ~pattern="if ");
    String.drop_prefix(out, start);
  };
  let plain = layout("");
  let labeled = layout("a = ");
  String.equal(plain, labeled)
  || QCheck.Test.fail_reportf(
       "label changes item layout: %S vs %S",
       plain,
       labeled,
     );
};

let label_law =
  QuickAndSlow.law(
    ~quick=4,
    ~count=80,
    "a label leaves a wide conditional's layout unchanged",
    QCheck.make(~print=Fn.id, conditional_item),
    same_item_layout,
  );

/* Spread a pattern across both the rule and a nested delimiter. */
let spaced_rule = {
  open QCheck.Gen;
  let* a = Test_Printed.Law.pat(0);
  let* b = Test_Printed.Law.pat(0);
  let+ n = int_range(2, 5);
  String.concat(
    ~sep=String.make(n, ' '),
    ["case x |", "("] @ a @ [","] @ b @ [")", "=> 1 end"],
  );
};

let spaces_law = {
  let cases = QCheck.make(~print=Printf.sprintf("%S"));
  QuickAndSlow.law(
    ~quick=7,
    ~count=200,
    "extra spaces disappear in patterns and unfinished tiles",
    ~slow_cases=
      cases(
        QCheck.Gen.oneof_weighted([
          (4, unfinished),
          (1, wrapped_items),
          (2, spaced_rule),
        ]),
      ),
    cases(QCheck.Gen.oneof([unfinished, spaced_rule])),
    input => {
      let z = Option.value_exn(Parser.to_zipper(~root=Exp, input));
      let out = pretty(z);
      no_extra_spaces(out)
      || QCheck.Test.fail_reportf(
           "Not true: no two spaces side by side\n%S ->\n%S",
           input,
           marked_text(out),
         );
    },
  );
};

/* === The real programs === */

let golden_name = "goldens/corpus-layout.txt";
let layout_golden = () =>
  ["test/", "../test/", "../../test/", "../../../test/"]
  |> List.map(~f=dir => dir ++ golden_name)
  |> List.find(~f=Stdlib.Sys.file_exists)
  |> Option.value_exn(~message="no " ++ golden_name);

/* Every program of hazel-programs is laid out as in
   goldens/corpus-layout.txt. After a wanted change, or an edit of a program:
     UPDATE_LAYOUT_GOLDEN=1 ./run_tests test 'Format reading'
   and read the difference. */
let corpus_layout = () => {
  let files =
    Test_MenhirCorpus.corpus_roots
    |> List.concat_map(~f=ParsedCorpus.find_hz)
    |> List.dedup_and_sort(~compare=String.compare);
  if (List.is_empty(files)) {
    fail("no .hz files under hazel-programs");
  };
  let laid_out =
    List.map(
      files,
      ~f=path => {
        /* As the editor loads it, with its indentation */
        let z =
          In_channel.read_all(path)
          |> PersistentZipper.parse_text(~source=path, ~root=Exp)
          |> Option.value_exn;
        if (!formatting_keeps(pretty, z)) {
          fail("formatting changed " ++ path);
        };
        (Filename.basename(path), text(pretty(z)));
      },
    );
  let entry = ((name, layout)) => "=== " ++ name ++ "\n" ++ layout ++ "\n";
  let all = String.concat(List.map(laid_out, ~f=entry)) ++ "=== \n";
  let path = layout_golden();
  if (Option.is_some(Stdlib.Sys.getenv_opt("UPDATE_LAYOUT_GOLDEN"))) {
    Out_channel.write_all(
      Test_ColorConfiguration.to_rewrite(~rel="test/" ++ golden_name, path),
      ~data=all,
    );
  } else {
    let stored = In_channel.read_all(path);
    check(
      list(string),
      "programs laid out differently (update the golden and read its diff)",
      [],
      List.filter(laid_out, ~f=program =>
        !String.is_substring(stored, ~substring=entry(program) ++ "=== ")
      )
      |> List.map(~f=fst),
    );
    check(
      bool,
      "no other program in the golden",
      true,
      String.equal(stored, all),
    );
  };
};

let example = (~auto_indent=true, ~format=pretty, ~expected, name, input) =>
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
      check(string, "text", expected, text(format(z)));
      check(bool, "keeps the program", true, formatting_keeps(format, z));
    },
  );

/* The same program with the hole for each missing operator before the spaces and
   comments beside it, where an edit can leave it, rather than after them */
let holes_first = z =>
  Zipper.unselect_and_zip(z)
  |> Segment.map_deep(seg =>
       List.fold(seg, ~init=[], ~f=(before, p: Piece.t) =>
         switch (p) {
         | Grout({ shape: Concave, _ }) =>
           let (gap, before) =
             List.split_while(before, ~f=Piece.is_secondary);
           gap @ [p, ...before];
         | Grout(_)
         | Tile(_)
         | Secondary(_)
         | Projector(_) => [p, ...before]
         }
       )
       |> List.rev
     )
  |> Zipper.unzip;

/* A line break at a missing `;` starts an item, and no other hole in a module or
   a signature may get one. */
let items_without_semicolons =
  List.map(
    ~f=
      text =>
        test_case(
          "items keep their lines, " ++ text,
          `Quick,
          () => {
            let z = Option.value_exn(Parser.to_zipper(~root=Exp, text));
            List.iter([10, 17, 20, 60], ~f=width =>
              List.iter([z, holes_first(z)], ~f=z =>
                check(
                  bool,
                  Int.to_string(width),
                  true,
                  formatting_keeps(or_same(at_width(width)), z),
                )
              )
            );
          },
        ),
    [
      "{ let a = 1\nlet b = 2 }",
      "{ let a = 1\n\nlet b = 2 }",
      "{ let a = 1 #( c )#\nlet b = 2 }",
      "{ let a = 1\n#( c )#\nlet b = 2 }",
      "module M = {\n let a = (1, 2)\n f(a)\n\n type t = Int\n} in 1",
      "type t = { let x : Int\nlet y : Int } in 1",
      "type t = { let x : Int let y : Int } in 1",
      "{ let a = 1 let b = 2 }",
      "{ let abcdefgh = 1234567 89012345 }",
      "{ module === ?_?  007  o^o @< String > }",
      "( 1\n2 )",
      "{ let a = - 1x fun a -> A a == ()",
      "{ let a = 12345678 let b = 2",
      "{ let a = 1\nlet b = 2",
      "type t = { let a : Int\nlet b : Int",
      "{ aaaaaaaaaaaaaa #( c )# bbbbbbbbbbbbbbbbbbbb }",
      "{ aaaaaaaaaaaaaa #( c )# #( d )# bbbbbbbbbbbbbbbbbbbb }",
      "{ aaaaaaaaaaaaaa\n#( c )# bbbbbbbbbbbbbbbbbbbb }",
      "{ aaaaaaaaaaaaaa #( c )#\nbbbbbbbbbbbbbbbbbbbb }",
      "type t = { let aaaaaaaaaaaa #( c )# bbbbbbbbbbbb } in 1",
    ],
  );

let tests = [
  (
    "Format reading",
    [
      test_case(
        "a comment after a hole in an item keeps the item on its line",
        `Quick,
        () => {
          let z =
            Parser.to_zipper(
              ~root=Exp,
              "{ aaaaaaaaaaaaaa #( c )# bbbbbbbbbbbbbbbbbbbb }",
            )
            |> Option.value_exn
            |> holes_first;
          let out = Option.value_exn(at_width(20, z));
          check(
            string,
            "text",
            "{\n  aaaaaaaaaaaaaa   #( c )# bbbbbbbbbbbbbbbbbbbb\n}",
            text(out),
          );
          check(bool, "read the same", true, same_reading(z, out));
        },
      ),
      example(
        ~auto_indent=false,
        ~format=or_same(command(Indent)),
        ~expected="let x =  (1;\n   2 in x",
        "Indent keeps the second line inside an unfinished pair",
        "let x =  (1;\n   2 in x",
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
      test_case(
        "an unfinished case with a binding still formats",
        `Quick,
        () => {
          let z =
            Test_Editing.parse_text(
              "case let x = 1 in f(x) | ( 1 ,  2 ) => 3",
            );
          List.iter(
            [20, 80],
            ~f=width => {
              let out = Option.value_exn(at_width(width, z));
              check(bool, "same reading", true, same_reading(z, out));
              check(
                string,
                "normalized pattern",
                "case let x = 1 in\n  f(x)\n| (1, 2) => 3",
                text(out),
              );
            },
          );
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
        ~expected="( 1 #(a\n     b)#",
        "a multiline comment follows an unfinished opener",
        "(1 #(a\n    b)#",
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
        "rule headers respect configured and explicit widths",
        `Quick,
        () => {
          let input = "case 1\n| (longpattern) => 1\nend";
          let seg = Option.value_exn(Parser.to_segment(~root=Exp, input));
          let settings = {
            ...PrettySegment.default_settings,
            width: 18,
          };
          let show = seg => Printer.of_segment(~holes="", seg);
          let once = PrettySegment.prettify(~settings, seg);
          check(
            string,
            "configured width",
            "case 1\n| (longpattern) =>\n  1\nend",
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
            show(PrettySegment.prettify(~width=25, ~settings, seg)),
          );
        },
      ),
      test_case(
        "Cmd-S explains a refused layout",
        `Quick,
        () => {
          let z =
            Option.value_exn(Parser.to_zipper(~root=Exp, "use ? in )\n^x"));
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
      example(
        ~auto_indent=false,
        ~expected=
          "let f = fun x -> x + 1 in\nlet m = { let b = 1;\n  let c = 2 in\n  f(m)",
        "an unfinished module does not stop the rest",
        "let f = fun x -> x+1 in\nlet m = { let b = 1; let c = 2\nin f(m)",
      ),
      example(
        ~auto_indent=false,
        ~expected="[ 1 #( one )#\n 2",
        "a comment before the end of an unfinished part",
        "[\n  1 #( one )#\n2",
      ),
      example(
        ~auto_indent=false,
        ~expected="f(1); #( first )#\nf(2)",
        "a comment stays after its semicolon",
        "f(1); #( first )#\nf(2)",
      ),
      example(
        ~auto_indent=false,
        ~expected=
          "case xs\n| x\n  ::\n  #( the rest of the list xxxxxxxxxxxxxxxxxxxxxxxx)#\n  rest =>\n  1 + length(rest)\nend",
        "indentation inside a pattern does not count toward the width",
        "case xs\n| x::\n#( the rest of the list xxxxxxxxxxxxxxxxxxxxxxxx)#\nrest => 1 + length(rest)\nend",
      ),
      example(
        ~auto_indent=false,
        ~expected="{\n?a() #(a\n    b)#",
        "the rows of a comment stay together at each format",
        "{\n?a\n() #(a\n  b)#",
      ),
      example(
        ~auto_indent=false,
        ~expected="case x\n| 1 =>\n  #( one )#\n  f(1)\n 4",
        "a comment on its own line stays inside an unfinished case",
        "case x\n| 1 =>\n  #( one )#\n  f( 1)\n4",
      ),
      example(
        ~auto_indent=false,
        ~expected="[\n  (\n    #( one )#\n    f(1)\n   4\n]",
        "a comment on its own line stays inside an unfinished pair",
        "[(\n  #( one )#\n  f( 1)\n4]",
      ),
      example(
        ~auto_indent=false,
        ~format=or_same(command(Indent)),
        ~expected="case\n  y | )\n  _ =>\n    1\nend",
        "a line that is outside an unfinished part stays outside",
        "case\ny | )\n _ =>\n1\nend",
      ),
      test_case("the caret's place counts all the text before it", `Quick, () =>
        List.iter(
          ["\"\xc2\xa9ab\"", "x\xc2\xa0y", "\"\xc2\xa6ab\""],
          ~f=text => {
            let at = moves =>
              Test_Editing.perform(
                Option.value_exn(Parser.to_zipper(~root=Exp, text)),
                [Action.Move(End)]
                @ List.init(moves, ~f=_ => Action.Move(Local(Left, ByChar))),
              )
              |> caret_place;
            check(int, text, at(0), at(1) + 1);
          },
        )
      ),
      test_case(
        "a caret in a later row of a comment moves with it",
        `Quick,
        () => {
          let z =
            Option.value_exn(
              Parser.to_zipper(~root=Exp, "[   true #(a\n         b)# ]"),
            );
          let z =
            Test_Editing.perform(
              z,
              [Test_Editing.move_point(~row=1, ~col=10, ())],
            );
          List.iter([Action.Pretty, Indent, Spacing], ~f=kind =>
            check(
              int,
              "place of the caret",
              caret_place(z),
              caret_place(or_same(command(kind), z)),
            )
          );
        },
      ),
      test_case("a comma already broke before the next partition", `Quick, () =>
        check(bool, "one break", true, keeps_program(("let: ,\nT )", 6)))
      ),
    ]
    @ items_without_semicolons
    @ keeps_law
    @ caret_law
    @ label_law
    @ spaces_law
    @ [test_case("the layout of the real programs", `Slow, corpus_layout)],
  ),
];
