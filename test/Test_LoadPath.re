/* The load path (MarkerParse.of_text -> Parser.to_zipper ~by_run) and the
   Siblings.rescan contract its speed rests on. */
open Alcotest;
open Haz3lcore;

let load = (text: string): Zipper.t =>
  switch (MarkerParse.of_text(~root=Exp, text)) {
  | Some(z) => z
  | None => fail("could not load: " ++ String.escaped(text))
  };

/* A carriage return reads as \n, so text saved with Windows line endings
   loads as the same program as its \n form. */
let crlf_loads_as_lf = () =>
  check(
    string,
    "\\r\\n reads as \\n",
    MarkerParse.to_text(load("let x = 1 in\nlet y = x + 2 in\ny")),
    MarkerParse.to_text(load("let x = 1 in\r\nlet y = x + 2 in\r\ny")),
  );

/* rescan_reassemble tells "unchanged" by identity alone, so Siblings.rescan
   must hand back its very argument whenever it changes nothing: with no
   incomplete tile, and with one that has nothing to match. */
let rescan_same_pair = (text, ()) => {
  let sibs = load(text).relatives.siblings;
  check(
    bool,
    "the same pair, not a copy",
    true,
    phys_equal(Siblings.rescan(sibs), sibs),
  );
};

/* A lone \r is a line break too, not nothing: skipping it glued the
   tokens either side, `in\rx` into `inx`. */
let lone_cr_loads_as_lf = () =>
  check(
    string,
    "\\r reads as \\n",
    MarkerParse.to_text(load("let x = 1 in\nx")),
    MarkerParse.to_text(load("let x = 1 in\rx")),
  );

/* An insertion that fails stops the parse, with None, rather than carrying
   on from a state it could not reach. The caret is inside a token with no
   token after it, where Insert.go has nothing to insert into. */
let failed_insertion_is_none = () => {
  let z = load("x") |> Zipper.Caret.set(Inner(0));
  check(
    bool,
    "None",
    true,
    Option.is_none(
      Parser.to_zipper(~by_run=true, ~root=Exp, ~zipper_init=z, "1"),
    ),
  );
};

/* The same text through ~by_run and through char-by-char loading (the
   path typing takes), printed with its holes. */
let both_ways = (~root=Sort.Exp, text: string): (string, string) => {
  let show = by_run =>
    switch (Parser.to_zipper(~by_run, ~root, text)) {
    | Some(z) => MarkerParse.to_text(z)
    | None => fail("could not load: " ++ String.escaped(text))
    };
  (show(false), show(true));
};

/* Both paths load the text alike, holes included. */
let loads_as_typed = (text, ()) => {
  let (typed, by_run) = both_ways(text);
  check(string, "as typed", typed, by_run);
};

/* On broken text ~by_run loads what typing gives, holes aside: its one
   regrout at the end can put an operator hole on the other side of a
   space, `(a⧖ b)` rather than `(a ⧖b)`. */
let strip_holes = (s: string): string =>
  s
  |> String.substr_replace_all(~pattern=Token.concave_hole_marker, ~with_="")
  |> String.substr_replace_all(~pattern=Token.implicit_hole_marker, ~with_="");

let broken_loads_as_typed = ((root, text), ()) => {
  let (typed, by_run) = both_ways(~root, text);
  check(
    string,
    "as typed, holes aside",
    strip_holes(typed),
    strip_holes(by_run),
  );
};

let broken_inputs = [
  (Sort.Exp, "(a b)"),
  (Exp, "f(1 2 3)"),
  (Exp, "(a=1 b=2)"),
  (Exp, "fun (c tring) -> 1"),
  (Typ, "(Int Bool)"),
  (Pat, "(x y)"),
  (Exp, "let f = fun (x, y) -> x in\nf(1 2)"),
  (Exp, "let x = 1 in\n# todo fix this"),
  (Exp, "[1 2, (3 4)]"),
  (Exp, "\"a\" \"b"),
  (Exp, "let x = in\nlet y = 2 in\nx +"),
  (Exp, "case x\n| 1 => \"one\n| _ => 2\nend"),
  (Exp, "let (a, b = (1, 2) in a"),
];

/* A line break inside an unclosed string or quoted label leaves a stray
   `""` (or ``) right of the caret. With no grout between them, the next
   quote reads as closing it and skips over it, so the text after it loads
   unlike typing. Parser.to_zipper's before_string_or_comment keeps typing's
   behaviour there. The last five put a convex hole between the caret and
   the stray, filled by the next token, which must not leave the stray as
   the caret's neighbour. */
let quote_after_unclosed_string = [
  "\"abc\nx\"s\" + 1",
  "\"a\nb \"c\" d",
  "f(\"a\nb\"c\", 1)",
  "1 + \"a\nx\"s\"",
  "`a\nb`c` = 1",
  "\"a\n1 + (x\"s\" 2)",
  "\"a\n1 + [x\"s\"]",
  "\"a\n1 + -x\"s\"",
  "\"a\n1 + let x\"s\"",
  "`a\n1 + (x`s` = 2)",
];

let rec find_hz = (dir: string): list(string) =>
  switch (Stdlib.Sys.readdir(dir)) {
  | entries =>
    entries
    |> Array.to_list
    |> List.concat_map(~f=entry => {
         let path = Filename.concat(dir, entry);
         switch (Stdlib.Sys.is_directory(path)) {
         | true => find_hz(path)
         | false => Filename.check_suffix(entry, ".hz") ? [path] : []
         | exception _ => []
         };
       })
  | exception _ => []
  };

/* Random windows of the corpus with a few characters deleted: the broken
   text the load fallback actually sees. Before ~by_run kept typing's
   behaviour next to a stray comment delimiter, about 1 in 12 differed. Skips when the corpus is out of
   reach (sandboxed dune runtest). */
let corpus_windows_load_as_typed = () => {
  let files =
    ["hazel-programs", "../hazel-programs"]
    |> List.concat_map(~f=find_hz)
    |> List.dedup_and_sort(~compare=Poly.compare)
    |> List.map(~f=path => {
         let ic = Stdlib.open_in_bin(path);
         let s =
           Stdlib.really_input_string(ic, Stdlib.in_channel_length(ic));
         Stdlib.close_in(ic);
         (path, s);
       })
    |> List.filter(~f=((_, s)) => String.length(s) > 300)
    |> Array.of_list;
  let rng = Stdlib.Random.State.make([|2614|]);
  let rand = n => Stdlib.Random.State.int(rng, n);
  if (Array.length(files) > 0) {
    let diffs =
      List.init(
        400,
        ~f=_ => {
          let (path, src) = files[rand(Array.length(files))];
          /* From a line start: one that starts inside a comment would
             misread every comment after it, on either path. */
          let from = rand(String.length(src) - 300);
          let start =
            switch (String.index_from(src, from, '\n')) {
            | Some(i) => i + 1
            | None => 0
            };
          let len = min(10 + rand(250), String.length(src) - start);
          let w = ref(String.sub(src, ~pos=start, ~len));
          for (_ in 1 to 1 + rand(5)) {
            /* A window cut short by the end of the file can run out. */
            if (String.length(w^) > 0) {
              let i = rand(String.length(w^));
              w :=
                String.sub(w^, ~pos=0, ~len=i)
                ++ String.drop_prefix(w^, i + 1);
            };
          };
          /* Whole UTF-8 characters only: a cut one would load as junk
             either way. And no strings or quoted labels: after an unclosed
             one, every later quote is misread on both paths, though not
             always alike. */
          let w = w^;
          String.is_empty(w)
          || !Stdlib.String.is_valid_utf_8(w)
          || String.exists(w, ~f=c =>
               Char.equal(c, '"') || Char.equal(c, '`')
             )
            ? None
            : {
              let (typed, by_run) = both_ways(w);
              String.equal(strip_holes(typed), strip_holes(by_run))
                ? None
                : Some(
                    Filename.basename(path)
                    ++ ": "
                    ++ String.escaped(w)
                    ++ "\n  typed:  "
                    ++ String.escaped(typed)
                    ++ "\n  by_run: "
                    ++ String.escaped(by_run),
                  );
            };
        },
      )
      |> List.filter_opt;
    List.iter(diffs, ~f=print_endline);
    check(int, "windows that load differently", 0, List.length(diffs));
  };
};

let tests = (
  "Parser.LoadPath",
  List.map(quote_after_unclosed_string, ~f=text =>
    test_case(
      "a quote after an unclosed string loads as typed, holes aside: "
      ++ String.escaped(text),
      `Quick,
      broken_loads_as_typed((Exp, text)),
    )
  )
  /* A comment runs across line breaks, so an unclosed one ends at the
     next `#`, turning what was meant as a closed comment into code, the
     same way on both paths. */
  @ List.map(
      [
        "let x = 1 in # todo\nlet y = 2 in\n# keep this comment #\nx + y",
        "#\nx in\n# b c #",
        "#\nlet\n# b c #",
        "# todo\n1 + (# b c # 2)",
        "# todo\n1 + [# b c # 2]",
        "# todo\n1 + -# b c # 2",
        "# todo\n1 + (# keep #\n2)",
        "# todo\n1 + let# b c #",
        "# todo\n1 + fun# b c #",
      ],
      ~f=text =>
      test_case(
        "an unclosed comment loads as typed: " ++ String.escaped(text),
        `Quick,
        loads_as_typed(text),
      )
    )
  /* No `1 +`: a prefix or opening token right after the line break that
     ends the unclosed comment goes in unregrouted and leaves the caret
     before the stray `##`. */
  @ List.map(
      [
        "# todo\n-# b c # 2)",
        "# todo\n(# b c # 2)",
        "# todo\n[# b c #\nx + y",
        "# todo\nif (# b c # 2)",
        "# todo\n!# b c # 2",
        "# todo\n((# b c # 2))",
      ],
      ~f=text =>
      test_case(
        "a closed comment after an unclosed one, after a prefix: "
        ++ String.escaped(text),
        `Quick,
        comment_after_unclosed_one(text),
      )
    )
  @ List.map(broken_inputs, ~f=((_, text) as input) =>
      test_case(
        "broken text loads as typed, holes aside: " ++ String.escaped(text),
        `Quick,
        broken_loads_as_typed(input),
      )
    )
  @ [
    test_case(
      "corpus windows with deletions load as typed, holes aside",
      `Slow,
      corpus_windows_load_as_typed,
    ),
    test_case("\\r\\n loads like \\n", `Quick, crlf_loads_as_lf),
    test_case("a lone \\r loads like \\n", `Quick, lone_cr_loads_as_lf),
    test_case(
      "a failed insertion ends the parse with None",
      `Quick,
      failed_insertion_is_none,
    ),
    test_case(
      "rescan: no incomplete tile -> same pair",
      `Quick,
      rescan_same_pair("let x = 1 in x + 2"),
    ),
    /* One shard only: a multi-shard orphan (`let x = 1`, missing its `in`)
       is presplit into single shards, which IS a change, by design. */
    test_case(
      "rescan: a one-shard incomplete tile with nothing to match -> same pair",
      `Quick,
      rescan_same_pair("fun x"),
    ),
    /* The segmented parser (#2610's load path) reads line endings the same
       way, so 100-character segments still split at a \r\n line end. */
    test_case(
      "\\r\\n segments like \\n",
      `Quick,
      () => {
        let text = n =>
          String.concat(
            ~sep=n,
            List.init(12, ~f=i =>
              "let a"
              ++ string_of_int(i)
              ++ " = "
              ++ string_of_int(i)
              ++ " in"
            ),
          )
          ++ n
          ++ "a11";
        let printed = n =>
          switch (Parser.to_segment(~root=Exp, text(n))) {
          | Some(seg) => MarkerParse.to_text(Zipper.unzip(seg))
          | None => fail("to_segment failed")
          };
        check(string, "same program", printed("\n"), printed("\r\n"));
      },
    ),
  ],
);
