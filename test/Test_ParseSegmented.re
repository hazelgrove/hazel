/* Parser.to_zipper_segmented, which MarkerParse.of_text now uses, against
   Parser.to_zipper, the char-by-char parser it replaces: the same zipper,
   printed losslessly with every hole as a marker, projectors included. The
   segmented parser is linear where to_zipper is quadratic (4 KB of prose
   took 15 s). Checked on every program in hazel-programs when it was
   written (128 programs and sections, all the same); these are the ones
   with projectors, which an earlier version dropped, and a plain one. On
   text that is not code the two can differ in where holes sit: see
   fresh_prose. */
open Alcotest;

let read = file => {
  let path =
    List.find(~f=Stdlib.Sys.file_exists, [file, "../../../" ++ file])
    |> Option.value(~default=file);
  let text = In_channel.read_all(path);
  Util.StringUtil.strip_final_newline(text);
};

let hole = Haz3lcore.MarkerParse.default_implicit_hole;
let printed = (z: option(Haz3lcore.Zipper.t)) =>
  Option.map(z, ~f=z =>
    Haz3lcore.MarkerParse.to_text(
      Haz3lcore.MarkerParse.strip_implicit_holes(~implicit_hole=hole, z),
    )
  );

let same_as_to_zipper = text => {
  let by_char = printed(Haz3lcore.Parser.to_zipper(~root=Exp, text));
  let segmented =
    printed(Haz3lcore.Parser.to_zipper_segmented(~root=Exp, text));
  check(bool, "parsed", true, Option.is_some(segmented));
  check(option(string), "the same zipper as to_zipper", by_char, segmented);
};

/* With the implicit holes kept: a piece molded without its left neighbour
   shows as an extra hole (`x ¿ -y`), which `printed` strips. */
let same_as_to_zipper_with_holes = text => {
  let show = Option.map(~f=Haz3lcore.MarkerParse.to_text);
  let by_char = show(Haz3lcore.Parser.to_zipper(~root=Exp, text));
  let segmented =
    show(Haz3lcore.Parser.to_zipper_segmented(~root=Exp, text));
  check(
    option(string),
    "the same zipper as to_zipper, holes and all",
    by_char,
    segmented,
  );
};

/* A split lands just after the operand: 100 characters, then a space. The
   next piece begins with a token whose mold depends on its left neighbour. */
let split_text = after => String.make(100, 'a') ++ " " ++ after;
let split_case = (name, after) =>
  test_case("a split before " ++ name, `Quick, () =>
    same_as_to_zipper_with_holes(split_text(after))
  );

let file_case = file =>
  test_case(Filename.basename(file), `Slow, () =>
    same_as_to_zipper(read(file))
  );

let prose_text = "Implement the `clean` function. It takes a gradebook (a list of labeled
tuples where every value is a String) and should return a new table with
two changes: convert columns to proper types, and add an overall grade.
Weighting: 1/3 quizzes, 1/3 midterm, 1/3 final. There are 2 quizzes, each
scored out of 10 points; the Midterm and Final are each out of 100. First
convert the quizzes to a percentage, then compute the grade out of 100.
Feel free to define any helper functions you may find useful. The task
reference to the right provides functions we think may be helpful.";

/* Text that is not code, where holes are inferred between juxtaposed
   forms: the words come back in order, but where one segment ends and the
   next begins, the final regrout can put a hole on the other side of a
   space, or add one (81 holes against to_zipper's 79 here). Code does not
   hit this: its segments end after complete forms that need no hole
   between them. to_zipper is not stable on such text either -- reparsing
   its own output of this prose grows it from 732 to 1044 characters. */
let fresh_prose = () => {
  let strip = s =>
    Str.global_replace(Str.regexp_string(hole), "", s)
    |> Str.global_replace(Str.regexp("[ \n]+"), " ");
  let by_char = printed(Haz3lcore.Parser.to_zipper(~root=Exp, prose_text));
  let segmented =
    printed(Haz3lcore.Parser.to_zipper_segmented(~root=Exp, prose_text));
  check(
    option(string),
    "the same text but for where holes sit",
    Option.map(~f=strip, by_char),
    Option.map(~f=strip, segmented),
  );
};

/* As terms too, not only as printed text: a
   binary and a unary minus print the same `-`. Ids, parentheses and
   projectors aside (Exp.fast_equal). */
let term_of = (z: option(Haz3lcore.Zipper.t)) =>
  Option.map(z, ~f=z =>
    Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term
  );
let same_terms = (text, by_char, segmented) =>
  check(
    bool,
    "the same term as to_zipper: " ++ String.prefix(text, 60),
    true,
    switch (term_of(by_char), term_of(segmented)) {
    | (Some(a), Some(b)) => Language.Exp.fast_equal(a, b)
    | (None, None) => true
    | (Some(_), None)
    | (None, Some(_)) => false
    },
  );

/* The remold of the joined pieces is in to_segment_with_manuals, so the
   parser's other callers get it too, not only the load fallback: to_term
   loaded `a - b` as `a ¿ -b` without it. splice_paste remolds again as it
   inserts the segment (Zipper.insert_segment), so it agrees with
   to_zipper either way; its case keeps it that way. */
let to_term_split_case = (name, after) =>
  test_case(
    "to_term, a split before " ++ name,
    `Quick,
    () => {
      let text = split_text(after);
      check(
        bool,
        "the same term as to_zipper",
        true,
        switch (
          term_of(Haz3lcore.Parser.to_zipper(~root=Exp, text)),
          Haz3lcore.Parser.to_term(text, ~root=Exp),
        ) {
        | (Some(a), Some(b)) => Language.Exp.fast_equal(a, b)
        | (None, None) => true
        | (Some(_), None)
        | (None, Some(_)) => false
        },
      );
    },
  );
let splice_paste_split_case = (name, after) =>
  test_case(
    "splice_paste, a split before " ++ name,
    `Quick,
    () => {
      let text = split_text(after);
      let show = Option.map(~f=Haz3lcore.MarkerParse.to_text);
      let by_char = Haz3lcore.Parser.to_zipper(~root=Exp, text);
      let pasted =
        Haz3lcore.Parser.splice_paste(
          text,
          Haz3lcore.Zipper.init(),
          ~root=Exp,
        );
      check(
        option(string),
        "pasted into an empty program: the same zipper as to_zipper, holes and all",
        show(by_char),
        show(pasted),
      );
      same_terms(text, by_char, pasted);
    },
  );

/* Inputs only the load fallback reads: an unfinished form at the end, a
   concave hole, and the confirmed split cases after one (the fast parser
   rejects the text before them, so the whole program goes to the
   fallback). Compared with the holes kept, and as terms. */
let fallback_shaped = [
  "let x = 1 in",
  "let f = fun x -> x + in f(1)",
  "case x | 1 => 2 | ",
  "(1 + 2",
  "[1, 2,",
  "1 + + 2",
  "1 + + 2\n" ++ String.make(100, 'a') ++ " - b",
  "1 + + 2\n" ++ String.make(100, 'f') ++ " (b)",
  "1 + + 2\n" ++ String.make(100, 'e') ++ " : Int",
];
let fallback_case = text =>
  test_case(
    "fallback-shaped: " ++ String.prefix(text, 24),
    `Quick,
    () => {
      same_as_to_zipper_with_holes(text);
      same_terms(
        text,
        Haz3lcore.Parser.to_zipper(~root=Exp, text),
        Haz3lcore.Parser.to_zipper_segmented(~root=Exp, text),
      );
    },
  );

let unclosed_case = (name, input) =>
  test_case(
    "newline in an unclosed " ++ name,
    `Quick,
    () => {
      let show = Option.map(~f=Haz3lcore.MarkerParse.to_text);
      for (pad in 0 to 99) {
        let text = String.make(pad, ' ') ++ input;
        let by_char = Haz3lcore.Parser.to_zipper(~root=Exp, text);
        let segmented = Haz3lcore.Parser.to_zipper_segmented(~root=Exp, text);
        let context = Printf.sprintf("%s with %d leading spaces", name, pad);
        check(bool, context, true, Option.is_some(by_char));
        check(option(string), context, show(by_char), show(segmented));
        same_terms(context, by_char, segmented);
      };
    },
  );

/* Every split position: the segmented parser splits at a top-level space,
   so 0 to 99 spaces of padding in front move every top-level space of a
   program through a split. Each program is parsed once by to_zipper (it is
   quadratic, so programs under sweep_cap bytes) and its 100 padded copies
   by the segmented parser, compared with the holes kept (the padding, a
   leading run of spaces, aside): a piece molded without its left neighbour
   shows as an extra hole there. As text, not terms: 100 terms of every
   program would take most of a minute and a gigabyte; the fallback-shaped
   cases above compare terms. */
let sweep_cap = 1500;
let rec hz_files = dir =>
  Stdlib.Sys.readdir(dir)
  |> Array.to_list
  |> List.sort(~compare=String.compare)
  |> List.concat_map(~f=f => {
       let path = Filename.concat(dir, f);
       Stdlib.Sys.is_directory(path)
         ? hz_files(path) : Filename.check_suffix(f, ".hz") ? [path] : [];
     });
let corpus_root =
  List.find(
    ~f=Stdlib.Sys.file_exists,
    ["hazel-programs", "../../../hazel-programs"],
  );
/* Every padding of every program is a few thousand parses, minutes of
   them: so the extended run sweeps three programs of 800 to 1,100 bytes,
   and HAZEL_SPLIT_SWEEP=all sweeps every program under sweep_cap bytes. */
let sweep_default = [
  "example-programs-dot-product.hz",
  "table-api-utilities-select.hz",
  "errors-using-tables-midfinal.hz",
];
let split_sweep = Sys.getenv("HAZEL_SPLIT_SWEEP");
/* As in QCheck_alcotest, only "1" and "true" turn on the long run. */
let long_run =
  switch (Sys.getenv("QCHECK_LONG")) {
  | Some("1" | "true") => true
  | Some(_)
  | None => false
  };
let sweep_files =
  switch (corpus_root) {
  | None => []
  | Some(root) =>
    let all = Option.equal(String.equal, split_sweep, Some("all"));
    hz_files(root)
    |> List.filter(~f=f =>
         if (all) {
           Int64.(
             In_channel.with_file(f, ~f=In_channel.length)
             < of_int(sweep_cap)
           );
         } else {
           List.mem(
             sweep_default,
             Filename.basename(f),
             ~equal=String.equal,
           );
         }
       );
  };
let sweep = () => {
  let show = Option.map(~f=Haz3lcore.MarkerParse.to_text);
  let drop_pad = (pad, s) =>
    String.length(s) >= pad
    && String.equal(String.prefix(s, pad), String.make(pad, ' '))
      ? String.drop_prefix(s, pad) : s;
  let bad =
    sweep_files
    |> List.concat_map(~f=file => {
         let text = read(file);
         let expect = show(Haz3lcore.Parser.to_zipper(~root=Exp, text));
         List.init(100, ~f=pad => pad)
         |> List.filter_map(~f=pad => {
              let got =
                show(
                  Haz3lcore.Parser.to_zipper_segmented(
                    ~root=Exp,
                    String.make(pad, ' ') ++ text,
                  ),
                )
                |> Option.map(~f=drop_pad(pad));
              Option.equal(String.equal, got, expect)
                ? None
                : Some(
                    Printf.sprintf(
                      "%s with %d spaces in front",
                      Filename.basename(file),
                      pad,
                    ),
                  );
            });
       });
  check(
    list(string),
    Printf.sprintf(
      "corpus programs under %d bytes (%d), each split position, holes kept",
      sweep_cap,
      List.length(sweep_files),
    ),
    [],
    List.take(bad, 10),
  );
};

let tests = (
  "Parser.Segmented",
  /* The sweep takes about 44 s, so it runs only in the extended run
     (QCHECK_LONG, make ci-extended) or when asked for with
     HAZEL_SPLIT_SWEEP, not on every push; the fallback-shaped and split
     cases below cover the known regressions on every push. */
  (
    long_run || Option.is_some(split_sweep)
      ? [test_case("every split position of the corpus", `Slow, sweep)] : []
  )
  @ List.map(~f=fallback_case, fallback_shaped)
  @ [
    unclosed_case("string", "\"abc\nx\"s\" + 1"),
    unclosed_case("quoted label", "`abc\nx`s` = 1"),
    test_case("fresh prose", `Quick, fresh_prose),
    split_case("a binary minus", "- b"),
    split_case("an application's parentheses", "(b)"),
    split_case("an ascription", ": Int"),
    to_term_split_case("a binary minus", "- b"),
    splice_paste_split_case("a binary minus", "- b"),
    file_case("hazel-programs/docs/reference/probes.hz"),
    file_case("hazel-programs/docs/reference/cards.hz"),
    file_case("hazel-programs/docs/reference/tables.hz"),
    file_case("hazel-programs/docs/reference/tuples.hz"),
    file_case("hazel-programs/docs/b2t2/example-programs-dot-product.hz"),
  ],
);
