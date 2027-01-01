open Alcotest;
open Language;
open IdTagged.FreshGrammar;

/* The string builtins index by grapheme cluster. These tests pin that unit
   down, and in particular that string_search's result is in the same unit
   string_sub consumes. */

let imp_of = (name: string): (DHExp.t => BuiltinsUtil.outcome) => {
  let named = (f: BuiltinsUtil.fn) => String.equal(f.name, name);
  switch (List.find(~f=named, BuiltinsBase.string_fns)) {
  | Some(f) => f.imp
  | None => failwith("unknown string builtin: " ++ name)
  };
};

let call1 = (name: string, arg: string) => imp_of(name, Exp.string(arg));
let call = (name: string, args) => imp_of(name, Exp.tuple(args));

let as_string = (d: BuiltinsUtil.outcome): string =>
  switch (d) {
  | Some(Ok(d)) =>
    switch (DHExp.term_of(d)) {
    | Atom(String(s)) => s
    | _ => failwith("expected a String result, got " ++ DHExp.show(d))
    }
  | Some(Error(_)) => failwith("builtin raised a dynamic error")
  | None => failwith("builtin did not reduce")
  };

let as_int = (d: BuiltinsUtil.outcome): int =>
  switch (d) {
  | Some(Ok(d)) =>
    switch (DHExp.term_of(d)) {
    | Atom(Int(i)) => Bigint.to_int(i) |> Option.value_exn
    | _ => failwith("expected an Int result, got " ++ DHExp.show(d))
    }
  | Some(Error(_)) => failwith("builtin raised a dynamic error")
  | None => failwith("builtin did not reduce")
  };

let as_bool = (d: BuiltinsUtil.outcome): bool =>
  switch (d) {
  | Some(Ok(d)) =>
    switch (DHExp.term_of(d)) {
    | Atom(Bool(b)) => b
    | _ => failwith("expected a Bool result, got " ++ DHExp.show(d))
    }
  | Some(Error(_)) => failwith("builtin raised a dynamic error")
  | None => failwith("builtin did not reduce")
  };

let as_strings = (d: BuiltinsUtil.outcome): list(string) =>
  switch (d) {
  | Some(Ok(d)) =>
    switch (DHExp.term_of(d)) {
    | ListLit((ds, _)) => List.map(~f=d => as_string(Some(Ok(d))), ds)
    | _ => failwith("expected a list result, got " ++ DHExp.show(d))
    }
  | Some(Error(_)) => failwith("builtin raised a dynamic error")
  | None => failwith("builtin did not reduce")
  };

let is_index_error = (d: BuiltinsUtil.outcome): bool =>
  switch (d) {
  | Some(Error(IndexOutOfBounds)) => true
  | Some(Error(_) | Ok(_))
  | None => false
  };

let grin = "\xF0\x9F\x98\x80"; /* U+1F600 */
let family = "\xF0\x9F\x91\xA8\xE2\x80\x8D\xF0\x9F\x91\xA9\xE2\x80\x8D\xF0\x9F\x91\xA7\xE2\x80\x8D\xF0\x9F\x91\xA6"; /* ZWJ family */
let e_combining = "e\xCC\x81"; /* e + U+0301 */
let e_acute = "\xC3\xA9"; /* U+00E9 */
let nbsp = "\xC2\xA0"; /* U+00A0 */
let middot = "\xC2\xB7"; /* U+00B7 */

let length_tests = [
  test_case(
    "string_length counts graphemes, not bytes",
    `Quick,
    () => {
      check(int, "ascii", 5, as_int(call1("string_length", "hello")));
      check(int, "emoji", 1, as_int(call1("string_length", grin)));
      check(
        int,
        "combining mark",
        1,
        as_int(call1("string_length", e_combining)),
      );
      check(int, "zwj family", 1, as_int(call1("string_length", family)));
      check(
        int,
        "mixed",
        5,
        as_int(call1("string_length", "h" ++ e_acute ++ "llo")),
      );
    },
  ),
];

let sub_tests = {
  let sub = (s, i, n) =>
    call("string_sub", [Exp.string(s), Exp.int(i), Exp.int(n)]);
  [
    test_case(
      "string_sub slices whole clusters",
      `Quick,
      () => {
        let s = grin ++ "abc";
        check(string, "leading emoji", grin, as_string(sub(s, 0, 1)));
        check(
          int,
          "emoji slice is intact utf-8",
          4,
          String.length(as_string(sub(s, 0, 1))),
        );
        check(string, "after the emoji", "ab", as_string(sub(s, 1, 2)));
        check(string, "whole string", s, as_string(sub(s, 0, 4)));
        check(
          string,
          "zwj family is one cluster",
          family,
          as_string(sub("a" ++ family ++ "b", 1, 1)),
        );
      },
    ),
    test_case(
      "string_sub out of range gives an error hole",
      `Quick,
      () => {
        check(
          bool,
          "len past end",
          true,
          is_index_error(sub(grin ++ "abc", 0, 5)),
        );
        check(
          bool,
          "negative index",
          true,
          is_index_error(sub("abc", -1, 1)),
        );
        check(
          bool,
          "negative length",
          true,
          is_index_error(sub("abc", 1, -1)),
        );
        check(
          bool,
          "index past end",
          true,
          is_index_error(sub("abc", 4, 0)),
        );
      },
    ),
  ];
};

let search_tests = {
  let search = (re, s, i) =>
    call("string_search", [Exp.string(re), Exp.string(s), Exp.int(i)]);
  let sub = (s, i, n) =>
    call("string_sub", [Exp.string(s), Exp.int(i), Exp.int(n)]);
  [
    test_case(
      "string_search returns a grapheme index",
      `Quick,
      () => {
        check(int, "ascii", 0, as_int(search("h.+z", "hazel", 0)));
        check(int, "not found", -1, as_int(search("foo", "hazel", 0)));
        check(
          int,
          "after an emoji",
          2,
          as_int(search("hazel", grin ++ " hazel", 0)),
        );
        check(
          int,
          "start index is in graphemes too",
          3,
          as_int(search("a", grin ++ "a" ++ grin ++ "a", 2)),
        );
      },
    ),
    test_case(
      "string_search finds the end anchor only up to the last boundary",
      `Quick,
      () => {
        check(int, "at end", 3, as_int(search("$", "abc", 3)));
        check(int, "past end", -1, as_int(search("$", "abc", 4)));
      },
    ),
    test_case(
      "string_sub(s, string_search(...), n) composes",
      `Quick,
      () => {
        let s = grin ++ " hazel";
        let i = as_int(search("hazel", s, 0));
        check(string, "extracted match", "hazel", as_string(sub(s, i, 5)));
      },
    ),
  ];
};

let split_tests = {
  let split = (sep, s) =>
    call("string_split", [Exp.string(sep), Exp.string(s)]);
  [
    test_case(
      "string_split on a multi-byte separator",
      `Quick,
      () => {
        check(
          list(string),
          "U+00B7",
          ["a", "b", "c"],
          as_strings(split(middot, "a" ++ middot ++ "b" ++ middot ++ "c")),
        );
        check(
          list(string),
          "emoji separator",
          ["a", "b"],
          as_strings(split(grin, "a" ++ grin ++ "b")),
        );
      },
    ),
    test_case("string_split on an empty separator gives graphemes", `Quick, () =>
      check(
        list(string),
        "clusters",
        ["a", grin],
        as_strings(split("", "a" ++ grin)),
      )
    ),
    test_case(
      "string_split still handles ascii and metacharacters",
      `Quick,
      () => {
        check(
          list(string),
          "ascii",
          ["a", "c"],
          as_strings(split("b", "abc")),
        );
        check(
          list(string),
          "separator is literal",
          ["a", "c"],
          as_strings(split(".*", "a.*c")),
        );
      },
    ),
  ];
};

let case_tests = [
  test_case(
    "case mapping covers non-ascii",
    `Quick,
    () => {
      check(
        string,
        "ascii up",
        "HELLO",
        as_string(call1("string_uppercase", "hello")),
      );
      check(
        string,
        "ascii down",
        "hello",
        as_string(call1("string_lowercase", "HELLO")),
      );
      check(
        string,
        "latin-1 up",
        "H\xC3\x89LLO",
        as_string(call1("string_uppercase", "h" ++ e_acute ++ "llo")),
      );
      check(
        string,
        "greek down",
        "\xCE\xB1\xCE\xB2\xCE\xB3",
        as_string(call1("string_lowercase", "\xCE\x91\xCE\x92\xCE\x93")),
      );
      check(
        string,
        "cyrillic up",
        "\xD0\x9F\xD0\xA0\xD0\x98\xD0\x92\xD0\x95\xD0\xA2",
        as_string(
          call1(
            "string_uppercase",
            "\xD0\xBF\xD1\x80\xD0\xB8\xD0\xB2\xD0\xB5\xD1\x82",
          ),
        ),
      );
    },
  ),
  test_case(
    "capitalize works on the first grapheme",
    `Quick,
    () => {
      check(
        string,
        "ascii",
        "Hello",
        as_string(call1("string_capitalize", "hello")),
      );
      check(
        string,
        "ascii down",
        "hello",
        as_string(call1("string_uncapitalize", "Hello")),
      );
      check(
        string,
        "precomposed",
        "\xC3\x89tude",
        as_string(call1("string_capitalize", e_acute ++ "tude")),
      );
      check(
        string,
        "decomposed cluster stays one cluster",
        "E\xCC\x81tude",
        as_string(call1("string_capitalize", e_combining ++ "tude")),
      );
      check(
        string,
        "uncapitalize",
        e_acute ++ "tude",
        as_string(call1("string_uncapitalize", "\xC3\x89tude")),
      );
      check(string, "empty", "", as_string(call1("string_capitalize", "")));
      check(
        string,
        "leading emoji is untouched",
        grin ++ "ok",
        as_string(call1("string_capitalize", grin ++ "ok")),
      );
    },
  ),
];

let regex_tests = {
  let matches = (re, s) =>
    call("string_match", [Exp.string(re), Exp.string(s)]);
  let replace = (re, s, by) =>
    call(
      "string_replace",
      [Exp.string(re), Exp.string(s), Exp.string(by)],
    );
  [
    test_case(
      "string_match sees code points, not bytes",
      `Quick,
      () => {
        check(bool, "ascii true", true, as_bool(matches("hazel", "hazel")));
        check(
          bool,
          "ascii false",
          false,
          as_bool(matches("hazel", "world")),
        );
        check(
          bool,
          "dot spans a 2-byte char",
          true,
          as_bool(matches("^.$", e_acute)),
        );
        check(
          bool,
          "dot spans an astral char",
          true,
          as_bool(matches("^.$", grin)),
        );
      },
    ),
    test_case(
      "string_replace keeps utf-8 well-formed",
      `Quick,
      () => {
        check(
          string,
          "ascii",
          "worldworld",
          as_string(replace("ha*zel", "hazelhzel", "world")),
        );
        check(
          string,
          "replacing a 2-byte char",
          "Xtude",
          as_string(replace("^.", e_acute ++ "tude", "X")),
        );
        check(
          string,
          "replacement is literal",
          "$&b",
          as_string(replace("a", "ab", "$&")),
        );
      },
    ),
  ];
};

let trim_tests = [
  test_case(
    "string_trim removes unicode whitespace",
    `Quick,
    () => {
      check(
        string,
        "ascii",
        "hi",
        as_string(call1("string_trim", "  hi\n")),
      );
      check(
        string,
        "nbsp",
        "hi",
        as_string(call1("string_trim", nbsp ++ " hi " ++ nbsp)),
      );
      check(
        string,
        "interior is kept",
        "a b",
        as_string(call1("string_trim", " a b ")),
      );
    },
  ),
];

let escape_tests = {
  let escaped = s => as_string(call1("string_escaped", s));
  let unescaped = s => as_string(call1("string_unescaped", s));
  [
    test_case(
      "string_escaped leaves non-ascii readable",
      `Quick,
      () => {
        check(string, "backslash", "\\\\hello", escaped("\\hello"));
        check(string, "newline", "a\\nb", escaped("a\nb"));
        check(string, "quote", "a\\\"b", escaped("a\"b"));
        check(
          string,
          "accented",
          "h" ++ e_acute ++ "llo",
          escaped("h" ++ e_acute ++ "llo"),
        );
        check(string, "emoji", grin, escaped(grin));
      },
    ),
    test_case(
      "escaped/unescaped round trip",
      `Quick,
      () => {
        let roundtrip = s =>
          check(string, "roundtrip", s, unescaped(escaped(s)));
        roundtrip("hello");
        roundtrip("a\"b\\c\nd\te");
        roundtrip("\x00\x01\x1F\x7F");
        roundtrip("h" ++ e_acute ++ "llo " ++ grin);
        roundtrip(family);
        roundtrip(e_combining);
      },
    ),
  ];
};

/* Compare to segmentation of the whole text, including across joins. */
let texts = {
  let chunks =
    List.map(Test_Unicode.corpus, ~f=snd)
    @ ["$&", "\\\"", "\x00", "\r", "\n"];
  QCheck.make(
    ~print=QCheck.Print.string,
    QCheck.Gen.(
      map(String.concat, list_size(int_range(0, 5), oneof_list(chunks)))
    ),
  );
};

let past_end = QuickAndSlow.aim(~minimum=20, "past end");
let multi_byte = QuickAndSlow.aim(~minimum=50, "multibyte text");

/* An empty match is at the requested boundary, or absent past the last one. */
let empty_match = (s, n, i) => {
  let search =
    call("string_search", [Exp.string(""), Exp.string(s), Exp.int(i)]);
  as_int(search) == (i > n ? (-1) : max(0, i));
};

/* Empty-separator split, length and every valid slice count the same clusters. */
let clusters_agree = (s, clusters, i, len) => {
  let n = List.length(clusters);
  let split = call("string_split", [Exp.string(""), Exp.string(s)]);
  let args = Exp.tuple([Exp.string(s), Exp.int(i), Exp.int(len)]);
  let result = imp_of("string_sub", args);
  let slice =
    if (i < 0 || len < 0 || i + len > n) {
      is_index_error(result);
    } else {
      String.equal(
        as_string(result),
        String.concat(List.take(List.drop(clusters, i), len)),
      );
    };
  slice
  && as_int(call1("string_length", s)) == n
  && List.equal(String.equal, as_strings(split), clusters);
};

/* Starts outside machine range still distinguish the two sides of zero.
   No such index or length can describe a valid slice. */
let huge_offsets = s => {
  let search = i =>
    call(
      "string_search",
      [Exp.string(""), Exp.string(s), Exp.big_int(i)],
    );
  let huge = Bigint.(of_int(Int.max_value) + of_int(2));
  let bad_slice = (i, len) => {
    let arg = Exp.tuple([Exp.string(s), Exp.big_int(i), Exp.big_int(len)]);
    let op = Exp.ap(Forward, Exp.builtin_fun("string_sub"), arg);
    Test_Evaluator_Prelude.evaluation_test(
      "out-of-range slice",
      Exp.dynamic_error_hole(op, IndexOutOfBounds),
      op,
    );
  };
  check(int, "huge start", -1, as_int(search(huge)));
  check(int, "huge negative start", 0, as_int(search(Bigint.neg(huge))));
  bad_slice(huge, Bigint.zero);
  bad_slice(Bigint.zero, huge);
};

let offsets = QCheck.int_range(-2, 12);
let grapheme_tests =
  QuickAndSlow.law(
    ~quick=24,
    ~count=300,
    ~aims=[past_end, multi_byte],
    "String slices and empty matches use whole-text grapheme boundaries",
    QCheck.triple(texts, offsets, offsets),
    ((s, i, len)) => {
      let clusters = Test_Unicode.reference_graphemes(s);
      let n = List.length(clusters);
      if (i > n) {
        QuickAndSlow.reach(past_end);
      };
      if (String.length(s) > n) {
        QuickAndSlow.reach(multi_byte);
      };
      huge_offsets(s);
      clusters_agree(s, clusters, i, len) && empty_match(s, n, i);
    },
  );

/* Splitting and matching a literal dot must preserve every empty field.
   Replacements, including dollar references, are data. */
let literal_dot = (s, by) => {
  let pieces = String.split(s, ~on='.');
  let args = [Exp.string("\\."), Exp.string(s)];
  let parts =
    Exp.list_lit(~ty=Typ.string(), List.map(pieces, ~f=Exp.string));
  check(
    list(string),
    "literal split",
    pieces,
    as_strings(call("string_split", [Exp.string("."), Exp.string(s)])),
  );
  check(
    string,
    "join",
    String.concat(~sep=by, pieces),
    as_string(call("string_join", [Exp.string(by), parts])),
  );
  check(
    bool,
    "match",
    String.contains(s, '.'),
    as_bool(call("string_match", args)),
  );
  check(
    string,
    "replace",
    String.concat(~sep=by, pieces),
    as_string(call("string_replace", args @ [Exp.string(by)])),
  );
};

/* Escaping arbitrary mixtures of controls and Unicode is reversible. */
let escape_roundtrip = s => {
  let escaped = as_string(call1("string_escaped", s));
  check(
    string,
    "unescape",
    s,
    as_string(call1("string_unescaped", escaped)),
  );
};

let literal_tests =
  QuickAndSlow.law(
    ~quick=20,
    ~count=200,
    "Split, join and regex replacement preserve literal fields and escapes",
    QCheck.pair(texts, texts),
    ((s, by)) => {
      literal_dot(s, by);
      literal_dot("." ++ s ++ "..", "$&" ++ by);
      escape_roundtrip(s);
      true;
    },
  );

let tests = (
  "Builtins.String",
  length_tests
  @ sub_tests
  @ search_tests
  @ split_tests
  @ case_tests
  @ regex_tests
  @ trim_tests
  @ escape_tests
  @ grapheme_tests
  @ literal_tests,
);
