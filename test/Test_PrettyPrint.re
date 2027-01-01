open Alcotest;
open Haz3lcore;

let exp_to_segment_settings: ExpToSegment.Settings.t = {
  secondary: AutoFormat,
  parenthesization: Defensive,
  label_format: QuoteWhenNecessary,
  inline: false,
  fold_case_clauses: false,
  fold_fn_bodies: `NoFold,
  hide_fixpoints: false,
  show_ascriptions: true,
  show_filters: true,
  show_unknown_as_hole: true,
  use_literal_lexemes: true,
  hole_tiles: false,
  show_implicit_quantifiers: true,
  cut_types: false,
  project_tables: false,
};

let segmentize =
  ExpToSegment.exp_to_segment(
    ~ctx=ExpToSegment.in_scope_everywhere,
    ~settings=exp_to_segment_settings,
  );

let format =
    (~width=80, ~settings=PrettySegment.default_settings, input: string)
    : string => {
  switch (Parser.to_term(input, ~root=Exp)) {
  | Some(exp) =>
    let segment = segmentize(exp);
    let pretty = PrettySegment.prettify(~width, ~settings, segment);
    Printer.of_segment(~holes="?", pretty)
    |> Util.StringUtil.trim_trailing_whitespace;
  | None => failwith("Failed to parse: " ++ input)
  };
};

/* Segment-path formatter: preserves comments (like the CLI does).
   Uses Parser.to_segment instead of Parser.to_term. */
let format_seg =
    (~width=80, ~settings=PrettySegment.default_settings, input: string)
    : string => {
  switch (Parser.to_segment(input, ~root=Exp)) {
  | Some(segment) =>
    let pretty = PrettySegment.prettify(~width, ~settings, segment);
    /* Pretty output must be a fixpoint of Format: prettify defers
       linebreak indentation to Indentation.level_map, the editor's
       single indentation authority */
    let refixed = {
      let map = Indentation.level_map(pretty);
      Indentation.fix_indentation_in_segment(map, pretty);
    };
    check(
      string,
      "prettify output is Format-fixpoint",
      Printer.of_segment(~holes="?", pretty),
      Printer.of_segment(~holes="?", refixed),
    );
    Printer.of_segment(~holes="?", pretty)
    |> Util.StringUtil.trim_trailing_whitespace;
  | None => failwith("Failed to parse: " ++ input)
  };
};

let test_format_seg =
    (
      ~name,
      ~width=80,
      ~settings=PrettySegment.default_settings,
      ~input,
      ~expected,
      (),
    )
    : test_case(_) =>
  test_case(name, `Quick, () =>
    check(string, name, expected, format_seg(~width, ~settings, input))
  );

let test_format =
    (
      ~name,
      ~width=80,
      ~settings=PrettySegment.default_settings,
      ~input,
      ~expected,
      (),
    )
    : test_case(_) =>
  test_case(name, `Quick, () =>
    check(string, name, expected, format(~width, ~settings, input))
  );

/* === Flat (fits on one line) === */

/* Programs with minuses before numbers, names and other minuses, and dots
   after them, spaced as Format writes them but for the space after a minus. */
let gen_signed_program: QCheck.Gen.t(string) = {
  open QCheck.Gen;
  let atom =
    oneof_list([
      "x",
      "1",
      "1.5",
      "- 1",
      "-2.5",
      "- - 1",
      "- x",
      "1 .x",
      "- 1 .x",
      "1. .x",
      "(- 1)(x)",
      "f(- 1)",
      "[- 1, 2]",
      "x.a",
    ]);
  let operator = oneof_list([" + ", " - ", " * ", " ** ", " :: ", " == "]);
  let chain = operand => {
    let* first = operand;
    let+ rest = list_size(int_range(0, 3), pair(operator, operand));
    String.concat([first, ...List.map(rest, ~f=((op, e)) => op ++ e)]);
  };
  let form = operand =>
    oneof([
      map(e => "case x | - 1 => " ++ e ++ " end", operand),
      map(e => "(let a = - 1 in " ++ e ++ ")", operand),
      map(e => "[fun - 1 -> " ++ e ++ "]", operand),
      map(e => "(" ++ e ++ ")", chain(operand)),
    ]);
  chain(oneof_weighted([(4, atom), (1, form(atom))]));
};

/* A minus with space between it and the digits of its number. */
let rec loose_sign = (seg: Segment.t): bool =>
  switch (seg) {
  | [Tile({ form: Compound(UnaryMinus), _ }), Secondary(_), ...rest] =>
    switch (List.drop_while(rest, ~f=Piece.is_secondary)) {
    | [Tile({ form: Tok(n), _ }), ..._]
        when
          !Token.begins_with_potential_operator(n)
          && (Token.is_int(n) || Token.is_float(n)) =>
      true
    | _ => loose_sign(rest)
    }
  | [Tile(t), ...rest] =>
    List.exists(t.children, ~f=loose_sign) || loose_sign(rest)
  | [_, ...rest] => loose_sign(rest)
  | [] => false
  };

let read_program = text => Option.value_exn(Parser.to_term(text, ~root=Exp));
let print_formatted = Printer.of_segment(~holes="?", ~refractors=[]);
let format_at = (width, text) =>
  PrettySegment.prettify(
    ~width,
    Option.value_exn(Parser.to_segment(text, ~root=Exp)),
  );

/* Formatting a program keeps the program. */
let format_keeps_the_program = (~text, ~once) =>
  Language.Printed.equal.exp(read_program(text), read_program(once));

/* Only comment continuation rows can move, by the opening hash's shift
   and stopping at column zero. The comment starts the first line. */
let format_keeps_token_text = (~text, ~once) => {
  let tokens = source =>
    AtOnce.zipper(source)
    |> Zipper.unselect_and_zip
    |> Test_CompletionScoreboard.tokens_with_ids(
         ~include_comments_and_projectors=true,
       )
    |> List.map(~f=snd);
  let shift = Token.leading_spaces(once) - Token.leading_spaces(text);
  let expected = token =>
    Token.is_comment(token)
      ? Token.shift_continuation_rows(shift, token) : token;
  List.equal(
    String.equal,
    List.map(tokens(text), ~f=expected),
    tokens(once),
  );
};

/* CLI format prints exactly what the editor's Pretty action prints. */
let format_matches_editor = (~text, ~once) => {
  let formatted =
    Test_Editing.perform(AtOnce.zipper(text), [Format(Pretty)]);
  String.equal(Printer.of_zipper(~holes="?", formatted), once);
};

let gen_multiline_program = {
  open QCheck.Gen;
  let body = {
    let* tail = oneof_list([" ", "\t", " \t "]);
    let* blank = oneof_list(["", "    ", "\t"]);
    let+ indent = oneof_list(["", " ", "    ", "\t"]);
    "a" ++ tail ++ "\n" ++ blank ++ "\n" ++ indent ++ "b";
  };
  let* margin = oneof_list([" ", "  ", "      "]);
  let* comment = body;
  let* label = body;
  let+ value = body;
  margin
  ++ "#"
  ++ comment
  ++ "#  \n("
  ++ Token.label_quote(label)
  ++ "="
  ++ Token.string_quote(value)
  ++ ")";
};

let formatting_multiline =
  QuickAndSlow.law(
    ~quick=5,
    ~count=100,
    "formatting preserves multiline tokens and their program",
    QCheck.make(~print=String.escaped, gen_multiline_program),
    text => {
      let once =
        FormatSource.format(~implicit_hole="?", ~width=80, text)
        |> Option.value_exn;
      let fails = property =>
        QCheck.Test.fail_reportf("%s: %S became %S", property, text, once);
      (
        format_keeps_token_text(~text, ~once)
        || fails("format_keeps_token_text")
      )
      && (
        format_keeps_the_program(~text, ~once)
        || fails("format_keeps_the_program")
      )
      && (
        format_matches_editor(~text, ~once) || fails("format_matches_editor")
      );
    },
  );

/* After Format, every minus of a number stands against its digits. */
let format_puts_each_minus_on_its_digits = formatted =>
  !loose_sign(formatted);

/* Formatting a formatted program changes nothing. */
let format_twice_changes_nothing = (~once, ~twice) =>
  String.equal(once, twice);

/* Older than the signs: widths count the whitespace inside a tile, so where
   the first Format broke a line inside one, a second may move line breaks.
   Excused there, if nothing but whitespace differs. */
let rec breaks_inside_a_tile = (seg: Segment.t): bool =>
  List.exists(
    seg,
    ~f=
      fun
      | Tile(t) =>
        List.exists(t.children, ~f=child =>
          List.exists(child, ~f=Piece.is_linebreak)
          || breaks_inside_a_tile(child)
        )
      | _ => false,
  );
let same_but_whitespace = (a, b) => {
  let squeeze = String.filter(~f=c => !Char.is_whitespace(c));
  String.equal(squeeze(a), squeeze(b));
};

let formatting_signs = {
  let compared =
    QuickAndSlow.aim(~minimum=700, "compared for a second Format");
  let excused = QuickAndSlow.aim(~maximum=10, "excused a second Format");
  QuickAndSlow.law(
    ~quick=10,
    ~count=1000,
    ~aims=[compared, excused],
    "formatting keeps a program with minuses, and its signs on its numbers",
    QCheck.pair(
      QCheck.make(~print=Fn.id, gen_signed_program),
      QCheck.oneof_list([10, 20, 80]),
    ),
    ((text, width)) => {
      let formatted = format_at(width, text);
      let once = print_formatted(formatted);
      let twice = print_formatted(format_at(width, once));
      let fails = property =>
        QCheck.Test.fail_reportf(
          "%s: %s formatted as %s",
          property,
          text,
          once,
        );
      let excuse =
        !format_twice_changes_nothing(~once, ~twice)
        && breaks_inside_a_tile(formatted)
        && same_but_whitespace(once, twice);
      QuickAndSlow.reach(excuse ? excused : compared);
      if (!format_keeps_the_program(~text, ~once)) {
        fails("format_keeps_the_program");
      } else if (!format_puts_each_minus_on_its_digits(formatted)) {
        fails("format_puts_each_minus_on_its_digits");
      } else {
        excuse
        || format_twice_changes_nothing(~once, ~twice)
        || fails("format_twice_changes_nothing");
      };
    },
  );
};

let flat_tests = [
  test_format(~name="Integer literal", ~input="42", ~expected="42", ()),
  test_format(
    ~name="Literal negation in the result view",
    ~input="fun x -> (x - -5, -1.5, - (-2), - x)",
    ~expected="fun x -> (x - -5, -1.5, - (-2), - x)",
    (),
  ),
  test_format_seg(
    ~name="A minus hugs the digits but stays apart from another minus",
    ~input="(- 1, - -2, 1 - -3)",
    ~expected="(-1, - -2, 1 - -3)",
    (),
  ),
  test_case(
    "Typed spaces in brackets do not move the breaks",
    `Quick,
    () => {
      let once = print_formatted(format_at(20, "[      1 ] + 2"));
      check(string, "first", "[1] + 2", once);
      check(string, "second", once, print_formatted(format_at(20, once)));
    },
  ),
  /* The space that the first Format takes out must not count in its widths. */
  test_case("A sign's space does not move the breaks", `Quick, () =>
    List.iter(
      [
        (17, "[- 1] + 22", "[-1] + 22"),
        (12, "(- 1) - y - z", "(-1) - y - z"),
      ],
      ~f=((width, input, expected)) => {
        let format = text =>
          Printer.of_segment(
            ~holes="?",
            ~refractors=[],
            PrettySegment.prettify(
              ~width,
              Option.value_exn(Parser.to_segment(text, ~root=Exp)),
            ),
          );
        check(string, "first", expected, format(input));
        check(string, "second", expected, format(format(input)));
      },
    )
  ),
  test_case(
    "A projection dot stays separate from the digits",
    `Quick,
    () => {
      let input = "- 1 .x";
      let once = format_seg(input);
      let read = text =>
        switch (Parser.to_term(text, ~root=Exp)) {
        | Some(exp) => exp
        | None => fail("Failed to parse: " ++ text)
        };
      check(
        bool,
        "same term",
        true,
        Language.Printed.equal.exp(read(input), read(once)),
      );
      check(string, "spacing", "-1 .x", once);
      check(string, "stable formatting", once, format_seg(once));
    },
  ),
  test_case(
    "Compound operands before a projection dot are formatted and wrapped",
    `Quick,
    () => {
      check(
        string,
        "tuple before dot formatted",
        "(aaaa = 1 + 2, bbbb = 3).aaaa",
        format_seg("(aaaa=1+2,bbbb=3).aaaa"),
      );
      check(
        string,
        "tuple before dot wrapped at narrow width",
        "(\n  aaaa = 1 + 2,\n  bbbb = 3\n).aaaa",
        format_seg(~width=20, "(aaaa=1+2,bbbb=3).aaaa"),
      );
      check(
        string,
        "module before dot formatted",
        "{\n  let x = 1;\n  let y = 2\n}.x",
        format_seg("{let x=1;let y=2}.x"),
      );
    },
  ),
  test_format(
    ~name="Simple let",
    ~input="let x = 5 in x + 1",
    ~expected={|let x = 5 in
x + 1|},
    (),
  ),
  test_format(
    ~name="If-then-else flat",
    ~input="if true then 1 else 2",
    ~expected="if true then 1 else 2",
    (),
  ),
  test_format(
    ~name="Function flat",
    ~input="fun x -> x + 1",
    ~expected="fun x -> x + 1",
    (),
  ),
  test_format(
    ~name="Tuple flat",
    ~input="(1, 2, 3)",
    ~expected="(1, 2, 3)",
    (),
  ),
  test_format(
    ~name="List flat",
    ~input="[1, 2, 3]",
    ~expected="[1, 2, 3]",
    (),
  ),
  test_format(~name="Tight application", ~input="f(5)", ~expected="f(5)", ()),
  test_format(
    ~name="Arithmetic flat",
    ~input="1 + 2 * 3",
    ~expected="1 + 2 * 3",
    (),
  ),
];

/* === Breaking (needs line breaks) === */

let breaking_tests = [
  test_format(
    ~name="Let breaks body",
    ~width=15,
    ~input="let x = 5 in x + 1",
    ~expected={|let x = 5 in
x + 1|},
    (),
  ),
  test_format(
    ~name="If breaks before keywords",
    ~width=15,
    ~input="if true then 1 else 2",
    ~expected={|if true
then 1
else 2|},
    (),
  ),
  test_format(
    ~name="Fun breaks body",
    ~width=15,
    ~input="fun x -> fun y -> x + y",
    ~expected={|fun x ->
  fun y -> x + y|},
    (),
  ),
  test_format(
    ~name="Nested lets break sequentially",
    ~width=25,
    ~input="let x = 1 in let y = 2 in let z = x + y in z * 2",
    ~expected={|let x = 1 in
let y = 2 in
let z = x + y in
z * 2|},
    (),
  ),
  test_format(
    ~name="Let breaks binding when narrow",
    ~width=15,
    ~input="let x = 1 in let y = 2 in let z = x + y in z * 2",
    ~expected={|let x = 1 in
let y = 2 in
let z =
  x + y in
z * 2|},
    (),
  ),
  test_format(
    ~name="Infix all-or-nothing",
    ~width=10,
    ~input="1 + 2 + 3 + 4 + 5",
    ~expected={|1
+ 2
+ 3
+ 4
+ 5|},
    (),
  ),
  test_format_seg(
    ~name="Wide Unicode strings count display columns toward width",
    ~width=10,
    ~input={|("界", "界")|},
    ~expected={|(
  "界",
  "界"
)|},
    (),
  ),
];

/* === Delimiters (parens, brackets) === */

let delimiter_tests = [
  test_format(
    ~name="Tuple breaks vertically",
    ~width=10,
    ~input="(1, 2, 3, 4, 5)",
    ~expected={|(
  1,
  2,
  3,
  4,
  5
)|},
    (),
  ),
  test_format(
    ~name="List breaks vertically",
    ~width=10,
    ~input="[1, 2, 3, 4, 5]",
    ~expected={|[
  1,
  2,
  3,
  4,
  5
]|},
    (),
  ),
  test_format(
    ~name="Parens no inner spaces flat",
    ~input="(1)",
    ~expected="(1)",
    (),
  ),
  test_format(~name="Empty parens", ~input="()", ~expected="()", ()),
];

/* === Operator chains === */
/* Give a known chain a random neighbour. Its distinctive first operand
   lets us measure the actual starting column after layout. */
let chain_programs = {
  open QCheck.Gen;
  let other = QCheck.gen(QCheck_Util.arb_exp_full(~size=2, ~fuel=2, ()));
  let gen = {
    let* e = map(ReadBack.defensive_print, other);
    let* op = oneof_list([" + ", " * ", " - "]);
    let* terms = list_size(int_range(1, 14), int_range(1, 999));
    let chain =
      String.concat(
        ~sep=op,
        ["probe", ...List.map(terms, ~f=Int.to_string)],
      );
    let+ input =
      oneof_list([
        "case " ++ chain ++ " | _ => " ++ e ++ " end",
        "case " ++ chain ++ "\n#( c )#\n| _ => " ++ e ++ " end",
        "case " ++ e ++ " | _ => " ++ chain ++ " end",
        "if " ++ chain ++ " then (" ++ e ++ ") else 0",
        "hint " ++ chain ++ " test " ++ e ++ " end",
        "[(" ++ e ++ "), " ++ chain ++ "]",
        "let x = [" ++ chain ++ "] in " ++ e,
        "(" ++ chain ++ ", (" ++ e ++ "))",
        "let x = (" ++ e ++ ") in " ++ chain,
      ]);
    (input, chain);
  };
  QCheck.make(~print=fst, gen);
};

/* A chain that fits from its first operand stays together. */
let fitting_chain_stays_together = (~width, ~chain, once) => {
  let start = String.substr_index_exn(once, ~pattern="probe");
  let line =
    String.prefix(once, start) |> String.split(~on='\n') |> List.last_exn;
  Token.length(line)
  + Token.length(chain) > width
  || String.is_prefix(String.drop_prefix(once, start), ~prefix=chain);
};

let chain_law =
  QuickAndSlow.law(
    ~quick=1,
    ~count=400,
    "fitting chains stay together and formatting preserves the program",
    chain_programs,
    ((text, chain)) =>
    List.for_all(
      QuickAndSlow.share(~quick=1, ~key=text, [40, 80]),
      ~f=width => {
        let once = format_seg(~width, text);
        let twice = format_seg(~width, once);
        let fails = property =>
          QCheck.Test.fail_reportf(
            "%s at width %d: %s",
            property,
            width,
            once,
          );
        (
          fitting_chain_stays_together(~width, ~chain, once)
          || fails("fitting_chain_stays_together")
        )
        && (
          format_keeps_the_program(~text, ~once)
          || fails("format_keeps_the_program")
        )
        && (
          format_twice_changes_nothing(~once, ~twice)
          || fails("format_twice_changes_nothing: " ++ twice)
        );
      },
    )
  );

let chain_tests = [
  test_format_seg(
    ~name="Quoted expression fits before end",
    ~width=17,
    ~input="of_alfa_exp a + b end",
    ~expected="of_alfa_exp a + b\nend",
    (),
  ),
  test_case(
    "Substitution argument",
    `Quick,
    () => {
      /* The text parser can read the brackets as a list with division. */
      let atom = (sort, token) =>
        Piece.mk_tile(Form.classify_label(sort, [token]), []);
      let arg = List.map(["a", "+", "b"], ~f=atom(Drv(Exp), _));
      let subst =
        Piece.mk_tile(
          (Compound(Subst), Drv(Exp)),
          [arg, [atom(Drv(Pat), "x")]],
        );
      let out =
        PrettySegment.prettify(~width=8, [subst, atom(Drv(Exp), "y")])
        |> Printer.of_segment(~holes="?");
      check(bool, out, true, String.is_prefix(out, ~prefix="[ a + b\n"));
    },
  ),
  test_format_seg(
    ~name="Hint expression",
    ~input="hint a + b test true end",
    ~expected="hint a + b\ntest\n  true end",
    (),
  ),
  test_format_seg(
    ~name="Last list entry",
    ~width=20,
    ~input="[abcdefghijklmnop, a + b]",
    ~expected="[\n  abcdefghijklmnop,\n  a + b\n]",
    (),
  ),
  test_format_seg(
    ~name="Single argument under a long callee",
    ~width=12,
    ~input="abcdefghij(a+b)",
    ~expected="abcdefghij(\n  a + b\n)",
    (),
  ),
  test_format_seg(
    ~name="Standalone comment before the first rule",
    ~width=10,
    ~input="case a+b\n#( c )#\n| _ => x end",
    ~expected="case a + b\n  #( c )#\n| _ => x\nend",
    (),
  ),
  test_format_seg(
    ~name="Fits despite the indentation reserve",
    ~width=40,
    ~input="a + abcdefghijklmnopqrstuvwxyzabc",
    ~expected="a + abcdefghijklmnopqrstuvwxyzabc",
    (),
  ),
];

/* === Case expressions === */

let case_tests = [
  test_format_seg(
    ~name="Quoted case",
    ~input="of_alfa_exp case a + b | x => x end end",
    ~expected="of_alfa_exp case a + b\n| x => x\nend\nend",
    (),
  ),
  test_format(
    ~name="Short infix scrutinee",
    ~input="case 85 + 5 | total => (total, total) end",
    ~expected="case 85 + 5\n| total => (total, total)\nend",
    (),
  ),
  test_format_seg(
    ~name="Scrutinee wider than the line after case",
    ~width=16,
    ~input="case alpha + beta | x => x end",
    ~expected="case alpha\n  + beta\n| x => x\nend",
    (),
  ),
  test_format_seg(
    ~name="Nested case",
    ~input="case a + b | x => case x + c | y => y end end",
    ~expected="case a + b\n| x =>\n  case x + c\n  | y => y\n  end\nend",
    (),
  ),
  test_format_seg(
    ~name="Comment on the scrutinee",
    ~input="case x + y #( sum )# | n => n end",
    ~expected="case x + y #( sum )#\n| n => n\nend",
    (),
  ),
  test_format_seg(
    ~name="Unfinished case",
    ~input="case a+b | x => x",
    ~expected="case a + b\n| x => x",
    (),
  ),
  test_format(
    ~name="Case always breaks rules",
    ~input={|case x | 0 => "zero" | 1 => "one" end|},
    ~expected={|case x
| 0 => "zero"
| 1 => "one"
end|},
    (),
  ),
  test_format_seg(
    ~name="Single-rule case with tuple scrutinee still breaks rules",
    ~input="case (0, 0) | ( 0 ,  0 ) => 1 end",
    ~expected={|case (0, 0)
| (0, 0) => 1
end|},
    (),
  ),
  test_format_seg(
    ~name="Single-rule case with call scrutinee still breaks rules",
    ~input="case f(x) | 0 => 1 end",
    ~expected={|case f(x)
| 0 => 1
end|},
    (),
  ),
  test_format(
    ~name="Case breaks rules",
    ~width=25,
    ~input={|case x | 0 => "zero" | 1 => "one" | _ => "other" end|},
    ~expected={|case x
| 0 => "zero"
| 1 => "one"
| _ => "other"
end|},
    (),
  ),
  test_format_seg(
    ~name="Case rule pattern is formatted and wrapped",
    ~width=20,
    ~input="case x | (  a  ,   b  ) => 1 | (first = 1, second = 2) => 2 end",
    ~expected=
      {|case x
| (a, b) => 1
| (
  first = 1,
  second = 2
) =>
  2
end|},
    (),
  ),
];

/* === Modules === */

let module_tests = [
  test_format_seg(
    ~name="A module puts each item on its own line",
    ~input={|module M = { type T = Bool; let x : T = true } in M.x|},
    ~expected={|module M = {
  type T = Bool;
  let x : T = true
} in
M.x|},
    (),
  ),
  test_format(
    ~name="A short one-item module stays on one line",
    ~input={|let m = { let y = 1 } in m|},
    ~expected={|let m = {let y = 1} in
m|},
    (),
  ),
  test_format_seg(
    ~name="A signature puts each item on its own line",
    ~input={|type S = { let x : Int; let y : Int } in 1|},
    ~expected={|type S = {
  let x : Int;
  let y : Int
} in
1|},
    (),
  ),
];

/* === Combined / complex === */

let complex_tests = [
  test_format(
    ~name="Typed function",
    ~width=25,
    ~input="let f : Int -> Int = fun x -> x + 1 in f(5)",
    ~expected={|let f : (Int -> Int) =
  fun x -> x + 1 in
f(5)|},
    (),
  ),
  test_format(
    ~name="If with compound condition",
    ~width=20,
    ~input="if x > 0 then x + 1 else x - 1",
    ~expected={|if x > 0
then x + 1
else x - 1|},
    (),
  ),
  test_format(
    ~name="Nested function application",
    ~input="let f = fun x -> x + 1 in f(5)",
    ~expected={|let f = fun x -> x + 1 in
f(5)|},
    (),
  ),
  test_format(
    ~name="Let chain with fun body",
    ~input="let x = 1 in let y = 2 in fun z -> x + y + z",
    ~expected={|let x = 1 in
let y = 2 in
fun z -> x + y + z|},
    (),
  ),
  test_format(
    ~name="Tight application at narrow width",
    ~width=10,
    ~input="let x = f(5) in x",
    ~expected={|let x =
  f(5) in
x|},
    (),
  ),
  test_format(
    ~name="Chained application stays tight",
    ~input="f(g(h(1)))",
    ~expected="f(g(h(1)))",
    (),
  ),
];

/* === Compound structures with commas === */

let comma_compound_tests = [
  test_format(
    ~name="Tuple of functions flat",
    ~input="(fun x -> x + 1, fun y -> y + 2)",
    ~expected="(fun x -> x + 1, fun y -> y + 2)",
    (),
  ),
  test_format(
    ~name="Tuple of functions breaks symmetrically",
    ~width=20,
    ~input="(fun x -> x + 1, fun y -> y + 2)",
    ~expected={|(
  fun x -> x + 1,
  fun y -> y + 2
)|},
    (),
  ),
  test_format(
    ~name="Three functions in tuple",
    ~width=25,
    ~input="(fun x -> x + 1, fun y -> y + 2, fun z -> z + 3)",
    ~expected={|(
  fun x -> x + 1,
  fun y -> y + 2,
  fun z -> z + 3
)|},
    (),
  ),
  test_format(
    ~name="Let body with tuple hanging delimiters",
    ~width=15,
    ~input="let p = (1, 2, 3) in p",
    ~expected={|let p = (
  1,
  2,
  3
) in
p|},
    (),
  ),
  test_format(
    ~name="Fun in list breaks symmetrically",
    ~width=20,
    ~input="[fun x -> x, fun y -> y]",
    ~expected={|[
  fun x -> x,
  fun y -> y
]|},
    (),
  ),
  test_format_seg(
    ~name="If in tuple breaks at comma",
    ~width=15,
    ~input="(if true then 1 else 2, 3)",
    ~expected={|(
  if true
  then 1
  else 2,
  3
)|},
    (),
  ),
  test_format_seg(
    ~name="A comma in an else branch's let body stays inside the binding",
    ~input="(if true then 1 else let x = 2 in x, 3)",
    ~expected={|(
  if true
  then 1
  else
    let x = 2 in
    x, 3
)|},
    (),
  ),
  test_format_seg(
    ~name="A label before an if leaves the comma in the else binding",
    ~input="(a = if true then 1 else let x = 2 in x, 3)",
    ~expected=
      {|(
  a =
  if true
  then 1
  else
    let x = 2 in
    x, 3
)|},
    (),
  ),
  test_format_seg(
    ~name="Tuple of ifs breaks symmetrically",
    ~width=25,
    ~input="(if true then 1 else 2, if false then 3 else 4)",
    ~expected={|(
  if true then 1 else 2,
  if false then 3 else 4
)|},
    (),
  ),
];

/* === Real-world patterns (from emojipaint) === */

let realworld_tests = [
  /* Type alias chain: each should get its own line */
  test_format(
    ~name="Type alias chain",
    ~width=60,
    ~input="type A = Int in type B = String in type C = Bool in 1",
    ~expected={|type A = Int in
type B = String in
type C = Bool in
1|},
    (),
  ),
  /* Type alias with final body: body lands on its own line */
  test_format(
    ~name="Type alias body on new line",
    ~input="type Emoji = String in 1",
    ~expected={|type Emoji = String in
1|},
    (),
  ),
  /* Fun with multiple params: params stay on one line
     (ExpToSegment parenthesizes multi-param funs) */
  test_format(
    ~name="Fun multi-param stays flat",
    ~width=40,
    ~input="let f = fun a, b, c -> a + b + c in f(1, 2, 3)",
    ~expected={|let f = fun (a, b, c) -> a + b + c in
f(1, 2, 3)|},
    (),
  ),
  /* Fun with long body: header stays flat, body breaks */
  test_format(
    ~name="Fun header flat with long body",
    ~width=30,
    ~input="let f = fun a, b, c -> a + b + c + 1 + 2 + 3 in 1",
    ~expected={|let f =
  fun (a, b, c) ->
    a + b + c + 1 + 2 + 3 in
1|},
    (),
  ),
  /* Fun with paren params and nested funs */
  test_format(
    ~name="Fun paren params flat",
    ~width=50,
    ~input=
      "let f = fun (canvas, emoji) -> map(canvas, fun row -> map(row, fun x -> emoji)) in 1",
    ~expected=
      {|let f = fun (canvas, emoji) ->
  map(
    canvas,
    fun row -> map(row, fun x -> emoji)
  ) in
1|},
    (),
  ),
  /* Let with type annotation and fun body */
  test_format(
    ~name="Typed let with fun body",
    ~width=45,
    ~input="let f : Int -> Int = fun x -> x + 1 in f(5)",
    ~expected={|let f : (Int -> Int) = fun x -> x + 1 in
f(5)|},
    (),
  ),
  /* Case inside fun body */
  test_format(
    ~name="Fun with case body",
    ~width=40,
    ~input=
      {|let f = fun m, action -> case action | 0 => m + 1 | 1 => m - 1 end in 1|},
    ~expected=
      {|let f =
  fun (m, action) ->
    case action
    | 0 => m + 1
    | 1 => m - 1
    end in
1|},
    (),
  ),
  /* Nested fun in arguments: inner funs stay flat */
  test_format(
    ~name="Nested fun args stay flat",
    ~width=50,
    ~input="map(xs, fun x -> x + 1)",
    ~expected="map(xs, fun x -> x + 1)",
    (),
  ),
];

/* === Settings: hanging_delimiters === */

let no_hanging: PrettySegment.settings = {
  ...PrettySegment.default_settings,
  hanging_delimiters: false,
};

let hanging_delimiter_tests = [
  test_format_seg(
    ~name="Single entry fits under a hanging bracket",
    ~width=15,
    ~input="let p = [a + b] in p",
    ~expected="let p = [\n  a + b\n] in\np",
    (),
  ),
  /* Default (true): opener stays on = line */
  test_format(
    ~name="Hanging on: tuple in let",
    ~width=15,
    ~input="let p = (1, 2, 3) in p",
    ~expected={|let p = (
  1,
  2,
  3
) in
p|},
    (),
  ),
  test_format(
    ~name="Hanging on: list in let",
    ~width=15,
    ~input="let p = [1, 2, 3] in p",
    ~expected={|let p = [
  1,
  2,
  3
] in
p|},
    (),
  ),
  /* Off: opener goes on its own indented line */
  test_format(
    ~name="Hanging off: tuple in let",
    ~settings=no_hanging,
    ~width=15,
    ~input="let p = (1, 2, 3) in p",
    ~expected={|let p =
  (1, 2, 3) in
p|},
    (),
  ),
  test_format(
    ~name="Hanging off: list in let",
    ~settings=no_hanging,
    ~width=15,
    ~input="let p = [1, 2, 3] in p",
    ~expected={|let p =
  [1, 2, 3] in
p|},
    (),
  ),
  /* Binding and header stay flat when they fit, but the body still
     lands on its own line (trailing `in` rule) */
  test_format(
    ~name="Hanging on: tuple fits flat",
    ~input="let p = (1, 2) in p",
    ~expected={|let p = (1, 2) in
p|},
    (),
  ),
  test_format(
    ~name="Hanging off: tuple fits flat",
    ~settings=no_hanging,
    ~input="let p = (1, 2) in p",
    ~expected={|let p = (1, 2) in
p|},
    (),
  ),
];

/* === Settings: break_fun_params === */

let break_params: PrettySegment.settings = {
  ...PrettySegment.default_settings,
  break_fun_params: true,
};

let break_fun_params_tests = [
  /* Default (false): fun header stays flat, body breaks independently */
  test_format(
    ~name="Params together: fun with long body",
    ~width=25,
    ~input="let f = fun a, b, c -> a + b + c + 1 + 2 in 1",
    ~expected={|let f =
  fun (a, b, c) ->
    a + b + c + 1 + 2 in
1|},
    (),
  ),
  /* With break_fun_params=true: params break vertically */
  test_format(
    ~name="Params break: fun with long body",
    ~settings=break_params,
    ~width=25,
    ~input="let f = fun a, b, c -> a + b + c + 1 + 2 in 1",
    ~expected=
      {|let f =
  fun (
    a,
    b,
    c
  ) -> a + b + c + 1 + 2 in
1|},
    (),
  ),
  /* Both settings: flat when it fits */
  test_format(
    ~name="Params together: fits flat",
    ~input="fun x -> x + 1",
    ~expected="fun x -> x + 1",
    (),
  ),
  test_format(
    ~name="Params break: fits flat",
    ~settings=break_params,
    ~input="fun x -> x + 1",
    ~expected="fun x -> x + 1",
    (),
  ),
];

/* === Comments (segment-path tests, preserves comments) === */

let comment_tests = [
  test_format_seg(
    ~name=
      "A long continuation row does not push a short comment opener off the line",
    ~width=20,
    ~input="1 + #(a\n    long continuation)# 2",
    ~expected="1 + #(a\n    long continuation)# 2",
    (),
  ),
  test_format_seg(
    ~name="A comment after an operator stays after it",
    ~input="1 + #(c)# 2",
    ~expected="1 + #(c)# 2",
    (),
  ),
  /* Trailing comments stay on same line after comma */
  test_format_seg(
    ~name="Record trailing comments break",
    ~width=45,
    ~input=
      "let x = (canvas = 1, #( The 2D grid )# brush = 2, #( Selected emoji )# palette = 3 #( Available emojis )#) in x",
    ~expected=
      {|let x = (
  canvas = 1, #( The 2D grid )#
  brush = 2, #( Selected emoji )#
  palette = 3 #( Available emojis )#
) in
x|},
    (),
  ),
  /* When flat, record stays flat but body lands on new line */
  test_format_seg(
    ~name="Record trailing comments flat",
    ~width=80,
    ~input="let x = (a = 1, #( field a )# b = 2, #( field b )# c = 3) in x",
    ~expected=
      {|let x = (a = 1, #( field a )# b = 2, #( field b )# c = 3) in
x|},
    (),
  ),
  /* Simple trailing comment after comma */
  test_format_seg(
    ~name="Trailing comment after comma",
    ~width=35,
    ~input="let x = (a = 1, #( hi )# b = 2) in x",
    ~expected={|let x = (a = 1, #( hi )# b = 2) in
x|},
    (),
  ),
  /* Standalone comment on its own line */
  test_format_seg(
    ~name="Standalone comment before let",
    ~width=25,
    ~input={|#( standalone comment )#
let x = 1 in x|},
    ~expected={|#( standalone comment )#
let x = 1 in
x|},
    (),
  ),
  /* Sum type constructors with trailing comments:
     infix + stays attached to following constructor */
  test_format_seg(
    ~name="Sum type + with trailing comments",
    ~width=40,
    ~input=
      "type T = + A #( a long comment here )# + B #( another long comment )# + C #( third )# in 1",
    ~expected=
      {|type T =
  + A #( a long comment here )#
  + B #( another long comment )#
  + C #( third )# in
1|},
    (),
  ),
];

/* === Form handling: arrow forms, test/end, hint/test/end === */

let form_tests = [
  /* typfun/-> keeps header on one line (previously fell through to generic) */
  test_format_seg(
    ~name="Typfun arrow stays on one line",
    ~width=20,
    ~input="typfun a -> fun x -> x + 1",
    ~expected={|typfun a ->
  fun x -> x + 1|},
    (),
  ),
  /* poly/-> in type context keeps header on one line */
  test_format_seg(
    ~name="Poly arrow in type annotation",
    ~width=30,
    ~input="let f : poly a -> a -> a = typfun a -> fun x : a -> x in 1",
    ~expected={|let f : poly a -> a -> a =
  typfun a -> fun x : a -> x in
1|},
    (),
  ),
  /* test/end with semicolons: test on own line, end trails body */
  test_format_seg(
    ~name="Test/end with semicolons consistent",
    ~width=40,
    ~input="test 1 + 1 == 2 end; test 3 + 3 == 6 end; 5",
    ~expected={|test 1 + 1 == 2 end;
test 3 + 3 == 6 end;
5|},
    (),
  ),
  test_format_seg(
    ~name="Parenthesized expression keeps semicolon attached",
    ~width=40,
    ~input="(1 + 2); 3",
    ~expected={|(1 + 2);
3|},
    (),
  ),
  test_format_seg(
    ~name="List literal keeps semicolon attached",
    ~width=40,
    ~input="[1, 2]; 3",
    ~expected={|[1, 2];
3|},
    (),
  ),
  test_format_seg(
    ~name="Soft semicolons stay inline after parenthesized item",
    ~width=40,
    ~input="((1 + 2); 3)",
    ~expected="((1 + 2); 3)",
    (),
  ),
  /* Nested typfun waterfall (matches basic.hz polymorphic section) */
  test_format_seg(
    ~name="Nested typfun waterfall",
    ~width=30,
    ~input="let f = typfun a -> typfun b -> fun x -> x in 1",
    ~expected={|let f =
  typfun a ->
    typfun b -> fun x -> x in
1|},
    (),
  ),
  /* poly/-> in breaking type annotation keeps arrow on same line */
  test_format_seg(
    ~name="Poly arrow breaks in type annotation",
    ~width=30,
    ~input=
      "let f : poly a -> poly b -> (a, b) -> (a, b) = typfun a -> typfun b -> fun x -> x in f",
    ~expected=
      {|let f
  : poly a ->
    poly b -> (a, b) -> (a, b) =
  typfun a ->
    typfun b -> fun x -> x in
f|},
    (),
  ),
  test_format_seg(
    ~name="The tuple fits below the function header",
    ~input=
      "let day = fun crop -> (harvests = crop, totalValue = 2 * crop, bonus = 0, lastQuality = 3) in day(1)",
    ~expected=
      {|let day = fun crop ->
  (harvests = crop, totalValue = 2 * crop, bonus = 0, lastQuality = 3) in
day(1)|},
    (),
  ),
  test_format_seg(
    ~name="Fun hanging delimiter record body",
    ~width=40,
    ~input=
      "let closeDay = fun ledger -> (harvests = 1, totalValue = 2, streakBonus = 0, lastQuality = 3) in 1",
    ~expected=
      {|let closeDay =
  fun ledger -> (
    harvests = 1,
    totalValue = 2,
    streakBonus = 0,
    lastQuality = 3
  ) in
1|},
    (),
  ),
  /* hint/test/end: hint on first line, test on own line, end trails */
  test_format_seg(
    ~name="Hint/test/end formatting",
    ~width=40,
    ~input={|hint "msg" test 1 + 1 == 2 end; 5|},
    ~expected={|hint "msg"
test
  1 + 1 == 2 end;
5|},
    (),
  ),
  /* use/in: body lands on its own line */
  test_format_seg(
    ~name="Use/in body on new line",
    ~input="use Int in 5",
    ~expected={|use Int in
5|},
    (),
  ),
  /* use/in: chains with let like binding forms */
  test_format_seg(
    ~name="Use/in chains with let",
    ~width=30,
    ~input="use Int in let x = 1 in x",
    ~expected={|use Int in
let x = 1 in
x|},
    (),
  ),
  /* use/in: multiple use forms chain */
  test_format_seg(
    ~name="Use/in chaining",
    ~width=30,
    ~input="use Int in use String in let x = 1 in x",
    ~expected={|use Int in
use String in
let x = 1 in
x|},
    (),
  ),
  /* hide/in: chains with let */
  test_format_seg(
    ~name="Hide/in chains with let",
    ~width=40,
    ~input="hide 1 + 2 in let x = 1 in x",
    ~expected={|hide 1 + 2 in
let x = 1 in
x|},
    (),
  ),
  /* Type application @<>: tight delimiters, no internal spacing.
     Body still breaks onto its own line after the trailing `in`. */
  test_format_seg(
    ~name="Type application tight",
    ~input="let f = typfun a -> fun x : a -> x in f @< Int >(5)",
    ~expected={|let f = typfun a -> fun x : a -> x in
f@<Int>(5)|},
    (),
  ),
  /* Type application breaking */
  test_format_seg(
    ~name="Type application breaking",
    ~width=40,
    ~input=
      "let f = typfun a -> fun x : a -> x in f @< Int >(5) + f @< String >(\"hello\")",
    ~expected=
      {|let f = typfun a -> fun x : a -> x in
f@<Int>(5) + f@<String>("hello")|},
    (),
  ),
];

/* === Composition and regression tests === */

let composition_tests = [
  /* Nested case/end: case rule body contains another case expression */
  test_format_seg(
    ~name="Nested case/end",
    ~width=30,
    ~input=
      {|case x | 0 => case y | 0 => "both zero" | _ => "x zero" end | _ => "other" end|},
    ~expected=
      {|case x
| 0 =>
  case y
  | 0 => "both zero"
  | _ => "x zero"
  end
| _ => "other"
end|},
    (),
  ),
  /* Case rule with body that wraps to next line */
  test_format_seg(
    ~name="Case rule long body wraps",
    ~width=35,
    ~input=
      {|case x | 0 => longfunction(a, b) + anotherfunc(c) | 1 => short end|},
    ~expected=
      {|case x
| 0 =>
  longfunction(a, b) + anotherfunc(c)
| 1 => short
end|},
    (),
  ),
  /* Block expression {} flat; body lands on its own line */
  test_format_seg(
    ~name="Block flat",
    ~input="let x = { 1 + 2 } in x",
    ~expected={|let x = {1 + 2} in
x|},
    (),
  ),
  /* Block expression {} breaking */
  test_format_seg(
    ~name="Block breaking",
    ~width=20,
    ~input="let x = { 1 + 2 + 3 + 4 + 5 } in x",
    ~expected={|let x = {
  1 + 2 + 3 + 4 + 5
} in
x|},
    (),
  ),
  test_format_seg(
    ~name="Block with a chain wider than its line",
    ~width=20,
    ~input="let x = { 1 + 2 + 3 + 4 + 5 + 6 } in x",
    ~expected={|let x = {
  1 + 2 + 3
  + 4 + 5 + 6
} in
x|},
    (),
  ),
  test_format_seg(
    ~name="A blank line survives even in a group that fits",
    ~input="1 +\n\n2",
    ~expected="1 +\n\n2",
    (),
  ),
  test_format_seg(
    ~name="A wrapped item stays inside an unfinished list",
    ~width=12,
    ~input="let x = [(a, b), (c, d) in x",
    ~expected="let x =\n  [ (a, b),\n    (c, d) in\nx",
    (),
  ),
  test_format_seg(
    ~name="A blank line survives inside parentheses",
    ~input="let f = (\nlet a = 1 in\n\nlet b = 2 in\na) in f",
    ~expected="let f = (\n  let a = 1 in\n\n  let b = 2 in\n  a\n) in\nf",
    (),
  ),
  test_format_seg(
    ~name="Blank lines before items and closing delimiters",
    ~input="let x = [1,\n\n2\n\n]\n\nin x",
    ~expected="let x = [1,\n\n  2\n\n]\n\nin\nx",
    (),
  ),
  /* Blank line preservation between let chains.
     Both blank lines from the input are preserved. */
  test_format_seg(
    ~name="Blank lines preserved",
    ~width=40,
    ~input={|let a = 1 in

let b = 2 in

a + b|},
    ~expected={|let a = 1 in

let b = 2 in

a + b|},
    (),
  ),
  /* Long let chain: regression test for O(2^N) blowup */
  test_format_seg(
    ~name="Long let chain (20 bindings)",
    ~width=40,
    ~input=
      "let a = 1 in let b = 2 in let c = 3 in let d = 4 in let e = 5 in let f = 6 in let g = 7 in let h = 8 in let i = 9 in let j = 10 in let k = 11 in let l = 12 in let m = 13 in let n = 14 in let o = 15 in let p = 16 in let q = 17 in let r = 18 in let s = 19 in let t = 20 in t",
    ~expected=
      {|let a = 1 in
let b = 2 in
let c = 3 in
let d = 4 in
let e = 5 in
let f = 6 in
let g = 7 in
let h = 8 in
let i = 9 in
let j = 10 in
let k = 11 in
let l = 12 in
let m = 13 in
let n = 14 in
let o = 15 in
let p = 16 in
let q = 17 in
let r = 18 in
let s = 19 in
let t = 20 in
t|},
    (),
  ),
];

/* === Labeled tuples === */

let labeled_tuple_tests = [
  test_format(
    ~name="Labeled tuple flat",
    ~input="(a= 1, b = 2)",
    ~expected="(a = 1, b = 2)",
    (),
  ),
  test_format(
    ~name="Labeled tuple breaks vertically",
    ~width=20,
    ~input="(firsts = [1, 2], seconds = [3, 4])",
    ~expected={|(
  firsts = [1, 2],
  seconds = [3, 4]
)|},
    (),
  ),
  test_format(
    ~name="Labeled tuple single entry",
    ~input="(a= 1)",
    ~expected="(a = 1)",
    (),
  ),
  /* Regression: a parens-wrapped first tuple element used to be treated as
   * opaque (piece_doc), bypassing build_infix_chain_doc, so its TupLabel `=`s
   * came out unspaced while the second element got spaces. */
  test_format(
    ~name="Tuple of labeled tuples: symmetric spacing around =",
    ~input="((x=1, y=2), (a=3, b=4))",
    ~expected="((x = 1, y = 2), (a = 3, b = 4))",
    (),
  ),
];

/* Regression: a parens-wrapped first element used to be emitted opaque
 * (piece_doc), so it couldn't sub-break when over-width — it rendered on one
 * overflowing line while the second element broke internally. */
let nested_paren_break_tests = [
  test_format(
    ~name="Nested parens-wrapped tuples break symmetrically",
    ~width=10,
    ~input="((100, 200, 300), (400, 500, 600))",
    /* indent width follows this branch's editor convention (+2/level) */
    ~expected=
      {|(
  (
    100,
    200,
    300
  ),
  (
    400,
    500,
    600
  )
)|},
    (),
  ),
];

/* === Trailing `in` body ===
   The expression following a trailing `in` (let/in, type/in, filter/in)
   always lands on its own line, even when it would fit flat. Trailing
   holes (implicit empty grouts, explicit `?`) get the same treatment in
   non-binding positions too (e.g., `fun x -> ?`). */

let trailing_hole_tests = [
  /* Exact example from the user request */
  test_format(
    ~name="Let chain with arithmetic body",
    ~input="let x = 1 in let y = 2 in x + y",
    ~expected={|let x = 1 in
let y = 2 in
x + y|},
    (),
  ),
  /* Let chain with implicit trailing hole ends on its own line */
  test_format(
    ~name="Let chain implicit trailing hole",
    ~input="let x = 1 in let x = 2 in ",
    ~expected={|let x = 1 in
let x = 2 in
?|},
    (),
  ),
  /* Let chain with explicit trailing hole ends on its own line */
  test_format_seg(
    ~name="Let chain explicit trailing hole",
    ~input="let x = 1 in let x = 2 in ?",
    ~expected={|let x = 1 in
let x = 2 in
?|},
    (),
  ),
  /* Single let with explicit trailing hole breaks to new line */
  test_format_seg(
    ~name="Single let explicit trailing hole",
    ~input="let x = 1 in ?",
    ~expected={|let x = 1 in
?|},
    (),
  ),
  /* Single let with implicit trailing hole breaks to new line */
  test_format(
    ~name="Single let implicit trailing hole",
    ~input="let x = 1 in ",
    ~expected={|let x = 1 in
?|},
    (),
  ),
  /* Non-trailing holes (inside an expression) stay inline within the
     body — only the body itself lands on a new line after `in`. */
  test_format_seg(
    ~name="Non-trailing hole stays inline",
    ~input="let x = 1 in ? + 1",
    ~expected={|let x = 1 in
? + 1|},
    (),
  ),
  /* Hole inside binding (not trailing) stays inline in the binding */
  test_format_seg(
    ~name="Hole in binding position stays inline",
    ~input="let x = ? in 1",
    ~expected={|let x = ? in
1|},
    (),
  ),
  /* Fun with trailing explicit hole body breaks to new line
     (body is indented under the arrow) */
  test_format_seg(
    ~name="Fun explicit trailing hole",
    ~input="fun x -> ?",
    ~expected={|fun x ->
  ?|},
    (),
  ),
  /* Typfun with trailing explicit hole body breaks to new line
     (body is indented under the arrow) */
  test_format_seg(
    ~name="Typfun explicit trailing hole",
    ~input="typfun a -> ?",
    ~expected={|typfun a ->
  ?|},
    (),
  ),
  /* Filter form (use/in) with trailing explicit hole */
  test_format_seg(
    ~name="Use/in explicit trailing hole",
    ~input="use Int in ?",
    ~expected={|use Int in
?|},
    (),
  ),
  /* Mixed chain: let then fun, both trailing.
     The hole is indented under `fun`'s arrow. */
  test_format_seg(
    ~name="Let then fun explicit trailing hole",
    ~input="let x = 1 in fun y -> ?",
    ~expected={|let x = 1 in
fun y ->
  ?|},
    (),
  ),
];

/* === Block forms on their own line ===
   Block-like expressions (let/case/fun/if/...) always land on a new line
   when they appear as the body of another block form. This is the natural
   extension of the "trailing `in` body" rule to all contexts where a block
   form would otherwise share a line with a keyword like `then`. */

let block_form_body_tests = [
  /* Exact example from the user's request */
  test_format_seg(
    ~name="Case rule with let body (user example)",
    ~input="case xs | [] => [] | hd::tl => let x = 1 in x + y end",
    ~expected={|case xs
| [] => []
| hd :: tl =>
  let x = 1 in
  x + y
end|},
    (),
  ),
  /* if/then with a let conseq: block-form body on its own line after `then` */
  test_format_seg(
    ~name="If then let conseq",
    ~input="if true then let x = 1 in x else 0",
    ~expected={|if true
then
  let x = 1 in
  x
else 0|},
    (),
  ),
  /* if/then with a multi-rule case conseq */
  test_format_seg(
    ~name="If then case conseq",
    ~input="if true then case x | 0 => 1 | _ => 2 end else 0",
    ~expected={|if true
then
  case x
  | 0 => 1
  | _ => 2
  end
else 0|},
    (),
  ),
  /* if/then with a short single-rule case conseq still breaks */
  test_format_seg(
    ~name="If then short case conseq",
    ~input="if true then case x | 0 => 1 end else 0",
    ~expected={|if true
then
  case x
  | 0 => 1
  end
else 0|},
    (),
  ),
  /* if/else with a let else branch */
  test_format_seg(
    ~name="If else let branch",
    ~input="if true then 0 else let x = 1 in x",
    ~expected={|if true
then 0
else
  let x = 1 in
  x|},
    (),
  ),
  /* if/else with a case else branch */
  test_format_seg(
    ~name="If else case branch",
    ~input="if true then 0 else case x | 0 => 1 | _ => 2 end",
    ~expected={|if true
then 0
else
  case x
  | 0 => 1
  | _ => 2
  end|},
    (),
  ),
  /* if with block forms in both branches */
  test_format_seg(
    ~name="If with block forms both branches",
    ~input=
      "if true then case x | 0 => 1 end else case y | 0 => 1 | _ => 2 end",
    ~expected=
      {|if true
then
  case x
  | 0 => 1
  end
else
  case y
  | 0 => 1
  | _ => 2
  end|},
    (),
  ),
  /* Non-block conseq stays on same line as `then` */
  test_format(
    ~name="If with simple conseq stays flat",
    ~input="if true then 1 else 2",
    ~expected="if true then 1 else 2",
    (),
  ),
  /* When width forces a break and conseq isn't block-like,
     `then <simple>` stays together */
  test_format(
    ~name="If narrow with simple branches",
    ~width=15,
    ~input="if true then 1 else 2",
    ~expected={|if true
then 1
else 2|},
    (),
  ),
  /* Case rule with a case body */
  test_format_seg(
    ~name="Case rule with case body",
    ~input="case x | 0 => case y | 0 => 1 | _ => 2 end | _ => 0 end",
    ~expected=
      {|case x
| 0 =>
  case y
  | 0 => 1
  | _ => 2
  end
| _ => 0
end|},
    (),
  ),
  /* Fun with let body */
  test_format_seg(
    ~name="Fun with let body",
    ~input="fun x -> let y = 1 in x + y",
    ~expected={|fun x ->
  let y = 1 in
  x + y|},
    (),
  ),
  /* Fun with case body */
  test_format_seg(
    ~name="Fun with case body (short)",
    ~input="fun x -> case x | 0 => 1 end",
    ~expected={|fun x ->
  case x
  | 0 => 1
  end|},
    (),
  ),
  /* if nested in if conseq */
  test_format_seg(
    ~name="If with nested if conseq",
    ~input="if a then if b then 1 else 2 else 3",
    ~expected={|if a
then
  if b then 1 else 2
else 3|},
    (),
  ),
];

/* === SpaceNormalize canonicalize (Format(Spacing) backend) === */

let respace = (input: string): string =>
  switch (Parser.to_segment(input, ~root=Exp)) {
  | Some(seg) =>
    Printer.of_segment(
      ~holes="?",
      SpaceNormalize.go(~canonicalize=true, seg),
    )
  | None => failwith("Failed to parse: " ++ input)
  };

let test_respace = (~name, ~input, ~expected, ()): test_case(_) =>
  test_case(name, `Quick, () =>
    check(string, name, expected, respace(input))
  );

let respace_tests = [
  test_case(
    "Formatting a displayed type leaves no space after its hole",
    `Quick,
    () => {
      let displayed = (source, expected) => {
        let (_, program) =
          Language.StandaloneProgram.statics_and_elab(AtOnce.exp(source));
        let text =
          segmentize(program)
          |> PrettySegment.prettify(~width=56)
          |> Printer.of_segment(~holes="?");
        check(
          bool,
          text,
          true,
          String.is_substring(text, ~substring=expected),
        );
        check(
          bool,
          text,
          false,
          String.is_substring(text, ~substring="(? )"),
        );
      };
      /* The inferred type keeps its name. Also exercise the constructor
         directly, where the same hole sits in a sum. */
      displayed(
        "fun x -> if x then (if false then Some(true) else None) else x",
        "Option(?)",
      );
      displayed("fun (x : (+ None + Some(?))) -> x", "Some(?)");
    },
  ),
  test_case(
    "Formatting keeps tokens apart across holes and before a dot", `Quick, () =>
    List.iter(
      ["( )", "f( )", "[ ]", "{ }", "_ . ()", "1 . x", "r . x"],
      ~f=text => {
        let code = Option.value_exn(Parser.to_segment(text, ~root=Exp));
        List.iter(
          [
            seg => PrettySegment.prettify(seg),
            SpaceNormalize.go(~canonicalize=true),
          ],
          ~f=format => {
            let formatted = Printer.of_segment(~holes="", format(code));
            let typed =
              Option.value_exn(Parser.to_segment(formatted, ~root=Exp));
            Alcotest.check(
              EditingPrelude.segment,
              text,
              Test_Editing.without_secondary(code),
              Test_Editing.without_secondary(typed),
            );
          },
        );
      },
    )
  ),
  test_case(
    "SpaceNormalize repair separates fusing tight junctions",
    `Quick,
    () => {
      let tok = s => Piece.mk_tile(Form.classify_label(Exp, [s]), []);
      List.iter(
        [
          ([tok("1"), tok("."), tok("x")], "1 .x"),
          ([tok("+"), tok("."), tok("1")], "+ .1"),
          ([tok("."), tok(".")], ". ."),
          ([tok("-"), tok(">")], "- >"),
          ([tok("x"), tok("."), tok("y")], "x.y"),
        ],
        ~f=((seg, expected)) =>
        check(
          string,
          expected,
          expected,
          Printer.of_segment(
            ~holes="",
            SpaceNormalize.go(~canonicalize=false, seg),
          ),
        )
      );
    },
  ),
  test_respace(
    ~name="run collapses to one space",
    ~input="1  +   2",
    ~expected="1 + 2",
    (),
  ),
  test_respace(
    ~name="space after comma survives, padding inside parens dies",
    ~input="f( x ,  y )",
    ~expected="f(x, y)",
    (),
  ),
  test_respace(
    ~name="alignment spacing collapses",
    ~input="let x    = 1 in
let yy   = 2 in
x + yy",
    ~expected="let x = 1 in
let yy = 2 in
x + yy",
    (),
  ),
  test_respace(
    ~name="indentation untouched",
    ~input="let f =
  fun q ->
    q  +  1 in
f(2)",
    ~expected="let f =
  fun q ->
    q + 1 in
f(2)",
    (),
  ),
  test_respace(
    ~name="comment-adjacent runs untouched",
    ~input="1 + 2   #( note )#",
    ~expected="1 + 2   #( note )#",
    (),
  ),
  test_respace(
    ~name="single spaces are a fixpoint",
    ~input="let a = [1, 2] in if a == [] then 0 else 1",
    ~expected="let a = [1, 2] in if a == [] then 0 else 1",
    (),
  ),
  test_respace(
    ~name="list separators: hug left, one space right",
    ~input="[ 1 ,2,  3 ]",
    ~expected="[1, 2, 3]",
    (),
  ),
  test_respace(
    ~name="application hugs the function",
    ~input="f (x) + g  (y)",
    ~expected="f(x) + g(y)",
    (),
  ),
  test_respace(
    ~name=
      "nullary application hugs the function while unit literal keeps space",
    ~input="let x = () in f () + (g) ()",
    ~expected="let x = () in f() + (g)()",
    (),
  ),
  test_respace(
    ~name="curried application stays tight",
    ~input="(compose(f)) (x)",
    ~expected="(compose(f))(x)",
    (),
  ),
  test_respace(
    ~name="binary operators get one space around",
    ~input="1+2 *  3",
    ~expected="1 + 2 * 3",
    (),
  ),
  test_respace(
    ~name="greater-than operator keeps space before it",
    ~input="1 > 2 && a>b",
    ~expected="1 > 2 && a > b",
    (),
  ),
  test_respace(
    ~name="type application closing > still hugs type",
    ~input="f@< Int >",
    ~expected="f@<Int>",
    (),
  ),
  test_respace(
    ~name="parens operand after operator keeps its space",
    ~input="1 + (2)",
    ~expected="1 + (2)",
    (),
  ),
  test_respace(
    ~name="unary minus junction preserved as authored",
    ~input="(-2, -  3)",
    ~expected="(-2, - 3)",
    (),
  ),
  test_respace(
    ~name="type-position keyword abs as expression callee hugs parens",
    ~input="let abs = fun x -> x in abs (1)",
    ~expected="let abs = fun x -> x in abs(1)",
    (),
  ),
  test_respace(
    ~name="type-position keyword abs in type keeps space before binder parens",
    ~input="type F = abs  (a, b) -> (a, b) in 1",
    ~expected="type F = abs (a, b) -> (a, b) in 1",
    (),
  ),
];

let tests = [
  ("PrettyPrint.Multiline", formatting_multiline),
  ("PrettyPrint.Signs", formatting_signs),
  ("PrettyPrint.TrailingHoles", trailing_hole_tests),
  ("PrettyPrint.BlockFormBody", block_form_body_tests),
  ("PrettyPrint.Flat", flat_tests),
  ("PrettyPrint.Breaking", breaking_tests),
  ("PrettyPrint.Delimiters", delimiter_tests),
  ("PrettyPrint.Case", case_tests),
  ("PrettyPrint.Chains", chain_tests @ chain_law),
  ("PrettyPrint.Modules", module_tests),
  ("PrettyPrint.Complex", complex_tests),
  ("PrettyPrint.CommaCompound", comma_compound_tests),
  ("PrettyPrint.Realworld", realworld_tests),
  ("PrettyPrint.HangingDelimiters", hanging_delimiter_tests),
  ("PrettyPrint.BreakFunParams", break_fun_params_tests),
  ("PrettyPrint.Comments", comment_tests),
  ("PrettyPrint.Forms", form_tests),
  ("PrettyPrint.Composition", composition_tests),
  ("PrettyPrint.LabeledTuple", labeled_tuple_tests),
  ("PrettyPrint.Respace", respace_tests),
  ("PrettyPrint.NestedParenBreak", nested_paren_break_tests),
];
