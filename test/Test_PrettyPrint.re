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

/* Faults of Format that are older than the signs, kept so that whoever
   repairs one sees it here. */
let known_faults = [
  test_case(
    "Known fault: the pattern of a case rule is not laid out", `Quick, () =>
    check(
      string,
      "spaces stay",
      "case x\n| ( 1 , 2 ) => 7\nend",
      print_formatted(format_at(80, "case x | ( 1 , 2 ) => 7 end")),
    )
  ),
];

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
        (16, "(- 1) - y - z", "(-1) - y\n- z"),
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
    ~width=40,
    ~input={|("日本語日本語日本語日本語日本語", "日本語日本語日本語日本語日本語")|},
    ~expected={|(
  "日本語日本語日本語日本語日本語",
  "日本語日本語日本語日本語日本語"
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

/* === Case expressions === */

let case_tests = [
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
    ~input="case (x, y) | (0, 0) => 1 end",
    ~expected={|case (x, y)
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
  test_format_seg(
    ~name="Dot receiver tuple is formatted and wrapped",
    ~width=20,
    ~input="(  a = 1 ,  b = 2  ).a",
    ~expected="(a = 1, b = 2).a",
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
    ~input="1 + #a\n    long continuation# 2",
    ~expected="1 + #a\n    long continuation# 2",
    (),
  ),
  test_format_seg(
    ~name="A comment after an operator stays after it",
    ~input="1 + #c# 2",
    ~expected="1 + #c# 2",
    (),
  ),
  /* Trailing comments stay on same line after comma */
  test_format_seg(
    ~name="Record trailing comments break",
    ~width=45,
    ~input=
      "let x = (canvas = 1, # The 2D grid # brush = 2, # Selected emoji # palette = 3 # Available emojis #) in x",
    ~expected=
      {|let x = (
  canvas = 1, # The 2D grid #
  brush = 2, # Selected emoji #
  palette = 3 # Available emojis #
) in
x|},
    (),
  ),
  /* When flat, record stays flat but body lands on new line */
  test_format_seg(
    ~name="Record trailing comments flat",
    ~width=80,
    ~input="let x = (a = 1, # field a # b = 2, # field b # c = 3) in x",
    ~expected={|let x = (a = 1, # field a # b = 2, # field b # c = 3) in
x|},
    (),
  ),
  /* Simple trailing comment after comma */
  test_format_seg(
    ~name="Trailing comment after comma",
    ~width=35,
    ~input="let x = (a = 1, # hi # b = 2) in x",
    ~expected={|let x = (a = 1, # hi # b = 2) in
x|},
    (),
  ),
  /* Standalone comment on its own line */
  test_format_seg(
    ~name="Standalone comment before let",
    ~width=25,
    ~input={|# standalone comment #
let x = 1 in x|},
    ~expected={|# standalone comment #
let x = 1 in
x|},
    (),
  ),
  test_format_seg(
    ~name="Standalone comment after code keeps its own line",
    ~width=80,
    ~input={|1
# standalone #|},
    ~expected={|1
# standalone #|},
    (),
  ),
  test_format_seg(
    ~name=
      "Standalone comment between case rules is not pulled onto previous rule",
    ~width=80,
    ~input={|case x
| A => 1
# about B #
| B => 2
end|},
    ~expected={|case x
| A =>
  1
  # about B #
| B => 2
end|},
    (),
  ),
  test_format_seg(
    ~name="Inline comment after infix operator stays after operator",
    ~width=25,
    ~input="1 + # c # 2",
    ~expected="1 + # c # 2",
    (),
  ),
  test_format_seg(
    ~name=
      "Standalone comment after infix operator keeps its line and is idempotent",
    ~width=40,
    ~input={|(5 ::
# sc #
[])|},
    ~expected={|(
  5
  ::
  # sc #
  []
)|},
    (),
  ),
  test_format_seg(
    ~name="Inline comment after label = stays after = and is idempotent",
    ~width=10,
    ~input="(a = # c # 1)",
    ~expected={|(
  a = # c #
  1
)|},
    (),
  ),
  test_format_seg(
    ~name="Inline comment after type ascription : stays after :",
    ~width=40,
    ~input="let x : # c # Int = 1 in x",
    ~expected={|let x : # c # Int = 1 in
x|},
    (),
  ),
  /* Sum type constructors with trailing comments:
     infix + stays attached to following constructor */
  test_format_seg(
    ~name="Sum type + with trailing comments",
    ~width=40,
    ~input=
      "type T = + A # a long comment here # + B # another long comment # + C # third # in 1",
    ~expected=
      {|type T =
  + A # a long comment here #
  + B # another long comment #
  + C # third # in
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
  1 + 2 + 3
  + 4 + 5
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
  test_format_seg(
    ~name="Leading blank lines do not leave a stray single newline",
    ~width=40,
    ~input={|

1 + 2|},
    ~expected="1 + 2",
    (),
  ),
  test_format_seg(
    ~name=
      "Blank line inside flat-packed expression does not leave a single newline",
    ~width=40,
    ~input={|1

+ 2|},
    ~expected="1 + 2",
    (),
  ),
  test_case(
    "Infix fill mode is idempotent regardless of child indentation",
    `Quick,
    () => {
      let input = "bar <= (a = let y = foo in 42, b = (1, y))";
      let pass1 = format_seg(~width=50, input);
      let pass2 = format_seg(~width=50, pass1);
      check(string, "idempotent", pass1, pass2);
    },
  ),
  test_case(
    "Hanging fun header is idempotent regardless of extra param spaces",
    `Quick,
    () => {
      let input = "let f = fun (        x        ) ->\n  a + b + c + d + e + f\nin f";
      let pass1 = format_seg(~width=40, input);
      let pass2 = format_seg(~width=40, pass1);
      check(string, "idempotent", pass1, pass2);
    },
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
    ~input="1 + 2   # note #",
    ~expected="1 + 2   # note #",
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

/* === Formatting and indentation laws ===
   Domain: complete programs drawn from Programs.gen (without modules or
   quotations) with extra spaces, blank lines, and inline/standalone
   comments sprinkled between pieces, checked across widths 12, 25, 40, 80. */

module FormattingLaws = {
  let print_raw = (seg: Segment.t): string =>
    Printer.of_segment(~holes="", ~concave_holes="", seg);

  let normalize_comment = (s: string): string =>
    String.split(s, ~on='\n')
    |> List.map(~f=String.lstrip)
    |> String.concat(~sep="\n");

  let rec tokens_and_comments = (seg: Segment.t): list(string) =>
    List.concat_map(seg, ~f=p =>
      switch (p) {
      | Piece.Secondary(w) when Secondary.is_comment(w) => [
          normalize_comment(Secondary.get_string(w.content)),
        ]
      | Secondary(_)
      | Grout(_) => []
      | Projector(pr) => [ProjectorCore.Kind.name(pr.kind)]
      | Tile(t) =>
        let rec interleave = (shs, chs) =>
          switch (shs, chs) {
          | ([], _) => []
          | ([s], _) => [s]
          | ([s, ...shs], [c, ...chs]) =>
            [s, ...tokens_and_comments(c)] @ interleave(shs, chs)
          | ([s, ...shs], []) => [s, ...shs]
          };
        interleave(Tile.effective_label(t), t.children);
      }
    );

  /* Formatting a segment twice at the same width equals formatting once. */
  let prettify_is_idempotent = (width: int, seg: Segment.t): unit => {
    let once = PrettySegment.prettify(~width, seg);
    let twice = PrettySegment.prettify(~width, once);
    check(
      string,
      "prettify_is_idempotent",
      print_raw(once),
      print_raw(twice),
    );
  };

  /* Formatting a complete program preserves its parsed term. */
  let prettify_preserves_meaning = (width: int, seg: Segment.t): unit => {
    let before =
      MakeTerm.from_zip_for_sem(Zipper.unzip(seg), ~root=Exp).term;
    let printed = print_raw(PrettySegment.prettify(~width, seg));
    switch (Parser.to_zipper(~root=Exp, printed)) {
    | None => fail("prettify_preserves_meaning: unparseable output")
    | Some(z) =>
      let after = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
      check(
        bool,
        "prettify_preserves_meaning",
        true,
        Language.Exp.fast_equal(before, after),
      );
    };
  };

  /* Re-indenting a prettified segment changes nothing. */
  let prettify_is_indent_fixpoint = (width: int, seg: Segment.t): unit => {
    let pretty = PrettySegment.prettify(~width, seg);
    let reindented = Indentation.reindent_segment(pretty);
    check(
      string,
      "prettify_is_indent_fixpoint",
      print_raw(pretty),
      print_raw(reindented),
    );
  };

  /* Formatting preserves every token and comment in original textual order. */
  let prettify_keeps_order = (width: int, seg: Segment.t): unit => {
    let pretty = PrettySegment.prettify(~width, seg);
    check(
      list(string),
      "prettify_keeps_order",
      tokens_and_comments(seg),
      tokens_and_comments(pretty),
    );
  };

  /* Canonical spacing is idempotent and preserves the parsed term. */
  let spacing_is_idempotent_and_sound = (seg: Segment.t): unit => {
    let once = SpaceNormalize.go(~canonicalize=true, seg);
    let twice = SpaceNormalize.go(~canonicalize=true, once);
    check(
      string,
      "spacing_is_idempotent",
      print_raw(once),
      print_raw(twice),
    );
    let before =
      MakeTerm.from_zip_for_sem(Zipper.unzip(seg), ~root=Exp).term;
    switch (Parser.to_zipper(~root=Exp, print_raw(once))) {
    | None => fail("spacing_preserves_meaning: unparseable output")
    | Some(z) =>
      let after = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
      check(
        bool,
        "spacing_preserves_meaning",
        true,
        Language.Exp.fast_equal(before, after),
      );
    };
  };

  /* Re-indentation is idempotent and level_of agrees with level_map. */
  let indentation_is_consistent = (seg: Segment.t): unit => {
    let levels = Indentation.level_map(seg);
    Id.Map.iteri(levels, ~f=(~key as id, ~data as lvl) =>
      check(
        int,
        "level_of_agrees_with_level_map",
        lvl,
        Indentation.level_of(~target_id=id, seg),
      )
    );
    let once = Indentation.reindent_segment(seg);
    let twice = Indentation.reindent_segment(once);
    check(
      string,
      "reindent_is_idempotent",
      print_raw(once),
      print_raw(twice),
    );
  };

  /* Sprinkle extra spaces, blank lines, and comments onto a parsed segment. */
  let decorate = (seed: int, seg: Segment.t): Segment.t => {
    let rng = Stdlib.Random.State.make([|seed|]);
    let mk_nl = () => Piece.secondary(Secondary.mk_newline(Id.mk()));
    let mk_sp = () => Piece.secondary(Secondary.mk_space(Id.mk()));
    let mk_comment = text =>
      Piece.secondary({
        id: Id.mk(),
        content: Comment(text),
      });
    let extras = () =>
      switch (Stdlib.Random.State.int(rng, 20)) {
      | 0 => [mk_sp(), mk_sp(), mk_sp()]
      | 1 => [mk_nl(), mk_nl()]
      | 2 => [mk_sp(), mk_comment("# c #"), mk_sp()]
      | 3 => [mk_nl(), mk_comment("# sc #"), mk_nl()]
      | _ => []
      };
    let rec go = (seg: Segment.t): Segment.t =>
      List.concat_map(seg, ~f=p =>
        switch (p) {
        | Piece.Tile(t) =>
          let t' =
            Piece.Tile({
              ...t,
              children: List.map(t.children, ~f=go),
            });
          extras() @ [t'];
        | Secondary(_)
        | Grout(_)
        | Projector(_) => [p]
        }
      );
    go(seg);
  };

  let gen = {
    open QCheck.Gen;
    let opts = {
      ...Programs.running,
      size: 2,
      quotations: false,
      module_types: false,
    };
    let* src = Programs.gen(opts);
    let* width = oneof_list([12, 25, 40, 80]);
    let+ seed = int_bound(100000);
    (src, width, seed);
  };

  let arb =
    QCheck.make(
      ~print=
        ((src, width, seed)) =>
          Printf.sprintf("width=%d seed=%d\n%s", width, seed, src),
      gen,
    );

  let laws = {
    let formatted = QuickAndSlow.aim("programs formatted");
    QuickAndSlow.law(
      ~quick=4,
      ~count=80,
      ~aims=[formatted],
      "Formatting, spacing, and indentation laws",
      arb,
      ((src, width, seed)) =>
      if (String.is_substring(src, ~substring="module")
          || String.is_substring(src, ~substring="{")) {
        true;
      } else {
        switch (PersistentZipper.parse_text(~source="law", ~root=Exp, src)) {
        | None => true
        | Some(z) =>
          let seg =
            Zipper.unselect_and_zip(~erase_buffer=true, z) |> decorate(seed);
          QuickAndSlow.reach(formatted);
          prettify_is_idempotent(width, seg);
          prettify_preserves_meaning(width, seg);
          prettify_is_indent_fixpoint(width, seg);
          prettify_keeps_order(width, seg);
          spacing_is_idempotent_and_sound(seg);
          indentation_is_consistent(seg);
          true;
        };
      }
    );
  };
};

let tests = [
  ("PrettyPrint.Signs", formatting_signs @ known_faults),
  ("PrettyPrint.TrailingHoles", trailing_hole_tests),
  ("PrettyPrint.BlockFormBody", block_form_body_tests),
  ("PrettyPrint.Flat", flat_tests),
  ("PrettyPrint.Breaking", breaking_tests),
  ("PrettyPrint.Delimiters", delimiter_tests),
  ("PrettyPrint.Case", case_tests),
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
  ("PrettyPrint.Laws", FormattingLaws.laws),
];
