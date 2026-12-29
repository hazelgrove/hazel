/* Independent tests prepared for #3548 on origin/finish/modules-solid.
   Covers fresh-line keyword prefixes, signature same-line member heads,
   member-without-semicolon indentation and Enter, and member-line typing
   regressions. Left out of test/haz3ltest.re until #3548 lands. */
open Alcotest;
open Haz3lcore;
open Language;

let parse_exn = (~root=Sort.Exp, src: string): Zipper.t =>
  Parser.to_zipper(~root, src)
  |> Option.value_or_thunk(~default=() => fail("failed to parse: " ++ src));

let completed_str = (~root=Sort.Exp, src: string): string => {
  let z = parse_exn(~root, src);
  let seg = Zipper.unselect_and_zip(z);
  let comp = CanonicalCompletion.for_make_term(seg).completed_seg;
  Printer.of_segment(~holes="?", ~concave_holes="", comp);
};

let typed_equals_at_once = (~root=Sort.Exp, src: string): bool => {
  let z = parse_exn(~root, src);
  let typed = MakeTerm.from_zip_for_sem(z, ~root).term;
  Printed.equal.exp(typed, AtOnce.exp(src));
};

/* Fresh-line keyword prefixes (th, te, el, in) must mold as operands
   when no open form owes that keyword, not as infix operators. */
let keyword_prefix_cases = [
  ("th after module member", "{\n  let x = 1\n  th\n}"),
  ("te after module member", "{\n  let x = 1\n  te\n}"),
  ("el after module member", "{\n  let x = 1\n  el\n}"),
  ("en after module member", "{\n  let x = 1\n  en\n}"),
];

let check_keyword_prefix = ((name, src), ()) => {
  let z = parse_exn(src);
  let seg = Zipper.unselect_and_zip(z);
  let printed = Printer.of_segment(~holes="?", ~concave_holes="", seg);
  check(
    bool,
    name ++ ": no spurious trailing hole from TokInfix",
    false,
    String.is_substring(printed, ~substring="?"),
  );
};

/* Inside a signature, a same-line `let` or `module` ends the preceding
   type/pattern/mpat operand instead of being parsed as an expression. */
let sig_member_same_line = () => {
  let src = "1 : { let x : Int let y }";
  let z = parse_exn(src);
  let term = MakeTerm.from_zip_for_sem(z, ~root=Sort.Exp).term;
  switch (term.term) {
  | Asc(_, { term: Sig(Open([_, _])), _ }) => ()
  | _ => fail("expected two Sig items, got: " ++ Exp.show(term))
  };
};

/* Module members without `;` must indent at member level (not compound
   diagonally), and Enter inside an unclosed `{` must stay at member level. */
let member_no_semi_reindent = () => {
  let src = "{\nlet x = 1\nlet y = 2\n}";
  let seg = Zipper.unselect_and_zip(parse_exn(src));
  let fixed = Indentation.reindent_segment(seg);
  check(
    string,
    "reindent module without semicolons",
    "{\n  let x = 1\n  let y = 2\n}",
    Printer.of_segment(~holes="", fixed),
  );
};

let member_no_semi_enter = () => {
  let z = parse_exn("{\n  let x = 1");
  let res =
    Perform.go(
      ~settings=CoreSettings.on,
      ~statics=CachedStatics.empty,
      ~syntax=CachedSyntax.init(z),
      ~root=Sort.Exp,
      Action.Insert("\n"),
      {
        zipper: z,
        col_target: None,
      },
    );
  switch (res) {
  | Error(_) => fail("Insert newline failed")
  | Ok(z') =>
    check(
      string,
      "Enter after member stays at member_base",
      "{\n  let x = 1\n  ",
      Printer.of_segment(~holes="", Zipper.unselect_and_zip(z')),
    )
  };
};

/* Regressions already supported on modules-solid (`de3bbe9e6f`): member
   lines without `;`, `in` retyping (including after `x.`), sig gaps,
   and `case let x = 1 in x | _ => 2 end` inside a module. */
let already_supported_cases = [
  ("module without semicolons", "{\n  let x = 1\n  let y = 2\n}"),
  (
    "unfinished paren before next member",
    "module Counter = {\n  let start = 0;\n  let next = (start + 1\n  let after = next + 1\n} in\nCounter.after",
  ),
  ("signature without semicolons", "1 : {\n  let x : Int\n  let y : Int\n}"),
  (
    "retype in after projection (5055ba20fa)",
    "{\n  x.\n  let a = 1\n  in a\n}",
  ),
  ("sig gap adoption (94cbe7001e)", "1 : {\n  x\n  let y\n}"),
  ("case scrutinee let in module", "{ case let x = 1 in x | _ => 2 end }"),
];

let check_already_supported = ((name, src), ()) =>
  check(
    bool,
    name ++ ": typed matches at-once",
    true,
    typed_equals_at_once(src),
  );

let tests = (
  "ModuleCompletion",
  List.map(keyword_prefix_cases, ~f=((name, _) as c) =>
    test_case(
      "fresh-line keyword prefix: " ++ name,
      `Quick,
      check_keyword_prefix(c),
    )
  )
  @ [
    test_case("sig member on same line", `Quick, sig_member_same_line),
    test_case(
      "reindent module without semicolons",
      `Quick,
      member_no_semi_reindent,
    ),
    test_case(
      "Enter after module member without semicolon",
      `Quick,
      member_no_semi_enter,
    ),
  ]
  @ List.map(already_supported_cases, ~f=((name, _) as c) =>
      test_case("regression: " ++ name, `Quick, check_already_supported(c))
    ),
);
