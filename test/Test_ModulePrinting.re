/* What modules and signatures, unfinished ones too, must print as. Read the
   two properties first; the programs and the test cases follow. */
open Haz3lcore;
open Language;
open EditingPrelude;

let exp_to_segment = ReadBack.exp_to_segment;

/* The program without the parentheses in its expressions, so that the printer
   has to put back the ones it needs. */
let without_parens = (e: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | Parens(inner) => continue(inner)
        /* Only parentheses are to go, so every other form, a new one too, is
           kept, with the same done inside it. */
        | _ => continue(e)
        },
    e,
  );

let printed = (program: Exp.t): string =>
  print_seg(exp_to_segment(program));

/* PROPERTIES */

/* A module or signature prints as text that reads back as the same program. */
let prints_and_reads_back = (text: string): bool => {
  let program = without_parens(AtOnce.exp(text));
  Printed.equal.exp(program, AtOnce.exp(printed(program)));
};

/* A module or signature typed one character at a time is the program that
   reading it at once gives. */
let typed_as_it_is_read = (text: string): bool =>
  switch (Parser.to_term(~root=Exp, text)) {
  | Some(typed) => Printed.equal.exp(typed, AtOnce.exp(text))
  | None => false
  };

/* THE PROGRAMS */

/* Each member and item alone and beside each neighbour, on both sides. */
let beside = (items: list(string), neighbours: list(string)): list(string) =>
  List.concat_map(items, ~f=item =>
    [item, item ++ ";"]
    @ List.concat_map(neighbours, ~f=n =>
        [item ++ "; " ++ n, n ++ "; " ++ item]
      )
  );

/* What a member can be, with the parentheses it takes to type it. */
let module_members = [
  "x",
  "(1; 2)",
  "(let y = 1 in y)",
  "(type T = Int in 1)",
  "(module M = 1 in x)",
  "fun y -> (1; 2)",
  "fun y -> (let z = 1 in z)",
  "use Int in (let z = 1 in (1; 2))",
  "if x then 1 else (1; 2)",
  "use Int in (1; 2)",
  "typfun A -> (1; 2)",
  "(a=(1; 2))",
  "a=(1; 2)",
  "x : Int",
  "x === x",
  "?",
  "1abc",
  "let v = (1; 2)",
  "let v = fun y -> (1; 2)",
  "let y(z) : Int = 1",
  "type T = Int",
  "type T = + A + B",
  "type T = { let y }",
  "module N = (1; 2)",
  "module N() = 1",
  "module n() = 1",
  "module N = (let y = 1 in y)",
  "module ? = 1",
  "module 42 = 1",
  "module ?:Int = 1",
];
let signature_items = [
  "let y",
  "let y : Int",
  "let y(z)",
  "let (y z)",
  "type T = Int",
  "type T = + A + B",
  "type T = { let y }",
  "module M",
  "module M : Int",
  "module ?",
  "module ?:Int",
  "module 42",
  "?",
  "1abc",
];
let around_modules = [
  "let v : F(One, Two).T = x in v",
  "let v : F@<Int>(a=One, b=G(Two, 1)).T = x in v",
  "module N () = 1 in N()",
  "module N () = 1 in ??, true",
  "module m() = 1 in m()",
  "module N(()) = 1 in N(())",
  "module M = (1; 2) in x",
  "module M = x === x in 1",
  "module M = 1 in (2; 3)",
  "module M = (let y = 1 in y) in x",
  "module ?:Int = 1 in 2",
  "1 : w { x } + 2",
  "1 : w { x; y } + 2",
  "1 : { x y }",
  "1 : { module M = 1 }",
  "type (a) = Int in 1",
  "let (x y) = 1 in 2",
];

let bodies = (items: list(string)): list(string) =>
  List.map(items, ~f=body => "{ " ++ body ++ " }");
let signatures = (items: list(string)): list(string) =>
  List.map(items, ~f=body => "1 : { " ++ body ++ " }");

let all_bodies = bodies(beside(module_members, ["x", "let v = 1", "?"]));
let all_signatures = signatures(beside(signature_items, ["let y", "?"]));
/* For the quick tests: each alone and, for a member, before another one,
   where the printer has to say where it ends. */
let quick_programs =
  bodies(module_members)
  @ bodies(List.map(module_members, ~f=m => m ++ "; x"))
  @ signatures(signature_items)
  @ around_modules;

/* THE LAW */

/* Fails naming the property, with the program and what it prints as. */
let check_all =
    (name: string, property: string => bool, programs: list(string)): unit =>
  List.iter(programs, ~f=text =>
    if (!property(text)) {
      Alcotest.failf(
        "Not true: %s\nof\n%s\nwhich prints as\n%s",
        name,
        text,
        printed(without_parens(AtOnce.exp(text))),
      );
    }
  );

let reads_back_law = (name, speed, programs) =>
  Alcotest.test_case(name, speed, () =>
    check_all(
      "a module or signature prints as text that reads back",
      prints_and_reads_back,
      programs,
    )
  );
let typed_law = (name, speed, programs) =>
  Alcotest.test_case(name, speed, () =>
    check_all(
      "a module or signature is typed as it is read",
      typed_as_it_is_read,
      programs,
    )
  );

/* Include persistence, as for format at the CLI. Reusing the first
   segment would skip reading the printed hole markers and deciding
   where an unfinished declaration ends. */
let format_twice = text => {
  let parse = text =>
    PersistentZipper.parse_text(
      ~source="module format",
      ~root=Exp,
      Token.trim_leading_code_whitespace(text),
    )
    |> Option.value_exn;
  let read = z => MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let format = z =>
    Zipper.unselect_and_zip(~erase_buffer=true, z)
    |> PrettySegment.prettify(~width=60)
    |> MarkerParse.seg_to_text;
  let original = parse(text);
  let once = format(original);
  let again = parse(once);
  Alcotest.check(
    Alcotest.bool,
    text ++ " reads back",
    true,
    Printed.equal.exp(read(original), read(again)),
  );
  Alcotest.check(Alcotest.string, text, once, format(again));
  once;
};
let gaps =
  Alcotest.test_case(
    "A missing semicolon starts another item after formatting", `Quick, () =>
    List.iter(
      [
        "{\n  let x = 1\n  let y = x + 1\n}",
        "{\n  module X = {}\n  module Y = X\n}",
        "type S = {\n  let x : Int\n  let y : Bool\n} in 0",
        "type S = {\n  module X : {}\n  module Y : {}\n} in 0",
      ],
      ~f=text => {
        let once = format_twice(text);
        Alcotest.check(
          Alcotest.bool,
          "mark the missing separator",
          true,
          String.is_substring(once, ~substring=Token.concave_hole_marker),
        );
      },
    )
  );

let comments_at_gaps =
  Alcotest.test_case(
    "Standalone comments and the following member stay at member level",
    `Quick,
    () => {
      let gap = " " ++ Token.concave_hole_marker;
      let check = (before, after) =>
        Alcotest.check(Alcotest.string, before, after, format_twice(before));
      List.iter(
        [
          "let x = 1",
          "type T = Int",
          "module M = {let x = 1}",
          "let x = 1 # first #",
        ],
        ~f=first => {
          let left = "{\n  " ++ first ++ "\n  # c #";
          let right = "\n  let y = x + 1\n}";
          check(left ++ right, left ++ gap ++ right);
          check(
            left ++ "\n  # d #" ++ right,
            left ++ "\n  # d #" ++ gap ++ right,
          );
        },
      );
      check(
        "type S = { type T\n# c #\nlet x : T } in 1",
        "type S = {\n  type T\n  # c #" ++ gap ++ "\n  let x : T\n} in\n1",
      );
    },
  );

let unfinished =
  Alcotest.test_case(
    "An unfinished member ends before its sibling and the closing brace",
    `Quick,
    () => {
      Alcotest.check(
        Alcotest.string,
        "each item at its own level",
        "{\n  type T;\n  let x : T\n}",
        format_twice("{ type T; let x : T }"),
      );
      List.iter(
        [
          "{ type T; let x : T = 1 }",
          "{ type T; module X : {} }",
          "{ let x; let y }",
          "{ module M = { type T; let x : T } }",
          "type S = { type T; let x : T } in 0",
        ],
        ~f=text =>
        ignore(format_twice(text))
      );
    },
  );

let missing_braces =
  Alcotest.test_case(
    "An unclosed body keeps each operand in its item", `Quick, () =>
    List.iter(
      [
        "{{\n.",
        "{ {\n.x",
        "{{\n: Int",
        "{{\n+ 4",
        "module M = { module N : {} 1 2",
        "let m = { module N : {} 1 2",
        "module M = { module N : {} 1\n2",
        "module M = { module N : {} 1 2\n3",
        "{ 1 z = 2",
        "{ 1 z=2 }",
        "{ 1 z=2, b=3",
        "{ 1; 2 z=3",
        "{ 1 (z=2)",
        "{ let x = 1 z=2",
      ],
      ~f=text =>
      Alcotest.check(
        Alcotest.option(Alcotest.string),
        text,
        None,
        Test_PrintReadsBack.refuted(AtOnce.exp(text)),
      )
    )
  );
/* A final semicolon changes neither the items nor their completeness. */
let ends_the_last_item = (before, after) => {
  let plain = before ++ after;
  let text = before ++ ";" ++ after;
  let term = AtOnce.exp(text);
  let same = Printed.equal.exp(AtOnce.exp(plain));
  let kept = s =>
    String.count(s, ~f=Char.equal(';'))
    == String.count(text, ~f=Char.equal(';'));
  same(term)
  && ReadBack.is_in_place(term)
  && kept(printed(term))
  && kept(format_twice(text))
  && (
    switch (PersistentZipper.fast_load(~root=Exp, text)) {
    | Error(_) => false
    | Ok((_, z)) => same(MakeTerm.from_zip_for_sem(z, ~root=Exp).term)
    }
  );
};
let tests = (
  "ModulePrinting",
  [
    Alcotest.test_case(
      "A comment before the final semicolon stays in place", `Quick, () =>
      List.iter(["{1 #k# ;}", "1 : {type T #k# ;}"], ~f=text =>
        switch (PersistentZipper.fast_load(~root=Exp, text)) {
        | Error(why) => Alcotest.fail(why)
        | Ok((_, z)) =>
          Alcotest.(check(string))(text, text, Printer.of_zipper(z))
        }
      )
    ),
    Alcotest.test_case("A terminal semicolon ends the last item", `Quick, () =>
      List.iter(
        [
          ("{ let a = 1; let b = 2", " }"),
          ("{ 1", "#last# }"),
          ("1 : { let a : Int", " }"),
          ("1 : { module M : {}; type T", " }"),
        ],
        ~f=((before, after)) =>
        Alcotest.(check(bool))(
          before ++ ";" ++ after,
          true,
          ends_the_last_item(before, after),
        )
      )
    ),
    Alcotest.test_case(
      "A final semicolon leaves the closing brace at its own level", `Quick, () =>
      Alcotest.(check(string))(
        "two members",
        "{\n  let a = 1;\n  let b = 2;\n}",
        format_twice("{ let a = 1; let b = 2; }"),
      )
    ),
    missing_braces,
    gaps,
    comments_at_gaps,
    unfinished,
    reads_back_law("print and read back", `Quick, quick_programs),
    reads_back_law(
      "print and read back, more",
      `Slow,
      all_bodies @ all_signatures,
    ),
    typed_law(
      "signatures are typed as read",
      `Quick,
      signatures(signature_items),
    ),
    typed_law(
      "modules and signatures are typed as read, more",
      `Slow,
      all_bodies @ all_signatures @ around_modules,
    ),
  ],
);
