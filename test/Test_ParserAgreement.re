open Haz3lcore;
open Language;
open MenhirParser;

/* The law of the fast parser: it reads a text as the editor does, or gives up
   and the editor's own parser takes over. Never a third thing: a text it reads
   otherwise loads as another program than the one that was saved.

   Every successful fast load must agree with the editor. Check Menhir's
   term and the segment before loading too, except where loading is known
   to change them. Only a successful fast load counts toward coverage. */

/* What the editor makes of a text, as it loads one with hole markers. */
let editor_segment = (text: string): option(Segment.t) =>
  MarkerParse.of_text(text, ~root=Exp)
  |> Option.map(~f=Zipper.unselect_and_zip(~erase_buffer=true));

let read = (seg: Segment.t): Exp.t => MakeTerm.go(seg).term;

/* FastParse may give up after parsing, but handing Menhir the tokens
   already lexed must give exactly the same tree or error position. */
let parse = run =>
  switch (run()) {
  | ast => Ok(ast)
  | exception (Failure(why)) => Error(why)
  };

let check_lexed = (text, expected, tokens) => {
  let actual = parse(() => Interface.parse_lexed_program(tokens));
  if (!Result.equal(AST.equal_exp, String.equal, expected, actual)) {
    Alcotest.(check(result(testable(AST.pp_exp, AST.equal_exp), string)))(
      text,
      expected,
      actual,
    );
  };
};

let menhir_term = (text: string): option(Exp.t) => {
  let parsed = parse(() => Interface.parse_program(text));
  Option.iter(FastParse.lex_with_gaps(text), ~f=lexed =>
    check_lexed(text, parsed, lexed.for_menhir)
  );
  switch (parsed) {
  | Ok(ast) =>
    Some(
      Conversion.Exp.of_menhir_ast(ast)
      |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh()),
    )
  | Error(_) => None
  };
};

/* Parentheses count; projectors do not, as Menhir drops their triggers. */
let same_term: (Exp.t, Exp.t) => bool =
  Equality.(
    equality({
      ...syntactic_settings,
      ignore_projectors: true,
    })
  ).
    exp;

/* The tokens of a text, as Menhir's lexer has them. */
let tokens_of = (text: string): list(string) => {
  Lexer.reset();
  let lexbuf = Lexing.from_string(text);
  let rec go = tokens =>
    switch (Lexer.raw_token(lexbuf)) {
    | EOF => List.rev(tokens)
    /* Every other token, one added later too, is kept as its text. */
    | _ => go([Lexing.lexeme(lexbuf), ...tokens])
    };
  go([]);
};

/* Where Menhir's term is known to say something else than the editor, for one
   and the same segment: only what loads counts there.
   - `⧖` in a type annotation, a module or a signature. The marker is read so
     that saved programs load fast, and loading molds what is around it.
   - `^^fold(x)`, whose trigger Menhir's term drops and FastParse puts back. */
let only_loading_counts = (text: string): bool => {
  let tokens = tokens_of(text);
  let has = token => List.mem(tokens, token, ~equal=String.equal);
  has(Token.concave_hole_marker)
  && (has(":") || has("{"))
  || List.exists(tokens, ~f=Token.is_projector_invoke);
};

type verdict =
  | GivesUp
  | NotLanded
  | Agrees
  | Disagrees(string);

let verdict = (text: string): verdict =>
  switch (menhir_term(text)) {
  | None => GivesUp
  | Some(term) =>
    switch (editor_segment(text)) {
    | None => Disagrees("the editor does not read it")
    | Some(seg) =>
      let agrees = same_term(read(seg));
      switch (PersistentZipper.fast_load(~root=Exp, text)) {
      | Error(_) =>
        agrees(term) || only_loading_counts(text)
          ? NotLanded : Disagrees("Menhir disagrees before fallback")
      | Ok((landed, loaded)) =>
        /* Remolding can change even a segment the readers agreed on. */
        let after = Zipper.unselect_and_zip(~erase_buffer=true, loaded);
        if (!agrees(read(after))) {
          Disagrees("another program loads");
        } else if (agrees(term)
                   && agrees(read(landed))
                   || only_loading_counts(text)) {
          Agrees;
        } else {
          Disagrees("only loading makes it the same program");
        };
      };
    }
  };

/* Texts: a term over the whole grammar, printed with only the parentheses it
   has, so that forms meet at every precedence, then changed at a few tokens,
   and with gaps left out or added. Each token carries the gap before it. */
let print_loose = (e: AST.exp): string =>
  QCheck_Util.print_generated(
    ~settings={
      ...ExpToSegment.Settings.editable(~inline=true),
      parenthesization: Structural,
    },
    e,
  );

let gen_changed_term = (~fuel=?, ()) => {
  open QCheck.Gen;
  let* term = AST.gen_exp_full(~size=4, ~fuel?, ());
  let+ seed = int_bound(1000);
  Mistyped.change(~loose=true, seed, _ => print_loose(term))
  |> List.map(~f=(t: FastParse.tok) => t.text);
};

/* A chain of operands and operators of one sort, with no parentheses around
   any two, in one of the places that sort can stand. What binds tighter, and
   where a form ends, is all there is to such a text, and full terms, being
   large, rarely have two given forms side by side. */
let gen_chain: QCheck.Gen.t(list(string)) = {
  open QCheck.Gen;
  /* `|` between the choices, spaces between their tokens. */
  let choice = choices =>
    String.split(choices, ~on='|') |> List.map(~f=String.strip) |> oneof_list;
  let chain = (~operands, ~operators) => {
    let* first = choice(operands);
    let* n = int_range(0, 3);
    let+ rest =
      list_size(pure(n), pair(choice(operators), choice(operands)));
    String.concat(
      ~sep=" ",
      [first, ...List.map(rest, ~f=((op, e)) => op ++ " " ++ e)],
    );
  };
  let typ_operands = "A | A | Int | a | ? | ^o^ | A ( Int ) | A ( a = Int ) | + A | + A ( Int ) | + Int | rec t -> t | poly t -> A | abs t , u -> t | poly ( t , u ) -> t ( Int ) | a ( Int , _ ) | ( A ) ( _ ) | A . A ( Int ) | [ Int ] | ( A ) | Void | _ | `a-b` | ( a = Int ) | ( _ = A , ? = B ) | A ( ? = Int ) | [ `a-b` = Int ]";
  let typ =
    chain(~operands=typ_operands, ~operators="-> | ... | . | + | + | ⧖");
  /* What parentheses hold: entries, labeled or not. */
  let typ_entries =
    chain(~operands=typ_operands, ~operators="= | = | , | , | -> | . | +");
  let pat = {
    let* t = typ;
    chain(
      ~operands=
        "x | y | A | 1 | 007 | - 1 | - 1.5 | ( - 1 ) ( x ) | ? | _ | ^o^ | ^o^ | A ( x ) | ^o^ ( x ) | x ( ) | [ x ] | ( x ) | `a-b` | ( a = x ) | ( _ = x , ? = y ) | A ( ? = x ) | x : "
        ++ t,
      ~operators=":: | :: | ⧖ | = | = | ,",
    );
  };
  let exp = {
    let* t = typ;
    /* Include a nonbreaking space inside a would-be dollar name. */
    chain(
      ~operands=
        "x | y | $x | $A | $x y | A | 1 | 007 | 1.50 | ? | _ | ^o^ | ^o^ | - x | ! x | f ( x ) | ^o^ ( x ) | x @< A > | let x = 1 in x | type t = A in x | module M = 1 in x | theorem x = 1 in x | use A in x | eval x in x | fun x -> x | if x then y else x | ( x ) | [ x ] | `a-b` | ( a = x ) | ( _ = x , ? = y ) | f ( ? = x ) | f ( a = _ ) | t . a | x : A | x : "
        ++ t,
      ~operators="+ | - | :: | @ | ... | . | ; | && | == | ⧖ | , | , | = | =",
    );
  };
  let places = [
    (typ, "type t =", "in 1"),
    (typ, "let x :", "= 1 in 2"),
    (typ, "fun x :", "-> 1"),
    (typ, "case 1 | x :", "=> 1 end"),
    (typ, "x :", ""),
    (typ, "x @<", ">"),
    (typ_entries, "x @<", ">"),
    (typ_entries, "type t = A (", ") in 1"),
    (typ, "type t ( a , b ) =", "in 1"),
    (typ, "fun x : A (", ") -> 1"),
    (typ, "module M :", "= 1 in 2"),
    (typ, "{ type t =", "}"),
    (typ, "type s = { type t =", "} in 1"),
    (typ, "type t = [", "] in 1"),
    (typ_entries, "type t = (", ") in 1"),
    (typ_entries, "type t = [", "] in 1"),
    (typ_entries, "type t = A (", ") + B in 1"),
    (typ_entries, "x : (", ")"),
    (typ_entries, "fun x : (", ") -> 1"),
    (pat, "let", "= 1 in 2"),
    (pat, "fun", "-> 1"),
    (pat, "fix", "-> 1"),
    (pat, "forall", "-> 1"),
    (pat, "fun x ,", "-> 1"),
    (pat, "case 1 |", "=> 1 end"),
    (pat, "case 1 | A (", ") => 1 end"),
    (pat, "let (", ") = 1 in 2"),
    (pat, "fun (", ") -> 1"),
    (pat, "{ let", "= 1 }"),
    (pat, "type t = { let", "} in 1"),
    (pat, "type t = { let y ; let", "} in 1"),
    (exp, "", ""),
    (exp, "(", ")"),
    (exp, "[", "]"),
    (exp, "f (", ")"),
    (exp, "{", "}"),
    (exp, "{ let x = 1 ;", "}"),
    (exp, "{ let x =", "}"),
    (exp, "let x =", "in x"),
    (exp, "case", "end"),
    (exp, "case 1 | x =>", "end"),
    (exp, "if", "then 1 else 2"),
    (exp, "test", "end"),
  ];
  let* (sort, before, after) = oneof_list(places);
  let+ chain = sort;
  String.split(before ++ " " ++ chain ++ " " ++ after, ~on=' ')
  |> List.filter(~f=token => !String.is_empty(token));
};

let arb_text = (~fuel=?, ()) => {
  open QCheck;
  open Gen;
  let gen = {
    let* tokens = oneof([gen_changed_term(~fuel?, ()), gen_chain]);
    let gap =
      oneof_weighted([
        (12, pure(" ")),
        (1, pure("")),
        (1, oneof_list(["\n", "  ", " # c # ", "#c#"])),
      ]);
    let+ gaps = list_size(pure(List.length(tokens)), gap);
    List.map2_exn(tokens, gaps, ~f=(text, gap): FastParse.tok =>
      {
        text,
        gap,
      }
    );
  };
  make(~print=Mistyped.text_of, ~shrink=Shrink.list_spine, gen);
};

/* The law over random texts. It also fails if both paths read fewer than
   [min_read_percent] of them, as giving up on everything would satisfy it. */
let law = (~fuel=?, ~speed_level, ~count, ~min_read_percent, ()) => {
  let (total, was_read) = (ref(0), ref(0));
  let (name, speed, run) =
    QCheck_alcotest.to_alcotest(
      ~speed_level,
      QCheck.Test.make(
        ~name=Printf.sprintf("random texts (%d)", count),
        ~count,
        arb_text(~fuel?, ()),
        tokens => {
          let text = Mistyped.text_of(tokens);
          Int.incr(total);
          switch (verdict(text)) {
          | GivesUp
          | NotLanded => true
          | Agrees =>
            Int.incr(was_read);
            true;
          | Disagrees(how) => QCheck.Test.fail_reportf("%s: %S", how, text)
          };
        },
      ),
    );
  Alcotest.test_case(
    name,
    speed,
    args => {
      total := 0;
      was_read := 0;
      run(args);
      Alcotest.(check(bool))(
        Printf.sprintf("Both paths read enough: %d of %d", was_read^, total^),
        true,
        was_read^ * 100 >= total^ * min_read_percent,
      );
    },
  );
};

/* What the law found, or a review did, by the reason in Parser.mly or
   Lexer.mll. Giving up is as good as agreeing, so either passes. */
let found = [
  ("A wildcard module binder", ["x : {module _ : Int}"]),
  (
    "An invalid module name agrees when accepted",
    ["x : { module $_$ : Int }"],
  ),
  (
    "a hole before an ambiguous tile must survive loading",
    [
      "¿(x)",
      "¿ ()",
      "x ⧖ t",
      "x ⧖ - y",
      "case 1 | x : A ⧖ + Int + Int + A => 1 end",
      "^o^ ⧖ (x)",
      "^o^ ⧖ ()",
      "^o^ ⧖ (x) + 1",
      "a ⧖ ^o^ ⧖ ()",
    ],
  ),
  (
    "an invalid token at the start of a longer pattern",
    [
      "type t = { let ^o^ : Int } in 1",
      "type t = { let ^o^(x) } in 1",
      "type t = { let ^o^() } in 1",
      "type t = { let ^o^ :: x } in 1",
      "type t = { let ^o^ ⧖ x } in 1",
      "type t = { let x :: ^o^(x) } in 1",
      "type t = { let x : A -> ^o^ :: y } in 1",
      "let ^o^ ⧖ x = 1 in 2",
      "fun ^o^ ⧖ x -> 1",
      "case 1 | ^o^ ⧖ x => 2 end",
    ],
  ),
  (
    "a hole or an invalid token beside a `⧖` in a binder",
    [
      "typfun ? ⧖ b -> 1",
      "typfun b ⧖ ? -> 1",
      "typfun $_$ ⧖ x -> 1",
      "typfun ($_$ ⧖ x, y) -> 1",
      "1 @<poly ? ⧖ y -> Nat>",
      "type ^o^ ⧖ x = Int in 1",
      "type t(? ⧖ x) = Int in 1",
    ],
  ),
  (
    "a hole for the parameters of a type",
    ["type A ( ) = ? in 9", "typfun A ( ) -> x", "type A() = ? in 9"],
  ),
  (
    "an applied variant in a sum after a leading plus",
    [
      "type t = + A(Int) + B -> C in 1",
      "type t = + A(Int) + B ... C in 1",
      "type t = + A(Int) + B.c in 1",
      "type t = + A(Int, Bool) + B -> C in 1",
      "type t = + A(_=Int) + B -> C in 1",
    ],
  ),
  (
    "a single variant after a leading plus",
    [
      "type t = + A(Int) -> B in 1",
      "type t = + A(Int) ... B in 1",
      "type t = + A(Int).b in 1",
      "type t = A -> + B(Int) -> C in 1",
      "type t = [+ Void] in 1",
    ],
  ),
  (
    "a chain of labels in a parameter",
    [
      "fun a=b=x -> x",
      "fix a=b=x -> x",
      "forall a=b=x -> x",
      "fun a=b=x, c=y -> x",
    ],
  ),
  (
    "a comma after the body of a form with `in`",
    [
      "[theorem x = 1 in x, 2]",
      "(theorem x = 1 in x, 2)",
      "[let x = 1 in x, 2]",
      "f(use Int in x, 2)",
      "(a=type t = Int in x, 2)",
      "[fun y -> let x = 1 in x, 2]",
      "let y = let x = 1 in x, 2 in y",
    ],
  ),
  (
    "a comma before a closing bracket",
    ["(1,)", "f(a, b,)", "let (x,) = 1 in x"],
  ),
  (
    "an expression as a module's member",
    [
      "{ let x = 1 in 2 }",
      "{ type y = ? in $_$ }",
      "{ module M = 1 in 2 }",
      "{ let y = 1; x : A }",
      "{ let y = 1; 2 + x : A }",
    ],
  ),
  (
    "an invalid token before an argument or `-`",
    [
      "case 1 | y => ^o^(1) end",
      "case 1 | y => ^o^() end",
      "case 1 | y => 2 + ^o^(1) end",
      "case x . ^o^ (1) | y => 1 end",
      "case ^o^ - 1 end",
    ],
  ),
  (
    "tokens the editor joins without a gap",
    [
      "x=-1",
      "let x=-1 in x",
      "x|>-y",
      "1+-2",
      "64--20",
      "!!true",
      "[1,-2]",
      "x::-y",
      "test$_$ end",
      "type?= Int in x",
      "if x then^x else x",
      "fun?-> x",
      "f@<A>==1",
    ],
  ),
  (
    "a `⧖` after an ascription",
    [
      "let y = x : A ⧖ a in 2",
      "(x : A ⧖ a, 1)",
      "x : A ⧖ Int",
      "x : A ⧖ (a)",
      "x : A ⧖ -x",
      "x : A ⧖ y ⧖ (x)",
      /* at the start of a program, where loading molds the name again: one
         that begins a keyword would lose the `⧖` */
      "x : A ⧖ t",
      "x : A ⧖ t . a",
      "1 : Int ⧖ abs",
      "1 : Int ⧖ { let x = 1 }",
    ],
  ),
  ("brackets around a gap", ["[ ]", "{ }", "[ # c # ]", "{\n}", "[]", "{}"]),
  (
    "derivation keywords",
    [
      "of_prop",
      "(of_prop = 1)",
      "x . of_prop",
      "type t = (of_alfa_exp = Int) in 1",
      "type t = A . of_alfa_typ in 1",
      "let (of_ctx = x) = 1 in x",
      "fun of_jdmt = x -> x",
      "case 1 | of_alfa_pat = x => x end",
      "f(of_alfa_tpat = 1)",
    ],
  ),
  (
    "multi-token type operand after a dot",
    [
      "type t = A . proof_of 1 end in 1",
      "type t = (A . proof_of 1 end) in 1",
      "x : A . proof_of 1 end",
      "type t = A . Unknown Internal in 1",
      "x : A . Unknown Internal",
    ],
  ),
  (
    "quoted label across a line break",
    [
      "(`a\nb` = 1)",
      "(`a\rb` = 1)",
      "`a\nb`",
      "x . `a\nb`",
      "type t = (`a\nb` = Int) in 1",
    ],
  ),
  (
    "a string across a line break, or with a quote in it",
    [
      "\"a\nb\"",
      "\"a\rb\"",
      "let s = \"a\nb\" in test false end",
      "test true end; \"a; test false end\n\"; test true end",
      "case 1 | \"a\nb\" => 1 end",
      {|"a\"b"|},
    ],
  ),
  (
    "a number as a label, by its spelling",
    [
      "(007 = 1)",
      "(1, 007 = 1)",
      "x . 007",
      "x . 1.00",
      "x . 1.",
      "x.007",
      "x . # c # 007",
      "x . (007)",
      "x . (1.)",
      "type t = (007 = Int) in 1",
      "type t = A . 007 in 1",
      "type t = + A(007 = Int) in 1",
      "let (007 = x) = 1 in x",
      "let A(007 = x) = 1 in x",
      "fun 007 = x -> x",
      "case 1 | 007 = x => x end",
      "f(007 = 1)",
    ],
  ),
];

/* These the editor reads as it reads any program, so Menhir must too. */
let agree = [
  (
    "A missing module binder",
    ["x : {module ? : Int}", "x : {module ¿ : Int}"],
  ),
  (
    "a string with a backslash, which is a character like any other",
    [{|"a\nb"|}, {|"a\"|}, {|"\\"|}, {|let s = "a\nb" in s ++ "\"|}],
  ),
  (
    "a number that is no label, or one spelled as it is printed",
    ["(7 = 1)", "x . 7", "x . 1.5", "1.00 + 1."],
  ),
  (
    "`...` after an ascription, and after an arrow",
    [
      "x : A ... B",
      "x : A -> B ... C",
      "type t = A -> B ... C in 1",
      "let x : A -> B ... C = 1 in x",
      "1 + x : A ... B",
    ],
  ),
  (
    "a body after `in` where nothing follows, or in parentheses",
    [
      "[1, let x = 1 in x]",
      "((let x = 1 in x), 2)",
      "{ let y = 1; (let x = 1 in 2) }",
      "{ let y = 1; (x : A) }",
    ],
  ),
  (
    "`Unknown` and `Internal` as variants",
    [
      "type t = Internal + String in 1",
      "type t = Unknown + B in 1",
      "type t = A + Internal in 1",
      "type t = + Internal + B in 1",
    ],
  ),
  (
    "tokens that need no gap",
    ["f(-1)", "x-1", "a::b", "f@<A>(x)", "[1,2]", "!x&&y", "a.b.c", "x: A"],
  ),
  (
    "a labeled entry in every sort, with every kind of label",
    [
      "(a=1, `a-b`=2, _=3, ?=4, 1=5)",
      "(a=1)",
      "(_=1)",
      "(?=1)",
      "(1=2)",
      "f(a=1)",
      "f(?=1, _=2)",
      "f(a=_)",
      "f(1, a=_)",
      "let x = a=1, 2 in x",
      "let (a=x, `a-b`=y, _=z, ?=w) = 1 in x",
      "let (1=x) = 1 in x",
      "fun a=x -> x",
      "fun _=x, ?=y -> x",
      "case 1 | a=x => x | _=x, y => x | A(?=x) => x end",
      "type t = (a=Int, `a-b`=Int, _=Int, ?=Int, 1=Int) in 1",
      "type t = [a=Int] in 1",
      "type t = + A(a=Int) + B(_=Int) in 1",
      "type t = A(?=Int) + B in 1",
      "x : (a=Int)",
      "fun x : (a=Int) -> x",
    ],
  ),
  (
    "a minus before a number in a pattern, which is part of the literal",
    [
      "fun -5 -> 1",
      "fun -5 : Int -> 1",
      "fun a= -5 -> 1",
      "let (a= -5, -1.5) = 1 in 2",
      "case 1 | -1 :: x => 1 | A(a= -2) => 2 end",
      "fun (-5)(x) -> 1",
    ],
  ),
  (
    "a projection, of every kind of label",
    [
      "x.a",
      "x.`a-b`",
      "x.A",
      "x.Int",
      "x.?",
      "x.1",
      "f(x).a",
      "x.a(y)",
      "x.^b",
      "x.()",
      "x.[]",
      "x.{}",
    ],
  ),
  (
    "a projection in a type, tighter than every other operator",
    [
      "type t = A.b in 1",
      "type t = A.b.c in 1",
      "type t = A.b -> C in 1",
      "type t = A -> B.c in 1",
      "type t = A ... B.c in 1",
      "type t = A + B.c in 1",
      "type t = A.b + C in 1",
      "type t = + A.b in 1",
      "type t = A.() in 1",
      "type t = A.{} in 1",
      "type t = + A + B.c + D in 1",
      "x : A.b",
      "x : A -> B.c",
    ],
  ),
];

/* The fast parser can give up. Check what the editor kept either way. */
let module_with_int_type = text => {
  let item =
    switch (read(Option.value_exn(editor_segment(text))).term) {
    | Asc(_, { term: Sig([item, ..._]), _ }) => item
    | _ => Alcotest.fail(text)
    };
  switch (item.term) {
  | SigModule({ term: Asc(name, { term: Atom(Int), _ }), _ }) => name.term
  | _ => Alcotest.fail(text)
  };
};

let tests = (
  "MenhirParser: reads as the editor or gives up",
  List.map(found, ~f=((name, texts)) =>
    Alcotest.test_case(name, `Slow, () =>
      List.iter(texts, ~f=text =>
        switch (verdict(text)) {
        | GivesUp
        | NotLanded
        | Agrees => ()
        | Disagrees(how) => Alcotest.fail(how ++ ": " ++ text)
        }
      )
    )
  )
  @ List.map(agree, ~f=((name, texts)) =>
      Alcotest.test_case(name, `Quick, () =>
        List.iter(texts, ~f=text =>
          switch (verdict(text)) {
          | Agrees => ()
          | GivesUp => Alcotest.fail("Menhir gives up: " ++ text)
          | NotLanded => Alcotest.fail("FastParse gives up: " ++ text)
          | Disagrees(how) => Alcotest.fail(how ++ ": " ++ text)
          }
        )
      )
    )
  @ [
    Alcotest.test_case(
      "Loading keeps the hole before an ambiguous tile", `Quick, () =>
      List.iter(
        ["¿(x)", "¿ ()", "^o^ ⧖ (x)", "`a-b` ⧖ t"],
        ~f=text => {
          let loaded = PersistentZipper.from_backup_text(~root=Exp, text);
          Alcotest.check(
            Alcotest.string,
            text,
            text,
            MarkerParse.to_text(loaded),
          );
        },
      )
    ),
    /* Menhir reads these, but FastParse can decline the changed spelling. */
    Alcotest.test_case("Leading zeros survive fallback", `Quick, () =>
      List.iter(["007", "let 007 = 1 in 2", "case 1 | 007 => 1 end"], ~f=text =>
        switch (verdict(text)) {
        | Agrees
        | NotLanded => ()
        | GivesUp => Alcotest.fail(text)
        | Disagrees(how) => Alcotest.fail(how ++ ": " ++ text)
        }
      )
    ),
    Alcotest.test_case(
      "A module keeps its type before a stray unit", `Quick, () =>
      List.iter(["x:{module M : Int ()}", "x:{module _ : Int ()}"], ~f=text =>
        ignore(module_with_int_type(text))
      )
    ),
    Alcotest.test_case(
      "An invalid module name keeps its annotation",
      `Quick,
      () => {
        let text = "x : { module $_$ : Int }";
        switch (module_with_int_type(text)) {
        | Invalid("$_$") => ()
        | _ => Alcotest.fail(text)
        };
      },
    ),
    /* Measure the acceptance rate on the full sample. */
    law(~fuel=2, ~speed_level=`Quick, ~count=10, ~min_read_percent=0, ()),
    law(~speed_level=`Slow, ~count=20000, ~min_read_percent=20, ()),
  ],
);
