open Haz3lcore;
open Language;
open MenhirParser;

/* The law of [Parser.to_segment]: parsing a text in pieces gives what typing
   it whole gives, up to ids. With pieces of one character or more, a short
   program is cut at every blank where it can be, and counterexamples shrink
   far. */

/* [to_zipper]'s segment, regrouted as [to_segment]'s pieces are together */
let typed_segment = (text, ~root) =>
  Haz3lcore.Parser.to_zipper(text, ~root)
  |> Option.map(~f=z =>
       Zipper.unselect_and_zip(~erase_buffer=true, z)
       |> Segment.regrout(Nib.Shape.(concave(), concave()))
     );

let reads_as_whole = (~min_segment_size=?, text, ~root) => {
  let in_pieces =
    Haz3lcore.Parser.to_segment(~min_segment_size?, text, ~root);
  let whole = typed_segment(text, ~root);
  let show =
    Option.value_map(~default="no parse", ~f=EditingPrelude.print_seg);
  Option.is_some(whole)
  && Option.equal(EditingPrelude.equal_segment, in_pieces, whole)
  || QCheck.Test.fail_reportf(
       "text:      %S\nin pieces: %S\nwhole:     %S",
       text,
       show(in_pieces),
       show(whole),
     );
};

let is_cut = (~min_segment_size=?, text, ~root) =>
  switch (Haz3lcore.Parser.to_pieces(~min_segment_size?, text, ~root)) {
  | Some(pieces) => List.count(pieces, ~f=p => !List.is_empty(p)) > 1
  | None => false
  };

/* A dynamic error hole is stripped before printing, but the parenthesizer,
   which strips it, does not go into modules, and the printer raises on one it
   finds there. So strip them here, everywhere. */
let rec strip_error_hole = (continue, e: Exp.t): Exp.t =>
  switch (e.term) {
  | DynamicErrorHole(inner, _) => strip_error_hole(continue, inner)
  /* Every other form is kept, with the stripping done inside it: also right
     for a form added later. */
  | _ => continue(e)
  };

let print_program = (~inline, e: AST.exp): string =>
  Conversion.Exp.of_menhir_ast(e)
  |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh())
  |> Exp.map_term(~f_exp=strip_error_hole)
  |> ExpToSegment.exp_to_segment(
       ~settings=ExpToSegment.Settings.editable(~inline),
     )
  |> Printer.of_segment(~holes="?", ~refractors=[]);

/* [size] is the generator's budget of list-like elements. Typing a program
   whole is quadratic, so it is kept small. */
let arb_program = AST.arb_exp_full(~size=5, ());

/* One program or, more often, two joined by an operator, as few programs on
   their own have a split point. Half the operators are [-], which is also a
   prefix operator. Printed on one line, or broken into lines, so that both
   spaces and newlines are cut at. */
let exp_text = (((first, rest), inline)) =>
  print_program(
    ~inline,
    switch (rest) {
    | None => first
    | Some((op, second)) => BinExp(first, op, second)
    },
  );
let arb_exp_text = {
  let op =
    QCheck.make(
      QCheck.Gen.(oneof([pure(AST.IntOp(Minus)), AST.gen_bin_op])),
    );
  QCheck.(
    pair(pair(arb_program, option(pair(op, arb_program))), bool)
    |> set_print(exp_text)
  );
};

/* A module body: the text between the braces of a module of these members. */
let member = ((kind, e, t)): AST.mod_item =>
  switch (kind) {
  | 0 => ModItemExp(e)
  | 1 => ModItemLet(VarPat("x"), e)
  | 2 => ModItemLet(AscPat(VarPat("x"), t), e)
  | 3 => ModItemType(VarTPat("T"), t)
  | _ => ModItemModule(VarMPat("M"), e)
  };

let body_text = ((members, inline)) =>
  print_program(~inline, Module(List.map(~f=member, members)))
  |> String.chop_prefix_exn(~prefix="{")
  |> String.chop_suffix_exn(~suffix="}");

let arb_body_text =
  QCheck.(
    pair(
      list_size(
        Gen.int_range(2, 3),
        triple(int_bound(4), arb_program, AST.arb_typ_full(~size=3, ())),
      ),
      bool,
    )
    |> set_print(body_text)
  );

/* The law over generated texts. It also fails if fewer than [min_cut_percent]
   of them are cut, as it would then say little about cuts. */
let law =
    (
      ~name,
      ~count,
      ~min_segment_size=?,
      ~min_cut_percent,
      ~root,
      arb,
      to_text,
    ) => {
  let (total, cut) = (ref(0), ref(0));
  let (name, speed, run) =
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Quick,
      QCheck.Test.make(
        ~name,
        ~count,
        arb,
        x => {
          let text = to_text(x);
          Int.incr(total);
          if (is_cut(~min_segment_size?, text, ~root)) {
            Int.incr(cut);
          };
          reads_as_whole(~min_segment_size?, text, ~root);
        },
      ),
    );
  Alcotest.test_case(
    name,
    speed,
    args => {
      total := 0;
      cut := 0;
      run(args);
      Printf.printf("%s: %d of %d texts were cut\n", name, cut^, total^);
      Alcotest.(check(bool))(
        "enough texts were cut",
        true,
        cut^ * 100 >= total^ * min_cut_percent,
      );
    },
  );
};

/* The program repeated with [;] between, until one [;] is past the default
   least length of a piece, which nearly always makes a cut there. */
let lengthen = program => {
  let rec grow = text =>
    String.length(text) > 100 ? text : grow(text ++ "; " ++ program);
  grow(program) ++ "; " ++ program;
};

/* Texts that no program prints as: strings and quoted labels left open at a
   line's end (the reader then closes them behind the caret), comments side by
   side, projectors, probes on unfinished operands, delimiters without the rest
   of their form, and both kinds of line ends. Each token is followed by a gap.
   The shrinker drops tokens. */
let tokens_text = ts => String.concat(List.map(~f=((t, g)) => t ++ g, ts));
let arb_tokens = {
  let tokens = [
    "a",
    "1",
    "x",
    "T",
    "+",
    "-",
    ";",
    ",",
    ":",
    "...",
    "^w^",
    "@<",
    ">",
    "rec",
    "of_alfa_exp",
    "?",
    "|",
    "(",
    ")",
    "[",
    "]",
    "{",
    "}",
    "let",
    "=",
    "=",
    ".",
    "in",
    "type",
    "fun",
    "->",
    "if",
    "case",
    "=>",
    "end",
    "\"",
    "\"s",
    "\"s\"",
    "`",
    "`l",
    "`l`",
    "#",
    "#c#",
    "#c##d#",
    "^^probe(",
    "^^probe(a +)",
    "^^probe(- a )",
    "^^fold(",
    "^^fold(a)",
    "^^fold(a)",
    "^^fold(a + 1)",
    "^^fold(T)",
    "^^fold()",
    "(a)",
  ];
  let gaps = [" ", " ", " ", " ", " ", "\n", "\n", "\r\n", "  ", ""];
  QCheck.(
    list_size(
      Gen.int_range(2, 14),
      pair(oneof_list(tokens), oneof_list(gaps)),
    )
    |> set_print(tokens_text)
  );
};

let same = (~min_segment_size=?, ~root=Sort.Exp, name, text) =>
  Alcotest.test_case(name, `Quick, () =>
    Alcotest.(check(bool))(
      name,
      true,
      reads_as_whole(~min_segment_size?, text, ~root),
    )
  );

let long = c => String.make(100, c);

let tests = (
  "Parser: pieces read as the whole",
  [
    same("an unclosed string", "\"" ++ long('a') ++ "\n + b"),
    same("an unclosed label", "`" ++ long('a') ++ "\n + b"),
    same(
      "an unclosed string, in a module body",
      ~root=Mod,
      "\"" ++ long('a') ++ "\n ; let y = 2",
    ),
    same("two comments side by side", "a + # " ++ long('c') ++ " ## d # b"),
    same(
      "a probe on an unfinished operand",
      "^^probe(" ++ long('a') ++ " +) ; 2",
    ),
    /* Whether an `=` has the operand before it as its label depends on what
       is before that operand */
    same("a label after a comma", ~min_segment_size=1, "a = 1 , b = 2 , c "),
    same("no label after an operator", ~min_segment_size=1, "1 + a = 2 , b "),
    same("no label after a minus sign", ~min_segment_size=1, "- a\n= "),
    same(
      "no label after a minus sign before a refractor on =",
      ~min_segment_size=1,
      "- a ^^probe( = ) ",
    ),
    same(
      "no label after a minus sign on a refractor before =",
      ~min_segment_size=1,
      "- ^^probe( a ) = 1 ",
    ),
    same("no label after an operand", ~min_segment_size=1, "a b = 1 "),
    same("a label after a dot", ~min_segment_size=1, "a . b = 1 + c . d "),
    Alcotest.test_case("a long sum of names is cut", `Quick, () =>
      Alcotest.(check(bool))(
        "cut",
        true,
        is_cut(~min_segment_size=1, "a + b + c ", ~root=Exp),
      )
    ),
    /* 2888: where a run of another sort goes on, or an unknown operator is in
       it. */
    same("rules", ~min_segment_size=1, "| a => 1 + b | c => d + e | f => g "),
    same(
      "rules in a case",
      ~min_segment_size=1,
      "1 + case a | a => 1 + b | c => d + e end + 2 ",
    ),
    same(
      "an unknown operator in a type",
      ~min_segment_size=1,
      "1 + a : ^w^ rec t -> t + 1 !!! 2 ; 3 ",
    ),
    same(
      "types that end at an operator",
      ~min_segment_size=1,
      "a : Int - 2 ; b : (A + B) + 1 : Int + 3 ",
    ),
    same(
      "derivations",
      ~min_segment_size=1,
      "a ; of_alfa_exp 1 : Int - 2 end + b ; of_alfa_typ 1 -> 1 end ; c ",
    ),
    same(
      "a derivation without its end",
      ~min_segment_size=1,
      "a ; of_alfa_exp 1 : Int - 2 ; let x = 1 in x ",
    ),
    same(
      "expressions in a module",
      ~root=Mod,
      ~min_segment_size=1,
      "1 : Int - 2 ; ^w^ @< (^_^) > ; let x = 1 ; fun (x, y) -> x ; type T = A + B ; 2 ",
    ),
    same("holes that owe a space", ~min_segment_size=1, "a b + + c ; ; d e "),
    same(
      "an unfinished form inside another that has its end",
      ~min_segment_size=1,
      "let (x in a + b ) ; c ",
    ),
    Alcotest.test_case(
      "cut after an unfinished form that has its end",
      `Quick,
      () => {
        let rest =
          String.concat(
            List.init(10, ~f=i => Printf.sprintf("let x%d = %d in ", i, i)),
          )
          ++ "x0";
        List.iter(
          ["let x in ", "if a else b ; ", "type T in ", ") ; "],
          ~f=first => {
            let text = first ++ rest;
            Alcotest.(check(bool))(first, true, is_cut(text, ~root=Exp));
            Alcotest.(check(bool))(
              first,
              true,
              reads_as_whole(text, ~root=Exp),
            );
          },
        );
      },
    ),
    law(
      ~name="any tokens, cut everywhere",
      ~count=150,
      ~min_segment_size=1,
      ~min_cut_percent=20,
      ~root=Exp,
      arb_tokens,
      tokens_text,
    ),
    /* A projector is an operand: the parentheses are its argument. */
    same(
      "a projector applied, in a derivation",
      ~root=Drv(Exp),
      ~min_segment_size=1,
      "a ^^fold(a) (b) (c) ",
    ),
    law(
      ~name="any tokens in a derivation, cut everywhere",
      ~count=100,
      ~min_segment_size=1,
      ~min_cut_percent=10,
      ~root=Drv(Exp),
      arb_tokens,
      tokens_text,
    ),
    law(
      ~name="any tokens in a module body, cut everywhere",
      ~count=100,
      ~min_segment_size=1,
      ~min_cut_percent=3,
      ~root=Mod,
      arb_tokens,
      tokens_text,
    ),
    law(
      ~name="Exp programs, cut everywhere",
      ~count=20,
      ~min_segment_size=1,
      ~min_cut_percent=40,
      ~root=Exp,
      arb_exp_text,
      exp_text,
    ),
    law(
      ~name="module bodies, cut everywhere",
      ~count=20,
      ~min_segment_size=1,
      ~min_cut_percent=90,
      ~root=Mod,
      arb_body_text,
      body_text,
    ),
    law(
      ~name="long texts, default pieces",
      ~count=5,
      ~min_cut_percent=60,
      ~root=Exp,
      arb_exp_text,
      x =>
      lengthen(exp_text(x))
    ),
  ],
);
