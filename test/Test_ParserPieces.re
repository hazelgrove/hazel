open Haz3lcore;
open Language;
open MenhirParser;

/* The law of [Parser.to_segment]: parsing a text in pieces gives what typing
   it whole gives, including spaces owed by holes. We ignore ids and the
   position of a hole among spaces. With pieces of one character or more, a short
   program is cut at every blank where it can be, and counterexamples shrink
   far. */

/* [to_zipper]'s segment, regrouted as [to_segment]'s pieces are together */
let typed_segment = (text, ~root) =>
  Haz3lcore.Parser.to_zipper(text, ~root)
  |> Option.map(~f=z =>
       Zipper.unselect_and_zip(~erase_buffer=true, z)
       |> Segment.regrout(Nib.Shape.(concave(), concave()))
     );

let same_pieces = (text, in_pieces, whole) => {
  let normalize = Option.map(~f=EditingPrelude.holes_first);
  let (in_pieces, whole) = (normalize(in_pieces), normalize(whole));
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

/* Reading in pieces preserves the code, including all blanks. */
let reads_as_whole = (~min_segment_size=?, text, ~root) =>
  same_pieces(
    text,
    Haz3lcore.Parser.to_segment(~min_segment_size?, text, ~root),
    typed_segment(text, ~root),
  );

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
let arb_program = AST.arb_exp_full(~size=5);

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
let arb_exp_text = (~fuel=?, ()) => {
  let arb_program = arb_program(~fuel?, ());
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

let arb_body_text = (~fuel=?, ()) =>
  QCheck.(
    pair(
      list_size(
        Gen.int_range(2, 3),
        triple(
          int_bound(4),
          arb_program(~fuel?, ()),
          AST.arb_typ_full(~size=3, ()),
        ),
      ),
      bool,
    )
    |> set_print(body_text)
  );

/* The law over texts that are cut: any other is read in one piece, which says
   nothing. So each case is drawn again until it is cut, which takes three draws
   or so, and fails if it never is. From 500 draws up also check how often
   a raw draw is cut. On shorter runs that share varies too much by seed.
   Typing a text whole is quadratic, and a few
   long ones take nearly all of the time: the quick tests try [quick] of
   [cases], and the full ones [count] of [slow_cases], if these are longer. */
let law =
    (
      ~name,
      ~min_cut_percent,
      ~quick,
      ~count,
      ~slow_cases=?,
      ~min_segment_size=?,
      ~root,
      cases,
      to_text,
    ) => {
  let (total, cut) = (ref(0), ref(0));
  let that_are_cut = cases => {
    let rec draw = (tries, rand) => {
      Int.incr(total);
      let case = QCheck.gen(cases, rand);
      if (is_cut(~min_segment_size?, to_text(case), ~root)) {
        Int.incr(cut);
        case;
      } else if (tries > 1) {
        draw(tries - 1, rand);
      } else {
        failwith("none of 200 texts was cut");
      };
    };
    QCheck.set_gen(draw(200), cases);
  };
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~slow_cases=?Option.map(slow_cases, ~f=that_are_cut),
    name,
    that_are_cut(cases),
    case =>
    reads_as_whole(~min_segment_size?, to_text(case), ~root)
  )
  |> List.map(~f=((name, speed, run)) =>
       Alcotest.test_case(
         name,
         speed,
         args => {
           total := 0;
           cut := 0;
           run(args);
           Printf.printf("%s: %d of %d texts were cut\n", name, cut^, total^);
           if (total^ >= 500) {
             Alcotest.(check(bool))(
               "enough texts were cut",
               true,
               cut^ * 100 >= total^ * min_cut_percent,
             );
           } else {
             Alcotest.(check(bool))(
               "at least one text was cut",
               true,
               cut^ > 0,
             );
           };
         },
       )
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
   The shrinker drops tokens. [often] are more likely than the others. */
let tokens_text = ts => String.concat(List.map(~f=((t, g)) => t ++ g, ts));
let arb_tokens_with = (~often) => {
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
      pair(oneof_list(often @ tokens), oneof_list(gaps)),
    )
    |> set_print(tokens_text)
  );
};

let arb_tokens = arb_tokens_with(~often=[]);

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
    same(
      "a probe after a tuple comma",
      ~min_segment_size=1,
      "1, ^^probe(2, 3) ",
    ),
    same(
      "a probe after a long sum",
      String.concat(List.init(26, ~f=_ => "1 + ")) ++ "1, ^^probe(2, 3) in 4",
    ),
    Alcotest.test_case(
      "an operator under a probe permits later cuts",
      `Slow,
      () => {
        let text =
          "^^probe(x + 1); "
          ++ String.concat(
               List.init(300, ~f=i => "x" ++ Int.to_string(i) ++ " + 1; "),
             );
        Alcotest.(check(bool))(
          "several pieces",
          true,
          is_cut(text, ~root=Exp),
        );
      },
    ),
    same(
      "a probe on a sum before multiplication",
      ~min_segment_size=1,
      "^^probe(a +) ^^fold() * ",
    ),
    same(
      "a probe in a derivation before an arrow",
      ~root=Drv(Exp),
      ~min_segment_size=1,
      "^^probe(a +) ^^fold() -> ",
    ),
    Alcotest.test_case(
      "a long program with probes is cut",
      `Quick,
      () => {
        let text =
          String.concat(List.init(20, ~f=_ => "let x = ^^probe(a + b) in "))
          ++ "x";
        let pieces =
          Option.value_exn(Haz3lcore.Parser.to_pieces(text, ~root=Exp));
        let count = List.count(pieces, ~f=p => !List.is_empty(p));
        Printf.printf("pieces with probes: %d\n", count);
        Alcotest.(check(bool))("several pieces", true, count > 1);
      },
    ),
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
      "1 + a : ^w^ rec t -> t + 1 === 2 ; 3 ",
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
    Alcotest.test_case(
      "a cut preserves the space inserted inside ab",
      `Quick,
      () => {
        let text = "a b ; c ";
        let z =
          Test_Editing.parse_zipper("a¦b ; c ")
          |> Test_Editing.perform(_, [Insert(" "), Move(Line(Right))]);
        let (prefix, rest) =
          Option.value_exn(Haz3lcore.Parser.split_settled(~root=Exp, z));
        Alcotest.(check(bool))(
          "a b",
          true,
          same_pieces(
            text,
            Some(prefix @ Zipper.zip(rest)),
            typed_segment(text, ~root=Exp),
          ),
        );
      },
    ),
    same("holes among spaces", ~min_segment_size=1, "a b + + c ; ; d e "),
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
            List.init(3, ~f=i => Printf.sprintf("let x%d = %d in ", i, i)),
          )
          ++ "x0";
        List.iter(
          ["let x in ", "if a else b ; ", "type T in ", ") ; "],
          ~f=first => {
            let text = first ++ rest;
            Alcotest.(check(bool))(
              first,
              true,
              is_cut(~min_segment_size=1, text, ~root=Exp),
            );
            Alcotest.(check(bool))(
              first,
              true,
              reads_as_whole(~min_segment_size=1, text, ~root=Exp),
            );
          },
        );
      },
    ),
  ]
  @ law(
      ~name="any tokens, cut everywhere",
      ~min_cut_percent=20,
      ~quick=4,
      ~count=150,
      ~min_segment_size=1,
      ~root=Exp,
      arb_tokens,
      tokens_text,
    )
  @ [
    /* A projector is an operand: the parentheses are its argument. */
    same(
      "a projector applied, in a derivation",
      ~root=Drv(Exp),
      ~min_segment_size=1,
      "a ^^fold(a) (b) (c) ",
    ),
  ]
  @ law(
      ~name="any tokens in a derivation, cut everywhere",
      ~min_cut_percent=10,
      ~quick=4,
      ~count=100,
      ~min_segment_size=1,
      ~root=Drv(Exp),
      arb_tokens,
      tokens_text,
    )
  @ law(
      ~name="any tokens in a module body, cut everywhere",
      ~min_cut_percent=5,
      ~quick=4,
      ~count=100,
      ~min_segment_size=1,
      ~root=Mod,
      /* It is cut only after a member, that is at a [;]. */
      arb_tokens_with(~often=[";", ";", ";", ";", ";", ";"]),
      tokens_text,
    )
  @ law(
      ~name="Exp programs, cut everywhere",
      ~min_cut_percent=40,
      ~quick=3,
      ~count=20,
      ~slow_cases=arb_exp_text(),
      ~min_segment_size=1,
      ~root=Exp,
      arb_exp_text(~fuel=2, ()),
      exp_text,
    )
  @ law(
      ~name="module bodies, cut everywhere",
      ~min_cut_percent=90,
      ~quick=1,
      ~count=20,
      ~slow_cases=arb_body_text(),
      ~min_segment_size=1,
      ~root=Mod,
      arb_body_text(~fuel=2, ()),
      body_text,
    )
  @ law(
      ~name="long texts, default pieces",
      ~min_cut_percent=60,
      ~quick=1,
      ~count=5,
      ~slow_cases=arb_exp_text(),
      ~root=Exp,
      arb_exp_text(~fuel=2, ()),
      x =>
      lengthen(exp_text(x))
    ),
);
