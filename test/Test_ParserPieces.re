open Haz3lcore;
open Language;
open MenhirParser;

/* The law of [Parser.to_segment]: parsing a text in pieces gives what typing
   it whole gives, up to ids. With pieces of one character or more, a short
   program is cut at every blank where it can be, and counterexamples shrink
   far. */

let typed_zipper = Test_TypingOrder.typed_zipper;

/* Compare the entire saved zipper, including the side of the caret, spaces
   owed by holes, and sharing between shards and refractors. Number the fresh
   ids by first occurrence. The generated text has no UUID literals. */
let canonical = z => {
  let ids = Hashtbl.create((module String));
  let rec go = (s: Sexp.t): Sexp.t =>
    switch (s) {
    | Atom(a) when String.length(a) == 36 && Option.is_some(Id.of_string(a)) =>
      Atom(
        Hashtbl.find_or_add(ids, a, ~default=() =>
          Int.to_string(Hashtbl.length(ids))
        ),
      )
    | Atom(_) => s
    | List(xs) => List(List.map(xs, ~f=go))
    };
  go(Zipper.sexp_of_t(z));
};

let same_zipper = (~zipper_init=?, text, ~root, typed) =>
  switch (typed, Haz3lcore.Parser.to_zipper(~zipper_init?, text, ~root)) {
  | (Some(typed), Some(read)) =>
    let typed = canonical(typed);
    let read = canonical(read);
    Sexp.equal(typed, read)
    || QCheck.Test.fail_reportf(
         "text: %S\ntyped: %s\nread: %s",
         text,
         Sexp.to_string_hum(typed),
         Sexp.to_string_hum(read),
       );
  | _ => QCheck.Test.fail_reportf("could not type %S", text)
  };

/* Many short definitions put many cuts in one program without requiring
   a deep tree. Change tokens anywhere in the chain, including across a
   newline. Shrink by dropping lines.
   Either type a whole program or insert the same generated code in an
   existing child. Include a parent whose missing '=' can absorb a key. */
let lines_text = (~mistyped, (lines, seed)) => {
  let joined = (sep, f) => String.concat(~sep, List.map(lines, ~f));
  let lets = joined("", e => "let x = " ++ e ++ " in\n") ++ "x";
  let members = joined(";\n", e => "let x = " ++ e);
  let (context, source) =
    switch (seed mod 10) {
    | 0 => (None, lets)
    | 1 => (None, "module M = {\n" ++ members ++ "\n} in M.x")
    | 2 => (None, "let f = fun x -> (\n" ++ lets ++ ") in f(1)")
    | 3 => (None, "case x\n" ++ joined("\n", e => "| 1 => " ++ e) ++ "\nend")
    | 4 => (None, "[\n" ++ joined(",\n", e => "(" ++ e ++ ")") ++ "]")
    | 5 => (None, "module M = {\n" ++ members ++ ";\nlet y = (\n" ++ lets)
    | 6 => (None, "let x = [\n" ++ joined(",\n", Fn.id) ++ "\nin x")
    | 7 => (Some(("( )", 1)), lets)
    | 8 => (Some(("module M = { } in M.x", 2)), members)
    | _ => (Some(("let x in 1", 1)), " x, y = " ++ lets)
    };
  let text =
    mistyped ? Mistyped.change(seed, _ => source) |> Mistyped.text_of : source;
  (context, text);
};

let in_child = ((source, depth)) => {
  let rec enter = (z: Zipper.t) =>
    List.length(z.relatives.ancestors) == depth
      ? z : enter(Option.value_exn(Zipper.move(Right, z)));
  typed_zipper(source, ~root=Exp)
  |> Option.value_exn
  |> Zipper.caret_to_start
  |> enter;
};

let lines = (~mistyped, ~max_lines) => {
  let expression =
    QCheck.Gen.map(
      Test_TypingOrder.text_of,
      Test_TypingOrder.gen_tree(E, 1),
    );
  let program =
    QCheck.list_size(
      QCheck.Gen.int_range(4, max_lines),
      QCheck.make(expression),
    );
  QCheck.(
    pair(program, int_bound(100000))
    |> set_print(case => {
         let (context, text) = lines_text(~mistyped, case);
         Printf.sprintf(
           "%S in %S",
           text,
           Option.value_map(context, ~default="", ~f=fst),
         );
       })
  );
};

let zipper_law = (~mistyped, name) =>
  QuickAndSlow.law(
    ~quick=1,
    ~count=50,
    ~slow_cases=lines(~mistyped, ~max_lines=20),
    name,
    lines(~mistyped, ~max_lines=5),
    case => {
      let (context, text) = lines_text(~mistyped, case);
      let zipper_init = Option.map(context, ~f=in_child);
      let typed = typed_zipper(~zipper_init?, text, ~root=Exp);
      same_zipper(~zipper_init?, text, ~root=Exp, typed);
    },
  );

let reads_as_whole = (~min_segment_size=?, text, ~root) => {
  let in_pieces =
    Haz3lcore.Parser.to_segment(~min_segment_size?, text, ~root);
  let typed = typed_zipper(text, ~root);
  let whole =
    Option.map(typed, ~f=z =>
      Zipper.unselect_and_zip(~erase_buffer=true, z)
      |> Segment.regrout(Nib.Shape.(concave(), concave()))
    );
  let show =
    Option.value_map(~default="no parse", ~f=EditingPrelude.print_seg);
  same_zipper(text, ~root, typed)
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
          AST.arb_typ_full(~size=3, ~fuel?, ()),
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

let tokens_text = ts => String.concat(List.map(~f=((t, g)) => t ++ g, ts));

let openers =
  Haz3lcore.Form.Expansion.sorted_expansions
  |> List.filter_map(
       ~f=
         fun
         | (t, _, [_, _, ..._], Util.Direction.Left) => Some(t)
         | _ => None,
     )
  |> List.dedup_and_sort(~compare=String.compare);

/* Leave the child open, including when one inner pair has closed. */
let descent =
  QCheck.Gen.(
    map2(
      (intro, body) => intro ++ "(" ++ body,
      oneof_weighted([
        (3, return("")),
        (1, return("let x = ")),
        (1, map(t => t ++ " ", oneof_list(openers))),
      ]),
      oneof_list(["+", "1,", ";", "word", "1", "(1, 2),"]),
    )
  );

/* Texts that no program prints as: strings and quoted labels left open at a
   line's end (the reader then closes them behind the caret), comments side by
   side, projectors, probes on unfinished operands, delimiters without the rest
   of their form, and both kinds of line ends. Each token is followed by a gap.
   The shrinker drops tokens. [often] are more likely than the others. */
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
  let any =
    QCheck.(
      list_size(
        Gen.int_range(2, 14),
        pair(oneof_list(often @ tokens), oneof_list(gaps)),
      )
    );
  /* Two neighboring operators in an open form can start different sorts.
     Put a top-level cut before them so [that_are_cut] keeps such cases. */
  let operators =
    QCheck.Gen.(
      map3(
        (op, next, gap) =>
          [
            ("1", " "),
            (";", " "),
            ("let", " "),
            ("a", " "),
            ("=", " "),
            (op, " "),
            (next, gap),
            ("T", gap),
            ("T", " "),
            (")", " "),
          ],
        oneof_list([".", ":", "+"]),
        oneof_list([".", ":", ","]),
        oneof_list(gaps),
      )
    );
  /* Give a later operator a chance to change a probe's argument,
     with a possible cut between the two. */
  let probed =
    QCheck.Gen.(
      map3(
        (arg, sep, rest) =>
          [("^^probe(" ++ arg ++ ")", " "), (sep, " "), ...rest],
        oneof_list(["a + b", "a +", "f(x)", "let x in a", "a, b"]),
        oneof_list([";", ";", "*", "+", ","]),
        QCheck.gen(any),
      )
    );
  /* Keep descending after each blank. The ordinary token draw
     almost never repeats a split inside a new, unfinished child.
     Start with an outer cut for [that_are_cut] too. */
  let nested =
    QCheck.Gen.(
      map3(
        (n, opener, gap) =>
          [("1;", " ")]
          @ List.init(n, ~f=_ => (opener, gap))
          @ [("x", "")],
        int_range(3, 6),
        descent,
        oneof_list(gaps),
      )
    );
  QCheck.(
    any
    |> set_gen(
         Gen.oneof_weighted([
           (8, gen(any)),
           (1, operators),
           (2, nested),
           (2, probed),
         ]),
       )
    |> set_print(tokens_text)
  );
};

let arb_tokens = arb_tokens_with(~often=[]);

module Recovery = Haz3lcore.Parser;

let fits = text =>
  Float.(Recovery.recovery_cost(text, ~root=Exp) <= Recovery.recovery_limit);

let repeat = (n, s) => String.concat(List.init(n, ~f=_ => s));

/* A blank inside a new child leaves the prefix in place.
   Refusal must precede even the first insertion. */
let descent_law =
  QuickAndSlow.law(
    ~quick=5,
    ~count=100,
    "reject long descents before typing",
    QCheck.make(~print=Fn.id, descent),
    chunk => {
      let step = chunk ++ " ";
      let text = repeat(2997 / String.length(step), step);
      let observe = _ =>
        QCheck.Test.fail_reportf("started typing repetitions of %S", step);
      switch (Recovery.recover(~observe, text, ~root=Exp)) {
      | Error(Budget_exceeded) => true
      | Error(Typing_failed)
      | Ok(_) => false
      };
    },
  );

/* Look at the actual zipper before each insertion, even on a retry.
   Count its sibling and missing-shard visits independently of the
   text scan. A new cut cannot hide an expensive retained prefix. */
let budget_law = {
  let accepted = QuickAndSlow.aim(~minimum=60, "typed");
  QuickAndSlow.law(
    ~quick=12,
    ~count=200,
    ~aims=[accepted],
    "the recovery estimate covers visits to the retained pieces",
    arb_tokens,
    tokens => {
      let text = tokens_text(tokens);
      let visits = ref(0);
      let before = Segment.tiles_remolded^ + Segment.pieces_searched^;
      let observe = (z: Zipper.t) => {
        let (l, r) = z.relatives.siblings;
        visits :=
          visits^
          + 1
          + List.length(z.refractors.manuals)
          + List.length(l)
          + List.length(r)
          + List.length(Siblings.local_missing_shards((l, r)));
      };
      switch (Recovery.recover(~observe, text, ~root=Exp)) {
      | Error(Typing_failed) =>
        QCheck.Test.fail_reportf("typing failed: %S", text)
      | Error(Budget_exceeded) => visits^ == 0
      | Ok(_) =>
        QuickAndSlow.reach(accepted);
        let work =
          visits^ + Segment.tiles_remolded^ + Segment.pieces_searched^ - before;
        Float.(of_int(work) <= Recovery.recovery_cost(text, ~root=Exp));
      };
    },
  );
};

let recovery_corpus = () => {
  let check = (path, s) => {
    let check = text =>
      if (String.length(text)
          > CompositionGo.Local.PerformUtils.max_chunk_chars
          || !fits(text)) {
        Alcotest.failf(
          "%s (%d bytes) costs %.0f",
          path,
          String.length(text),
          Recovery.recovery_cost(text, ~root=Exp),
        );
      };
    check(s);
    let cs = Token.to_list(s);
    check(Token.of_list(List.take(cs, List.length(cs) * 3 / 4)));
  };
  let files =
    ["hazel-programs", "../hazel-programs"]
    |> List.concat_map(~f=ParsedCorpus.find_hz);
  Alcotest.(check(bool))("found programs", false, List.is_empty(files));
  List.iter(files, ~f=path => check(path, In_channel.read_all(path)));
  let lessons = Web.TutorialText.all();
  Alcotest.(check(bool))("found lessons", false, List.is_empty(lessons));
  List.iter(
    lessons,
    ~f=(lesson: Web.Tutorial.spec) => {
      let editor = z => check(lesson.title, MarkerParse.to_text(z));
      editor(lesson.your_impl);
      editor(lesson.hidden_tests.tests);
      Option.iter(lesson.solution, ~f=editor);
    },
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
    same(
      "a later probe can reach across multiplication",
      ~min_segment_size=1,
      "^^probe(1*2) * : ^^probe(+) => | ",
    ),
    Alcotest.test_case(
      "a semicolon after a settled probe permits a cut",
      `Quick,
      () => {
        let text = "^^probe(1+2); let x = 1 in x";
        Alcotest.(check(bool))(
          "cut",
          true,
          is_cut(~min_segment_size=1, text, ~root=Exp),
        );
        Alcotest.(check(bool))(
          "whole",
          true,
          reads_as_whole(~min_segment_size=1, text, ~root=Exp),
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
    /* Inside a form with no separator of its own sort, a cut is made only after
       the same operator again: another one starts another run. */
    same("another operator inside a `use`", "use. | a => 1"),
    /* Both '.' and ':' are operators here, but the colon starts a type,
       where the dot would expect a label. */
    same(
      "a type after a dot and a colon",
      ~min_segment_size=1,
      "let a = . :\nT\nT ) ",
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
  @ [
    Alcotest.test_case(
      "the missing = of a parent let takes in the cut pattern",
      `Quick,
      () => {
        let zipper_init = in_child(("let x in 1", 1));
        let text = " x, y = 0";
        let typed = typed_zipper(~zipper_init, text, ~root=Exp);
        Alcotest.(check(bool))(
          "same zipper",
          true,
          same_zipper(~zipper_init, text, ~root=Exp, typed),
        );
      },
    ),
    Alcotest.test_case(
      "a cut before entering an existing parenthesis",
      `Quick,
      () => {
        let zipper_init =
          typed_zipper(")", ~root=Exp)
          |> Option.value_exn
          |> Zipper.caret_to_start;
        let text = "let change=-5 in\nlet x = 1 in\n(x";
        let typed = typed_zipper(~zipper_init, text, ~root=Exp);
        Alcotest.(check(bool))(
          "inside",
          true,
          !List.is_empty(Option.value_exn(typed).relatives.ancestors),
        );
        Alcotest.(check(bool))(
          "same zipper",
          true,
          same_zipper(~zipper_init, text, ~root=Exp, typed),
        );
      },
    ),
    Alcotest.test_case(
      "keep 1,000-line edits within the recovery budget",
      `Quick,
      () => {
        let lines = (n, f) => String.concat(List.init(n, ~f));
        let body = lines(998, i => Printf.sprintf("let y%d = x in\n", i));
        let chain = lines(999, i => Printf.sprintf("let x%d = 0 in\n", i));
        let pieces = [
          chain ++ "0",
          "let f = fun x -> (\n" ++ body ++ "x",
          "let f = fun x -> (\nlet x0 = 0 in\n"
          ++ lines(999, i =>
               Printf.sprintf("let x%d = x%d + %d in\n", i + 1, i, 1001 + i)
             )
          ++ "x999",
          "case x\n"
          ++ lines(1000, i => Printf.sprintf("| %d => 1\n", i))
          ++ "end",
          "[\n" ++ lines(1000, i => Printf.sprintf("(%d, 1),\n", i)) ++ "]",
        ];
        List.iter(pieces, ~f=s =>
          Alcotest.(check(bool))(
            "accepted",
            true,
            String.length(s)
            <= CompositionGo.Local.PerformUtils.max_chunk_chars
            && fits(s),
          )
        );
      },
    ),
    Alcotest.test_case(
      "admit programs and lessons, even without the last quarter",
      `Slow,
      recovery_corpus,
    ),
    Alcotest.test_case(
      "decide the whole recovery budget before typing",
      `Quick,
      () => {
        let refused = text => {
          let observe = _ => Alcotest.fail("started typing");
          switch (Recovery.recover(~observe, text, ~root=Exp)) {
          | Error(Budget_exceeded) => ()
          | _ => Alcotest.fail("expected a budget error")
          };
        };
        List.iter(["(+ ", "let x = (", "^^probe(a + b) + ", "1+"], ~f=s =>
          refused(repeat(2997 / String.length(s), s))
        );
        refused(repeat(760, "(1, "));
        refused(repeat(1000, "(") ++ repeat(1000, " "));
        refused(repeat(1500, ")"));
        refused(repeat(27, "^^probe(1+1+1+1+1); "));
        refused("module " ++ repeat(850, "1+"));
        let cost = text => Recovery.recovery_cost(text, ~root=Exp);
        Alcotest.(check(float(0.)))(
          "one quoted batch",
          cost({|"a"|}),
          cost({|"a b c d e"|}),
        );
        Alcotest.(check(bool))(
          "closing quote counted",
          true,
          Float.(cost({|"a|}) < cost({|"a"|})),
        );
        Alcotest.(check(bool))(
          "one piece fits",
          true,
          fits(repeat(500, "1+")),
        );
        refused(repeat(2, repeat(500, "1+") ++ "1; "));
      },
    ),
  ]
  @ descent_law
  @ budget_law
  @ zipper_law(~mistyped=false, "definitions, as typed key by key")
  @ zipper_law(~mistyped=true, "mistyped definitions, as typed key by key")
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
      arb_body_text(~fuel=1, ()),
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
