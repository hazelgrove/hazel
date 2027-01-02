open Haz3lcore;
open Language;
open MenhirParser;

let typed_zipper = (~loading=false, ~was=?, ~zipper_init=?, text, ~root) =>
  TypingWork.from_scratch(() =>
    Test_TypingOrder.typed_zipper(~loading, ~was?, ~zipper_init?, text, ~root)
  );

/* Parser reads a text with its finished pieces put aside. What it promises, each
   a definition below under its own name:

   - reads_as_typed: the editor is as if each key had been typed;
   - joins_to_the_whole: the pieces of a paste, joined, are the program typed;
   - each_line_costs_the_same: the work grows with the length of the text;
   - recovers_as_a_file, stops_at_the_first_step_past_the_limit and
     looks_at_the_limit_after_each_key: the assistant's reader does the same,
     up to its limit.

   The judge is [typed_zipper], which types key by key and settles the whole
   program after each one. It shares lexical keys, Settle and Segment.rescan
   with the reader. A whole comment is one key. Pasting its opener separately
   could first absorb the code at the right, including its probes and holes,
   so that is a different edit. Test_TypingOrder checks character entry. */

/* Compare the entire saved zipper, including the side of the caret, spaces
   owed by holes, and sharing between shards and refractors. Number the fresh
   ids by first occurrence. For two readings of an edit, count the old
   ones first so changing the owner of any old id fails the comparison.
   The generated text has no UUID literals. */
let canonical = (~before=?, z) => {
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
  Option.iter(before, ~f=z => ignore(go(Zipper.sexp_of_t(z))));
  go(Zipper.sexp_of_t(z));
};

let same_state = (typed, read) =>
  Option.equal(
    Sexp.equal,
    Option.map(typed, ~f=z => canonical(z)),
    Option.map(read, ~f=z => canonical(z)),
  );

/* Reading a text at any place of a program gives the editor state that typing
   each of its keys there gives: the code, its holes and the spaces that they
   owe, the caret, and what is probed. */
let reads_as_typed =
    (~loading=false, ~was=?, ~zipper_init=Zipper.init(), ~root, text) => {
  let typed = typed_zipper(~loading, ~was?, ~zipper_init, text, ~root);
  /* Who asks for the text to be read in a program settles the edit then. */
  let read =
    Haz3lcore.Parser.to_zipper(~loading, ~was?, ~zipper_init, text, ~root)
    |> Option.map(~f=z =>
         Option.value_map(was, ~default=z, ~f=was =>
           Settle.go(~was, z, ~root)
         )
       );
  let show =
    Option.value_map(~default="nothing", ~f=z =>
      Sexp.to_string_hum(canonical(z))
    );
  Option.is_some(typed)
  && same_state(typed, read)
  || QCheck.Test.fail_reportf(
       "reads_as_typed fails for %S\ntyped: %s\nread: %s",
       text,
       show(typed),
       show(read),
     );
};

/* The code as a file or a paste has it: regrouted as a whole. */
let as_pasted = (z: Zipper.t) =>
  Zipper.unselect_and_zip(~erase_buffer=true, z)
  |> Zipper.regrout_segment(z.refractors);

/* The pieces that a pasted text is read in, joined, are the program that typing
   it gives. */
let joins_to_the_whole = (~min_segment_size=?, ~root, text) => {
  let typed = Option.map(typed_zipper(text, ~root), ~f=as_pasted);
  let joined = Haz3lcore.Parser.to_segment(~min_segment_size?, text, ~root);
  let show =
    Option.value_map(~default="nothing", ~f=EditingPrelude.print_seg);
  Option.is_some(typed)
  && same_state(
       Option.map(typed, ~f=Zipper.unzip),
       Option.map(joined, ~f=Zipper.unzip),
     )
  || QCheck.Test.fail_reportf(
       "joins_to_the_whole fails for %S\ntyped: %S\njoined: %S",
       text,
       show(typed),
       show(joined),
     );
};

let reads_as_whole = (~min_segment_size=?, text, ~root) =>
  reads_as_typed(text, ~root)
  && joins_to_the_whole(~min_segment_size?, text, ~root);

/* Where many lines may stand: the text, the root it is read at, and the program
   and depth of the existing child that it is read into, if any. */
type reading = {
  text: string,
  root: Sort.t,
  child_of: option((string, int)),
};

/* The surroundings, finished or not, each with one line for each of these
   expressions. */
let surroundings: list(list(string) => reading) = {
  let joined = (sep, f, lines) => String.concat(~sep, List.map(lines, ~f));
  let bindings = joined("", e => "let x = " ++ e ++ " in\n");
  let lets = lines => bindings(lines) ++ "x";
  let members = joined(";\n", e => "let x = " ++ e);
  let calls = joined("", e => "f(" ++ e ++ ");\n");
  let read = (~root=Sort.Exp, ~child_of=?, text, lines) => {
    text: text(lines),
    root,
    child_of,
  };
  let after = (opening, body) => read(lines => opening ++ body(lines));
  [
    read(lets),
    read(lines => "module M = {\n" ++ members(lines) ++ "\n} in M.x"),
    read(lines => "let f = fun x -> (\n" ++ lets(lines) ++ ") in f(1)"),
    read(lines =>
      "case x\n" ++ joined("\n", e => "| 1 => " ++ e, lines) ++ "\nend"
    ),
    read(lines => "[\n" ++ joined(",\n", e => "(" ++ e ++ ")", lines) ++ "]"),
    read(lines =>
      "module M = {\n" ++ members(lines) ++ ";\nlet y = (\n" ++ lets(lines)
    ),
    read(lines => "let x = [\n" ++ joined(",\n", Fn.id, lines) ++ "\nin x"),
    /* Expressions in a rule or in a member's definition */
    after("case x\n| 1 =>\n", lets),
    after("case x\n| 1 => 2\n| 2 =>\n", calls),
    after("module M = {\nlet y =\n", lets),
    read(~root=Mod, lines => "let y = 1;\nlet z =\n" ++ lets(lines)),
    /* Expressions where a type or a pattern belongs */
    after("let x : (\n", lets),
    after("let x : Int\n", calls),
    after("type t =\n", lets),
    after("use\n", lets),
    after("fun (x ->\n", lets),
    /* An unfinished form in one that has its end */
    after("let (x in\n", lets),
    after("{\n", lets),
    /* Into an existing child, also of a form whose missing `=` can take in a
       key */
    read(~child_of=("( )", 1), lets),
    read(~child_of=("module M = { } in M.x", 2), members),
    read(~child_of=("let x in 1", 1), lines => " x, y = " ++ lets(lines)),
  ]
  @ List.map(EditorWork.open_forms, ~f=((_, opening)) =>
      after(opening, bindings)
    );
};

let show_reading = ({ text, root, child_of }) =>
  Printf.sprintf(
    "%S, read as %s%s",
    text,
    Sort.show(root),
    Option.value_map(child_of, ~default="", ~f=((program, _)) =>
      Printf.sprintf(" in %S", program)
    ),
  );

let in_child = ((source, depth)) => {
  let rec enter = (z: Zipper.t) =>
    List.length(z.relatives.ancestors) == depth
      ? z : enter(Option.value_exn(Zipper.move(Right, z)));
  typed_zipper(source, ~root=Exp)
  |> Option.value_exn
  |> Zipper.caret_to_start
  |> enter;
};

let gen_expression =
  QCheck.Gen.(
    map(
      Test_TypingOrder.text_of,
      oneof([
        Test_TypingOrder.gen_tree(E, 0),
        Test_TypingOrder.gen_tree(E, 1),
      ]),
    )
  );

let gen_line =
  QCheck.Gen.(
    oneof_weighted([
      (3, gen_expression),
      (1, map(line => "^^probe(" ++ line ++ ")", gen_expression)),
    ])
  );

/* Many short lines put many cuts in one program without a deep tree. Half of the
   texts have a token changed anywhere, also across a line's end. Shrinks by
   dropping lines. */
let mistyped_lines = ((lines, surrounding, typo)) => {
  let reading = surrounding(lines);
  switch (typo) {
  | None => reading
  | Some(seed) => {
      ...reading,
      text: Mistyped.change(seed, _ => reading.text) |> Mistyped.text_of,
    }
  };
};

let arb_lines = (~max_lines) =>
  QCheck.(
    triple(
      list_size(Gen.int_range(4, max_lines), make(gen_line)),
      oneof_list(surroundings),
      option(~ratio=0.5, int_bound(100000)),
    )
    |> set_print(case => show_reading(mistyped_lines(case)))
  );

let lines_law =
  QuickAndSlow.law(
    ~quick=2,
    ~count=120,
    ~slow_cases=arb_lines(~max_lines=20),
    "many lines in any surroundings, also mistyped, as typed key by key",
    arb_lines(~max_lines=5),
    case => {
      let { text, root, child_of } = mistyped_lines(case);
      reads_as_typed(
        ~zipper_init=?Option.map(child_of, ~f=in_child),
        text,
        ~root,
      );
    },
  );

let is_cut = (~min_segment_size=?, text, ~root) =>
  switch (Haz3lcore.Parser.to_pieces(~min_segment_size?, text, ~root)) {
  | Some(pieces) => List.count(pieces, ~f=p => !List.is_empty(p)) > 1
  | None => false
  };

let print_program = (~inline, e: AST.exp): string =>
  QCheck_Util.print_generated(
    ~settings=ExpToSegment.Settings.editable(~inline),
    e,
  );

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

/* A module body is the child of the final pair of braces. To keep
   a free name free, printing can put a binding before the module,
   as in let x' = x in { let x = _; x' }. */
let member = ((kind, e, t)): AST.mod_item =>
  switch (kind) {
  | 0 => ModItemExp(e)
  | 1 => ModItemLet(VarPat("x"), e)
  | 2 => ModItemLet(AscPat(VarPat("x"), t), e)
  | 3 => ModItemType(VarTPat("T"), t)
  | _ => ModItemModule(VarMPat("M"), e)
  };

let body_text = ((members, inline)) => {
  let seg =
    QCheck_Util.generated_segment(
      ~settings=ExpToSegment.Settings.editable(~inline),
      Module(List.map(~f=member, members)),
    );
  switch (List.last_exn(seg)) {
  | Piece.Tile({ form: Compound(ModBody), children: [body], _ }) =>
    Printer.of_segment(~holes="?", ~refractors=[], body)
  | _ =>
    failwith("no module body in " ++ Printer.of_segment(~holes="?", seg))
  };
};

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

/* [reads_as_whole] for texts of many kinds. One that is not cut at the top says
   nothing about joining, so at least [min_cut_percent] of them have to be.
   Typing a text whole is quadratic, and a few long ones take nearly all of the
   time: the quick tests try [quick] of [cases], and the full ones [count] of
   [slow_cases], if these are longer. */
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
  let cut =
    QuickAndSlow.aim(~minimum=count * min_cut_percent / 100, "were cut");
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~slow_cases?,
    ~aims=[cut],
    name,
    cases,
    case => {
      let text = to_text(case);
      if (is_cut(~min_segment_size?, text, ~root)) {
        QuickAndSlow.reach(cut);
      };
      reads_as_whole(~min_segment_size?, text, ~root);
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

let blank_counts = QCheck.int_range(32, 64);
let minus_with_blanks = n => [("-", String.make(n, ' '))];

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
    "#(c)#",
    "#(c)##(d)#",
    "^^probe(",
    "^^probe()x",
    "^^probe()^^probe()",
    "^^probe(a +)",
    "^^probe(a, b)",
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
     Put a top-level cut before them, to join at. */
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
        oneof_list([
          "a + b",
          "a +",
          "f(x)",
          "let x in a",
          "a, b",
          "",
          "^^statics(a)",
          "a, b, c",
          "x = 1, y = 2",
        ]),
        oneof_list([";", ";", "*", "+", ","]),
        QCheck.gen(any),
      )
    );
  /* Keep descending after each blank. The ordinary token draw
     almost never repeats a split inside a new, unfinished child.
     Start with an outer cut, to join at. */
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
  /* Expressions, and what ends their run or starts another, in a rule, in a
     member's definition, and where a type or a pattern belongs */
  let among_expressions =
    QCheck.Gen.(
      map2(
        (opening, body) => [("1;", " "), (opening, " "), ...body],
        oneof_list([
          "case x | 1 =>",
          "case x",
          "{ let y =",
          "let x : (",
          "let x : Int",
          "type t =",
          "fun (x ->",
        ]),
        list_size(
          int_range(3, 9),
          map(
            token => (token, " "),
            oneof_list([
              "let x = 1 in",
              "let x = 1 in",
              "a",
              "a =",
              "T",
              "+",
              "-",
              ",",
              ";",
              ":",
              "in",
              "| 2 =>",
              "let z =",
              "^w^",
            ]),
          ),
        ),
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
           (4, among_expressions),
           /* With a cut before the run, to join at */
           (
             1,
             Gen.map(
               n => [("1;", " "), ...minus_with_blanks(n)],
               gen(blank_counts),
             ),
           ),
         ]),
       )
    |> set_print(tokens_text)
  );
};

let arb_tokens = arb_tokens_with(~often=[]);

module Recovery = Haz3lcore.Parser;

/* The program, with the caret that many characters from its start. */
let with_caret = (program, steps) =>
  Fn.apply_n_times(
    ~n=steps,
    z => Option.value(Move.local(ByChar, Right, z), ~default=z),
    typed_zipper(program, ~root=Exp)
    |> Option.value_exn
    |> Zipper.caret_to_start,
  );

/* Select that many pieces after the caret, if it is between two. */
let selecting = (pieces, z: Zipper.t) =>
  Poly.(z.caret == Outer)
    ? Fn.apply_n_times(
        ~n=pieces,
        z => Option.value(Zipper.select(Right, z), ~default=z),
        z,
      )
    : z;

/* Often long enough to have a place inside a form. */
let gen_place =
  QCheck.Gen.(
    let* program =
      oneof([
        map(Test_TypingOrder.text_of, Test_TypingOrder.gen_tree(E, 4)),
        map(tokens_text, QCheck.gen(arb_tokens)),
      ]);
    triple(
      return(program),
      int_bound(String.length(program)),
      oneof([return(0), int_range(1, 6)]),
    )
  );

/* Whether a hole of the program owes a space to the text. */
let owes_space = z =>
  List.exists(
    Segment.holes(Zipper.unselect_and_zip(~erase_buffer=true, z)), ~f=g =>
    !List.is_empty(Grout.owed_spaces(g))
  );

/* Also inside a form, a string or a comment, in place of what is selected
   there, and as a file is loaded. */
let place_law = {
  let inside = QuickAndSlow.aim(~minimum=60, "were inside a form");
  let within = QuickAndSlow.aim(~minimum=60, "were inside a token");
  let replacing = QuickAndSlow.aim(~minimum=80, "replaced a selection");
  let before = QuickAndSlow.aim(~minimum=200, "had code right of the caret");
  let owing = QuickAndSlow.aim(~minimum=20, "left a hole that owes a space");
  let reach_if = (aim, holds) =>
    if (holds) {
      QuickAndSlow.reach(aim);
    };
  QuickAndSlow.law(
    ~quick=5,
    ~count=400,
    ~aims=[inside, within, replacing, before, owing],
    "text read at any place in a program, as typed there",
    QCheck.(
      triple(make(gen_place), arb_tokens, bool)
      |> set_print((((program, steps, selected), tokens, loading)) =>
           Printf.sprintf(
             "%S read %d steps into %S, selecting up to %d pieces at an outer caret, loading: %b",
             tokens_text(tokens),
             steps,
             program,
             selected,
             loading,
           )
         )
    ),
    (((program, steps, selected), tokens, loading)) => {
      let was = with_caret(program, steps) |> selecting(selected);
      let selection = !Selection.is_empty(was.selection);
      let zipper_init = selection ? Zipper.destroy_selection(was) : was;
      let text = tokens_text(tokens);
      reach_if(inside, !List.is_empty(was.relatives.ancestors));
      reach_if(within, Poly.(was.caret != Outer));
      reach_if(replacing, selection);
      reach_if(before, !List.is_empty(snd(was.relatives.siblings)));
      reach_if(
        owing,
        Option.exists(
          Haz3lcore.Parser.to_zipper(
            ~loading,
            ~was,
            ~zipper_init,
            text,
            ~root=Exp,
          ),
          ~f=owes_space,
        ),
      );
      reads_as_typed(~loading, ~was, ~zipper_init, text, ~root=Exp);
    },
  );
};

/* The visits that reading a text takes. */
let visits_to_read = (~manuals=?, { text, root, child_of }) => {
  let zipper_init = Option.map(child_of, ~f=in_child);
  let before = TypingWork.total^;
  let checks = TypingWork.cut_checks^;
  let z =
    Haz3lcore.Parser.to_zipper(~zipper_init?, text, ~root) |> Option.value_exn;
  Option.iter(manuals, ~f=n =>
    Alcotest.check(
      Alcotest.int,
      "manuals read",
      n,
      List.length(z.refractors.manuals),
    )
  );
  (TypingWork.total^ - before, TypingWork.cut_checks^ - checks);
};

/* Doubling the number of extra lines should double their cost. Quadratic
   work would quadruple it. Allow some variation between cuts. */
let grows_in_step = (name, n, a, b, c) =>
  c - b < 3 * (b - a)
    ? Ok()
    : Error(
        Printf.sprintf(
          "each_line_costs_the_same fails: %d, %d and %d %s for %d, %d and %d lines",
          a,
          b,
          c,
          name,
          n,
          2 * n,
          4 * n,
        ),
      );

/* Both total visits and checks of saved cuts grow at most linearly. */
let each_line_costs_the_same = (~n=8, program: int => reading) => {
  open Util.Result.Syntax;
  let visits = n => visits_to_read(program(n));
  let (a, ca) = visits(n);
  let (b, cb) = visits(2 * n);
  let (c, cc) = visits(4 * n);
  let* () = grows_in_step("visits", n, a, b, c);
  ca == cb && cb == cc ? Ok() : grows_in_step("cut checks", n, ca, cb, cc);
};

/* The cost of typing each key can hide a repeated walk of saved pieces
   at 32 lines. Only the full run draws chains of 256 lines. */
let growth_law =
  QuickAndSlow.law(
    ~quick=1,
    ~count=120,
    "each further line costs the same to read, in any surroundings",
    QCheck.(
      /* Expanding a trigger restores inner cuts (Parser.read) for a fresh
         delimiter check. Measure probe growth at top level in probe_work.
         The equivalence law above draws probes in all surroundings. */
      pair(make(gen_expression), oneof_list(surroundings))
      |> set_print(((line, surrounding)) =>
           show_reading(surrounding([line])) ++ ", the line repeated"
         )
    ),
    ((line, surrounding)) =>
    each_line_costs_the_same(~n=QuickAndSlow.is_quick_run ? 8 : 64, n =>
      surrounding(List.init(n, ~f=_ => line))
    )
    |> Result.iter_error(~f=QCheck.Test.fail_report)
    |> (() => true)
  );

let probe_bindings = (~probed, n): reading => {
  let line = i => {
    let value = Int.to_string(1000 + i);
    let rhs = probed ? "^^probe(" ++ value ++ ")" : value;
    Printf.sprintf("let x%d = %s in\n", i, rhs);
  };
  {
    text: String.concat(List.init(n, ~f=line)) ++ "x0",
    root: Exp,
    child_of: None,
  };
};

/* The extra work of adding a probe per line grows with the number of lines. */
let probe_work = () => {
  let visits = (~probed, n) =>
    fst(
      visits_to_read(~manuals=probed ? n : 0, probe_bindings(~probed, n)),
    );
  let extra = n => visits(~probed=true, n) - visits(~probed=false, n);
  grows_in_step(
    "extra visits for probes",
    64,
    extra(64),
    extra(128),
    extra(256),
  )
  |> Result.iter_error(~f=Alcotest.fail);
};

/* Every snapshot agrees with a list of the latest manual for each id,
   even after replacements, removals and a return to an older snapshot. */
let manual_membership = edits => {
  let ids = Array.init(4, ~f=_ => Id.mk());
  let snapshot = ((z: Zipper.t, expected)) =>
    Refractors.RefractorList.equal(expected, z.refractors.manuals)
    && Array.for_all(ids, ~f=id =>
         Bool.equal(
           List.Assoc.mem(expected, id, ~equal=Id.equal),
           Zipper.has_manual(z, id),
         )
       );
  let edit = (history, (i, action, model)) => {
    let (z, entries) = List.hd_exn(history);
    let id = ids[i];
    let without = List.Assoc.remove(_, id, ~equal=Id.equal);
    let next =
      switch (action) {
      | None => (Zipper.update_manuals(without, z), without(entries))
      | Some(probe) =>
        let kind: ProjectorCore.Kind.t = probe ? Probe : Statics;
        let added = Zipper.add_manual(~model, id, kind, z);
        if (!List.Assoc.mem(entries, id, ~equal=Id.equal)) {
          Alcotest.(check(bool))(
            "insertion shares the old list",
            true,
            phys_equal(
              List.tl_exn(added.refractors.manuals),
              z.refractors.manuals,
            ),
          );
        };
        let entry: Refractors.entry = {
          kind,
          model,
        };
        (added, [(id, entry), ...without(entries)]);
      };
    [next, ...history];
  };
  List.fold(edits, ~init=[(Zipper.init(), [])], ~f=edit)
  |> List.for_all(~f=snapshot);
};

let manual_law =
  QuickAndSlow.law(
    ~quick=20,
    ~count=1000,
    "manual membership and replacement follow each snapshot",
    QCheck.(
      list_size(
        Gen.int_bound(16),
        triple(
          int_bound(3),
          option(bool),
          make(~print=x => x, gen_expression),
        ),
      )
    ),
    manual_membership,
  );

/* KNOWN: [each_line_costs_the_same] fails for these. There is no place for a cut
   without a blank, or before the end of the innermost of forms that are opened
   in one another. It takes a cut between any two keys, and a reader that keeps
   the outer forms aside too. */
let known_to_cost_more = {
  let repeated = (text, n) => {
    text: String.concat(List.init(n, ~f=_ => text)),
    root: Sort.Exp,
    child_of: None,
  };
  [
    ("a sum without a blank", repeated("1+")),
    ("functions opened in one another", repeated("fun x -> (")),
    ("`let` lines without their `in`", repeated("let x = 1;\n")),
  ]
  |> List.map(~f=((name, program)) =>
       Alcotest.test_case(
         "known: each further one costs more: " ++ name, `Slow, () =>
         switch (each_line_costs_the_same(program)) {
         | Error(_) => ()
         | Ok () =>
           Alcotest.fail(
             "each further one costs the same now: put it into the surroundings",
           )
         }
       )
     );
};

/* Compare the segment and all manual targets together, so a fresh id
   in the wrong place cannot pass as a harmless renaming. */
let recovered = ((seg, manuals)) =>
  Zipper.unzip(seg) |> Zipper.update_manuals(_ => manuals) |> canonical;

/* What the assistant's reader makes of a text, and the visits it had made at each
   look at its limit, last first. */
let recovered_in_steps = text => {
  let steps = ref([]);
  let observe = n => steps := [n, ...steps^];
  let result = Recovery.recover(~observe, text, ~root=Exp);
  (result, steps^);
};

/* Within its limit, the assistant's reader gives the program, and the probes,
   that typing the text as a file gives. */
let recovers_as_a_file = text => {
  let typed = Option.value_exn(typed_zipper(~loading=true, text, ~root=Exp));
  switch (recovered_in_steps(text)) {
  | (Ok(result), _) =>
    Sexp.equal(
      recovered(result),
      recovered((as_pasted(typed), typed.refractors.manuals)),
    )
    || QCheck.Test.fail_reportf("recovers_as_a_file fails for %S", text)
  | (Error(_), _) =>
    QCheck.Test.fail_reportf("recovers_as_a_file: refused %S", text)
  };
};

/* With a limit of half the work that a text takes, the assistant's reader stops
   at the first step past it. The work is measured from outside, so any that it
   does after it has said that it stops counts too. */
let stops_at_the_first_step_past_the_limit = text => {
  let (_, steps) = recovered_in_steps(text);
  let limit = List.hd_exn(steps) / 2;
  switch (List.find(List.rev(steps), ~f=n => n > limit)) {
  | None => String.is_empty(text)
  | Some(stop) =>
    let before = TypingWork.total^;
    let stopped = Recovery.recover(~limit, text, ~root=Exp);
    let used = TypingWork.total^ - before;
    switch (stopped) {
    | Error(Budget_exceeded) when used == stop => true
    | _ =>
      QCheck.Test.fail_reportf(
        "stops_at_the_first_step_past_the_limit fails for %S: limit %d, expected to stop at %d, used %d",
        text,
        limit,
        stop,
        used,
      )
    };
  };
};

/* What is inside a string, a comment or a quoted label is read in one step. */
/* The `)` of an invocation has the whole program read again, also what was put
   aside: the `if` does not join the `f`. */
let after_a_cut =
  List.map(
    [
      "if ,\nf ^^fold(a) ",
      "[\nif , ,\n:\n^^probe(f(x)) ^^fold()  ",
      "fun=\nrec ;\n^w^ ^^fold(a) ",
      /* So does the `in` that makes a member an expression. */
      "{ let = = = 1 in x + $A } ",
      "{ let a = b = c = 1 in x; 2 in",
      "{ let a = 1 + 2 + 3 in x }",
      "{let=,)= in",
      "{ let y = a, x) = 1 in 2}",
    ],
    ~f=text =>
    Alcotest.test_case("a cut is taken back, " ++ text, `Quick, () =>
      Alcotest.(check(bool))(
        text,
        true,
        List.for_all([Sort.Exp, Drv(Exp)], ~f=root =>
          reads_as_typed(text, ~root)
        ),
      )
    )
  );

let has_text_token =
  String.exists(~f=c => Token.is_string_or_comment_delim(String.of_char(c)));

/* The assistant's reader looks at its limit before the first key and after each
   one, if the text has no string, comment or quoted label. */
let looks_at_the_limit_after_each_key = text => {
  let keys = List.length(Token.to_list(text));
  let (_, steps) = recovered_in_steps(text);
  has_text_token(text)
  || List.length(steps) > keys
  || QCheck.Test.fail_reportf(
       "looks_at_the_limit_after_each_key fails for %S: %d looks for %d keys",
       text,
       List.length(steps),
       keys,
     );
};

/* Each blank may revisit the whole prefix once per typing pass. */
let blank_limit = n => 8 * (n + 2) * (n + 2);

/* Recovering an operator followed by blanks takes at most quadratic work. */
let quadratic_blank_work = n => {
  let limit = blank_limit(n);
  let text = tokens_text(minus_with_blanks(n));
  switch (Recovery.recover(~limit, text, ~root=Exp)) {
  | Ok(_) => true
  | Error(Budget_exceeded) =>
    QCheck.Test.fail_reportf("exceeded %d visits", limit)
  | Error(Typing_failed) => QCheck.Test.fail_report("could not type blanks")
  };
};

let recovery_laws = {
  let each_key =
    QuickAndSlow.aim(~minimum=60, "had each key counted, without a string");
  let law = (~aims=[], name, holds) =>
    QuickAndSlow.law(~quick=8, ~count=200, ~aims, name, arb_tokens, tokens =>
      holds(tokens_text(tokens))
    );
  law(
    "the assistant's reader gives what typing the text as a file gives",
    recovers_as_a_file,
  )
  @ law(
      ~aims=[each_key],
      "the assistant's reader stops at the first step past its limit",
      text => {
        if (!has_text_token(text)) {
          QuickAndSlow.reach(each_key);
        };
        looks_at_the_limit_after_each_key(text)
        && stops_at_the_first_step_past_the_limit(text);
      },
    );
};

let admitted = (path, text) => {
  if (String.length(text) > CompositionGo.Local.PerformUtils.max_chunk_chars) {
    Alcotest.failf("%s exceeds byte limit", path);
  };
  switch (Recovery.recover(text, ~root=Exp)) {
  | Ok(_) => ()
  | Error(Budget_exceeded) => Alcotest.failf("%s exceeds work limit", path)
  | Error(Typing_failed) => Alcotest.failf("%s failed to type", path)
  };
};

let recovery_corpus = () => {
  let check = (path, s) => {
    admitted(path, s);
    let cs = Token.to_list(s);
    admitted(path, Token.of_list(List.take(cs, List.length(cs) * 3 / 4)));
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

/* A later key keeps the invocation around its original argument. */
let keeps_boundary = (source, z: Zipper.t) => {
  let written = Printer.of_zipper(~holes="", ~concave_holes="");
  let later = Test_Editing.perform(z, [Move(End), Insert(" ")]);
  switch (z.refractors.manuals, later.refractors.manuals) {
  | ([(id, _)], [(id', _)]) =>
    Id.equal(id, id')
    && String.equal(written(z), source)
    && String.equal(written(later), source ++ " ")
  | _ => false
  };
};

/* #3710: leave out pasting a lone # to cover the operand. The probe
   boundary can be checked with a complete comment. */
let by_probe = {
  open QCheck.Gen;
  let* n = int_range(0, 199);
  let* gap = oneof_list(["", "", " ", "  "]);
  let* left = oneof_list(["a", "abc", "x", "3"]);
  let* op = oneof_list(["+", "-", "*", "/"]);
  let* right = oneof_list(["b", "x", "1", ""]);
  let+ body = oneof_list(["", "c", " 123", "memo "]);
  (Int.to_string(n) ++ "." ++ gap, left, op, right, "#(" ++ body ++ ")#");
};

let probed_sum = ((prefix, left, op, right, _), l, r) =>
  prefix ++ "^^probe(" ++ left ++ l ++ op ++ r ++ right ++ ")";

/* A comment beside the sum or its operator keeps the same live probe. */
let keeps_operator = (~edit, example, z: Zipper.t) => {
  let (_, _, _, right, comment) = example;
  let sum = probed_sum(example);
  let id = fst(List.hd_exn(z.refractors.manuals));
  let check = (at, expected) => {
    let after = Test_Editing.perform(at, edit(comment));
    let written = Printer.of_zipper(~holes="", ~concave_holes="", after);
    String.equal(written, expected)
    && Zipper.has_manual(after, id)
    && List.length(after.refractors.manuals) == 1
    || QCheck.Test.fail_reportf(
         "keeps_operator expected one original probe in %S, got %S",
         expected,
         written,
       );
  };
  let at_op = d => Option.value_exn(Move.jump_to_side_of_id(d, z, id));
  check(Test_Editing.perform(z, [Move(Start)]), comment ++ sum("", ""))
  && check(at_op(Left), sum(comment, ""))
  /* Without a right operand this position is already at End. */
  && (String.is_empty(right) || check(at_op(Right), sum("", comment)))
  && check(Test_Editing.perform(z, [Move(End)]), sum("", "") ++ comment);
};

/* Typing, pasting and uncommenting give the same probe boundaries. */
let probe_boundaries = example => {
  let source = probed_sum(example, "", "");
  let typed = Test_RoundtripFuzz.type_string("probe", source);
  let check = (how, z) =>
    keeps_boundary(source, z)
    || QCheck.Test.fail_reportf(
         "keeps_boundary failed after %s on %S",
         how,
         source,
       );
  check("typing", typed)
  && keeps_operator(~edit=Test_Editing.string_to_ltr_actions, example, typed)
  && check("paste", Test_Editing.perform(Zipper.init(), [Paste(source)]))
  && check(
       "uncomment",
       Test_Editing.perform(
         PersistentZipper.from_backup_text("# " ++ source ++ "\n", ~root=Exp),
         [ToggleLineComment],
       ),
     );
};

let tests = (
  "Parser: pieces read as the whole",
  after_a_cut
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=60,
      "A later key keeps the boundary of a probe",
      QCheck.make(
        ~print=
          ((_, _, _, _, mark) as example) => probed_sum(example, mark, ""),
        by_probe,
      ),
      probe_boundaries,
    )
  @ [
    same(
      "a fold after a probed operand",
      ~min_segment_size=1,
      "1.^^probe(a+) ^^fold()",
    ),
    same(
      "a fold after a probed tuple",
      ~min_segment_size=1,
      "1.^^probe(x,y) ^^fold(t)",
    ),
    same(
      "a pasted comment before and after a probed operand",
      ~min_segment_size=1,
      "#(c)#1.^^probe(a#(d)#+b)#(e)# ^^fold(2)",
    ),
    Alcotest.test_case(
      "a later key keeps the boundary of a probed operand",
      `Quick,
      () => {
        let z = Test_RoundtripFuzz.type_string("probe", "1.^^probe(a+b) ");
        Alcotest.(check(string))(
          "the two operands still lack an operator",
          "1. a+b ",
          EditingPrelude.print_seg(Zipper.zip(z)),
        );
      },
    ),
    Alcotest.test_case(
      "comments around a probed sum keep its operator", `Quick, () => {
      List.iter(
        ["b", ""],
        ~f=right => {
          let example = ("1.", "a", "+", right, "#(c)#");
          let source = probed_sum(example, "", "");
          let z = Test_RoundtripFuzz.type_string("probe", source);
          Alcotest.(check(bool))(
            "keeps_operator",
            true,
            keeps_operator(~edit=c => [Action.Paste(c)], example, z),
          );
        },
      )
    }),
    Alcotest.test_case(
      "a pasted probe keeps the following dots separate",
      `Quick,
      () => {
        let source = "^^probe(a+1)...2";
        let z = Test_Editing.perform(Zipper.init(), [Paste(source)]);
        Alcotest.(check(bool))(
          "keeps_boundary",
          true,
          keeps_boundary(source, z),
        );
        let after = Test_Editing.perform(z, [Move(Start), Paste("#(c)#")]);
        Alcotest.(check(string))(
          "after a comment",
          "#(c)#" ++ source,
          Printer.of_zipper(~holes="", ~concave_holes="", after),
        );
      },
    ),
    Alcotest.test_case(
      "uncomment a long word following a probe",
      `Slow,
      () => {
        let source = "^^probe(1)" ++ String.make(4096, 'x');
        let z =
          Test_Editing.perform(
            PersistentZipper.from_backup_text(
              "# " ++ source ++ "\n",
              ~root=Exp,
            ),
            [ToggleLineComment],
          );
        Alcotest.(check(string))(
          "both operands",
          source,
          Printer.of_zipper(~holes="", ~concave_holes="", z),
        );
      },
    ),
    same(
      "a module whose print binds a free name before the braces",
      ~root=Mod,
      ~min_segment_size=1,
      body_text((
        [(1, Deferral, IntType), (0, Var("x"), IntType)],
        false,
      )),
    ),
    Alcotest.test_case(
      "a pasted comment before a hole, as on the keyboard",
      `Quick,
      () => {
        let was = with_caret("a 1", 1);
        let text = "#(c)# ";
        let typed = Test_TypingOrder.enter(Typed, was, text);
        let pasted = Test_TypingOrder.enter(Pasted, was, text);
        Alcotest.(check(string))(
          "text",
          Test_Editing.printer(typed),
          Test_Editing.printer(pasted),
        );
        Alcotest.(check(bool))(
          "same hole and caret",
          true,
          same_state(Some(typed), Some(pasted)),
        );
        Alcotest.(check(bool))(
          "same in pieces",
          true,
          reads_as_typed(~was, ~zipper_init=was, text, ~root=Exp),
        );
      },
    ),
    /* The `;` ends no item of the module, as the type arguments are open. */
    same(
      "a let after a semicolon in open type arguments",
      ~root=Mod,
      ~min_segment_size=1,
      "@< ; - (a) let ",
    ),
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
    same(
      "two comments side by side",
      "a + #( " ++ long('c') ++ " )##( d )# b",
    ),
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
        /* Inserting a space into a token and typing the whole text may
           place the hole on different sides of that space. */
        Alcotest.check(
          EditingPrelude.segment,
          text,
          typed_zipper(text, ~root=Exp)
          |> Option.value_exn
          |> as_pasted
          |> EditingPrelude.holes_first,
          EditingPrelude.holes_first(prefix @ Zipper.zip(rest)),
        );
      },
    ),
    same(
      "a hole that only regrouting the whole moves",
      ~min_segment_size=1,
      "^^probe() fun ",
    ),
    same(
      "operators without their operands",
      ~min_segment_size=1,
      "a b + + c ; ; d e ",
    ),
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
      "a space splits in from inx and closes over a cut in a module",
      `Quick,
      () => {
        let was = with_caret("typfun T(?) -> ^x * A", 16);
        Alcotest.(check(bool))(
          "between ^ and x",
          true,
          Poly.(
            was.caret == Inner(0) && Zipper.caret_token(was) == Some("^x")
          ),
        );
        let text = "{ let y = , let x = 1 in + in + a = ";
        Alcotest.(check(bool))(
          "same zipper",
          true,
          reads_as_typed(~was, ~zipper_init=was, text, ~root=Exp),
        );
      },
    ),
    Alcotest.test_case(
      "the missing = of a parent let takes in the cut pattern",
      `Quick,
      () => {
        let zipper_init = in_child(("let x in 1", 1));
        let text = " x, y = 0";
        Alcotest.(check(bool))(
          "same zipper",
          true,
          reads_as_typed(~zipper_init, text, ~root=Exp),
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
          reads_as_typed(~zipper_init, text, ~root=Exp),
        );
      },
    ),
    Alcotest.test_case(
      "keep 1,000-line edits within the recovery budget",
      `Slow,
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
        List.iteri(pieces, ~f=(i, s) => admitted(Int.to_string(i), s));
      },
    ),
    Alcotest.test_case(
      "admit programs and lessons, even without the last quarter",
      `Slow,
      recovery_corpus,
    ),
    Alcotest.test_case("a cut keeps the probed tuple in one slot", `Quick, () => {
      /* Cutting at the first blank must keep the tuple together. */
      List.iter(
        [
          ("1, ^^probe(a, b)", "1, (a, b)"),
          ("f(1, ^^probe(a, b))", "f(1, (a, b))"),
          ("[1, ^^probe(2, 3)]", "[1, (2, 3)]"),
          ("(x = ^^probe(1, 2))", "(x = (1, 2))"),
        ],
        ~f=((text, expected)) =>
        switch (Recovery.to_zipper(~loading=true, text, ~root=Exp)) {
        | Some({ refractors: { manuals: [(id, _)], _ }, _ } as z) =>
          let seg = Zipper.zip(z);
          Alcotest.(check(string))(
            text,
            expected,
            EditingPrelude.print_seg(seg),
          );
          Alcotest.(check(bool))(
            text,
            true,
            Option.is_some(Segment.find_ctx(seg, id)),
          );
        | _ => Alcotest.fail(text)
        }
      )
    }),
    Alcotest.test_case(
      "a missing quote makes later lines costly to type",
      `Quick,
      () => {
        let line = "let s = \"see (note\" in\n";
        let lines = String.concat(List.init(12, ~f=_ => line)) ++ "0";
        let closed = "let s = \"abc\" in\n" ++ lines;
        let open_ = "let s = \"abc in\n" ++ lines;
        let spent = ref(0);
        let observe = n => spent := n;
        switch (Recovery.recover(~observe, closed, ~root=Exp)) {
        | Error(_) => Alcotest.fail("closed example failed")
        | Ok(_) =>
          switch (Recovery.recover(~limit=spent^ * 2, open_, ~root=Exp)) {
          | Error(Budget_exceeded) => ()
          | _ =>
            Alcotest.fail("missed the repeated visits after a missing quote")
          }
        };
      },
    ),
    Alcotest.test_case(
      "the last key can exhaust the budget",
      `Quick,
      () => {
        let text = "1";
        let spent = ref(0);
        let observe = n => spent := n;
        let before = Haz3lcore.TypingWork.total^;
        ignore(Recovery.recover(~observe, text, ~root=Exp));
        Alcotest.(check(bool))("one step", true, spent^ > 0);
        Alcotest.(check(int))(
          "all of the work is seen",
          Haz3lcore.TypingWork.total^ - before,
          spent^,
        );
        switch (
          Recovery.recover(~limit=spent^, text, ~root=Exp),
          Recovery.recover(~limit=spent^ - 1, text, ~root=Exp),
        ) {
        | (Ok(_), Error(Budget_exceeded)) => ()
        | _ => Alcotest.fail("expected the exact limit to admit the last key")
        };
      },
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=12,
      "recovery work after minus is at most quadratic in trailing blanks",
      blank_counts,
      quadratic_blank_work,
    )
  @ recovery_laws
  @ place_law
  @ lines_law
  @ growth_law
  @ manual_law
  @ [
    Alcotest.test_case("extra work per manual probe", `Slow, probe_work),
    Alcotest.test_case("inner bindings in a module member", `Slow, () =>
      each_line_costs_the_same(~n=64, n =>
        {
          text:
            "module M = {\nlet y =\n"
            ++ String.concat(List.init(n, ~f=_ => "let x = 1 in\n")),
          root: Exp,
          child_of: None,
        }
      )
      |> Result.iter_error(~f=Alcotest.fail)
    ),
  ]
  @ known_to_cost_more
  @ law(
      ~name="any tokens, cut everywhere",
      ~min_cut_percent=50,
      ~quick=4,
      ~count=220,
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
      ~min_cut_percent=20,
      ~quick=5,
      ~count=300,
      ~min_segment_size=1,
      ~root=Drv(Exp),
      /* Give the reader places to cut at the derivation sort. */
      arb_tokens_with(~often=["|-", "==>", "/\\", "\\/", "+", ","]),
      tokens_text,
    )
  @ law(
      ~name="any tokens in a module body, cut everywhere",
      ~min_cut_percent=40,
      ~quick=4,
      ~count=180,
      ~min_segment_size=1,
      ~root=Mod,
      /* It is cut only after a member, that is at a [;]. */
      arb_tokens_with(~often=[";", ";", ";", ";", ";", ";"]),
      tokens_text,
    )
  @ law(
      ~name="Exp programs, cut everywhere",
      ~min_cut_percent=35,
      ~quick=3,
      ~count=30,
      ~slow_cases=arb_exp_text(),
      ~min_segment_size=1,
      ~root=Exp,
      arb_exp_text(~fuel=1, ()),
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
    )
  @ [
    Alcotest.test_case(
      "an unfinished comment cannot rejoin words across a cut",
      `Quick,
      () => {
        List.iter([Sort.Exp, Drv(Exp), Mod], ~f=root =>
          Alcotest.(check(bool))(
            "same words",
            true,
            reads_as_whole(~min_segment_size=1, "let x rec; #", ~root),
          )
        );
        let was = with_caret("a", 1);
        Alcotest.(check(bool))(
          "a paste after a word",
          true,
          reads_as_typed(
            ~loading=true,
            ~was,
            ~zipper_init=was,
            "^^probe(a + b) ; #",
            ~root=Exp,
          ),
        );
      },
    ),
  ],
);
