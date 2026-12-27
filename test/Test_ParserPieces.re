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

let same_zipper = (~loading=?, ~was=?, ~zipper_init=?, text, ~root, typed) =>
  switch (
    typed,
    Haz3lcore.Parser.to_zipper(~loading?, ~was?, ~zipper_init?, text, ~root),
  ) {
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

/* Equal up to the names of ids: also the spaces that each hole stands for. */
let same_segment = (a, b) =>
  Sexp.equal(canonical(Zipper.unzip(a)), canonical(Zipper.unzip(b)));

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
  && Option.equal(same_segment, in_pieces, whole)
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
   or so, and fails if it never is. From 100 draws up also check how often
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
           if (total^ >= 100) {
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
           /* A cut before the run keeps it in [that_are_cut]. */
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

/* Text read at any place in a program, also inside one of its forms, strings
   or comments, or in place of what is selected there, gives the editor state
   that typing each key there gives. */
let reads_there_as_typed = (~loading, was: Zipper.t, text) => {
  let zipper_init =
    Selection.is_empty(was.selection) ? was : Zipper.destroy_selection(was);
  same_zipper(
    ~loading,
    ~was,
    ~zipper_init,
    text,
    ~root=Exp,
    typed_zipper(~loading, ~was, ~zipper_init, text, ~root=Exp),
  );
};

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

let place_law = {
  let inside = QuickAndSlow.aim(~minimum=60, "were inside a form");
  let within = QuickAndSlow.aim(~minimum=60, "were inside a token");
  let replacing = QuickAndSlow.aim(~minimum=80, "replaced a selection");
  let before = QuickAndSlow.aim(~minimum=200, "had code right of the caret");
  QuickAndSlow.law(
    ~quick=15,
    ~count=400,
    ~aims=[inside, within, replacing, before],
    "text read at any place in a program, as typed there",
    QCheck.(
      triple(make(gen_place), arb_tokens, bool)
      |> set_print((((program, steps, selected), tokens, loading)) =>
           Printf.sprintf(
             "%S read %d steps into %S, over %d pieces, loading: %b",
             tokens_text(tokens),
             steps,
             program,
             selected,
             loading,
           )
         )
    ),
    (((program, steps, selected), tokens, loading)) => {
      let z = with_caret(program, steps) |> selecting(selected);
      if (!List.is_empty(z.relatives.ancestors)) {
        QuickAndSlow.reach(inside);
      };
      if (Poly.(z.caret != Outer)) {
        QuickAndSlow.reach(within);
      };
      if (!Selection.is_empty(z.selection)) {
        QuickAndSlow.reach(replacing);
      };
      if (!List.is_empty(snd(z.relatives.siblings))) {
        QuickAndSlow.reach(before);
      };
      reads_there_as_typed(~loading, z, tokens_text(tokens));
    },
  );
};

/* Once a program is long, each further line costs about as much to read as the
   one before: [lines] more lines after 2 * [lines] take less than three times
   the work of those before them. Linear work takes twice as much there, and
   quadratic work four times. */
let each_line_costs_the_same = (~lines, work: int => int) => {
  let (first, second, fourth) = (
    work(lines),
    work(2 * lines),
    work(4 * lines),
  );
  fourth
  - second < 3
  * (second - first)
  || QCheck.Test.fail_reportf(
       "visits at %d, %d and %d lines: %d, %d, %d",
       lines,
       2 * lines,
       4 * lines,
       first,
       second,
       fourth,
     );
};

let visits_to_read = (~zipper_init=?, text) => {
  let before = TypingWork.total^;
  ignore(Haz3lcore.Parser.to_zipper(~zipper_init?, text, ~root=Exp));
  TypingWork.total^ - before;
};

/* Every surrounding of [lines_text], the unfinished ones and those of a paste
   too: `lines` puts them around one line, repeated. */
let growth_law =
  QuickAndSlow.law(
    ~quick=2,
    ~count=40,
    "each further line costs the same to read",
    QCheck.(
      pair(
        make(
          Gen.map(Test_TypingOrder.text_of, Test_TypingOrder.gen_tree(E, 1)),
        ),
        int_bound(9),
      )
      |> set_print(((line, surroundings)) => {
           let (context, text) =
             lines_text(~mistyped=false, ([line], surroundings));
           Printf.sprintf(
             "%S in %S",
             text,
             Option.value_map(context, ~default="", ~f=fst),
           );
         })
    ),
    ((line, surroundings)) =>
    each_line_costs_the_same(
      ~lines=8,
      n => {
        let lines = List.init(n, ~f=_ => line);
        let (context, text) =
          lines_text(~mistyped=false, (lines, surroundings));
        visits_to_read(~zipper_init=?Option.map(context, ~f=in_child), text);
      },
    )
  );

/* Compare the segment and all manual targets together, so a fresh id
   in the wrong place cannot pass as a harmless renaming. */
let recovered = ((seg, manuals)) =>
  Zipper.unzip(seg) |> Zipper.update_manuals(_ => manuals) |> canonical;

/* At half the work of a successful read, stop on the very first
   step past the limit. Measure the stopped run from outside, including
   anything it might do after announcing the stop. */
let stops_at_limit = (text, steps) => {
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
        "limit %d, expected stop %d, used %d",
        limit,
        stop,
        used,
      )
    };
  };
};

/* The limit is looked at before the first key and after each one. Only what is
   inside a string, a comment or a quoted label is read in one step. */
let looks_after_each_key = (text, steps) => {
  let keys = List.length(Token.to_list(text));
  String.exists(text, ~f=c =>
    Token.is_string_or_comment_delim(String.of_char(c))
  )
  || List.length(steps) > keys
  || QCheck.Test.fail_reportf(
       "%d looks at the limit for %d keys",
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

let budget_law =
  QuickAndSlow.law(
    ~quick=8,
    ~count=200,
    "recovery agrees with unrestricted typing until the first over-budget step",
    arb_tokens,
    tokens => {
      let text = tokens_text(tokens);
      let steps = ref([]);
      let observe = n => steps := [n, ...steps^];
      /* The assistant reads probes as file decorations, even in recovery. */
      let expected =
        Option.value_exn(typed_zipper(~loading=true, text, ~root=Exp));
      let seg =
        Zipper.unselect_and_zip(~erase_buffer=true, expected)
        |> Segment.regrout(Nib.Shape.(concave(), concave()));
      switch (Recovery.recover(~observe, text, ~root=Exp)) {
      | Error(_) => QCheck.Test.fail_reportf("short text refused: %S", text)
      | Ok(result) =>
        Sexp.equal(
          recovered(result),
          recovered((seg, expected.refractors.manuals)),
        )
        && looks_after_each_key(text, steps^)
        && stops_at_limit(text, steps^)
      };
    },
  );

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
    Alcotest.test_case(
      "a cut keeps the written pair of a probed tuple", `Quick, () => {
      /* Entry keeps the pair. Recovery reads files, where the pair
         is just decoration. Both paths cut at the first blank. */
      List.iter(
        [
          ("1, ^^probe(a, b)", "1, (a, b)"),
          ("f(1, ^^probe(a, b))", "f(1, (a, b))"),
          ("[1, ^^probe(2, 3)]", "[1, (2, 3)]"),
          ("(x = ^^probe(1, 2))", "(x = (1, 2))"),
        ],
        ~f=((text, expected)) =>
        switch (Recovery.to_zipper(text, ~root=Exp)) {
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
        ignore(Recovery.recover(~observe, text, ~root=Exp));
        Alcotest.(check(bool))("one step", true, spent^ > 0);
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
  @ budget_law
  @ place_law
  @ growth_law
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
