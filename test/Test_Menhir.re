open MenhirParser;
open Alcotest;
open Language;
module Fresh = IdTagged.FreshGrammar;
let strip_wrap =
  Exp.map_term(
    ~f_exp=
      (cont: TermBase.exp_t => TermBase.exp_t, e: TermBase.exp_t) =>
        switch (e.term) {
        | Parens(e) => cont(e)
        | _ => cont(e)
        },
    ~f_pat=
      (cont, e) =>
        switch (e.term) {
        | Parens(e) => cont(e)
        | _ => cont(e)
        },
    ~f_typ=
      (cont, e) =>
        switch (Grammar.written(e).term) {
        | Parens(e) => cont(e)
        | _ => cont(e)
        },
    _,
  );

/* Two terms, up to what printing one and reading it back loses. */
let same_term = (e1: Exp.t, e2: Exp.t): bool =>
  Printed.equal.exp(strip_wrap(e1), strip_wrap(e2));

/* Two readings of one text, up to parentheses and projectors. Nothing was
   printed in between, so this is stricter than `same_term`, which takes any
   two type holes, constructor types or function names to be equal. */
let same_reading: (Exp.t, Exp.t) => bool =
  Equality.(
    equality({
      ...syntactic_settings,
      ignore_parens: true,
      ignore_projectors: true,
    })
  ).
    exp;

let alco_check =
  (testable(Fmt.using(Exp.show, Fmt.string)))(same_reading)
  |> Alcotest.check;

// Existing recovering parser
let make_term_read = (s: string): Exp.t =>
  Haz3lcore.MakeTerm.from_zip_for_sem(
    Option.value_exn(Haz3lcore.Parser.to_zipper(s, ~root=Exp)),
    ~root=Exp,
  ).
    term;
let make_term_parse = (s: string) => strip_wrap(make_term_read(s));

let menhir_matches = (exp: Exp.t, actual: string) =>
  alco_check(
    "menhir matches expected parse",
    exp,
    Grammar.map_exp_annotation(
      _: IdTagged.IdTag.t => IdTagged.IdTag.temp(),
      Conversion.Exp.of_menhir_ast(
        Haz3lcore.FastParse.parse_program(actual),
      ),
    ),
  );

let menhir_only_test = (name: string, exp: Exp.t, actual: string) =>
  test_case(name, `Quick, () => {menhir_matches(exp, actual)});

/* Text the editor reads differently from what Menhir could make of it: Menhir
   has to give up, so that the caller falls back to the editor's parser. */
let gives_up_on_each_test = (~parse_error=false, name, texts) =>
  test_case(name, `Quick, () =>
    List.iter(texts, ~f=text =>
      switch (Haz3lcore.FastParse.parse_program(text)) {
      | exception (Failure(msg))
          when
            !parse_error
            || String.is_substring(~substring="MenhirParser", msg)
            && String.is_substring(~substring="Error", msg) =>
        ()
      | ast => fail(text ++ " read as " ++ AST.show_exp(ast))
      }
    )
  );

let full_parser_test = (name: string, exp: Exp.t, actual: string) =>
  test_case(
    name,
    `Quick,
    () => {
      alco_check(
        "expected parse matches MakeTerm parse",
        exp,
        make_term_parse(actual),
      );
      menhir_matches(exp, actual);
    },
  );

/* Names take Unicode (everything but Token.operator_chars), so the ocamllex
 * alphabet has to accept them too or text stops round-tripping. Parse, print,
 * reparse: the printed form must be stable and must still contain the name. */
let print_exp = exp =>
  Haz3lcore.Printer.of_segment(
    ~holes="?",
    Haz3lcore.ExpToSegment.(
      exp_to_segment(
        ~ctx=in_scope_everywhere,
        ~settings=Settings.editable(~inline=true),
        Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh(), exp),
      )
    ),
  );

/* Start from a tree without explicit parens so the printer must supply
   the grouping that each parser needs. */
let check_printed_term = e => {
  let text = print_exp(e);
  alco_check(text, e, make_term_parse(text));
  menhir_matches(e, text);
};

let menhir_roundtrip_test = (~verbatim=false, name: string, source: string) =>
  test_case(
    name,
    `Quick,
    () => {
      let parse = s =>
        Conversion.Exp.of_menhir_ast(Haz3lcore.FastParse.parse_program(s));
      let once = print_exp(parse(source));
      if (verbatim) {
        Alcotest.check(Alcotest.string, "first print", source, once);
      };
      Alcotest.check(
        Alcotest.string,
        "reprints identically",
        once,
        print_exp(parse(once)),
      );
    },
  );

let menhir_maketerm_equivalent_test =
    (~speed_level=`Quick, name: string, actual: string) =>
  test_case(name, speed_level, () => {
    alco_check(
      "Menhir parse matches MakeTerm parse",
      make_term_parse(actual),
      Grammar.map_exp_annotation(
        _: IdTagged.IdTag.t => IdTagged.IdTag.temp(),
        Conversion.Exp.of_menhir_ast(
          Haz3lcore.FastParse.parse_program(actual),
        ),
      ),
    )
  });

/* Compares the prints too, as -0.0 equals 0.0. */
let negative_pattern_test = (text: string) =>
  test_case(
    "Negative pattern: " ++ text,
    `Quick,
    () => {
      let by_editor = make_term_parse(text);
      let by_menhir =
        Conversion.Exp.of_menhir_ast(Haz3lcore.FastParse.parse_program(text))
        |> Grammar.map_exp_annotation(_: IdTagged.IdTag.t =>
             IdTagged.IdTag.temp()
           );
      alco_check("Menhir reads what the editor does", by_editor, by_menhir);
      Alcotest.check(
        Alcotest.string,
        "with the same signs",
        print_exp(strip_wrap(by_editor)),
        print_exp(strip_wrap(by_menhir)),
      );
    },
  );

let agrees_on_each_test = (name: string, texts: list(string)) =>
  test_case(name, `Quick, () =>
    List.iter(texts, ~f=text =>
      alco_check(
        text,
        make_term_parse(text),
        Grammar.map_exp_annotation(
          _: IdTagged.IdTag.t => IdTagged.IdTag.temp(),
          Conversion.Exp.of_menhir_ast(
            Haz3lcore.FastParse.parse_program(text),
          ),
        ),
      )
    )
  );

/* Deterministic version of "Menhir reads as the editor": print a
   generator term the way the law does, then require both parsers to agree on
   the printed text. Use this for counterexamples whose bug is in the printing
   (e.g. missing defensive parens), which a parse-only test can't reach. */
let menhir_maketerm_print_equivalent_test = (name: string, exp: AST.exp) =>
  test_case(
    name,
    `Quick,
    () => {
      let core =
        Grammar.map_exp_annotation(
          _ => IdTagged.IdTag.fresh(),
          Conversion.Exp.of_menhir_ast(exp),
        );
      let serialized =
        Haz3lcore.Printer.of_segment(
          ~holes="?",
          Haz3lcore.ExpToSegment.(
            exp_to_segment(
              ~ctx=in_scope_everywhere,
              ~settings=Settings.editable(~inline=true),
              core,
            )
          ),
        );
      alco_check(
        "Menhir and MakeTerm agree on printed form: " ++ serialized,
        make_term_parse(serialized),
        Grammar.map_exp_annotation(
          _: IdTagged.IdTag.t => IdTagged.IdTag.temp(),
          Conversion.Exp.of_menhir_ast(
            Haz3lcore.FastParse.parse_program(serialized),
          ),
        ),
      );
    },
  );

/* [e] without what Menhir leaves to the editor's parser (see GIVING UP in
   Parser.mly): a hole stands for each token of no sort, which the editor reads
   by where it is, and for each `test` inside a hint. */
let without_reasons_to_give_up = (e: Exp.t): Exp.t => {
  let no_test =
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          | Test(_)
          | HintedTest(_) => {
              ...e,
              term: EmptyHole,
            }
          /* no other form has the keyword */
          | _ => continue(e)
          },
      _,
    );
  /* Below, no other form is one Menhir leaves. */
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | Invalid(_) => {
            ...e,
            term: EmptyHole,
          }
        | HintedTest(body, hint) =>
          continue({
            ...e,
            term: HintedTest(body, no_test(hint)),
          })
        | _ => continue(e)
        },
    ~f_pat=
      (continue, p) =>
        switch (p.term) {
        | Invalid(_) => {
            ...p,
            term: EmptyHole,
          }
        | _ => continue(p)
        },
    ~f_typ=
      (continue, t) =>
        switch (Grammar.written(t).term) {
        | Unknown(Hole(Invalid(_))) =>
          Grammar.typ({
            ...Grammar.written(t),
            term: Unknown(Hole(EmptyHole)),
          })
        | _ => continue(t)
        },
    ~f_hyp=
      (continue, h) =>
        switch (h.term) {
        | Invalid(_) => {
            ...h,
            term: EmptyHole,
          }
        | _ => continue(h)
        },
    ~f_label=
      (continue, l) =>
        switch (l.term) {
        | Invalid(_) => {
            ...l,
            term: EmptyHole,
          }
        | _ => continue(l)
        },
    e,
  );
};

/* What Menhir reads in a text, or None if it gives up */
let menhir_read = (text: string): option(Exp.t) =>
  switch (Haz3lcore.FastParse.parse_program(text)) {
  | ast =>
    Some(
      Conversion.Exp.of_menhir_ast(ast)
      |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh()),
    )
  | exception (Failure(_)) => None
  };

/* Draw the forms the grammar can write. The recursive AST can put
   a parameter after a result annotation. In M:A(x) it belongs to A.
   Keep every parameter and annotation, in the order of appliedMPat. */
let for_printing = (e: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_mpat=
      (continue, mp) => {
        let mp: MPat.t = continue(mp);
        let rec before = (head: MPat.t, attach: MPat.t => MPat.term): MPat.t =>
          switch (head.term) {
          | Asc(inner, t) => {
              ...head,
              term: Asc(before(inner, attach), t),
            }
          | _ => {
              ...mp,
              term: attach(head),
            }
          };
        switch (mp.term) {
        | Arguments(head, p) => before(head, m => Arguments(m, p))
        | TypeParams(head, t) => before(head, m => TypeParams(m, t))
        | _ => mp
        };
      },
    /* A field that is no name keeps its error mark inside a hole.
       The field prints without the mark. */
    ~f_label=
      (continue, l) =>
        switch (l.term) {
        | MultiHole([Exp({ term: DynamicErrorHole(field, _), _ })]) =>
          let field =
            Conversion.Exp.of_core(
              Grammar.map_exp_annotation(_ => false, field),
            );
          let dot =
            Conversion.Exp.of_menhir_ast(AST.Dot(Var("x"), field))
            |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh());
          switch (dot.term) {
          | Dot(_, l) => l
          | _ => l
          };
        | _ => continue(l)
        },
    e,
  );

/* A program, its print, and what each parser reads in that. */
type printed = {
  program: Exp.t,
  text: string,
  by_editor: Exp.t,
  by_menhir: option(Exp.t),
};
let print_and_read = (program: Exp.t): printed => {
  let text = print_exp(program);
  {
    program,
    text,
    by_editor: make_term_read(text),
    by_menhir: menhir_read(text),
  };
};

/* The editor reads the print of a program as that program. */
let editor_reads_it_back = ({ program, by_editor, _ }) =>
  Printed.equal.exp(program, by_editor);

/* If Menhir reads the print of a program, it reads that program. */
let menhir_reads_it_back = ({ program, by_menhir, _ }) =>
  Option.for_all(by_menhir, ~f=Printed.equal.exp(program));

/* If Menhir reads the print of a program, it reads what the editor reads. */
let menhir_reads_as_the_editor = ({ by_editor, by_menhir, _ }) =>
  Option.for_all(by_menhir, ~f=same_reading(by_editor));

/* If Menhir gives up on the print of a program, it reads that of the same
   program without the reasons to give up. */
let menhir_gives_up_for_a_reason = ({ program, by_menhir, _ }) =>
  Option.is_some(by_menhir)
  || Option.is_some(
       menhir_read(print_exp(without_reasons_to_give_up(program))),
     );

let print_properties = [
  ("The editor reads it back", editor_reads_it_back),
  ("Menhir reads it back", menhir_reads_it_back),
  ("Menhir reads as the editor", menhir_reads_as_the_editor),
  ("Menhir gives up for a reason", menhir_gives_up_for_a_reason),
];

let has_the_print_properties = (printed: printed) =>
  List.for_all(print_properties, ~f=((property, holds)) =>
    holds(printed)
    || QCheck.Test.fail_reportf(
         "Not so: %s\nPrinted: %s",
         property,
         printed.text,
       )
  );

/* A program that Menhir leaves to the editor's parser */
let left_to_the_editor_test = (name: string, exp: AST.exp) =>
  test_case(
    name,
    `Quick,
    () => {
      let printed =
        Conversion.Exp.of_menhir_ast(exp)
        |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh())
        |> print_and_read;
      check(
        bool,
        "Menhir gives up on " ++ printed.text,
        true,
        Option.is_none(printed.by_menhir),
      );
      List.iter(print_properties, ~f=((property, holds)) =>
        check(bool, property ++ ": " ++ printed.text, true, holds(printed))
      );
    },
  );

/* The rare forms that the law below is to reach */
type rare_form =
  | AscribedMember
  | ConstructorLabel
  | PlusVoid
  | AppliedVoid
  | FieldNoName;
let rare_forms_in = (e: Exp.t): list(rare_form) => {
  let found = ref([]);
  let note = form => found := [form, ...found^];
  /* No other term is one of these forms. */
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (e.term) {
          | Dot(_, { term: MultiHole(_), _ }) => note(FieldNoName)
          | _ => ()
          };
          continue(e);
        },
      ~f_mod=
        (continue, item) => {
          switch (item.term) {
          | ModExp({ term: Asc(_), _ }) => note(AscribedMember)
          | _ => ()
          };
          continue(item);
        },
      ~f_typ=
        (continue, t) => {
          switch (Language.Typ.written_term(t)) {
          | Sum([Variant("Void", _, None)]) => note(PlusVoid)
          | Sum([Variant("Void", _, Some(_))]) => note(AppliedVoid)
          | _ => ()
          };
          continue(t);
        },
      ~f_label=
        (continue, l) => {
          switch (l.term) {
          | Label(name) when Token.is_ctr(name) => note(ConstructorLabel)
          | _ => ()
          };
          continue(l);
        },
      e,
    );
  found^;
};

let rare_or = (rare, others) =>
  QCheck.oneof_weighted([
    (rare, AST.arb_exp_rare_forms),
    (10 - rare, others),
  ]);
/* Test_Grammar replays the quick sample: with those of Test_Printed it has
   every form at the seed of CI. The stream is split off for that: which one has
   the rarest operators is chance. */
/* Include all enabled constructors after adding the second form of a
   signature type declaration (Test_Grammar replays these draws). */
let quick_count = 175;
let quick_cases = {
  let cases = rare_or(3, AST.arb_exp_full(~fuel=2, ~size=5, ()));
  let split = Fn.apply_n_times(~n=11, Stdlib.Random.State.split);
  QCheck.set_gen(state => cases.gen(split(state)), cases);
};

/* Every program has the print_properties. */
let printed_programs_read_back = {
  let given_up = QuickAndSlow.aim("left to the editor");
  let aims =
    QuickAndSlow.[
      (AscribedMember, aim(~minimum=5, "with an ascribed member")),
      (ConstructorLabel, aim(~minimum=30, "with a constructor as a label")),
      (PlusVoid, aim(~minimum=3, "with bare `+ Void`")),
      (AppliedVoid, aim(~minimum=3, "with applied `+ Void`")),
      (FieldNoName, aim(~minimum=30, "with a field that is no name")),
    ];
  QuickAndSlow.law(
    ~quick=quick_count,
    /* Two of the eleven rare forms try a non-name as a field. Give
       them more chances and keep at least 900 general draws on average. */
    ~slow_cases=QCheck_Util.core_exps(rare_or(2, AST.arb_exp_full())),
    ~count=1200,
    ~aims=[given_up, ...List.map(aims, ~f=snd)],
    "Printed programs read back, alike in both parsers",
    QCheck_Util.core_exps(quick_cases),
    program => {
      let program = for_printing(program);
      let printed = print_and_read(program);
      if (Option.is_none(printed.by_menhir)) {
        QuickAndSlow.reach(given_up);
      };
      let rare_forms = rare_forms_in(program);
      List.iter(aims, ~f=((form, aim)) =>
        if (List.exists(rare_forms, ~f=found => phys_equal(found, form))) {
          QuickAndSlow.reach(aim);
        }
      );
      has_the_print_properties(printed);
    },
  );
};

let base_constructor = {
  open QCheck.Gen;
  let* name = oneof_list(BaseAtom.base_typs);
  let+ payload = option(AST.gen_typ_full(~size=4, ~fuel=2, ()));
  AST.Asc(Atom(Int(Bigint.one)), SumTyp([Variant(name, payload)]));
};

/* A base name in a sum reads back as a constructor with its original payload. */
let constructor_reads_back = program =>
  has_the_print_properties(print_and_read(for_printing(program)));

let base_constructors_read_back =
  QuickAndSlow.law(
    ~quick=20,
    ~count=300,
    "base names in sums read back as constructors",
    QCheck_Util.core_exps(QCheck.make(base_constructor)),
    constructor_reads_back,
  );

/* The programs above seldom have a theorem. */
let theorem_names_read_back = {
  let kinds =
    Hyp.[
      (Var, QuickAndSlow.aim("a name")),
      (EmptyHole, QuickAndSlow.aim("a hole")),
      (Invalid, QuickAndSlow.aim("an invalid token")),
      (MultiHole, QuickAndSlow.aim("a misplaced pattern")),
    ];
  let programs =
    QCheck.make(
      ~print=AST.show_exp,
      ~shrink=AST.shrink_exp,
      QCheck.Gen.map(
        p => AST.Theorem(p, Atom(Bool(true)), Var("x")),
        AST.gen_pat_full(~fuel=2, ~size=4, ()),
      ),
    );
  QuickAndSlow.law(
    ~quick=60,
    ~count=1000,
    ~aims=List.map(kinds, ~f=snd),
    "Names of theorems read back, alike in both parsers",
    QCheck_Util.core_exps(programs),
    program => {
      switch (program.term) {
      | Theorem(name, _, _) =>
        let kind = Hyp.cls_of_term(name.term);
        List.iter(kinds, ~f=((k, aim)) =>
          if (Hyp.equal_cls(k, kind)) {
            QuickAndSlow.reach(aim);
          }
        );
      /* Every program here is a theorem. */
      | _ => ()
      };
      has_the_print_properties(print_and_read(program));
    },
  );
};

/* Concave-grout marker (`⧖`) parity. The editor side loads through
   MarkerParse.of_text, which strips the marker to real grout — the
   state a persisted document actually reaches (kept as a marker TILE,
   as Parser.to_zipper leaves it, a chain nests to the right instead of
   flattening). One divergence class is deliberately unpinned here: a
   hole right after a pattern's annotation (`let x : Int ⧖ y`). Menhir
   puts the hole inside the type, which gives the editor's molding
   (`y` a type); MakeTerm reads that segment as a pattern-level hole
   with the ascription on its left and the type on its right. The
   loaded segment, which is what persists, is the same either way;
   TextRoundtrip.EditedGrout pins its sorts. */
let marker_term_parse = (s: string) =>
  strip_wrap(
    Haz3lcore.MakeTerm.from_zip_for_sem(
      Option.value_exn(Haz3lcore.MarkerParse.of_text(s, ~root=Exp)),
      ~root=Exp,
    ).
      term,
  );
let concave_marker_equivalent_test = (name: string, actual: string) =>
  test_case(name, `Quick, () => {
    alco_check(
      "Menhir parse matches MakeTerm parse (marker load path)",
      marker_term_parse(actual),
      Grammar.map_exp_annotation(
        _: IdTagged.IdTag.t => IdTagged.IdTag.temp(),
        Conversion.Exp.of_menhir_ast(
          Haz3lcore.FastParse.parse_program(actual),
        ),
      ),
    )
  });

let h = "\xe2\xa7\x96";
let concave_marker_tests = [
  /* Exp: looser than every operator, tighter than `;` and the
     structural bodies (Precedence.concave_grout = 34) */
  concave_marker_equivalent_test(
    "exp: among operators",
    "1 + 2 " ++ h ++ " 3 * 4",
  ),
  concave_marker_equivalent_test(
    "exp: after ||",
    "true || false " ++ h ++ " true",
  ),
  concave_marker_equivalent_test("exp: seq absorbs", "1; 2 " ++ h ++ " 3"),
  concave_marker_equivalent_test(
    "exp: let body absorbs",
    "let x = 1 in x " ++ h ++ " 2",
  ),
  concave_marker_equivalent_test(
    "exp: fun body absorbs",
    "fun x -> x " ++ h ++ " 1",
  ),
  concave_marker_equivalent_test(
    "exp: else absorbs",
    "if true then 1 else 2 " ++ h ++ " 3",
  ),
  concave_marker_equivalent_test(
    "exp: ascription tighter",
    "1 " ++ h ++ " 2 : Int",
  ),
  concave_marker_equivalent_test("exp: in a tuple", "(1 " ++ h ++ " 2, 3)"),
  concave_marker_equivalent_test(
    "exp: rule body absorbs",
    "case 1 | 1 => 2 " ++ h ++ " 3 end",
  ),
  concave_marker_equivalent_test(
    "exp: chain is flat",
    "1 " ++ h ++ " 2 " ++ h ++ " 3",
  ),
  concave_marker_equivalent_test(
    "exp: chain of four",
    "1 " ++ h ++ " 2 " ++ h ++ " 3 " ++ h ++ " 4",
  ),
  concave_marker_equivalent_test(
    "exp: chain in let body",
    "let x = 1 in x " ++ h ++ " 2 " ++ h ++ " 3",
  ),
  concave_marker_equivalent_test(
    "module: annotation before a gap",
    "module M : T " ++ h ++ " y = {} in 1",
  ),
  concave_marker_equivalent_test(
    "module: annotation before two gaps",
    "{ module M : T " ++ h ++ " () " ++ h ++ " y = {} }",
  ),
  concave_marker_equivalent_test(
    "module: a parenthesized gap stays inside the type",
    "module M : (T " ++ h ++ " U) = {} in 1",
  ),
  /* Pat (base-type keywords are constructor patterns, as in exp) */
  concave_marker_equivalent_test("pat: let", "let x " ++ h ++ " y = 1 in 2"),
  concave_marker_equivalent_test(
    "pat: keyword constructor",
    "let Bool = 1 in 2",
  ),
  /* An unparenthesized `x : Int ⧖ Bool` is the unpinned class above.
     Parenthesizing the ascription pins the pattern-level reading on
     both sides. A literal on the right is a pattern on both sides. */
  concave_marker_equivalent_test(
    "pat: parenthesized ascription, keyword constructor right",
    "let (x : Int) " ++ h ++ " Bool = 1 in 2",
  ),
  concave_marker_equivalent_test(
    "pat: parenthesized ascribed arrow, keyword constructor right",
    "let (x : Int -> Bool) " ++ h ++ " String = 1 in 2",
  ),
  concave_marker_equivalent_test(
    "pat: parenthesized annotated fun parameter, keyword constructor right",
    "fun (x : Int) " ++ h ++ " Bool -> x",
  ),
  concave_marker_equivalent_test(
    "pat: parenthesized annotated fun parameter, variable right",
    "fun (x : Int) " ++ h ++ " y -> x",
  ),
  concave_marker_equivalent_test(
    "pat: literal right of a type annotation (let)",
    "let x : Int " ++ h ++ " 1 = 1 in 2",
  ),
  concave_marker_equivalent_test(
    "pat: literal right of a type annotation (fun parameter)",
    "fun x : Int " ++ h ++ " 1 -> 2",
  ),
  concave_marker_equivalent_test(
    "pat: fun parameter, keyword constructor right",
    "fun x " ++ h ++ " Bool -> x",
  ),
  concave_marker_equivalent_test(
    "pat: cons tighter",
    "let x :: y " ++ h ++ " z = 1 in 2",
  ),
  concave_marker_equivalent_test(
    "pat: chain is flat",
    "let x " ++ h ++ " y " ++ h ++ " z = 1 in 2",
  ),
  concave_marker_equivalent_test(
    "pat: fun parameter",
    "fun x " ++ h ++ " y -> 1",
  ),
  concave_marker_equivalent_test(
    "pat: case rule",
    "case 1 | x " ++ h ++ " y => 2 end",
  ),
  concave_marker_equivalent_test(
    "pat: list element",
    "let [x " ++ h ++ " y] = 1 in 2",
  ),
  /* Typ: arrows and sums are tighter, binder bodies absorb */
  concave_marker_equivalent_test(
    "typ: alias",
    "type t = Int " ++ h ++ " Bool in 2",
  ),
  concave_marker_equivalent_test(
    "typ: arrow tighter (left)",
    "type t = Int -> Bool " ++ h ++ " String in 2",
  ),
  concave_marker_equivalent_test(
    "typ: arrow tighter (right)",
    "type t = Int " ++ h ++ " Bool -> String in 2",
  ),
  concave_marker_equivalent_test(
    "typ: sum tighter",
    "type t = A + B " ++ h ++ " C in 2",
  ),
  concave_marker_equivalent_test(
    "typ: poly body absorbs",
    "type t = poly a -> a " ++ h ++ " Int in 2",
  ),
  concave_marker_equivalent_test(
    "typ: poly body absorbs under an expression ascription",
    "x : A -> poly a -> a " ++ h ++ " Int",
  ),
  concave_marker_equivalent_test(
    "typ: rec body absorbs a chain under an expression ascription",
    "x : rec a -> a " ++ h ++ " Int " ++ h ++ " Bool",
  ),
  concave_marker_equivalent_test(
    "typ: chain is flat",
    "type t = Int " ++ h ++ " Bool " ++ h ++ " String in 2",
  ),
  concave_marker_equivalent_test(
    "typ: in parens under arrow",
    "let x : (Int " ++ h ++ " Bool) -> Int = 1 in 2",
  ),
  concave_marker_equivalent_test(
    "typ: in a tuple type",
    "let x : (Int " ++ h ++ " Bool, Int) = 1 in 2",
  ),
  /* TPat */
  concave_marker_equivalent_test(
    "tpat: alias binder",
    "type a " ++ h ++ " b = Int in 2",
  ),
  concave_marker_equivalent_test(
    "tpat: poly binder",
    "let f : poly a " ++ h ++ " b -> Int = 1 in 2",
  ),
];

/* Every way to write a label in each sort */
let label_tests =
  List.map(
    [
      {|(1, _=1)|},
      {|(?=1, 2)|},
      {|(_=1)|},
      {|f(_=1)|},
      {|f(?=1)|},
      {|A(a=1)|},
      {|let (_, _=x) = (1, 2) in x|},
      {|let (?=x) = 1 in x|},
      {|fun _=x -> x|},
      {|fun ?=x, y -> x|},
      {|case x | A(a=p) => p | A(_=p) => p | A(?=p) => p end|},
      {|case x | a=p => p | _=p => p end|},
      {|case x | a=p, b=q => p end|},
      {|type T = (?=Int, _=Int) in ()|},
      {|type T = + A(a=Int) + B(_=Int) + C(?=Int) in ()|},
      {|type P(T) = (a=T) in let x : P(b=Int) = 1 in x|},
      {|type P(T) = (a=T) in let x : P(_=Int) = (_=1) in x|},
      {|type P(T) = (a=T) in let x : P(?=Int) = (?=1) in x|},
      {|module M = { type P(T) = (a=T) } in let x : M.P(b=Int) = 1 in x|},
      {|let x : (abs T -> (a=T))(b=Int) = 1 in x|},
      {|type P(T) = (a=T) in fun x : P(b=Int) -> x|},
      {|type P(T) = (a=T) in fun x : P(_=Int) -> x|},
      {|fun x : (b=Int) -> x|},
    ],
    ~f=source =>
    menhir_maketerm_equivalent_test("Labels: " ++ source, source)
  )
  @ [
    menhir_maketerm_equivalent_test(
      "Deferred middle type argument",
      "type T = Triple(_, Int, _) in 1",
    ),
    /* The editor reads a second argument there, which is a hole. */
    gives_up_on_each_test(
      ~parse_error=true,
      "A comma after the only type argument",
      ["type J = Id(_,) in 1"],
    ),
    gives_up_on_each_test(
      ~parse_error=true,
      "A comma after the only type argument of an ascription",
      ["fun x : Id(Int,) -> x"],
    ),
    gives_up_on_each_test(
      ~parse_error=true,
      "A comma after the only element",
      ["(1,)"],
    ),
    gives_up_on_each_test(
      ~parse_error=true,
      "A comma after the only element of a pattern",
      ["fun (x,) -> x"],
    ),
    gives_up_on_each_test(
      ~parse_error=true,
      "A comma after the only element of a type",
      ["fun x : (Int,) -> x"],
    ),
    gives_up_on_each_test(
      ~parse_error=true,
      "A comma after the only argument of a constructor",
      ["type T = +C(Int,) in 1"],
    ),
    menhir_maketerm_equivalent_test(
      "Deferred type argument applied inline",
      "let r : Result(String, _)(Int) = ? in r",
    ),
    menhir_maketerm_equivalent_test(
      "Labeled type argument of a value",
      "(f@<a=Int>, f@<Int, a=Bool>)",
    ),
    menhir_maketerm_equivalent_test(
      "Deferred type argument beside a labeled one",
      "type T = F(_ = Int, _) in 1",
    ),
    menhir_maketerm_equivalent_test(
      "Explicitly unlabeled tuple type item",
      "let x : (_ = Int, a = Bool) = ? in x",
    ),
    menhir_maketerm_equivalent_test(
      "Labeled type arguments",
      {|let x : Either(a=Int, b=Bool) = L(3) in x|},
    ),
    menhir_maketerm_equivalent_test(
      "Explicitly unlabeled type argument",
      {|let x : Either(_ = Int, b=Bool) = L(3) in x|},
    ),
    menhir_maketerm_equivalent_test(
      "Labeled entries of a constructor's payload",
      {|type T = + C(a=Int, b=Bool) + D in 1|},
    ),
    menhir_maketerm_equivalent_test(
      "Module with bare empty hole and parameterized type aliases",
      "{ ?; type c(e, k, s) = String; type r(q) = Float }",
    ),
    /* Type-position-only keywords (`abs`, `poly`, `rec`) parse as ordinary
       variables and record labels in expressions and patterns on the
       Menhir fast path (no SLOW PARSE fallback). */
    menhir_maketerm_equivalent_test(
      "Type-position keyword abs as variable",
      {|let abs = 3 in abs + 5|},
    ),
    menhir_maketerm_equivalent_test(
      "Type-position keyword poly as variable",
      {|let poly = 3 in poly + 5|},
    ),
    menhir_maketerm_equivalent_test(
      "Type-position keyword rec as variable",
      {|let rec = 3 in rec + 5|},
    ),
    menhir_maketerm_equivalent_test(
      "Type-position keywords as record labels and dot access",
      {|let r = (abs = 1, poly = 2, rec = 3) in r.abs + r.poly + r.rec|},
    ),
    menhir_maketerm_equivalent_test(
      "Type-position keywords as labeled pattern and function param",
      {|let (abs = x, poly = y) = (abs = 1, poly = 2) in let f = fun (rec = z) -> x + y + z in f(rec = 3)|},
    ),
    menhir_maketerm_equivalent_test(
      "Calling unbound abs parses on Menhir fast path",
      {|abs(0 - 3)|},
    ),
    /* An ascription binds tighter than `-`. */
    menhir_maketerm_equivalent_test(
      "Subtract from ascription",
      "1 : Int - 2",
    ),
    menhir_maketerm_equivalent_test(
      "Subtract from ascription, in a module",
      "{ let x = 1 : Int - 2; x }",
    ),
    menhir_maketerm_equivalent_test(
      "A labeled deferral makes a partial application",
      {|f(a=_)|},
    ),
    menhir_maketerm_equivalent_test(
      "A labeled deferral among other arguments",
      {|f(1, a=_)|},
    ),
    menhir_maketerm_equivalent_test(
      "An integer label is an invalid label",
      {|(1="hello", 2)|},
    ),
    menhir_maketerm_equivalent_test(
      "An integer label in a pattern is an invalid label",
      {|let (1=x, b=y) = ? in x|},
    ),
    menhir_maketerm_equivalent_test(
      "An integer label in a type is an invalid label",
      {|let x : (1=Int, b=Int) = ? in x|},
    ),
    menhir_maketerm_equivalent_test(
      "A literal projected label is an invalid label",
      {|t.1|},
    ),
    menhir_maketerm_equivalent_test(
      "A base type name projected from a type is a label",
      {|let x : ((a=Int, b=Int)..Int) = ? in x|},
    ),
    test_case(
      "Invalid labels survive of_core",
      `Quick,
      () => {
        module G = Conversion.IndicatedG;
        let exp =
          G.Exp.tuple_entries([
            G.Exp.labeled'(G.Label.invalid("1"), G.Exp.int(1)),
            Unlabeled(
              G.Exp.asc(
                G.Exp.empty_hole(),
                G.Typ.prod_entries([
                  G.Typ.labeled'(G.Label.invalid("2"), G.Typ.int()),
                  Unlabeled(G.Typ.int()),
                ]),
              ),
            ),
            Unlabeled(
              G.Exp.fn(
                G.Pat.tuple_entries([
                  G.Pat.labeled'(G.Label.invalid("3"), G.Pat.var("x")),
                  Unlabeled(G.Pat.var("y")),
                ]),
                G.Exp.var("x"),
                None,
                None,
              ),
            ),
          ]);
        let temp = Grammar.map_exp_annotation(_ => IdTagged.IdTag.temp());
        alco_check(
          "of_menhir_ast(of_core(e)) is e",
          temp(exp),
          temp(Conversion.Exp.(of_menhir_ast(of_core(exp)))),
        );
      },
    ),
    menhir_maketerm_equivalent_test(
      "undefined projected as a label is an invalid label",
      {|t.undefined|},
    ),
    test_case(
      "A literal label in a pattern is an invalid label",
      `Quick,
      () => {
        let p =
          Conversion.Pat.of_menhir_ast(
            TuplePat([
              TupLabelPat(AtomPat(Bool(true)), VarPat("x")),
              VarPat("y"),
            ]),
          );
        check(
          Alcotest.(option(string)),
          "the literal as an invalid label",
          Some("true"),
          switch (p.term) {
          | Tuple([Labeled(_, { term: Invalid(s), _ }, _), _]) => Some(s)
          | _ => None
          },
        );
      },
    ),
    test_case(
      "A label of several terms prints back as a chain",
      `Quick,
      () => {
        module G = Conversion.IndicatedG;
        let exp =
          G.Exp.tuple_entries([
            G.Exp.labeled'(
              G.Label.multi_hole([
                Exp(G.Exp.var("a")),
                Exp(G.Exp.var("b")),
              ]),
              G.Exp.int(1),
            ),
            Unlabeled(G.Exp.int(2)),
          ]);
        check(
          Alcotest.bool,
          "a ⧖ b = 1",
          true,
          AST.equal_exp(
            Conversion.Exp.of_core(exp),
            TupleExp([
              TupLabel(
                BinHole(Var("a"), Var("b")),
                Atom(Int(Bigint.of_int(1))),
              ),
              Atom(Int(Bigint.of_int(2))),
            ]),
          ),
        );
      },
    ),
    test_case(
      "A label of several terms reads back with one item per term",
      `Quick,
      () => {
        module G = Conversion.IndicatedG;
        let exp =
          G.Exp.tuple_entries([
            G.Exp.labeled'(
              G.Label.multi_hole([
                Exp(G.Exp.var("a")),
                Exp(G.Exp.var("b")),
              ]),
              G.Exp.int(1),
            ),
            Unlabeled(G.Exp.int(2)),
          ]);
        let temp = e =>
          Grammar.map_exp_annotation(_ => IdTagged.IdTag.temp(), e);
        alco_check(
          "a ⧖ b = 1",
          temp(exp),
          temp(Conversion.Exp.of_menhir_ast(Conversion.Exp.of_core(exp))),
        );
      },
    ),
    test_case(
      "A type or pattern label of several terms reads back with one item per term",
      `Quick,
      () => {
        module G = Conversion.IndicatedG;
        let exp =
          G.Exp.fn(
            G.Pat.tuple_entries([
              G.Pat.labeled'(
                G.Label.multi_hole([
                  Pat(G.Pat.var("a")),
                  Pat(G.Pat.var("b")),
                ]),
                G.Pat.var("x"),
              ),
              Unlabeled(G.Pat.var("y")),
            ]),
            G.Exp.asc(
              G.Exp.empty_hole(),
              G.Typ.prod_entries([
                G.Typ.labeled'(
                  G.Label.multi_hole([
                    Typ(G.Typ.var("A")),
                    Typ(G.Typ.var("B")),
                  ]),
                  G.Typ.int(),
                ),
                Unlabeled(G.Typ.int()),
              ]),
            ),
            None,
            None,
          );
        let temp = Grammar.map_exp_annotation(_ => IdTagged.IdTag.temp());
        alco_check(
          "fun (a ⧖ b = x, y) -> ? : (A ⧖ B = Int, Int)",
          temp(exp),
          temp(Conversion.Exp.(of_menhir_ast(of_core(exp)))),
        );
      },
    ),
    test_case(
      "An indicated labeled entry is indicated at its =",
      `Quick,
      () => {
        let e =
          Conversion.Exp.of_menhir_ast(
            TupleExp([
              IndicationExp(
                TupLabel(Label("a"), Atom(Int(Bigint.of_int(1)))),
              ),
              Atom(Int(Bigint.of_int(2))),
            ]),
          );
        check(
          Alcotest.(list(bool)),
          "the = and nothing else in the entry",
          [true, false, false],
          switch (e.term) {
          | Tuple([Labeled(eq, l, v), _]) => [
              eq,
              l.annotation,
              v.annotation,
            ]
          | _ => fail("expected a labeled tuple")
          },
        );
      },
    ),
  ];

/* Deterministic version of "Menhir reads it back" for single generator
   terms. */
let menhir_ast_roundtrip_test = (name: string, exp: AST.exp) =>
  test_case(
    name,
    `Quick,
    () => {
      let to_core = e =>
        Grammar.map_exp_annotation(
          _ => IdTagged.IdTag.fresh(),
          Conversion.Exp.of_menhir_ast(e),
        );
      let core = to_core(exp);
      let serialized =
        Haz3lcore.Printer.of_segment(
          ~holes="?",
          Haz3lcore.ExpToSegment.exp_to_segment(
            ~ctx=Haz3lcore.ExpToSegment.in_scope_everywhere,
            ~settings=Haz3lcore.ExpToSegment.Settings.editable(~inline=true),
            core,
          ),
        );
      let parsed_core =
        to_core(Haz3lcore.FastParse.parse_program(serialized));
      if (!Printed.equal.exp(core, parsed_core)) {
        Alcotest.fail(
          "round-trip mismatch on `"
          ++ serialized
          ++ "`\ngenerated:\n"
          ++ Exp.show(core)
          ++ "\nreparsed:\n"
          ++ Exp.show(parsed_core),
        );
      };
    },
  );

/* What both parsers read, Menhir alone, and what a printed term reads back as,
   for the three suites at the end of the file. */
let (parse_cases, agreement_cases, read_back_cases) =
  Fresh.(
    Exp.(
      [
        full_parser_test("Integer Literal", int(8), "8"),
        full_parser_test(
          "Fun",
          fn(Pat.var("x"), var("x"), None, None),
          "fun x -> x",
        ),
        full_parser_test(
          "String Literal",
          string("Hello World"),
          {|"Hello World"|},
        ),
        full_parser_test("Bool Literal", bool(true), "true"),
        full_parser_test("Empty Hole", empty_hole(), "?"),
        full_parser_test("Var", var("x"), "x"),
        full_parser_test("Var with prime", var("x'"), "x'"),
        full_parser_test("Var with double prime", var("x''"), "x''"),
        full_parser_test(
          "Constructor with prime",
          constructor("Some'", None),
          "Some'",
        ),
        full_parser_test(
          "Type alias with prime",
          ty_alias(
            TPat.var("T'"),
            Typ.int(),
            let_(Pat.asc(Pat.var("x"), Typ.var("T'")), int(3), var("x")),
          ),
          "type T' = Int in let x : T' = 3 in x",
        ),
        full_parser_test("Parens", parens(var("y")), "(y)"),
        /* Value-level type abstraction: `typfun`. */
        full_parser_test(
          "typfun (value-level type abstraction)",
          typ_fun(TPat.var("a"), var("x"), None),
          "typfun a -> x",
        ),
        /* Type-level type function: `abs a -> body` builds a
           `TypAbs(a, body)` and is the prefix-binder spelling of
           `type T(a) = body`. */
        full_parser_test(
          "abs (type-level) used as alias body",
          ty_alias(
            TPat.var("T"),
            Typ.typ_abs(TPat.var("a"), Typ.var("a")),
            var("x"),
          ),
          "type T = abs a -> a in x",
        ),
        full_parser_test(
          "bin_op",
          bin_op(Int(Plus), int(4), int(5)),
          "4 + 5",
        ),
        full_parser_test(
          "Let",
          let_(Fresh.Pat.var("x"), int(5), var("x")),
          "let x = 5 in x",
        ),
        full_parser_test(
          "Let with an accented name",
          let_(Fresh.Pat.var("caf\xc3\xa9"), int(5), var("caf\xc3\xa9")),
          "let caf\xc3\xa9 = 5 in caf\xc3\xa9",
        ),
        full_parser_test(
          "Let with a CJK name",
          let_(
            Fresh.Pat.var("\xe6\x97\xa5\xe6\x9c\xac\xe8\xaa\x9e"),
            int(5),
            var("\xe6\x97\xa5\xe6\x9c\xac\xe8\xaa\x9e"),
          ),
          "let \xe6\x97\xa5\xe6\x9c\xac\xe8\xaa\x9e = 5 in \xe6\x97\xa5\xe6\x9c\xac\xe8\xaa\x9e",
        ),
        full_parser_test(
          "Emoji-led name is a variable",
          let_(
            Fresh.Pat.var("\xf0\x9f\x98\x80x"),
            int(5),
            var("\xf0\x9f\x98\x80x"),
          ),
          "let \xf0\x9f\x98\x80x = 5 in \xf0\x9f\x98\x80x",
        ),
        full_parser_test(
          "Operator adjacent to a Unicode name",
          bin_op(Int(Plus), var("caf\xc3\xa9"), int(1)),
          "caf\xc3\xa9 + 1",
        ),
        menhir_only_test(
          "Constructor with a trailing emoji",
          constructor("Foo\xf0\x9f\x98\x80", None),
          "Foo\xf0\x9f\x98\x80",
        ),
        full_parser_test("Tuple", tuple([int(4), int(5)]), "(4, 5)"),
        full_parser_test(
          "Match",
          match(
            int(4),
            [
              (Pat.int(1), string("hello")),
              (Pat.wild(), string("world")),
            ],
          ),
          {|case 4
       | 1 => "hello"
       | _ => "world"
      end|},
        ),
        full_parser_test(
          "If",
          if_(bool(true), int(8), int(6)),
          "if true then 8 else 6",
        ),
        test_case(
          "A marked type slot keeps its deferral",
          `Quick,
          () => {
            let slot = arg => {
              let text = "type t = T(" ++ arg ++ ") in x";
              let ast = Haz3lcore.FastParse.parse_program(text);
              switch (Conversion.Exp.of_menhir_ast(ast).term) {
              | TyAlias(_, ty, _) =>
                switch (Grammar.written(ty).term) {
                | TypParamAp(_, arg) => arg
                | _ => fail(text)
                }
              | _ => fail(text)
              };
            };
            switch (Grammar.written(slot("{{{_}}}"))) {
            | { term: Deferral, annotation: true } => ()
            | _ => fail("T({{{_}}}) should mark a deferral")
            };
            switch (Grammar.written(slot("(_)")).term) {
            | Parens(t)
                when
                  switch (Grammar.written(t).term) {
                  | Unknown(Hole(Invalid("_"))) => true
                  | _ => false
                  } =>
              ()
            | _ => fail("T((_)) should keep an invalid type in parentheses")
            };
          },
        ),
        test_case("A marked deferral keeps its indication", `Quick, () =>
          List.iter(["f({{{_}}})", "f(1, {{{_}}})"], ~f=text =>
            switch (
              Conversion.Exp.of_menhir_ast(
                Haz3lcore.FastParse.parse_program(text),
              ).
                term
            ) {
            | DeferredAp(_, args) =>
              switch (List.last_exn(args)) {
              | Unlabeled({ term: Deferral(InAp), annotation: true }) => ()
              | _ => fail(text)
              }
            | _ => fail(text)
            }
          )
        ),
        gives_up_on_each_test(
          "An unknown dynamic error goes to the editor",
          [{|<<1 ? `Foo`>>|}],
        ),
        test_case("Known dynamic errors convert", `Quick, () =>
          List.iter(
            InvalidOperationError.all,
            ~f=(error: InvalidOperationError.t) => {
              let text =
                "<<1 ? `"
                ++ Sexplib.Sexp.to_string(
                     InvalidOperationError.sexp_of_t(error),
                   )
                ++ "`>>";
              switch (
                Conversion.Exp.of_menhir_ast(
                  Haz3lcore.FastParse.parse_program(text),
                ).
                  term
              ) {
              | DynamicErrorHole(_, got) =>
                check(
                  Alcotest.bool,
                  text,
                  true,
                  InvalidOperationError.equal(error, got),
                )
              | _ => fail(text)
              };
            },
          )
        ),
        full_parser_test(
          "Deferred Ap",
          deferred_ap(var("x"), [deferral(InAp)]),
          "x(_)",
        ),
        full_parser_test(
          "Deferral inside and outside of an application's arguments",
          deferred_ap(
            var("x"),
            [deferral(InAp), tuple([deferral(OutsideAp), int(1)])],
          ),
          "x(_, (_, 1))",
        ),
        full_parser_test(
          "Cons",
          cons(
            ~ty=Language.Typ.unsettled,
            int(1),
            list_lit(~ty=Language.Typ.unsettled, []),
          ),
          "1 :: []",
        ),
        full_parser_test(
          "Unary minus binds tighter than ascription",
          asc(un_op(Int(Minus), var("x")), Typ.int()),
          "-x : Int",
        ),
        full_parser_test(
          "ListLit",
          list_lit(~ty=Language.Typ.unsettled, [int(1), int(2), int(3)]),
          "[1, 2, 3]",
        ),
        menhir_only_test("Unit", tuple([]), "()"),
        menhir_only_test("Constructor", constructor("A", None), "A"),
        menhir_only_test(
          "Constructor ascription",
          asc(constructor("A", None), Typ.int()),
          "A : Int",
        ),
        menhir_only_test(
          "Constructor of specific sum type",
          constructor("A", Some(Some(Typ.int()))),
          "A ~ Int",
        ),
        // TODO Fix for the tests below
        menhir_only_test(
          "Constructor with Type Variable",
          constructor("A", Some(Some(Typ.var("T")))),
          "A ~ T",
        ),
        full_parser_test(
          "Type Variable",
          let_(
            Pat.asc(Pat.var("x"), Typ.var("T")),
            empty_hole(),
            var("x"),
          ),
          "let x : T = ? in x",
        ),
        full_parser_test(
          "Type Alias",
          ty_alias(TPat.var("x"), Typ.int(), int(1)),
          "type x = Int in 1",
        ),
        /* A deferred argument slot, `R(String, _)`, is a `Deferral` in the
           argument group. */
        full_parser_test(
          "Deferred type argument",
          ty_alias(
            TPat.var("S"),
            Typ.typ_param_ap(
              Typ.var("R"),
              Typ.typ_tuple([Typ.string(), Typ.deferral()]),
            ),
            int(1),
          ),
          "type S = R(String, _) in 1",
        ),
        full_parser_test(
          "Deferred single type argument",
          ty_alias(
            TPat.var("B"),
            Typ.typ_param_ap(Typ.var("F"), Typ.deferral()),
            int(1),
          ),
          "type B = F(_) in 1",
        ),
        full_parser_test(
          "Parameterized type alias",
          ty_alias(
            TPat.param(TPat.var("Option"), [TPat.var("a")]),
            Typ.sum([
              Variant("None", ConstructorMap.empty_variant_ann, None),
              Variant(
                "Some",
                ConstructorMap.empty_variant_ann,
                Some(Typ.var("a")),
              ),
            ]),
            let_(
              Pat.asc(
                Pat.var("x"),
                Typ.typ_param_ap(Typ.var("Option"), Typ.int()),
              ),
              ap(Forward, constructor("Some", None), int(3)),
              var("x"),
            ),
          ),
          "type Option(a) = + None + Some(a) in let x : Option(Int) = Some(3) in x",
        ),
        full_parser_test(
          "Test",
          test(bin_op(Poly(Equals), int(3), int(3))),
          "test 3 == 3 end",
        ),
        full_parser_test(
          "Filter",
          filter(
            Filter({
              act: (Eval, All),
              pat: int(3),
            }),
            int(3),
          ),
          "eval 3 in 3" // TODO Use other filter commands
        ),
        full_parser_test(
          "List Concat",
          list_concat(
            ~ty=Language.Typ.unsettled,
            list_lit(~ty=Language.Typ.unsettled, [int(1), int(2)]),
            list_lit(~ty=Language.Typ.unsettled, [int(3), int(4)]),
          ),
          "[1, 2] @ [3, 4]",
        ),
        full_parser_test(
          "times and divide precendence",
          bin_op(
            Int(Divide),
            bin_op(Int(Times), int(1), int(2)),
            int(3),
          ),
          "1 * 2 / 3",
        ),
        full_parser_test(
          "plus and minus precendence",
          bin_op(Int(Plus), bin_op(Int(Minus), int(1), int(2)), int(3)),
          "1 - 2 + 3",
        ),
        full_parser_test(
          "Integer Ops",
          bin_op(
            Int(GreaterThanOrEqual),
            bin_op(
              Int(Minus),
              bin_op(Int(Plus), un_op(Int(Minus), int(1)), int(2)),
              bin_op(
                Int(Times),
                bin_op(Int(Divide), int(3), int(4)),
                bin_op(Int(Power), int(5), int(6)),
              ),
            ),
            int(8),
          ),
          "-1 + 2 - 3 / 4 * 5 ** 6 >= 8",
        ),
        full_parser_test("Float", float(1.), "1."),
        full_parser_test(
          "Float Ops",
          bin_op(
            Float(LessThan),
            bin_op(
              Float(Minus),
              float(2.),
              bin_op(
                Float(Times),
                bin_op(Float(Divide), float(3.), float(4.)),
                bin_op(Float(Power), float(5.), float(6.)),
              ),
            ),
            float(8.),
          ),
          "2. -. 3. /. 4. *. 5. **. 6. <. 8.",
        ),
        full_parser_test(
          "Let binding with type ascription",
          let_(Pat.asc(Pat.var("x"), Typ.int()), int(5), var("x")),
          "let (x: Int) = 5 in x",
        ),
        menhir_only_test(
          "named_function",
          fn(
            Pat.var("x"),
            bin_op(Int(Plus), var("x"), int(5)),
            None,
            Some("f"),
          ),
          "named_fun f x -> x + 5",
        ),
        full_parser_test(
          "basic sum type",
          let_(
            Pat.asc(
              Pat.var("x"),
              Typ.sum([
                Variant("A", ConstructorMap.empty_variant_ann, None),
                Variant("B", ConstructorMap.empty_variant_ann, None),
                Variant(
                  "C",
                  ConstructorMap.empty_variant_ann,
                  Some(Typ.int()),
                ),
              ]),
            ),
            ap(Forward, constructor("C", None), int(7)),
            var("x"),
          ),
          "let x : +A +B +C(Int) = C(7) in x",
        ),
        full_parser_test(
          "Type Hole in arrow ascription",
          fn(
            Pat.asc(
              Pat.var("b"),
              Typ.(
                parens(
                  arrow(
                    unknown(TypeProvenance.hole(EmptyHole)),
                    unknown(TypeProvenance.hole(EmptyHole)),
                  ),
                )
              ),
            ),
            empty_hole(),
            None,
            None,
          ),
          "fun (b : ? -> ?) -> ?",
        ),
        full_parser_test(
          "multiargument function",
          ap(Forward, var("f"), tuple([int(1), int(2)])),
          "f(1, 2)",
        ),
        /* Singleton labeled tuple type: source parens are explicit
           (ParenTyp) and a lone labeled entry is still a product —
           asc(x, parens(prod([a=Int]))), MakeTerm parity. */
        menhir_only_test(
          "Singleton labeled tuple type",
          Fresh.Exp.(
            let_(
              Fresh.Pat.(
                asc(
                  var("x"),
                  Fresh.Typ.(parens(prod_entries([labeled("a", int())]))),
                )
              ),
              int(1),
              var("x"),
            )
          ),
          {|let x : (a=Int) = 1 in x|},
        ),
        /* H.2 fix: capitalized name on RHS of dot converts to label */
        menhir_only_test(
          "Capitalized name in dot RHS",
          Fresh.Exp.(dot(var("m"), Label.label("X"))),
          {|m.X|},
        ),
      ],
      [
        /* Grammar gap fills 2026-08-06: multi-param fun, fun-level type
           ascription (arrow types need parens), single-caret livelits.
           Equivalence against MakeTerm is the contract that matters. */
        menhir_maketerm_equivalent_test(
          "multi-param fun",
          "fun a, b -> a + b",
        ),
        /* An application pattern's one labeled argument, written as the
           printer writes it: in the application's parentheses. */
        menhir_maketerm_equivalent_test(
          "ap pattern with a labeled argument",
          "case x | A(y=z) => z end",
        ),
        menhir_maketerm_equivalent_test(
          "ap pattern with an explicitly unlabeled argument",
          "case x | A(_=z) => z end",
        ),
        menhir_maketerm_equivalent_test(
          "fun parameter applied to a labeled argument",
          "fun f(y=z) -> z",
        ),
        menhir_maketerm_equivalent_test("projection from `_`", "_.a"),
        menhir_maketerm_equivalent_test(
          "any atomic type after a fun parameter",
          "fun x : Void, y : ^o^, z : `a`, w : _ -> 1",
        ),
        gives_up_on_each_test(
          "a list type ending in a comma",
          ["type t = [Int,] in 1"],
        ),
        gives_up_on_each_test(
          "a leading plus after an expression ascription",
          ["x : + A + B"],
        ),
        gives_up_on_each_test(
          "a leading plus after an expression ascription's arrow",
          ["x : A -> + B"],
        ),
        menhir_maketerm_equivalent_test(
          "sum tighter than an arrow",
          "type t = A + B -> C + D in 1",
        ),
        menhir_maketerm_equivalent_test(
          "sum with a leading plus, then an arrow",
          "type t = + A + B -> C in 1",
        ),
        menhir_maketerm_equivalent_test(
          "sum tighter than a type extension",
          "type t = A + B ... C in 1",
        ),
        menhir_maketerm_equivalent_test(
          "sum tighter than a type projection",
          "type t = C + A.b in 1",
        ),
        menhir_maketerm_equivalent_test(
          "sum ending in a binder type",
          "type t = A + rec t -> B + C(t) in 1",
        ),
        agrees_on_each_test(
          "`-` after an expression's bare ascription",
          [
            "x : A - 1",
            "x : A -> B - 1",
            "-x : A - 1",
            "if a then b else x : A - 1",
          ],
        ),
        /* The application belongs to the ascribed type. A path can
           still be missing its final dot and type member. */
        agrees_on_each_test(
          "path arguments in a bare ascription",
          [
            "x : A(1)",
            /* A(a=1) applies A to the one labeled entry with literal
               path 1. A(1, 2) supplies two literal paths to A. */
            "x : A(a=1)",
            "x : A(_=1)",
            "x : A(a=1, b=2)",
            "x : A(1, 2)",
            "x : A(a=B.x)",
            "x : A(a=1, b=2).T",
            "x : Int(1)",
            "x : A@<B>",
            "x : A -> B(1)",
            "x : A -> B@<C>",
            "x : A : B(1)",
            "1 + x : A(1)",
            "fun y -> x : A(1)",
            "let x : Int(1) = 1 in 2",
            "let x : F(A).T = 1 in 2",
            "fun y : F@<B>(A).T -> y",
          ],
        ),
        gives_up_on_each_test(
          "an expression argument after a bare ascription",
          ["x : A()", "x : A -> B()", "let x : A() = 1 in 2"],
        ),
        gives_up_on_each_test(
          "an operator after an ascription's binder type or leading-plus sum",
          [
            "x : poly t -> t + 1",
            "x : rec t -> t :: y",
            "x : A -> poly t -> t; 1",
            "x : poly t -> t : A",
            "x : poly t -> t @ y",
            "x : poly t -> t |> y",
            "let x : rec t -> t :: y = 1 in 2",
            "let x : + A :: y = 1 in 2",
            "fun x : poly t -> t :: y -> 2",
            "module M : poly t -> t : A = 1 in 2",
          ],
        ),
        /* The editor makes a hole of several pieces of these, or ends the
           ascription. */
        gives_up_on_each_test(
          "a type operator after an invalid token",
          [
            "x : ^o^ -> C",
            "x : A -> ^o^ -> C",
            "x : ^o^ . C",
            "x : ^o^ ... C",
            "x : poly t -> ^o^ -> C",
            "let x : ^o^ -> C = 1 in 2",
            "let x : ^o^ . C = 1 in 2",
            "let x : ^o^ + C = 1 in 2",
            "let x : A + ^o^ + C = 1 in 2",
            "let x : A + ^o^ -> C = 1 in 2",
            "case 1 | x : ^o^ -> C => 2 end",
            "module M : ^o^ -> C = 1 in 2",
            "{ type t = ^o^ -> C }",
            "{ type t = ^o^ + C }",
            "let x : { type t = ^o^ -> C } = 1 in 2",
          ],
        ),
        gives_up_on_each_test(
          "a later hole still sees an earlier ascription",
          [
            "x : A ⧖ y ⧖ (x)",
            "let x : ^o^ ⧖ 1 ⧖ y = 1 in x",
            "fun x : ^o^ ⧖ 1 ⧖ y -> x",
          ],
        ),
        gives_up_on_each_test(
          "a hole after an invalid token in a type",
          [
            "let x : ^o^ ⧖ C = 1 in 2",
            "let (x : ^o^ ⧖ C) = 1 in 2",
            "let x : + ^o^ ⧖ C = 1 in 2",
            "let x : A + ^o^ ⧖ C = 1 in 2",
            "let x : rec t -> ^o^ ⧖ C = 1 in 2",
            "case 1 | x : ^o^ ⧖ C => 2 end",
            "fun x : ^o^ ⧖ C -> 1",
            "module M : ^o^ ⧖ C = 1 in 2",
            "{ type t = ^o^ ⧖ C }",
            "x : rec t -> ^o^ ⧖ C",
          ],
        ),
        /* Here the editor reads the token as a type, but Menhir's type grammar
           is the same as in the cases above. */
        gives_up_on_each_test(
          "a type operator after an invalid token in an enclosed type",
          ["x : (^o^ -> C)", "type t = ^o^ + C in 1"],
        ),
        agrees_on_each_test(
          "an invalid token last in a type or in parentheses",
          [
            "x : ^o^",
            "x : A -> ^o^",
            "x : (^o^) -> C",
            "x : ^o^ + 1",
            "let x : A -> (^o^) -> C = 1 in 2",
            "let x : A + ^o^ = 1 in 2",
            "let x : ^o^ :: y = 1 in 2",
            "fun x : ^o^ -> 1",
            "module M : (^o^) -> C = 1 in 2",
            "{ type t = (^o^) + C }",
          ],
        ),
        /* The editor ends a hint at the next `test`, wherever it stands. */
        gives_up_on_each_test(
          "a test in a hint",
          [
            "hint (test 1 end) test 2 end",
            "hint [test 1 end] test 2 end",
            "hint [0, (test 1 end)] test 2 end",
            "hint test 1 end test 2 end",
            "hint 0 + test 1 end test 2 end",
            "hint {let x = test 1 end} test 2 end",
            "hint (theorem t = test 1 end in 0) test 2 end",
            "hint (hint (test 1 end) test 2 end) test 3 end",
            /* The second `test` goes to the outer hint. */
            "hint (hint 0 test (test 1 end) end) test 2 end",
          ],
        ),
        agrees_on_each_test(
          "a hint with a hinted test in it, and tests in a tested expression",
          [
            "hint (hint 0 test 1 end) test 2 end",
            "hint [hint 0 test 1 end] test 2 end",
            "hint hint 0 test 1 end test 2 end",
            "hint 0 test test 1 end end",
            "hint 0 test (test 1 end) end",
            "hint 0 test hint 1 test 2 end end",
            "hint 0 test 1 end; test 2 end",
          ],
        ),
        /* What does end a bare ascription, and what an argument may follow. */
        agrees_on_each_test(
          "operators after an expression's bare ascription",
          List.map(
            ~f=op => "x : A -> B " ++ op ++ " y",
            String.split(
              ~on=' ',
              "+ * / ** < <= > >= +. -. *. /. **. <. <=. >. >=. ==. !=. "
              ++ "== != ++ && || |> @ :: ; : ...",
            ),
          ),
        ),
        agrees_on_each_test(
          "an argument or `-` after a parenthesized ascription",
          [
            "(x : A)(1)",
            "(x : A)()",
            "(x : A)@<B>",
            "(x : A) - 1",
            "x : (poly t -> t) + 1",
            "let (x : A) :: y = 1 in 2",
          ],
        ),
        agrees_on_each_test(
          "`()` applies a projection",
          ["a.b()", "a.b.c()", "1 + a.b().c", "a.b () :: d"],
        ),
        agrees_on_each_test(
          "an ascribed expression as a module's member",
          [
            "{ let y = 1; x : A }",
            "{ `x`:x }",
            "{ x:Int -> Int; ?:(a=Int) }",
            "{ f(x):Int:Int }",
          ],
        ),
        agrees_on_each_test(
          "a type function applied",
          [
            "x : a(y, z)",
            "x : A -> B(c) -> D",
            "x : M.T(y)..z",
            "let x : Int(y) = 1 in 2",
            "case 1 | x : Int(y) => 2 end",
            "fun (x : Int(y, z)) -> 2",
            "fun x : T(y) -> 1",
            "fun x : M.T(y)(z) -> 1",
            "type t = + A(Int) -> B in 1",
            "type t = A(Int, _) + b(Int) + (A)(Int) in 1",
          ],
        ),
        gives_up_on_each_test(
          "`()` after a fun parameter's bare ascription",
          ["fun x : T() -> 1"],
        ),
        menhir_maketerm_equivalent_test(
          "fun parameter applied to several arguments",
          "fun P(x, y) :: t, Q(a=b, _=c)(d) : T -> x",
        ),
        menhir_maketerm_equivalent_test(
          "a labeled bare tuple at a let",
          "let a, b = x=1, 2 in a",
        ),
        menhir_maketerm_equivalent_test(
          "a module's last member a hole",
          "let m = {\n  let a = 1;\n  ?\n} in m",
        ),
        /* Gap fill 2026-08-14: ascribed unit parameter (UNIT lives at the
           funPat level, which had no ascription production). */
        menhir_maketerm_equivalent_test(
          "ascribed unit fun param",
          "fun () : () -> 1",
        ),
        menhir_maketerm_equivalent_test(
          "ascribed unit fun param, parenthesized type",
          "fun () : (()) -> 2",
        ),
        agrees_on_each_test(
          "a lone labeled fun parameter",
          [
            "fun a=x -> x",
            "fun a=x : Int -> x",
            "fun a=P(b=x) :: y -> x",
            "fix a=x -> x",
            "forall a=x -> x",
          ],
        ),
        menhir_maketerm_equivalent_test(
          "multi-param fun three",
          "fun nodes, x, y -> nodes + x + y",
        ),
        menhir_maketerm_equivalent_test(
          "fun with tuple ascription",
          "fun (m, a) : (Int, Bool) -> m",
        ),
        menhir_maketerm_equivalent_test(
          "fun with bare ascription",
          "fun a : Int -> a",
        ),
        menhir_maketerm_equivalent_test(
          "fun with parenthesized arrow ascription",
          "fun f : (Int -> Int) -> f(1)",
        ),
        menhir_maketerm_equivalent_test(
          "multi-param fun with ascription",
          "fun a, b : (Int, Int) -> a",
        ),
        test_case(
          "Type extension next to an arrow or another extension",
          `Quick,
          () => {
            let a = Typ.var("A");
            let b = Typ.var("B");
            let c = Typ.var("C");
            List.iter(
              Typ.[
                prod_extension(prod_extension(a, b), c),
                prod_extension(a, prod_extension(b, c)),
                prod_extension(arrow(a, b), c),
                prod_extension(a, arrow(b, c)),
              ],
              ~f=t =>
              check_printed_term(ty_alias(TPat.var("R"), t, int(1)))
            );
          },
        ),
        test_case(
          "Singleton fields in applications and constructor arguments",
          `Quick,
          () => {
            let payload = Typ.(prod_entries([labeled("a", int())]));
            let ann = ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ());
            let t =
              Typ.sum([ConstructorMap.Variant("C", ann, Some(payload))]);
            check_printed_term(ty_alias(TPat.var("R"), t, int(1)));
            let arg = Pat.(tuple_entries([labeled("a", var("x"))]));
            let p = Pat.(ap(constructor("C", None), arg));
            check_printed_term(fn(p, var("x"), None, None));
            let field =
              labeled'(
                IdTagged.FreshGrammar.Label.explicit_non_label(),
                int(1),
              );
            check_printed_term(
              ap(Forward, var("f"), tuple_entries([field])),
            );
            check(
              Alcotest.string,
              "synthesized unlabeled field",
              "f(_=1)",
              print_exp(ap(Forward, var("f"), tuple([int(1)]))),
            );
            check(
              Alcotest.string,
              "ordinary named argument",
              "f(x=1)",
              print_exp(
                ap(
                  Forward,
                  var("f"),
                  tuple_entries([labeled("x", int(1))]),
                ),
              ),
            );
          },
        ),
        test_case(
          "Chained type projections bind to the left",
          `Quick,
          () => {
            let t =
              Typ.(
                prod_projection(
                  prod_projection(
                    var("A"),
                    IdTagged.FreshGrammar.Label.label("b"),
                  ),
                  Label.label("c"),
                )
              );
            let e = ty_alias(TPat.var("R"), t, int(1));
            check(
              Alcotest.string,
              "projection",
              "type R = A..b..c in 1",
              print_exp(e),
            );
            check_printed_term(e);
          },
        ),
        /* () is an atomic pattern (editor parity); these pin positions the
           old hand-split grammar missed (MenhirFuzz seed-42 found the
           cons-chain one; the comma-element one fell out of the general fix) */
        menhir_maketerm_equivalent_test(
          "Unit as fun comma-element (first)",
          "fun (), x -> x",
        ),
        menhir_maketerm_equivalent_test(
          "Unit as fun comma-element (last)",
          "fun x, () -> x",
        ),
        menhir_maketerm_equivalent_test(
          "Unit constructor argument pattern",
          "case A(()) | A(()) => 1 end",
        ),
        menhir_maketerm_equivalent_test(
          "Unit as fun cons-pattern tail",
          "fun x :: () -> 1",
        ),
        menhir_maketerm_equivalent_test(
          "Unit as fun cons-pattern head",
          "fun () :: y -> 1",
        ),
        menhir_maketerm_equivalent_test(
          "Unit cons unit fun parameter",
          "fun () :: () -> 1",
        ),
        menhir_maketerm_equivalent_test(
          "Hole cons unit fun parameter (fuzz counterexample)",
          "fun ?:: () -> case 6.904152 end",
        ),
        menhir_maketerm_equivalent_test(
          "Unit mid cons chain",
          "fun x :: () :: y -> 1",
        ),
        /* Ascription binds to the cons element in both parsers. */
        menhir_maketerm_equivalent_test(
          "Ascribed cons-chain parameter (element vs chain binding)",
          "fun x :: y : [T] -> 1",
        ),
        menhir_maketerm_equivalent_test(
          "all base types parse (incl. SInt/Nat)",
          "(1 : Int, 1 : SInt, 1 : Nat, 1.0 : Float, true : Bool, \"s\" : String)",
        ),
        menhir_maketerm_equivalent_test("Fold Projector Exp", "^^fold(1)"),
        menhir_maketerm_equivalent_test(
          "Fold Projector Typ",
          "type foo = ^^fold(Int) in 3",
        ),
        menhir_maketerm_equivalent_test(
          "Fold Projector Pat",
          "let ^^fold(x) = 3 in x",
        ),
        menhir_maketerm_equivalent_test(
          "Empty Type Hole",
          "let g: ? = 7 in g",
        ),
        menhir_maketerm_equivalent_test(
          "Pattern with type ascription",
          "fun (b : Bool) -> b",
        ),
        menhir_maketerm_equivalent_test(
          "partial sum type",
          "type Partial = +Ok(?) + ? in ?",
        ),
        menhir_maketerm_equivalent_test(
          "Function with type variable",
          "fun (x : a) -> x",
        ),
        menhir_maketerm_equivalent_test(
          "Sequence addition precedence",
          "1+2;3",
        ),
        menhir_maketerm_equivalent_test(
          "And app precedence",
          "exp_equal(e1, e3) && exp_equal(e2, e4)",
        ),
        menhir_maketerm_equivalent_test(
          "Negation precedence with multiplication",
          "-num*1",
        ),
        negative_pattern_test("fun -5 -> 1"),
        negative_pattern_test("fun -5:Int -> 1"),
        negative_pattern_test("fun (-5):Int -> 1"),
        negative_pattern_test("fun (-5):(Int) -> 1"),
        negative_pattern_test("fun -0.:Float -> 1"),
        negative_pattern_test("fun (-0.):(Float) -> 1"),
        negative_pattern_test("fun (-5)(x) -> 1"),
        negative_pattern_test("fun (-0)(x) -> 1"),
        negative_pattern_test("fun 0(x) -> 1"),
        negative_pattern_test("let (-5, - 1) = 1 in 2"),
        negative_pattern_test("case [1] | -1 :: x => 1 | [-2, -0] => 2 end"),
        negative_pattern_test("case 1. | -0. => 1 | C(-2.5) => 2 end"),
        test_case(
          "A minus before an applied pattern is no literal", `Quick, () =>
          List.iter(
            [
              "fun -5(x) -> 1",
              "fun -0(x) -> 1",
              "fun -0() -> 1",
              "fun -0(x,y) -> 1",
              "fun -0.() -> 1",
              "case 1 | x :: -5(y, z) => 1 end",
            ],
            ~f=text =>
            Alcotest.check(
              Alcotest.bool,
              text ++ " is left to the editor's parser",
              true,
              switch (Haz3lcore.FastParse.parse_program(text)) {
              | _ => false
              | exception (Failure(_)) => true
              },
            )
          )
        ),
        menhir_maketerm_equivalent_test(
          "Concatenation association",
          "1::2::3::[]",
        ),
        menhir_maketerm_equivalent_test(
          "and less than precedence",
          "true && 23 < int_of_float(51.00)" // TODO This looks like a bug in MakeTerm
        ),
        menhir_maketerm_equivalent_test(
          "Singleton labeled tuple",
          {|(h = 1)|},
        ),
        menhir_maketerm_equivalent_test(
          "Multi-element labeled tuple",
          {|(a = 1, b = 2)|},
        ),
        menhir_maketerm_equivalent_test(
          "Labeled tuple with float and constructor",
          {|(g = 59.563699, p = Bjq)|},
        ),
        menhir_maketerm_equivalent_test(
          "Three-element labeled tuple",
          {|(a = 1, b = 2, c = 3)|},
        ),
        menhir_maketerm_equivalent_test(
          "Labeled tuple with type alias (parenthesized)",
          {|(a=(type i = () in 0), 0)|},
        ),
        menhir_maketerm_equivalent_test(
          "Type alias standalone",
          {|type i = () in 0|},
        ),
        menhir_maketerm_equivalent_test(
          ~speed_level=`Slow,
          "Altered Documentation Buffer: Basic Reference",
          {|
let empty_hole = ? in

let non_empty_hole : Int = true in

let bool: Bool = true in
let operators = !true && false || true in
let conditional = if !true then 1 else 2 in

let num: Int = 1 in
let arithmetic = -num*1 + 2/3 - 4**5 in
let comparison =
  (0 == 0, 0 < 1, 1 <= 1, 2 > 1, 1 >= 1)
in

let float: Float = 0.1 in
let arithmetic = 0. *. 1. +. 2. /. 3. -. 4. **. 5. in
let comparison =
  (0. ==. 0., 0. <. 1., 1. <=. 1., 2. >. 1., 1. >=. 1.)
in

let string = "Hello, world!" in
let concatenation  = string ++ " Goodbye." in
let comparison = string== "Hello, world!" in

let tuple : (Int, Bool, (Bool, Int)) =
(1, true, (false, 3)) in
let (a, b, (c, d)) = tuple in

let y : (Int, Int, Int) -> Int =
fun (m, x, b) -> m * x + b in

let double_recursively : Int -> Int =
  fun n ->
    if n == 0
    then 0
    else double_recursively(n - 1) + 2
in

let (even : Int -> Bool, odd : Int -> Bool) =
  (fun n -> if n == 0 then true else odd(n - 1),
  fun n -> if n == 0 then false else even(n - 1))
in

let empty_list : [Int] = [] in
let non_empty_list : [Int] = 1::2::3::[] in
let list_literals : [Int] = [1, 2, 3] in
let length : [Int] -> Int =
  fun xs ->
    case xs
      | [] => 0
      | hd::tl => 1 + length(tl)
    end
in
let has_at_least_two_elements : [Int] -> Bool =
  fun xs ->
    case xs
      | [] => false
      | hd::[] => false
      | a::b::[] => true
    end
in

type Exp =
  + Var(String)
  + Lam(String, Exp)
+ Ap(Exp, Exp) in
let exp_equal: (Exp, Exp) -> Bool =
  fun es ->
    case es
      | (Var(x), Var(y)) => x== y
      | (Lam((x1, e1)), Lam((x2, e2))) => x1== x2 && exp_equal(e1, e2)
      | (Ap((e1, e2)), Ap((e3, e4))) => exp_equal(e1, e3) && exp_equal(e2, e4)
      | _ => false
    end
in

let poly_id: (poly a -> (a -> a)) =
  (typfun a -> (fun (x : a) -> x))
in
let apply_both:
poly a -> poly b -> (poly c -> c -> c) -> ((a, b) -> (a, b)) =
  typfun a -> typfun b ->
    fun (f : poly c -> (c -> c)) ->
      fun ((x, y) : (a, b)) -> (f@<a>(x), f@<b>(y))
in
let list_length: poly a -> ([a] -> Int) =
  typfun a -> fun (l : [a]) ->
    case l
      | [] => 0
      | hd::tl => 1 + list_length@<a>(tl)
    end
in

test 2 + 2 == 4 end;
test 3 + 3 == 6 end;
test 2 + 2 == 5 end;

2 + 2
    |},
        ),
        menhir_maketerm_equivalent_test(
          ~speed_level=`Slow,
          "Altered Documentation Buffer: Projectors",
          {|
let fold = (((((((((((()))))))))))) in
let folds: (Int -> Bool) = ? in
let guard: Bool = true in
let phase: Int = 44 in
let float: Float = 79.00 in
let (a:Int, f: Float) = (true, 28) in
let _ = "" in
let __ = "" in
let ___ = "a" in
let ____ = "shift" in
let _____ = "malicious" in
let ______ = "a shift   malicious" in
let box: Int = "malicious" in
if true && (23 < int_of_float(51.00))
then ______ else "its: " ++ box    |},
        ),
        menhir_maketerm_equivalent_test(
          ~speed_level=`Slow,
          "Altered Documentation Buffer: Types & Static Errors",
          {|
let _ = unbound in
let Undefined = Undefined in
let true = 2 in

let ? = if true then 1 else 1. in
let _ = if true then 1 else 1. in
let _: ? = if true then 1 else 1. in
let _: Int = if true then 1 else 1. in
let _: Fake = if true then 1 else true in
let (_, _) = if true then 1 else 1. in
let (_, _) = ((if true then 1 else 1.),?)    in
let (_: ?, _) = ((if true then 1 else 1.),?)    in
let [_] = [(if true then 1 else 1.)] in
let [_] = (if true then 1 else 1.) in

(?)(if true then 1 else 1.);
1(if true then 1 else 1.);
(1)(if true then 1 else 1.);
(fun ? -> ?)(if true then 1 else 1.);
(fun _ -> ?)(if true then 1 else 1.);
(fun (_: ?) -> ?)(if true then 1 else 1.);
(fun (_: Int) -> ?)(if true then 1 else 1.);

let _ = fun x -> if true then 1 else 1. in
let _: ? = fun x -> if true then 1 else 1. in
let _: ? -> ?  = fun x -> if true then 1 else 1. in
let _: ? -> Int = fun x -> if true then 1 else 1. in
let _: ? -> [?] = fun x -> if true then 1 else 1. in

(?)::[(if true then 1 else 1.)];
1::[(if true then 1 else 1.)];
(1, 1)::[(if true then 1 else 1.)];

let ? = [1, 1., true] in
let _ = [1, 1., true] in
let _: ? = [1, 1., true] in
let _: [?] = [1, 1., true] in
let _: [Int] = [1, 1., true] in

let _: [Int] = 1::[2] in
let _: [Int] = 1.0::[2] in
let _: [Int] = 1::[2.0] in
"BYE"
|},
        ),
        menhir_maketerm_equivalent_test(
          ~speed_level=`Slow,
          "Altered Documentation Buffer: adt dynamics",
          {|
type Exp =
  + Var(String)
  + Lam(String, Exp)
  + Ap(Exp, Exp) in

let exp_equal: (Exp, Exp) -> Bool =
  fun es ->
    case es
      | (Var(x), Var(y)) => x== y
      | (Lam((x1, e1)), Lam((x2, e2))) => x1== x2 && exp_equal(e1, e2)
      | (Ap((e1, e2)), Ap((e3, e4))) => exp_equal(e1, e3) && exp_equal(e2, e4)
      | _ => false end in

let subst: (Exp, String, Exp) -> Exp=
  fun (v, name, f) ->
    case f
      | Var(n) =>
        (if n== name then v else f)
      | Lam((x, body)) =>
        Lam(x, subst(v,name, body))
      | Ap((e1,e2)) =>
  Ap(subst(v, name, e1), subst(v, name, e2)) end in

type Result =
  + Error(String)
  + Ok(Exp)
in

let result_equal: (Result, Result) -> Bool =
  fun rs ->
    case rs
      | (Ok(e1), Ok(e2)) => exp_equal(e1, e2)
      | (Error(e1), Error(e2)) => e1== e2
| _ => false end in

let go: Exp -> Result =
  fun f ->
    case f
      | Var(n) => Error("Free Variable")
      | Lam((x, body)) => Ok(Lam(x, body))
      | Ap((e1,e2)) =>
      case go(e1)
        | Ok(Lam((x, body)))=>
        case go(e2)
          | Error(err) => Error(err)
        | Ok(arg) => go(subst(arg, x, body)) end
| _ => Error("Not a Function") end end in

test result_equal(
  go(Var("yo")),
Error("Free Variable")) end;

test result_equal(
  go(Ap(Var("no"), Lam("bro", Var("bro")))),
Error("Not a Function")) end;

test result_equal(
  go(Lam("yo", Var("yo"))),
Ok(Lam("yo", Var("yo")))) end;

test result_equal(
  go(Ap(Lam("yo", Var("yo")), Lam("bro", Var("bro")))),
Ok(Lam("bro", Var("bro")))) end
|},
        ),
        menhir_maketerm_equivalent_test(
          // Variable names are renamed due to lexing overtaking e, t, p, and tp
          ~speed_level=`Slow,
          "Altered Documentation Buffer: Polymorphism",
          {|let id = typfun A -> (fun (x : A) -> x) in
let ex1 = id@<Int>(1) in
let const : poly A -> (poly B -> (A -> B -> A)) =
typfun A -> (typfun B -> (fun x -> fun y -> x)) in
let ex2 = const@<Int>@<String>(2)("Hello World") in
let apply_both : poly A -> poly B -> (poly D -> D -> D) -> (A , B) -> (A , B) =
typfun A -> typfun B -> fun f -> fun (x, y) -> (f@<A>(x), f@<B>(y)) in
let ex3 = apply_both@<Int>@<String>(id)(3, "Hello World") in
let emptylist : poly A -> [A] = typfun A -> [] in
let map : poly A -> poly B -> (A -> B) -> ([A] -> [B]) =
  typfun A -> typfun B -> fun (f : (A -> B)) -> fun (l : [A]) ->
    case l
      | (h :: a) => f(h) :: map@<A>@<B>(f)(a)
      | _ => emptylist@<B>
end in
let ex4 = map@<Int>@<String>(string_of_int)([1,2,3]) in
type MyList = rec A -> (+Nil + Cons(Int, A)) in
let x : MyList = Cons(1, Cons(2, Cons(3, Nil))) in
type MyList2 = +Nil + Cons(Int, MyList2) in
type Broken = Int -> (+HasInt(Int) + HasMore(Int, Broken)) in
let list_of_mylist : (MyList -> [Int]) = fun (myl : MyList) ->
  case myl
    | Nil => []
    | Cons((h, a)) => h :: list_of_mylist(a)
end in
let ex5 = list_of_mylist(x) in
(ex1, ex2, ex3, ex4, ex5)
    |},
        ),
        menhir_maketerm_equivalent_test(
          "Prefixed keyword parses",
          {|let ? = ina in ?|},
        ),
        menhir_maketerm_equivalent_test(
          "Sum type messed up in make term",
          {|type ? = rec ? -> + Aramj -> Bool in ?|},
        ),
        menhir_maketerm_equivalent_test(
          "List concat and typap",
          {|type ? = (+ Ulog, () -> Float) in let (()) = (()) in 0.001536|},
        ),
        menhir_maketerm_equivalent_test(
          "Sum in product in typeap",
          {|((fun _ -> b)) @< [(+ Kfgii, Float)] >|},
        ),
        menhir_maketerm_equivalent_test(
          "Non-unique constructors currently throws in equality",
          {|type ? = ((+ ? + ?)) in []|},
        ),
        /* Module tests - multi-item modules use MOD_ITEM_EXP precedence
           in Parser.mly to resolve the Seq vs module-separator ambiguity. */
        menhir_maketerm_equivalent_test(
          "use-in semicolon association",
          {|use Bool in 1; 2|},
        ),
        /* Menhir needs parens: otherwise `use ... in ?; let` absorbs `;` into Use (Seq).
           ExpToSegment parenthesizes module-item RHS at/looser than `;` for round-trip. */
        menhir_maketerm_equivalent_test(
          "Module use-in then let item",
          {|{ module A = (use Bool in ?); let x = 1 }|},
        ),
        menhir_maketerm_equivalent_test("Empty module", {|{}|}),
        menhir_maketerm_equivalent_test(
          "Module with single binding",
          {|{ let x = 1 }|},
        ),
        menhir_maketerm_equivalent_test(
          "Module with multiple bindings",
          {|{ let x = 1; let y = 2 }|},
        ),
        menhir_maketerm_equivalent_test(
          "Module with type alias",
          {|{ type T = Int; let x = 1 }|},
        ),
        menhir_maketerm_equivalent_test(
          "Module dot access",
          {|{ let x = 1 }.x|},
        ),
        menhir_maketerm_equivalent_test(
          "Module in let binding",
          {|let m = { let x = 1 } in m.x|},
        ),
        /* Sig type tests - no semicolon ambiguity since sig items don't contain
           expression-level semicolons. Sig appears in Typ position. */
        menhir_maketerm_equivalent_test(
          "Sig empty",
          {|let m : {} = {} in m|},
        ),
        menhir_maketerm_equivalent_test(
          "Sig type annotation single member",
          {|let m : { let x : Int } = { let x = 1 } in m|},
        ),
        menhir_maketerm_equivalent_test(
          "Sig type annotation multiple members",
          {|type S = { let x : Int; let y : Bool } in 1|},
        ),
        menhir_maketerm_equivalent_test(
          "Sig with type member",
          {|type S = { type T = Int; let x : Int } in 1|},
        ),
        menhir_maketerm_equivalent_test(
          "Sig with a whole item hole and holes for names",
          {|type S = { ?; let ?; type ? = Bool; module ?; ? } in 0|},
        ),
        menhir_maketerm_equivalent_test(
          "Sig with module members",
          {|type S = { module N : { let x : Int }; module m : (x=Int); let y : Int } in 1|},
        ),
        menhir_maketerm_equivalent_test(
          "Sig abstract type member",
          {|module M : { type T; let x : T } = { type T = Int; let x = 1 } in M.x|},
        ),
        menhir_maketerm_equivalent_test(
          "Sig with only an abstract type member",
          {|type S = { type T } in 1|},
        ),
        menhir_maketerm_equivalent_test(
          "Sig abstract type member after a value member",
          {|let m : { let x : Int; type T } = { let x = 1; type T = Int } in m|},
        ),
        menhir_maketerm_equivalent_test(
          "Sig with an unannotated module member",
          {|type S = { module N; let y : Int } in 1|},
        ),
        menhir_maketerm_equivalent_test(
          "Sig manifest type member used by a member",
          {|let m : { type T = Int; let x : T } = { type T = Int; let x = 1 } in m|},
        ),
        menhir_maketerm_equivalent_test(
          "Sig with module member",
          {|let m : { module Inner : { let x : Int }; let y : Int } = { module Inner = { let x = 1 }; let y = 2 } in m.y|},
        ),
        menhir_maketerm_equivalent_test(
          "Sig type unannotated member",
          {|let m : { let x } = { let x = 1 } in m|},
        ),
        menhir_maketerm_equivalent_test(
          "Sig annotation with single-item module",
          {|let m : { let x : Int } = { let x = 1 } in m.x|},
        ),
        /* Module keyword tests */
        menhir_maketerm_equivalent_test(
          "Module keyword lowercase",
          {|module m = { let x = 1 } in m.x|},
        ),
        menhir_maketerm_equivalent_test(
          "Module keyword capitalized",
          {|module M = { let x = 1; let y = 2 } in M.x|},
        ),
        menhir_maketerm_equivalent_test(
          "Module keyword with prod annotation",
          {|module M : (x=Int) = { let x = 1 } in M.x|},
        ),
        menhir_maketerm_equivalent_test(
          "Module keyword with sig annotation",
          {|module M : { let x : Int } = { let x = 1 } in M.x|},
        ),
        menhir_maketerm_equivalent_test(
          "Module keyword in module body",
          {|{ module Inner = { let x = 1 }; let y = Inner.x }|},
        ),
        menhir_maketerm_equivalent_test(
          "Nested module keyword",
          {|module Outer = { module Inner = { let x = 10 } } in Outer.Inner.x|},
        ),
        /* A module binder is its own sort in both parsers (MPat). */
        full_parser_test(
          "Module binder with ascription",
          Fresh.Exp.(
            module_exp(
              Fresh.MPat.(asc(var("M"), Fresh.Typ.var("T"))),
              int(1),
              int(2),
            )
          ),
          {|module M : T = 1 in 2|},
        ),
        full_parser_test(
          "Module binder with two ascriptions",
          Fresh.Exp.(
            module_exp(
              Fresh.MPat.(
                asc(asc(var("m"), Fresh.Typ.var("A")), Fresh.Typ.int())
              ),
              int(1),
              int(2),
            )
          ),
          {|module m : A : Int = 1 in 2|},
        ),
        menhir_maketerm_equivalent_test(
          "Module binder ascribed an arrow",
          {|{ module F : Int -> Int = fun x -> x }|},
        ),
        /* A second `:` in mpat binds tighter than leading `+`, `poly`, `rec`,
           bare `+` sums, and `⧖` in the editor; Menhir rejects those before
           another `:` unless parenthesized. */
        gives_up_on_each_test(
          ~parse_error=true,
          "Module binder rejects leading + before second :",
          [{|module M : +A : Int = 1 in 2|}],
        ),
        gives_up_on_each_test(
          ~parse_error=true,
          "Module binder rejects + sum before second :",
          [{|module M : +A + B : Int = 1 in 2|}],
        ),
        gives_up_on_each_test(
          ~parse_error=true,
          "Module binder rejects poly before second :",
          [{|module M : poly a -> a : Int = 1 in 2|}],
        ),
        gives_up_on_each_test(
          ~parse_error=true,
          "Module binder rejects abs before second :",
          [{|module M : abs a -> a : Int = 1 in 2|}],
        ),
        gives_up_on_each_test(
          ~parse_error=true,
          "Module binder rejects rec before second :",
          [{|module M : rec a -> a : Int = 1 in 2|}],
        ),
        gives_up_on_each_test(
          ~parse_error=true,
          "Module binder rejects concave hole before second :",
          [{|module M : Int ⧖ Bool : String = 1 in 2|}],
        ),
        gives_up_on_each_test(
          ~parse_error=true,
          "Module binder rejects arrow ending in poly before second :",
          [{|module M : Int -> poly a -> a : Int = 1 in 2|}],
        ),
        gives_up_on_each_test(
          ~parse_error=true,
          "Module item binder rejects leading + before second :",
          [{|{ module M : +A : Int = 1 }|}],
        ),
        gives_up_on_each_test(
          ~parse_error=true,
          "Module item binder rejects + sum before second :",
          [{|{ module M : +A + B : Int = 1 }|}],
        ),
        gives_up_on_each_test(
          ~parse_error=true,
          "Module item binder rejects poly before second :",
          [{|{ module M : poly a -> a : Int = 1 }|}],
        ),
        gives_up_on_each_test(
          ~parse_error=true,
          "Module item binder rejects rec before second :",
          [{|{ module M : rec a -> a : Int = 1 }|}],
        ),
        gives_up_on_each_test(
          ~parse_error=true,
          "Module item binder rejects concave hole before second :",
          [{|{ module M : Int ⧖ Bool : String = 1 }|}],
        ),
        menhir_maketerm_equivalent_test(
          "Module binder final leading + ascription",
          {|module M : +A = 1 in 2|},
        ),
        menhir_maketerm_equivalent_test(
          "Module binder parenthesized leading + before second :",
          {|module M : (+A) : Int = 1 in 2|},
        ),
        menhir_maketerm_equivalent_test(
          "Module binder type application",
          {|module M : T(Int, Bool) = 1 in 2|},
        ),
        menhir_maketerm_equivalent_test(
          "Module binder type application before second :",
          {|module M : T(Int) : Bool = 1 in 2|},
        ),
        menhir_maketerm_equivalent_test(
          "Module binder with a keyword of types as its name",
          {|module poly = 1 in { module abs : Int = 2; module rec = 3 }|},
        ),
        menhir_maketerm_equivalent_test(
          "Module binder two base type ascriptions",
          {|module M : Int : Bool = 1 in 2|},
        ),
        menhir_maketerm_equivalent_test(
          "Module binder arrow before second :",
          {|module M : Int -> Bool : Int = 1 in 2|},
        ),
        menhir_maketerm_equivalent_test(
          "Module binder list type before second :",
          {|module M : [Int] : Bool = 1 in 2|},
        ),
        menhir_maketerm_equivalent_test(
          "Module binder final arrow to poly",
          {|module M : Int -> poly a -> a = 1 in 2|},
        ),
        menhir_maketerm_equivalent_test(
          "Module binder final arrow to rec",
          {|module M : Int -> rec a -> a = 1 in 2|},
        ),
        gives_up_on_each_test(
          ~parse_error=true,
          "Module binder rejects leading + on left of arrow before second :",
          [{|module M : +A -> Int : Bool = 1 in 2|}],
        ),
        menhir_maketerm_equivalent_test(
          "Module binder second ascription is poly",
          {|module M : Int : poly a -> a = 1 in 2|},
        ),
        full_parser_test(
          "Module binder named like a base type",
          Fresh.Exp.(module_exp(Fresh.MPat.var("Int"), int(1), int(2))),
          {|module Int = 1 in 2|},
        ),
        full_parser_test(
          "Module binder named Void",
          Fresh.Exp.(module_exp(Fresh.MPat.var("Void"), int(1), int(2))),
          {|module Void = 1 in 2|},
        ),
        full_parser_test(
          "Module binder named Unknown",
          Fresh.Exp.(
            module_exp(Fresh.MPat.var("Unknown"), int(1), int(2))
          ),
          {|module Unknown = 1 in 2|},
        ),
        full_parser_test(
          "Module item binder named Internal",
          Fresh.Exp.(
            module_([
              Fresh.Mod.module_mod(Fresh.MPat.var("Internal"), int(1)),
            ])
          ),
          {|{ module Internal = 1 }|},
        ),
        menhir_maketerm_equivalent_test(
          "Void, Unknown and Internal as constructors",
          "(Void, Unknown, Internal)",
        ),
        menhir_maketerm_equivalent_test(
          "Void, Unknown and Internal as constructor patterns",
          "let (Void, Unknown, Internal) = 1 in 2",
        ),
        menhir_maketerm_equivalent_test(
          "Unknown and Internal as type variables",
          "let x : (Unknown, Internal) = 1 in x",
        ),
        menhir_maketerm_equivalent_test(
          "Void in a fun parameter's annotation",
          "fun x : Void -> x",
        ),
        menhir_maketerm_equivalent_test(
          "Unknown in a fun parameter's annotation",
          "fun x : Unknown -> x",
        ),
        menhir_maketerm_equivalent_test(
          "Internal in a fun parameter's annotation",
          "fun x : Internal -> x",
        ),
        full_parser_test(
          "Module item binder with ascription",
          Fresh.Exp.(
            module_([
              Fresh.Mod.module_mod(
                Fresh.MPat.(asc(var("M"), Fresh.Typ.var("T"))),
                int(1),
              ),
            ])
          ),
          {|{ module M : T = 1 }|},
        ),
        test_case("Invalid module binder prints as its token", `Quick, () =>
          Alcotest.check(
            Alcotest.string,
            "printed",
            "module _ = 1 in 2",
            print_exp(
              Fresh.Exp.(
                module_exp(Fresh.MPat.invalid("_"), int(1), int(2))
              ),
            ),
          )
        ),
        full_parser_test(
          "Module binder hole",
          Fresh.Exp.(module_exp(Fresh.MPat.empty_hole(), int(1), int(2))),
          {|module ? = 1 in 2|},
        ),
        full_parser_test(
          "Module binder wildcard is invalid",
          Fresh.Exp.(module_exp(Fresh.MPat.invalid("_"), int(1), int(2))),
          {|module _ = 1 in 2|},
        ),
        full_parser_test(
          "Module binder face token is invalid",
          Fresh.Exp.(
            module_exp(Fresh.MPat.invalid("^o^"), int(1), int(2))
          ),
          {|module ^o^ = 1 in 2|},
        ),
        full_parser_test(
          "An invalid token as a module item keeps its text",
          Fresh.Exp.(
            module_([
              Fresh.Mod.invalid("^o^"),
              Fresh.Mod.mod_let(Fresh.Pat.var("x"), int(1)),
            ])
          ),
          {|{ ^o^; let x = 1 }|},
        ),
        full_parser_test(
          "Module item binder hole",
          Fresh.Exp.(
            module_([Fresh.Mod.module_mod(Fresh.MPat.empty_hole(), int(1))])
          ),
          {|{ module ? = 1 }|},
        ),
        /* Literal patterns bound by a module or signature let. */
        menhir_maketerm_equivalent_test(
          "A constructor's name as a label",
          "((A=1): (B=Int), fun (A=x) -> x)",
        ),
        menhir_maketerm_equivalent_test(
          "Module ModLet with string atom pattern",
          {|{ ?; let "a" = `d` }|},
        ),
        menhir_maketerm_equivalent_test(
          "Module ModLet with ascripted float pattern",
          {|{ let (0.006655:String) = (undefined, undefined) }|},
        ),
        menhir_maketerm_equivalent_test(
          "Module ModLet empty-string pattern and deferral",
          {|{ module m = v; let "" = _ }|},
        ),
        menhir_maketerm_equivalent_test(
          "SigLet with float atom pattern",
          {|let m : ({ let 1.0 }) = {} in m|},
        ),
        menhir_maketerm_equivalent_test(
          "Forall body module with string ModLet",
          {|forall A -> ({ ?; let "fdxh" = `d`; type u = String })|},
        ),
        /* ProdExtension is looser than Arrow (MakeTerm Precedence.ap vs type_arrow) */
        menhir_maketerm_equivalent_test(
          "Type arrow then prod-extension",
          {|type ? = (Void) -> Float ... Int in 1|},
        ),
        menhir_maketerm_equivalent_test(
          "Type arrow then prod-extension sum",
          {|type ? = (Void) -> Float ... (+ B(String) + A(a)+ A(String)) in test c /. undefined end|},
        ),
      ],
      [
        menhir_roundtrip_test(
          "Deferred type arguments round-trip",
          "type S = R(String, _) in type T = F(_)(Int) in 1",
        ),
        menhir_roundtrip_test(
          ~verbatim=true,
          "Accented name round-trips",
          "let caf\xc3\xa9 = 5 in caf\xc3\xa9 + 1",
        ),
        /* © is a symbol, not a letter. It used to be an operator, so this
         * split into three tokens; the ocamllex alphabet has to agree. */
        menhir_roundtrip_test(
          ~verbatim=true,
          "Symbol inside a name round-trips",
          "let a\xc2\xa9b = 5 in a\xc2\xa9b + 1",
        ),
        menhir_roundtrip_test(
          ~verbatim=true,
          "CJK name round-trips",
          "let \xe6\x97\xa5\xe6\x9c\xac = 5 in \xe6\x97\xa5\xe6\x9c\xac + 1",
        ),
        menhir_roundtrip_test(
          "Module binders reprint",
          {|module M : T = { module ? = 1; module _ : Int = 2 } in module m = 3 in 4|},
        ),
      ],
    )
  );

let concave_marker_group = (
  "MenhirParser.ConcaveMarker",
  concave_marker_tests,
);

/* A single entry means the same with or without its tuple in a field or slot. */
let singleton_entry = ((e, t)) => {
  open AST;
  let convert = e =>
    Conversion.Exp.of_menhir_ast(e)
    |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.temp());
  let same = (place, entry, wrapped) =>
    same_reading(convert(place(entry)), convert(place(wrapped)));
  let x = Var("x");
  let a = TypVar("A");
  same(e => Dot(x, e), e, TupleExp([e]))
  && same(t => TypAp(x, ProdProjection(a, t)), t, TupleType([t]))
  && same(t => TypAp(x, TypParamAp(a, t)), t, TupleType([t]))
  && same(
       t => TypAp(x, TypParamAp(a, TypTuple([IntType, t]))),
       t,
       TupleType([t]),
     );
};

let singleton_tests =
  QuickAndSlow.law(
    ~quick=60,
    ~count=1000,
    "A single tuple entry keeps its meaning as a field or argument",
    QCheck.pair(
      AST.arb_exp_full(~fuel=2, ()),
      AST.arb_typ_full(~fuel=2, ()),
    ),
    singleton_entry,
  );

/* The conversion of a Menhir signature keeps the type of each kind of member:
   a type converts inside a signature as it converts alone. (The print laws
   convert before they print, so a lost type is lost on both their sides.) */
let signature_keeps_member_types = (t: AST.typ): bool => {
  let members = t =>
    AST.(
      Sig([
        SigItemHole,
        SigItemLet(EmptyHolePat),
        SigItemLet(AscPat(VarPat("x"), t)),
        SigItemType(VarTPat("T"), t),
        SigItemModule(AscMPat(VarMPat("M"), t)),
      ])
    );
  /* Alone or not, conversion may change a type's form, as of a lone `_`. */
  let convert = t => Conversion.Typ.(of_core(of_menhir_ast(t)));
  AST.equal_typ(convert(members(t)), members(convert(t)));
};

/* Menhir AST shrinkers, and converting core types to Menhir's AST. */
let shrink_and_convert_group = {
  let exp = testable(MenhirParser.AST.pp_exp, MenhirParser.AST.equal_exp);
  let pat = testable(MenhirParser.AST.pp_pat, MenhirParser.AST.equal_pat);
  let typ = testable(MenhirParser.AST.pp_typ, MenhirParser.AST.equal_typ);
  let of_core = (t: Typ.t) =>
    t
    |> Grammar.map_typ_annotation(_ => false)
    |> MenhirParser.Conversion.Typ.of_core;
  let mpat = testable(MenhirParser.AST.pp_mpat, MenhirParser.AST.equal_mpat);
  let mpat_of_core = (mp: MPat.t) =>
    mp
    |> Grammar.map_mpat_annotation(_ => false)
    |> MenhirParser.Conversion.MPat.of_core;
  let shrinks = (shrink, x) => {
    let shrunk = ref([]);
    shrink(x, y => shrunk := [y, ...shrunk^]);
    List.rev(shrunk^);
  };
  let roundtrip = e => {
    let exp = Conversion.Exp.of_menhir_ast(e);
    menhir_matches(
      Grammar.map_exp_annotation(_ => IdTagged.IdTag.temp(), exp),
      print_exp(exp),
    );
  };
  (
    "MenhirParser.ShrinkAndConvert",
    [
      test_case(
        "A right-nested extension keeps its grouping inside abs",
        `Quick,
        () => {
          open MenhirParser.AST;
          let body =
            ProdExtension(TypVar("a"), ProdExtension(BoolType, FloatType));
          roundtrip(TypAp(Var("f"), TypAbsType(VarTPat("a"), body)));
        },
      ),
      test_case(
        "Generated type abstractions and applications round-trip",
        `Quick,
        () => {
          open MenhirParser.AST;
          let rand = Stdlib.Random.State.make([|2254|]);
          let sample = gen => QCheck.Gen.generate(~rand, ~n=1024, gen);
          let types = sample(gen_typ_sized(~minimal_idents=false, 7));
          let exprs = sample(gen_exp_sized(~minimal_idents=false, 7));
          let example = (name, xs, matches) =>
            switch (List.find(xs, ~f=matches)) {
            | Some(x) => x
            | None => failf("generator missed %s", name)
            };
          let check_type = (name, matches) =>
            roundtrip(TypAp(Var("f"), example(name, types, matches)));
          check_type(
            "abs a -> t",
            fun
            | TypAbsType(VarTPat(_), _) => true
            /* The generator is searched for this shape alone. */
            | _ => false,
          );
          check_type(
            "F(A)",
            fun
            | TypParamAp(_, TypTuple(_)) => false
            | TypParamAp(_) => true
            /* Nothing else is a type application. */
            | _ => false,
          );
          check_type(
            "F(A, B)",
            fun
            | TypParamAp(_, TypTuple([_, _, ..._])) => true
            /* The generator is searched for this shape alone. */
            | _ => false,
          );
          check_type(
            "F(_)",
            fun
            | TypParamAp(_, ExplicitNonlabelType) => true
            /* The generator is searched for this shape alone. */
            | _ => false,
          );
          check_type(
            "F(A, _)",
            fun
            | TypParamAp(_, TypTuple(args)) =>
              List.exists(args, ~f=equal_typ(ExplicitNonlabelType))
              && List.exists(args, ~f=arg =>
                   !equal_typ(arg, ExplicitNonlabelType)
                 )
            /* The generator is searched for this shape alone. */
            | _ => false,
          );
          roundtrip(
            example(
              "e@<A, B>",
              exprs,
              fun
              | TypAp(_, TypTuple([_, _, ..._])) => true
              /* The generator is searched for this shape alone. */
              | _ => false,
            ),
          );
        },
      ),
      test_case(
        "Shrinking @<> can drop an argument or simplify its abstraction",
        `Quick,
        () => {
          open MenhirParser.AST;
          let apply = arg => TypAp(Var("f"), arg);
          let abs = TypAbsType(VarTPat("a"), TypVar("a"));
          let pair =
            TupleType([TupLabelType(LabelType("a"), IntType), BoolType]);
          let candidates =
            shrinks(shrink_exp, apply(TypTuple([abs, pair])));
          List.iter(
            [
              pair,
              TypTuple([TypVar("a"), pair]),
              TypTuple([
                abs,
                TupleType([TupLabelType(LabelType("a"), IntType)]),
              ]),
            ],
            ~f=arg =>
            check(
              bool,
              show_typ(arg),
              true,
              List.mem(candidates, apply(arg), ~equal=equal_exp),
            )
          );
          List.iter(candidates, ~f=roundtrip);
        },
      ),
      test_case(
        "Dropping a path operator cannot leave a bare path fragment",
        `Quick,
        () => {
          open MenhirParser.AST;
          let m = TypVar("M");
          let inst = PathInst(m, IntType);
          let view = PathAsc(m, TypVar("S"));
          let label = LabelType("T");
          let project = t => ModuleProjection(t, label);
          List.iter(
            [
              project(inst),
              ProdProjection(inst, label),
              TypParamAp(inst, view),
              project(view),
              ParenTyp(view),
              IndicationTyp(inst),
            ],
            ~f=t =>
            List.iter(shrinks(shrink_typ, t), ~f=candidate =>
              switch (candidate) {
              | PathInst(_)
              | PathAsc(_)
              | PathLiteral(_) =>
                failf("%s shrank to %s", show_typ(t), show_typ(candidate))
              | _ => ()
              }
            )
          );
          check(
            bool,
            "a plain name still stands on its own",
            true,
            List.mem(shrinks(shrink_typ, project(m)), m, ~equal=equal_typ),
          );
        },
      ),
      test_case(
        "A signature view owns one pair of parentheses on every trip",
        `Quick,
        () => {
          open MenhirParser.AST;
          let view = PathAsc(TypVar("M"), TypVar("S"));
          let convert = t => Conversion.Typ.(of_core(of_menhir_ast(t)));
          List.iter(
            [view, ParenTyp(view), ParenTyp(ParenTyp(view))],
            ~f=p => {
              let call = TypParamAp(TypVar("F"), p);
              List.iter(
                [
                  p,
                  ModuleProjection(p, LabelType("T")),
                  ModuleProjection(call, LabelType("T")),
                ],
                ~f=t => {
                  check(typ, show_typ(t), t, convert(t));
                  check(typ, "a second trip", t, convert(convert(t)));
                },
              );
            },
          );
        },
      ),
      test_case(
        "Shrinking a type application keeps argument tuples in place",
        `Quick,
        () => {
          open MenhirParser.AST;
          let fn = TypVar("F");
          let args = TypTuple([BoolType, StringType, FloatType]);
          let candidates = shrinks(shrink_typ, TypParamAp(fn, args));
          check(
            bool,
            "can drop the application",
            true,
            List.mem(candidates, fn, ~equal=equal_typ),
          );
          List.iter(
            candidates,
            ~f=
              fun
              | TypTuple(_) => fail("bare argument tuple")
              | TypParamAp(_, TypTuple([] | [_])) =>
                fail("short argument tuple")
              /* Only a bare or undersized argument tuple is ill-formed, so any
                 other candidate is acceptable. */
              | _ => (),
          );
        },
      ),
      test_case(
        "Shrinking unwraps labeled arguments in type-application groups",
        `Quick,
        () => {
          open MenhirParser.AST;
          let fn = TypVar("F");
          let labeled = TupLabelType(LabelType("a"), IntType);
          let candidates =
            shrinks(
              shrink_typ,
              TypParamAp(fn, TypTuple([labeled, BoolType])),
            );
          check(
            bool,
            "drops application to unwrapped label value",
            true,
            List.mem(candidates, IntType, ~equal=equal_typ),
          );
          check(
            bool,
            "shrinks group singleton to unwrapped label value",
            true,
            List.mem(candidates, TypParamAp(fn, IntType), ~equal=equal_typ),
          );
          List.iter(
            candidates,
            ~f=candidate => {
              check(
                bool,
                "no bare labeled type",
                false,
                equal_typ(candidate, labeled),
              );
              check(
                bool,
                "no bare labeled application argument",
                false,
                equal_typ(candidate, TypParamAp(fn, labeled)),
              );
            },
          );
        },
      ),
      test_case(
        "Shrinking never leaves a deferred type argument outside a slot",
        `Quick,
        () => {
          open MenhirParser.AST;
          let fn = TypVar("F");
          let candidates =
            shrinks(
              shrink_typ,
              TypParamAp(fn, TypTuple([ExplicitNonlabelType, BoolType])),
            );
          check(
            bool,
            "drops the application to the supplied argument",
            true,
            List.mem(candidates, BoolType, ~equal=equal_typ),
          );
          check(
            bool,
            "no bare deferral",
            false,
            List.mem(candidates, ExplicitNonlabelType, ~equal=equal_typ),
          );
          check(
            bool,
            "no deferral from the shrunk group alone",
            true,
            List.is_empty(
              standalone_typs(TypTuple([ExplicitNonlabelType])),
            ),
          );
          List.iter(candidates, ~f=candidate =>
            roundtrip(TypAp(Var("f"), candidate))
          );
        },
      ),
      /* A shrinker that yields its own input never stops shrinking. */
      test_case(
        "Shrinking ExplicitNonlabel ends",
        `Quick,
        () => {
          open MenhirParser.AST;
          check(
            bool,
            "expression",
            false,
            List.mem(
              ~equal=Poly.equal,
              shrinks(shrink_exp, ExplicitNonlabel: exp),
              ExplicitNonlabel,
            ),
          );
          check(
            bool,
            "pattern",
            false,
            List.mem(
              ~equal=Poly.equal,
              shrinks(shrink_pat, ExplicitNonlabelPat: pat),
              ExplicitNonlabelPat,
            ),
          );
          check(
            bool,
            "type",
            false,
            List.mem(
              ~equal=Poly.equal,
              shrinks(shrink_typ, ExplicitNonlabelType: typ),
              ExplicitNonlabelType,
            ),
          );
        },
      ),
      /* So a counterexample inside one of these can still get smaller. */
      test_case(
        "Shrinking goes inside parentheses, tuples and modules",
        `Quick,
        () => {
          open MenhirParser.AST;
          let check_inside = (name, shrink, wraps, before, after) =>
            List.iteri(wraps, ~f=(i, wrap) =>
              check(
                bool,
                name ++ " " ++ Int.to_string(i),
                true,
                List.mem(
                  ~equal=Poly.equal,
                  shrinks(shrink, wrap(before)),
                  wrap(after),
                ),
              )
            );
          check_inside(
            "expression",
            shrink_exp,
            [
              e => ParenExp(e),
              e => IndicationExp(e),
              e => TupleExp([TupLabel(Label("x"), e)]),
              e => Module([ModItemLet(WildPat, e)]),
              e => Module([ModItemExp(e)]),
              e => Module([ModItemModule(VarMPat("M"), e)]),
            ],
            Test(Undefined),
            Undefined,
          );
          check_inside(
            "module binder",
            shrink_exp,
            [mp => Module([ModItemModule(mp, Undefined)])],
            AscMPat(VarMPat("M"), VoidType),
            VarMPat("M"),
          );
          check_inside(
            "module binder of a signature",
            shrink_typ,
            [mp => Sig([SigItemModule(mp)])],
            AscMPat(VarMPat("M"), VoidType),
            VarMPat("M"),
          );
          check_inside(
            "pattern",
            shrink_pat,
            [p => ParenPat(p), p => IndicationPat(p)],
            ConsPat(WildPat, EmptyHolePat),
            WildPat,
          );
          check_inside(
            "type",
            shrink_typ,
            [
              t => ParenTyp(t),
              t => IndicationTyp(t),
              t => SumTyp([Variant("A", Some(t))]),
              t => Sig([SigItemLet(AscPat(WildPat, t))]),
              t => Sig([SigItemType(EmptyHoleTPat, t)]),
            ],
            ArrayType(VoidType),
            VoidType,
          );
          /* Each candidate once, and a labeled field never without its tuple. */
          check(
            list(exp),
            "a tuple of one expression",
            [TupleExp([]), Undefined, Test(Undefined)],
            shrinks(shrink_exp, TupleExp([Test(Undefined)])),
          );
          check(
            list(exp),
            "a tuple of one empty tuple expression",
            [TupleExp([])],
            shrinks(shrink_exp, TupleExp([TupleExp([])])),
          );
          check(
            list(exp),
            "a tuple of one labeled expression",
            [
              TupleExp([]),
              Test(Undefined),
              TupleExp([TupLabel(Label("x"), Undefined)]),
            ],
            shrinks(
              shrink_exp,
              TupleExp([TupLabel(Label("x"), Test(Undefined))]),
            ),
          );
          check(
            list(pat),
            "a tuple of one pattern",
            [TuplePat([]), WildPat, VarPat("x"), VarPat("y")],
            shrinks(shrink_pat, TuplePat([VarPat("y")])),
          );
          check(
            list(pat),
            "a tuple of one empty tuple pattern",
            [TuplePat([])],
            shrinks(shrink_pat, TuplePat([TuplePat([])])),
          );
          check(
            list(pat),
            "a tuple of one labeled pattern",
            [
              TuplePat([]),
              VarPat("y"),
              TuplePat([TupLabelPat(LabelPat("x"), WildPat)]),
              TuplePat([TupLabelPat(LabelPat("x"), VarPat("x"))]),
            ],
            shrinks(
              shrink_pat,
              TuplePat([TupLabelPat(LabelPat("x"), VarPat("y"))]),
            ),
          );
          check(
            list(typ),
            "a tuple of one type",
            [TupleType([]), VoidType, ArrayType(VoidType)],
            shrinks(shrink_typ, TupleType([ArrayType(VoidType)])),
          );
          check(
            list(typ),
            "a tuple of one empty tuple type",
            [TupleType([])],
            shrinks(shrink_typ, TupleType([TupleType([])])),
          );
          check(
            list(typ),
            "a tuple of one labeled type",
            [
              TupleType([]),
              ArrayType(VoidType),
              TupleType([TupLabelType(LabelType("x"), VoidType)]),
            ],
            shrinks(
              shrink_typ,
              TupleType([
                TupLabelType(LabelType("x"), ArrayType(VoidType)),
              ]),
            ),
          );
        },
      ),
      test_case(
        "Shrinking a string literal drops whole characters",
        `Quick,
        () => {
          let shrunk = ref([]);
          MenhirParser.AST.shrink_exp(Atom(String("a日b")), e =>
            switch (e) {
            | Atom(String(s)) => shrunk := [s, ...shrunk^]
            | _ => ()
            }
          );
          check(
            list(string),
            "shrinks",
            ["a日", "b", "ab", "日b"],
            List.rev(shrunk^),
          );
        },
      ),
      /* man, ZWJ, woman, ZWJ, girl: one grapheme, so it goes whole. */
      test_case(
        "Shrinking a string literal drops whole grapheme clusters",
        `Quick,
        () => {
          let family = "\xf0\x9f\x91\xa8\xe2\x80\x8d\xf0\x9f\x91\xa9\xe2\x80\x8d\xf0\x9f\x91\xa7";
          let shrunk = ref([]);
          MenhirParser.AST.shrink_exp(Atom(String("a" ++ family)), e =>
            switch (e) {
            | Atom(String(s)) => shrunk := [s, ...shrunk^]
            | _ => ()
            }
          );
          check(
            list(string),
            "shrinks",
            ["", "a", family],
            List.rev(shrunk^),
          );
        },
      ),
      test_case(
        "Shrinking a name gives x",
        `Quick,
        () => {
          let shrunk = ref([]);
          MenhirParser.AST.shrink_ident("日", s => shrunk := [s, ...shrunk^]);
          check(list(string), "shrinks", ["x"], shrunk^);
        },
      ),
      test_case("Shrinking x ends", `Quick, () =>
        check(
          list(string),
          "shrinks",
          [],
          shrinks(MenhirParser.AST.shrink_ident, "x"),
        )
      ),
      test_case("Every generated float has a literal", `Quick, () =>
        check(
          list(float(0.)),
          "nan or infinite",
          [],
          QCheck.Gen.generate(
            ~rand=Stdlib.Random.State.make([|42|]),
            ~n=20000,
            MenhirParser.AST.gen_float_literal,
          )
          |> List.filter(~f=x => !Float.is_finite(x)),
        )
      ),
      test_case("Derivation names in binders and applications", `Quick, () =>
        List.iter(
          [
            "type ALFAExp(a) = a in 1",
            "typfun ALFAExp -> 1",
            "? : ALFAExp(Int)",
            "type t = + A(ALFAExp) in 1",
            "case ALFAExp(1) | ALFAExp(x) => x end",
          ],
          ~f=text =>
          menhir_matches(make_term_read(text), text)
        )
      ),
      test_case("Derivation types read back as base types", `Quick, () =>
        List.iter(
          DrvSort.all,
          ~f=sort => {
            let name = DrvSort.to_string(sort);
            let t = Fresh.Typ.drv_typ(sort);
            let text = "? : " ++ name;
            let expected = Fresh.Exp.asc(Fresh.Exp.empty_hole(), t);
            menhir_matches(expected, text);
            alco_check(text, expected, make_term_read(text));
            check(typ, name, TypVar(name), of_core(t));
            List.iter(
              [name, name ++ "(Int)", name ++ "(Int, Bool)"],
              ~f=entry => {
                let text = "type t = + " ++ entry ++ " + B in 1";
                menhir_matches(make_term_read(text), text);
              },
            );
          },
        )
      ),
      /* Statics leaves SynSwitch types behind; Menhir's AST takes them as holes. */
      test_case("A SynSwitch type converts to a hole", `Quick, () =>
        check(
          typ,
          "converts",
          UnknownType(EmptyHole),
          of_core(Typ.fresh(Unknown(SynSwitch))),
        )
      ),
      test_case("An invalid type converts to its token", `Quick, () =>
        check(
          typ,
          "converts",
          InvalidTyp("@"),
          of_core(Typ.fresh(Unknown(Hole(Invalid("@"))))),
        )
      ),
      test_case(
        "A converted alias head keeps its name through parentheses", `Quick, () =>
        List.iter(
          ~f=
            head => {
              let converted =
                Test_Statics_Prelude.parse_exp(
                  "type " ++ head ++ " = Int in 1",
                )
                |> Grammar.map_exp_annotation(_ => false)
                |> Conversion.Exp.of_core;
              switch (converted) {
              | TyAlias(ParamTPat(name, _), _, _) =>
                check(string, head, "T", name)
              /* Every head here takes parameters, so any other shape is a
                 failure. */
              | _ => fail("not a parameterized alias: " ++ head)
              };
            },
          ["T(a)", "(T)(a)", "((T))(a)", "T(a)(b)", "(T(a))(b)"],
        )
      ),
      test_case("Shrinking a module binder", `Quick, () =>
        MenhirParser.AST.(
          check(
            list(mpat),
            "shrinks",
            [VarMPat("M"), AscMPat(VarMPat("x"), TypVar("x"))],
            shrinks(shrink_mpat, AscMPat(VarMPat("M"), TypVar("x"))),
          )
        )
      ),
      test_case("Shrinking a module binder with no parts ends", `Quick, () =>
        MenhirParser.AST.(
          List.iter(
            ~f=
              mp =>
                check(list(mpat), "shrinks", [], shrinks(shrink_mpat, mp)),
            [VarMPat("x"), EmptyHoleMPat, InvalidMPat("_")],
          )
        )
      ),
      test_case("A module binder converts form by form", `Quick, () =>
        MenhirParser.AST.(
          List.iter(
            ~f=
              ((mp, expected)) =>
                check(mpat, "converts", expected, mpat_of_core(mp)),
            [
              (Fresh.MPat.var("M"), VarMPat("M")),
              (Fresh.MPat.empty_hole(), EmptyHoleMPat),
              (Fresh.MPat.invalid("^o^"), InvalidMPat("^o^")),
              (
                Fresh.MPat.(asc(var("M"), Fresh.Typ.var("T"))),
                AscMPat(VarMPat("M"), TypVar("T")),
              ),
            ],
          )
        )
      ),
      test_case("Modules and theorems convert back to the AST", `Quick, () =>
        MenhirParser.AST.(
          List.iter(
            ~f=
              e =>
                check(
                  testable(pp_exp, equal_exp),
                  "of_core undoes of_menhir_ast",
                  e,
                  MenhirParser.Conversion.Exp.(of_core(of_menhir_ast(e))),
                ),
            [
              ModuleExp(
                AscMPat(VarMPat("M"), TypVar("T")),
                Undefined,
                Var("x"),
              ),
              ModuleExp(
                AscMPat(
                  VarMPat("M"),
                  BinHoleTyp(TypVar("T"), TypVar("y")),
                ),
                Undefined,
                Var("x"),
              ),
              Module([
                ModItemModule(EmptyHoleMPat, Var("x")),
                ModItemModule(InvalidMPat("_"), Undefined),
              ]),
              Theorem(VarPat("t"), Undefined, Var("x")),
              Theorem(EmptyHolePat, Undefined, Var("x")),
              Theorem(InvalidPat("^o^"), Undefined, Var("x")),
              Theorem(ParenPat(VarPat("t")), Undefined, Var("x")),
            ],
          )
        )
      ),
      test_case(
        "Shrinking a module expression shrinks its binder",
        `Quick,
        () => {
          let with_binder = (mp): MenhirParser.AST.exp =>
            ModuleExp(mp, EmptyHole, Undefined);
          MenhirParser.AST.(
            check(
              list(testable(pp_exp, equal_exp)),
              "shrinks",
              [
                EmptyHole,
                Undefined,
                with_binder(VarMPat("M")),
                with_binder(AscMPat(VarMPat("x"), TypVar("x"))),
              ],
              shrinks(
                shrink_exp,
                with_binder(AscMPat(VarMPat("M"), TypVar("x"))),
              ),
            )
          );
        },
      ),
      /* Only a gap after an annotation has a spelling here. */
      test_case("An empty module multi-hole does not convert", `Quick, () =>
        check_raises("raises", Failure("MultiHole not supported"), () =>
          ignore(
            mpat_of_core(MPat.fresh(MultiHole([]))): MenhirParser.AST.mpat,
          )
        )
      ),
      /* Filter(Residue) must be rejected before descending into its body. */
      test_case(
        "Filter(Residue) fails before inspecting its body",
        `Quick,
        () => {
          let bad: MenhirParser.Conversion.IndicatedG.exp = {
            annotation: false,
            term:
              Filter(
                Residue(0, (Eval, One)),
                {
                  annotation: false,
                  term:
                    Closure(
                      Environment.empty,
                      {
                        annotation: false,
                        term: Var("x"),
                      },
                    ),
                },
              ),
          };
          check_raises("raises", Failure("Residue not supported"), () =>
            ignore(
              MenhirParser.Conversion.Exp.of_core(bad): MenhirParser.AST.exp,
            )
          );
        },
      ),
    ]
    @ QuickAndSlow.law(
        ~quick=20,
        ~count=200,
        ~slow_cases=AST.arb_typ_full(),
        "A signature keeps its members' types through conversion",
        AST.arb_typ_full(~fuel=2, ~size=5, ()),
        signature_keeps_member_types,
      ),
  );
};

let found_parse = [
  /* A partial application replaces the argument tuple, so it takes its mark. */
  test_case(
    "An indicated argument tuple marks the partial application",
    `Quick,
    () => {
      open AST;
      let tuple = TupleExp([Deferral, Var("x")]);
      let error = e => DynamicErrorHole(e, "DivideByZero");
      List.iter(
        [
          IndicationExp(tuple),
          error(IndicationExp(tuple)),
          IndicationExp(error(tuple)),
        ],
        ~f=arg => {
          let (term, ids) =
            Conversion.Exp.(
              get_indicated_ids(of_menhir_ast(ApExp(Var("f"), arg)))
            );
          switch (term.term) {
          | DeferredAp(
              _,
              [Unlabeled({ term: Deferral(InAp), _ }), Unlabeled(_)],
            ) =>
            check(
              list(testable(Id.pp, Id.equal)),
              show_exp(arg),
              [Exp.rep_id(term)],
              ids,
            )
          | _ => fail(show_exp(arg))
          };
        },
      );
    },
  ),
  /* Printing erases indications. Check the marked location before printing. */
  test_case(
    "An indication follows a hole or deferral through conversion",
    `Quick,
    () => {
      let check_mark = text => {
        let (e, ids) =
          Conversion.Exp.(
            get_indicated_ids(
              of_menhir_ast(Haz3lcore.FastParse.parse_program(text)),
            )
          );
        let target =
          switch (e.term) {
          | Module([{ term: EmptyHole | Invalid(_), annotation }]) => annotation
          | DeferredAp(_, [Unlabeled(arg) | Labeled(_, _, arg)]) =>
            switch (arg.term) {
            | Deferral(InAp) => arg.annotation
            | _ => fail(text)
            }
          | _ => fail(text)
          };
        let id = testable(Fmt.of_to_string(Id.to_string), Id.equal);
        check(list(id), text, [IdTagged.IdTag.rep_id(target)], ids);
      };
      List.iter(
        [
          "{ {{{?}}} }",
          "{ {{{^w^}}} }",
          "{ <<{{{<< ? ? `DivideByZero`>>}}} ? `DivideByZero`>> }",
          "f(<<{{{_}}} ? `DivideByZero`>>)",
          "f(a= <<{{{_}}} ? `DivideByZero`>>)",
        ],
        ~f=check_mark,
      );
    },
  ),
  test_case("A tilde takes a sum in expressions and patterns", `Quick, () => {
    AST.(
      List.iter(
        [
          ("A~A + B", [Variant("A", None), Variant("B", None)]),
          ("A~ + A", [Variant("A", None)]),
        ],
        ~f=((constructor, entries)) => {
          let typ = SumTyp(entries);
          check(
            testable(pp_exp, equal_exp),
            constructor,
            Constructor("A", Some(Some(typ))),
            Haz3lcore.FastParse.parse_program(constructor),
          );
          let text = "let " ++ constructor ++ " = x in y";
          check(
            testable(pp_exp, equal_exp),
            text,
            Let(
              AscPat(ConstructorPat("A", None), typ),
              Var("x"),
              Var("y"),
            ),
            Haz3lcore.FastParse.parse_program(text),
          );
        },
      )
    )
  }),
  /* The lexer spells out the face set itself, so check it agrees. */
  test_case("Every invalid token example lexes as one token", `Quick, () =>
    List.iter(
      ~f=
        example => {
          Lexer.reset();
          let lexbuf = Lexing.from_string(example);
          let first = Haz3lcore.FastParse.token(lexbuf);
          let rest = Haz3lcore.FastParse.token(lexbuf);
          switch (first, rest) {
          | (Parser.INVALID(s), Parser.EOF) =>
            check(string, example, example, s)
          | _ => fail(example ++ " is not a single invalid token")
          };
        },
      AST.invalid_token_examples,
    )
  ),
  /* TupleType([TypVar]) under projection must convert like `.ident` → Label. */
  test_case(
    "ProdProjection TupleType([TypVar]) as Label",
    `Quick,
    () => {
      open AST;
      let wrapped = ProdProjection(VoidType, TupleType([TypVar("i")]));
      let bare = ProdProjection(VoidType, TypVar("i"));
      let to_core = t =>
        Grammar.map_exp_annotation(
          _ => IdTagged.IdTag.fresh(),
          Conversion.Exp.of_menhir_ast(TypAp(Undefined, t)),
        );
      if (!same_term(to_core(wrapped), to_core(bare))) {
        Alcotest.fail("TupleType([TypVar]) under projection should be Label");
      };
    },
  ),
  /* Singleton TupleExp([Label]) on Dot RHS must convert as Label, not MultiHole. */
  test_case(
    "Dot TupleExp([Label]) converts as field",
    `Quick,
    () => {
      open AST;
      let exp = Dot(TupleExp([]), TupleExp([Label("x")]));
      let core =
        Grammar.map_exp_annotation(
          _ => IdTagged.IdTag.fresh(),
          Conversion.Exp.of_menhir_ast(exp),
        );
      let expected =
        Grammar.map_exp_annotation(
          _ => IdTagged.IdTag.fresh(),
          Conversion.Exp.of_menhir_ast(Dot(TupleExp([]), Label("x"))),
        );
      if (!same_term(core, expected)) {
        Alcotest.fail("Dot TupleExp([Label]) should convert like Dot Label");
      };
    },
  ),
  /* A field name marked with an error is still the field's name. */
  test_case("Dot with a marked field name converts as field", `Quick, () =>
    check(
      testable(Fmt.using(Exp.show, Fmt.string), same_reading),
      "the field",
      Fresh.(Exp.dot(Exp.var("x"), Label.label("y"))),
      Grammar.map_exp_annotation(
        _ => IdTagged.IdTag.fresh(),
        Conversion.Exp.of_menhir_ast(
          Haz3lcore.FastParse.parse_program("x. <<y ? `DivideByZero`>>"),
        ),
      ),
    )
  ),
  /* What a field name is marked with stays: its indication, and the error on a
     tip that names no field. */
  test_case(
    "A projection keeps the marks of its field",
    `Quick,
    () => {
      open AST;
      let twice =
        Dot(
          Var("x"),
          DynamicErrorHole(
            DynamicErrorHole(IndicationExp(Label("y")), "DivideByZero"),
            "DivideByZero",
          ),
        );
      check(
        testable(pp_exp, equal_exp),
        "two error marks still name the field",
        Dot(Var("x"), Label("y")),
        Conversion.Exp.(of_core(of_menhir_ast(twice))),
      );
      List.iter(
        ~f=
          e => {
            let (term, indicated) =
              Conversion.Exp.(get_indicated_ids(of_menhir_ast(e)));
            let field =
              switch (term.term) {
              | Dot(_, field) => field
              | TypAp(_, t) =>
                switch (Grammar.written(t).term) {
                | Path(Select(_, _, field))
                | ProdProjection(_, field) => field
                | _ => fail(show_exp(e))
                }
              | _ => fail(show_exp(e))
              };
            check(
              list(testable(Id.pp, Id.equal)),
              show_exp(e),
              field.annotation.ids,
              indicated,
            );
          },
        [
          twice,
          Dot(Var("x"), IndicationExp(Var("y"))),
          Dot(Var("x"), IndicationExp(EmptyHole)),
          Dot(Var("x"), IndicationExp(Atom(Int(Bigint.one)))),
          Dot(
            Var("x"),
            IndicationExp(DynamicErrorHole(Var("y"), "DivideByZero")),
          ),
          Dot(
            Var("x"),
            DynamicErrorHole(
              IndicationExp(TupleExp([EmptyHole])),
              "DivideByZero",
            ),
          ),
          Dot(
            Var("x"),
            DynamicErrorHole(
              IndicationExp(Constructor("Y", None)),
              "DivideByZero",
            ),
          ),
          TypAp(
            Var("x"),
            ModuleProjection(TypVar("A"), IndicationTyp(TypVar("b"))),
          ),
          TypAp(
            Var("x"),
            ProdProjection(TypVar("A"), IndicationTyp(TypVar("b"))),
          ),
        ],
      );
      let error = DynamicErrorHole(Atom(Int(Bigint.one)), "DivideByZero");
      check(
        testable(pp_exp, equal_exp),
        "the error on a tip that names no field",
        Dot(Var("x"), error),
        Conversion.Exp.(of_core(of_menhir_ast(Dot(Var("x"), error)))),
      );
    },
  ),
  /* Shrinking `f(_, x)` gives this AST; it prints as `f(_)`, so it has to be
     the partial application that reads back as. */
  test_case(
    "An argument tuple of one `_` is a partial application", `Quick, () =>
    switch (
      Conversion.Exp.of_menhir_ast(ApExp(Var("f"), TupleExp([Deferral]))).
        term
    ) {
    | DeferredAp(_, [_]) => ()
    /* Any other term is the failure this looks for. */
    | _ => fail("not a partial application")
    }
  ),
  /* Shrink/`~rev` must map every core typ provenance into a Menhir AST form. */
  test_case(
    "Conversion.Typ.of_core Unknown provenances",
    `Quick,
    () => {
      open IdTagged.FreshGrammar;
      open AST;
      let go = (core_ty, expected) => {
        let got =
          Conversion.Typ.of_core(
            Grammar.map_typ_annotation(_ => false, core_ty),
          );
        if (!equal_typ(got, expected)) {
          Alcotest.fail(
            "of_core mismatch: got "
            ++ show_typ(got)
            ++ " expected "
            ++ show_typ(expected),
          );
        };
      };
      go(Typ.unknown(Hole(Invalid("o^o"))), InvalidTyp("o^o"));
      go(Typ.unknown(SynSwitch), UnknownType(EmptyHole));
      go(Typ.unknown(Hole(EmptyHole)), UnknownType(EmptyHole));
      go(Typ.unknown(Internal), UnknownType(Internal));
    },
  ),
  /* An invalid token keeps its text in every sort. */
  test_case("Conversion of_core keeps an invalid token's text", `Quick, () =>
    List.iter(
      ~f=
        (e: AST.exp) =>
          check(
            testable(AST.pp_exp, AST.equal_exp),
            "of_core undoes of_menhir_ast",
            e,
            Conversion.Exp.(of_core(of_menhir_ast(e))),
          ),
      AST.[
        InvalidExp("^o^"),
        Fun(InvalidPat("o^o"), Undefined, None),
        TyAlias(InvalidTPat("o^o"), IntType, Var("x")),
        Module([ModItemExp(InvalidExp("^w^"))]),
      ],
    )
  ),
  /* Shrinking maps a term to the Menhir AST and back, so that must keep a
     one-argument partial application and a tuple extension. */
  test_case(
    "Conversion.Exp.of_core round trip keeps f(_) and a ... b", `Quick, () => {
    IdTagged.FreshGrammar.(
      List.iter(
        ~f=
          core => {
            let ast =
              Conversion.Exp.of_core(
                Grammar.map_exp_annotation(_ => false, core),
              );
            alco_check(
              "of_menhir_ast undoes of_core",
              core,
              Grammar.map_exp_annotation(
                _ => IdTagged.IdTag.temp(),
                Conversion.Exp.of_menhir_ast(ast),
              ),
            );
          },
        Exp.[
          deferred_ap(var("f"), [deferral(InAp)]),
          tuple_extension(var("a"), var("b")),
        ],
      )
    )
  }),
];

let found_agreement = [
  /* Type projection of a labeled singleton needs parens: `T . (a=U)`.
     Unparenthesized `T . a=U` is MakeTerm-legal as `(T.a)=U`, but Menhir
     rejects it; ExpToSegment parenthesizes TupLabel under ProdProjection. */
  menhir_maketerm_equivalent_test(
    "Type projection of labeled field",
    {|type t = ? .(a=Int) in 1|},
  ),
  /* Only a bare name selects a field. A parenthesized label stays an
     expression in a label hole. */
  menhir_maketerm_equivalent_test(
    "Parenthesized label in dot",
    {|undefined . ((`l`))|},
  ),
  /* Menhir DOT tighter than `->`; printer must paren the arrow:
     `((()) -> Void) . {…}` not `(()) -> Void . {…}`. */
  menhir_maketerm_equivalent_test(
    "Type arrow then projection",
    {|`a`:((()) -> (Void)).({ let m })|},
  ),
  menhir_maketerm_equivalent_test(
    "Flat ProdExtension is right-assoc",
    {|undefined @< (Void) ... (()) ... (()) >|},
  ),
  menhir_maketerm_equivalent_test(
    "Ap with labeled arg and deferral",
    {|`a`(a=(()), _)|},
  ),
  menhir_maketerm_equivalent_test(
    "Ap with singleton labeled arg",
    {|f(a=1)|},
  ),
  /* Nested Test-as-hint: backpack must not steal HintedTest's `test` shard
     while typing the nested form; ExpToSegment always parens the hint. */
  gives_up_on_each_test(
    "Hinted test with nested test hint",
    [{|hint (test ? end) test `a` end|}],
  ),
  /* Face invalid tiles: Menhir lexes the same closed set as AST.invalid_token_examples. */
  menhir_maketerm_equivalent_test("Face invalid exp ^o^", {|^o^|}),
  menhir_maketerm_equivalent_test(
    "Face invalid typ o^o",
    {|type o^o = () in ?|},
  ),
  menhir_maketerm_equivalent_test(
    "Face invalid pat ?_?",
    {|let ?_? = 1 in ?|},
  ),
  /* Non-constructor sum entries: MakeTerm → BadEntry; Menhir must accept too. */
  menhir_maketerm_equivalent_test(
    "BadEntry sum term unit type",
    {|(()) @< (+ (())) >|},
  ),
  menhir_maketerm_equivalent_test(
    "Constructor named Int",
    {|undefined @< (+ Int) >|},
  ),
  menhir_maketerm_equivalent_test(
    "Variant preferred over BadEntry(TypVar)",
    {|undefined @< (+ A + B(Int)) >|},
  ),
  /* Bare TupLabel must print parenthesized — Menhir only accepts lab=… inside (…). */
  menhir_maketerm_equivalent_test(
    "Labeled exp field as singleton tuple",
    {|(a=1)|},
  ),
  menhir_maketerm_equivalent_test(
    "Labeled type field as singleton prod",
    {|use (a=Int) in 1|},
  ),
  /* An ascription binds tighter than an operator after its type: the `-`
     subtracts rather than starting an `->`. */
  menhir_maketerm_equivalent_test(
    "Subtraction after an ascription",
    {|1 : Int - y|},
  ),
  menhir_maketerm_equivalent_test(
    "Subtraction after an ascription, in parens",
    {|(x : Int - 1) * 2|},
  ),
  menhir_maketerm_equivalent_test(
    "List concatenation after an ascription",
    {|x : [Int] @ [2]|},
  ),
  menhir_maketerm_equivalent_test(
    "An arrow after an ascription's type is still an arrow",
    {|f : Int -> Int|},
  ),
  /* `_` names no module in either parser; `?` is a hole in both. */
  menhir_maketerm_equivalent_test(
    "Wildcard module binder",
    {|module _ = 1 in 2|},
  ),
  menhir_maketerm_equivalent_test(
    "Wildcard and hole module binders as module items",
    {|{ module _ = 1; module ? = 2 }|},
  ),
  menhir_maketerm_equivalent_test(
    "Labeled module def",
    {|module ? = (a=(())) in (())|},
  ),
  menhir_maketerm_equivalent_test(
    "Labeled module item def",
    {|{ module B = (_=`z`) }|},
  ),
  menhir_maketerm_equivalent_test(
    "Theorem labeled binder",
    {|theorem (a=_) = [] in (())|},
  ),
  menhir_maketerm_equivalent_test(
    "Quoted label as fix binder",
    {|fix `a` -> (())|},
  ),
  menhir_maketerm_equivalent_test(
    "Quoted label as forall binder",
    {|forall `a` -> (())|},
  ),
  menhir_maketerm_equivalent_test(
    "Quoted label as let binder",
    {|let `a` = 1 in ?|},
  ),
  /* Both parsers keep an invalid token on its own as a module item. */
  menhir_maketerm_equivalent_test(
    "Face invalid mod item o^o under Dot",
    {|typfun z -> ({ o^o }).B|},
  ),
  /* `case … end` has no Mod mold, so inside `{ }` its `| =>` carries the
     Any fallback mold until remolding revisits it. */
  menhir_maketerm_equivalent_test(
    "Case as module item",
    {|{ case _ | _ => 1 end }|},
  ),
  /* The `…-in` binder forms are no bare module items. Inside `{ }` the editor
     molds `let` as a module item's `let … =`, which has no `in` shard, so
     `{ let y = 1 in y }` is a module let whose definition is `1 in y` (`in`
     left as an unknown infix). Whether it should be is undecided (#2754), so
     Menhir leaves them to the editor's parser. Defensive printing
     parenthesizes such an item, so no generated term prints as one. */
  gives_up_on_each_test(
    "a let-in, a module-in or a type-in as a module item",
    [
      {|{ let y = 1 in y }|},
      {|{ module v = ? in 1 }|},
      {|{ type t = Int in 1 }|},
    ],
  ),
  /* A token no sort reads starts an expression item all the same, so what
     follows it keeps an expression's sorts: the `:` is an ascription and
     the `@<` a type application, as Menhir reads them. */
  menhir_maketerm_equivalent_test(
    "An unknown token starts a module item: ascribed",
    {|{ ^w^:(^_^) }|},
  ),
  menhir_maketerm_equivalent_test(
    "An unknown token starts a module item: applied to a type",
    {|{ 1; ^w^ @< (^_^) >; 2 }|},
  ),
  /* A type's operators bind alike in both parsers: `.` tightest, then `+`,
     then `->`. */
  menhir_maketerm_equivalent_test(
    "A sum type before an arrow",
    {|type T = A + B -> C in 1|},
  ),
  menhir_maketerm_equivalent_test(
    "An arrow type before a projection",
    {|1 : A -> B.c|},
  ),
  menhir_maketerm_equivalent_test(
    "A type projection before an arrow",
    {|1 : M.t -> Int|},
  ),
  /* The `;` inside parens is a sequence in both parsers, not a module
     separator, though it was typed inside the braces. */
  menhir_maketerm_equivalent_test(
    "Parenthesized sequence as module item",
    {|{ (9; 8) }|},
  ),
  /* Nested singleton tuple patterns `(_=(_=p))` agree in both parsers. */
  menhir_maketerm_equivalent_test(
    "Nested singleton tuple pattern in fun",
    {|fun (_=(_=?)) -> 1|},
  ),
  menhir_maketerm_equivalent_test(
    "Nested singleton tuple pattern in case rule",
    {|case _ | (_=(_=?)) => ? end|},
  ),
  menhir_maketerm_equivalent_test("bare sum entry hole", {|1 : (+ ?)|}),
  /* Parenthesizing or nesting the item is fine. */
  menhir_maketerm_equivalent_test(
    "case as module item is fine when parenthesized",
    {|{ (case _ | _ => 1 end) }|},
  ),
  menhir_maketerm_equivalent_test(
    "case nested in a module item is fine",
    {|{ fun x -> case x | _ => 1 end }|},
  ),
  menhir_maketerm_equivalent_test("Parenthesized deferral in ap", {|f((_))|}),
  menhir_maketerm_equivalent_test(
    "Unit applied to parenthesized deferral",
    {|(())((_))|},
  ),
  menhir_maketerm_equivalent_test(
    "Ascription as module item",
    {|{ x:String }|},
  ),
  menhir_maketerm_equivalent_test(
    "Invalid applicand in case body",
    {|case ? | _ => ^o^(1) end|},
  ),
  /* Generated sums carry one id, so the printer emits them without the
     leading `+`; a no-lead sum may then start with any atom, not just a
     constructor. */
  menhir_maketerm_equivalent_test(
    "No-lead sum headed by a quoted label",
    {|^x @< (`a` + a) >|},
  ),
  menhir_maketerm_equivalent_test(
    "No-lead sum headed by a hole",
    {|let x : ? + A = ? in x|},
  ),
  /* The `{ x:String }` item above, with a quoted label. */
  menhir_maketerm_equivalent_test(
    "Quoted-label ascription as module item",
    {|{ `b`:String }|},
  ),
  /* A list type's brackets enclose its element as parens do, so the printer
     writes a tuple or labeled element bare. */
  menhir_maketerm_equivalent_test(
    "List type of a labeled singleton",
    {|use [a=()] in []|},
  ),
  menhir_maketerm_equivalent_test(
    "List type of an explicitly unlabeled singleton",
    {|1 : [_=Int]|},
  ),
  menhir_maketerm_equivalent_test(
    "List type of a tuple",
    {|1 : [Int, String]|},
  ),
  menhir_maketerm_equivalent_test(
    "List type of a tuple with a labeled field",
    {|_ @< (Nat) > @< [g=Void, String] >|},
  ),
  menhir_maketerm_equivalent_test(
    "List type of a tuple as a fun parameter's ascription",
    {|fun x : [Int, b=String] -> x|},
  ),
  /* A number starts with a digit in both parsers, so `_.a` is a projection
     from `_` rather than one token. */
  menhir_maketerm_equivalent_test("Projection from an underscore", {|_.a|}),
  menhir_maketerm_equivalent_test(
    "Non-label after an underscore's dot",
    {|_.(())|},
  ),
  /* Nested `_=(_=e)`: both sides carry the print-invisible label, so
     comparing them has to peel it from both alike. */
  menhir_maketerm_equivalent_test(
    "Nested underscore-labeled singleton tuples",
    {|(_=(_=B))|},
  ),
  menhir_maketerm_equivalent_test(
    "Nested underscore-labeled singleton in a tuple",
    {|(c=1, _=(_=1))|},
  ),
  /* The extra parentheses make the tuple one argument. The `_` inside it
     does not defer this application. */
  menhir_maketerm_equivalent_test(
    "Parenthesized tuple ap arg containing a deferral",
    {|f((_, 1))|},
  ),
  menhir_maketerm_equivalent_test("Deferred ap argument list", {|f(_, 1)|}),
  /* `(_=e)` is a singleton labeled tuple, like `(lab=e)`, so it keeps its
     parens after a dot. */
  menhir_maketerm_equivalent_test(
    "Underscore-labeled singleton tuple as dot rhs",
    {|(()). (_=j)|},
  ),
  menhir_maketerm_equivalent_test(
    "Parenthesized underscore-labeled tuple as dot rhs",
    {|(1). ((_=j))|},
  ),
  /* A constructor's one labeled argument prints bare inside its parens. */
  menhir_maketerm_equivalent_test(
    "Singleton labeled constructor argument",
    {|type T = + A(a=Int) in 1|},
  ),
  menhir_maketerm_equivalent_test(
    "Singleton underscore-labeled constructor argument",
    {|type T = + A(_=Int) in 1|},
  ),
  /* A binder's ascription prints a labeled singleton type in one pair of
     parens, which every parenthesized-type position must read. */
  menhir_maketerm_equivalent_test(
    "Forall binder ascribed to a labeled singleton type",
    {|forall _:(a=()) -> 1|},
  ),
  menhir_maketerm_equivalent_test(
    "Fun binder ascribed to an underscore-labeled singleton type",
    {|fun x:(_=Int) -> x|},
  ),
  menhir_maketerm_equivalent_test(
    "Fix binder ascribed to a labeled singleton type",
    {|fix f:(a=Int) -> f|},
  ),
  /* A binder type's body takes in `...`, which binds tighter than the
     binder. The printer parenthesizes it, so only hand-written text has it
     bare. */
  menhir_maketerm_equivalent_test(
    "Poly body with a tuple extension",
    {|type T = poly a -> (x=a) ... (y=Int) in 1|},
  ),
  menhir_maketerm_equivalent_test(
    "Rec body with a tuple extension",
    {|type T = rec t -> (x=Int) ... (y=Int) in 1|},
  ),
  menhir_maketerm_equivalent_test(
    "Ascribed poly body with a tuple extension",
    {|let x : poly a -> (x=a) ... (y=Int) = ? in x|},
  ),
];

let found_read_back = [
  test_case("Both parsers read the printed recursive JSON type", `Quick, () =>
    check_printed_term(Fresh.Exp.asc(Fresh.Exp.int(1), BuiltinsADT.JSON.t))
  ),
  test_case(
    "Every base name survives as a sum constructor",
    `Quick,
    () => {
      let variants =
        List.map(BaseAtom.base_typs, ~f=name =>
          ConstructorMap.Variant(
            name,
            ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ()),
            None,
          )
        );
      check_printed_term(
        Fresh.Exp.asc(Fresh.Exp.int(1), Fresh.Typ.sum(variants)),
      );
    },
  ),
  /* Singleton TuplePat([p]) prints as `_=p`. */
  menhir_ast_roundtrip_test(
    "TuplePat([EmptyHole]) theorem round-trip",
    AST.(Theorem(TuplePat([EmptyHolePat]), TupleExp([]), ListExp([]))),
  ),
  /* Left-nested ProdExtension must print with parens; flat `A ... B ... C`
     is right-assoc in Menhir/MakeTerm. */
  menhir_ast_roundtrip_test(
    "Left-nested ProdExtension round-trip",
    AST.(
      TypAp(
        Undefined,
        ProdExtension(
          ProdExtension(VoidType, TupleType([])),
          TupleType([]),
        ),
      )
    ),
  ),
  menhir_ast_roundtrip_test(
    "Product projection immediately after a type argument",
    AST.(
      Asc(
        Var("x"),
        ProdProjection(
          PathInst(TypVar("F"), TypVar("A")),
          LabelType("x"),
        ),
      )
    ),
  ),
  /* Projection of an arrow needs RHS parens under Menhir DOT-vs-arrow. */
  menhir_ast_roundtrip_test(
    "ProdProjection of Arrow round-trip",
    AST.(
      TypAp(
        Undefined,
        ProdProjection(
          TupleType([]),
          ArrowType(UnknownType(EmptyHole), TupleType([])),
        ),
      )
    ),
  ),
  /* A bare TupLabel prints as `(a=(()))`, which Menhir reads as a one-field
     tuple. */
  menhir_ast_roundtrip_test(
    "Bare TupLabel ExpToSegment round-trip",
    AST.(TupLabel(Label("a"), TupleExp([]))),
  ),
  menhir_ast_roundtrip_test(
    "List type of a labeled field",
    AST.(
      Use(
        ArrayType(TupLabelType(LabelType("a"), TupleType([]))),
        ListExp([]),
      )
    ),
  ),
  /* Forms only the generator makes. */
  menhir_ast_roundtrip_test(
    "An error mark around a deferred argument",
    AST.(ApExp(Var("f"), DynamicErrorHole(Deferral, "DivideByZero"))),
  ),
  menhir_ast_roundtrip_test(
    "An error mark around a deferred type argument",
    AST.(
      Asc(
        EmptyHole,
        TypParamAp(TypVar("T"), IndicationTyp(ExplicitNonlabelType)),
      )
    ),
  ),
  menhir_ast_roundtrip_test(
    "An error mark around one of several type arguments",
    AST.(
      Asc(
        EmptyHole,
        TypParamAp(
          TypVar("T"),
          TypTuple([IntType, IndicationTyp(ExplicitNonlabelType)]),
        ),
      )
    ),
  ),
  menhir_ast_roundtrip_test(
    "An error mark around arguments, one of them deferred",
    AST.(
      ApExp(
        Var("f"),
        DynamicErrorHole(
          TupleExp([TupLabel(Label("a"), Deferral), Var("x")]),
          "DivideByZero",
        ),
      )
    ),
  ),
  menhir_ast_roundtrip_test(
    "A module's member that is a hole in a tuple of one",
    AST.(Module([ModItemExp(TupleExp([EmptyHole]))])),
  ),
  menhir_ast_roundtrip_test(
    "A literal alone in a tuple after a dot",
    AST.(Dot(Deferral, TupleExp([Atom(Int(Bigint.zero))]))),
  ),
  menhir_ast_roundtrip_test(
    "A use after a dot stops at the next list element",
    AST.(
      ListExp([
        Dot(Var("x"), Use(IntType, Var("x"))),
        Atom(Int(Bigint.zero)),
      ])
    ),
  ),
  menhir_ast_roundtrip_test(
    "Unit after a dot",
    AST.(Dot(Deferral, TupleExp([]))),
  ),
  menhir_ast_roundtrip_test(
    "Unit applied to ExplicitNonlabel",
    AST.(ApExp(TupleExp([]), ExplicitNonlabel)),
  ),
  menhir_ast_roundtrip_test(
    "Unit applied to parenthesized ExplicitNonlabel",
    AST.(ApExp(TupleExp([]), TupleExp([ExplicitNonlabel]))),
  ),
  menhir_ast_roundtrip_test(
    "Var applied to parenthesized ExplicitNonlabel",
    AST.(ApExp(Var("h"), TupleExp([ExplicitNonlabel]))),
  ),
  menhir_ast_roundtrip_test(
    "TypAp of ProdProjection with labeled unit",
    AST.(
      TypAp(
        ListExp([]),
        ProdProjection(
          TupleType([]),
          TupLabelType(LabelType("a"), TupleType([])),
        ),
      )
    ),
  ),
  menhir_ast_roundtrip_test(
    "Module TyAlias with BuiltinFun body",
    AST.(
      Module([
        ModItemExp(EmptyHole),
        ModItemModule(
          VarMPat("s"),
          TyAlias(VarTPat("y"), NatType, BuiltinFun("y")),
        ),
      ])
    ),
  ),
  /* A module item that is a hole or an invalid token, inside a wrapper that
     doesn't print, reads back Mod-sorted. */
  menhir_ast_roundtrip_test(
    "Dynamic-error-hole around a module item hole",
    AST.(Module([ModItemExp(DynamicErrorHole(EmptyHole, "DivideByZero"))])),
  ),
  menhir_ast_roundtrip_test(
    "Dynamic-error-hole around a module item invalid face",
    AST.(
      Module([
        ModItemExp(DynamicErrorHole(InvalidExp("^w^"), "DivideByZero")),
      ])
    ),
  ),
  menhir_ast_roundtrip_test(
    "Indication around a module item hole",
    AST.(Module([ModItemExp(IndicationExp(EmptyHole))])),
  ),
  menhir_ast_roundtrip_test(
    "Indication around a module item invalid face",
    AST.(Module([ModItemExp(IndicationExp(InvalidExp("$_$")))])),
  ),
  /* An invalid face is an Exp-sorted tile to MakeTerm, so a bare one left of a
     type infix — or anywhere in a bare sum — drags the type out of Typ sort and
     molds to an Exp MultiHole. ExpToSegment parenthesizes to pin the sort. */
  left_to_the_editor_test(
    "Invalid face left of arrow type",
    AST.(Asc(EmptyHole, ArrowType(InvalidTyp("^w^"), TupleType([])))),
  ),
  left_to_the_editor_test(
    "Invalid face left of type projection",
    AST.(Asc(EmptyHole, ProdProjection(InvalidTyp("^o^"), TupleType([])))),
  ),
  left_to_the_editor_test(
    "Invalid face left of prod extension",
    AST.(Asc(EmptyHole, ProdExtension(InvalidTyp("^w^"), IntType))),
  ),
  menhir_maketerm_print_equivalent_test(
    "Invalid face as bare sum entry",
    AST.(Asc(EmptyHole, SumTyp([BadEntry(InvalidTyp("^w^"))]))),
  ),
  menhir_maketerm_print_equivalent_test(
    "Invalid face as later bare sum entry",
    AST.(
      Asc(
        EmptyHole,
        SumTyp([Variant("A", None), BadEntry(InvalidTyp("^w^"))]),
      )
    ),
  ),
  menhir_maketerm_print_equivalent_test(
    "Invalid face as bare sum variant argument",
    AST.(Asc(EmptyHole, SumTyp([Variant("A", Some(InvalidTyp("^w^")))]))),
  ),
  /* A runtime error hole prints as what it wraps, so a labeled field under
     one is still a field of its tuple. */
  menhir_ast_roundtrip_test(
    "Labeled field under a dynamic error hole",
    AST.(
      TupleExp([
        ListExp([]),
        DynamicErrorHole(TupLabel(Label("a"), Var("f")), "DivideByZero"),
      ])
    ),
  ),
  /* Without the parentheses Menhir leaves a face before an infix to the
     editor's parser, which reads it (see "Two operators side by side" in
     Test_ExpToSegment). */
  menhir_maketerm_print_equivalent_test(
    "Invalid face ending an arrow left of a prod extension",
    AST.(
      Asc(
        EmptyHole,
        ProdExtension(
          ParenTyp(ArrowType(VoidType, InvalidTyp("^_^"))),
          ArrowType(StringType, NatType),
        ),
      )
    ),
  ),
];

/* FastParse gives Menhir the tokens that it has lexed already. The tree, or the
   error with its place, is that of the text. */
let lexed_once =
  test_case("Tokens parse as their text does", `Quick, () =>
    List.iter(
      [
        "let x = -1 in\n# a\nb # [x, 007, 1.50]",
        "{ let x = 1; let y = (x; 2) }",
        "",
        "let x = 1 in",
        "[1,\n 2,\n # c # +]\n",
        "(1, 2",
        "x : A ⧖ y",
        "(x : A ⧖ y)",
        "(1=1)",
      ],
      ~f=text => {
      switch (Haz3lcore.FastParse.lex_with_gaps(text)) {
      | None => fail("cannot lex " ++ text)
      | Some({ for_menhir, _ }) =>
        Test_ParserAgreement.check_lexed(
          text,
          Test_ParserAgreement.parse(() =>
            Haz3lcore.FastParse.parse_program(text)
          ),
          for_menhir,
        )
      }
    })
  );

let tests = [
  ("MenhirParser.Singleton", singleton_tests),
  /* Menhir reads the text as the term given (for full_parser_test, MakeTerm
     too), and its lexer and Conversion on their own. */
  ("MenhirParser", parse_cases @ found_parse @ [lexed_once]),
  /* Menhir and MakeTerm read the same text as the same term, or a known
     disagreement, pinned. */
  (
    "MenhirParser: agrees with MakeTerm",
    agreement_cases @ label_tests @ found_agreement,
  ),
  /* A term printed by ExpToSegment reads back through Menhir (and MakeTerm)
     as the term printed. */
  (
    "MenhirParser: printed terms read back",
    read_back_cases
    @ found_read_back
    @ base_constructors_read_back
    @ printed_programs_read_back
    @ theorem_names_read_back,
  ),
];
