open Alcotest;
open Haz3lcore;
open Poly;

/* The fast path's contract: on success, the zipped segment IS the source —
   same tokens, same whitespace, same comments — with molds from
   ExpToSegment. Printing it back must reproduce the input verbatim, and
   the editor's own reader (MakeTerm) must see the same term it would have
   seen through the typing parser. */

/* A hole that is not written shows as one, so that a `?` that is lost does. */
let print_seg = seg =>
  Printer.of_segment(~holes=Token.implicit_hole_marker, ~refractors=[], seg);

/* A module chunk, the realistic agent insert: type members, annotated values
   and functions with a multi-line case. */
let graph_module = {|module Graph = {
  type Model = ([(Int, Int)], Int);
  type Action = + Down(Int, Int) + Clear;
  let init : Model = ([(40, 40), (150, 40)], -1);
  let len : [(Int, Int)] -> Int = fun xs -> case xs | [] => 0 | _ :: tl => 1 + len(tl) end;
  let update = fun (m, a) : (Model, Action) ->
    let (nodes, sel) = m in
    case a
    | Clear => ([], -1)
    | Down(x, y) => (nodes @ [(x, y)], len(nodes))
    end;
  let view = fun m : Model -> Text("graph");
  let expand = fun m : Model -> m
} in ?|};

let verbatim = (name, txt) =>
  test_case(name, `Quick, () => {
    switch (FastParse.of_text(~root=Exp, txt)) {
    | None =>
      fail(
        "fast path rejected: "
        ++ name
        ++ " — "
        ++ Option.value(FastParse.bail_note^, ~default="no note"),
      )
    | Some(seg) =>
      check(
        testable(Fmt.string, String.equal),
        "verbatim roundtrip: " ++ name,
        txt,
        print_seg(seg),
      )
    }
  });

let same_term =
  Language.Equality.(
    equality({
      ...syntactic_settings,
      ignore_parens: false,
    }).
      exp
  );

let semantic = (name, txt) =>
  test_case(
    name ++ " (term parity)",
    `Quick,
    () => {
      let fast_term =
        FastParse.of_text(~root=Exp, txt)
        |> Option.map(~f=seg => MakeTerm.go(seg).term);
      let slow_term =
        Parser.to_segment(txt, ~root=Exp)
        |> Option.map(~f=seg => MakeTerm.go(seg).term);
      switch (fast_term, slow_term) {
      | (Some(f), Some(s)) =>
        check(
          bool,
          "MakeTerm reads both segments identically: " ++ name,
          true,
          same_term(f, s),
        )
      | _ => fail("a parser rejected: " ++ name)
      };
    },
  );

/* Whether a piece of a loaded program satisfies `pred`, at any depth. The hole
   tests look at pieces, as `print_seg` shows grout as `?` too. */
let has = (pred: Piece.t => bool, txt: string): bool => {
  let rec go = seg =>
    List.exists(seg, ~f=(p: Piece.t) =>
      pred(p)
      || (
        switch (p) {
        | Tile({ children, _ }) => List.exists(~f=go, children)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => false
        }
      )
    );
  go(Option.value_exn(FastParse.of_text(~root=Exp, txt)));
};
let is_grout = (p: Piece.t) =>
  switch (p) {
  | Grout(_) => true
  | Tile(_)
  | Secondary(_)
  | Projector(_) => false
  };
let is_hole_tile = (p: Piece.t) =>
  switch (p) {
  | Tile(t) => Tile.is_explicit_hole(t)
  | Grout(_)
  | Secondary(_)
  | Projector(_) => false
  };

/* `?` in `program` loads as a tile, and `¿` as grout. */
let hole_pieces = (name, program: string => string) =>
  test_case(
    name,
    `Quick,
    () => {
      let explicit = program("?");
      check(bool, "? gives a tile", true, has(is_hole_tile, explicit));
      check(bool, "? gives no Grout", false, has(is_grout, explicit));
      let implicit = program("\xc2\xbf");
      check(bool, "\xc2\xbf gives Grout", true, has(is_grout, implicit));
      check(
        bool,
        "\xc2\xbf gives no hole tile",
        false,
        has(is_hole_tile, implicit),
      );
    },
  );

let typed_at = (marked, typed) =>
  Test_Editing.perform(
    Test_TabDispatch.padding_zipper(marked),
    EditorKeys.typed(typed),
  );

/* typed key by key at the caret (¦) of a loaded program: each `(`, `[`
   or `{` typed opens its delimited form */
let delims_typed_in = (name, marked, typed) =>
  test_case(
    name ++ " (typed in place)",
    `Quick,
    () => {
      let z = typed_at(marked, typed);
      let rec lone = seg =>
        List.exists(seg, ~f=(p: Piece.t) =>
          switch (p) {
          | Tile(t) =>
            List.mem([["("], ["["], ["{"]], Tile.label(t), ~equal=(==))
            || List.exists(t.children, ~f=lone)
          | _ => false
          }
        );
      check(
        bool,
        "an opening delimiter without its form",
        false,
        lone(Zipper.unselect_and_zip(z)),
      );
    },
  );

let rejected = (name, txt) =>
  test_case(name ++ " (falls back)", `Quick, () => {
    check(
      bool,
      "fast path bails: " ++ name,
      true,
      FastParse.of_text(~root=Exp, txt) == None,
    )
  });

/* 2254/F164, F165: the types and binders of parameterized types. */
let parameterized_type_sources = [
  ("applied parameter type", "fun x : Option(Int) -> x"),
  ("applied parameter type, two arguments", "fun x : Either(Int, Bool) -> x"),
  ("curried application", "fun x : F(Int)(Bool) -> x"),
  ("deferred argument", "fun x : F(Int, _)(Bool) -> x"),
  ("applied parameter types", "fun x : Option(Int), y : [Option(Int)] -> x"),
  ("several poly binders", "fun f : poly a, b -> (a -> b) -> f"),
  ("parenthesized poly binders", "fun f : poly (a, b) -> (a -> b) -> f"),
  ("applied under poly", "fun f : poly a -> Option(a) -> f"),
  ("parenthesized abs binders", "type F = abs (a, b) -> (a, b) in 0"),
  ("one parenthesized binder", "typfun (a) -> 0"),
  ("doubled parentheses", "typfun ((a, b)) -> 0"),
  ("parentheses in a binder list", "typfun (a), b -> 0"),
  ("parenthesized parameter", "type T((a)) = a in 0"),
  ("parenthesized rec binder", "type T = rec (t) -> [t] in 0"),
  ("parenthesized alias", "type (T) = Int in 0"),
  ("a hole for a binder", "typfun ? -> 0"),
  ("a hole among binders", "typfun a, ? -> 0"),
  ("a hole for a poly binder", "fun f : poly ? -> Int -> f"),
  ("a hole for an abs binder", "type F = abs ? -> Int in 0"),
  ("a hole for an alias", "type ? = Int in 0"),
  ("a hole for a parameter", "type T(?) = Int in 0"),
];

/* On random programs, with other spaces and line breaks. */
let reads_what_is_written = {
  let skipped = QuickAndSlow.aim("texts left to the editor");
  QuickAndSlow.law(
    ~aims=[skipped],
    ~quick=30,
    ~count=2000,
    ~slow_cases=Test_MenhirFuzz.arb_fuzzed_full(),
    "what is read at once is the text, each written hole too",
    Test_MenhirFuzz.arb_fuzzed,
    ((text, choices)) => {
      let text = QCheck_Util.fuzz_whitespace(choices, text);
      switch (FastParse.of_text(~root=Exp, text)) {
      | Some(seg) =>
        String.equal(text, print_seg(seg))
        || QCheck.Test.fail_reportf(
             "%s\nis read as:\n%s",
             text,
             print_seg(seg),
           )
      /* It is typed instead. */
      | None => QuickAndSlow.discard(skipped)
      };
    },
  );
};

/* Probe arguments may be padded. MakeTerm.for_projection requires an
   unpadded term, so vary only the gaps within the test for folds. */
let wrapped_tests = (~gap, wrapper) => {
  open QCheck.Gen;
  let gen = {
    let* depth = int_range(1, 3);
    let* prefix = oneof_list(["", "#(日本)#"]);
    let* choices = array_size(pure(2 * depth + 2), int_bound(5));
    let+ suffix =
      String.equal(wrapper, "^^probe")
        ? oneof_list(["", ";", ";0"]) : pure("");
    let text =
      String.concat(List.init(depth, ~f=_ => wrapper ++ "(" ++ gap))
      ++ "test false end"
      ++ String.concat(List.init(depth, ~f=_ => gap ++ ")"));
    prefix ++ QCheck_Util.fuzz_whitespace(choices, text) ++ suffix;
  };
  QCheck.make(~print=Fn.id, gen);
};

let point_at = (text, n) => {
  let lines = String.split(String.prefix(text, n), ~on='\n');
  Util.Point.mk(
    ~row=List.length(lines) - 1,
    ~col=Util.Unicode.Width.columns_of_string(List.last_exn(lines)),
  );
};

let has_span = (text, spans, term, start, stop) =>
  SourceSpans.find(Language.Exp.rep_id(term), spans)
  == Some(
       Measured.{
         origin: point_at(text, start),
         last: point_at(text, stop),
       },
     );

/* Probes are metadata. A root other than Test means the test was lost. */
let test_span_is_written = (text, spans, term: Language.Exp.t) =>
  switch (term.term) {
  | Test(_) =>
    has_span(
      text,
      spans,
      term,
      String.substr_index_exn(text, ~pattern="test"),
      String.substr_index_exn(text, ~pattern="end") + 3,
    )
  | _ => false
  };

/* Each fold owns its invocation and leaves the enclosed test its own span. */
let fold_spans_are_written = (text, spans, term) => {
  let rec check = (term: Language.Exp.t, start, stop) =>
    if (start == String.substr_index_exn(text, ~pattern="test")) {
      test_span_is_written(text, spans, term);
    } else {
      switch (term.term) {
      | Projector({ kind: Fold, _ }, inner) =>
        has_span(text, spans, term, start, stop)
        && check(inner, start + String.length("^^fold("), stop - 1)
      /* Each generated invocation must have its own fold. */
      | _ => false
      };
    };
  check(
    term,
    String.substr_index_exn(text, ~pattern="^^fold"),
    String.length(text),
  );
};

/* An unfinished suffix may enclose the wrapped test in a sequence. */
let first_term = (property, text, spans, z) => {
  let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let first =
    switch (term.term) {
    | Seq(test, _) => test
    /* Only the semicolon suffix introduces a sequence. Every other
       root has to satisfy the property on its own. */
    | _ => term
    };
  property(text, spans, first);
};

/* The editor reads every probe. Menhir may decline a padded argument,
   but must read the same nesting with no padding. */
let check_readers = (~padded=false, property, text) => {
  let spans = ref(SourceSpans.empty);
  let first =
    switch (PersistentZipper.fast_load(~spans, ~root=Exp, text)) {
    | Ok((_, fast)) => property(text, spans^, fast)
    | Error(why) when padded && String.is_prefix(why, ~prefix="menhir:") =>
      true
    | Error(why) =>
      QCheck.Test.fail_reportf("fast parse of %S: %s", text, why)
    };
  let slow = MarkerParse.of_text(~spans, ~root=Exp, text) |> Option.value_exn;
  first && property(text, spans^, slow);
};

/* Each wrapper spans its own trigger and closing parenthesis. A surrounding
   probe contributes no columns to that span or to the operand inside. */
let folded_value_spans = (text, spans, z) => {
  let point = col => Util.Point.mk(~row=0, ~col);
  let rec visit = (start, stop, seg: Segment.t) =>
    switch (seg) {
    | [p] =>
      SourceSpans.find(Piece.id(p), spans)
      == Some(
           Measured.{
             origin: point(start),
             last: point(stop),
           },
         )
      && (
        switch (p) {
        | Projector(pr) =>
          visit(
            start + String.length("^^fold("),
            stop - 1,
            Piece.unparenthesize(pr.syntax),
          )
        | Tile(_) =>
          String.equal(String.slice(text, start, stop), print_seg(seg))
        | Secondary(_)
        | Grout(_) => false
        }
      )
    /* Each generated level contains exactly one fold or one atom. */
    | []
    | [_, _, ..._] => false
    };
  let start = String.substr_index_exn(text, ~pattern="^^fold");
  visit(start, String.length(text) - (start == 0 ? 0 : 1), Zipper.zip(z));
};

let folded_values = {
  open QCheck.Gen;
  let* depth = int_range(1, 3);
  /* A name may be an opening keyword until its next character is read. */
  let* operand =
    oneof([
      map(Int.to_string, int_bound(999)),
      oneof_list(["letter", "functor", "iffy", "testset"]),
    ]);
  let+ probe = bool;
  let text =
    List.fold(List.init(depth, ~f=Fn.id), ~init=operand, ~f=(s, _) =>
      "^^fold(" ++ s ++ ")"
    );
  probe ? "^^probe(" ++ text ++ ")" : text;
};

let written_spans =
  QuickAndSlow.law(
    ~quick=8,
    ~count=100,
    "a test spans exactly its written text through nested probes",
    wrapped_tests(~gap=" ", "^^probe"),
    check_readers(~padded=true, first_term(test_span_is_written)),
  )
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=100,
      "both readers preserve a test span through unpadded nested probes",
      wrapped_tests(~gap="", "^^probe"),
      check_readers(first_term(test_span_is_written)),
    )
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=50,
      "each fold and its operand span their own written text",
      QCheck.make(~print=Fn.id, folded_values),
      check_readers(folded_value_spans),
    )
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=100,
      "each fold spans its own invocation around a test",
      wrapped_tests(~gap="", "^^fold"),
      check_readers(first_term(fold_spans_are_written)),
    );

/* A probe of several entries occupies one slot. Its printed boundary
   encloses those entries, and survives the next load. */
let tuple_probe_keeps_its_slot = ((source, grouped)) => {
  let fast = text =>
    switch (PersistentZipper.fast_load(~root=Exp, text)) {
    | Ok((_, z)) => z
    | Error(why) => fail(text ++ " did not load fast: " ++ why)
    };
  let expected = fast(grouped);
  let term = z => MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let same = z =>
    String.equal(Printer.of_zipper(z), grouped)
    && Language.Equality.syntactic.exp(term(expected), term(z));
  same(fast(source))
  && same(
       Parser.to_zipper(~root=Exp, ~loading=true, source) |> Option.value_exn,
     )
  && same(expected)
  || QCheck.Test.fail_reportf(
       "tuple_probe_keeps_its_slot: %s, expected %s",
       source,
       grouped,
     );
};

/* Pasting a bare trigger in an empty slot retains its pin and both entries. */
let paste_keeps_two_entries = ((place, source, grouped)) => {
  let z =
    Test_Editing.perform(
      Test_Editing.parse_zipper(place("¦")),
      [Paste(source)],
    );
  let two =
    switch (MakeTerm.from_zip_for_sem(z, ~root=Exp).term.term) {
    | Parens({ term: Tuple([_, _]), _ })
    | Ap(Forward, _, { term: Tuple([_, _]), _ })
    | ListLit(([_, _], _)) => true
    | _ => false
    };
  two
  && String.equal(Printer.of_zipper(z), place(grouped))
  || QCheck.Test.fail_reportf(
       "paste_keeps_two_entries: %s became %s",
       place(source),
       Printer.of_zipper(z),
     );
};

/* Setting the first entry aside must not turn the probe into a whole file. */
let cut_keeps_tuple = ((_, _, _, source, _)) =>
  Test_ParserPieces.reads_as_typed(~root=Exp, ~loading=true, "1, " ++ source);

/* Fast loading and typing agree on where a probe at the start of a file ends. */
let tuple_probe_boundary =
    ((lead_src, lead_out), (trail_src, trail_out), source, grouped) =>
  List.for_all(
    [
      (lead_src ++ source ++ trail_src, lead_out ++ source ++ trail_out),
      (
        lead_src ++ source ++ trail_src ++ "+3",
        lead_out ++ grouped ++ trail_out ++ "+3",
      ),
    ],
    ~f=((text, _) as pair) =>
    tuple_probe_keeps_its_slot(pair)
    && Test_ParserPieces.recovers_as_a_file(text)
    || QCheck.Test.fail_reportf("tuple_probe_boundary: %s", text)
  );

let trivia = {
  open QCheck.Gen;
  let atom =
    oneof_list([
      (" ", " "),
      ("\t", " "),
      ("\n", "\n"),
      ("#(c)#", "#(c)#"),
    ]);
  let+ parts = list_size(int_range(0, 3), atom);
  (
    String.concat(List.map(parts, ~f=fst)),
    String.concat(List.map(parts, ~f=snd)),
  );
};

let tuple_probes = {
  open QCheck.Gen;
  let gen = {
    let* leading = trivia;
    let* trailing = trivia;
    let* entries = list_size(int_range(2, 5), int_range(0, 100));
    let* left = bool;
    let* (before, after) =
      oneof_list([("(", ")"), ("[", "]"), ("f(", ")")]);
    let+ kind = oneof_list(["^^probe", "^^statics"]);
    let tuple =
      String.concat(~sep=", ", List.map(entries, ~f=Int.to_string));
    let place = x => before ++ (left ? x ++ ", 3" : "3, " ++ x) ++ after;
    let mark = x => kind ++ "(" ++ x ++ ")";
    (leading, trailing, place, mark(tuple), mark("(" ++ tuple ++ ")"));
  };
  QCheck.make(
    ~print=
      (((lead, _), (trail, _), place, source, _)) =>
        Printf.sprintf("%S | %s", lead ++ source ++ trail, place(source)),
    gen,
  );
};

let tests = (
  "FastParse",
  QuickAndSlow.law(
    ~quick=2,
    ~count=60,
    "tuple_probe_boundary, tuple_probe_keeps_its_slot and paste_keeps_two_entries",
    tuple_probes,
    ((leading, trailing, place, source, grouped)) =>
    tuple_probe_boundary(leading, trailing, source, grouped)
    && tuple_probe_keeps_its_slot((place(source), place(grouped)))
    && paste_keeps_two_entries((place, source, grouped))
  )
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=20,
      "cut_keeps_tuple",
      tuple_probes,
      cut_keeps_tuple,
    )
  @ [
    test_case("a probe inside or around a fold shows its sample", `Quick, () =>
      List.iter(
        [
          ("^^fold(^^probe(1,2))", "^^fold(⟦(1,2)⟧)     ≡ (1, 2)"),
          ("^^fold(^^probe((1,2)))", "^^fold(⟦(1,2)⟧)     ≡ (1, 2)"),
          ("^^probe(^^fold(1))", "⟦^^fold(1)⟧     ≡ 1"),
          ("^^fold(^^probe(1,\n2))", "^^fold(⟦(1,\n2)⟧)     ≡ (1, 2)"),
        ],
        ~f=((text, expected)) =>
        switch (PersistentZipper.fast_load(~root=Exp, text)) {
        | Error(why) => fail(why)
        | Ok((_, z)) =>
          check(string, text, expected, Test_Editing.shown_probes(z))
        }
      )
    ),
    test_case(
      "a collapsed fold hides inner probes and keeps an outer probe",
      `Quick,
      () =>
      List.iter(
        [
          ("^^fold(^^probe(1,2))", {|⋱|}),
          ("^^probe(^^fold(1))", {|⟦⋱⟧     ≡ 1|}),
          ("^^probe(^^fold(^^probe(1,2)))", {|⟦⋱⟧     ≡ (1, 2)|}),
        ],
        ~f=((text, expected)) =>
        switch (PersistentZipper.fast_load(~root=Exp, text)) {
        | Error(why) => fail(why)
        | Ok((_, z)) =>
          check(
            string,
            text,
            expected,
            Test_Editing.shown_probes(
              ~projector_to_segment=CompositionView.Local.projector_to_segment,
              z,
            ),
          )
        }
      )
    ),
    test_case(
      "a bare tuple probe loads at the root and in patterns and types",
      `Quick,
      () =>
      List.iter(
        [
          ("^^probe(1, 2)", "^^probe(1, 2)"),
          ("^^probe(1,2) ", "^^probe(1,2) "),
          ("^^probe(1,2)\t", "^^probe(1,2) "),
          ("^^probe(1,2)\t#(c)#", "^^probe(1,2) #(c)#"),
          (" #(c)# ^^probe(1,2)", " #(c)# ^^probe(1,2)"),
          ("^^probe(1,2)#(c)#", "^^probe(1,2)#(c)#"),
          ("^^probe(1,2)#(c)#+3", "^^probe((1,2))#(c)#+3"),
          ("[^^probe(1, 2), (3, 4)]", "[^^probe((1, 2)), (3, 4)]"),
          ("(^^probe(a = 1, b = 2), 3)", "(^^probe((a = 1, b = 2)), 3)"),
          (
            "let (^^probe(x, y), z) = t in z",
            "let (^^probe((x, y)), z) = t in z",
          ),
          (
            "v : (^^statics(Int, Bool), Int)",
            "v : (^^statics((Int, Bool)), Int)",
          ),
        ],
        ~f=pair =>
        check(bool, fst(pair), true, tuple_probe_keeps_its_slot(pair))
      )
    ),
    test_case(
      "a saved gap records its origin",
      `Quick,
      () => {
        let gap = Grout.mk(Convex);
        let sexp = Grout.sexp_of_t(gap) |> Sexplib.Sexp.to_string;
        check(
          bool,
          "explicit false",
          true,
          String.is_substring(sexp, ~substring="(written false)"),
        );
        check(
          bool,
          "S-expression",
          false,
          Grout.t_of_sexp(Sexplib.Sexp.of_string(sexp)).written,
        );
        check(
          bool,
          "JSON",
          false,
          Grout.t_of_yojson(Grout.yojson_of_t(gap)).written,
        );
      },
    ),
    test_case(
      "a saved hole requires its origin in S-expressions",
      `Quick,
      () => {
        let sexp =
          Grout.mk(Convex)
          |> Grout.sexp_of_t
          |> Sexplib.Sexp.to_string
          |> String.substr_replace_all(~pattern="(written false)", ~with_="")
          |> Sexplib.Sexp.of_string;
        switch (Grout.t_of_sexp(sexp)) {
        | exception (Sexplib.Conv.Of_sexp_error(_)) => ()
        | _ => fail("accepted a hole without written")
        };
      },
    ),
    test_case(
      "a saved hole requires its origin in JSON",
      `Quick,
      () => {
        let fields =
          Grout.mk(Convex) |> Grout.yojson_of_t |> Yojson.Safe.Util.to_assoc;
        let json =
          `Assoc(List.Assoc.remove(fields, "written", ~equal=String.equal));
        switch (Grout.t_of_yojson(json)) {
        | exception (Ppx_yojson_conv_lib.Yojson_conv.Of_yojson_error(_)) => ()
        | _ => fail("accepted a hole without written")
        };
      },
    ),
    semantic("nullary module parameter", "module M () = x in x"),
    semantic("last module parameter is empty", "module M(X)() = x in x"),
    semantic("nullary module item", "{ module M() = x }"),
    semantic("nullary signature item", "x : { module M() : S }"),
    semantic("explicit unit parameter", "module M(()) = x in x"),
    semantic("nullary binding and call", "let f() = 1 in f()"),
    semantic("capitalized label", "x.A"),
    semantic("ascribed module item", "{ x : Int }"),
    semantic("nonrec on a family", "type nonrec T(a) = [T(a)] in 1"),
    semantic("a nonrec module item", "{ type A = T; type nonrec T = Int }"),
    semantic(
      "a nonrec signature item",
      "type S = { type nonrec T = [T] } in 1",
    ),
    semantic(
      "nonrec as a value and label",
      "let nonrec = 1 in (nonrec=nonrec, y=0)",
    ),
    verbatim("nonrec around grouped names", "type nonrec (T) = [(T)] in 0"),
    verbatim(
      "interleaved parameters",
      "module F@<a>(X : S(a)) = { let k(x:a)@<b>(y:b) = x } in F",
    ),
    verbatim("simple binding", "let x = 1 in x + 1"),
    verbatim(
      "multiline with comment",
      "let x = 1 in # a comment \nlet y = 2 in\n\nx + y",
    ),
    verbatim(
      "module with members",
      "let m = {\n  let a = 1;\n\n  let b = fun x, y -> x + y\n} in m",
    ),
    verbatim(
      "module binders",
      "module M : A : Int = { module ? = 1; module _ = 2 } in module Void = 3 in 4",
    ),
    semantic(
      "module binders",
      "module M : A : Int = { module ? = 1; module _ = 2 } in module Void = 3 in 4",
    ),
    test_case("\xc2\xbf as a module binder lands as Grout", `Quick, () =>
      check(
        option(string),
        "printed",
        Some("module \xc2\xbf = 1 in 2"),
        FastParse.of_text(~root=Exp, "module \xc2\xbf = 1 in 2")
        |> Option.map(
             ~f=Printer.of_segment(~holes="\xc2\xbf", ~refractors=[]),
           ),
      )
    ),
    verbatim("hole", "let x = ? in x"),
    semantic("whole signature item hole", "{} : { ? }"),
    semantic(
      "item and name holes",
      "type S = { let ?; ?; type T = Int; module ? } in 1",
    ),
    hole_pieces("a signature item hole keeps its spelling", hole =>
      "type S = { let x : Int; " ++ hole ++ " } in 1"
    ),
    test_case(
      "an integer must match its own print",
      `Quick,
      () => {
        check(
          bool,
          "same value",
          true,
          FastParse.int_matches_print("0_07", "7"),
        );
        check(
          bool,
          "other value",
          false,
          FastParse.int_matches_print("0_07", "8"),
        );
        check(
          bool,
          "other sort",
          false,
          FastParse.int_matches_print("0_07", "7.0"),
        );
      },
    ),
    test_case(
      "float spellings match by the float they spell",
      `Quick,
      () => {
        let matches = (expected, a, b) =>
          check(
            bool,
            a ++ " and " ++ b,
            expected,
            FastParse.float_equal_toks(a, b),
          );
        matches(true, "400.000", "400.0");
        matches(false, "-0.0", "0.0");
      },
    ),
    hole_pieces("? lands as explicit tile, \xc2\xbf as Grout", hole =>
      "let x = " ++ hole ++ " in x"
    ),
    hole_pieces(
      "? as a module binder lands as explicit tile, \xc2\xbf as Grout", hole =>
      "module " ++ hole ++ " = 1 in 2"
    ),
    verbatim("binding-chain fragment", "let helper = fun x -> x * 2 in"),
    verbatim(
      "multiline fragment",
      "let a = 1 in\nlet b = fun x, y ->\n  x + y\nin",
    ),
    verbatim("string with tricky content", {|let s = "a # b { c" in s|}),
    verbatim("paren tuple in exp position", "let x = (1, 2) in x"),
    verbatim(
      "funlet named-function form",
      "let f(x: Int, y: Int): Int = x + y in f(1, 2)",
    ),
    verbatim(
      "funlet module member",
      "let m = {\n  let g(x: Int): Int = x + 1\n} in m.g(2)",
    ),
    semantic("funlet named-function form", "let f(x, y) = x + y in f(1, 2)"),
    verbatim(
      "float literals keep their source spelling",
      "let x = 400.0 in let y = 250. in x +. y *. 2.",
    ),
    verbatim(
      "type alias keeps aliased-type parens",
      "type Model = ([Int], [(Int, Int)]) in 1",
    ),
    semantic(
      "type alias of an unparenthesized tuple",
      "type t = Int, Bool in let x : t = (1, true) in x",
    ),
    semantic(
      "list of an unparenthesized tuple type",
      "type t = [Int, Bool] in 1",
    ),
    semantic("type application to an unparenthesized tuple", "f@<Int, Bool>"),
    semantic(
      "type alias of an unparenthesized labeled tuple",
      "type t = x=Int, y=Bool in let v : t = (x=1, y=true) in v",
    ),
    semantic(
      "list of an unparenthesized labeled tuple type",
      "type t = [x=Int, y=Bool] in 1",
    ),
    verbatim(
      "list of an unparenthesized tuple type",
      "type t = [Int, Bool] in 1",
    ),
    verbatim("type application to an unparenthesized tuple", "f@<Int, Bool>"),
    semantic("simple binding", "let x = 1 in x + 1"),
    semantic(
      "type alias with paren tuple type",
      "type T = (Int, Bool) in let x : T = (1, true) in x",
    ),
    semantic("module with members", "let m = { let a = 1; let b = 2 } in m"),
    semantic(
      "a module's last member a hole",
      "let m = {\n  let a = 1;\n  ?\n} in m",
    ),
    semantic(
      "bare tuples at a member",
      "let m = {\n  let a, b = 1, 2;\n  let c = a, b\n} in m",
    ),
    semantic("a labeled bare tuple at a let", "let a = x=1, y=2 in a.y"),
    semantic(
      "a labeled bare tuple at a member",
      "let m = {\n  let a = x=1, y=2;\n  let b, c = 1, z=3\n} in m",
    ),
    semantic(
      "a member destructuring a labeled tuple",
      "let m = {\n  let (a, b=c) = (1, b=2)\n} in m",
    ),
    test_case(
      "the typing parser's pieces end at a member's `;`",
      `Quick,
      () => {
        let name = "a_name_long_enough_that_the_typing_parser_splits_its_text_after_it";
        let src =
          "let f = fun x ->\n  let "
          ++ name
          ++ " = x + 1 in\n  let b = "
          ++ name
          ++ " + 2 in\n  b;\nf(1)";
        let members =
          List.filter(
            Option.value_exn(Parser.to_segment(src, ~root=Mod)),
            ~f=(p: Piece.t) =>
            switch (p) {
            | Tile(t) => Tile.label(t) == ["let", "="]
            | _ => false
            }
          );
        check(int, "members", 1, List.length(members));
      },
    ),
    test_case(
      "at a Mod root the typing parser still splits after a member's `;`",
      `Quick,
      () => {
        let settled = txt =>
          Parser.to_zipper(~root=Mod, txt)
          |> Option.value_exn
          |> Parser.split_settled(~root=Mod)
          |> Option.map(~f=((seg, _)) =>
               Printer.of_segment(~holes="?", ~refractors=[], seg)
             );
        check(
          option(string),
          "after `;`",
          Some("let a = 1;"),
          settled("let a = 1; "),
        );
        check(
          option(string),
          "in a definition",
          None,
          settled("let a = 1 + "),
        );
      },
    ),
    delims_typed_in(
      "a case's scrutinee in parens, among members",
      "let m = {\n  let a = 1;\n  ¦\n} in m",
      "case (a)",
    ),
    delims_typed_in(
      "a case's scrutinee a list, among members",
      "let m = {\n  let a = 1;\n  ¦\n} in m",
      "case [a]",
    ),
    delims_typed_in(
      "a case's scrutinee a module, among members",
      "let m = {\n  let a = 1;\n  ¦\n} in m",
      "case {let b = a}",
    ),
    test_case(
      "a case among a module's members",
      `Quick,
      () => {
        let marked = "let m = {\n  let a = 1;\n  ¦\n} in m";
        let input = "case a | _ => 1 end";
        let typed = typed_at(marked, input);
        let text =
          String.substr_replace_first(marked, ~pattern="¦", ~with_=input);
        let loaded = Parser.to_segment(~root=Exp, text) |> Option.value_exn;
        check(
          bool,
          "same case typed and loaded",
          true,
          same_term(
            MakeTerm.go(Zipper.unselect_and_zip(typed)).term,
            MakeTerm.go(loaded).term,
          ),
        );
      },
    ),
    semantic("case with ctor pats", "case a | Down(x, y) => x | Up => 0 end"),
    rejected("unbalanced brace", "let m = { let a = 1 in m"),
    test_case("projector trigger materializes", `Quick, () => {
      switch (
        FastParse.of_text(
          ~materialize=Triggers.invoked_projector,
          ~root=Exp,
          "let x = ^^slider(50) in x",
        )
      ) {
      | None =>
        fail(
          "trigger should fast-path: "
          ++ Option.value(FastParse.bail_note^, ~default=""),
        )
      | Some(seg) =>
        let has_projector =
          List.exists(
            ~f=
              (p: Piece.t) =>
                switch (p) {
                | Tile({ children, _ }) =>
                  List.exists(
                    ~f=
                      List.exists(~f=q =>
                        switch ((q: Piece.t)) {
                        | Projector(_) => true
                        | _ => false
                        }
                      ),
                    children,
                  )
                | Projector(_) => true
                | _ => false
                },
            seg,
          );
        check(bool, "projector piece present", true, has_projector);
      }
    }),
    test_case(
      "fragment load regrouts: pins reprint, save is a fixed point (#2450)",
      `Quick,
      () => {
        let text = "let f = fun x -> x + 1 in\n^^probe(f(1));\n^^probe(f(2));";
        let z = PersistentZipper.from_backup_text(text, ~root=Exp);
        check(int, "two manual pins", 2, List.length(z.refractors.manuals));
        let out = String.strip(MarkerParse.to_text(z));
        check(
          bool,
          "reprint ends with the materialized hole marker",
          true,
          String.is_suffix(out, ~suffix="\xc2\xbf"),
        );
        let z2 = PersistentZipper.from_backup_text(out, ~root=Exp);
        check(
          int,
          "pins survive reload",
          2,
          List.length(z2.refractors.manuals),
        );
        check(
          string,
          "fixed point",
          out,
          String.strip(MarkerParse.to_text(z2)),
        );
      },
    ),
    test_case("refractor pins collected and reprinted", `Quick, () =>
      List.iter(
        ["let a = 1 in\n^^probe(a + 1)", "^^probe(A : +A + B)"],
        ~f=text => {
          let z = PersistentZipper.from_backup_text(text, ~root=Exp);
          check(int, "one manual pin", 1, List.length(z.refractors.manuals));
          let (_, entry: ZipperBase.Refractor.entry) =
            List.hd_exn(z.refractors.manuals);
          check(
            bool,
            "pin is a Probe",
            true,
            entry.kind == Language.ProjectorKind.Probe,
          );
          check(
            string,
            "pin reprints as its trigger",
            text,
            String.strip(MarkerParse.to_text(z)),
          );
        },
      )
    ),
    test_case(
      "nested triggers: refractor pinned on a projector",
      `Quick,
      () => {
        let text = "let a = ^^probe(^^slider(50)) in a";
        /* the fast path itself must handle the nest, not the fallback */
        let parsed: FastParse.parsed =
          switch (
            FastParse.parsed_of_text(
              ~materialize=Triggers.invoked_projector,
              ~collect_refractors=true,
              ~root=Exp,
              text,
            )
          ) {
          | Ok(p) => p
          | Error(why) => failwith("nested trigger bailed fast path: " ++ why)
          };
        check(
          int,
          "one refractor collected",
          1,
          List.length(parsed.refractors),
        );
        check(
          bool,
          "wrapped projector materialized",
          true,
          List.exists(parsed.segment, ~f=(p: Piece.t) =>
            switch (p) {
            | Tile({ children, _ }) =>
              List.exists(children, ~f=child =>
                List.exists(child, ~f=(p: Piece.t) =>
                  switch (p) {
                  | Projector({ kind: Slider, _ }) => true
                  | _ => false
                  }
                )
              )
            | _ => false
            }
          ),
        );
        /* end-to-end: the load path pins the probe and reprints verbatim */
        let z = PersistentZipper.from_backup_text(text, ~root=Exp);
        check(int, "one manual pin", 1, List.length(z.refractors.manuals));
        check(
          string,
          "nest reprints as written",
          text,
          String.strip(MarkerParse.to_text(z)),
        );
      },
    ),
    test_case(
      "probe_table renderer option round-trips",
      `Quick,
      () => {
        let text = "let a = 1 in\n^^probe_table(a + 1)";
        let z = PersistentZipper.from_backup_text(text, ~root=Exp);
        let (_, entry: ZipperBase.Refractor.entry) =
          List.hd_exn(z.refractors.manuals);
        check(
          bool,
          "model selects the table renderer",
          true,
          Util.StringUtil.plain_search("table", entry.model, 0) >= 0,
        );
        check(
          string,
          "_table reprints",
          text,
          String.strip(MarkerParse.to_text(z)),
        );
      },
    ),
    test_case(
      "edge whitespace: writer's final newline stripped, blank lines kept",
      `Quick,
      () => {
        /* one final newline = the writer's artifact; the second trailing
           newline and the leading blank line + indent are content */
        let text = "\n  1 + 2\n\n";
        let z = PersistentZipper.from_backup_text(text, ~root=Exp);
        check(
          string,
          "persist round-trips edge whitespace",
          text,
          PersistentZipper.persist(z).backup_text,
        );
        /* the doc-slide unchanged-check compares this print against the
           stored text minus its final newline (ScratchMode.persist) */
        let seg = Zipper.unselect_and_zip(z);
        check(
          string,
          "print equals stored text minus final newline",
          Util.StringUtil.strip_final_newline(text),
          MarkerParse.seg_to_text(~refractors=z.refractors.manuals, seg),
        );
      },
    ),
    test_case("refractor trigger still bails", `Quick, () => {
      check(
        bool,
        "probe trigger bails",
        true,
        FastParse.of_text(
          ~materialize=Triggers.invoked_projector,
          ~root=Exp,
          "let x = ^^probe(1 + 2) in x",
        )
        == None,
      )
    }),
    test_case(
      "text slide loads with caret at the top",
      `Quick,
      () => {
        let z =
          PersistentZipper.unpersist(
            PersistentZipper.of_text("let x = 1 in\nlet y = 2 in\nx + y"),
            ~root=Exp,
          );
        let (before_caret, _) = z.relatives.siblings;
        check(bool, "nothing precedes the caret", true, before_caret == []);
      },
    ),
    test_case(
      "A long list is one flat segment, including in a module",
      `Slow,
      () => {
        let entries = List.init(6001, ~f=i => Int.to_string(- i - 100));
        let list = "[" ++ String.concat(~sep=", ", entries) ++ "]";
        List.iter(
          [(Language.Sort.Exp, list), (Mod, "let xs = " ++ list)],
          ~f=((root, text)) =>
          check(
            option(string),
            Language.Sort.show(root),
            Some(text),
            FastParse.of_text(~root, text) |> Option.map(~f=print_seg),
          )
        );
      },
    ),
    test_case("mod root wraps and unwraps", `Quick, () => {
      check(
        bool,
        "member chunk fast-paths at Mod root",
        true,
        FastParse.of_text(~root=Mod, "let x = 1") != None,
      )
    }),
  ]
  @ List.concat_map(parameterized_type_sources, ~f=((name, src)) =>
      [verbatim(name, src), semantic(name, src)]
    )
  @ [
    test_case(
      "graph module chunk: verbatim + fast",
      `Quick,
      () => {
        let t0 = Stdlib.Sys.time();
        switch (FastParse.of_text(~root=Exp, graph_module)) {
        | None => fail("fast path rejected the graph program")
        | Some(seg) =>
          let ms = (Stdlib.Sys.time() -. t0) *. 1000.;
          printf("FASTPARSE-PERF: graph program in %.1fms\n", ms);
          check(
            testable(Fmt.string, String.equal),
            "graph module chunk verbatim",
            graph_module,
            print_seg(seg),
          );
          check(bool, "under 250ms", true, ms < 250.);
        };
      },
    ),
    test_case(
      "a recovered name includes its keyword prefix",
      `Quick,
      () => {
        let spans = ref(SourceSpans.empty);
        let z =
          MarkerParse.of_text(~spans, ~root=Exp, "letter;#")
          |> Option.value_exn;
        let name = List.hd_exn(Zipper.zip(z));
        check(
          bool,
          "all of letter",
          true,
          SourceSpans.find(Piece.id(name), spans^)
          == Some(
               Measured.{
                 origin: Util.Point.zero,
                 last: Util.Point.mk(~row=0, ~col=6),
               },
             ),
        );
      },
    ),
    test_case(
      "a missing operator has zero width after the written spaces",
      `Quick,
      () => {
        let spans = ref(SourceSpans.empty);
        let z =
          MarkerParse.of_text(~spans, ~root=Exp, "^^probe(\n1    22)#")
          |> Option.value_exn;
        switch (Segment.holes(Zipper.zip(z))) {
        | [hole] =>
          let point = Util.Point.mk(~row=1, ~col=5);
          check(
            bool,
            "insertion point before 22",
            true,
            SourceSpans.find(hole.id, spans^)
            == Some(
                 Measured.{
                   origin: point,
                   last: point,
                 },
               ),
          );
        | []
        | [_, _, ..._] => fail("expected one missing operator")
        };
      },
    ),
  ]
  @ reads_what_is_written
  @ written_spans,
);
