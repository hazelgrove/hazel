open Alcotest;
open Language;

let label_quoting = (written, expected) =>
  test_case(
    Printf.sprintf("label %s prints as %s", written, expected), `Quick, () =>
    check(
      string,
      written,
      expected,
      Token.quote_label_when_necessary(written),
    )
  );

let tests = (
  "Token",
  [
    label_quoting("a", "a"),
    label_quoting("Foo", "Foo"),
    label_quoting("Foo.bar", "`Foo.bar`"),
    label_quoting("in", "`in`"),
    label_quoting("a b", "`a b`"),
    label_quoting("theorem", "`theorem`"),
    label_quoting("forall", "`forall`"),
    label_quoting("val", "val"),
    /* a form word still molds as a label where its form does not apply */
    test_case("a form word is still a label name", `Quick, () =>
      check(Alcotest.bool, "val", true, Token.is_label_name("val"))
    ),
    /* A form's delimiter word may lex as its form where a label belongs;
       printing quotes exactly those, so every label reads back */
    test_case(
      "a label named after a form word is quoted exactly when it must be",
      `Quick,
      () => {
        /* the label of (written=y) as a type and as a pattern */
        let annotated = written =>
          switch (
            Haz3lcore.Parser.to_term(
              Printf.sprintf("fun (%s=y) : (%s=y) -> y", written, written),
              ~root=Exp,
            )
          ) {
          | Some({ term: Fun({ term: Asc(p, t), _ }, _, _, _), _ }) =>
            switch (Pat.strip_wrappers(p).term, Typ.strip_wrappers(t).term) {
            | (Tuple([Labeled(_, l1, _)]), Prod([Labeled(_, l2, _)])) =>
              Some((l1.term, l2.term))
            /* The word was read as its form: there is no label. */
            | (_, _) => None
            }
          /* So it was, if this is no function of an ascribed pattern. */
          | _ => None
          };
        /* the label of the one-entry tuple (written=1) and of x.written */
        let labels_read_back = written => {
          let tuple_label =
            switch (
              Haz3lcore.Parser.to_term("(" ++ written ++ "=1)", ~root=Exp)
            ) {
            | Some({
                term: Parens({ term: Tuple([Labeled(_, l, _)]), _ }),
                _,
              })
            | Some({ term: Tuple([Labeled(_, l, _)]), _ }) => Some(l.term)
            | _ => None
            };
          let dot_label =
            switch (Haz3lcore.Parser.to_term("x." ++ written, ~root=Exp)) {
            | Some({ term: Dot(_, l), _ }) => Some(l.term)
            | _ => None
            };
          (tuple_label, dot_label);
        };
        let reads_as = (written, name) =>
          switch (labels_read_back(written)) {
          | (Some(Label(n1)), Some(Label(n2))) =>
            String.equal(n1, name)
            && String.equal(n2, name)
            && (
              switch (annotated(written)) {
              | Some((Label(n3), Label(n4))) =>
                String.equal(n3, name) && String.equal(n4, name)
              /* Anything but two names is not the label written. */
              | _ => false
              }
            )
          | _ => false
          };
        let words = List.filter(FormId.delims, ~f=Token.is_unqualified_var);
        /* Exercise module item prefixes plus a sample of the rest in
           quick runs. The full run checks every delimiter. */
        let words =
          QuickAndSlow.is_quick_run
            ? List.filteri(words, ~f=(i, w) =>
                i
                % 5 == 0
                || List.mem(
                     ["let", "type", "module", "private", "readonly"],
                     w,
                     ~equal=String.equal,
                   )
              )
            : words;
        check(
          list(string),
          "form words whose printed label does not read back",
          [],
          List.filter(words, ~f=w =>
            !reads_as(Token.quote_label_when_necessary(w), w)
          ),
        );
        check(
          list(string),
          "form words quoted though they read back bare",
          [],
          List.filter(words, ~f=w =>
            !String.equal(Token.quote_label_when_necessary(w), w)
            && reads_as(w, w)
          ),
        );
      },
    ),
    test_case("keywords and qualified names are not label names", `Quick, () =>
      check(
        list(bool),
        "is_label_name",
        [false, false, true],
        List.map(~f=Token.is_label_name, ["in", "Foo.bar", "bar"]),
      )
    ),
  ],
);
