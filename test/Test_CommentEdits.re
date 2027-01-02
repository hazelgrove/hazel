open Alcotest;
open Util;
open Haz3lcore;
open Action;
open Test_MultilineComments;

let type_keys = Test_Editing.string_to_ltr_actions;
let back = Destruct(Local(Left, ByChar));
let del = Destruct(Local(Right, ByChar));
let load = s => PersistentZipper.from_backup_text(s ++ "\n", ~root=Exp);
let source = z => Printer.of_zipper(~holes="", ~concave_holes="", z);
let reading = z =>
  EditingPrelude.holes_before_layout(Zipper.unselect_and_zip(z));
let same = (s, z) => {
  check(string, "written text", s, source(z));
  check(EditingPrelude.segment, "reading", reading(parse(s)), reading(z));
  /* Hole markers can shift within one gap. Check the reading of
     the actual shared text, so a marker inside a string fails. */
  let shared = load(PersistentZipper.to_string(z));
  check(string, "shared source", s, source(shared));
  check(
    EditingPrelude.segment,
    "shared reading",
    reading(parse(s)),
    reading(shared),
  );
};

/* Printing and reading again must also preserve the full editor reading. */
let survives_save = after => {
  let text = PersistentZipper.to_string(after);
  let again = load(text);
  check(string, "verbatim save", text, PersistentZipper.to_string(again));
  check(
    EditingPrelude.segment,
    "read after save",
    reading(after),
    reading(again),
  );
  true;
};

/* Which terms have a probe, by their places among the pieces */
let probes = z => {
  let ids = Segment.IDs.all(reading(z));
  List.map(z.refractors.manuals, ~f=((id, entry: Refractors.entry)) =>
    (List.findi(ids, ~f=(_, id') => Id.equal(id, id')), entry.kind)
  )
  |> List.map(~f=((place, kind)) => (Option.map(place, ~f=fst), kind))
  |> List.sort(~compare=Poly.compare);
};
let check_probes = (label, expected, z) =>
  check(bool, label, true, Poly.equal(expected, probes(z)));
let fold = Project(SetIndicated(Specific(Fold)));
let probe = Probe(ToggleManual);

let example = run;
let row = (n, text, col, actions, expected) =>
  example(n, () => same(expected, perform(at(text, 0, col), actions)));
let append = (name, text, actions, expected) =>
  example(name, () => same(expected, perform(parse(text), actions)));

let distant = "#(\n^^probe(1) + ^^fold(2)\n)";
let close_across = () => {
  let before = perform(load(distant), [Move(End)]);
  let closed = perform(before, [Insert("#")]);
  check(string, "hidden source", distant ++ "#", source(closed));
  check_probes("hidden", [], closed);
  let opened = perform(closed, [back]);
  check(string, "restored source", distant, source(opened));
  check_probes("restored", probes(before), opened);
  check(bool, "ids, state and caret", true, Zipper.equal(before, opened));
  check(
    EditingPrelude.segment,
    "restored fold",
    reading(before),
    reading(opened),
  );
};
/* Cmd+/ must change exactly the touched rows and give back even a
   partial, backwards selection, with the original piece identities. */
let toggles = ((text, start, stop, expected)) => {
  let before = select(text, start, stop);
  let hidden = perform(before, [ToggleLineComment]);
  check(string, "first toggle", expected, source(hidden));
  let shown = perform(hidden, [ToggleLineComment]);
  check(
    string,
    "selected text",
    Insert.selected_text("", before),
    Insert.selected_text("", shown),
  );
  Zipper.equal(before, shown)
  || QCheck.Test.fail_reportf("Second toggle changed the zipper for %S", text);
};

/* Paste into loaded code where [before] ends. Holes also stop the caret, so
   find the place with a word the text does not have. */
let paste_between = (before, pasted, after) => {
  let rec go = z =>
    if (String.equal(
          source(perform(z, [Paste("zz")])),
          before ++ "zz" ++ after,
        )) {
      perform(z, [Paste(pasted)]);
    } else {
      go(perform(z, [Move(Local(Right, ByChar))]));
    };
  go(perform(load(before ++ after), [Move(Start)]));
};

let cases = [
  example("pasting a quote at EOF pairs with an earlier bare quote", () =>
    List.iter(
      ["\"", "`"],
      ~f=q => {
        let before = "1 + " ++ q ++ " a";
        let expected = before ++ q;
        same(
          expected,
          perform(perform(load(before), [Move(End)]), [Paste(q)]),
        );
        same(
          expected ++ q,
          perform(perform(load(before), [Move(End)]), [Paste(q ++ q)]),
        );
        same(
          before ++ "# " ++ q,
          perform(
            perform(load(before), [Move(End)]),
            [Paste("# " ++ q)],
          ),
        );
      },
    )
  ),
  example(
    "pasting a quote inside a word or beside a literal keeps the text", () =>
    List.iter(
      [
        ("b", "\"", "b"),
        ("1 + b", "1`", "b * 2"),
        ("x", "\"s\"", "y"),
        ("", "\"\"", "\" a"),
        ("", "\"s\"", "\"t\""),
        ("\"s\"", "\"t\"", ""),
        ("x + `a`", "`b` + 1", ""),
        ("\"a", "\"\"\xcc\x81\"\"", "b\""),
        ("`a", "``\xcc\x81``", "b`"),
        ("\"a", "\" + \"\xcc\x81c\"\"", "b\""),
      ],
      ~f=((before, pasted, after)) =>
      same(before ++ pasted ++ after, paste_between(before, pasted, after))
    )
  ),
  example("a note pasted behind a quote ends at the quote after it", () =>
    List.iter(
      ["\"", "`"],
      ~f=q => {
        same(q ++ "#+" ++ q, paste_between("", q ++ "#", "+" ++ q));
        same(
          "11" ++ q ++ "#" ++ q ++ " b",
          paste_between("11", q ++ "#", q ++ " b"),
        );
      },
    )
  ),
  example("a quote followed by combining marks or VS16 is always a quote", () =>
    List.iter(
      ["\"", "`"],
      ~f=q => {
        let lone_accent = q ++ "\xcc\x81";
        let lone_vs16 = q ++ "\xcc\x81\xef\xb8\x8f";
        let closed_vs16 = q ++ "a " ++ q ++ "\xcc\x81\xef\xb8\x8f";
        List.iter(
          [lone_accent, lone_vs16, closed_vs16],
          ~f=text => {
            let loaded = load(text);
            let pasted = perform(Zipper.init(), [Paste(text)]);
            same(text, loaded);
            same(text, pasted);
            ignore(survives_save(loaded));
            ignore(survives_save(pasted));
          },
        );
        check(
          list(string),
          "lone quote before combining mark stays two pieces",
          [q, "\xcc\x81"],
          Test_CommentAgreement.pieces(reading(load(lone_accent))),
        );
        check(
          list(string),
          "quote before accent and VS16 closes the earlier quote",
          [q ++ "a " ++ q, "\xcc\x81\xef\xb8\x8f"],
          Test_CommentAgreement.pieces(reading(load(closed_vs16))),
        );
      },
    )
  ),
  example("deleting another hash keeps the new caret", () => {
    let z =
      perform(
        at("\"##\"", 0, 3),
        [
          Insert("#"),
          Move(Start),
          Move(Local(Right, ByChar)),
          del,
          Insert("x"),
        ],
      );
    check(string, "next key at the deletion", "\"x##\"", source(z));
  }),
  example("a new hash scans earlier unfinished blocks once", () => {
    let text = String.concat(List.init(100, ~f=_ => "#(\n")) ++ "1";
    let z = perform(load(text), [Move(End)]);
    let copied = Reassociate.comment_bytes^;
    let scanned = Language.QuotedText.block_bytes^;
    let after = perform(z, [Insert("#")]);
    let bytes = Reassociate.comment_bytes^ - copied;
    let lookahead = Language.QuotedText.block_bytes^ - scanned;
    check(string, "typed", text ++ "#", source(after));
    check(bool, "one input", true, bytes <= String.length(text) + 1);
    check(bool, "linear scan", true, lookahead <= 3 * String.length(text));
  }),
  example("closing a recovered block releases a multiline literal", () =>
    List.iter(
      ["\"", "`"],
      ~f=q => {
        let z =
          perform(at("#( " ++ q ++ "\n# " ++ q, 0, 2), [Paste(")#")]);
        check(
          list(string),
          "one literal",
          ["#()#", " ", q ++ "\n# " ++ q],
          Test_CommentAgreement.pieces(reading(z)),
        );
      },
    )
  ),
  example("delete to the first column inside a multiline literal", () =>
    List.iter(
      ["\"", "`"],
      ~f=q => {
        let z =
          perform(at(q ++ "abc\ndef" ++ q, 0, 3), [Destruct(Line(Left))]);
        check(string, "keep just the opener", q ++ "c\ndef" ++ q, source(z));
      },
    )
  ),
  example("a keycap is not a block opener", () => {
    let right = Move(Local(Right, ByChar));
    let z =
      perform(
        parse("1 #️⃣abc"),
        [Move(Start), right, right, right, Insert("(")],
      );
    check(string, "literal parenthesis", "1 #️⃣(abc", source(z));
  }),
  example("stepping over # cannot undo the deletion of a list hole", () => {
    let text = "[¿] #()#";
    let z =
      perform(
        load(text),
        [Move(End), Move(Local(Left, ByChar)), Insert("#")],
      );
    check(string, "skipped the close", text, PersistentZipper.to_string(z));
    let z = perform(z, [Move(Start), Move(Local(Right, ByChar)), del]);
    check(string, "hole removed", "[] #()#", PersistentZipper.to_string(z));
  }),
  example("deleting a hole after an unchanged close stays at the hole", () => {
    let right = Move(Local(Right, ByChar));
    let z = perform(load("#()# 1 +¿"), [Move(Start), right, right, right]);
    let finish = z => perform(z, [Move(End), back]);
    let control = finish(z);
    check_point(0, 8, control);
    List.iter(
      [
        [Insert("#")],
        [Select(Resize(Local(Right, ByChar))), Paste("#")],
      ],
      ~f=skip => {
        let after = finish(perform(z, skip));
        check(
          EditingPrelude.segment,
          "same holes",
          reading(control),
          reading(after),
        );
        check_point(point(control).row, point(control).col, after);
      },
    );
  }),
  example("undoing a distant close restores a hidden list hole", () => {
    List.iter(
      ["", "\n"],
      ~f=gap => {
        let text = "#(\n[¿]" ++ gap ++ ")";
        let before = perform(load(text), [Move(End)]);
        check(string, "live hole", text, PersistentZipper.to_string(before));
        let hidden = perform(before, [Insert("#")]);
        check(
          string,
          "covered source",
          "#(\n[]" ++ gap ++ ")#",
          source(hidden),
        );
        let z = perform(hidden, [back]);
        check(bool, "same list and caret", true, Zipper.equal(before, z));
      },
    )
  }),
  example("a pre-change four-field zipper falls back to backup_text", () => {
    let z = load("#(a)#1");
    let legacy_sexp =
      switch (Zipper.sexp_of_t(z)) {
      | Sexplib.Sexp.List(fields) =>
        Sexplib.Sexp.List(
          List.filter(fields, ~f=field =>
            switch (field) {
            | Sexplib.Sexp.List([Sexplib.Sexp.Atom("reversal"), _]) => false
            | Sexplib.Sexp.List(_)
            | Sexplib.Sexp.Atom(_) => true
            }
          ),
        )
        |> Sexplib.Sexp.to_string
        |> String.substr_replace_all(~pattern="#(a)#", ~with_="#a#")
      | Sexplib.Sexp.Atom(_) => fail("expected zipper record sexp")
      };
    let legacy: PersistentZipper.t = {
      zipper: legacy_sexp,
      backup_text: "#a#1\n",
    };
    let loaded = PersistentZipper.unpersist(~root=Exp, legacy);
    check(
      list(string),
      "backup reads #a#1 as one line comment",
      ["#a#1"],
      Test_CommentAgreement.pieces(reading(loaded)),
    );
    /* A newly persisted zipper decodes via its sexp and stores no history. */
    let edited = perform(load("1 + 2"), [ToggleLineComment]);
    check(
      bool,
      "has reversal before save",
      true,
      Option.is_some(edited.reversal),
    );
    let saved = PersistentZipper.persist(edited);
    let roundtrip = PersistentZipper.unpersist(~root=Exp, saved);
    check(
      bool,
      "no history serialized",
      true,
      Option.is_none(roundtrip.reversal),
    );
    check(
      bool,
      "sexp decode preserves ids",
      true,
      Zipper.equal(edited, roundtrip),
    );
  }),
  example("unfinished block openers scan an input linearly", () => {
    List.iter(
      [100, 200],
      ~f=n => {
        let text = String.concat(List.init(n, ~f=_ => "#(\n"));
        let before = Language.QuotedText.block_bytes^;
        let parts = Language.QuotedText.split(text);
        let scan = Language.QuotedText.block_bytes^ - before;
        check(int, "split piece count", 2 * n, List.length(parts));
        check(
          bool,
          Printf.sprintf(
            "linear split scan for %d rows (%d <= %d)",
            n,
            scan,
            String.length(text),
          ),
          true,
          scan <= String.length(text),
        );
      },
    );
    List.iter(
      [50, 100],
      ~f=n => {
        let source =
          String.concat(List.init(n, ~f=_ => "1 + #(memo\n")) ++ "12";
        let before = Language.QuotedText.block_bytes^;
        let _ = load(source);
        let scan = Language.QuotedText.block_bytes^ - before;
        check(
          bool,
          Printf.sprintf(
            "linear load scan for %d rows (%d <= %d)",
            n,
            scan,
            3 * String.length(source),
          ),
          true,
          scan <= 3 * String.length(source),
        );
      },
    );
  }),
  example("a literal beside a block can still contain a hash", () =>
    List.iter(
      ["\"", "`"],
      ~f=q => {
        let text = "#()#" ++ q ++ "# note" ++ q ++ "+1";
        same(text, perform(Zipper.init(), [Paste(text)]));
        check(
          list(string),
          "quoted token",
          ["#()#", q ++ "# note" ++ q, "+", "1"],
          Test_CommentAgreement.pieces(reading(parse(text))),
        );
      },
    )
  ),
  example("toggle a block on its own row", () =>
    ignore(toggles(("#()#", (0, 0), (0, 4), "# #()#")))
  ),
  example("toggle part of a name", () =>
    ignore(toggles(("ab", (0, 0), (0, 1), "# ab")))
  ),
  row("Enter before a second hash", "#1#", 1, [Insert("\n")], "#\n# 1#"),
  example("Enter keeps operators in the note", () => {
    let z = perform(at("1 #+2#", 0, 3), [Insert("\n")]);
    check_point(1, 2, z);
    same("1 #\n# +2#", z);
  }),
  example("a final line note stays on one line until a separator follows", () => {
    let check_format = t => {
      let z = parse(t);
      let out = perform(z, [Format(Pretty)]);
      let written = source(out);
      check(
        bool,
        "comma outside the note",
        true,
        String.is_substring(written, ~substring="# n\n"),
      );
      check(
        bool,
        "same term after reload",
        true,
        Test_ParserAgreement.same_term(
          MakeTerm.go(reading(z)).term,
          MakeTerm.go(reading(parse(written))).term,
        ),
      );
    };
    let single = perform(parse("1 # n"), [Format(Pretty)]);
    check(string, "field", "1 # n", source(single));
    check_format("1 # n\n, 2");
    check_format("(1 # n\n, 2)");
  }),
  row("07 split a note", "1 # ab", 5, [Insert("\n")], "1 # a\n# b"),
  append(
    "08 leave a note",
    "1 # a",
    [Insert("\n"), Insert("+"), Insert("2")],
    "1 # a\n+2",
  ),
  example("25 parentheses inside a note", () => {
    let z = perform(select("# abc", (0, 2), (0, 4)), [Insert("(")]);
    check(string, "wrap", "# (ab)c", source(z));
    check(string, "selection", "ab", Insert.selected_text("", z));
  }),
  example("a generated newline stays outside the selection", () => {
    let z = perform(parse("# ="), [Select(All), Insert("[")]);
    same("[# =\n]", z);
    check(string, "original selection", "# =", Insert.selected_text("", z));
  }),
  example("a new bracket can release the end of a note", () => {
    let z = perform(select("#a##", (0, 1), (0, 2)), [Insert("(")]);
    same("#(a)##", z);
    check(string, "still selected", "a", Insert.selected_text("", z));
  }),
  example("26 hash over a selection", () =>
    same(
      "1 + #(2)#",
      perform(select("1 + 2", (0, 4), (0, 5)), [Insert("#")]),
    )
  ),
  example("decline a wrap that would close early", () => {
    let z = perform(parse("x )# y"), [Select(All)]);
    check(
      bool,
      "still selected",
      true,
      Zipper.equal(z, perform(z, [Insert("#")])),
    );
  }),
  example("27 partial selection takes its row", () =>
    same(
      "# (1) + 2 # n",
      perform(select("(1) + 2 # n", (0, 0), (0, 5)), [ToggleLineComment]),
    )
  ),
  example("28 toggle across probe and fold", () => {
    let z = perform(load("^^probe(1)\n# n\n^^fold(2)"), [Select(All)]);
    let commented = perform(z, [ToggleLineComment]);
    check(
      string,
      "all invocations",
      "# ^^probe(1)\n# # n\n# ^^fold(2)",
      source(commented),
    );
    check_probes("hidden", [], commented);
    check(
      bool,
      "identical zipper",
      true,
      Zipper.equal(z, perform(commented, [ToggleLineComment])),
    );
  }),
  append(
    "29 formatting before in",
    "let x=1 # n\nin x",
    [Format(Pretty)],
    "let x = 1 # n\nin x",
  ),
  example("30 fold includes final note", () => {
    let z = perform(parse("1 # n"), [Select(All), fold]);
    check(string, "visible close", "^^fold(1 # n\n)", source(z));
    check(
      EditingPrelude.segment,
      "fold on reload",
      reading(z),
      reading(load(source(z))),
    );
  }),
  example("expand through a cut block", () => {
    let z = at("1 #(a\nb)# + 2\n+ 3", 1, 1);
    check(
      string,
      "whole block",
      "# 1 #(a\n# b)# + 2\n+ 3",
      source(perform(z, [ToggleLineComment])),
    );
  }),
  example("omit untouched final row", () => {
    let z = select("1\n+ 2", (0, 0), (1, 0));
    check(
      string,
      "only first row",
      "# 1\n+ 2",
      source(perform(z, [ToggleLineComment])),
    );
  }),
  example("live terms in the examples", () => {
    let live = (program, expected) => {
      let term = s => MakeTerm.from_zip_for_sem(parse(s), ~root=Exp).term;
      check(
        bool,
        program,
        true,
        Test_ParserAgreement.same_term(term(program), term(expected)),
      );
    };
    List.iter(
      [
        "1 #+ 2",
        "1 #(",
        "1 #(a)#",
        "1 # a\n# b",
        "1 # a+2",
        "1 #a)# +2",
        "1 #(a) +2",
        "1 #(a# +2",
        "1 # (a) #3676 #(",
      ],
      ~f=t =>
      live(t, "1")
    );
    live("1 #()#+ 2", "1 + 2");
    live("1 # a\n+2", "1 + 2");
    live("f(x)#note", "f(x)");
    live("#( \"#(\" )#\n2", "2");
    live("let x = 1 # n\nin x", "let x = 1 in x");
    live("^^fold(1 # n\n)", "^^fold(1)");
    live("1 + #(2)#", "1 + ");
  }),
  example("adjacent notes and a blank row", () => {
    let before = perform(parse("  #bare\n # note\n#"), [Select(All)]);
    let uncommented = perform(before, [ToggleLineComment]);
    check(
      string,
      "strip one marker",
      "  bare\n note\n",
      source(uncommented),
    );
    check(
      bool,
      "direction and spaces",
      true,
      Zipper.equal(before, perform(uncommented, [ToggleLineComment])),
    );
    let mixed =
      perform(parse("(1)\n\n #n"), [Select(All), ToggleLineComment]);
    check(string, "every line", "# (1)\n# \n#  #n", source(mixed));
  }),
  example("paste ) next to an inner opener", () =>
    same(
      "1 #(#()#(ab)#)#)# + 2\n+ 3 # tail",
      perform(at("1 #(#(#(ab)#)#)# + 2\n+ 3 # tail", 0, 6), [Paste(")")]),
    )
  ),
  example(
    "a pasted close hides a fold and probe until both characters are erased",
    () => {
    let text = String.drop_suffix(distant, 1);
    let z = perform(load(text), [Move(End)]);
    let hidden = perform(z, [Paste(")#")]);
    check(string, "hidden both", text ++ ")#", source(hidden));
    check_probes("hidden", [], hidden);
    let shown = perform(hidden, [back, back]);
    check(string, "released", text, source(shown));
    check_probes("live", probes(z), shown);
    check(bool, "pasted pair inverse", true, Zipper.equal(z, shown));
    let erased = perform(z, [Insert(")"), Insert("#"), back, back]);
    check(bool, "typed pair inverse", true, Zipper.equal(z, erased));
    let left = Select(Resize(Local(Left, ByChar)));
    let cut = perform(hidden, [left, left, back]);
    check(bool, "cut the whole close", true, Zipper.equal(z, cut));
    check(EditingPrelude.segment, "fold", reading(z), reading(shown));
  }),
  example("new load of a finished block can lose its close", () => {
    let z = perform(load(distant ++ "#"), [Move(End), back]);
    check(string, "released", distant, source(z));
    check_probes("restored", probes(load(distant)), z);
    check(
      EditingPrelude.segment,
      "restored fold",
      reading(load(distant)),
      reading(z),
    );
  }),
  example("03 hash takes the suffix", () => {
    let z = perform(at("1 + 2", 0, 2), [Insert("#")]);
    same("1 #+ 2", z);
    check_point(0, 3, z);
  }),
  example("04 pair after a hash", () => {
    let z = perform(at("1 #+ 2", 0, 3), [Insert("(")]);
    same("1 #()#+ 2", z);
    check_point(0, 4, z);
    let z = perform(z, type_keys("a)#"));
    same("1 #(a)#+ 2", z);
    check_point(0, 7, z);
  }),
  example("a paired opener releases the original probe and fold", () => {
    let z =
      perform(load("1 + ^^probe_table(2) + ^^fold(3)"), [Move(Start)]);
    check(int, "probe", 1, List.length(probes(z)));
    let line = perform(z, [Insert("#")]);
    check_probes("hidden", [], line);
    let paired = perform(line, [Insert("(")]);
    check(string, "invocations", "#()#" ++ source(z), source(paired));
    check(
      bool,
      "manuals",
      true,
      Poly.equal(z.refractors.manuals, paired.refractors.manuals),
    );
    check_point(0, 2, paired);
  }),
  append("05 paste supplies no close", "1 #", [Paste("(")], "1 #("),
  append("06 Tab closes", "1 #(a", [ApplyCompletion(Next)], "1 #(a)#"),
  append(
    "Tab closes both",
    "1 #(a #(",
    [ApplyCompletion(Next)],
    "1 #(a #()#)#",
  ),
  example("a raw close exposes a lone quote before live code", () =>
    ignore(survives_save(perform(at("#(\n\") #\"+1", 1, 2), [del])))
  ),
  example("close a distant opener inside a later literal", () =>
    List.iter(
      ["\"", "`"],
      ~f=q => {
        let before = "#(a\n" ++ q ++ ") #" ++ q;
        let block = "#(a\n" ++ q ++ ")#";
        let z = at(before, 1, 2);
        check_point(1, 2, z);
        let after = perform(z, [del]);
        check(string, "exact cut", block ++ q, source(after));
        check(
          list(string),
          "the exposed quote",
          [block, q],
          Test_CommentAgreement.pieces(reading(after)),
        );
        check(
          bool,
          "stray quote survives saving",
          true,
          survives_save(after),
        );
        same(block ++ q, perform(Zipper.init(), [Paste(block ++ q)]));
        /* A hash after the close takes the quote into a line note. */
        same(
          block ++ "#" ++ q,
          perform(at("#(a\n" ++ q ++ ") ##" ++ q, 1, 2), [del]),
        );
      },
    )
  ),
  row(
    "a pasted opener can release a second note",
    "#a)## + ",
    1,
    [Paste("(")],
    "#(a)## + ",
  ),
  row(
    "a pasted parenthesis borrows the following hash",
    "#(a) + #123#a + ",
    11,
    [Paste(")")],
    "#(a) + #123)#a + ",
  ),
  example("09 join", () =>
    same("1 # a+2", perform(at("1 # a\n+2", 1, 0), [back]))
  ),
  row("10 erase #", "1 #+2", 3, [back], "1 +2"),
  row("11 erase (", "1 #(a)# +2", 4, [back], "1 #a)# +2"),
  row("12 erase final #", "1 #(a)# +2", 7, [back], "1 #(a) +2"),
  row("13 erase )", "1 #(a)# +2", 6, [back], "1 #(a# +2"),
  example("14 and 15 distant close and deletion", close_across),
  append(
    "16 inner pair alone",
    "#( a #( b\n)",
    [Insert("#")],
    "#( a #( b\n)#",
  ),
  append(
    "17 outer close",
    "#( a #( b\n)#",
    [Paste(")#")],
    "#( a #( b\n)#)#",
  ),
  append("18 call before note", "f(x)", type_keys("#note"), "f(x)#note"),
  append(
    "19 line before issue number",
    "1 # (a)",
    [Paste(" #3676 #(")],
    "1 # (a) #3676 #(",
  ),
  row("20 string", "\"\"", 1, [Paste("#")], "\"#\""),
  row("21 label", "`a`", 2, [Insert("#")], "`a#`"),
  append("22 note in code", "", [Paste("#abc")], "#abc"),
  append(
    "23 raw quotes",
    "",
    [Paste("#( \"#(\" )#\n2")],
    "#( \"#(\" )#\n2",
  ),
  append(
    "24 raw note",
    "",
    [Paste("#( # note )# 2\n)#")],
    "#( # note )# 2\n)#",
  ),
];

/* One arbitrary key inside inert prose leaves the code on either side live. */
let code_is_unchanged = (before, after) =>
  Test_ParserAgreement.same_term(
    MakeTerm.go(reading(before)).term,
    MakeTerm.go(reading(after)).term,
  )
  || QCheck.Test.fail_report("Comment edit changed the surrounding term");

let edits = {
  open QCheck.Gen;
  let* (left, right) = CommentExamples.sites;
  let* (start, finish) =
    oneof_list([
      ("# ", "\n"),
      ("#( ", "\n"),
      ("#( #(inner)# ", ")# "),
      ("#( ", "\n  #(inner)# )# "),
    ]);
  let* n = int_range(0, 20);
  let* k = int_range(0, n);
  let* key = oneof_list(["x", " ", "λ", "#", "3", "\"", "`"]);
  let+ action =
    oneof_list(
      String.equal(start, "# ")
        ? [Paste(key), Insert(key), del, Insert("\n")]
        : [Paste(key), Insert(key), del],
    );
  let prefix = left ++ start;
  let text = prefix ++ String.make(n, 'a') ++ "1# end" ++ finish ++ right;
  (text, Token.length(prefix) + k, action);
};

/* Make the edit at the specified place and require a real change. */
let changed = (~row=0, (text, col, action)) => {
  let before = at(text, row, col);
  check_point(row, col, before);
  let after = perform(before, [action]);
  check(
    bool,
    "changed text",
    false,
    String.equal(source(before), source(after)),
  );
  (before, after);
};

let unchanged = edit => {
  let (before, after) = changed(edit);
  let code = z => Test_ParserAgreement.tokens_of(source(z));
  check(list(string), "live tokens", code(before), code(after));
  code_is_unchanged(before, after) && survives_save(after);
};

/* The actual undo stack returns all pieces with their ids and the caret. */
let undo_restores = () => {
  open Test_Undo;
  let before = apply(mk_model(), edit(Paste(distant)));
  let after = apply(before, insert("#"));
  check(bool, "a new undo entry", true, undo_len(after) > undo_len(before));
  check(
    bool,
    "probe active before",
    false,
    List.is_empty(probes(zipper(before))),
  );
  check_probes("probe hidden", [], zipper(after));
  check(
    bool,
    "same zipper",
    true,
    Zipper.equal(zipper(before), zipper(apply(after, undo))),
  );
};

/* Count extra work by the comment repair itself, over the ordinary
   edit of the same program. Do not include initial document loading. */
let cost = () => {
  let rows = 1000;
  let syntax = CachedSyntax.init(Zipper.init());
  let at_point = (z, row, col) =>
    Move.to_point(
      ~measured=measure(z),
      ~goal=
        Point.{
          row,
          col,
        },
      z,
    )
    |> Option.value_exn;
  let count = (z, key) => {
    let bytes = Language.QuotedText.block_bytes^;
    let work = TypingWork.total^;
    let (p, b) = (Reassociate.comment_pieces^, Reassociate.comment_bytes^);
    switch (
      Test_Editing.perform_one(
        ~syntax,
        ~statics=CachedStatics.empty,
        Insert(key),
        z,
      )
    ) {
    | Ok(after) =>
      let actual = TypingWork.total^ - work;
      let scan = Language.QuotedText.block_bytes^ - bytes;
      Printf.printf("Typing work %d, block lookahead %d\n", actual, scan);
      check(
        bool,
        "key changed the text",
        false,
        String.equal(source(z), source(after)),
      );
      /* Measured against the same two keys on finish/modules-end. */
      let budget = String.equal(key, "3") ? 125884 : 4015;
      check(bool, "within original typing work", true, actual <= budget);
      check(bool, "bounded by local token", true, scan < 128);
      (Reassociate.comment_pieces^ - p, Reassociate.comment_bytes^ - b);
    | Error(_) => fail("the measured key must succeed")
    };
  };
  let none = (label, z, key) =>
    check(pair(int, int), label, (0, 0), count(z, key));
  let program = (line, n) =>
    String.concat(List.init(n, ~f=_ => line)) ++ "12";
  let z = load(program("1 + #memo\n", rows - 1));
  none("number on row 1", at_point(z, 0, 1), "3");
  none("note on row 1", at_point(z, 0, 6), "x");
  let z = load(program("1 + #(memo)#\n", rows - 1));
  none("block on row 1", at_point(z, 0, 7), "x");
  List.iter(
    [1, 50],
    ~f=n => {
      let source =
        String.concat(List.init(n, ~f=_ => "1 + #(memo\n"))
        ++ program("1 + #memo\n", rows - 1 - n);
      let before = Language.QuotedText.block_bytes^;
      let z = load(source);
      let load_scan = Language.QuotedText.block_bytes^ - before;
      check(
        bool,
        Printf.sprintf(
          "linear load scan for %d unfinished openers (%d <= %d)",
          n,
          load_scan,
          3 * String.length(source),
        ),
        true,
        load_scan <= 3 * String.length(source),
      );
      none("number before unfinished opener", at_point(z, 0, 1), "3");
      none("prose in unfinished opener", at_point(z, 0, 7), "x");
    },
  );
};

/* An edit to a number outside a comment leaves all comment tokens intact. */
let comments_unchanged = (before, after) => {
  let notes = z =>
    reading(z)
    |> Test_CommentAgreement.pieces
    |> List.filter(~f=Token.is_comment);
  let expected = notes(before);
  !List.is_empty(expected)
  && List.equal(String.equal, expected, notes(after))
  || QCheck.Test.fail_report("Lost or changed a comment");
};

let outside = {
  open QCheck.Gen;
  let* (program, _) = CommentExamples.programs;
  let* digit = int_range(0, 9);
  let key = Int.to_string(digit);
  let* start = oneof_list(["# earlier", "#( earlier )#", "# earlier #( "]);
  let+ action = oneof_list([Paste(key), Insert(key), del, back]);
  (start ++ "\n12 +\n" ++ program, 1, action);
};

let outside_edit = edit => {
  let (before, after) = changed(~row=1, edit);
  comments_unchanged(before, after) && survives_save(after);
};

/* Editing either half of a pair must give the reading of the new text. */
let fresh_reading = edit => {
  let (_, z) = changed(edit);
  let out = source(z);
  let tokens = z => Test_CommentAgreement.pieces(reading(z));
  check(list(string), "re-read " ++ out, tokens(parse(out)), tokens(z));
  survives_save(z);
};

let boundary = {
  open QCheck.Gen;
  let* n = int_range(1, 5);
  let pairs = s => String.concat(List.init(n, ~f=_ => s));
  let text = "1 " ++ pairs("#(") ++ "ab" ++ pairs(")#") ++ " + 2";
  let* col = int_range(2, String.length(text) - 4);
  let+ act =
    oneof_list([
      del,
      Paste("#"),
      Paste("("),
      Paste(")"),
      Paste(")#"),
      Paste("#("),
    ]);
  (text ++ "\n+ 3 # tail", col, act);
};

let edit_law = (name, gen, property) =>
  QuickAndSlow.law(
    ~quick=6,
    ~count=100,
    name,
    QCheck.make(
      ~print=
        ((text, col, action)) =>
          Printf.sprintf("%S at %d %s", text, col, Action.show(action)),
      gen,
    ),
    property,
  );

let ranges = {
  open QCheck.Gen;
  let* (program, _) = CommentExamples.programs;
  let* (text, expected) =
    oneof_list([
      ("#()#", "# #()#"),
      ("# ab", "ab"),
      ("ab", "# ab"),
      (
        program,
        "# "
        ++ String.substr_replace_all(program, ~pattern="\n", ~with_="\n# "),
      ),
    ]);
  let lines = String.split(text, ~on='\n');
  let last = List.length(lines) - 1;
  let* a = int_range(0, Token.length(List.hd_exn(lines)) - 1);
  let* b =
    int_range(last == 0 ? a + 1 : 1, Token.length(List.last_exn(lines)));
  let+ back = bool;
  let (start, stop) = back ? ((last, b), (0, a)) : ((0, a), (last, b));
  (text, start, stop, expected);
};

let raw_pair_inputs = {
  open QCheck.Gen;
  let atom =
    oneof_list([
      "#(",
      ")#",
      ")#(",
      "\"",
      "`",
      "\n",
      "\r",
      "#",
      "(",
      ")",
      "a",
      " ",
    ]);
  let+ parts = list_size(int_range(1, 30), atom);
  String.concat(parts);
};

/* Sharing raw pair matches across failed block searches must return the
   same tokens and missing-close counts as scanning each opener afresh. */
let shared_pairs_agree = text => {
  let scan_with = (~pairs) => {
    let lexbuf = Lexing.from_string(text);
    let rec go = acc =>
      switch (Language.QuotedText.next(~pairs?, lexbuf)) {
      | "" => List.rev(acc)
      | piece => go([piece, ...acc])
      };
    go([]);
  };
  let scan_after_hash = (~pairs) => {
    let lexbuf = Lexing.from_string(text);
    let rec go = acc =>
      if (lexbuf.Lexing.lex_curr_pos >= String.length(text)) {
        List.rev(acc);
      } else if (Char.equal(text.[lexbuf.Lexing.lex_curr_pos], '#')) {
        lexbuf.Lexing.lex_curr_pos = lexbuf.Lexing.lex_curr_pos + 1;
        let res = Language.QuotedText.after_hash(~pairs?, lexbuf);
        go([res, ...acc]);
      } else {
        lexbuf.Lexing.lex_curr_pos = lexbuf.Lexing.lex_curr_pos + 1;
        go(acc);
      };
    go([]);
  };
  let uncached = scan_with(~pairs=None);
  let before = Language.QuotedText.block_bytes^;
  let shared = scan_with(~pairs=Some(Language.QuotedText.pairs()));
  let scan = Language.QuotedText.block_bytes^ - before;
  check(list(string), "same tokens", uncached, shared);
  check(
    list(pair(string, int)),
    "same after_hash outcomes",
    scan_after_hash(~pairs=None),
    scan_after_hash(~pairs=Some(Language.QuotedText.pairs())),
  );
  check(
    bool,
    Printf.sprintf("linear scan (%d <= %d)", scan, String.length(text)),
    true,
    scan <= String.length(text),
  );
  true;
};

let exposed = {
  open QCheck.Gen;
  let* quote = oneof_list(["\"", "`"]);
  let* prefix = oneof_list(["", " ", "x", "\n", " x + "]);
  let+ suffix = oneof_list(["", " ", "+1", " + 2", "\n+3", "+1 # tail"]);
  (quote, prefix, suffix);
};

/* A note or block before an unpaired quote changes only the prefix. */
let independent_of_comments = ((q, prefix, suffix)) => {
  let text = prefix ++ q ++ suffix;
  let bare = reading(load(text));
  let check_text = (s, expected) => {
    let verify = (via, z) => {
      check(string, via ++ " preserves spelling", s, source(z));
      check(
        EditingPrelude.segment,
        via ++ " preserves reading",
        expected,
        reading(z),
      );
    };
    verify("load", load(s));
    verify("paste", perform(Zipper.init(), [Paste(s)]));
  };
  check_text(text, bare);
  List.iter(
    ["# " ++ q, "#( " ++ q ++ " )#"],
    ~f=note => {
      let secondary = s => Piece.mk_secondary(Id.mk(), s);
      let expected =
        EditingPrelude.holes_before_layout([
          secondary(note),
          secondary("\n"),
          ...bare,
        ]);
      check_text(note ++ "\n" ++ text, expected);
    },
  );
  true;
};

/* A close made inside a literal exposes its last quote and the following
   code. Neither saving nor pasting the result may pair the quote again. */
let exposed_quote = ((q, prefix, suffix)) => {
  let before = "#(\n" ++ q ++ ") #" ++ prefix ++ q ++ suffix;
  let after = perform(at(before, 1, 2), [del]);
  let text = "#(\n" ++ q ++ ")#" ++ prefix ++ q ++ suffix;
  check(string, "deleted the space", text, source(after));
  let pieces = Test_CommentAgreement.pieces(reading(after));
  check(
    option(string),
    "closed block",
    Some("#(\n" ++ q ++ ")#"),
    List.hd(pieces),
  );
  check(
    bool,
    "exposed quote",
    true,
    List.mem(pieces, q, ~equal=String.equal),
  );
  same(text, perform(Zipper.init(), [Paste(text)]));
  survives_save(after);
};

/* Require unchanged meaning, ordered comment tokens, reading on
   reload and idempotence, even for an unfinished block. */
let formats = ((text, _)) => {
  let before = parse(text);
  let format = z => perform(z, [Format(Pretty)]);
  Test_FormatReading.formatting_keeps(format, before)
  && survives_save(format(before));
};

let closings = {
  open QCheck.Gen;
  let* (program, _) = CommentExamples.programs;
  let* n = int_range(1, 4);
  let+ paste = bool;
  let text =
    program
    ++ "\n"
    ++ String.concat(List.init(n, ~f=_ => "#("))
    ++ "\n^^probe_table(1) + ^^fold(2)\n"
    ++ String.concat(List.init(n - 1, ~f=_ => ")#"))
    ++ (paste ? "" : ")");
  (text, paste);
};

/* Both the history stack and a literal deletion undo a distant
   close, including the probe renderer and its target. */
let restores = ((text, paste)) => {
  let erase = back;
  open Test_Undo;
  let before = apply(mk_model(), edit(Paste(text)));
  let after = apply(before, edit(paste ? Paste(")#") : Insert("#")));
  check(bool, "undo entry", true, undo_len(after) > undo_len(before));
  check(int, "a live probe", 1, List.length(probes(zipper(before))));
  check(
    bool,
    "table renderer",
    true,
    String.is_substring(
      source(zipper(before)),
      ~substring="^^probe_table(1)",
    ),
  );
  let has_fold = m => Option.is_some(Test_TypingOrder.fold_of(zipper(m)));
  check(bool, "a live fold", true, has_fold(before));
  check_probes("hidden", [], zipper(after));
  check(bool, "fold hidden", false, has_fold(after));
  Test_HistoryLaw.expect("undo close", before, apply(after, undo));
  let z = perform(zipper(after), paste ? [erase, erase] : [erase]);
  check(bool, "literal inverse", true, Zipper.equal(zipper(before), z));
  true;
};

let quote_atoms = [
  "b",
  "x",
  " ",
  "\n",
  "\"",
  "`",
  "#",
  "#(",
  ")#",
  "\xcc\x81",
  "\xef\xb8\x8f",
  "\xf0\x9f\x98\x80",
  "#\xef\xb8\x8f\xe2\x83\xa3",
];

let quote_parts =
  QCheck.Gen.(list_size(int_range(1, 12), oneof_list(quote_atoms)));

let quote_text = QCheck.Gen.map(String.concat, quote_parts);

let quote_cut = {
  open QCheck.Gen;
  let* parts = list_size(int_range(2, 12), oneof_list(quote_atoms));
  let+ k = int_range(1, List.length(parts) - 1);
  (
    String.concat(List.take(parts, k)),
    String.concat(List.drop(parts, k)),
  );
};

/* Loading and pasting the same text into an empty editor give the same
   pieces, print the text verbatim, and survive saving and reloading. */
let load_and_paste_agree = t => {
  let loaded = load(t);
  let pasted = perform(Zipper.init(), [Paste(t)]);
  check(string, "load_and_paste_agree: load prints text", t, source(loaded));
  check(
    string,
    "load_and_paste_agree: paste prints text",
    t,
    source(pasted),
  );
  check(
    EditingPrelude.segment,
    "load_and_paste_agree: same pieces",
    reading(loaded),
    reading(pasted),
  );
  survives_save(pasted);
};

/* LocalReformat.follow_pasted_comments aligns continuation rows of a
   multiline block comment pasted at a non-zero column. Strip continuation
   indentation from comments when comparing across a paste cut. */
let rec strip_comment_indents = seg =>
  List.map(
    seg,
    ~f=
      fun
      | Piece.Secondary({ id, content: Comment(t) }) =>
        Piece.Secondary({
          id,
          content:
            Comment(Token.map_continuation_indents(~f=(_, _) => 0, t)),
        })
      | Piece.Tile(t) =>
        Piece.Tile(Tile.map_children(strip_comment_indents, t))
      | (
          Piece.Secondary({ content: UnclosedComment(_) | Whitespace(_), _ }) |
          Piece.Grout(_) |
          Piece.Projector(_)
        ) as p => p,
  );

/* No line break: one in a string asks for a text projector instead. */
let quote_between = {
  let text =
    QCheck.Gen.(
      map(
        String.concat,
        list_size(
          int_range(0, 3),
          oneof_list([
            "b",
            "1",
            "+",
            "\"",
            "`",
            "#",
            "\"s\"",
            "\"\xcc\x81\"",
            "`\xcc\x81`",
          ]),
        ),
      )
    );
  QCheck.Gen.triple(text, text, text);
};

/* Quotes in the pasted text pair as in a file, wherever they land. */
let paste_between_agrees_with_load = ((before, pasted, after)) => {
  same(before ++ pasted ++ after, paste_between(before, pasted, after));
  true;
};

/* Pasting the second part behind the loaded first part gives the same
   pieces and text as loading their concatenation, up to continuation-row
   alignment of newly pasted multiline block comments. */
let paste_behind_agrees_with_load = ((t1, t2)) => {
  let whole = load(t1 ++ t2);
  let start = perform(load(t1), [Move(End)]);
  let pasted = perform(start, [Paste(t2)]);
  check(
    string,
    "paste_behind_agrees_with_load: load prints concatenation",
    t1 ++ t2,
    source(whole),
  );
  if (String.contains(t2, '\n') && Language.QuotedText.has_hash(t2)) {
    check(
      EditingPrelude.segment,
      "paste_behind_agrees_with_load: same pieces up to block indent",
      strip_comment_indents(reading(whole)),
      strip_comment_indents(reading(pasted)),
    );
  } else {
    check(
      string,
      "paste_behind_agrees_with_load: paste prints concatenation",
      t1 ++ t2,
      source(pasted),
    );
    check(
      EditingPrelude.segment,
      "paste_behind_agrees_with_load: same pieces",
      reading(whole),
      reading(pasted),
    );
  };
  true;
};

let tests = (
  "Comment Edits",
  cases
  @ [
    example("Undo across a fold and probe", undo_restores),
    test_case("Work on the first of 1000 rows", `Slow, cost),
  ]
  @ QuickAndSlow.law(
      ~quick=25,
      ~count=300,
      "Load and paste agree on random quote and comment texts",
      QCheck.make(~print=Printf.sprintf("%S"), quote_text),
      load_and_paste_agree,
    )
  @ QuickAndSlow.law(
      ~quick=25,
      ~count=300,
      "Pasting behind loaded text agrees with loading the whole",
      QCheck.make(
        ~print=
          QCheck.Print.(pair(Printf.sprintf("%S"), Printf.sprintf("%S"))),
        quote_cut,
      ),
      paste_behind_agrees_with_load,
    )
  @ QuickAndSlow.law(
      ~quick=25,
      ~count=1000,
      "Pasting between loaded texts agrees with loading the whole",
      QCheck.make(
        ~print=
          QCheck.Print.(
            triple(
              Printf.sprintf("%S"),
              Printf.sprintf("%S"),
              Printf.sprintf("%S"),
            )
          ),
        quote_between,
      ),
      paste_between_agrees_with_load,
    )
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=100,
      "Toggle whole rows and restore the exact selection",
      QCheck.make(
        ~print=
          QCheck.Print.(
            quad(string, pair(int, int), pair(int, int), string)
          ),
        ranges,
      ),
      toggles,
    )
  @ QuickAndSlow.law(
      ~quick=20,
      ~count=300,
      "Shared raw pair matching agrees with uncached scanning",
      QCheck.make(~print=Printf.sprintf("%S"), raw_pair_inputs),
      shared_pairs_agree,
    )
  @ QuickAndSlow.law(
      ~quick=6,
      ~count=60,
      "An exposed quote leaves its suffix live after reload",
      QCheck.make(
        ~print=QCheck.Print.(triple(string, string, string)),
        exposed,
      ),
      exposed_quote,
    )
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=100,
      "Formatting preserves meaning and comments",
      CommentExamples.arb,
      formats,
    )
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=60,
      "An earlier comment changes neither a lone quote nor its suffix",
      QCheck.make(
        ~print=QCheck.Print.(triple(string, string, string)),
        exposed,
      ),
      independent_of_comments,
    )
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=100,
      "Undo a distant pair with a probe and fold",
      QCheck.make(~print=QCheck.Print.(pair(string, bool)), closings),
      restores,
    )
  @ edit_law(
      "An edit in prose leaves code live and survives saving",
      edits,
      unchanged,
    )
  @ edit_law(
      "An edit to code leaves other comments intact",
      outside,
      outside_edit,
    )
  @ edit_law(
      "Editing across raw pairs agrees with reloading",
      boundary,
      fresh_reading,
    ),
);
