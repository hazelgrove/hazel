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

let example = (name, f) => run(name, () => CommentExamples.enabled(f));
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
let cases = [
  example("paste ) next to an inner opener", () =>
    same(
      "1 #(#()#(ab)#)#)# + 2\n+ 3 # tail",
      perform(at("1 #(#(#(ab)#)#)# + 2\n+ 3 # tail", 0, 6), [Paste(")")]),
    )
  ),
  run("01 old reader typed with automatic pairing, without auto-indent", () => {
    let z = perform(Zipper.init(), type_keys("1 #"));
    let z =
      Settle.type_text(
        ~auto_indent=false,
        Token.to_list("a\n+ 2"),
        z,
        ~root=Exp,
      )
      |> Option.value_exn;
    check(string, "baseline", "1 #a\n+ 2#", source(z));
  }),
  run("02 old toggle", () => {
    let t = "1 + # note # 2";
    check(
      string,
      "unchanged",
      t,
      source(perform(parse(t), [ToggleLineComment])),
    );
  }),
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
  append("05 paste supplies no close", "1 #", [Paste("(")], "1 #("),
  append("06 Tab closes", "1 #(a", [ApplyCompletion(Next)], "1 #(a)#"),
  append(
    "Tab closes both",
    "1 #(a #(",
    [ApplyCompletion(Next)],
    "1 #(a #()#)#",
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

let edits = {
  open QCheck.Gen;
  let* n = int_range(0, 20);
  let* k = int_range(0, n);
  let* line = bool;
  let* key = oneof_list(["x", " ", "λ", "#", "3", "\"", "`"]);
  let+ paste = bool;
  let text =
    (line ? "1 # " : "1 #( #(inner)# ")
    ++ String.make(n, 'a')
    ++ " end"
    ++ (line ? "\n+ 2" : ")# + 2");
  (text, (line ? 4 : 15) + k, paste ? Paste(key) : Insert(key));
};

let unchanged = ((text, col, action)) =>
  CommentExamples.enabled(() => {
    let before = at(text, 0, col);
    let after = perform(before, [action]);
    code_is_unchanged(before, after) && survives_save(after);
  });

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
let cost = rows => {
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
    |> Option.value(~default=z);
  let count = (z, action) => {
    let bytes = Language.QuotedText.block_bytes^;
    let work = TypingWork.total^;
    let (p, b) = (Reassociate.comment_pieces^, Reassociate.comment_bytes^);
    switch (
      Test_Editing.perform_one(
        ~syntax,
        ~statics=CachedStatics.empty,
        action,
        z,
      )
    ) {
    | Ok(_) =>
      let scan = Language.QuotedText.block_bytes^ - bytes;
      Printf.printf(
        "Typing work %d, block lookahead %d\n",
        TypingWork.total^ - work,
        scan,
      );
      check(bool, "bounded by local token", true, scan < 128);
      (Reassociate.comment_pieces^ - p, Reassociate.comment_bytes^ - b);
    | Error(_) => fail("the measured key must succeed")
    };
  };
  let none = (label, z, key) =>
    check(pair(int, int), label, (0, 0), count(z, Insert(key)));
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
      let z = load(source);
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
  let+ paste = bool;
  let key = Int.to_string(digit);
  ("12 +\n" ++ program, 1, paste ? Paste(key) : Insert(key));
};

let outside_edit = ((text, col, action)) =>
  CommentExamples.enabled(() => {
    let before = at(text, 0, col);
    let after = perform(before, [action]);
    !String.equal(source(before), source(after))
    && comments_unchanged(before, after)
    && survives_save(after);
  });

/* Editing either half of a pair must give the reading of the new text. */
let fresh_reading = ((text, col, action)) =>
  CommentExamples.enabled(() => {
    let before = at(text, 0, col);
    let z = perform(before, [action]);
    let out = source(z);
    let tokens = z => Test_CommentAgreement.pieces(reading(z));
    check(bool, "changed text", false, String.equal(text, out));
    check(list(string), "re-read " ++ out, tokens(parse(out)), tokens(z));
    survives_save(z);
  });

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

let tests = (
  "Comment Edits",
  cases
  @ [
    example("Undo across a fold and probe", undo_restores),
    test_case("Work on the first of 1000 rows", `Slow, () =>
      CommentExamples.enabled(() => cost(1000))
    ),
  ]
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
