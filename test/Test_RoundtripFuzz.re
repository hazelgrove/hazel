open Haz3lcore;
open Language;

/* Completion should fill the missing delimiters and printing the term should
   recover the text and pieces with their ids.
   Ignore holes, spaces they owe and the mold differences allowed by
   equiv_mod_grout(~mold_sorts=false). A refused action leaves the state alone;
   one that raises fails. */

let settings = CoreSettings.on;

/* A refused action leaves the state alone. One that raises is a fault. */
let apply_from = (z: Zipper.t) => {
  let perform = lazy(Test_Editing.perform_from(~settings, z));
  a =>
    switch (Lazy.force(perform, a)) {
    | Ok(z) => z
    | Error(_) => z
    | exception e =>
      failwith(
        Printf.sprintf(
          "%s raised %s at %s",
          Action.show(a),
          Exn.to_string(e),
          Test_Editing.printer(z),
        ),
      )
    };
};

let apply = (z, a) => apply_from(z, a);

let apply_all_exn = (name: string, actions: list(Action.t)): Zipper.t =>
  List.foldi(actions, ~init=Zipper.init(), ~f=(i, z, a) =>
    switch (Test_Editing.perform_one(~settings, a, z)) {
    | Ok(z) => z
    | Error(err) =>
      Alcotest.failf(
        "%s: setup action %d (%s) failed: %s",
        name,
        i,
        Action.show(a),
        Action.Failure.show(err),
      )
    }
  );

/* Character alphabet: enough to glom keywords (let/in/fun/case/end),
   operators (incl. unknown-op fodder), delimiters, holes, literals.
   No ^ (projectors) or drv keywords: declared property-domain
   exclusions. */
let chars = [|
  "l",
  "e",
  "t",
  "i",
  "n",
  "f",
  "u",
  "c",
  "a",
  "s",
  "d",
  "x",
  "y",
  "1",
  "2",
  "+",
  "*",
  "=",
  ">",
  "|",
  "-",
  ",",
  "(",
  ")",
  "[",
  "]",
  "\"",
  ":",
  "?",
  "{",
  "}",
|];

let action_of = (n: int): Action.t => {
  let n = n land 0x3fffffff;
  switch (n mod 10) {
  | 0
  | 1
  | 2
  | 3
  | 4 => Insert(chars[n / 10 mod Array.length(chars)])
  | 5 => Insert(" ")
  | 6 => Insert("\n")
  | 7 => Move(Local(Left, ByChar))
  | 8 => Move(Local(Right, ByChar))
  | _ => Destruct(Local(Left, ByChar))
  };
};

let select_of = (k: int): Action.t => {
  let d: Util.Direction.t = k mod 2 == 0 ? Left : Right;
  switch (k / 2 mod 5) {
  | 0 => Select(All)
  | 1 => Select(Resize(Local(d, ByToken)))
  | 2 => Select(Resize(Line(d)))
  /* often, as this one ends inside tokens */
  | _ => Select(Resize(Local(d, ByChar)))
  };
};
let deletions = (d: Util.Direction.t): list(Action.t) =>
  List.map([Action.ByChar, ByToken, BySmart], ~f=chunk =>
    Action.Destruct(Local(d, chunk))
  );
/* action_of's edits, and selecting, unselecting, deleting both ways and by
   word, projecting and probing: for laws whose domain includes projectors. */
let wide_action_of = (~other_paste="^^probe()", n: int): Action.t => {
  let k = n / 10;
  switch (n mod 10) {
  | 5 => select_of(k)
  | 6 =>
    List.nth_exn(
      [
        Action.Insert("("),
        Insert("["),
        Insert("{"),
        Insert("x"),
        Insert("="),
      ],
      k mod 5,
    )
  | 7 =>
    List.nth_exn(
      [
        Action.Put_down,
        ApplyCompletion(Next),
        Paste("1"),
        Paste(other_paste),
        Probe(ToggleManual),
        Probe(RemoveAll),
      ],
      k mod 6,
    )
  | 8 =>
    List.nth_exn(
      [
        Action.Format(Indent),
        Format(Spacing),
        Format(Pretty),
        AdjustIndent(Right, Always),
        AdjustIndent(Left, Always),
        ToggleLineComment,
      ],
      k mod 6,
    )
  | 0 => select_of(k)
  | 1 =>
    switch (k mod 6) {
    | 0 => Project(SetIndicated(Specific(Fold)))
    | 1 => Project(SetIndicated(Specific(TextArea)))
    | 2 => Project(RemoveIndicated)
    | 3 => Probe(ToggleManual)
    | 4 => Probe(ToggleAuto)
    | _ => Move(Local(k / 6 mod 2 == 0 ? Left : Right, ByToken))
    }
  | 2 =>
    let edits = [
      Action.Unselect,
      Select(SetFocus(Left)),
      Select(SetFocus(Right)),
      Cut,
      ...deletions(Left) @ deletions(Right),
    ];
    List.nth_exn(edits, k mod List.length(edits));
  | _ => action_of(k)
  };
};

/* What each of some edits is drawn from. */
let edit_seeds = (~number=QCheck.Gen.int_range(1, 8), ()) =>
  QCheck.(list_size(number, int_bound(1000000)));
/* Edits of one of these programs: which, how many tokens from its end the
   caret starts, and what each edit is drawn from. */
let edits_of = (~number=?, programs: array(string)) =>
  QCheck.(
    triple(
      int_bound(Array.length(programs) - 1),
      int_bound(24),
      edit_seeds(~number?, ()),
    )
  );
let edit_program = (source, ~left, edits): (list(Action.t), Zipper.t) => {
  let actions =
    List.init(left, ~f=_ => Action.Move(Local(Left, ByToken))) @ edits;
  let z = Option.value_exn(Parser.to_zipper(~root=Exp, source));
  (actions, List.fold_left(~f=apply, ~init=z, actions));
};

let edited = (programs, ~edit, (start, left, ns)) =>
  edit_program(programs[start], ~left, List.concat_map(ns, ~f=edit));

/* A term cannot return spaces held by holes. Compare the remaining text. */
let print_g = (seg: Segment.t): string =>
  Segment.without_owed_spaces(seg)
  |> Printer.of_segment(~holes="", ~concave_holes="", ~refractors=[]);

/* An edit state as the semantic parse reads it: completed, and which of its
   tiles were unfinished */
let complete = (seg: Segment.t) => {
  let result = CanonicalCompletion.for_make_term(seg);
  (
    CanonicalCompletion.masks_of_records(result.shard_records),
    result.completed_seg,
  );
};

let roundtrips = (seg: Segment.t): bool => {
  let (masks, completed) = complete(seg);
  let term = MakeTerm.go_impl(~masks, completed).term;
  let seg2 = Test_ExpToSegment.exp_to_segment_roundtrip(term);
  let ok =
    Segment.deep_tile_complete(completed)
    && String.equal(print_g(seg), print_g(seg2))
    && Segment.equiv_mod_grout(~mold_sorts=false, seg, seg2);
  if (!ok) {
    /* surface the state for shrinking/debugging */
    let show = s =>
      "\""
      ++ String.escaped(Printer.of_segment(~holes="?", ~refractors=[], s))
      ++ "\"";
    let why =
      (Segment.deep_tile_complete(completed) ? "" : " INCOMPLETE")
      ++ (String.equal(print_g(seg), print_g(seg2)) ? "" : " TEXT")
      ++ (
        Segment.equiv_mod_grout(~mold_sorts=false, seg, seg2) ? "" : " EQUIV"
      );
    print_endline(
      "FUZZ FAIL [" ++ why ++ " ]: " ++ show(seg) ++ " -> " ++ show(seg2),
    );
  };
  ok;
};

/* Each extra prefix plus, and no infix plus, must be marked as a bad variant. */
let plus_is_checked = (~extra, editor) => {
  let seg = Test_ParserAgreement.segment(editor);
  let term = Test_ParserAgreement.read(seg);
  let info = Test_Statics_Prelude.statics(term);
  let wrong_variant = id => {
    let marks =
      Info.marks_of(Option.value_exn(Statics.Map.lookup(id, info)));
    List.exists(
      marks,
      ~f=
        fun
        | Mark.TypWantConstructorFoundType(_) => true
        /* Other errors alone cannot tell us whether the parser kept each extra plus. */
        | _ => false,
    );
  };
  let pluses =
    EditingPrelude.find_tiles(t => Tile.has_label(t, ["+"]), seg);
  /* Sum entries can share info with an infix plus. Only the
     representative ID carries the diagnostic in the editor. */
  let expected =
    List.take(List.drop(pluses, 1), extra)
    |> List.map(~f=(tile: Tile.t) => tile.id);
  let sites = Statics.Map.error_ids(info);
  (extra != 0 || List.is_empty(Test_Statics_Prelude.errors(info)))
  && List.length(pluses) > extra
  && List.length(expected) == extra
  && List.length(sites) == extra
  && List.for_all(expected, ~f=id =>
       List.mem(sites, id, ~equal=Id.equal) && wrong_variant(id)
     )
  || QCheck.Test.fail_reportf(
       "plus_is_checked: expected %d extra pluses, got %d marks",
       extra,
       List.length(sites),
     );
};

/* Check the diagnostic, both readings and both prints of the same definition. */
let sum_reads_back = (~extra, text) => {
  open Test_ParserAgreement;
  let editor = Option.value_exn(editor_zipper(text));
  let term = Option.value_exn(menhir_term(text));
  plus_is_checked(~extra, editor)
  && (
    editor_keeps_the_text(~text, ~editor)
    || QCheck.Test.fail_report("editor_keeps_the_text")
  )
  && (
    parses_the_program(~term, ~editor)
    || QCheck.Test.fail_report("parses_the_program")
  )
  && (
    roundtrips(segment(editor))
    || QCheck.Test.fail_report("exact print changed the sum")
  )
  && ReadBack.print_reads_back(term);
};

let leading_plus = {
  let entries = {
    open QCheck.Gen;
    let* name = MenhirParser.AST.gen_constructor_ident;
    let* gap =
      oneof([return(" "), return(""), Test_ParserAgreement.secondary]);
    let* payload =
      option(list_size(int_range(1, 3), oneof_list(Token.base_typs)));
    let+ more = bool;
    name
    ++ Option.value_map(payload, ~default="", ~f=ts =>
         gap ++ "(" ++ String.concat(~sep=", ", ts) ++ ")"
       )
    ++ (more ? " + B" : "");
  };
  QuickAndSlow.law(
    ~quick=3,
    ~count=40,
    "a sum preserves argument spacing and reports each extra leading plus",
    QCheck.make(~print=Fn.id, entries),
    entries => {
      let source = prefix => "type t = " ++ prefix ++ entries ++ " in 1";
      sum_reads_back(~extra=0, source("+ "))
      && sum_reads_back(~extra=1, source("+ + "))
      && sum_reads_back(~extra=2, source("+ #c# + + "));
    },
  );
};

/* Programs with labels */
let label_programs = [|
  "(a=1, b=2)",
  "e.a",
  "f(a=x).b",
  "let f@<a>(v=x:a) = x in f",
  "module M@<a>(X:S) = X.v in M",
  "a=1",
  "let t : T..a = ? in t",
  "let (a=x, b=y) : (a=Int, b=T) = e in x",
  "case x | (a=y) => y | A => 1 end",
  "{ let a = 1; .b }",
  "let t : { let a : (b=Int); type T = (c=Int) } = ? in t",
  "type T = (a=Int) in module M = { let (b=x) = ? } in ?",
|];
/* Those that make or unmake a label come often. */
let label_chars =
  Array.of_list(
    List.concat_map(["=", ".", "(", ")"], ~f=c => [c, c, c])
    @ ["a", "b", "[", "]", "{", "}", ",", "+", ":", "?", "_", "|", ">", ";"],
  );
/* Edits for [edited]: text is typed and deleted around the caret, and parts are
   selected and wrapped. */
let label_edit = (n: int): list(Action.t) => {
  let k = n / 14;
  let d: Util.Direction.t = k mod 2 == 0 ? Left : Right;
  switch (n mod 14) {
  | 0
  | 1
  | 2
  | 3 => [Insert(label_chars[k mod Array.length(label_chars)])]
  | 4 => [Insert(" ")]
  | 5
  | 6 => [Move(Local(d, ByToken))]
  | 7 => [Move(Local(d, ByChar))]
  | 8 => [Select(Resize(Local(d, ByToken)))]
  | 9
  | 10
  | 11
  | 12 =>
    let opener = List.nth_exn(["(", "{", "["], k / 2 mod 3);
    [Select(Resize(Local(d, ByToken))), Insert(opener)];
  | _ => [Destruct(Local(d, ByChar))]
  };
};

let show_actions = actions =>
  String.concat(~sep=", ", List.map(actions, ~f=Action.show));

let fuzz_labels =
  QCheck.Test.make(
    ~name="a tile molded as a label is read as one, up to an unmatched closer",
    ~count=800,
    edits_of(label_programs),
    ((start, _, _) as case) => {
      let (actions, final) = edited(label_programs, ~edit=label_edit, case);
      /* After an unmatched closing delimiter the zipper takes a parent's sort
         from what is before it, and a program molded as a whole does not:
         `1 : ?)(e.b)` is a call there. What is before it is still checked. */
      let has_unmatched_closer = p =>
        EditingPrelude.find_tiles(
          t => !List.mem(t.shards, 0, ~equal=Int.equal),
          [p],
        )
        |> (closers => !List.is_empty(closers));
      let outside = Nib.Shape.concave();
      let (before, after) =
        List.split_while(Zipper.zip(final), ~f=p =>
          !has_unmatched_closer(p)
        );
      switch (
        EditingPrelude.misread_label_tiles(
          List.is_empty(after)
            ? final
            : Zipper.unzip(Segment.regrout((outside, outside), before)),
        )
      ) {
      | [] => true
      | tiles =>
        QCheck.Test.fail_reportf(
          "%s, after %s: `%s` has %s",
          label_programs[start],
          show_actions(actions),
          EditingPrelude.print_seg(Zipper.zip(final)),
          String.concat(~sep="; ", tiles),
        )
      };
    },
  );

/* A definition that waits for its `in` becomes an item where completion finds
   that it stands in a module, as the `type` of `{ let x : a ; type t = b }`
   does. So does the `let` of a signature that completion takes out of its type,
   as in `type t = ? { let x : a }`. So each is taken for an item here, on both
   sides. */
let rec as_items = (seg: Segment.t): Segment.t =>
  List.map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      let t = {
        ...t,
        children: List.map(t.children, ~f=as_items),
      };
      let waits = Tile.has_end(Left, t) && !Tile.has_end(Right, t);
      switch (Form.Expansion.try_get(Mod, Tile.token(t, 0))) {
      | Some((label, _))
          when waits && Tile.is_definition_form(t) || Sort.equal(t.sort, Sig) =>
        let (form, sort) = Form.classify_label(Mod, label);
        Piece.Tile({
          ...t,
          form,
          sort,
        });
      | Some(_)
      | None => Tile(t)
      };
    | Grout(_)
    | Secondary(_)
    | Projector(_) => p
    }
  );

/* What of a walk does not come back from its term, if anything: each token is
   there, in its order, as the same delimiter, and with the same blanks. Items
   of a module on lines of their own come back with the `;` that they lacked, and
   without it an item can stand there as another form's delimiters: the `let` of
   an expression. */
let lost_in_walk =
    (
      ~print=term => Test_ExpToSegment.exp_to_segment_roundtrip(term),
      seg: Segment.t,
    )
    : option(string) => {
  let (masks, completed) = complete(seg);
  let { term, terms, _ }: MakeTerm.t = MakeTerm.go_impl(~masks, completed);
  let back = print(term);
  /* An exact print leaves same-line splits as gaps. */
  let seg =
    ReadBack.recovered_items(~include_splits=false, terms, completed, seg);
  let (there, came) = (print_g(seg), print_g(back));
  let reading = seg =>
    Reading.of_segment(~print=print_g, Segment.without_owed_spaces(seg)).
      tokens;
  let same_token = (t: Reading.token, t': Reading.token) =>
    String.equal(t.word, t'.word);
  let same_delimiter = (t: Reading.token, t': Reading.token) =>
    Poly.equal(Form.label_of(t.form), Form.label_of(t'.form))
    && Poly.equal(t.shards, t'.shards);
  let what = Printf.sprintf("%s: %S came back as %S", _, there, came);
  if (!Segment.deep_tile_complete(completed)) {
    Some(what("not completed"));
  } else if (!List.equal(same_token, reading(seg), reading(back))) {
    Some(what("other tokens"));
  } else if (!String.equal(there, came)) {
    Some(what("other blanks"));
  } else if (!
               List.equal(
                 same_delimiter,
                 reading(as_items(seg)),
                 reading(as_items(back)),
               )) {
    Some(what("another delimiter"));
  } else {
    Segment.equiv_mod_grout(
      ~mold_sorts=false,
      as_items(seg),
      as_items(back),
    )
      ? None : Some(what("other pieces"));
  };
};

/* Leaves an unfinished program out of a law if more than one form of it lacks a
   delimiter, and counts it. */
let assume_one_lacking = (left_out: QuickAndSlow.aim, seg: Segment.t): unit => {
  let is_asked = EditingPrelude.one_form_lacks_a_delimiter_at_most(seg);
  if (!is_asked) {
    QuickAndSlow.reach(left_out);
  };
  QCheck.assume(is_asked);
};
let two_forms_lacking = () =>
  QuickAndSlow.aim("left out: two forms that lack a delimiter");

/* Asks for the text itself, to the blank, which no print promises. */
let fuzz_roundtrip = {
  let left_out = two_forms_lacking();
  QuickAndSlow.law(
    ~fixed=true,
    ~aims=[left_out],
    ~quick=2,
    ~count=200,
    "a random walk comes back from its term",
    QCheck.(
      list_size(Gen.int_range(10, 60), int_bound(1000000))
      |> set_shrink(Shrink.list)
      |> set_print(ns => show_actions(List.map(ns, ~f=action_of)))
    ),
    ns => {
      let z =
        List.fold_left(
          ~f=(z, n) => apply(z, action_of(n)),
          ~init=Zipper.init(),
          ns,
        );
      let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
      assume_one_lacking(left_out, seg);
      switch (lost_in_walk(seg)) {
      | None => true
      | Some(what) => QCheck.Test.fail_reportf("%s", what)
      };
    },
  );
};

/* Repro helper: rebuild an edit-derived state from typed text (for
   promoting shrunk fuzz counterexamples to targeted tests). For
   counterexamples that need moves/destructs, fold action_of over the
   shrunk int list instead. */
let type_string = (name: string, s: string): Zipper.t =>
  s
  |> String.to_list
  |> List.map(~f=c => Action.Insert(String.make(1, c)))
  |> apply_all_exn(name);

let typed_case = (name, str) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let seg =
        Zipper.unselect_and_zip(~erase_buffer=true, type_string(name, str));
      Alcotest.(check(bool))(name, true, roundtrips(seg));
    },
  );

let typed_regressions = (
  "Round-Trip: Edit-Derived",
  [
    typed_case("adjacent op run after ascription", "?: ?+=>+f"),
    typed_case("a hole that owes a space", "1 x"),
    typed_case("A missing operator in a module definition", "{let x=1 2}"),
    typed_case("A gap in a module type definition", "{type t=Int Bool}"),
    typed_case("A gap in a nested module definition", "{module M=1 2}"),
    typed_case("Two gaps before a semicolon", "{let x=1 2 3; x}"),
    typed_case("A missing operator before a stray closer", "{let=1 2)"),
    typed_case("Expressions in a signature before an unclosed list", ":{f["),
    typed_case("Expressions in a signature with an orphan closer", ":)?}l)"),
    typed_case("A gap after a signature item", ":{x; y z}"),
    typed_case("An item inside an implied opener", "{let=1)"),
    typed_case("adjacent op run infix", "1 +=>+ 2"),
    typed_case("adjacent op run stars", "1 ***** 2"),
    typed_case("two leading pluses in an unfinished sum", ":(+ +"),
    typed_case("a sum with a leading plus as a bad entry", ":(+ +A+B)"),
    typed_case("comments between leading pluses", ":(+ #c# + +A)"),
    typed_case("stranded prefix minus on typ side", ": -"),
    typed_case("keyword prefix in op position", "?]l"),
    typed_case("singleton labeled list element", "=]"),
    typed_case("unknown operator before a type", ":a i|y*"),
    typed_case("infix op left of a lone =", "?+?=?"),
    typed_case("orphan closer left of a lone =", "?]=?"),
    typed_case("unit in list", "[()"),
    typed_case("a word that touches a closer", "if)t"),
    typed_case("cross-sort list closer at typ", "?:?]"),
    typed_case("typ-side postfix parens", "?:1("),
    /* From fuzz seed 4: it was printed with a second `(` */
    typed_case("unclosed argument in a sum", "type t = + A(b"),
    typed_case("line-initial prefix minus", "(\n\n-?"),
    /* From fuzz seeds 108, 110 and 116: a hole's pieces after a `:` */
    typed_case("stranded paren and operator at typ", ":? ?(>"),
    typed_case("stranded bar in a list at typ", ":[|l["),
    /* From fuzz seed 331. In an expression the arrow has no form. */
    typed_case("arrow between types beside an operator", ":(>->"),
    typed_case("arrow between expressions", "1 -> 2"),
    typed_case("unit applied at typ", ":1()l"),
    /* From fuzz seeds 1 and 110 */
    typed_case("operator before a hole at typ", "?:l e?|?+?"),
    typed_case("operator in an unclosed list at typ", ":[|l["),
    /* Each once came back without a bracket, or with it elsewhere. */
    typed_case("unclosed parens around a colon at typ", ":a b(:"),
    typed_case("ascribed unit applied at typ", ":2():i"),
    typed_case("typ-side incomplete paren", "?:?("),
    typed_case("orphan closer under incomplete parens", "(?\n(]"),
    typed_case("prefix witness: i completes to in", "let x = 1 i 2"),
    typed_case("prefix witness: e completes to else", "if true then 1 e 2"),
    /* An expression where a type or pattern belongs is kept whole inside a
       hole; the spaces around it must be recorded once, not on both (#3354) */
    typed_case("projected string at typ", "1 : ^^text(\"a\")"),
    typed_case("projected number at typ, spaced", "1 : [ ^^fold(2) ]"),
    typed_case("projected sum at pat", "fun ^^fold(1 + 2) -> 3"),
    typed_case("if at typ", "1 : if a then b else c"),
    typed_case("case at typ", "1 : case x | y => z end"),
    typed_case("if at pat", "fun if a then b else c -> 1"),
    typed_case(
      "a list of three type parameters that is a hole",
      "typfun (B w(x, ?, y)) -> z",
    ),
    typed_case(
      "rules in the pattern of a rule",
      "case 1 | _ | _ => m => 1 end",
    ),
  ],
);

/* Action sequences for shrunk counterexamples that pure typing cannot
   reproduce. */
let actions_case = (name, actions: list(Action.t)) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let z = apply_all_exn(name, actions);
      let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
      Alcotest.(check(bool))(name, true, roundtrips(seg));
    },
  );

/* The same, from the int list the fuzzer reports. */
let replay_case = (name, ns) =>
  actions_case(name, List.map(~f=action_of, ns));

/* A missing delimiter implies a hole, which is not printed; the whitespace
   and comments the user typed beside it are. The caret first steps past the
   empty program's hole, so the text lands between that hole and the closer. */
let beside_implied_hole = (name, text) =>
  actions_case(
    name,
    [
      Move(Local(Right, ByChar)),
      ...String.to_list(text)
         |> List.map(~f=c => Action.Insert(String.make(1, c))),
    ],
  );

/* A text whose characters are typed in the order given by their places in it,
   for what depends on the order. */
let in_order_case = (name, text, order) =>
  actions_case(
    name,
    List.folding_map(
      order,
      ~init=([], 0),
      ~f=((typed, caret), i) => {
        let place = List.count(typed, ~f=j => j < i);
        let d: Util.Direction.t = place < caret ? Left : Right;
        let moves =
          List.init(Int.abs(place - caret), ~f=_ =>
            Action.Move(Local(d, ByChar))
          );
        (
          ([i, ...typed], place + 1),
          moves @ [Action.Insert(String.make(1, text.[i]))],
        );
      },
    )
    |> List.concat,
  );

/* Deleting the parens makes both `in`s delimiters at once, with a hole between
   them, and what follows is typed without raising. */
let hole_between_delimiters =
  Alcotest.test_case(
    "a hole between two operands that become delimiters",
    `Slow,
    () => {
      let type_ = (s, z) =>
        String.to_list(s)
        |> List.fold_left(
             ~f=(z, c) => apply(z, Insert(String.make(1, c))),
             ~init=z,
           );
      let times = (n, a, z) =>
        List.fold_left(
          ~f=(z, _) => apply(z, a),
          ~init=z,
          List.range(0, n),
        );
      let left = n => times(n, Action.Move(Local(Left, ByChar)));
      let delete = times(1, Action.Destruct(Local(Left, ByChar)));
      /* The caret also stops at each hole. */
      let z =
        type_string("a hole in an operand", "of_alfa_exp  (1 in in 2) end")
        |> left(String.length("(1 in in 2) end") + 1)
        |> type_("let x = let y =")
        |> times(1, Action.Move(End))
        |> left(String.length(" end"))
        |> delete
        |> left(String.length("1 in in 2") + 1)
        |> delete
        |> times(1, Action.Move(End))
        |> type_(" ");
      Alcotest.(check(string))(
        "an operand's hole, and the last space typed",
        "of_alfa_exp  let x = let y =1 in? in 2 end ",
        Printer.of_segment(
          ~holes="?",
          ~concave_holes="~",
          ~refractors=[],
          Zipper.unselect_and_zip(~erase_buffer=true, z),
        ),
      );
    },
  );

/* Once raised in Tile.reassemble: pieces of two forms had one id. */
let deleted_in_an_unfinished_form =
  Alcotest.test_case(
    "a letter deleted in an unfinished form that holds another",
    `Slow,
    () => {
      let text = "hint of_alfa_pat x end test a end";
      let z =
        List.range(0, String.length(text) - 9)
        |> List.fold_left(
             ~f=(z, _) => apply(z, Move(Local(Left, ByChar))),
             ~init=type_string(text, text),
           )
        |> apply(_, Destruct(Local(Left, ByChar)));
      Alcotest.(check(string))(
        "text",
        "hint of_lfa_pat x end test a end",
        print_g(Zipper.unselect_and_zip(~erase_buffer=true, z)),
      );
    },
  );

/* One edit that turns the shapes on both sides of a hole turns the hole. */
let hole_turned =
  Alcotest.test_case(
    "a hole whose two sides turn",
    `Quick,
    () => {
      let hole = (shape): Segment.t => [
        Grout(Grout.mk(~id=Id.invalid, shape)),
      ];
      let concave = Nib.Shape.concave();
      Alcotest.(check(EditingPrelude.segment))(
        "an operator's, between two operators",
        hole(Convex),
        Segment.regrout((concave, concave), hole(Concave)),
      );
    },
  );

let replay_regressions = (
  "Round-Trip: Edit-Derived Replays",
  [
    /* From fuzz seeds 1, 19 and 7, and one of CI's: operators beside the holes
       of a type were lost */
    typed_case("| between the pieces of a type", "type t = l e?|? in 1"),
    in_order_case("| after a type's hole", ": |ll=]", [2, 0, 1, 6, 5, 3, 4]),
    in_order_case(
      "two operators in a type's parentheses",
      ":(+*l [",
      [2, 0, 1, 6, 5, 3, 4],
    ),
    in_order_case(
      ", and + after a : in a type's parentheses",
      ":(| :+,l",
      [4, 5, 7, 6, 0, 2, 1, 3],
    ),
    replay_case("glom () over stray grout", [230, 107, 220, 0]),
    replay_case("nested orphan closers", [230, 107, 270, 230]),
    replay_case("parens-vs-ap mold drift", [230, 276, 196, 230, 0]),
    replay_case("orphan ] between : and *", [270, 160, 127, 220, 250]),
    replay_case("crossed synthesized delimiters", [220, 280, 6, 220, 250]),
    beside_implied_hole("space before an orphan closer", " )"),
    beside_implied_hole("line before an orphan closer", "\n]"),
    beside_implied_hole("comment before an orphan closer", "# c #\n)"),
    replay_case(
      "prefix witness right after an orphan closer",
      [20, 177, 250, 177, 0, 30, 37, 15, 18, 50],
    ),
    /* From fuzz seeds 123 and 208 */
    replay_case("> typed into a type's brackets", [270, 250, 167, 240, 180]),
    replay_case(
      "* typed into a type's brackets",
      [250, 147, 270, 0, 0, 0, 240, 160],
    ),
    /* From fuzz seed 108 */
    replay_case(
      "operator in two unclosed parens at typ",
      [
        768193,
        393873,
        636646,
        264504,
        982623,
        138554,
        143124,
        681723,
        878011,
      ],
    ),
    /* From fuzz seed 116: `:\n2():i` */
    replay_case(
      "a call in a type, on a line of its own",
      [
        920151,
        293981,
        38549,
        53136,
        369602,
        682984,
        287457,
        954320,
        142622,
        592452,
      ],
    ),
    deleted_in_an_unfinished_form,
    hole_between_delimiters,
    hole_turned,
    replay_case("complete non-ctor post-parens at typ", [270, 30, 50]),
    /* #3354, shrunk to [520530, 55585, 710760, 0, 0, 1896, 0, 618769]. The
       newline turns the string into a text projector, leaving
       `?: ^^text("ll\n")`: a string where the type belongs. */
    actions_case(
      "newline in a string at typ",
      [
        Insert(":"),
        Insert(" "),
        Insert("\""),
        Insert("l"),
        Insert("l"),
        Insert("\n"),
        Insert("l"),
        Destruct(Local(Left, ByChar)),
      ],
    ),
    /* The other way around: deleting the `:` leaves a projected type, with
       spaces around it, where an expression belongs. */
    actions_case(
      "projected type at exp",
      List.map(
        ~f=c => Action.Insert(String.make(1, c)),
        String.to_list(": ^^fold(Int -> Int) "),
      )
      @ [
        /* past the space, the projector and the other space */
        Move(Local(Left, ByChar)),
        Move(Local(Left, ByChar)),
        Move(Local(Left, ByChar)),
        Destruct(Local(Left, ByChar)),
      ],
    ),
    actions_case(
      "a space that a hole owes, in a completion without the hole",
      [
        Insert(":"),
        Insert("-"),
        Move(Local(Left, ByChar)),
        Insert("("),
        Insert("*"),
        Insert(" "),
      ],
    ),
  ],
);

/* A program written with its delimiters complete, where any operator may stand
   between any two operands and an operand may follow another with nothing
   between: what the reader makes holes of. */
module Written = {
  type node =
    | Token(string)
    /* the delimiters, with a run of nodes after each but the last */
    | Form(list(string), list(list(node)));

  let rec text = (nodes: list(node)): string =>
    nodes
    |> List.map(~f=node =>
         switch (node) {
         | Token(s) => s
         | Form(delims, children) =>
           let rec go = (delims, children) =>
             switch (delims, children) {
             | ([d, ...delims], [c, ...children]) => [
                 d,
                 text(c),
                 ...go(delims, children),
               ]
             | (delims, []) => delims
             | ([], [_, ..._]) => []
             };
           String.concat(~sep=" ", go(delims, children));
         }
       )
    |> String.concat(~sep=" ");

  /* Left out: `.` and `...`, whose left operand Menhir needs parentheses
     around, which after a hole read as a call. */
  let operators = [|
    "-",
    "+",
    "*",
    "**",
    "::",
    "@",
    "->",
    "=",
    ">",
    "==",
    "&&",
    ",",
    ";",
    ":",
    "|>",
    "|",
    "!:",
    "===",
  |];

  let atoms = (sort: Sort.t) =>
    switch (sort) {
    | Pat => [|"x", "_", "1", "true", "\"s\"", "()", "[]", "?", "A"|]
    | Typ => [|
        "Int",
        "SInt",
        "Nat",
        "Bool",
        "Float",
        "String",
        "Void",
        "()",
        "a",
        "?",
        "a.b",
      |]
    | TPat => [|"t", "u"|]
    | Hyp => [|"t", "t2", "?", "_", "1"|]
    /* The remaining sort here is Exp. */
    | _ => [|
        "x",
        "x…",
        "_",
        "1",
        "2.5",
        "true",
        "false",
        "undefined",
        "\"s\"",
        "()",
        "[]",
        "{}",
        "^lit",
        "?",
        "A",
        "x.a",
        "x.`a b`",
        "of_ctx L(x) end",
        "of_alfa_exp R(1).snd end",
        "of_alfa_pat L(x) end",
      |]
    };

  /* Forms that end with a delimiter, and those that go on with an operand. */
  let closed = (sort: Sort.t): array((list(string), list(Sort.t))) =>
    switch (sort) {
    | Pat => [|(["(", ")"], [Pat]), (["A (", ")"], [Pat])|]
    | Typ => [|
        (["(", ")"], [Typ]),
        (["[", "]"], [Typ]),
        (["A(", ")"], [Typ]),
        (["( + A(", ") + a )"], [Typ]),
        (["( + A (", ") + a )"], [Typ]),
        /* Two terms side by side are two items here, too. */
        (["{ let x : (", ") ; type t = (", ") ; x }"], [Typ, Typ]),
        (["{ x , (", ") , y ; let y }"], [Typ]),
      |]
    | TPat => [|(["(", ")"], [TPat])|]
    /* as above */
    | _ => [|
        (["(", ")"], [Exp]),
        (["[", "]"], [Exp]),
        (["f (", ")"], [Exp]),
        (["f @<", ">"], [Typ]),
        (["test", "end"], [Exp]),
        (["hint", "test", "end"], [Exp, Exp]),
        (["case", "|", "=>", "end"], [Exp, Pat, Exp]),
        /* Two terms side by side are two items here, and print with a `;`. */
        (
          [
            "{ let (",
            ") = (",
            ") ; type",
            "= (",
            ") ; module M = (",
            ") ; x }",
          ],
          [Pat, Exp, TPat, Typ, Exp],
        ),
      |]
    };
  /* A tuple or an argument with labels: a name, one in quotes, none, and one
     still to be written. */
  let labeled = (sort: Sort.t): array((list(string), list(Sort.t))) => {
    let after = opened => [|
      ([opened ++ " a =", ")"], [sort]),
      ([opened ++ " `a b` =", ", b =", ")"], [sort, sort]),
      ([opened, ", _ =", ", ? =", ")"], [sort, sort, sort]),
    |];
    switch (sort) {
    | Pat => Array.append(after("("), after("A ("))
    | Typ =>
      Array.append(after("("), [|(["( + A( a =", ") + a )"], [Typ])|])
    /* the others with labels are expressions */
    | _ =>
      Array.concat([
        after("("),
        after("f ("),
        [|(["[ a =", ", b =", "]"], [Exp, Exp])|],
      ])
    };
  };
  let prefix = (sort: Sort.t): array((list(string), list(Sort.t))) =>
    switch (sort) {
    /* a rule outside of a `case` */
    | Pat => [|(["-"], []), (["_ |", "=>"], [Pat])|]
    | Typ => [|(["poly", "->"], [TPat]), (["rec", "->"], [TPat])|]
    /* as above */
    | _ => [|
        (["-"], []),
        (["!"], []),
        (["fun", "->"], [Pat]),
        (["fix", "->"], [Pat]),
        (["forall", "->"], [Pat]),
        (["typfun", "->"], [TPat]),
        (["let", "=", "in"], [Pat, Exp]),
        (["theorem", "=", "in"], [Hyp, Exp]),
        (["type", "=", "in"], [TPat, Typ]),
        (["use", "in"], [Typ]),
        (["module M =", "in"], [Exp]),
        (["eval", "in"], [Exp]),
        (["hide", "in"], [Exp]),
        (["pause", "in"], [Exp]),
        (["debug", "in"], [Exp]),
        (["if", "then", "else"], [Exp, Exp]),
      |]
    };

  /* Draw the boundary as well as the operands: arbitrary combinations
     seldom put a stray piece at the end of a type or module item. */
  let boundary = {
    open QCheck.Gen;
    let* name = oneof_list(["x", "y", "z"]);
    let* op = oneof_list(["===", "!:", "@@@"]);
    let+ words =
      oneof_list([
        ["1", op, "-2"],
        [name ++ ".a", op, "-1"],
        ["fun", name, ":", "a", "==", "x", "->", name],
        [name, ":a", "b(c)", op, "1"],
        [name, ":a", "()", "+", "1"],
        ["1:a", "->", "1(" ++ name ++ ")"],
        [
          "1",
          ":",
          "{",
          "let",
          name,
          ":",
          "fun",
          "y",
          "->",
          "y",
          ":",
          "z",
          "}",
        ],
        ["1", ":", "rec", "t", "->", name, op, "y", "+", "z"],
        ["fun", name, ":", "1", "+", "z", "->", "1"],
        ["fun", name, op, "-2", "->", name],
        ["{", "type", "t", "=", "(a", name ++ ")", "}"],
        ["{", "let", name, "=", "(x", "y)", ";", "1", "}"],
        ["1", ":", "(a", ">", name, "->", "c)"],
        ["type", "t", "=", "?", "**", "Int", "+", "a", "in", name],
        /* a number ends the type that it stands in */
        ["1", ":", "rec", "t", "->", "Int", "->", "2.5", "=", name],
        ["1", ":", "poly", "t", "->", "Int", ":", "2.5", name],
        ["fun", name, ":", "2.5", "=", "x", "->", "1"],
        /* a type's binder, in an expression once the first `(` is closed */
        ["1", ":", "(", "a", ">", "(", "rec t ->", "a", ")", ",", name, ")"],
      ]);
    List.map(words, ~f=t => Token(t));
  };
  let gen: QCheck.Gen.t(list(node)) = {
    open QCheck.Gen;
    let rec run = (sort: Sort.t, depth) => {
      let* n = int_range(1, max(1, 5 - 2 * depth));
      let* first = operand(sort, depth);
      let+ rest = rest(sort, depth, n - 1);
      first @ rest;
    }
    and rest = (sort, depth, n) =>
      if (n <= 0) {
        return([]);
      } else {
        let operators =
          switch (sort) {
          /* An `=` ends a binder. */
          | TPat => Array.filter(operators, ~f=op => !String.equal(op, "="))
          | _ => operators
          };
        let* operator =
          oneof_weighted([
            (3, map(Option.some, oneof_array(operators))),
            (2, return(None)),
          ]);
        let* next =
          switch (operator, sort) {
          | (Some(":"), Exp | Pat) => operand(Typ, depth)
          /* any other operator, or none, has another operand of the sort */
          | _ => operand(sort, depth)
          };
        let+ rest = rest(sort, depth, n - 1);
        List.map(Option.to_list(operator), ~f=o => Token(o)) @ next @ rest;
      }
    and operand = (sort, depth) => {
      let atom = map(s => [Token(s)], oneof_array(atoms(sort)));
      let form = ((delims, sorts)) =>
        map(
          children => Form(delims, children),
          flatten_list(List.map(sorts, ~f=sort => run(sort, depth + 1))),
        );
      let closed = map(f => [f], oneof_array(closed(sort)) >>= form);
      let labeled = map(f => [f], oneof_array(labeled(sort)) >>= form);
      let prefixed = {
        let* f = oneof_array(prefix(sort)) >>= form;
        let+ operand = run(sort, depth + 1);
        [f, ...operand];
      };
      switch (sort) {
      | _ when depth >= 3 => atom
      | Hyp => atom
      | TPat => oneof_weighted([(3, atom), (1, closed)])
      /* the others have prefix forms */
      | _ =>
        oneof_weighted([
          (3, atom),
          (1, closed),
          (1, labeled),
          (1, prefixed),
        ])
      };
    };
    oneof_weighted([(3, run(Exp, 0)), (2, boundary)]);
  };

  /* Without one node, with a form's children in its place, or with a smaller
     child. */
  let rec shrink = (nodes: list(node)): QCheck.Iter.t(list(node)) => {
    open QCheck.Iter;
    let at = (i, by) =>
      List.concat_mapi(nodes, ~f=(j, node) => i == j ? by : [node]);
    let shrink_node = (i, node) =>
      switch (node) {
      | Token(_) => empty
      | Form(delims, children) =>
        append(
          map(at(i), of_list(children)),
          of_list(List.mapi(children, ~f=(k, child) => (k, child)))
          >>= (
            ((k, child)) =>
              map(
                child =>
                  at(
                    i,
                    [
                      Form(
                        delims,
                        List.mapi(children, ~f=(l, c) => l == k ? child : c),
                      ),
                    ],
                  ),
                shrink(child),
              )
          ),
        )
      };
    of_list(List.mapi(nodes, ~f=(i, node) => (i, node)))
    >>= (((i, node)) => append(return(at(i, [])), shrink_node(i, node)));
  };

  let arb = QCheck.make(~print=text, ~shrink, gen);
  let small = QCheck.make(~print=text, ~shrink, boundary);
  /* Adjacent signs can put expression operands inside a type's hole. */
  let sign_runs = {
    let signs =
      Array.filter_map(
        prefix(Exp),
        ~f=
          fun
          | ([op], []) => Some(op)
          | _ => None,
      );
    open QCheck.Gen;
    let gen = {
      let* signs = list_size(int_range(2, 5), oneof_array(signs));
      let* (delims, _) =
        oneof_array(
          Array.filter(
            Array.append(closed(Typ), labeled(Typ)), ~f=((_, sorts)) =>
            List.length(sorts) == 1
          ),
        );
      let+ rhs = oneof_array(atoms(Exp));
      let run = [Token("f"), Token(String.concat(signs)), Token(rhs)];
      [Token("1 :"), Form(delims, [run]), Token("-> Bool")];
    };
    QCheck.make(~print=text, gen);
  };
};

/* The same program without the parentheses that only group expressions or types: not
   those that are open or that end something unfinished, nor those that apply a
   hole (IdTag.hole_parens), nor those of a label, which is a name without them,
   nor those around code of another sort, which are what is read at that sort,
   nor those that keep a sum entry from declaring a constructor,
   nor those around a tuple with a `_`, which without them makes a call a partial
   one (`f((_, 1))`), nor those around nothing, `(  )`, whose text without them
   is a space. Patterns keep theirs: without them some have no spelling
   (`-(1)`). */
let without_parens = (seg: Segment.t, e: Language.Exp.t): Language.Exp.t => {
  open Language;
  let grouping = ref(Id.Set.empty);
  let _: Segment.t =
    Segment.map_deep(
      List.map(~f=(p: Piece.t) => {
        if (Segment.deep_tile_complete([p])) {
          grouping := Id.Set.add(grouping^, Piece.id(p));
        };
        p;
      }),
      seg,
    );
  let kept = ref(Id.Set.empty);
  let keep = id => kept := Id.Set.add(kept^, id);
  let groups = id => Id.Set.mem(grouping^, id) && !Id.Set.mem(kept^, id);
  /* In + (A), + (A(t)) and + (A)(t), parentheses on the entry
     or its head keep it from declaring a constructor. Only the
     remaining parentheses group the types inside that entry. */
  let keep_entry = (v: ConstructorMap.variant(Typ.t)) =>
    switch (v) {
    | Variant(_) => ()
    | BadEntry(t) =>
      let head =
        switch (Typ.written_term(Typ.strip_wrappers(t))) {
        | TypParamAp(head, _) => head
        | _ => t
        };
      if (Option.is_some(Typ.var_of(Typ.strip_wrappers(head)))) {
        keep(Typ.rep_id(t));
        keep(Typ.rep_id(head));
      };
    };
  Exp.map_term(
    /* what stands where a label should be shares its ids */
    ~f_label=
      (continue, l) => {
        keep(Label.rep_id(l));
        continue(l);
      },
    ~f_exp=
      (continue, e) =>
        switch (continue(e)) {
        | { term: Parens({ term: MultiHole([_]) | EmptyHole, _ }), _ } as e => e
        | { term: Parens({ term: Tuple(es), _ }), _ } as e
            when
              List.exists(es, ~f=entry =>
                Exp.is_deferral(TupleEntry.value(entry))
              ) => e
        | { term: Parens(inner), _ } as e when groups(Exp.rep_id(e)) => inner
        | e => e
        },
    ~f_typ=
      (continue, t) => {
        switch (Typ.written_term(t)) {
        | Sum(entries) => List.iter(entries, ~f=keep_entry)
        | _ => ()
        };
        let t = continue(t);
        switch (Typ.written_term(t)) {
        | Parens(inner) =>
          switch (Typ.written_term(inner)) {
          /* In `typfun : (A) -> 1`, the parentheses make A a type
             pattern inside the type's hole. Bare, it would be a type. */
          | Unknown(Hole(EmptyHole | MultiHole([_]))) => t
          | _ => groups(Typ.rep_id(t)) ? inner : t
          }
        | _ => t
        };
      },
    e,
  );
};

/* An `=` after an ascription that is not in parentheses takes all before it for
   a type's label, as in `x == y !: fun z -> z : A = 1`. In parentheses, which
   `==` gives its operand, the ascription ends before the `=`. So this matters
   only where the print adds parentheses. */
let rec has_label_after_ascription = (seg: Segment.t): bool => {
  let has = (family, sort) =>
    List.exists(seg, ~f=(p: Piece.t) =>
      switch (p) {
      | Tile({ form: Compound(f), sort: s, _ }) =>
        Poly.equal(f, family) && Sort.equal(s, sort)
      | Tile(_)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => false
      }
    );
  has(TypeAsc, Exp)
  && has(TupleLabeled, Typ)
  || List.exists(seg, ~f=(p: Piece.t) =>
       switch (p) {
       | Tile(t) => List.exists(t.children, ~f=has_label_after_ascription)
       | Grout(_)
       | Secondary(_)
       | Projector(_) => false
       }
     );
};

/* Whether one of a hole's pieces opens with a parenthesis, which after a space
   would read as a call. The unit token () must still survive ordinary text readback. */
let rec has_marked_hole = (seg: Segment.t): bool =>
  switch (seg) {
  | [Grout({ shape: Concave, _ }), ...rest]
      when String.equal(Segment.first_string(rest), "(") =>
    true
  | [Tile(t), ...rest] =>
    List.exists(t.children, ~f=has_marked_hole) || has_marked_hole(rest)
  | [Grout(_) | Secondary(_) | Projector(_), ...rest] =>
    has_marked_hole(rest)
  | [] => false
  };

/* The text of a print. An operand that is still to be written is left out, as
   the editor shows a hole there and no character. */
let printed_text = (seg: Segment.t): string =>
  Printer.of_segment(~holes=" ", ~concave_holes=" ", ~refractors=[], seg);

/* The pieces that a text is, typed from its start to its end. Not
   Parser.to_segment, which starts anew within a long text, also before a `-`: a
   subtraction there reads as a negation. */
let typed = (text: string): Segment.t =>
  Zipper.unselect_and_zip(
    ~erase_buffer=true,
    Option.value_exn(Parser.to_zipper(text, ~root=Exp)),
  );

/* The program that some pieces are, with what is unfinished in them completed
   as in the editor. */
let program_of = (seg: Segment.t): Language.Exp.t =>
  MakeTerm.from_zip_for_sem(Zipper.unzip(seg), ~root=Exp).term;

/* What a print promises, one definition for each property. `printed` is what the
   printer makes for editing of the program `e`, which is written `seg`. */
module Promise = {
  let same = Test_Printed.Law.same_reading;

  /* The print has the words of the program, in their order: all but its
     parentheses, spaces and line breaks. */
  let keeps_the_words = (seg: Segment.t, printed: Segment.t): bool => {
    let words = seg =>
      String.filter(print_g(seg), ~f=c => !String.contains(" ()\n", c));
    String.equal(words(seg), words(printed));
  };

  /* As many parentheses are open in the print as in the program: the print
     adds them only in pairs, and closes none that the user left open. */
  let keeps_open_parens_open = (seg: Segment.t, printed: Segment.t): bool => {
    let still_open = seg => {
      let count = c => String.count(print_g(seg), ~f=Char.equal(c));
      count('(') - count(')');
    };
    still_open(seg) == still_open(printed);
  };

  /* The printed pieces are the program. */
  let pieces_are_the_program = (e: Language.Exp.t, printed: Segment.t): bool =>
    same(e, program_of(printed));

  /* The printed text, typed again, is the program. */
  let text_is_the_program = (e: Language.Exp.t, printed: Segment.t): bool =>
    same(e, program_of(typed(printed_text(printed))));

  /* A second print, of the program that the first one is, changes nothing. */
  let second_print_changes_nothing =
      (~print: Language.Exp.t => Segment.t, printed: Segment.t): bool =>
    String.equal(print_g(printed), print_g(print(program_of(printed))));

  /* An exact print is the text itself, and has the pieces that it had. */
  let exact_print_is_the_text = (seg: Segment.t, exact: Segment.t): bool =>
    String.equal(print_g(seg), print_g(exact))
    && Segment.equiv_mod_grout(
         ~mold_sorts=false,
         as_items(seg),
         as_items(exact),
       );
};

/* What the laws below do not ask, and how often. Each is known to fail: see
   `known_to_fail`. Each has a maximum, well above what is seen: of 150 programs
   about 32 are printed only with their own parentheses, and up to 6 are excused
   for one of the others. */
module Excused = {
  let called =
    QuickAndSlow.aim(
      ~maximum=15,
      "prints excused for a ( after a missing operator reads as a call",
    );
  let labeled =
    QuickAndSlow.aim(
      ~maximum=15,
      "prints excused for added parentheses before a label's =",
    );
  let ungrouped =
    QuickAndSlow.aim(
      ~maximum=60,
      "printed only with their own parentheses, for what is no type in a type",
    );
  let aims = [called, labeled, ungrouped];
  let two_lacking = two_forms_lacking();
};
/* Counts a case that is one, and says so. */
let counted = (aim: QuickAndSlow.aim, is_one: bool): bool => {
  if (is_one) {
    QuickAndSlow.reach(aim);
  };
  is_one;
};

/* Whether something that is no type stands where a type belongs: the `a && - b`
   of `{ type t = (a && - b); x }`, or an expression among a signature's items.
   In parentheses it reads at another sort than without them. The printer does
   not know which of the two its term was, so it cannot always put back
   parentheses that were taken out (without_parens). Those that were written it
   keeps. */
let has_no_type_in_type = (e: Language.Exp.t): bool => {
  open Language;
  let found = ref(false);
  let _: Exp.t =
    Exp.map_term(
      ~f_typ=
        (continue, t) => {
          switch (Typ.written_term(t)) {
          | Unknown(Hole(MultiHole(pieces)))
              when List.exists(pieces, ~f=p => Option.is_none(Any.is_typ(p))) =>
            found := true
          | _ => ()
          };
          continue(t);
        },
      ~f_sig=
        (continue, item) => {
          switch (item.term) {
          | MultiHole(_) => found := true
          | SigHole(_)
          | SigLet(_)
          | SigType(_)
          | SigModule(_)
          | EmptyHole
          | Invalid(_) => ()
          };
          continue(item);
        },
      e,
    );
  found^;
};

let first_broken = (printed, promises) =>
  List.find_map(promises, ~f=((promise, kept)) =>
    kept() ? None : Some(promise ++ ", in the print " ++ print_g(printed))
  );
let piece_promises = (~print, e, printed) => [
  (
    "the pieces are the program",
    () => Promise.pieces_are_the_program(e, printed),
  ),
  (
    "a second print changes nothing",
    () => Promise.second_print_changes_nothing(~print, printed),
  ),
];

/* The first promise that a print of the program breaks, with that print. It is
   printed for editing, also when the printer has to put back the parentheses
   that group. A finished program is printed on one line and on several. An
   unfinished one is printed on one: its line breaks say where what it lacks goes
   (CanonicalCompletion). [regrouped]: also without_parens. */
let broken_promise =
    (~excusing=true, ~regrouped=true, seg: Segment.t): option(string) => {
  let excused = (aim, is_excused) => excusing && counted(aim, is_excused);
  let e = program_of(seg);
  let is_finished = Segment.deep_tile_complete(seg);
  let for_editing = (~inline, e) => {
    let print =
      ExpToSegment.exp_to_segment(
        ~ctx=ExpToSegment.in_scope_everywhere,
        ~settings=ExpToSegment.Settings.editable(~inline),
      );
    let printed = print(e);
    let parens = seg => String.count(print_g(seg), ~f=Char.equal('('));
    let labeled =
      excused(
        Excused.labeled,
        has_label_after_ascription(seg)
        && parens(printed)
        > parens(Test_ExpToSegment.exp_to_segment_roundtrip(e)),
      );
    let called = excused(Excused.called, has_marked_hole(printed));
    let text = [
      (
        "the text is the program",
        () => Promise.text_is_the_program(e, printed),
      ),
    ];
    [
      ("it keeps the words", () => Promise.keeps_the_words(seg, printed)),
      (
        "it keeps open parentheses open",
        () => Promise.keeps_open_parens_open(seg, printed),
      ),
    ]
    @ (labeled || called ? [] : text)
    @ (labeled ? [] : piece_promises(~print, e, printed))
    |> first_broken(printed);
  };
  let exactly = () => {
    let exact = Test_ExpToSegment.exp_to_segment_roundtrip(e);
    first_broken(
      exact,
      [
        (
          "an exact print is the text",
          () => Promise.exact_print_is_the_text(seg, exact),
        ),
      ],
    );
  };
  let programs =
    if (!regrouped || excused(Excused.ungrouped, has_no_type_in_type(e))) {
      [e];
    } else {
      [e, without_parens(seg, e)];
    };
  switch (
    List.find_map(is_finished ? [true, false] : [true], ~f=inline =>
      List.find_map(programs, ~f=for_editing(~inline))
    )
  ) {
  | Some(_) as broken => broken
  | None => exactly()
  };
};

let keeps_promises = (~regrouped=?, seg: Segment.t): bool =>
  switch (broken_promise(~regrouped?, seg)) {
  | None => true
  | Some(promise) => QCheck.Test.fail_reportf("not so: %s", promise)
  };

/* Reading the pieces preserves the second print even where retyping the
   text already changes the program. */
let broken_piece_promise = text => {
  let print =
    ExpToSegment.exp_to_segment(
      ~ctx=ExpToSegment.in_scope_everywhere,
      ~settings=ExpToSegment.Settings.editable(~inline=true),
    );
  let e = program_of(typed(text));
  let printed = print(e);
  first_broken(printed, piece_promises(~print, e, printed));
};

let sign_runs =
  QuickAndSlow.law(
    ~quick=8,
    ~count=100,
    "adjacent signs in a type keep their reading and second print",
    Written.sign_runs,
    program =>
    switch (broken_piece_promise(Written.text(program))) {
    | None => true
    | Some(promise) => QCheck.Test.fail_reportf("not so: %s", promise)
    }
  );

let nested_signs =
  Alcotest.test_case("three signs inside a type", `Quick, () =>
    Alcotest.(check(option(string)))(
      "the broken promise",
      None,
      broken_piece_promise("1 : (f !!! 1) -> Bool"),
    )
  );

let printed_programs =
  QuickAndSlow.law(
    ~quick=4,
    ~count=150,
    ~slow_cases=Written.arb,
    ~aims=Excused.aims,
    "a finished program keeps its words and its meaning when printed",
    Written.small,
    program =>
    keeps_promises(typed(Written.text(program)))
  );

/* A program of [Written] as it is while it is typed: up to one of its words, or
   without one of its closing brackets. */
let unfinished_text: QCheck.arbitrary(string) = {
  open QCheck.Gen;
  /* A label cut off within its quotes gets the closing one, which is a word
     more: it is left out. */
  let without_cut_label = words =>
    List.count(words, ~f=String.is_substring(~substring="`")) % 2 == 0
      ? words : List.drop_last_exn(words);
  let gen = {
    let* program = Written.gen;
    let words = String.split(Written.text(program), ~on=' ');
    let words = List.take(words, 30);
    let closers =
      List.filter_mapi(words, ~f=(i, w) =>
        List.mem([")", "]"], w, ~equal=String.equal) ? Some(i) : None
      );
    let cut =
      map(n => List.take(words, n), int_range(1, List.length(words)));
    let+ words =
      switch (closers) {
      | [] => cut
      | [_, ..._] =>
        let without_closer =
          map(
            i => List.filteri(words, ~f=(j, _) => i != j),
            oneof_list(closers),
          );
        oneof([cut, without_closer]);
      };
    String.concat(~sep=" ", without_cut_label(words));
  };
  QCheck.make(~print=Fn.id, gen);
};

/* What is typed so far can be a finished program too. */
let finished_beginnings = {
  let count = 220;
  let compared = QuickAndSlow.aim(~minimum=count / 4, "compared");
  QuickAndSlow.law(
    ~quick=3,
    ~count,
    ~aims=[compared, ...Excused.aims],
    "a finished beginning of a program keeps its words and its meaning when printed",
    unfinished_text,
    text => {
      let seg = typed(text);
      QCheck.assume(Segment.deep_tile_complete(seg));
      QuickAndSlow.reach(compared);
      keeps_promises(seg);
    },
  );
};
let unfinished_programs = {
  let count = 180;
  let compared = QuickAndSlow.aim(~minimum=count / 5, "compared");
  QuickAndSlow.law(
    ~fixed=true,
    ~quick=2,
    ~count,
    ~aims=[compared, ...Excused.aims] @ [Excused.two_lacking],
    "an unfinished program keeps its words and its meaning when printed",
    unfinished_text,
    text => {
      let seg = typed(text);
      QCheck.assume(!Segment.deep_tile_complete(seg));
      assume_one_lacking(Excused.two_lacking, seg);
      QuickAndSlow.reach(compared);
      /* As it is written only: where a delimiter is missing, parentheses can be
         all that says what is in them. The `u` of `type u + (u)` is a type, and
         that of `type u + u` is not. */
      keeps_promises(~regrouped=false, seg);
    },
  );
};

/* A type whose parentheses the term lacks gets them back where the text needs
   them. */
let needed_parentheses =
  List.map(
    ~f=
      text =>
        Alcotest.test_case(
          "parentheses that a type needs, " ++ text, `Quick, () =>
          Alcotest.(check(option(string)))(
            "the broken promise",
            None,
            broken_promise(~excusing=false, typed(text)),
          )
        ),
    [
      /* A name would bind where an expression stood. */
      "{ module (M) = 1 }",
      "module (M)(X) = 1 in M",
      "1 : { module (M) }",
      "1 : { module M : Int () }",
      "{ module (A : Int) = 1 }",
      /* A literal that would read as a term after the operator. */
      "1 : !: (^lit)",
      ": Bool === (\"s\")",
      "{ type T = A === (1) }",
      "x : A === (false)",
      /* A `;` would start another item. */
      "{ type t = (poly t -> a ; b) ; x }",
      "{ let x = 1 : (a -> poly t -> b ; c) ; x }",
      /* An operator that no type has would end it. */
      "{ type t = (:: a.b) ; x }",
      "{ type t = (a && (+ A(Int) + b)) ; x }",
      "{ type t = (a -> b |> rec u -> u) ; x }",
      "1 : { let x : (poly t -> a ; b) ; type u = a }",
      /* The `in` or the `>` would come before the operator. */
      "( type t = ( a : a ) ; x",
      "f @< ( rec t -> a > b )",
      "f @< ( a > b ) >",
    ],
  );

let items_on_lines =
  Alcotest.test_case(
    "items on lines of their own come back with a `;` and nothing else",
    `Quick,
    () =>
    List.iter(
      [
        "a\ny}",
        "{ a\ny }",
        "{ let a = 1\nlet b = 2 }",
        "{a;{b\nc}}",
        "{[c\na}",
        "{[c\na: ,:}",
        "1 : {let a : Int\nlet b : Int}",
      ],
      ~f=text =>
      Alcotest.(check(pair(option(string), option(pair(string, string)))))(
        text,
        (None, None),
        (lost_in_walk(typed(text)), UnfinishedPrints.broken(text)),
      )
    )
  );

let misplaced_separator =
  Alcotest.test_case(
    "A newline after an operator does not end an item",
    `Quick,
    () => {
      let semi =
        List.hd_exn(EditingPrelude.find_tiles(Tile.is_semi, typed(";")));
      let add_semi = term =>
        Test_ExpToSegment.exp_to_segment_roundtrip(term)
        |> Segment.map_deep(
             List.concat_map(~f=p =>
               switch (Piece.token_of(p)) {
               | Some("1") => [p, Piece.Tile(semi)]
               | Some(_)
               | None => [p]
               }
             ),
           );
      let seg = typed("{let x=1+\n2}");
      Alcotest.(check(option(string)))(
        "unchanged",
        None,
        lost_in_walk(seg),
      );
      Alcotest.(check(bool))(
        "reject the extra semicolon",
        true,
        Option.is_some(lost_in_walk(~print=add_semi, seg)),
      );
    },
  );

let labels_in_a_signature =
  Alcotest.test_case(
    "a labeled entry among a signature's comes back from its term", `Quick, () =>
    List.iter([":{s=ls[", ":{s=l x"], ~f=text =>
      Alcotest.(check(option(string)))(
        text,
        None,
        lost_in_walk(typed(text)),
      )
    )
  );

/* Programs whose prints broke a promise once. */
let kept_promises =
  List.map(
    ~f=
      text =>
        Alcotest.test_case("prints as itself, " ++ text, `Quick, () =>
          Alcotest.(check(option(string)))(
            "the broken promise",
            None,
            broken_promise(typed(text)),
          )
        ),
    [
      "1 : F (Int)",
      "1 : (+ A (Int))",
      "1 : [+A\n\n(Int)]",
      "x x.a -> x.a",
      "let ( x = ( x.a , b",
      "let x = 1 x , 2",
      "test typfun ( t -> module M = ? in 2.5 end",
      "typfun : ( ) ->",
      "typfun : (A) -> 1",
      /* Closing the first parenthesis can move the second out of a type.
         The binder still has its own arrow, at any depth. */
      "1 : ( A * ( + B( poly u -> () )",
      "1 : ( A * ( + B( rec u -> () )",
      "1 : ( A * ( + B( abs u -> () )",
      "{ type t = ( SInt * ( + A( poly u -> () )",
      "type : ( ) = in",
      "f @< rec (t -> poly t -> a >",
      /* A blank line can move a rule outside the enclosing form. */
      "if a case b | x",
      "test if a case b | x",
      "test if a case b\n| x",
      "test if a case b\n\n| x",
      "module M = if a case b | x",
      "module M = if a case b\n\n| x",
      "type T = + A((Int)",
      "{ type T = + A((Int)",
      "f @< Int ( + A( ( + A( ? ) + a )",
      /* A `+` would end the type. */
      ": u t(A+a)",
      ": u t(()+)",
      ": u poly -> (+ A + a) Int",
      "? ? : ? f @< Int",
      /* An abstract member ends at the next item. A nested expression
         inside the same braces still reads its own semicolons. */
      "1:{type T;let x:T}",
      "1:{type T;module N:S}",
      "1:{x,(y;let z}",
      "1:{x,(y;module N}",
      "1:{x,(y;type T}",
      /* Moving an item out of a signature can join its equals sign
         to it. Both pieces keep their ids, even after a missing one. */
      "use Int\n{ let x = 1",
      "use Int\n{ module N = {}",
      "use Int\n{ let x = 1; let y; let z =",
      "f @< T\n{ let (x) = (1); type t",
      /* A brace belonging to a term inside a type keeps its items. */
      "1 : ({ let x = 1; x } && x)",
      "f @< A && rec t -> { let x",
      "f @< A && rec t -> {x,y;let z",
      "f @< A && poly t -> { x,y",
      "type u = (a = poly u -> a.b, b = ( + A(?) + a ) && rec t -> { let x",
      "type t = ? { let x : a }",
      "{ let x = 1 y }",
      "{ let ( x = test 1 end x.a",
      "{ let x : (  ) ; type t = (  ) ; x }",
      /* Parentheses around a labeled type would turn the value
         after its equals sign from an expression into a type. */
      "{ type t = a = 1 + 2 }",
      "{ type t = a = b = 1 + 2 }",
      "1 : { type t = a = 1 + 2 }",
      "{ type == ** = () }",
      "1 : { type == == = () }",
      /* Parentheses after the B would apply the type. */
      "x : A B y : C f @< D >",
      ": (a = ) A ? : () f @< >",
      ": a b ? : () f + g",
      ": Bool x.`a b` : () f @< >",
      "x : A y.z : B f + g",
      "x : A 1 : B f @< C >",
      /* A hole belongs to an operator on either side of it. */
      "{ -> ? }",
      "{ ? -> ? }",
      "{ let x = (a -> ?) }",
      "{ let x = (-> ?); type T = Int }",
      "{ module M = (a => ?) }",
      "1 : { let x; -> ? }",
      "{ ?; ? }",
      /* A parenthesized name is a bad sum entry. */
      ":(+(a))",
      "type t = (A(Int)) + B in 1",
      "{ type t = + (A)(Int) }",
      /* The last = belongs to a piece read outside the type. */
      "{ type == && = () }",
      "{ type t = a = && = () }",
      "x:{ type t = = :: = () }",
      "{ type == = && = () }",
      /* The field now has parentheses of its own on the first print. */
      ":[a=debug in]",
      ":[a=,b=theorem = in]",
      /* The pieces of an item's hole group as those of any other. */
      "{ type t = 1 = ( Int a.b ) ; x }",
      "{ type u = a |> rec u -> a; let x = 1 }",
      "{ let x = 9 : w SInt; let y = x }",
      "1:{let x let y",
      "1:{let x module M",
      /* An expression operator need not end the type in parentheses. */
      "{type T = (Int && rec a -> Float)}",
      "{type T = (a @ a.b)}",
      "{type T = (a == [Int])}",
      "{type T = (a @ a @ ( ))}",
      "{type T = (a @ {let x:Int})}",
      /* A type after a colon is already at type sort. */
      "{type x ?:Bool",
      "{type x ?:A.B",
      "{type x ?:A -> B",
      "1:{let x:(? && rec t -> t)}",
      "1:{module N:(a @ a.b)}",
      "1:{type T=(a @ ( ))}",
      /* What completes it adds no word. */
      "1 : (a > (rec",
      /* No `;` between two items of one line */
      "{ type t = == t u ; x }",
      "{ type t = 1 u = Int ; x }",
      "{ type u = a |> rec u -> a }",
      "{ let x = 1 let y = 2 }",
      ": { type t = 1 b ; let x : Int let y : Int }",
      "1:{let a let b}",
      "1:{type T let x:T}",
      "1:{let x:Int type U=Bool}",
      "1:{let x:Int module M:{}}",
      "1:{type T let x:T module N:{}}",
      "1:{let a let b;let c let d}",
      /* The `in` that is missing leaves the braces an expression's, and `rec`
         takes them for a type. */
      "type t = Int ; rec {",
      "type t = Int ; poly x -> { a b",
      "type = ; rec x -> { a ; b",
      /* An expression in a type or a pattern, where parentheses around a part
         of it would hold a type or a pattern */
      ": (a = if 1 then 2 else use x in 3)",
      ": (1 < if 1 then 2 else 3)",
      "fun (if 1 then 2 else use x in 3) -> 1",
      /* A list read in a type has one type in it, no tuple. */
      ": ? [ a = , b = ] **",
      /* An exact print gives a tuple in a type no parentheses that were not
         typed. */
      ": rec  -> - [ a =  , b =  ]",
      ": debug  in ,",
      /* A call in a type, or a sum's entry, whose `)` is still to be typed */
      ": t(a, b",
      ": t(u(a)",
      ": (+ A)(b",
      "type t = + A(b, c",
      /* The operand that a `-` lacks in a type is a type. */
      ": rec t -> A(Int) -",
      ": rec t -> A(Int) - x",
      ": poly t -> A(Int) -",
      /* No parentheses round the entry of a label after a missing `=>` */
      "case x | 2 @ 1 = _",
      /* A type that takes in what follows its `;` */
      "{ let x = ( 1 ; type u = a ; y }",
      "{ let x = ( 1 ; type u = ( a ; b ) ; y }",
      "( { let x = ( 1 ; type u = ( () ) ; module M = ( 2 ) ; x }",
      /* An unclosed bracket ends at the line break after it. */
      "let (\n(a",
      "let f(\n(a",
      "let [\n(a",
      "1 : (\n(a",
      "type (\n(a",
    ],
  );

/* Faults that are left, each with its text. Such a test passes while a print
   of the program breaks a promise: once none does, take it out, and with it what
   the laws excuse or leave out for it. */
let known_to_fail =
  List.map(
    ~f=
      ((name, text)) =>
        Alcotest.test_case(
          "known to fail: " ++ name ++ ", " ++ text, `Quick, () =>
          Alcotest.(check(bool))(
            "a promise is broken",
            true,
            Option.is_some(broken_promise(~excusing=false, typed(text))),
          )
        ),
    [
      /* `1` leaves a hole and becomes a label's value. */
      (
        "added parentheses before a label's =",
        "x == y !: fun z -> z : A = 1",
      ),
      /* What has_no_type_in_type leaves out */
      ("no type in a type, a sign", "{ type t = (a && - b) ; x }"),
      ("no type in a type, items", "{ type t = a == b = (c ; d) ; x }"),
      (
        "no type in a type, a module's item",
        ": { let x = 1 ; module M = (c ; d) ; x }",
      ),
      (
        "no type in a type, an unfinished program",
        "use Float | ( + A( a = poly u -> a ) + a ) @ ( a = rec u -> Nat in 2 ( a =",
      ),
    ],
  );

/* The laws of UnfinishedPrints: the properties are there, the programs here. */
module Unfinished = {
  /* Leave projections out of arbitrary name positions. Draw them in
     expression bodies below (lacks_arrow). */
  let atoms = (sort: Sort.t): array(string) =>
    Array.filter(Written.atoms(sort), ~f=atom =>
      !(Sort.equal(sort, Exp) && String.is_prefix(atom, ~prefix="x."))
    );

  /* One of the forms of [Written] up to some delimiter and perhaps without one
     in the middle, with its operands: names and numbers, two of them with an
     operator, or, [depth] deep, such forms again.
     A module has names and numbers only. Neither it nor a `case` is drawn
     without one in the middle: IncompleteLayout has some, and known_changes
     what goes wrong there. */
  let rec form = (depth: int): QCheck.Gen.t(string) => {
    open QCheck.Gen;
    let* (delims, sorts) =
      oneof_array(Array.append(Written.closed(Exp), Written.prefix(Exp)));
    let starts = prefix => String.is_prefix(List.hd_exn(delims), ~prefix);
    let depth = starts("{") ? 0 : depth;
    let* last = int_bound(List.length(delims) - 1);
    let* missing =
      starts("{") || starts("case") || last < 2
        ? return(None)
        : oneof_weighted([
            (2, return(None)),
            (1, map(Option.some, int_range(1, last - 1))),
          ]);
    let closes = last > 0 && last >= List.length(sorts);
    let* ends = oneof_weighted([(3, return(closes)), (1, bool)]);
    let+ words =
      flatten_list(
        List.map(
          List.range(0, last + 1),
          ~f=i => {
            let delim =
              Option.exists(missing, ~f=Int.equal(i))
                ? [] : [List.nth_exn(delims, i)];
            /* after the last delimiter, an expression */
            let sort = Option.value(List.nth(sorts, i), ~default=Sort.Exp);
            i == last && ends
              ? return(delim) : map(x => delim @ [x], operand(sort, depth));
          },
        ),
      );
    String.concat(~sep=" ", List.concat(words));
  }
  and operand = (sort: Sort.t, depth: int): QCheck.Gen.t(string) => {
    open QCheck.Gen;
    let atom = oneof_array(atoms(sort));
    switch (sort) {
    | Exp when depth > 0 =>
      let infix = oneof_list([" + ", " * ", ", "]);
      oneof_weighted([
        (3, atom),
        (1, map3((l, op, r) => l ++ op ++ r, atom, infix, atom)),
        (2, form(depth - 1)),
      ]);
    /* patterns and types are names here */
    | _ => atom
    };
  };

  let line_break = QCheck.Gen.oneof_list(["\n", "\n\n"]);

  /* An unfinished form, and below it up to two more, or expressions. */
  let lacks_end = {
    open QCheck.Gen;
    let line = oneof_weighted([(3, form(1)), (1, operand(Exp, 1))]);
    let+ first = form(1)
    and+ below = list_size(int_bound(2), map2((++), line_break, line));
    first ++ String.concat(below);
  };

  /* Without an arrow, a form can still be the body. Draw it with its
     expression, including projections, on the same line as the pattern or
     below it. */
  let lacks_arrow = {
    open QCheck.Gen;
    let* pattern = oneof_array(Written.atoms(Pat));
    let* inside = oneof_array(Written.atoms(Exp));
    let* (opener, closer) =
      Written.closed(Exp)
      |> Array.filter_map(
           ~f=
             fun
             | ([first, last], [Sort.Exp]) => Some((first, last))
             | _ => None,
         )
      |> oneof_array;
    let* subject = oneof_array(Written.atoms(Exp));
    let* (start, finish) =
      oneof_list([
        ("fun", ""),
        ("case |", " end"),
        ("case " ++ subject ++ " |", " end"),
      ]);
    let+ gap = oneof_weighted([(3, return(" ")), (1, line_break)]);
    let body = String.concat(~sep=" ", [opener, inside, closer]);
    start ++ " " ++ pattern ++ gap ++ body ++ finish;
  };

  /* An operator below an unclosed list, which it takes for its operand. */
  let operator_below = {
    open QCheck.Gen;
    let atom = oneof_array(atoms(Exp));
    let+ inside = atom
    and+ operator = oneof_list(["+", "*", "=="])
    and+ operand = atom;
    String.concat(["[", inside, "\n\n", operator, " ", operand]);
  };

  /* A bracket that lacks its opening one, alone or below another unfinished
     form, and perhaps with an operator after it. Other forms cannot lack their
     start: an `else` alone is a word like any other. No `}` stands below a
     module, which it would close (known_changes has what goes wrong there). */
  let lacks_start = {
    open QCheck.Gen;
    let closer = brackets =>
      map3(
        (inside, bracket, after) => inside ++ bracket ++ after,
        oneof([return(""), operand(Exp, 0)]),
        oneof_list(brackets),
        oneof_weighted([(3, return("")), (1, return(" + 1"))]),
      );
    let any = closer([" )", " ]", " }"]);
    let two = {
      let* above = oneof([form(0), any]);
      let* n = line_break;
      let+ below = String.contains(above, '{') ? closer([" )", " ]"]) : any;
      above ++ n ++ below;
    };
    /* The opener can belong in a definition that follows another form. */
    let definition = {
      let* first = operand(Exp, 0);
      let* n = line_break;
      let* value = operand(Exp, 0);
      let+ body = closer([" )", " ]"]);
      "( " ++ first ++ " )" ++ n ++ "let t = " ++ value ++ " in\n" ++ body;
    };
    oneof_weighted([(1, any), (3, two), (1, definition)]);
  };

  let law = (name, ~quick, ~count, programs) => {
    let compared = QuickAndSlow.aim(~minimum=count / 4, "compared");
    let left_out = two_forms_lacking();
    QuickAndSlow.law(
      ~fixed=true,
      ~quick,
      ~count,
      ~aims=[compared, left_out],
      name,
      QCheck.make(~print=Fn.id, programs),
      typed => {
        let seg = UnfinishedPrints.pieces(typed);
        /* a cut may take nothing */
        QCheck.assume(!Segment.deep_tile_complete(seg));
        assume_one_lacking(left_out, seg);
        QuickAndSlow.reach(compared);
        switch (UnfinishedPrints.broken(typed)) {
        | None => true
        | Some((property, printed)) =>
          QCheck.Test.fail_reportf(
            "%s: %S printed as %S",
            property,
            typed,
            printed,
          )
        };
      },
    );
  };

  /* KNOWN TO CHANGE: programs whose print still breaks a property, and that
     print. The laws ask nothing of them, as two forms in each lack a delimiter.
     Once one is repaired its test fails: then it belongs in IncompleteLayout. */
  let known_changes = [
    (
      "a line that starts with `-` in an unclosed bracket of a type's definition",
      "{ type t = (\n- 1, 2",
      ("reads_back", "{ type t = (\n- 1, 2"),
    ),
    (
      "parentheses below the last operand of an unfinished definition",
      "{ let x = ( fun ? ->\n( 1\n\n2",
      ("reads_back", "{ let x = (fun ? -> ? (1 \n2"),
    ),
    (
      "a line that starts with `=` in an unclosed pattern",
      "let (\n= 1",
      ("reads_back", "let ( =1"),
    ),
    (
      "parentheses on the line after an operator, in a case",
      "case x | A => f ( 1\n-\n( 1 * A )",
      ("reads_back", "case x | A => f(1 - ? (1 * A)"),
    ),
    (
      "an operand on the line after an operator, in a list",
      "module M = [ 2\n- x\n\nx )",
      ("reads_back", "module M = [2 - x  x)"),
    ),
    (
      "a closer below an unclosed list, in a test",
      "test [\n\n)",
      ("reads_back", "test [\n\n)"),
    ),
    (
      "an `=` on the line between two closers",
      ")\n\n= )",
      ("reads_back", ")\n=?)"),
    ),
  ];

  let tests =
    law(
      "an unfinished program prints as itself",
      ~quick=4,
      ~count=400,
      lacks_end,
    )
    @ law(
        "so does a rule or function without its arrow",
        ~quick=4,
        ~count=80,
        lacks_arrow,
      )
    @ law(
        "so does one with an operator below it",
        ~quick=2,
        ~count=24,
        operator_below,
      )
    @ law(
        "so does one with a closing bracket that lacks its opening one",
        ~quick=4,
        ~count=400,
        lacks_start,
      )
    @ List.map(known_changes, ~f=((name, typed, broken)) =>
        Alcotest.test_case("known to change: " ++ name, `Quick, () =>
          Alcotest.(
            check(
              option(pair(string, string)),
              typed,
              Some(broken),
              UnfinishedPrints.broken(typed),
            )
          )
        )
      );
};

/* An operator no form has a place for is printed as the tile the reader makes
   of it, so what binds tighter is the same for both. */
let stray_operators =
  Alcotest.test_case(
    "a stray operator prints as the tile it was read as",
    `Quick,
    () => {
      let rec find = (op, seg: Segment.t): option(Tile.t) =>
        List.find_map(seg, ~f=(p: Piece.t) =>
          switch (p) {
          | Tile({ children: [], _ } as t)
              when String.equal(Tile.token(t, 0), op) =>
            Some(t)
          | Tile(t) => List.find_map(t.children, ~f=find(op))
          | Grout(_)
          | Secondary(_)
          | Projector(_) => None
          }
        );
      List.iter(
        ["+", "*", "**", "::", "@", "->", ">", "&&", "|>", "|", "==="], ~f=op =>
        List.iter(
          [("(a ", " b)"), ("fun (a ", " b) -> 1"), ("1 : (a ", " b)")],
          ~f=((before, after)) => {
            let text = before ++ op ++ after;
            let seg = Option.value_exn(Parser.to_segment(text, ~root=Exp));
            let printed = ReadBack.exp_to_segment(MakeTerm.go(seg).term);
            let nibs = seg =>
              Option.map(find(op, seg), ~f=t => Tile.mold(t).nibs);
            Alcotest.(check(bool))(
              text,
              true,
              Option.is_some(nibs(seg))
              && Option.equal(Poly.equal, nibs(seg), nibs(printed)),
            );
          },
        )
      );
    },
  );

let tests = [
  typed_regressions,
  replay_regressions,
  (
    "Round-Trip: Printed Programs",
    [stray_operators, ...needed_parentheses @ kept_promises]
    @ [
      items_on_lines,
      misplaced_separator,
      labels_in_a_signature,
      ...known_to_fail,
    ]
    @ Unfinished.tests
    @ [nested_signs, ...sign_runs]
    @ leading_plus
    @ printed_programs
    @ finished_beginnings
    @ unfinished_programs,
  ),
  (
    "Round-Trip: Fuzz",
    [
      QCheck_alcotest.to_alcotest(~speed_level=`Slow, fuzz_labels),
      ...fuzz_roundtrip,
    ],
  ),
];

/* Closed, terminating programs. Compose the body of a function called
   with different arguments, then vary its surroundings independently.
   Several subterms end at one token (the rightmost operand). */
let drawer_call_inputs =
  QCheck.Gen.(
    triple(int_bound(10), list_size(int_bound(2), int_bound(17)), bool)
  );

let call_twice = (~goal=?, n, ops) => {
  let body =
    List.fold(ops, ~init="x", ~f=(e, k) =>
      switch (k mod 6) {
      | 0 => "(" ++ e ++ ") * 2"
      | 1 => "let x = x + 1 in " ++ e
      | 2 => "if x == 0 then 3 else " ++ e
      | 3 => "(" ++ e ++ " : Int)"
      | 4 => "let h = fun y -> y + x in h(" ++ e ++ ")"
      | _ => e ++ " - " ++ Int.to_string(k)
      }
    );
  let inside =
    Option.value_map(goal, ~default="", ~f=g =>
      "theorem local = " ++ g ++ " in\n"
    );
  "let f = fun x -> "
  ++ inside
  ++ body
  ++ " + 1 in\n"
  ++ "f("
  ++ Int.to_string(n)
  ++ ") + f("
  ++ Int.to_string(n + 1)
  ++ ")";
};

let drawer_calls =
  QCheck.Gen.map(
    ((n, ops, proof)) => {
      let goal = proof ? Some(n mod 2 == 0 ? "1 == 1" : "x == x") : None;
      call_twice(~goal?, n, ops);
    },
    drawer_call_inputs,
  );

let drawer_programs =
  QCheck.make(
    ~print=Fn.id,
    QCheck.Gen.(
      map(
        ((calls, prefix, tail)) => {
          let body =
            switch (tail) {
            | 0 => "{ " ++ calls ++ "; let x = 2 }"
            | 1 => "module M = { let n = " ++ calls ++ " } in M.n"
            | 2 => "let n = " ++ calls ++ " in test n == n end; (n, n + 1)"
            | 3 => "let n = " ++ calls ++ " in\n[n, n + 1]"
            | 4 => "let n = " ++ calls ++ " in\nn < 2"
            | 5 => "let n = " ++ calls ++ " in\nif n < 2 then \"a\" else \"b\""
            | 6 => "let n = " ++ calls ++ " in\ntheorem a =\n n == n in n"
            | _ => calls
            };
          switch (prefix) {
          | 0 => "theorem one = 1 == 1 in\n" ++ body
          | 1 => "hide $e in\n" ++ body
          | 2 => "theorem a = true in theorem b = true in\n" ++ body
          | _ => body
          };
        },
        triple(drawer_calls, int_bound(5), int_bound(7)),
      )
    ),
  );

/* A proof before complete and unfinished items. Keep the blank lines, open
   delimiters and literal projectors when moving the caret into the proof. */
let proof_programs = {
  let outer = (items, tail) =>
    "module M = {\n" ++ items ++ "\n} in\n" ++ tail;
  let bodies = [|
    "let a = 1 in\nlet b = 2 in\na + b",
    "let a = (1,2) in\n#hello#\n\nlet b = ",
    "let a = ^^slider(42) in\n\nlet b = ^^fold(a) in\nb",
    "let x = [1, 2] in\nlet y = (x",
    "let f = fun x -> x in\nf(2) + 3 * 4",
    "let a = 1 in\n#hi#\n\nlet b = (a + 1) in\n",
    outer("  theorem one = 1 == 1 in 1;\n  let x = 2", "M.x"),
    "theorem ok = 1 == 1 in\nlet n = 1 in\nn",
    outer("  let a = 1;\n  #hi#\n\n  let b = 2 in b", "M.a"),
    outer("  let a = 1;\n  let b = ", "M.a"),
    outer("  let x = ^^slider(42);\n  let y = 2", "M.x"),
    outer("  let a = 1\n  let b = 2", "M.b"),
    outer(
      "  module N = {\n    let x = 1;\n    let y = 2\n  };\n  3",
      "M.N.x",
    ),
    outer("  let a = 1;\n\n  #a\nb#\n  let b = 2;", "M.a"),
    "case x\n| 1 => 2\n| y => ",
    "module M = {\n  let x = 1;\n  let y = (2",
  |];
  Array.map(bodies, ~f=body => "theorem two = 2 == 2 in\n" ++ body ++ "\n");
};

let proof_edits =
  edits_of(proof_programs)
  |> QCheck.set_print(((i, left, edits)) =>
       Printf.sprintf(
         "%s\n%d left, %s",
         proof_programs[i],
         left,
         show_actions(List.map(edits, ~f=wide_action_of)),
       )
     );

/* Choose no probes explicitly. A uniform 30-bit mask almost never
   leaves a whole program empty. The other masks still cover every subset
   of the first 30 sites in source order, independent of UUIDs. */
let drawer_cases =
  QCheck.(
    triple(
      drawer_programs,
      oneof_weighted(
        ~print=Print.int,
        [(1, always(0)), (4, int_bound(0x3fffffff))],
      ),
      int_bound(255),
    )
  );
let drawer_sites = (z: Zipper.t) => {
  let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let (info, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
  Segment.ids(Zipper.zip(z))
  |> List.stable_dedup(~compare=Id.compare)
  |> List.filter(~f=id => Option.is_some(Statics.Map.lookup_exp(id, info)));
};
let probes = (z, ids) => {
  let entry = Refractors.mk_entry(~model=ProbeProj.tail_model, Probe);
  Zipper.update_manuals(_ => List.map(ids, ~f=id => (id, entry)), z);
};
