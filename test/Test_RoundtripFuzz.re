open Haz3lcore;
open Language;

/* Editor-action fuzzer: random action sequences from Zipper.init sample
   the actual editor-reachable segment domain — the only generator that
   does. Typed and edit-derived states genuinely differ (rule tiles only
   form inside cases; deleted openers, standalone |/=> tokens, dangling
   boundary grout are edit-reachable only), so parser-canonical renders
   and whitespace perturbation (the P2 generators) under-sample the
   domain this suite exists to cover.

   Property, on the final state's visible segment: the canonical-
   completion roundtrip is the identity — completed segment is deeply
   complete, and print∘parse recovers the visible segment (text with
   grout hidden, plus the strict Segment.equiv_mod_grout quotient:
   tile ids, labels, molds, shards, secondary).

   A second property, on every state on the way there and over more kinds
   of edits (selecting, wrapping, cutting, pasting, undo): each id names
   one piece, and completion and term construction do not raise
   (docs/segments.md, "One form, one piece").

   Inapplicable actions are skipped: fuzzing explores the action space,
   not the success space. An action that raises is a failure. */

let settings = CoreSettings.on;

let apply = (z: Zipper.t, a: Action.t): Zipper.t => {
  let go = (a: Action.t, z: Zipper.t) => {
    let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
    let statics =
      CachedStatics.init_from_term(~settings, ~is_dynamic_term=true, term);
    Perform.go(
      ~settings,
      ~statics,
      ~syntax=CachedSyntax.init(z),
      a,
      {
        zipper: z,
        col_target: None,
      },
    );
  };
  switch (go(a, z, ~root=Sort.Exp)) {
  | Ok(z) => z
  | Error(_) => z
  };
};

/* What breaks "one form, one piece" in a program: pieces that share an id,
   and tiles whose shards are not in order or not distinct. */
let split_forms = (z: Zipper.t): list(string) => {
  let show = (p: Piece.t) =>
    switch (p) {
    | Tile(t) => String.concat(~sep=" ", Tile.effective_label(t))
    | Grout(_) => "grout"
    | Secondary(_) => "secondary"
    | Projector(_) => "projector"
    };
  let rec pieces = (seg: Segment.t): list(Piece.t) =>
    List.concat_map(seg, ~f=p =>
      switch (p) {
      | Tile(t) => [p, ...List.concat_map(t.children, ~f=pieces)]
      | Grout(_)
      | Secondary(_)
      | Projector(_) => [p]
      }
    );
  let all = pieces(Zipper.unselect_and_zip(~erase_buffer=true, z));
  let shared =
    List.map(all, ~f=p => (Piece.id(p), p))
    |> Id.Map.of_alist_multi
    |> Id.Map.data
    |> List.filter(~f=ps => List.length(ps) > 1)
    |> List.map(~f=ps => String.concat(~sep=" / ", List.map(ps, ~f=show)));
  let disordered =
    List.filter(all, ~f=p =>
      switch (p) {
      | Tile(t) => !List.is_sorted_strictly(t.shards, ~compare=Int.compare)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => false
      }
    )
    |> List.map(~f=show);
  shared @ disordered;
};

/* An edit as a user makes it: clipboard and undo belong to the editor
   around the zipper. */
type edit =
  | Act(Action.t)
  | Cut
  | PasteCut
  | Undo;

type editor = {
  z: Zipper.t,
  past: list(Zipper.t),
  clipboard: string,
};

let open_editor = (z: Zipper.t): editor => {
  Parser.segment_cache := None;
  {
    z,
    past: [],
    clipboard: "",
  };
};

/* Applies an edit and checks the new state; raises if it is broken. */
let edit = (ed: editor, e: edit): editor => {
  let act = (ed, a) => {
    let z = apply(ed.z, a);
    phys_equal(z, ed.z)
      ? ed
      : {
        ...ed,
        z,
        past: [ed.z, ...ed.past],
      };
  };
  let ed' =
    switch (e) {
    | Act(a) => act(ed, a)
    | PasteCut => act(ed, Paste(ed.clipboard))
    | Undo =>
      switch (ed.past) {
      | [] => ed
      | [z, ...past] => {
          ...ed,
          z,
          past,
        }
      }
    | Cut when Selection.is_empty(ed.z.selection) => ed
    | Cut =>
      let clipboard = Printer.selected_text(~holes="", ed.z);
      Parser.set_segment_cache(
        Some(Printer.copied_segment(ed.z)),
        clipboard,
      );
      act(
        {
          ...ed,
          clipboard,
        },
        Cut,
      );
    };
  switch (split_forms(ed'.z)) {
  | [] => ignore(MakeTerm.from_zip_for_sem(ed'.z, ~root=Exp))
  | broken =>
    failwith(
      "split forms ["
      ++ String.concat(~sep="; ", broken)
      ++ "] in "
      ++ Test_Editing.printer(ed'.z),
    )
  };
  ed';
};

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

let print_g =
  Printer.of_segment(~holes="", ~concave_holes="", ~refractors=[]);

let roundtrips = (seg: Segment.t): bool => {
  let result = CanonicalCompletion.complete_segment_deep(~sort=Sort.Exp, seg);
  let masks = CanonicalCompletion.masks_of_records(result.shard_records);
  let term = MakeTerm.go_impl(~masks, result.completed_seg).term;
  let seg2 = Test_ExpToSegment.exp_to_segment_roundtrip(term);
  let ok =
    Segment.deep_tile_complete(result.completed_seg)
    && String.equal(print_g(seg), print_g(seg2))
    && Segment.equiv_mod_grout(~mold_sorts=false, seg, seg2);
  if (!ok) {
    /* surface the state for shrinking/debugging */
    let show = s =>
      "\""
      ++ String.escaped(Printer.of_segment(~holes="?", ~refractors=[], s))
      ++ "\"";
    let why =
      (Segment.deep_tile_complete(result.completed_seg) ? "" : " INCOMPLETE")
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

let fuzz_roundtrip =
  QCheck.Test.make(
    ~name="editor-action fuzz: completion roundtrip on reachable states",
    ~count=40,
    QCheck.(list_size(Gen.int_range(10, 60), int_bound(1000000))),
    ns => {
      let z =
        List.fold_left(
          ~f=(z, n) => apply(z, action_of(n)),
          ~init=Zipper.init(),
          ns,
        );
      let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
      roundtrips(seg);
    },
  );

/* Forms with two, three and more delimiters, inside each other and after
   each other. */
let programs = [|
  "",
  "let x = 1 in x",
  "type t = Int in 1",
  "if a then b else c",
  "case x | 1 => 2 | _ => 3 end",
  "let f = fun x -> x + 1 in f(2)",
  "let y = let x = 1 in x in y",
  "let x = 1 in\nlet y = 2 in\nx + y",
  "if (a) then [b] else (case c | d => e end)",
|];

/* Complete forms, and parts that finish or cut the ones around them */
let clips = [|
  "let y = 2 in ",
  "type t = Int in ",
  "if a then b else c",
  "case x | 1 => 2 end",
  "fun x -> ",
  "let",
  " = ",
  "in",
  " then ",
  "else",
  "end",
  "| 1 => ",
  "->",
  "(",
  ")",
  "]",
  "x) + (y",
|];

let edits_of = (n: int): list(edit) => {
  let n = n land 0x3fffffff;
  let pick = arr => arr[n / 100 mod Array.length(arr)];
  let times = 1 + n / 10000 mod 7;
  let d: Util.Direction.t = n / 100000 mod 2 == 0 ? Left : Right;
  let chunk: Action.chunkiness =
    switch (n / 200000 mod 4) {
    | 0 => ByToken
    | 1 => BySmart
    | _ => ByChar
    };
  let repeat = a => List.init(times, ~f=_ => Act(a));
  let select = repeat(Select(Resize(Local(d, chunk))));
  switch (n mod 20) {
  | 0
  | 1
  | 2 => [Act(action_of(n / 20))]
  | 3
  | 4
  | 5 => repeat(Move(Local(d, chunk)))
  | 6 => [Act(Move(n / 100 mod 2 == 0 ? Start : End))]
  | 7
  | 8 => [Act(Destruct(Local(d, chunk)))]
  | 9
  | 10
  | 11 => [Act(Paste(pick(clips)))]
  | 12 =>
    List.map(Token.to_list(pick(clips)), ~f=c => Act(Action.Insert(c)))
  | 13
  | 14 => select @ [Act(Insert(pick([|"(", "[", "{"|])))]
  | 15 => select @ [Act(Insert(pick(chars)))]
  | 16 => select @ [Cut]
  | 17 => [PasteCut]
  | 18 => select
  | _ => [Undo]
  };
};

let fuzz_split_forms =
  QCheck.Test.make(
    ~name="editor-action fuzz: one form, one piece on reachable states",
    ~count=300,
    QCheck.(
      pair(
        int_bound(Array.length(programs) - 1),
        list_size(Gen.int_range(3, 12), int_bound(0x3fffffff)),
      )
    ),
    ((program, ns)) => {
      let z =
        Option.value_exn(Parser.to_zipper(~root=Exp, programs[program]));
      ignore(
        List.fold_left(
          List.concat_map(ns, ~f=edits_of),
          ~init=open_editor(z),
          ~f=edit,
        ): editor,
      );
      true;
    },
  );

/* Repro helper: rebuild an edit-derived state from typed text (for
   promoting shrunk fuzz counterexamples to targeted tests). For
   counterexamples that need moves/destructs, fold action_of over the
   shrunk int list instead. */
let type_string = (s: string): Zipper.t =>
  s
  |> String.to_list
  |> List.map(~f=c => Action.Insert(String.make(1, c)))
  |> List.fold_left(~f=apply, ~init=Zipper.init());

/* The property runs un-gated; suite runs are seeded (run_node.sh
   defaults QCHECK_SEED) so only explicit seed sweeps hunt new
   counterexamples. A failure is a FINDING — shrink it (the reported
   int list decodes via action_of), fix or file it, promote the shrunk
   case to a regression below. KNOWN OPEN FAMILIES (sweeps of 2026-12-22; all
   in types, by the keys typed, where <- moves the caret). A hole keeps its
   operands and at most one operator, so its other pieces are not printed
   back. The printer changes from #2894 to #2900 cure all of them:
   - `:1()` loses `()`, and `:x`, newline, `x(*` loses `(`.
   - `:(x|x+` loses `|`: two operators in a row, or one after a type.
   - `:[+x(` gains a `(`: the parens after the first name of a sum.
   - `:]` <- `[>` prints the same text with a different structure.
   - `if"" t` gains a hole: a form finished from the start of its keyword. */

/* Edit-derived regression cases (typed via the action harness, so they
   exercise editor molding/glomming, not parser-canonical states). These
   run unconditionally, unlike the gated property. */
let typed_case = (name, str) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let seg =
        Zipper.unselect_and_zip(~erase_buffer=true, type_string(str));
      Alcotest.(check(bool))(name, true, roundtrips(seg));
    },
  );

let typed_regressions = (
  "Round-Trip: Edit-Derived",
  [
    typed_case("adjacent op run after ascription", "?: ?+=>+f"),
    typed_case("adjacent op run infix", "1 +=>+ 2"),
    typed_case("adjacent op run stars", "1 ***** 2"),
    typed_case("stranded prefix minus on typ side", ": -"),
    typed_case("keyword prefix in op position", "?]l"),
    typed_case("singleton labeled list element", "=]"),
    typed_case("unit in list", "[()"),
    typed_case("cross-sort list closer at typ", "?:?]"),
    typed_case("typ-side postfix parens", "?:1("),
    typed_case("line-initial prefix minus", "(\n\n-?"),
    typed_case("typ-side incomplete paren", "?:?("),
    typed_case("orphan closer under incomplete parens", "(?\n(]"),
    typed_case("prefix witness: i completes to in", "let x = 1 i 2"),
    typed_case("prefix witness: e completes to else", "if true then 1 e 2"),
    typed_case("keyword as a label", "x.in"),
    typed_case("keyword as a label in a tuple type", "1 : (in=Int, x=Int)"),
    typed_case("space before a constructor's argument", "1 : [+A (Int)]"),
    typed_case("lines before a constructor's argument", "1 : [+A\n\n(Int)]"),
    typed_case("two leading pluses in a sum", "1 : [+ +A]"),
    typed_case("two leading pluses before a longer sum", "1 : [+ +A + B]"),
    /* Operators that only types have, stranded in an expression */
    typed_case("arrow between types stranded in an expression", ":]x->x+"),
    typed_case("leading plus stranded in an expression", "):\n>+)"),
    /* An expression where a type or pattern belongs is kept whole inside a
       hole; the spaces around it must be recorded once, not on both (#3354) */
    typed_case("projected string at typ", "1 : ^^text(\"a\")"),
    typed_case("projected number at typ, spaced", "1 : [ ^^fold(2) ]"),
    typed_case("projected sum at pat", "fun ^^fold(1 + 2) -> 3"),
    typed_case("if at typ", "1 : if a then b else c"),
    typed_case("case at typ", "1 : case x | y => z end"),
    typed_case("if at pat", "fun if a then b else c -> 1"),
    typed_case("if as a type's name", "type if a then b else c = Int in 1"),
    typed_case("case as a type's name", "typfun case x | y => z end -> 1"),
    typed_case(
      "if as a rec type's name",
      "1 : rec if a then b else c -> Int",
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
      let z = List.fold_left(~f=apply, ~init=Zipper.init(), actions);
      let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
      Alcotest.(check(bool))(name, true, roundtrips(seg));
    },
  );

/* The same, from the int list the fuzzer reports. */
let replay_case = (name, ns) =>
  actions_case(name, List.map(~f=action_of, ns));

let replay_regressions = (
  "Round-Trip: Edit-Derived Replays",
  [
    replay_case("glom () over stray grout", [637940, 260237, 440440, 0]),
    replay_case("nested orphan closers", [637940, 260237, 440490, 242670]),
    replay_case(
      "parens-vs-ap mold drift",
      [661140, 29276, 402716, 596180, 0],
    ),
    replay_case(
      "orphan ] between : and *",
      [65520, 12340, 726577, 750450, 84640],
    ),
    replay_case(
      "crossed synthesized delimiters",
      [991440, 65530, 6, 750450, 84640],
    ),
    replay_case(
      "complete non-ctor post-parens at typ",
      [850550, 320, 390390],
    ),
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
    /* A keyword typed on into a name while its form's other shards are still
       there: completion puts the keyword back in front of the name, and the
       closing delimiter must land after the shards that were typed. */
    actions_case(
      "let becomes lets",
      List.map(
        ~f=c => Action.Insert(String.make(1, c)),
        String.to_list("let x = 1"),
      )
      @ List.init(6, ~f=_ => Action.Move(Local(Left, ByChar)))
      @ [Insert("s")],
    ),
  ],
);

/* === One form, one piece ===
   Edits that cut a form or offer it a shard again. Most of them used to
   split the form, or to give it a shard twice or out of order. The program
   is typed, not parsed; "¦" in the expected text is the caret, and "§" the
   other end of the selection. */
let split_form_case = (name, ~program, ~edits, ~expected) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let typed = List.map(Token.to_list(program), ~f=c => Act(Insert(c)));
      let ed =
        List.fold_left(
          typed @ edits,
          ~init=open_editor(Zipper.init()),
          ~f=edit,
        );
      Alcotest.(check(string))(name, expected, Test_Editing.printer(ed.z));
    },
  );

let split_form_regressions = {
  let start = Act(Move(Start));
  let insert = c => Act(Insert(c));
  let paste = s => Act(Paste(s));
  let backspace = Act(Destruct(Local(Left, ByChar)));
  let left = n => List.init(n, ~f=_ => Act(Move(Local(Left, ByChar))));
  let right = n => List.init(n, ~f=_ => Act(Move(Local(Right, ByChar))));
  let select = (d, n) =>
    List.init(n, ~f=_ => Act(Select(Resize(Local(d, ByChar)))));
  (
    "One Form, One Piece: Regressions",
    [
      split_form_case(
        "bracket over the first letter of a form",
        ~program="type t = Int in 1",
        ~edits=[start, ...select(Right, 1)] @ [insert("[")],
        ~expected="[§t¦]~ype~ t = Int in 1",
      ),
      split_form_case(
        "bracket over the = alone",
        ~program="let x = 1 in x",
        ~edits=[start, ...right(6)] @ select(Right, 1) @ [insert("[")],
        ~expected="let x~ [?§=?¦]~ 1 in x",
      ),
      split_form_case(
        "brace over part of a form, after the selection shrank",
        ~program="type t = Int in 1",
        ~edits=
          left(5) @ select(Left, 6) @ select(Right, 1) @ [insert("{")],
        ~expected="type t~ {?§= Int¦} in 1",
      ),
      split_form_case(
        "backspace after pasting a let into another let",
        ~program="let x = 1 in x",
        ~edits=
          [start, ...right(4)]
          @ [paste("let y = 2 in ")]
          @ right(8)
          @ [backspace],
        ~expected="let let~y = 2in x = 1 i¦ x",
      ),
      split_form_case(
        "digit before an unfinished let",
        ~program="let x =",
        ~edits=[start, insert("7")],
        ~expected="7¦~let x =?",
      ),
      split_form_case(
        "let pasted before the name of an unfinished let",
        ~program="let c = 3 ",
        ~edits=[start, ...right(4)] @ [paste("let z = 1 in ")],
        ~expected="let let~z = 1in ¦c = 3 ",
      ),
      split_form_case(
        "let pasted before the name of an unfinished type",
        ~program="type S = Int",
        ~edits=[start, ...right(5)] @ [paste("let z = 1 in ")],
        ~expected="type let~z = 1in ¦S = Int",
      ),
      split_form_case(
        "a second then",
        ~program=" then",
        ~edits=
          [start]
          @ List.map(Token.to_list("if then"), ~f=insert)
          @ [Act(Move(End)), backspace]
          @ left(4)
          @ [backspace],
        ~expected="if then¦then",
      ),
      split_form_case(
        "edit after undoing a deletion",
        ~program="x+",
        ~edits=[backspace, Undo, insert("]")],
        ~expected="x+?]¦",
      ),
      split_form_case(
        "paste without text over the end of a form",
        ~program="type t = Int in ",
        ~edits=select(Left, 3) @ [paste("")],
        ~expected="type t = Int ¦in §?",
      ),
      /* The second paren takes the `)` of the first, and the `e` behind it
         turns from an operand into an operator: the hole beside it must
         change its shape too, or nothing can be parsed any more. */
      split_form_case(
        "paren over a closing paren and the start of a keyword",
        ~program="xe y",
        ~edits=
          [start, ...select(Right, 1)]
          @ [insert("(")]
          @ select(Right, 5)
          @ [insert("(")],
        ~expected="((§x¦)e ?)~y",
      ),
      /* The new `(` takes the last `)`, so it ends up beside the selection,
         which is its operand: no hole belongs there. */
      split_form_case(
        "paren over the end of a let and two open parens",
        ~program="let x = 1 in f((?)",
        ~edits=left(2) @ select(Left, 8) @ [insert("(")],
        ~expected="let x = (§1 in f((?)~?)¦",
      ),
    ],
  );
};

let tests = [
  split_form_regressions,
  typed_regressions,
  replay_regressions,
  (
    "Round-Trip: Fuzz",
    [
      QCheck_alcotest.to_alcotest(~speed_level=`Quick, fuzz_split_forms),
      QCheck_alcotest.to_alcotest(~speed_level=`Slow, fuzz_roundtrip),
    ],
  ),
];
