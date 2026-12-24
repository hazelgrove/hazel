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
   one piece, completion and term construction do not raise, and an edit that
   makes a finished text leaves none of its forms unfinished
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

/* What breaks "one form, one piece" in a segment: pieces that share an id,
   and tiles whose shards are not in order or not distinct. */
let split_forms_of_segment = (seg: Segment.t): list(string) => {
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
  let all = pieces(seg);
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

let split_forms = (z: Zipper.t): list(string) =>
  split_forms_of_segment(Zipper.unselect_and_zip(~erase_buffer=true, z));

/* The tokens of a program from left to right, each with what it is: one by
   itself, or a delimiter of a form that has all of them, or of one that has
   not. */
type token_role =
  | Alone
  | Finished(FormLabel.t)
  | Unfinished(FormLabel.t);
let rec token_roles = (seg: Segment.t): list((Token.t, token_role)) =>
  List.concat_map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      let role =
        !Tile.is_complete(t)
          ? Unfinished(Tile.label(t))
          : Tile.arity(t) > 1 ? Finished(Tile.label(t)) : Alone;
      Util.Aba.mk(Tile.effective_label(t), t.children)
      |> Util.Aba.join(token => [(token, role)], token_roles)
      |> List.concat;
    | Grout(_)
    | Secondary(_)
    | Projector(_) => []
    }
  );

/* The delimiters that a program leaves unfinished though the same text, read
   anew, finishes the form of every delimiter: brackets that are balanced but
   not paired. There is nothing to compare where reading makes another token or
   form of one (a `let` in a module has no `in`), or a token by itself, such as
   the `in` whose `let` lost a letter. */
let left_unfinished = (z: Zipper.t): list(string) => {
  let edited = token_roles(Zipper.unselect_and_zip(~erase_buffer=true, z));
  let unfinished =
    List.filter_map(edited, ~f=((token, role)) =>
      switch (role) {
      | Unfinished(_) => Some(token)
      | Alone
      | Finished(_) => None
      }
    );
  let is_finished_by_reading = (((token, edited), (token', read))) =>
    String.equal(token, token')
    && (
      switch (edited, read) {
      | (Alone, Alone | Finished(_)) => true
      | (Unfinished(label) | Finished(label), Finished(label')) =>
        List.equal(String.equal, label, label')
      | (Unfinished(_) | Finished(_), Alone)
      | (_, Unfinished(_)) => false
      }
    );
  if (List.is_empty(unfinished)) {
    [];
  } else {
    let read =
      Parser.to_segment(Printer.of_zipper(~holes="", z), ~root=Exp)
      |> Option.value_map(~default=[], ~f=token_roles);
    switch (List.zip(edited, read)) {
    | Ok(pairs) when List.for_all(pairs, ~f=is_finished_by_reading) => unfinished
    | Ok(_)
    | Unequal_lengths => []
    };
  };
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
  let check = (what, broken) =>
    if (!List.is_empty(broken)) {
      failwith(
        what
        ++ " ["
        ++ String.concat(~sep="; ", broken)
        ++ "] in "
        ++ Test_Editing.printer(ed'.z),
      );
    };
  check("split forms", split_forms(ed'.z));
  /* Forms are joined where the caret is, when it is between tokens and
     nothing is selected (Settle.around_caret, Reassociate.go_with). So an edit
     that leaves it otherwise can leave some unfinished, and a later one
     elsewhere is not to blame for them. */
  let joins_forms =
    Zipper.equal_caret(ed'.z.caret, Outer)
    && Selection.is_empty(ed'.z.selection)
    && (
      switch (e) {
      | Act(a) => Action.is_edit(a)
      | Cut
      | PasteCut => true
      | Undo => false
      }
    );
  let unfinished = joins_forms ? left_unfinished(ed'.z) : [];
  if (List.is_empty(unfinished) || List.is_empty(left_unfinished(ed.z))) {
    check("forms left unfinished", unfinished);
  };
  ignore(MakeTerm.from_zip_for_sem(ed'.z, ~root=Exp));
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

/* The text without the spaces that holes owe (Grout.spaces). Those are what the
   user typed where a hole stands now, for the editor to give back when the hole
   goes: no part of the program, so a term has none, nor its print. */
let print_g = (seg: Segment.t): string => {
  let owes_none = (p: Piece.t) =>
    switch (p) {
    | Grout(g) =>
      Piece.Grout({
        ...g,
        spaces: 0,
      })
    | Tile(_)
    | Secondary(_)
    | Projector(_) => p
    };
  Segment.map_deep(List.map(~f=owes_none), seg)
  |> Printer.of_segment(~holes="", ~concave_holes="", ~refractors=[]);
};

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

/* Edits around labels, from programs that have some: what comes before and
   after a label is typed and deleted, and parts are selected and wrapped. */
let label_programs = [|
  "(a=1, b=2)",
  "e.a",
  "f(a=x).b",
  "a=1",
  "let t : T.a = ? in t",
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
let fuzz_labels =
  QCheck.Test.make(
    ~name="editor-action fuzz: a tile molded as a label is read as one",
    ~count=800,
    /* the program, how many tokens from its end the caret starts, and edits */
    QCheck.(
      triple(
        int_bound(Array.length(label_programs) - 1),
        int_bound(24),
        list_size(Gen.int_range(1, 8), int_bound(1000000)),
      )
    ),
    ((start, left, ns)) => {
      let actions =
        List.init(left, ~f=_ => Action.Move(Local(Left, ByToken)))
        @ List.concat_map(ns, ~f=label_edit);
      let z =
        Option.value_exn(Parser.to_zipper(~root=Exp, label_programs[start]));
      let final = List.fold_left(~f=apply, ~init=z, actions);
      /* After an unmatched closing delimiter the zipper takes a parent's sort
         from what is before it, and a program molded as a whole does not:
         `1 : ?)(e.b)` is a call there. */
      let has_unmatched_closer =
        EditingPrelude.find_tiles(
          t => !List.mem(t.shards, 0, ~equal=Int.equal),
          Zipper.zip(final),
        )
        |> (closers => !List.is_empty(closers));
      switch (
        has_unmatched_closer ? [] : EditingPrelude.misread_label_tiles(final)
      ) {
      | [] => true
      | tiles =>
        QCheck.Test.fail_reportf(
          "%s, after %s: `%s` has %s",
          label_programs[start],
          String.concat(~sep=", ", List.map(actions, ~f=Action.show)),
          EditingPrelude.print_seg(Zipper.zip(final)),
          String.concat(~sep="; ", tiles),
        )
      };
    },
  );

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
   in types, by the keys typed). A hole keeps its
   operands and at most one operator, so its other pieces are not printed
   back. The printer changes from #2894 to #2900 cure all of them:
   - `:1()` loses `()`, and `:x`, newline, `x(*` loses `(`.
   - `:(x|x+` loses `|`: two operators in a row, or one after a type.
   - `:[+x(` gains a `(`: the parens after the first name of a sum. */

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
    typed_case("a hole that owes a space", "1 x"),
    typed_case("adjacent op run infix", "1 +=>+ 2"),
    typed_case("adjacent op run stars", "1 ***** 2"),
    typed_case("stranded prefix minus on typ side", ": -"),
    typed_case("keyword prefix in op position", "?]l"),
    typed_case("singleton labeled list element", "=]"),
    typed_case("infix op left of a lone =", "?+?=?"),
    typed_case("orphan closer left of a lone =", "?]=?"),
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
    typed_case("minus before a pattern", "fun - x -> 1"),
    typed_case("minus between patterns", "fun x - y -> 1"),
    typed_case("minus before a type", "1 : - Int"),
    typed_case("minus between types", "1 : (Int - Int)"),
    typed_case("minus before a type's name", "type - t = Int in 1"),
    typed_case("arrow between types' names", "type a -> b = Int in 1"),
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

/* Typing `inserted` in the middle, between `before` and `after`, holds the
   same segment as reading the text it makes. What follows a delimiter the
   insertion completes is remolded, also outside the tile the caret is in. */
let typed_between_case = (before, inserted, after) => {
  let text = before ++ inserted ++ after;
  Alcotest.test_case(
    "typed out of order: " ++ text,
    `Quick,
    () => {
      let z =
        List.range(0, String.length(after))
        |> List.fold_left(
             ~f=(z, _) => apply(z, Move(Local(Left, ByChar))),
             ~init=type_string(before ++ after),
           );
      let z =
        String.to_list(inserted)
        |> List.map(~f=c => Action.Insert(String.make(1, c)))
        |> List.fold_left(~f=apply, ~init=z);
      let typed = Zipper.unselect_and_zip(~erase_buffer=true, z);
      let read = Option.value_exn(Parser.to_segment(text, ~root=Exp));
      Alcotest.(check(string))("text", text, print_g(typed));
      Alcotest.(check(EditingPrelude.segment))("segment", read, typed);
    },
  );
};

/* Typing `inserted` before the last character of `before`. An operator typed
   into a type's or pattern's brackets, which has no form there, used to keep a
   mold of its own; read from left to right it is an expression's. */
let typing_order_case = (before, inserted) =>
  typed_between_case(
    String.drop_suffix(before, 1),
    inserted,
    String.suffix(before, 1),
  );

/* Deleting any one character of `text` and typing it again, with the caret
   still there, holds the same segment as before. The caret is inside a token
   when the character is, as at the `n` of `end`. */
let retyped_case = text =>
  Alcotest.test_case(
    "each character retyped: " ++ text,
    `Quick,
    () => {
      let typed = type_string(text);
      let segment = Zipper.unselect_and_zip(~erase_buffer=true);
      let read = segment(typed);
      let _: Zipper.t =
        List.fold_right(
          String.to_list(text),
          ~init=typed,
          ~f=(c, z) => {
            let retyped =
              z
              |> apply(_, Destruct(Local(Left, ByChar)))
              |> apply(_, Insert(String.make(1, c)));
            Alcotest.(check(string))(
              "text",
              text,
              print_g(segment(retyped)),
            );
            Alcotest.(check(EditingPrelude.segment))(
              "segment",
              read,
              segment(retyped),
            );
            apply(z, Move(Local(Left, ByChar)));
          },
        );
      ();
    },
  );

/* Deleting the parens makes both `in`s delimiters at once, with a hole between
   them, and what follows is typed without raising. */
let hole_between_delimiters =
  Alcotest.test_case(
    "a hole between two operands that become delimiters",
    `Quick,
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
        type_string("of_alfa_exp  (1 in in 2) end")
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

/* Deleting the first of two like letters at the start of a keyword makes the
   form again, beside the caret. */
let letter_deleted_case = (before, extra, after) => {
  let text = before ++ after;
  Alcotest.test_case(
    "a letter deleted: " ++ before ++ extra ++ after,
    `Quick,
    () => {
      let z =
        List.range(0, String.length(after))
        |> List.fold_left(
             ~f=(z, _) => apply(z, Move(Local(Left, ByChar))),
             ~init=type_string(before ++ extra ++ after),
           )
        |> apply(_, Destruct(Local(Left, ByChar)));
      let edited = Zipper.unselect_and_zip(~erase_buffer=true, z);
      let read = Option.value_exn(Parser.to_segment(text, ~root=Exp));
      Alcotest.(check(string))("text", text, print_g(edited));
      Alcotest.(check(EditingPrelude.segment))("segment", read, edited);
    },
  );
};

/* Once raised in Tile.reassemble: pieces of two forms had one id. */
let deleted_in_an_unfinished_form =
  Alcotest.test_case(
    "a letter deleted in an unfinished form that holds another",
    `Quick,
    () => {
      let text = "hint of_alfa_pat x end test a end";
      let z =
        List.range(0, String.length(text) - 9)
        |> List.fold_left(
             ~f=(z, _) => apply(z, Move(Local(Left, ByChar))),
             ~init=type_string(text),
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

let retyped_regressions = (
  "Round-Trip: Characters Retyped",
  [
    letter_deleted_case("1 + ", "l", "let x = f(1) in x"),
    deleted_in_an_unfinished_form,
  ]
  @ List.map(
      ~f=retyped_case,
      [
        "let m = {let a = 1; case a | b => c end; let d = 2} in m",
        "let m = {let f = if a then b else c; type t = Int} in m",
        "let m = {let f = fun x -> x; test f end; let d = 2} in m",
        "let m = {let u = typfun t -> fix f -> a; type u = Int} in m",
        "let m = {module M = {let x = 1}; let f = (a; let x = 1 in x)} in m",
        "let m : {let (a, c) : t; type t = Int -> t} = c in m",
        "let f = fun x -> case x | (a, b) => {let y = a; b} | c => d end in f",
        "type t = + A(Int) + B in let (a, b) : (t, t) = c in [a, b]",
        "of_alfa_exp let x = 1 in x end",
        "of_alfa_exp if a then b else c end",
        "of_alfa_typ a end",
        "of_alfa_pat x end",
      ],
    ),
);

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
    /* From fuzz seeds 123 and 208 */
    replay_case(
      "> typed into a type's brackets",
      [655090, 12720, 557837, 107540, 115310],
    ),
    replay_case(
      "* typed into a type's brackets",
      [128430, 607117, 4040, 0, 0, 0, 14450, 1320],
    ),
    typing_order_case("1 : [a]", " > b"),
    typing_order_case("1 : (a)", " : b"),
    typing_order_case("fun (a)", " + b"),
    typed_between_case("", "typfun (a > b) ", "-> 1"),
    /* Only modules have these two sorts: a binder and a signature. */
    typed_between_case("", "module M > ", "N = 1 in 2"),
    typed_between_case("", "1 : { x >", " y }"),
    typed_between_case("{ ", "let ", "x = 1; x }"),
    typed_between_case("1 : { ", "type ", "T = Int; type U = Int }"),
    typed_between_case("case 1 ", "| ", "x => f(x) end"),
    typed_between_case("", "let ", "x = f(1) in x"),
    typed_between_case("(1 : a", ")", " -> (b)"),
    typed_between_case("case (1 : a", ")", " -> (b) end"),
    /* The run of a derivation's type goes on past an unknown token. */
    typed_between_case("", "of_alfa_exp", " x : ^w^ -> b end"),
    /* A form typed where another's delimiter is still missing. */
    typed_between_case("fun x ", "-> ", "if x > 1 then x - 1 else 2"),
    typed_between_case("typfun a ", "-> ", "fun x : a -> x"),
    typed_between_case("let x ", "= 5 in ", "let y = - 2 in y"),
    typed_between_case("type T ", "= Int in ", "let y : T = 2 in y"),
    /* The insertion itself completes the tile around the caret. */
    typed_between_case("let x : ", "[", "Int, a] = 1 in x"),
    typed_between_case("case 1 | x => ", "f(", "x) end"),
    typed_between_case("f @< Int >", " (", "1)"),
    typed_between_case("of_alfa_typ ", "rec ", "a -> a + 1 end"),
    /* A form typed where a derivation's `end` is still missing. */
    typed_between_case("of_alfa_typ a ", "end ", "; let y = - 2 in y"),
    typed_between_case("of_alfa_exp a ", "end ", "; type t = Int in 1"),
    hole_between_delimiters,
    hole_turned,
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
        ~expected="[§t¦]~ype t? = Int in 1",
      ),
      split_form_case(
        "bracket over the = alone",
        ~program="let x = 1 in x",
        ~edits=[start, ...right(6)] @ select(Right, 1) @ [insert("[")],
        ~expected="let x~ [?¦=?]~ 1 in x",
      ),
      split_form_case(
        "brace over part of a form, after the selection shrank",
        ~program="type t = Int in 1",
        ~edits=
          left(5) @ select(Left, 6) @ select(Right, 1) @ [insert("{")],
        ~expected="type t~ {?§= Int¦} in 1",
      ),
      /* Without the selection, the `(` and `)` left meet around the caret. */
      split_form_case(
        "brace over the end of a let, across a paren",
        ~program="let x = 1() in x)",
        ~edits=left(6) @ select(Right, 6) @ [insert("{")],
        ~expected="let x = 1()~{?§ in x)¦}",
      ),
      /* The `(` has the first `)` once the second one is selected. */
      split_form_case(
        "paren over a closing paren that another replaces",
        ~program="()",
        ~edits=
          left(1) @ [paste(")"), ...select(Right, 1)] @ [insert("(")],
        ~expected="(?)(?§)¦)",
      ),
      split_form_case(
        "backspace after pasting a let into another let",
        ~program="let x = 1 in x",
        ~edits=
          [start, ...right(4)]
          @ [paste("let y = 2 in ")]
          @ right(8)
          @ [backspace],
        ~expected="let let y = 2 in x = 1 i¦ x",
      ),
      split_form_case(
        "an inner bracket deleted and typed before the outer one",
        ~program="((1))",
        ~edits=
          [start, ...right(1)]
          @ [Act(Destruct(Local(Right, ByChar))), start, insert("(")],
        ~expected="(¦(1))",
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
        ~expected="let let z = 1 in ¦c = 3 ",
      ),
      split_form_case(
        "let pasted before the name of an unfinished type",
        ~program="type S = Int",
        ~edits=[start, ...right(5)] @ [paste("let z = 1 in ")],
        ~expected="type let z = 1 in ¦S = Int",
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
      Alcotest.test_case(
        "completion after undoing a deletion does not reuse the deleted piece's id",
        `Quick,
        () => {
          let z0 = type_string("let a = x+");
          ignore(apply(z0, Destruct(Local(Left, ByChar))): Zipper.t);
          /* Undo restores z0 without running Perform.go; completion must not
             mint the missing body grout with the cached id of `+`. */
          let completed =
            CanonicalCompletion.complete_segment_deep(
              ~sort=Sort.Exp,
              Zipper.unselect_and_zip(~erase_buffer=true, z0),
            ).
              completed_seg;
          Alcotest.(check(list(string)))(
            "no duplicate ids in completed segment",
            [],
            split_forms_of_segment(completed),
          );
        },
      ),
      split_form_case(
        "empty paste over a selection with loose brackets",
        ~program="(a=1, b=[2, 3])",
        ~edits=
          select(Left, 2)
          @ [insert("(")]
          @ select(Left, 2)
          @ [insert("]")]
          @ select(Left, 3)
          @ [insert("["), paste("")],
        ~expected="(a=1, b=[2, 3~[¦]]))",
      ),
      split_form_case(
        "paste without text over the end of a form",
        ~program="type t = Int in ",
        ~edits=select(Left, 3) @ [paste("")],
        ~expected="type t = Int ¦",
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
          @ select(Right, 3)
          @ [insert("(")],
        ~expected="((§x¦)e? )~y",
      ),
      /* The new `(` takes the last `)`, so it ends up beside the selection,
         which is its operand: no hole belongs there. */
      split_form_case(
        "paren over the end of a let and two open parens",
        ~program="let x = 1 in f((?)",
        ~edits=left(2) @ select(Left, 8) @ [insert("(")],
        ~expected="let x = (§1 in f((?)~?)¦",
      ),
      /* A char-level selection keeps shards unreassembled until wrapping;
         shards of the same cut form must still share one fresh id so an
         unfinished form between them does not split them into two forms. */
      Alcotest.test_case(
        "wrapping a char-level selection keeps cut shards as one form",
        `Quick,
        () => {
          let setup =
            List.map(Token.to_list("if a then let x = 1 else c"), ~f=c =>
              Act(Insert(c))
            )
            @ [start, ...right(5)];
          let run = sel =>
            List.fold_left(
              setup @ sel @ [insert("(")],
              ~init=open_editor(Zipper.init()),
              ~f=edit,
            ).
              z;
          let z_char = run(select(Right, 19));
          let z_tok =
            run(
              List.init(11, ~f=_ =>
                Act(Select(Resize(Local(Right, ByToken))))
              ),
            );
          let rec multishard_tiles = (seg: Segment.t) =>
            List.concat_map(seg, ~f=(p: Piece.t) =>
              switch (p) {
              | Tile(t) when Tile.arity(t) > 1 => [
                  String.concat(~sep=" ", Tile.effective_label(t)),
                  ...List.concat_map(t.children, ~f=multishard_tiles),
                ]
              | Tile(t) => List.concat_map(t.children, ~f=multishard_tiles)
              | Grout(_)
              | Secondary(_)
              | Projector(_) => []
              }
            );
          let tiles_of = z =>
            multishard_tiles(Zipper.unselect_and_zip(~erase_buffer=true, z));
          Alcotest.(check(list(string)))(
            "char-level wrap matches token-level wrap",
            tiles_of(z_tok),
            tiles_of(z_char),
          );
        },
      ),
    ],
  );
};

let tests = [
  split_form_regressions,
  typed_regressions,
  replay_regressions,
  retyped_regressions,
  (
    "Round-Trip: Fuzz",
    [
      QCheck_alcotest.to_alcotest(~speed_level=`Quick, fuzz_split_forms),
      QCheck_alcotest.to_alcotest(~speed_level=`Slow, fuzz_roundtrip),
      QCheck_alcotest.to_alcotest(~speed_level=`Slow, fuzz_labels),
    ],
  ),
];
