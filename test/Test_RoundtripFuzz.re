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

   Failed or inapplicable actions are skipped: fuzzing explores the
   action space, not the success space. */

let settings = CoreSettings.on;

let apply_at = (~root, z: Zipper.t, a: Action.t): Zipper.t => {
  let go = () => {
    let term = MakeTerm.from_zip_for_sem(z, ~root).term;
    let statics =
      CachedStatics.init_from_term(~settings, ~is_dynamic_term=true, term);
    Perform.go(
      ~settings,
      ~statics,
      ~syntax=CachedSyntax.init(~root, z),
      ~root,
      a,
      {
        zipper: z,
        col_target: None,
      },
    );
  };
  switch (go()) {
  | Ok(z) => z
  | Error(_) => z
  | exception _ => z
  };
};

let apply = apply_at(~root=Sort.Exp);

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
let wide_action_of = (n: int): Action.t => {
  let k = n / 5;
  switch (n mod 5) {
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
  /* Bulk edits, whitespace, and cases that refresh ids or leave
     the printed program alone. */
  | 2 when k mod 4 == 3 =>
    switch (k / 4 mod 16) {
    | 0 => Paste("x + 1")
    | 1 => Paste("let a = 1 in\n")
    | 2 => Paste("^^fold(3)")
    | 3 => Reparse
    | 4 => Cut
    | 5 => ToggleLineComment
    | 6 => AdjustIndent(Right, Always)
    | 7 => AdjustIndent(Left, Always)
    | 8 => ApplyCompletion(Next)
    | 9 => ApplyCompletion(All)
    | 10 => Put_down
    | 11 => Format(Spacing)
    | 12 => Format(Pretty)
    | 13 => Destruct(Local(Right, ByChar))
    | 14 => Buffer(Set(TyDi))
    /* The last slot accepts what the buffer offers. */
    | _ => Buffer(Accept)
    }
  | 2 =>
    let edits = [
      Action.Unselect,
      Cut,
      ...deletions(Left) @ deletions(Right),
    ];
    List.nth_exn(edits, k mod List.length(edits));
  /* Punctuation that makes and breaks members and comments. */
  | 3 when k mod 4 == 0 =>
    switch (k / 4 mod 4) {
    | 0 => Insert("{")
    | 1 => Insert("}")
    | 2 => Insert(";")
    | _ => Insert("#")
    }
  /* Paste can replace a selection with several pieces at once. */
  | 3 when k mod 4 == 1 =>
    switch (k / 4 mod 4) {
    | 0 => Paste("1 + 2")
    | 1 => Paste("let y = 2 in\ny")
    | 2 => Paste("#note#\n\n")
    | _ => Paste("^^slider(42)")
    }
  | _ => action_of(k)
  };
};

/* A starting program, how many tokens from its end, and a run of
   edits. Shrink the run, not the arbitrary encoding of a single key. */
let edits = (~steps=8, starts) =>
  QCheck.(
    triple(
      starts,
      int_bound(24),
      list_size(Gen.int_range(1, steps), no_shrink(int_bound(1000000))),
    )
  );
let edits_of = (programs: array(string)) =>
  edits(QCheck.int_bound(Array.length(programs) - 1));

/* Observe the starting position and each subsequent result outside
   apply_at's handling of inapplicable actions. */
let edited =
    (
      ~root=Sort.Exp,
      ~load=(~root, s) => CorpusUtil.typed_zipper(~root, s),
      ~observe=(_, _) => (),
      programs,
      ~edit: int => list(Action.t),
      (start, left, ns),
    )
    : (list(Action.t), Zipper.t) => {
  let moves = List.init(left, ~f=_ => Action.Move(Local(Left, ByToken)));
  let actions = List.concat_map(ns, ~f=edit);
  let initial = load(~root, programs[start]);
  /* Position the bare caret without deriving statics for each step. */
  let z =
    List.fold_left(moves, ~init=initial, ~f=(z, _) =>
      Move.local(ByToken, Left, z) |> Option.value(~default=z)
    );
  observe(None, z);
  let final =
    List.fold_left(
      actions,
      ~init=z,
      ~f=(z, a) => {
        let z = apply_at(~root, z, a);
        observe(Some(a), z);
        z;
      },
    );
  (moves @ actions, final);
};

let option_program = (~root) => {
  let sep = Sort.equal(root, Mod) ? ";\n" : " in\n";
  "type Opt(a) = N + S(a)"
  ++ sep
  ++ "let x : Opt(Int) = S(1)"
  ++ sep
  ++ "case x | N => 0 | S(n) => n end";
};

/* Small enough for the caret to reach every member. Include blank
   lines either side of comments, literal projectors and open forms. */
let item_programs = (~root): array(string) => {
  let outer = (body, tail) =>
    Sort.equal(root, Mod)
      ? "module M = {\n" ++ body ++ "\n};\n" ++ tail
      : "module M = {\n" ++ body ++ "\n} in\n" ++ tail;
  let sep = Sort.equal(root, Mod) ? ";" : " in";
  [|
    Sort.equal(root, Mod)
      ? "let a = use Float in 1 + 2; a" : "use Float in let a = 1 + 2 in a",
    "type T(a) = Either(a, _)(T(a))"
    ++ sep
    ++ " let h : a -> T = fun y -> 1"
    ++ sep
    ++ " let x : T(Int) = R(L(true))"
    ++ sep
    ++ " x",
    "type F(a) = (a, a)"
    ++ sep
    ++ " let id : b -> b = fun x -> x"
    ++ sep
    ++ " let y : F(Int) = id((1,2))"
    ++ sep
    ++ " y",
    "let a = 1" ++ sep ++ "\nlet b = 2" ++ sep ++ "\na + b",
    "let a = (1,2)" ++ sep ++ "\n#hello#\n\nlet b = ",
    "let a = ^^slider(42)" ++ sep ++ "\n\nlet b = ^^fold(a)" ++ sep ++ "\nb",
    "let x = [1, 2]" ++ sep ++ "\nlet y = (x",
    "let f = fun x -> x" ++ sep ++ "\nf(2) + 3 * 4",
    "let x : (a=b=Int) = 1" ++ sep ++ "\nx",
    "let a = 1" ++ sep ++ "\n#hi#\n\nlet b = (a + 1)" ++ sep ++ "\n",
    outer("  let a = 1;\n  #hi#\n\n  let b = 2 in b", "M.a"),
    "type T = Int"
    ++ sep
    ++ " type U = T"
    ++ sep
    ++ " let a : U = 1"
    ++ sep
    ++ " type U = Bool"
    ++ sep
    ++ " let b = a"
    ++ sep
    ++ " b + 1",
    "type T = + A + B(Int)" ++ sep ++ " let x = B(1)" ++ sep ++ " x",
    "module M : { type T = Int; let x : T } = { type T = Int; let x = 1 }"
    ++ sep
    ++ " let y : M.T = M.x"
    ++ sep
    ++ " y",
    "let p = (a=1,b=true)" ++ sep ++ " let y = p.a" ++ sep ++ " y",
    outer(
      "  module N = { type T = Float; let a = 1.0 };\n  let y : N.T = N.a",
      "M.y",
    ),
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
    "let m = (length=1, x=2)" ++ sep ++ "\nm.le",
    option_program(~root),
    "type T = +A + B(Int)"
    ++ sep
    ++ "\nlet x : T = A"
    ++ sep
    ++ "\ncase x\n| A => 1\n| B(n) => n\nend",
    "test 1 == 1 end;\nlet a = 2" ++ sep ++ "\ntest a == 2 end",
    "module M : {let a : Int; type T} = {\n  let a = 1;\n  type T = Int\n}"
    ++ sep
    ++ "\nuse M in\nhide 1 in\na",
    outer(
      "  test 1 == 1 end;\n  type T = Int;\n  let f = fun x -> if x then let z = 3 in\nz else 4",
      "M.f",
    ),
    "let j = of_jdmt a |- b end" ++ sep ++ " j",
    "let f(x) = x + 1" ++ sep ++ " f(^^probe(3))",
    outer("  type T = Int", "let x : M.T = 1" ++ sep ++ "\nx + x"),
  |];
};

/* A closer can take earlier members into its operand. Keep at least
   one before it. With none after, the closer can be the body's root. */
let stray_closer = (~root, ~closer, (before, after, digit, nested)) => {
  let member = i => {
    let value =
      nested ? "fun x -> (x + " ++ string_of_int(i) ++ ", [1, 2, x])" : "1";
    "  let v" ++ string_of_int(i) ++ " = " ++ value;
  };
  let body =
    List.init(before + after + 2, ~f=member) |> String.concat(~sep=";\n");
  let (source, first) =
    Sort.equal(root, Sort.Mod)
      ? (body, 0) : ("module M = {\n" ++ body ++ "\n} in 3", 1);
  let move =
    Action.Move(
      Point(
        {
          row: first + before + 1,
          col: String.length(member(before + 1)),
        },
        None,
      ),
    );
  (
    source,
    move,
    [
      Action.Insert(closer),
      Insert(closer),
      Insert(string_of_int(digit + 1)),
      Insert("2"),
    ],
  );
};

/* An edit can leave extra grout where two runs meet, even a level
   away from the caret. Produce such splices before normalization rather
   than only testing editor states after Perform has repaired them. */
let splices = (n, direction) => {
  let choices = [|"x", "x+2", "(x)", "x #a#", "x\n\n+1"|];
  let operand = choices[n];
  let src = "1+(" ++ operand ++ ")+y";
  let seg = CorpusUtil.seg_of(src);
  let extra = (pieces: Segment.t) => {
    let grout =
      Piece.Grout({
        id: Id.mk(),
        shape: Convex,
      });
    switch ((direction: Util.Direction.t)) {
    | Left => [grout, ...pieces]
    | Right => pieces @ [grout]
    };
  };
  let inner = splice =>
    Zipper.MapPiece.of_segment(
      fun
      | Tile({ children: [child], _ } as t) => [
          Tile({
            ...t,
            children: [splice(child)],
          }),
        ]
      | p => [p],
      seg,
    );
  let nested =
    apply(
      Zipper.unzip(seg),
      Move(
        Point(
          {
            row: 0,
            col: 4,
          },
          None,
        ),
      ),
    );
  let ancestors =
    switch (nested.relatives.ancestors) {
    | [(a, (pre, suf)), ...rest] => [
        (
          a,
          Poly.equal(direction, Util.Direction.Left)
            ? (extra(pre), suf) : (pre, extra(suf)),
        ),
        ...rest,
      ]
    | [] =>
      Alcotest.fail("expected a caret inside the parentheses in " ++ src)
    };
  [
    Zipper.unzip(~direction, inner(extra)),
    /* Remolding can leave exactly one grout of the wrong shape. A
       child whose only operand is missing needs a convex one. */
    Zipper.unzip(
      ~direction,
      inner(_ =>
        [
          Grout({
            id: Id.mk(),
            shape: Concave,
          }),
        ]
      ),
    ),
    {
      ...nested,
      relatives: {
        ...nested.relatives,
        ancestors,
      },
    },
  ];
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
    edits_of(label_programs),
    ((start, _, _) as case) => {
      let (actions, final) = edited(label_programs, ~edit=label_edit, case);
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
   case to a regression below. KNOWN OPEN FAMILIES (rare, from random
   sweeps 2026-07-03):
   - adjacent operator tokens where one is `:`-like drop one token
     (`ce:(?+:u ...)` -> `ce:(? u ...)`): two ops in one Bin middle
     share a single lexeme slot.
   - an EQUIV-only case with identical display (`s  s  ld: [l ...`) —
     piece-level diff needed to attribute.
   And from a sweep of 50 seeds on 2026-12-22, by QCHECK_SEED (the arrows
   are caret moves):
   - 7: `t` <- `]` <- `l` `i` <- space -> `f` gains a space and a `?`.
   - 108: `:? ?(>` loses `(`.
   - 110: `:[|l[` loses `|`.
   - 116: `:1()l` loses `()`.
   - 123: `:]` <- `[>` prints the same text with a different structure. */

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
    /* An expression where a type or pattern belongs is kept whole inside a
       hole; the spaces around it must be recorded once, not on both (#3354) */
    typed_case("projected string at typ", "1 : ^^text(\"a\")"),
    typed_case("projected number at typ, spaced", "1 : [ ^^fold(2) ]"),
    typed_case("projected sum at pat", "fun ^^fold(1 + 2) -> 3"),
    typed_case("if at typ", "1 : if a then b else c"),
    typed_case("case at typ", "1 : case x | y => z end"),
    typed_case("if at pat", "fun if a then b else c -> 1"),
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
  ],
);

let tests = [
  typed_regressions,
  replay_regressions,
  (
    "Round-Trip: Fuzz",
    [
      QCheck_alcotest.to_alcotest(~speed_level=`Slow, fuzz_roundtrip),
      QCheck_alcotest.to_alcotest(~speed_level=`Slow, fuzz_labels),
    ],
  ),
];
