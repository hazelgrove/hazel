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
  let go = (a: Action.t, z: Zipper.t) => {
    let term = MakeTerm.from_zip_for_sem(z, ~root).term;
    let statics =
      CachedStatics.init_from_term(~settings, ~is_dynamic_term=true, term);
    Perform.go(
      ~settings,
      ~statics,
      ~syntax=CachedSyntax.init(~root, z),
      a,
      {
        zipper: z,
        col_target: None,
      },
    );
  };
  switch (go(a, z, ~root)) {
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

/* Random single characters rarely finish a keyword. Also try the
   whole edit of starting a new member after a line, including the
   open slot before the user types its value. */
let start_member = text =>
  [Action.Move(Line(Right)), Insert(Token.linebreak)]
  @ List.map(String.to_list(text), ~f=c => Action.Insert(String.of_char(c)));

let wide_edit = n =>
  switch (n mod 32) {
  | 16 => start_member("let b =")
  | 17 => start_member("type T =")
  /* Clicking back across a definition reassembles its pieces before
     the next key, unlike moving within the current token. */
  | 18 => [
      Action.Move(Point(Util.Point.mk(~row=0, ~col=n / 32 mod 16), None)),
      Insert("7"),
    ]
  | _ => [wide_action_of(n)]
  };

/* Edits of one of these programs: which, how many tokens from its end the
   caret starts, and what each edit is drawn from. */
let edits_of = (programs: array(string)) =>
  QCheck.(
    triple(
      int_bound(Array.length(programs) - 1),
      int_bound(24),
      /* Shrink the list of edits. Shrinking an encoding by one simply
         changes the action, often to the same one thousands of times. */
      list_size(Gen.int_range(1, 8), no_shrink(int_bound(1000000))),
    )
  );

/* Choose the starting caret with the same token move as Move.go.
   No selection or edit yet. Going through [apply] here would compute
   statics and layout up to 24 times before the first key. */
let rec position = (z, n) =>
  n == 0
    ? z
    : (
      switch (Move.by_token(Left, z)) {
      | Some(next) => position(next, n - 1)
      | None => z
      }
    );

/* [observe] sees the initial state at the chosen site and every edit,
   outside [apply_at]'s handling of inapplicable actions. */
let edited =
    (
      ~root=Sort.Exp,
      ~load=(~root, src) => Option.value_exn(Parser.to_zipper(~root, src)),
      ~observe=(_, _) => (),
      programs,
      ~edit: int => list(Action.t),
      (start, left, ns),
    )
    : (list(Action.t), Zipper.t) => {
  let moves = List.init(left, ~f=_ => Action.Move(Local(Left, ByToken)));
  let actions = List.concat_map(ns, ~f=edit);
  let z = load(~root, programs[start]);
  let z = position(z, left);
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

/* Give an edit a chance both to disturb one check and to leave another
   untouched. There are results before and after definitions with errors. */
let programs_with_tests = (~root) => {
  let sep = Sort.equal(root, Mod) ? "; " : " in ";
  [|
    "test true end; test false end; let x = missing" ++ sep ++ "x",
    "module M = {let a = bad; test true end; let b = missing}"
    ++ sep
    ++ "test false end; 0",
    "let x = 1" ++ sep ++ "test x == 1 end; test x == 2 end; y",
    "let f(x) = test x > 0 end; x" ++ sep ++ "f(1); f(0); test true end",
  |];
};

/* Closed, terminating programs. Compose the body of a function called
   with different arguments, then vary its surroundings independently.
   Several subterms end at one token (the rightmost operand). */
let drawer_calls =
  QCheck.Gen.(
    map(
      ((n, ops, proof)) => {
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
        let inside = proof ? "theorem local = 1 == 1 in\n" : "";
        "let f = fun x -> "
        ++ inside
        ++ body
        ++ " + 1 in\n"
        ++ "f("
        ++ Int.to_string(n)
        ++ ") + f("
        ++ Int.to_string(n + 1)
        ++ ")";
      },
      triple(int_bound(10), list_size(int_bound(2), int_bound(17)), bool),
    )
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

/* Site choices follow the source, so a seed does not depend on UUID order.
   A mask chooses any subset, a separate index chooses a sample to step. */
let drawer_cases =
  QCheck.(triple(drawer_programs, int_bound(0x3fffffff), int_bound(255)));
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

/* Small enough for the caret to reach every member. Include blank
   lines either side of comments, literal projectors and open forms. */
/* Two independently editable member lists with a common free name. */
let two_modules = (~root) => {
  let sep = Sort.equal(root, Mod) ? "; " : " in ";
  String.concat(
    ~sep,
    [
      "let a = 1",
      "module A = {let x = a; let y = x}",
      "module B = {let z = a}",
      "A.y + B.z",
    ],
  );
};

let item_programs = (~root): array(string) => {
  let outer = (body, tail) =>
    Sort.equal(root, Mod)
      ? "module M = {\n" ++ body ++ "\n};\n" ++ tail
      : "module M = {\n" ++ body ++ "\n} in\n" ++ tail;
  let sep = Sort.equal(root, Mod) ? ";" : " in";
  Array.append(
    [|
      "let a = 1" ++ sep ++ "\nlet b = 2" ++ sep ++ "\na + b",
      "#before#\nlet a = 1"
      ++ sep
      ++ "\n\n#between#\nlet b = a"
      ++ sep
      ++ "\n\nb\n#after#",
      "let a = (1,2)" ++ sep ++ "\n#hello#\n\nlet b = ",
      "let a = ^^slider(42)" ++ sep ++ "\n\nlet b = ^^fold(a)" ++ sep ++ "\nb",
      "let x = [1, 2]" ++ sep ++ "\nlet y = (x",
      "let f = fun x -> x" ++ sep ++ "\nf(2) + 3 * 4",
      "let a = 1" ++ sep ++ "\n#hi#\n\nlet b = (a + 1)" ++ sep ++ "\n",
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
      two_modules(~root),
    |],
    programs_with_tests(~root),
  );
};

/* Close a module from the middle of a member, then type on that line.
   Keep at least one sibling to each side so the closer crosses a cut. */
let stray_closer = (~root=Sort.Exp, before, after, digit) => {
  let member = i => "  let v" ++ string_of_int(i) ++ " = 1";
  let body =
    List.init(before + after + 3, ~f=member) |> String.concat(~sep=";\n");
  let move =
    Action.Move(
      Point(
        {
          row: before + 2,
          col: String.length(member(before + 1)),
        },
        None,
      ),
    );
  (
    "module M = {\n" ++ body ++ (Sort.equal(root, Mod) ? "\n}; 3" : "\n} in 3"),
    move,
    [Action.Insert("}"), Insert(string_of_int(digit + 1)), Insert("2")],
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
