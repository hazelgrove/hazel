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

   On every state, including selections and undo, check that each form
   stays one piece and completion and term construction succeed. */

let settings = CoreSettings.on;

let apply_at = (~root, z: Zipper.t, a: Action.t): Zipper.t =>
  switch (Test_Editing.perform_one(~root, ~settings, a, z)) {
  | Ok(z) => z
  | Error(_) => z
  };

let apply = apply_at(~root=Exp);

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
    /* Every fourth k went to bulk edits above. Count just the remaining
       choices or token Backspace and smart Delete are unreachable. */
    let index = k - k / 4;
    List.nth_exn(edits, index mod List.length(edits));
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
  /* Open a comment against the next item's edge, then type inside it. */
  | 19 => [Insert(";"), Insert("#"), Insert("l")]
  /* Paste across a definition border (token- and line-spanning). */
  | 20 => [
      Select(Resize(Local(Left, ByToken))),
      Select(Resize(Local(Left, ByToken))),
      Select(Resize(Local(Right, ByToken))),
      Paste("let p = 1 in\n"),
    ]
  | 21 => [
      Select(Resize(Line(Left))),
      Select(Resize(Line(Right))),
      Paste("let q = 2 in q"),
    ]
  /* Line/token deletions and Shift+Backspace. */
  | 22 => [AdjustIndent(Left, AtBoundary)]
  | 23 => [Destruct(Line(Left))]
  | 24 => [Destruct(Local(Left, ByToken))]
  /* Clicking back across a definition reassembles its pieces before
     the next key, unlike moving within the current token. */
  | 18 => [
      Action.Move(Point(Util.Point.mk(~row=0, ~col=n / 32 mod 16), None)),
      Insert("7"),
    ]
  | _ => [wide_action_of(n)]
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

let edits_of = (~steps=?, programs: array(string)) =>
  edits(~steps?, QCheck.int_bound(Array.length(programs) - 1));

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
      ~load=(~root, s) => CorpusUtil.typed_zipper(~root, s),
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

let load = (~root, src) =>
  CorpusUtil.load_at_end(~root, ~source="random edits", src)
  |> Option.value_exn;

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
            | 3 => "let n = " ++ calls ++ " in\n[n, n + 1]"
            | 4 => "let n = " ++ calls ++ " in\nn < 2"
            | 5 => "let n = " ++ calls ++ " in\nif n < 2 then \"a\" else \"b\""
            | _ => calls
            };
          switch (prefix) {
          | 0 => "theorem one = 1 == 1 in\n" ++ body
          | 1 => "hide $e in\n" ++ body
          | 2 => "theorem a = true in theorem b = true in\n" ++ body
          | _ => body
          };
        },
        triple(drawer_calls, int_bound(5), int_bound(10)),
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

let option_program = (~root) => {
  let sep = Sort.equal(root, Mod) ? ";\n" : " in\n";
  "type Opt(a) = N + S(a)"
  ++ sep
  ++ "let x : Opt(Int) = S(1)"
  ++ sep
  ++ "case x | N => 0 | S(n) => n end";
};

/* Different spellings of the same member boundary for cuts, moves
   and references that cross the gap. */
let member_boundaries = [|"; ", "\n", " ", "\n    "|];

/* A local chain that ends in a collection can give the member itself
   the ids of commas, rules or semicolons. */
let inline_collections = [|
  "let f = let x = 1 in [x,2]; f",
  "let f = let x = 1 in case x | 1 => 2 end; f",
  "let f = let x = 1 in {let y = 1; let z = 2}; f",
|];

/* Small enough for the caret to reach every member. Include blank
   lines either side of comments, literal projectors and open forms. */
let item_programs = (~root): array(string) => {
  let outer = (body, tail) =>
    Sort.equal(root, Mod)
      ? "module M = {\n" ++ body ++ "\n};\n" ++ tail
      : "module M = {\n" ++ body ++ "\n} in\n" ++ tail;
  let sep = Sort.equal(root, Mod) ? ";" : " in";
  let programs =
    Array.append(
      [|
        "let a = 1" ++ sep ++ "\nlet b = 2" ++ sep ++ "\na + b",
        "#before#\nlet a = 1"
        ++ sep
        ++ "\n\n#between#\nlet b = a"
        ++ sep
        ++ "\n\nb\n#after#",
        "let a = (1,2)" ++ sep ++ "\n#hello#\n\nlet b = ",
        "let a = ^^slider(42)"
        ++ sep
        ++ "\n\nlet b = ^^fold(a)"
        ++ sep
        ++ "\nb",
        "let x = [1, 2]" ++ sep ++ "\nlet y = (x",
        "let f = fun x -> x" ++ sep ++ "\nf(2) + 3 * 4",
        "let a = 1" ++ sep ++ "\n#hi#\n\nlet b = (a + 1)" ++ sep ++ "\n",
        outer("  theorem one = 1 == 1 in 1;\n  let x = 2", "M.x"),
        two_modules(~root),
        "theorem ok = 1 == 1 in\nlet n = 1 in\nn",
        outer("  let a = 1;\n  #hi#\n\n  let b = 2 in b", "M.a"),
        outer("  let a = 1;\n  let b = ", "M.a"),
        "let a={1;2}" ++ sep ++ " a",
        "module A={1;let y=2}" ++ sep ++ " A.y",
        outer(
          "module N = {\nlet f = fun x ->\nlet a = ^^slider(4) in\nlet b = in\nlet c = 3 in\n(a, b, c)\n}",
          "M.N.f",
        ),
        "let f = fun x ->\nlet y = 1 in\nlet z = 2 in\nx"
        ++ sep
        ++ "\nlet g = 2",
        outer("  let x = ^^slider(42);\n  let y = 2", "M.x"),
        outer("  let a = 1\n  let b = 2", "M.b"),
        outer("  let a = 1 let b = 2\n  let c = 3; let d = 4", "M.c"),
        outer(
          "  module N = {\n    let x = 1;\n    let y = 2\n  };\n  3",
          "M.N.x",
        ),
        outer("  let a = 1;\n\n  #a\nb#\n  let b = 2;", "M.a"),
        "case x\n| 1 => 2\n| y => ",
        "module M = {\n  let x = 1;\n  let y = (2",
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
        "let x : (a=b=Int) = 1" ++ sep ++ "\nx",
        "module M : { let x : Int } = { let x = 1 }" ++ sep ++ " M.x",
        "module M : { module N : { type T; let x : T }",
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
        "module M : { module N : { let x : Int } } = { module N = { let x = 1; let y = 2 }; let z = N.y }"
        ++ sep
        ++ " M.N.y",
        "module M : { type T = Int; let x : T } = { type T = Bool; let x = true; let y = x }"
        ++ sep
        ++ " M.x",
        "module M : { let a : Int; let b : Bool } = { let (a, b) = (1, true); let x = a }"
        ++ sep
        ++ " M.a",
        "let j = of_jdmt a |- b end" ++ sep ++ " j",
        "let f(x) = x + 1" ++ sep ++ " f(^^probe(3))",
        option_program(~root),
        "let m = (length=1, x=2)" ++ sep ++ "\nm.le",
        outer("  type T = Int", "let x : M.T = 1" ++ sep ++ "\nx + x"),
        "let get = fun (m : { let x : Int }) -> m.x"
        ++ sep
        ++ "\nlet b = get({ let h = 1; let x = h })"
        ++ sep
        ++ "\nb + 1",
        "module A : { type T = ?; let x : T } = { type T = Int; let x = 1 }"
        ++ sep
        ++ "\nmodule B = A"
        ++ sep
        ++ "\nlet m = if true then A else B"
        ++ sep
        ++ "\nlet f = fun a -> a"
        ++ sep
        ++ "\n(f(m), m.x)",
        /* A second path to an unfinished type, including after the first
           name is rebound. The paths meet in annotations and uses. */
        "module M : { let x : Int } = { type T = Int; let x : T = 1 }"
        ++ sep
        ++ "\nmodule N = M"
        ++ sep
        ++ "\nlet a : N.T = M.x"
        ++ sep
        ++ "\na",
        "module M : { type T; let x : T } = { type T = Int; let x = 1; let extra = 2 }"
        ++ sep
        ++ "\nmodule N = M"
        ++ sep
        ++ "\nlet y : M.T = N.x"
        ++ sep
        ++ "\n(y, N.extra)",
        "module M = { type T = Int; let x = 1 }"
        ++ sep
        ++ "\nmodule N = M"
        ++ sep
        ++ "\nmodule M = { type T = Bool; let x = true }"
        ++ sep
        ++ "\nlet y : N.T = N.x"
        ++ sep
        ++ "\n(y, M.x)",
        "module M : { type T = Int; let x : T } = { type T = Int; let x = 1; let y = 2 }"
        ++ sep
        ++ "\nmodule N = M"
        ++ sep
        ++ "\nlet a : N.T = M.x"
        ++ sep
        ++ "\na + N.x",
        "module M : { let x : Int; let (x : Int) : Int } = { let x = 1 }"
        ++ sep
        ++ " M.x",
        "module M : { let x : Int  ; let y : Int } = { let x = 1  ; let y = 2 }"
        ++ sep
        ++ " M.y",
      |],
      programs_with_tests(~root),
    );
  if (Sort.equal(root, Exp)) {
    Array.append(
      programs,
      Array.of_list(
        List.map(EditorWork.definitions, ~f=shape =>
          EditorWork.definition(shape, 3)
        )
        /* What the regular shapes leave out: a projector in a row or for
           one, patterns that take over ids, an operator before the list,
           and a chain with an unfinished definition. */
        @ [
          "let xs = [\n  (x=1, y=^^slider(5)),\n  ^^fold((1, 2)),\n  (3, (4, 5))\n] in xs",
          "let f = fun x -> case x\n| -1 => 1\n| (a=y, b=2) => y\n| [1, z] => z\nend in f",
          "let xs = 1 :: [\n(1, 2),\n(3, 4)\n] in xs",
          "let f = fun x ->\n  let a = 1 in\n  let b = in\n  let c = (3 in\n  [a,\n b] in f",
        ],
      ),
    );
  } else {
    Array.append(programs, inline_collections);
  };
};

/* A closer can take earlier members into its operand. Keep at least
   one before it. With none after, the closer can be the body's root. */
let stray_closer =
    (~zoom=false, ~root, ~closer, (before, after, digit, nested)) => {
  let member = i => {
    let value =
      nested ? "fun x -> (x + " ++ string_of_int(i) ++ ", [1, 2, x])" : "1";
    "  let v" ++ string_of_int(i) ++ " = " ++ value;
  };
  let body =
    List.init(before + after + 2, ~f=member) |> String.concat(~sep=";\n");
  let (source, first) =
    switch (root, zoom) {
    | (Sort.Mod, false) => (body, 0)
    | (Sort.Mod, true) => ("module M = {\n" ++ body ++ "\n}; 3", 1)
    | _ => ("module M = {\n" ++ body ++ "\n} in 3", 1)
    };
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
    /* A zoom continues typing after the first recovery. The incremental
       reader also wraps that recovery, including its members. */
    List.init(zoom ? 1 : 2, ~f=_ => Action.Insert(closer))
    @ [Insert(string_of_int(digit + 1)), Insert("2")],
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
    let grout = Piece.Grout(Grout.mk(Convex));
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
  /* Splicing a three-delimiter form can empty a different slot
     from the one containing the caret, or the run after the form. */
  let cond =
    apply(
      Zipper.unzip(CorpusUtil.seg_of("if " ++ operand ++ " then 1 else 2")),
      Move(
        Point(
          {
            row: 0,
            col: 3,
          },
          None,
        ),
      ),
    );
  let (slot, edge) =
    switch (cond.relatives.ancestors) {
    | [(a, sibs)] =>
      let inside = (a, sibs) => {
        ...cond,
        relatives: {
          ...cond.relatives,
          ancestors: [(a, sibs)],
        },
      };
      (
        inside(
          {
            ...a,
            children: ([], [[]]),
          },
          sibs,
        ),
        inside(
          {
            ...a,
            shards: ([0], [1]),
            children: ([], []),
          },
          ([], []),
        ),
      );
    | _ => Alcotest.fail("expected the caret in the condition")
    };
  [
    slot,
    edge,
    Zipper.unzip(~direction, inner(extra)),
    /* Remolding can leave exactly one grout of the wrong shape. A
       child whose only operand is missing needs a convex one. */
    Zipper.unzip(~direction, inner(_ => [Grout(Grout.mk(Concave))])),
    {
      ...nested,
      relatives: {
        ...nested.relatives,
        ancestors,
      },
    },
  ];
};
let edit_program = (source, ~left, edits): (list(Action.t), Zipper.t) => {
  let actions =
    List.init(left, ~f=_ => Action.Move(Local(Left, ByToken))) @ edits;
  let z = Option.value_exn(Parser.to_zipper(~root=Exp, source));
  (actions, List.fold_left(~f=apply, ~init=z, actions));
};

/* The text without the spaces that holes owe (Grout.spaces). Those are what the
   user typed where a hole stands now, for the editor to give back when the hole
   goes: no part of the program, so a term has none, nor its print. */
let print_g = (seg: Segment.t): string =>
  Segment.without_owed_spaces(seg)
  |> Printer.of_segment(~holes="", ~concave_holes="", ~refractors=[]);

let complete = seg => {
  let (completed, masks) = MakeTerm.semantic_segment(~root=Exp, seg);
  (masks, completed);
};
let roundtrips = (~previous=?, seg: Segment.t): bool => {
  let (completed, masks) = MakeTerm.semantic_segment(~root=Exp, seg);
  let term =
    switch (previous) {
    | None => MakeTerm.go_impl(~masks, completed).term
    | Some(previous) =>
      MakeTerm.program(~root=Exp, ~previous, ~masks, completed).term
    };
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

/* Keep the previous definition parse warm, as the editor does. Change
   a value or name in place, sometimes keeping even the token id. */
let edited_items = {
  let programs = item_programs(~root=Exp);
  QuickAndSlow.law(
    ~quick=2,
    ~count=100,
    "an edited definition prints back as typed from the incremental parse",
    QCheck.(
      quad(
        int_bound(Array.length(programs) - 1),
        bool,
        bool,
        int_bound(999),
      )
    ),
    ((start, last, keep_id, n)) => {
      let before =
        MakeTerm.semantic_source(load(~root=Exp, programs[start]));
      let rec change = xs =>
        switch (xs) {
        | [] => Alcotest.fail(programs[start])
        | [(needle, repl), ...rest] =>
          let (after, changed) =
            CorpusUtil.edit_token(
              ~keep_id,
              ~at=last ? `Last : `First,
              ~needle,
              ~repl,
              before,
            );
          changed ? after : change(rest);
        };
      let after =
        change([
          (EditorWork.literal(1), string_of_int(10 + n)),
          ("1", string_of_int(10 + n)),
          ("2", string_of_int(10 + n)),
          ("a", "arg"),
          ("x", "arg"),
        ]);
      let (previous, masks) = MakeTerm.semantic_segment(~root=Exp, before);
      ignore(MakeTerm.program(~root=Exp, ~masks, previous));
      roundtrips(~previous, after);
    },
  );
};

/* A typed semicolon then a gap are two different separators. */
let before_member = (key, ()) => {
  let programs = [|"module M = {\n  let a = 1;\n  let b = \n} in\nM.a"|];
  let (_, z) = edited(programs, ~edit=_ => [Insert(key)], (0, 15, [0]));
  let seg = MakeTerm.semantic_source(z);
  Alcotest.(check(bool))("whole", true, roundtrips(seg));
  Alcotest.(check(bool))("kept", true, roundtrips(~previous=[], seg));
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
          show_actions(actions),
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
let type_string = (name: string, s: string): Zipper.t =>
  s
  |> String.to_list
  |> List.map(~f=c => Action.Insert(String.make(1, c)))
  |> apply_all_exn(name);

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
   And by QCHECK_SEED:
   - 25: `(`, and `e le` on the next line: completion closes the `(` at once
     and reads `e` as an operator (so it did before 2888). */

/* Edit-derived regression cases (typed via the action harness, so they
   exercise editor molding/glomming, not parser-canonical states). These
   run unconditionally, unlike the gated property. */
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
    typed_case("space before a constructor's argument", "1 : [+A (Int)]"),
    typed_case("lines before a constructor's argument", "1 : [+A\n\n(Int)]"),
    typed_case("two leading pluses in a sum", "1 : [+ +A]"),
    typed_case("two leading pluses before a longer sum", "1 : [+ +A + B]"),
    typed_case("if as a type's name", "type if a then b else c = Int in 1"),
    typed_case("case as a type's name", "typfun case x | y => z end -> 1"),
    typed_case(
      "if as a rec type's name",
      "1 : rec if a then b else c -> Int",
    ),
    typed_case("adjacent op run after ascription", "?: ?+=>+f"),
    typed_case("a hole that owes a space", "1 x"),
    typed_case("A missing operator in a module definition", "{let x=1 2}"),
    typed_case("A gap in a module type definition", "{type t=Int Bool}"),
    typed_case("A gap before a signature semicolon", ":{x y;}"),
    typed_case("A gap before a signature member", ":{x\nlet y}"),
    typed_case("A stray closer before a new signature line", ":{)x\ny}"),
    typed_case("A gap in a nested module definition", "{module M=1 2}"),
    typed_case("Two gaps before a semicolon", "{let x=1 2 3; x}"),
    typed_case("A missing operator before a stray closer", "{let=1 2)"),
    typed_case("Expressions in a signature before an unclosed list", ":{f["),
    typed_case("Expressions in a signature with an orphan closer", ":)?}l)"),
    typed_case("A gap after a signature item", ":{x; y z}"),
    typed_case("An item inside an implied opener", "{let=1)"),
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

/* Typing `inserted` in the middle, between `before` and `after`, holds the
   same segment as reading the text it makes. What follows a delimiter the
   insertion completes is remolded, also outside the tile the caret is in. */
let typed_between_case = (before, inserted, after) => {
  let text = before ++ inserted ++ after;
  Alcotest.test_case(
    "typed out of order: " ++ text,
    `Slow,
    () => {
      let z =
        List.range(0, String.length(after))
        |> List.fold_left(
             ~f=(z, _) => apply(z, Move(Local(Left, ByChar))),
             ~init=type_string(text, before ++ after),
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
    `Slow,
    () => {
      let typed = type_string(text, text);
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

/* Deleting the first of two like letters at the start of a keyword makes the
   form again, beside the caret. */
let letter_deleted_case = (before, extra, after) => {
  let text = before ++ after;
  Alcotest.test_case(
    "a letter deleted: " ++ before ++ extra ++ after,
    `Slow,
    () => {
      let z =
        List.range(0, String.length(after))
        |> List.fold_left(
             ~f=(z, _) => apply(z, Move(Local(Left, ByChar))),
             ~init=type_string(text, before ++ extra ++ after),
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
        "case x | (a, b) => {let y = a; b} | c => d end",
        "type t = + A(Int) + B in let (a, b) : (t, t) = c in [a, b]",
      ],
    )
  @ [
    retyped_case("of_alfa_exp let x = 1 in x end"),
    retyped_case("of_alfa_exp if a then b else c end"),
    retyped_case("of_alfa_typ a end"),
    retyped_case("of_alfa_pat x end"),
    /* long, and every character is an edit of all of it */
    retyped_case(
      "let f = fun x -> case x | (a, b) => {let y = a; b} | c => d end in f",
    ),
  ],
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
    "!!!",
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
    /* the generator asks for these four sorts only */
    | _ => [|
        "x",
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
        (["theorem", "=", "in"], [Pat, Exp]),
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
    let* op = oneof_list(["!!!", "!:", "@@@"]);
    let+ words =
      oneof_list([
        ["1", ":", "[+A", "(Int)]"],
        ["1", ":", "[+", "+A", "+", "B]"],
        ["type", "if", name, "then b else c", "= Int in", name],
        ["1", op, "-2"],
        [name ++ ".a", op, "-1"],
        ["fun", name, ":", "a", "==", "x", "->", name],
        [name, ":a", "b(c)", op, "1"],
        ["fun", name, op, "-2", "->", name],
        ["{", "type", "t", "=", "(a", name ++ ")", "}"],
        ["{", "let", name, "=", "(x", "y)", ";", "1", "}"],
        ["1", ":", "(a", ">", name, "->", "c)"],
        ["type", "t", "=", "?", "**", "Int", "+", "a", "in", name],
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
};

let rec has_implied_operand = (seg: Segment.t): bool =>
  List.exists(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Grout({ shape: Convex, _ }) => true
    | Tile(t) => List.exists(t.children, ~f=has_implied_operand)
    | Grout({ shape: Concave, _ })
    | Secondary(_)
    | Projector(_) => false
    }
  );

/* The same program without the parentheses that only group expressions: not
   those that apply a hole (IdTag.hole_parens), nor those of a label, which
   is a name without them, nor those around code of another sort, which are what
   is read at that sort, nor those around a tuple with a `_`, which without them
   makes a call a partial one (`f((_, 1))`). Other sorts keep theirs: without them some terms have no
   spelling (`-(1)` in a pattern, `(1  x)` in a type). */
let without_parens = (seg: Segment.t, e: Language.Exp.t): Language.Exp.t => {
  open Language;
  let grouping = ref(Id.Set.empty);
  let _: Segment.t =
    Segment.map_deep(
      List.map(~f=(p: Piece.t) => {
        grouping := Id.Set.add(grouping^, Piece.id(p));
        p;
      }),
      seg,
    );
  let kept = ref(Id.Set.empty);
  let keep = id => kept := Id.Set.add(kept^, id);
  let groups = id => Id.Set.mem(grouping^, id) && !Id.Set.mem(kept^, id);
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
        | { term: Parens({ term: MultiHole([_]), _ }), _ } as e => e
        | { term: Parens({ term: Tuple(es), _ }), _ } as e
            when
              List.exists(es, ~f=entry =>
                Exp.is_deferral(TupleEntry.value(entry))
              ) => e
        | { term: Parens(inner), _ } as e when groups(Exp.rep_id(e)) => inner
        | e => e
        },
    e,
  );
};

/* Programs whose term does not say all of their text, or whose print takes
   parentheses that make it another program:
   - a signature's items beside other code, `1 : ({ let x = 1; x } && x)`, are a
     hole that does not print the `{` and the `;`;
   - an `=` after an ascription that is not in parentheses takes all before it
     for a type's label, as in `x == y !: fun z -> z : A = 1`. In parentheses,
     which `==` gives its operand, the ascription ends before the `=`. */
let rec is_exception = (seg: Segment.t): bool => {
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
  has(ModBody, Typ)
  || has(TypeAsc, Exp)
  && has(TupleLabeled, Typ)
  || List.exists(seg, ~f=(p: Piece.t) =>
       switch (p) {
       | Tile(t) => List.exists(t.children, ~f=is_exception)
       | Grout(_)
       | Secondary(_)
       | Projector(_) => false
       }
     );
};

/* Whether a hole has a piece of another sort: a term that has left a type, as
   in `1 : rec t -> t + Int`, or a type after one that has. */
let has_stray_piece = (e: Language.Exp.t): bool => {
  open Language;
  let found = ref(false);
  let note = (is_own, pieces) =>
    if (!List.for_all(pieces, ~f=piece => Option.is_some(is_own(piece)))) {
      found := true;
    };
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (e.term) {
          /* A field and an operand in x.a !!! -1 are not a type crossing
             an ascription. Grouping them must preserve both sorts. */
          | MultiHole([Label(_), Exp(_)]) => ()
          | MultiHole(pieces) => note(Any.is_exp, pieces)
          /* only a hole has pieces */
          | _ => ()
          };
          continue(e);
        },
      ~f_typ=
        (continue, t) => {
          switch (t.term) {
          | Unknown(Hole(MultiHole(pieces))) => note(Any.is_typ, pieces)
          /* as in an expression */
          | _ => ()
          };
          continue(t);
        },
      e,
    );
  found^;
};

/* Whether one of a hole's pieces opens with a parenthesis, which after a space
   would read as a call. */
let rec has_marked_hole = (seg: Segment.t): bool =>
  switch (seg) {
  | [Grout({ shape: Concave, _ }), ...rest]
      when String.is_prefix(Segment.first_string(rest), ~prefix="(") =>
    true
  | [Tile(t), ...rest] =>
    List.exists(t.children, ~f=has_marked_hole) || has_marked_hole(rest)
  | [Grout(_) | Secondary(_) | Projector(_), ...rest] =>
    has_marked_hole(rest)
  | [] => false
  };

/* What the printer makes of a program is the same program, for MakeTerm and
   as a text, and a second print changes nothing. For editing it adds
   parentheses by what binds tighter, and may add none that make a piece read
   differently. An exact print is the text itself.

   Parentheses that the print adds in a program with a stray piece can change
   what sort that is read at: in `A : poly u -> Int : 2.5 ?`, those around
   `Int : 2.5` make it a type. Allow a hole to regroup its own tokens in this case.
   Check the surrounding term and require both readings to agree. */
let printed_programs =
  QuickAndSlow.law(
    ~quick=4,
    ~count=150,
    ~slow_cases=Written.arb,
    "a program reads back as itself",
    Written.small,
    program => {
      let zip = z =>
        Zipper.unselect_and_zip(~erase_buffer=true, Option.value_exn(z));
      /* Not Parser.to_segment, which starts anew within a long text, also
         before a `-`: a subtraction there reads as a negation. */
      let read = text => zip(Parser.to_zipper(text, ~root=Exp));
      let term = seg => MakeTerm.go(seg).term;
      let text = (~concave_holes, seg) =>
        Printer.of_segment(~holes="?", ~concave_holes, ~refractors=[], seg);
      let seg = read(Written.text(program));
      /* A dropped operand leaves a hole that prints as an explicit one. */
      QCheck.assume(
        Segment.deep_tile_complete(seg)
        && !has_implied_operand(seg)
        && !is_exception(seg),
      );
      let e = term(seg);
      let exact = Test_ExpToSegment.exp_to_segment_roundtrip(e);
      let same = Test_Printed.Law.same_reading;
      let reads_back = (~inline, e) => {
        let print =
          ExpToSegment.exp_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=ExpToSegment.Settings.editable(~inline),
          );
        let printed = print(e);
        let direct = term(printed);
        let reads =
          same(e, direct)
          || {
            let parens = seg =>
              String.count(print_g(seg), ~f=Char.equal('('));
            has_stray_piece(e)
            && parens(printed)
            > parens(Test_ExpToSegment.exp_to_segment_roundtrip(e))
            && same(
                 PrintedHoles.holes_as_text(e),
                 PrintedHoles.holes_as_text(direct),
               );
          };
        let again = () =>
          term(
            has_marked_hole(printed)
              ? zip(
                  MarkerParse.of_text(
                    ~root=Exp,
                    MarkerParse.seg_to_text(printed),
                  ),
                )
              : read(text(~concave_holes=" ", printed)),
          );
        reads
        && {
          let again = again();
          same(direct, again)
          && String.equal(print_g(printed), print_g(print(again)));
        };
      };
      String.equal(print_g(seg), print_g(exact))
      && Segment.equiv_mod_grout(~mold_sorts=false, seg, exact)
      && List.for_all([true, false], ~f=inline =>
           List.for_all(
             [e, without_parens(seg, e)],
             ~f=reads_back(~inline),
           )
         );
    },
  );

/* A missing closer must not borrow a parenthesis added by the printer.
   Remove grouping from the input term, so printing has to put back the
   parentheses for the arithmetic even when a later type is unfinished. */
let unfinished =
  QuickAndSlow.law(
    ~quick=3,
    ~count=36,
    "unfinished delimiters preserve grouping",
    {
      open QCheck.Gen;
      let gen = {
        let* op = oneof_list(["+", "-", "=="]);
        let* outer = oneof_list(["*", "**", "/"]);
        let+ tail =
          oneof_list([
            "(a > b, c",
            "[a > b, c",
            "(a > b -> c",
            "(a > b !!! c",
          ]);
        "(x " ++ op ++ " y) " ++ outer ++ " 1 : " ++ tail;
      };
      QCheck.make(~print=Fn.id, gen);
    },
    text => {
      let read = text => Option.value_exn(Parser.to_term(text, ~root=Exp));
      let e = read(text);
      let bare =
        Exp.map_term(
          ~f_exp=
            (continue, e) =>
              switch (continue(e)) {
              | { term: Parens({ term: BinOp(_), _ } as inner), _ } => inner
              | e => e
              },
          e,
        );
      let printed = ReadBack.exp_to_segment(bare);
      let same = Test_Printed.Law.same_reading(e);
      same(MakeTerm.from_zip_for_sem(Zipper.unzip(printed), ~root=Exp).term)
      && same(read(print_g(printed)));
    },
  );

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
        ["+", "*", "**", "::", "@", "->", ">", "&&", "|>", "|", "!!!"], ~f=op =>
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

/* What breaks "one form, one piece" in a program: pieces that share an id,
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
let edit_at = (~root, ed: editor, e: edit): editor => {
  let act = (ed, a) => {
    let z = apply_at(~root, ed.z, a);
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
      let Printer.{ segment, text: clipboard, is_whole } =
        Printer.copied(~shown=false, ed.z);
      if (is_whole) {
        Parser.set_segment_cache(Some(segment), clipboard);
      };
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
  let source = MakeTerm.semantic_source(ed'.z);
  check("split forms", split_forms_of_segment(source));
  ignore(CanonicalCompletion.complete_segment_deep(~sort=root, source));
  ignore(MakeTerm.from_zip_for_sem(ed'.z, ~root));
  ed';
};

let edit = edit_at(~root=Exp);
/* Forms with two, three and more delimiters, inside each other and after
   each other. */
let forms = [|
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
  "{",
  "}",
  ";",
  "module M = {",
  "let x : Int",
|];

let form_edits = (n: int): list(edit) => {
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
  | 1 => [Act(action_of(n / 20))]
  | 2 => [
      switch (wide_action_of(n / 20)) {
      | Cut => Cut
      | a => Act(a)
      },
    ]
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

/* This law checks structure and readability even where an edit and typing
   the text anew can attach a delimiter to different forms. Test_TypingOrder
   checks agreement where it is expected (reads_otherwise). */
let fuzz_split_forms = root => {
  let programs = Array.append(forms, item_programs(~root));
  let starts =
    Array.map(programs, ~f=s =>
      lazy(Option.value_exn(Parser.to_zipper(~root, s)))
    );
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Slow,
    QCheck.Test.make(
      ~count=300,
      ~name="one form, one piece after every edit at " ++ Sort.show(root),
      edits_of(programs),
      ((start, left, ns)) => {
        let z = position(Lazy.force(starts[start]), left);
        ignore(
          List.fold_left(
            List.concat_map(ns, ~f=form_edits),
            ~init=open_editor(z),
            ~f=edit_at(~root),
          ): editor,
        );
        true;
      },
    ),
  );
};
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
        "brace around a let opener selected by token",
        ~program="let y = 1 in y",
        ~edits=
          [start, ...right(4)]
          @ List.init(2, ~f=_ =>
              Act(Select(Resize(Local(Left, ByToken))))
            )
          @ [insert("{")],
        ~expected="{§let? ¦}~y = 1 in y",
      ),
      split_form_case(
        "brace around the start of a second let selected to the line start",
        ~program="let a = 1 in\nlet b = 2 in\na + b",
        ~edits=
          List.init(11, ~f=_ => Act(Move(Local(Left, ByToken))))
          @ [Act(Select(Resize(Line(Left)))), insert("{")],
        ~expected="let a = 1 in\n{§let b ¦}= 2 in\na + b",
      ),
      /* The first closing paren already completes the unit token.
         Wrapping the spare one must leave that token intact. */
      split_form_case(
        "paren over a closing paren that another replaces",
        ~program="()",
        ~edits=
          left(1) @ [paste(")"), ...select(Right, 1)] @ [insert("(")],
        ~expected="()(?§)¦)",
      ),
      split_form_case(
        "edit after undoing a deletion",
        ~program="x+",
        ~edits=[backspace, Undo, insert("]")],
        ~expected="x+?]¦",
      ),
      /* The `+` is back after the undo, and completion makes the body of the
         `let`. Without `edit`, which completes the program after each step. */
      Alcotest.test_case(
        "completion after undoing a deletion",
        `Quick,
        () => {
          let z = type_string("undo", "let a = x+");
          ignore(apply(z, Destruct(Local(Left, ByChar))): Zipper.t);
          let completed =
            CanonicalCompletion.complete_segment_deep(
              ~sort=Sort.Exp,
              Zipper.unselect_and_zip(~erase_buffer=true, z),
            ).
              completed_seg;
          Alcotest.(check(list(string)))(
            "pieces that share an id",
            [],
            split_forms_of_segment(completed),
          );
        },
      ),
      /* The unfinished `let` between them keeps them from being matched again,
         so they have to keep one id. */
      Alcotest.test_case(
        "paren over two delimiters of a form, selected by character",
        `Quick,
        () => {
          let typed =
            List.map(Token.to_list("if a then let x = 1 else c"), ~f=c =>
              Act(Insert(c))
            );
          let ed =
            List.fold_left(
              typed
              @ [start, ...right(5)]
              @ select(Right, 19)
              @ [insert("(")],
              ~init=open_editor(Zipper.init()),
              ~f=edit,
            );
          Alcotest.(check(string))(
            "text",
            "if a (?§then let x = 1 else¦?)~ c",
            Test_Editing.printer(ed.z),
          );
          Alcotest.(check(list(list(int))))(
            "delimiters of each piece",
            [[0], [1, 2]],
            Zipper.unselect_and_zip(~erase_buffer=true, ed.z)
            |> Test_Editing.find_tiles_by_label(["if", "then", "else"])
            |> List.map(~f=(t: Tile.t) => t.shards),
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
    ],
  );
};

let tests = [
  split_form_regressions,
  (
    "One Form, One Piece: Actions",
    [fuzz_split_forms(Exp), fuzz_split_forms(Mod)],
  ),
  typed_regressions,
  replay_regressions,
  retyped_regressions,
  (
    "Round-Trip: Printed Programs",
    [stray_operators, ...unfinished] @ printed_programs,
  ),
  (
    "Round-Trip: Fuzz",
    [
      Alcotest.test_case(
        "missing member semicolon",
        `Quick,
        before_member("s"),
      ),
      Alcotest.test_case(
        "parenthesis before member",
        `Quick,
        before_member("("),
      ),
    ]
    @ edited_items
    @ [
      QCheck_alcotest.to_alcotest(~speed_level=`Slow, fuzz_roundtrip),
      QCheck_alcotest.to_alcotest(~speed_level=`Slow, fuzz_labels),
    ],
  ),
];
