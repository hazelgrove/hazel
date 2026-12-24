open Alcotest;
open Haz3lcore;
open Language;
open Poly;
module P = ItemProgram;
module S = ItemSession;

/* After every step of an editing session, what the editor keeps item by
   item is what it would compute from nothing: normalized segment, parse,
   layout, view, completion, statics.

   Four tests hold it, on programs of items that define and use types
   through modules (ItemProgram):
   - every small program with every edit of a whole item (statics); of the
     larger ones, those whose items name one another, edited at the top;
   - every name for a module, and edits of which module it is;
   - every kind of edit with every way a use can reach what it changes: it
     fails if one of these pairs is never tried;
   - random sessions through the editor's own update functions, with
     characters typed, undo, redo and probes in between (every layer).

   The law holds for statics. The parse and the completion of unfinished
   programs differ still: the differences below are known, and each has its
   smallest example among the "Known Bug" tests. Any other difference fails */

type known =
  /* unfinished syntax that is read or completed otherwise item by item */
  | Shape(LayerCheck.shape)
  | Phantom_item
  | Adopted_ids
  | Broken_member
  | Token_sort
  | Lone_label;

let name =
  fun
  | Shape(shape) => LayerCheck.show_shape(shape)
  | Phantom_item => "#2937 3: a member without `=` or its `;` runs on into the next; item by item the record has items for which there is no piece"
  | Adopted_ids => "#2937 2: a module of one broken member: whether the member's ids are the module's"
  | Broken_member => "a broken member the whole parse records and the parse by items doesn't"
  | Token_sort => "the sort recorded for a token that is no operator"
  | Lone_label => "an element with a label alone: recorded as a tuple or as its element";

/* the known bugs that explain [diffs] of [s], and the differences left */
let excuse =
    (s: S.t, diffs: list(LayerCheck.diff))
    : (list(known), list(LayerCheck.diff)) => {
  let shapes =
    List.map(
      ~f=x => Shape(x),
      LayerCheck.shapes(~root=s.root, s.model.editor.syntax.segment),
    );
  let (statics, rest) =
    List.partition_tf(diffs, ~f=((l, _)) => LayerCheck.is_statics(l));
  let of_rest = ((layer, why): LayerCheck.diff) => {
    let says = prefix => String.is_prefix(why, ~prefix);
    switch (layer) {
    | Record when says("an item no piece") => [Phantom_item]
    | Record when says("one broken member") => [Adopted_ids]
    | Record
        when String.is_substring(why, ~substring="only whole: Broken module") => [
        Broken_member,
      ]
    | Record
        when
          List.for_all(["Tuple Item", "Tuple literal"], ~f=substring =>
            String.is_substring(why, ~substring)
          ) => [
        Lone_label,
      ]
    | Record
        when says("term_data") && String.is_suffix(why, ~suffix=": sort") => [
        Token_sort,
      ]
    | Completion
    | Term
    | Record => shapes
    | Normalize
    | Layout
    | View
    | Types
    | Marks
    | Warnings
    | Context
    | Elaboration
    | Probes
    | Infos => []
    };
  };
  let (excused, left) =
    List.partition_map(rest, ~f=d =>
      switch (of_rest(d)) {
      | [] => Second(d)
      | known => First(known)
      }
    );
  (
    List.dedup_and_sort(~compare=Poly.compare, List.concat(excused)),
    statics @ left,
  );
};

/* ---- the smallest example of each known difference ---- */

/* what is done to the program, by its text: a step replaces what differs
   in one paste, as S.write does, or types */
type edit =
  | To(string)
  | Type(int, int, list(string))
  | Undo;

let go = (s: S.t, edit: edit): S.t =>
  switch (edit) {
  | To(src) => S.write(src, s)
  | Undo => Option.value(S.undo(s), ~default=s)
  | Type(row, col, keys) =>
    S.acts(
      [
        Move(
          Point(
            {
              row,
              col,
            },
            None,
          ),
        ),
        ...List.map(~f=k => Action.Insert(k), keys),
      ],
      s,
    )
  };

/* skipped while [bug] shows after the last of [edits]; fails once it
   doesn't, or if there is a difference no known bug explains */
let known_bug = (~root: Sort.t=Exp, bug: known, title, src, edits) =>
  test_case("Known Bug: " ++ title, `Quick, () =>
    S.watched(() => {
      let s = List.fold_left(~f=go, ~init=S.load(~root, src), edits);
      switch (excuse(s, S.check(s))) {
      | (_, [_, ..._] as left) => fail(LayerCheck.show(left))
      | (known, []) when List.mem(known, bug, ~equal=(==)) => skip()
      | (_, []) => fail(name(bug) ++ " is fixed: make it an ordinary test")
      };
    })
  );

let known_bugs = [
  known_bug(
    ~root=Mod,
    Shape(Grout_in_chain),
    "#2937 1: `a` takes the next member when its `;` is deleted",
    "let a = 1 in\na;\nlet c = 3",
    [To("let a = 1 in\na\nlet c = 3")],
  ),
  known_bug(
    Adopted_ids,
    "#2937 2: a module of one broken member",
    "module M = {\n  let x\n} in\nM",
    [],
  ),
  known_bug(
    Lone_label,
    "`t=1` alone is recorded as a tuple item, not a tuple",
    "0 + t=1",
    [],
  ),
  known_bug(
    ~root=Mod,
    Phantom_item,
    "#2937 3: `let b` without `=` takes the next member",
    "let a = 1\nlet b\nlet c = 2",
    [],
  ),
];

/* what is kept is what is computed from nothing, after the last of [edits] */
let agrees_after = (~root: Sort.t=Exp, title, src, edits) =>
  test_case(title, `Quick, () =>
    S.watched(() => {
      let s = List.fold_left(~f=go, ~init=S.load(~root, src), edits);
      switch (S.check(s)) {
      | [] => ()
      | diffs => fail(LayerCheck.show(diffs))
      };
    })
  );

/* unfinished programs */
let unfinished = [
  agrees_after(
    ~root=Mod,
    "a member stays a `let ... in` once its `in` is gone: whose the `;` is",
    "let = 3 in let a = 0;\nlet b = 1;\nb",
    [To("let a = 0;\nlet b = 1;\nb")],
  ),
];

/* what an item can depend on without writing its name */
let dependencies = [
  agrees_after(
    "`let x : M.T = 1` when A, which M.T is, becomes String",
    "type A = Int in module M = { type T = A } in let x : M.T = 1 in x",
    [
      To(
        "type A = String in module M = { type T = A } in let x : M.T = 1 in x",
      ),
    ],
  ),
  agrees_after(
    "the same through an alias of M.T",
    "type A = Int in module M = { type T = A } in type B = M.T in let x : B = 1 in x",
    [
      To(
        "type A = String in module M = { type T = A } in type B = M.T in let x : B = 1 in x",
      ),
    ],
  ),
  agrees_after(
    "the same through another name for the module",
    "type A = Int in module M = { type T = A } in module N = M in let x : N.T = 1 in x",
    [
      To(
        "type A = String in module M = { type T = A } in module N = M in let x : N.T = 1 in x",
      ),
    ],
  ),
  agrees_after(
    "`x + 1` when x's type M.T becomes String",
    "module M = { type T = Int } in let x : M.T = 1 in let y = x + 1 in y",
    [
      To(
        "module M = { type T = String } in let x : M.T = 1 in let y = x + 1 in y",
      ),
    ],
  ),
  agrees_after(
    "a type member when the type its module's signature gives it changes",
    "type A = Int in module M : { type T = A } = { type T = Int } in M",
    [
      To(
        "type A = String in module M : { type T = A } = { type T = Int } in M",
      ),
    ],
  ),
  agrees_after(
    "the same for a value",
    "type A = (Int, ?) in module M : { let x : A } = { let x = (1, 2) } in M",
    [
      To(
        "type A = (String, ?) in module M : { let x : A } = { let x = (1, 2) } in M",
      ),
    ],
  ),
  agrees_after(
    "a type alias of a proof type when a value it names changes",
    "let x = 1 in type P = proof_of x == 1 end in 0",
    [To("let x = \"hi\" in type P = proof_of x == 1 end in 0")],
  ),
  agrees_after(
    "the same for an annotation",
    "let x = 1 in let f : proof_of x == 1 end -> Int = fun p -> 0 in f",
    [
      To(
        "let x = \"hi\" in let f : proof_of x == 1 end -> Int = fun p -> 0 in f",
      ),
    ],
  ),
  agrees_after(
    "the same for a proof object",
    "let x = 1 in let p = proof_object x + 1 == 2 end in p",
    [To("let x = \"hi\" in let p = proof_object x + 1 == 2 end in p")],
  ),
  agrees_after(
    "a derivation when the value it quotes becomes one",
    "let $p = 1 in of_prop $p end",
    [To("let $p = of_prop Truth end in of_prop $p end")],
  ),
  agrees_after(
    "a program that is a module in parentheses",
    "({ let x = 1 })",
    [],
  ),
  agrees_after(
    "a type member with a base type's name",
    "module M : { type Int = String } = { type Int = String } in M",
    [],
  ),
  agrees_after(
    "a sum in the signature of a module",
    "module N : { let x : A + B } = { let x = A } in 0",
    [],
  ),
  agrees_after(
    "`let x : M.T` when M's member T is renamed",
    "module M = { type T = Int } in let x : M.T = 1 in x",
    [To("module M = { type U = Int } in let x : M.T = 1 in x")],
  ),
  agrees_after(
    "an item added above two modules",
    "let z = 1 in module M = { type T = Int } in module N = { type T = Int } in let x : M.T = 1 in x",
    [
      To(
        "let z = 1 in let y = 1 in module M = { type T = Int } in module N = { type T = Int } in let x : M.T = 1 in x",
      ),
    ],
  ),
  agrees_after(
    "`let x : T` when parentheses are put around what T is",
    "type T = Int in let x : T = 1 in x",
    [To("type T = (Int) in let x : T = 1 in x")],
  ),
  agrees_after(
    "a pattern that loses a bracket and comes apart into two items",
    "module M = { let (x, y = 1; let z = 2 } in M",
    [To("module M = { let x, y = 1; let z = 2 } in M")],
  ),
  agrees_after(
    "an unknown operator typed between two operands",
    "let x = 1 in\n1\n2",
    [Type(2, 0, ["&"])],
  ),
  agrees_after(
    "an undo that gives a join between operands a new id",
    "let x = 1 in\n0",
    [Type(0, 11, ["\""]), To("0"), Undo],
  ),
  agrees_after(
    "a function's name inside a pattern: nothing uses it",
    "let (y, f(x)) = 1 in 0",
    [],
  ),
  agrees_after(
    "a function of a function's name in parentheses",
    "let (f)(x) = 1 in 0",
    [],
  ),
];

/* a known bug that is no difference between two states of a session */
let still = (title, differs: unit => bool) =>
  test_case("Known Bug: " ++ title, `Quick, () =>
    differs() ? skip() : fail(title ++ " is fixed: make it an ordinary test")
  );

/* what the assistant's edit makes of [src] on Scratch's statics, and on
   the whole program's; None if it is refused */
let assistant = (~at_end, src, edit) => {
  let z = Zipper.unzip(CorpusUtil.seg_of(~root=Exp, src));
  let z = at_end ? Move.to_end(z) : Move.to_start(z);
  let on = statics =>
    switch (
      Perform.go(
        ~settings=S.settings.core,
        ~statics,
        ~syntax=CachedSyntax.init(~root=Exp, z),
        ~root=Exp,
        Structural(edit),
        {
          zipper: z,
          col_target: None,
        },
      )
    ) {
    | Ok(z) =>
      Some(Printer.of_segment(~holes="?", Zipper.unselect_and_zip(z)))
    | Error(_) => None
    };
  (
    on(
      CachedStatics.init_compositional(
        ~settings=S.settings.core,
        ~stitch=Fn.id,
        ~root=Exp,
        z,
      ),
    ),
    on(
      CachedStatics.init(
        ~settings=S.settings.core,
        ~is_dynamic_term=false,
        ~stitch=Fn.id,
        ~root=Exp,
        z,
      ),
    ),
  );
};

/* the text a suggestion proposed, taken in and taken back, is drawn as a
   suggestion again */
let suggestion_undone =
  test_case(
    "a suggestion accepted and undone looks like one",
    `Quick,
    () => {
      let z = Zipper.unzip(CorpusUtil.seg_of(~root=Exp, "let x = 1 in\n"));
      let z =
        Zipper.set_buffer(
          Move.to_end(z),
          ~mode=Parsed,
          ~content=CorpusUtil.seg_of(~root=Exp, "x + 1"),
        );
      S.watched(() => {
        let drawn = (when_, s) =>
          check(
            string,
            when_,
            "",
            LayerCheck.show(
              List.filter(S.check(s), ~f=((l, _)) => l == LayerCheck.View),
            ),
          );
        let s = S.of_zipper(~root=Exp, z);
        drawn("proposed", s);
        let s = S.acts([Buffer(Accept)], s);
        drawn("accepted", s);
        drawn("undone", Option.value_exn(S.undo(s)));
      });
    },
  );

let other_bugs = {
  let abc = "let a = 1 in let b = 2 in let c = 3 in a + b + c";
  [
    still(
      "#2939 4a: with the caret in a later item the assistant finds no `a` to edit",
      () => {
      let (by_item, whole) =
        assistant(~at_end=true, abc, Update(Definition, "a", "10"));
      Option.is_none(by_item) && Option.is_some(whole);
    }),
    still(
      "#2939 4b: the assistant renames `a` to `c`, which a later `c` captures",
      () => {
      let (by_item, whole) =
        assistant(~at_end=false, abc, Update(Pattern, "a", "c"));
      Option.is_some(by_item) && Option.is_none(whole);
    }),
    still(
      "#2937 5: sparse normalization leaves out the hole an ancestor's empty side needs",
      () => {
        let z = Zipper.unzip(CorpusUtil.seg_of(~root=Exp, "let x = 1 in 2"));
        /* the caret in `= 1 in`, and nothing after the let */
        let z =
          S.zipper(
            S.acts(
              [
                Move(
                  Point(
                    {
                      row: 0,
                      col: 9,
                    },
                    None,
                  ),
                ),
              ],
              S.of_zipper(~root=Exp, z),
            ),
          );
        let bare = {
          ...z,
          relatives: {
            ...z.relatives,
            ancestors:
              List.map(z.relatives.ancestors, ~f=((a, (pre, _))) =>
                (a, (pre, []))
              ),
          },
        };
        switch (NormalizeCheck.check(Left, bare, Exp)) {
        | _ => false
        | exception (Failure(_)) => true
        };
      },
    ),
    still(
      "#2937 7: an edit in a module splits the untouched module inside it again",
      () =>
      S.watched(() => {
        let program = (y, z) =>
          "module A = {\n  module B = {\n    let x = 1\n  };\n  let y = "
          ++ y
          ++ "\n} in\nlet z = "
          ++ z
          ++ " in\nz";
        let s =
          S.write(
            program("2", "34"),
            S.load(~root=Exp, program("2", "3")),
          );
        let built = Measured.Partition.bodies_built^;
        let s =
          S.acts(
            [
              Move(
                Point(
                  {
                    row: 4,
                    col: 11,
                  },
                  None,
                ),
              ),
            ],
            s,
          );
        let moved = Measured.Partition.bodies_built^;
        ignore(S.acts([Insert("5")], s));
        moved == built && Measured.Partition.bodies_built^ - moved > 1;
      })
    ),
  ];
};

/* ---- every edit of small programs ---- */

let statics = (~prev=?, ~root, seg) =>
  DefStatics.calc(
    ~settings=S.settings.core,
    ~prev?,
    MakeTerm.semantic_term(~root, seg),
  );

/* [ds], computed from [prev], against whole-program statics; and one time in
   ten its items against those computed from nothing, which takes longer than
   all the rest */
let compared = ref(0);
let agrees = (~what: unit => string, ~prev=?, ds: DefStatics.t): unit => {
  let settings = S.settings.core;
  incr(compared);
  let of_items =
    compared^ mod 10 == 0
      ? DefStaticsCheck.delta_diffs(~settings, ~prev?, ds) : [];
  switch (
    LayerCheck.statics(~settings, ds),
    of_items @ Test_DefStaticsReads.named_aliases(ds),
  ) {
  | ([], []) => ()
  | (diffs, more) =>
    fail(
      String.concat(
        ~sep="\n",
        [what(), LayerCheck.show(diffs), ...List.take(more, 6)],
      ),
    )
  };
};

type trial = {
  ids: Stdlib.Hashtbl.t(string, Id.t),
  program: P.t,
  base: DefStatics.t,
};

let segment = (~ids, p) =>
  switch (P.segment(~ids, p)) {
  | Some(seg) => seg
  | None => fail("not read as written:\n" ++ P.text(p))
  };

let trial = (~ids=Stdlib.Hashtbl.create(64), p: P.t): trial => {
  let base = statics(~root=p.root, segment(~ids, p));
  agrees(~what=() => P.text(p), base);
  {
    ids,
    program: p,
    base,
  };
};

/* the edit [e], and back: a use of a name deleted finds it again */
let try_edit = ({ ids, program: p, base }: trial, e: P.edit): trial => {
  let p' = Lazy.force(e.after);
  let root = p.root;
  let told = (a, b, ()) =>
    e.kind ++ "\n" ++ P.text(a) ++ "\n=>\n" ++ P.text(b);
  let there = statics(~prev=base, ~root, segment(~ids, p'));
  agrees(~what=told(p, p'), ~prev=base, there);
  let back = statics(~prev=there, ~root, segment(~ids, p));
  agrees(~what=told(p', p), ~prev=there, back);
  {
    ids,
    program: p',
    base: there,
  };
};

/* unfinished edits take the typed parser, ten times as slow: on one
   program in ten */
let edits = (~nth, p: P.t): list(P.edit) =>
  List.filter(P.edits(p), ~f=e =>
    nth mod 10 == 0 || !String.is_prefix(e.kind, ~prefix="unfinished")
  );

/* every edit of every [stride]th program of [size] items */
let every_edit = (~root: Sort.t=Exp, ~stride=1, size, ()) => {
  let n = ref(0);
  P.iter_programs(
    ~root,
    ~size,
    p => {
      incr(n);
      if (n^ mod stride == 0) {
        let t = trial(p);
        List.iter(edits(~nth=n^ / stride, p), ~f=e =>
          ignore(try_edit(t, e))
        );
      };
    },
  );
};

/* every edit of the first item of every [stride]th program of [size] items,
   each naming something of the one before it: how far a change is followed */
let every_chain = (~stride=1, size, ()) => {
  let n = ref(0);
  P.iter_programs(~root=Exp, ~size, p =>
    if (P.chained(p)) {
      incr(n);
      if (n^ mod stride == 0) {
        let t = trial(p);
        List.iter(P.first_edits(p), ~f=e =>
          if (!String.is_prefix(e.kind, ~prefix="unfinished")) {
            ignore(try_edit(t, e));
          }
        );
      };
    }
  );
};

/* every [stride]th edit after every edit */
let every_pair = (~stride, size, ()) => {
  let n = ref(0);
  P.iter_programs(
    ~root=Exp,
    ~size,
    p => {
      let t = trial(p);
      List.iter(
        edits(~nth=1, p),
        ~f=e => {
          let t = lazy(try_edit(t, e));
          List.iter(
            edits(~nth=1, Lazy.force(e.after)),
            ~f=e => {
              incr(n);
              if (n^ mod stride == 0) {
                ignore(try_edit(Lazy.force(t), e));
              };
            },
          );
        },
      );
    },
  );
};

/* ---- another name for a module ---- */

/* two modules that hide a type, a name for the first by every form of
   binding, and a value of the name at the type of each: which module a name
   stands for reaches its uses */
let every_name = (~stride=1, ~kinds, ()) => {
  let n = ref(0);
  let item = (uid, node): P.item => {
    uid,
    gap: Whole,
    node,
  };
  let hidden: P.ty = Sg([SHide("T"), SLet("x", Name("T"))]);
  let module_ = (uid, name, t, value): P.item =>
    item(
      uid,
      Module(
        name,
        Some(hidden),
        Body([
          item(uid + 1, Type("T", Base(t))),
          item(uid + 2, Let("x", None, Lit(value))),
        ]),
      ),
    );
  let at = (t: string): option(P.ty) => Some(Path([t], "T"));
  let by_name = (name): list(P.item) =>
    List.map(["M", "N"], ~f=m =>
      item(8, Let("y", at(m), Get([name], "x")))
    );
  let forms: list((option(P.item), list(P.item))) =
    [
      (Some(item(7, Let("n", None, Var("M")))), by_name("n")),
      (Some(item(7, Module("B", None, Var("M")))), by_name("B")),
    ]
    @ List.concat_map(P.holders, ~f=how =>
        [
          (Some(item(7, Let("n", None, Tupled("M", how)))), by_name("n")),
          (
            Some(
              item(
                7,
                Let(
                  "n",
                  Some(
                    Sg([
                      SType("T", Path(["M"], "T")),
                      SLet("x", Name("T")),
                    ]),
                  ),
                  Tupled("M", how),
                ),
              ),
            ),
            by_name("n"),
          ),
          (
            None,
            List.map(["M", "N"], ~f=m =>
              item(8, Let("y", at(m), Arm("M", how)))
            ),
          ),
        ]
      );
  List.iter(forms, ~f=((name, uses)) =>
    List.iter(
      uses,
      ~f=use => {
        let p: P.t = {
          root: Exp,
          items:
            [module_(1, "M", "Int", "1"), module_(4, "N", "Bool", "true")]
            @ Option.to_list(name)
            @ [use],
          tail: Var("y"),
        };
        let t = trial(p);
        List.iter(
          List.filter(edits(~nth=1, p), ~f=e => kinds(e.kind)),
          ~f=e => {
            incr(n);
            if (n^ mod stride == 0) {
              ignore(try_edit(t, e));
            };
          },
        );
      },
    )
  );
};

/* which module it is, and what of it is hidden */
let of_the_module = kind =>
  List.mem(
    [
      "change the module in a let",
      "change module",
      "change type",
      "signature: show type member",
      "remove signature",
    ],
    kind,
    ~equal=String.equal,
  );

/* ---- every way to reach what an edit changes ---- */

/* the pairs there are none of, or hardly any (counted over 12,000
   programs) */
let never = (kind: string, hop: P.hop): bool => {
  let has = substring => String.is_substring(kind, ~substring);
  let is_any = List.exists(~f=has);
  /* nothing refers to a `use` */
  has("use")
  /* few uses wait for a name nothing has yet, and only at the top */
  || is_any([
       "insert let new name",
       "insert type in M, new name",
       "insert type in M.N, new name",
     ])
  || (
    switch (hop) {
    /* a type names a module in a path, and a signature by its module */
    | Direct =>
      is_any([
        "signature",
        "change module",
        "delete module",
        "rename module",
        "insert module",
        "move down module",
        "a module, module",
        "unfinished module",
        "insert type in M, a name from below",
        "insert type in M.N, a name from below",
      ])
    | Alias =>
      kind == "change module"
      || is_any([
           "move out of a module, let",
           "insert let a name from below",
           "insert module new name",
         ])
    | Member => has("insert type between, new name")
    | Deep_member =>
      is_any(["insert type between, new name", "insert type top, new name"])
    /* the lets inserted are numbers */
    | Module_alias =>
      is_any([
        "insert let a name from above",
        "insert type between, new name",
        "insert type top, new name",
        "insert module new name",
      ])
    | Signature => has("insert module new name")
    | Value => false
    }
  );
};

let program = (seed: int): P.t => {
  let rand = Stdlib.Random.State.make([|seed|]);
  let picks =
    List.init(2 + seed mod 5, ~f=_ => Stdlib.Random.State.bits(rand));
  P.random(~root=seed mod 4 == 0 ? Mod : Exp, picks);
};

/* programs that have every pair between them, some of which are rare: they
   only save the search */
let rich = [
  11110,
  7813,
  1002,
  10701,
  5466,
  2311,
  3926,
  577,
  4621,
  5012,
  5852,
  11683,
  7149,
  9043,
  8275,
  5641,
  3169,
  4077,
  3257,
  8238,
];

/* each pair of a kind of edit and a way for a use to reach what it changes,
   on [rich] and 100 * [times] random programs, at most [times] + 1 times
   each; fails if one is never tried */
let every_way = (~times, ()) => {
  let tried = Stdlib.Hashtbl.create(256);
  let count = k =>
    Option.value(~default=0, Stdlib.Hashtbl.find_opt(tried, k));
  let kinds = Stdlib.Hashtbl.create(64);
  let short = () =>
    List.concat_map(
      Stdlib.List.of_seq(Stdlib.Hashtbl.to_seq_keys(kinds)), ~f=kind =>
      List.filter_map(P.hops, ~f=hop =>
        count((kind, hop)) == 0 && !never(kind, hop)
          ? Some(kind ++ ", " ++ P.show_hop(hop)) : None
      )
    );
  let programs = ref(0);
  let more = ref(rich);
  while (more^ != []
         || programs^ < 100
         * times
         || programs^ < 6000
         && short() != []) {
    incr(programs);
    let seed =
      switch (more^) {
      | [seed, ...rest] =>
        more := rest;
        seed;
      | [] => programs^
      };
    let p = program(seed);
    let g = P.graph(p);
    let t = lazy(trial(p));
    List.iter(
      P.edits(p),
      ~f=e => {
        Stdlib.Hashtbl.replace(kinds, e.kind, ());
        let cells = P.cells(g, e);
        if (List.exists(cells, ~f=c => count(c) <= times)) {
          ignore(try_edit(Lazy.force(t), e));
          List.iter(cells, ~f=c =>
            Stdlib.Hashtbl.replace(tried, c, count(c) + 1)
          );
        };
      },
    );
  };
  switch (short()) {
  | [] => ()
  | missing => fail("never tried: " ++ String.concat(~sep="; ", missing))
  };
};

/* ---- the rules few programs need ---- */

/* a program and what it is edited to, for each rule of DefStatics that says
   an item is to be analyzed again and that small programs seldom need: with
   the rule taken out the use below keeps what it was */
let by_rule = [
  (
    "a type is read by its binder where its name means another by then (site_key, tshadow)",
    "type T = Int in let x : T = 1 in type T = Bool in x + 1",
    "type T = String in let x : T = 1 in type T = Bool in x + 1",
  ),
  (
    "a type alias doesn't hide the module of its name (shadow_filter)",
    "module M = { let x = 1 } in type M = Int in M.x + 1",
    "module M = { let x = true } in type M = Int in M.x + 1",
  ),
  (
    "a pattern names a constructor (tfree_of_item)",
    "type S = B in let f = fun A -> 1 in f",
    "type S = A + B in let f = fun A -> 1 in f",
  ),
  (
    "a value is of an alias of the type (tfree_of_item, ttransit)",
    "type A = Int in type B = A in let x : B = 1 in if x then 1 else 2",
    "type A = Bool in type B = A in let x : B = 1 in if x then 1 else 2",
  ),
  (
    "a member after x takes the name of x's type (input_equal's i_declared)",
    "type T = Int in module M = { let x : T = 1; type U = Bool } in M.x + 1",
    "type T = Int in module M = { let x : T = 1; type T = Bool } in M.x + 1",
  ),
];

let each_rule = () =>
  S.watched(() =>
    List.iter(
      by_rule,
      ~f=((rule, a, b)) => {
        let agrees = s => {
          switch (S.check(s)) {
          | [] => s
          | diffs =>
            fail(
              rule ++ "\n" ++ S.text(s) ++ "\n" ++ LayerCheck.show(diffs),
            )
          };
        };
        let there = agrees(S.write(b, S.load(~root=Exp, a)));
        ignore(agrees(S.write(a, there)));
      },
    )
  );

/* ---- every token typed or deleted ---- */

/* programs whose binders another item gets when a token comes or goes: an
   edit of a character can divide the text into items anew, which an edit of
   an item does not */
let every_token = () => {
  let put = [" = 3 in", " in", " let", ";", " in y =", ",", "(", ")", "{"];
  let after = (~root, a, b) =>
    switch (S.watched(() => S.check(S.write(b, S.load(~root, a))))) {
    /* the editor left two operands side by side, which it can't read
       whatever it keeps */
    | exception Skel.Nonconvex_segment => ()
    | diffs =>
      switch (
        List.filter(diffs, ~f=((layer, _)) => LayerCheck.is_statics(layer))
      ) {
      | [] => ()
      | diffs => fail(a ++ "\n=>\n" ++ b ++ "\n" ++ LayerCheck.show(diffs))
      }
    };
  List.iter(
    [
      (Sort.Exp, "let a = 0 in let (x, y) = 1 in x"),
      (Exp, "module M = { let x, y = 1; let z = 2 } in M"),
      (Mod, "let a = 0;\nlet x, y = 1;\nx"),
      (Mod, "module M = { let x = 1 };\nlet x : Int;\np"),
    ],
    ~f=((root, src)) => {
      let n = String.length(src);
      let without = (i, k) =>
        String.prefix(src, i) ++ String.drop_prefix(src, min(n, i + k));
      List.iter(List.range(0, n + 1), ~f=i =>
        List.iter(
          List.map(put, ~f=p =>
            String.prefix(src, i) ++ p ++ String.drop_prefix(src, i)
          )
          @ List.map([1, 2, 3], ~f=without(i)),
          ~f=other => {
            after(~root, src, other);
            after(~root, other, src);
          },
        )
      );
    },
  );
};

/* ---- random sessions ---- */

type session = {
  s: S.t,
  p: P.t,
  /* the program each text was written from, which an undo is back at */
  written: list((string, P.t)),
};

/* the law at [s], past the known bugs */
let holds = (s: S.t): S.t =>
  switch (excuse(s, S.check(s))) {
  | (_, []) => s
  | (_, left) =>
    QCheck.Test.fail_report(
      "after: " ++ S.text(s) ++ "\n" ++ LayerCheck.show(left),
    )
  };

let nth = (xs, n) => List.nth_exn(xs, n mod List.length(xs));

/* [actions] one by one, each followed by the law */
let each = (actions, s) =>
  List.fold_left(
    ~f=
      (s, a) =>
        switch (S.act(a, s)) {
        | Some(s) => holds(s)
        | None => s
        | exception e =>
          /* the editor raises on some pastes and selections whatever the
             caches: only what they add is this law's */
          switch (S.afresh(s)) {
          | exception _ => s
          | cold =>
            switch (S.act(a, cold)) {
            | exception _ => cold
            | Some(_)
            | None => raise(e)
            }
          }
        },
    ~init=s,
    actions,
  );

let program_at = (st: session, s: S.t): P.t =>
  List.Assoc.find(st.written, S.text(s), ~equal=String.equal)
  |> Option.value(~default=st.p);

/* one step: characters typed somewhere, an undo or a few, a redo, a probe,
   else an edit of a whole item, pasted or typed */
let step = (st: session, (op, n): (int, int)): session => {
  let to_somewhere: Action.t = {
    let src = S.text(st.s);
    Move(Point(S.point_at(src, n mod (String.length(src) + 1)), None));
  };
  switch (op mod 16) {
  | 0
  | 1
  | 2 =>
    let keys =
      List.init(1 + op / 16 mod 6, ~f=i =>
        Test_RoundtripFuzz.action_of(n / 7 + i * (op * 7919 + 31))
      );
    {
      ...st,
      s: each([to_somewhere, ...keys], st.s),
    };
  | 3
  | 4 =>
    let rec back = (k, s) =>
      k == 0
        ? s
        : (
          switch (S.undo(s)) {
          | Some(s) => back(k - 1, holds(s))
          | None => s
          }
        );
    let s = back(1 + n mod 4, st.s);
    {
      ...st,
      s,
      p: program_at(st, s),
    };
  | 5 =>
    switch (S.redo(st.s)) {
    | None => st
    | Some(s) =>
      let s = holds(s);
      {
        ...st,
        s,
        p: program_at(st, s),
      };
    }
  | 6 => {
      ...st,
      s: each([to_somewhere, Probe(ToggleManual)], st.s),
    }
  /* 7 to 15 */
  | _ =>
    let es = P.edits(st.p);
    let kinds =
      List.dedup_and_sort(
        ~compare=String.compare,
        List.map(~f=(e: P.edit) => e.kind, es),
      );
    let kind = nth(kinds, n);
    let e =
      nth(
        List.filter(es, ~f=e => String.equal(e.kind, kind)),
        n / List.length(kinds),
      );
    let p = Lazy.force(e.after);
    let goal = P.text(p);
    let actions = S.toward(S.text(st.s), goal);
    let typed =
      op / 16 mod 4 == 0
        ? List.concat_map(
            actions,
            ~f=
              fun
              | Paste(put) when String.length(put) < 40 =>
                List.map(String.to_list(put), ~f=c =>
                  Action.Insert(String.of_char(c))
                )
              | a => [a],
          )
        : actions;
    {
      s: each(typed, st.s),
      p,
      written: [(goal, p), ...st.written],
    };
  };
};

let session = ((mod_root, (picks, ops))): bool =>
  S.watched(() => {
    let root: Sort.t = mod_root ? Mod : Exp;
    let p = P.random(~root, picks);
    let src = P.text(p);
    let s = holds(S.load(~root, src));
    ignore(
      List.fold_left(
        ~f=step,
        ~init={
          s,
          p,
          written: [(src, p)],
        },
        ops,
      ),
    );
    true;
  });

let sessions = (~speed_level, ~count, ~items, ~steps) =>
  QCheck_alcotest.to_alcotest(
    ~speed_level,
    QCheck.Test.make(
      ~name="random sessions keep what is computed from nothing",
      ~count,
      /* a session takes seconds, where most properties take milliseconds */
      ~long_factor=
        Option.value_map(
          Stdlib.Sys.getenv_opt("QCHECK_LONG_FACTOR"), ~default=1, ~f=n =>
          max(1, int_of_string(n) / 20)
        ),
      QCheck.(
        pair(
          bool,
          pair(
            list_size(Gen.int_range(2, items), int_bound(0xffffff)),
            list_size(
              Gen.int_range(steps / 2, steps),
              pair(int_bound(0xffff), int_bound(0xffffff)),
            ),
          ),
        )
      ),
      session,
    ),
  );

/* the weekly extended run tries more, as it has QCheck do: here about a
   quarter of an hour of it, for it has hardly more to spare */
let long = Option.is_some(Stdlib.Sys.getenv_opt("QCHECK_LONG"));

let tests = (
  "PerItemLaw",
  known_bugs
  @ unfinished
  @ dependencies
  @ other_bugs
  @ [suggestion_undone]
  @ [
    test_case("an edit for each rule few programs need", `Quick, each_rule),
    test_case(
      "every kind of edit, each way a use reaches it",
      `Quick,
      every_way(~times=0),
    ),
    test_case(
      "every kind of edit, many times each way a use reaches it",
      `Slow,
      every_way(~times=long ? 10 : 2),
    ),
    test_case(
      "another name for a module, and which module it is",
      `Quick,
      every_name(~kinds=of_the_module),
    ),
    test_case(
      "every edit around another name for a module",
      `Slow,
      every_name(~stride=long ? 1 : 4, ~kinds=_ => true),
    ),
    test_case(
      "every edit of a module of one member",
      `Slow,
      every_edit(~root=Mod, 1),
    ),
    test_case("every edit of a program of one item", `Slow, every_edit(1)),
    test_case(
      "every edit of programs of two items",
      `Slow,
      every_edit(~stride=long ? 5 : 10, 2),
    ),
    test_case(
      "every edit after every edit of a program of one item",
      `Slow,
      every_pair(~stride=long ? 4 : 20, 1),
    ),
    test_case("every token typed or deleted", `Slow, every_token),
    test_case(
      "every edit of some programs of three items",
      `Slow,
      every_edit(~stride=long ? 499 : 1999, 3),
    ),
    test_case(
      "every edit of the first of two items, the second naming it",
      `Slow,
      every_chain(2),
    ),
    test_case(
      "every edit of the first of three items, each naming the one before",
      `Slow,
      every_chain(~stride=long ? 4 : 60, 3),
    ),
    sessions(~speed_level=`Quick, ~count=4, ~items=4, ~steps=10),
    /* the bugs of unfinished programs take many keys to come by */
    sessions(~speed_level=`Slow, ~count=24, ~items=6, ~steps=40),
  ],
);
