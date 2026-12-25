open Alcotest;
open Haz3lcore;
open Poly;

let show_records = (rs: list(CanonicalCompletion.shard_record), seg): string => {
  let label = id => {
    let rec find = (seg: Segment.t) =>
      List.find_map(seg, ~f=(p: Piece.t) =>
        switch (p) {
        | Tile(t) =>
          Id.equal(t.id, id)
            ? Some(String.concat(~sep="_", Tile.label(t)))
            : List.find_map(t.children, ~f=find)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => None
        }
      );
    Option.value(find(seg), ~default="a tile not there");
  };
  String.concat(
    ~sep=", ",
    List.map(rs, ~f=r =>
      label(r.tile_id)
      ++ " had "
      ++ String.concat(
           ~sep=" ",
           List.map(~f=string_of_int, r.original_shards),
         )
      ++ (List.is_empty(r.prefixes) ? "" : " and a part")
    ),
  );
};

/* what the program is read as after a completion */
let term = (~root: Sort.t, r: CanonicalCompletion.completion_result) => {
  let masks = CanonicalCompletion.masks_of_records(r.shard_records);
  (
    Sort.equal(root, Mod)
      ? MakeTerm.go_mod_root_impl(~masks, r.completed_seg)
      : MakeTerm.go_impl(~masks, r.completed_seg)
  ).
    term;
};

/* an added `;` was no part of the program, and has an id made from the piece
   its member starts with, which the two find in another place */
let is_added_semi = (seg: Segment.t, r: CanonicalCompletion.shard_record) =>
  List.is_empty(r.original_shards)
  && (
    switch (Segment.find_ctx(seg, r.tile_id)) {
    | Some((_, _, p)) => Piece.is_semi(p)
    | None => false
    }
  );

/* the completion kept per item against the whole segment's: the terms read
   after them, and which shards of which tiles were there. Left open, as the
   term shows neither: the ids of the grout each run mints, and on which side
   of a space or line break a restored word goes */
let completion = (~root: Sort.t, source: Segment.t): list(string) => {
  let items = CanonicalCompletion.complete_items(~sort=root, source);
  let whole = CanonicalCompletion.complete_segment_deep(~sort=root, source);
  let text = Printer.of_segment(~holes="?", ~concave_holes="~");
  let differ = why => [
    why
    ++ ", whole:\n"
    ++ text(whole.completed_seg)
    ++ "\nper item:\n"
    ++ text(items.completed_seg),
  ];
  if (!
        Language.Equality.(syntactic.exp)(
          term(~root, whole),
          term(~root, items),
        )) {
    differ("read otherwise");
  } else {
    let records = (r: CanonicalCompletion.completion_result) =>
      List.filter(r.shard_records, ~f=x => !is_added_semi(r.completed_seg, x))
      |> Test_CompletionItems.records_sorted;
    records(whole) == records(items)
      ? []
      : differ(
          "shard records "
          ++ show_records(records(whole), whole.completed_seg)
          ++ " / "
          ++ show_records(records(items), items.completed_seg),
        );
  };
};

/* ---- the law, on programs with a delimiter or two deleted ---- */

module Broken = {
  type token = {
    text: string,
    delimiter: bool,
  };
  let word = (text): list(token) => [
    {
      text,
      delimiter: false,
    },
  ];
  let delim = (text): list(token) => [
    {
      text,
      delimiter: true,
    },
  ];

  let pick = (r, xs) =>
    List.nth_exn(xs, Stdlib.Random.State.int(r, List.length(xs)));
  let int = Stdlib.Random.State.int;

  /* what follows a separator, on its line or on the next, at the level's
     indentation */
  let gap = (r, indent) =>
    word(pick(r, [" ", " ", "\n" ++ String.make(indent, ' ')]));

  let rec expression = (r, ~indent, depth): list(token) => {
    let sub = () => expression(r, ~indent, depth - 1);
    switch (depth <= 0 ? 0 : int(r, 11)) {
    | 1 => delim("(") @ sub() @ delim(")")
    | 2 => delim("[") @ sub() @ word(", ") @ sub() @ delim("]")
    | 3
    | 4 => sub() @ delim(";") @ gap(r, indent) @ sub()
    | 5
    | 6
    | 7 =>
      delim("let")
      @ word(" " ++ pick(r, ["x", "y"]) ++ " ")
      @ delim("=")
      @ word(" ")
      @ sub()
      @ word(" ")
      @ delim("in")
      @ gap(r, indent)
      @ sub()
    | 8 =>
      delim("if")
      @ word(" x ")
      @ delim("then")
      @ word(" ")
      @ sub()
      @ word(" ")
      @ delim("else")
      @ word(" ")
      @ sub()
    | 9 => sub() @ word(" + ") @ sub()
    | 10 => delim("fun") @ word(" x ") @ delim("->") @ word(" ") @ sub()
    | _ => word(pick(r, ["1", "2", "x"]))
    };
  };

  let members = (r, ~indent, depth): list(token) =>
    List.init(
      1 + int(r, 3),
      ~f=k => {
        let body = expression(r, ~indent=indent + 2, depth);
        (k == 0 ? [] : word("\n" ++ String.make(indent, ' ')))
        @ (
          switch (int(r, 6)) {
          | 0 => body
          | 1 =>
            delim("test") @ word(" ") @ body @ word(" ") @ delim("end")
          | 2 =>
            delim("module")
            @ word(" N ")
            @ delim("=")
            @ word(" { let c = 1 }")
          | _ =>
            delim("let")
            @ word(" " ++ pick(r, ["a", "b"]) ++ " ")
            @ delim("=")
            @ word(" ")
            @ body
          }
        )
        @ delim(";");
      },
    )
    |> List.concat;

  /* [loads]: of the programs that the fast parser reads, so no `;` after the
     last member, and always with a module */
  let program = (~loads=false, r, ~root: Sort.t): list(token) => {
    let members = (~indent) => {
      let members = members(r, ~indent, 2);
      loads ? List.drop_last_exn(members) : members;
    };
    switch (root, loads ? 0 : int(r, 4)) {
    | (Mod, _) => members(~indent=0)
    | (_, 0) =>
      delim("module")
      @ word(" M ")
      @ delim("=")
      @ word(" ")
      @ delim("{")
      @ word("\n  ")
      @ members(~indent=2)
      @ word("\n")
      @ delim("}")
      @ word(" ")
      @ delim("in")
      @ word("\n")
      @ expression(r, ~indent=0, 1)
    | _ => expression(r, ~indent=0, 4)
    };
  };

  let opens = token =>
    List.mem(
      ["(", "[", "let", "if", "fun", "case", "test", "module"],
      token,
      ~equal=String.equal,
    );

  /* a program, and which of its tokens to delete: one or two openers */
  let source = (~root, seed: int): (list(token), list(int)) => {
    let r = Stdlib.Random.State.make([|seed|]);
    let tokens = program(r, ~root);
    let at =
      List.filter_mapi(tokens, ~f=(i, t) =>
        t.delimiter && opens(t.text) ? Some(i) : None
      );
    (
      tokens,
      List.is_empty(at)
        ? []
        : List.init(1 + int(r, 2), ~f=_ => pick(r, at))
          |> List.dedup_and_sort(~compare=Int.compare),
    );
  };

  let text = (~without=[], tokens) =>
    String.concat(
      List.mapi(tokens, ~f=(i, t) =>
        List.mem(without, i, ~equal=Int.equal) ? "" : t.text
      ),
    );

  /* [tokens] read whole, then the ones at [gone] deleted key by key, the
     last first: the forms they opened keep their other delimiters, where
     typing the rest would make names of `end` and `then` */
  let deleted = (~root, tokens, gone): Segment.t => {
    let z = Zipper.unzip(CorpusUtil.seg_of(~root, text(tokens)));
    let act = (z, a) =>
      switch (
        Perform.go(
          ~settings=Test_Editing.default_settings,
          ~statics=CachedStatics.empty,
          ~syntax=CachedSyntax.init(~root, z),
          ~root,
          a,
          {
            zipper: z,
            col_target: None,
          },
        )
      ) {
      | Ok(z) => z
      /* the caret is there already */
      | Error(Cant_move) => z
      | Error(_) => fail("inapplicable: " ++ text(tokens))
      };
    List.fold_right(
      gone,
      ~f=
        (i, z) => {
          let lines =
            String.split(text(List.take(tokens, i + 1)), ~on='\n');
          let after: Util.Point.t = {
            row: List.length(lines) - 1,
            col: String.length(List.last_exn(lines)),
          };
          let n = String.length(List.nth_exn(tokens, i).text);
          List.fold_left(
            ~f=act,
            ~init=z,
            [
              Action.Move(Point(after, None)),
              ...List.init(n, ~f=_ => Action.Destruct(Local(Left, ByChar))),
            ],
          );
        },
      ~init=z,
    )
    |> MakeTerm.semantic_source;
  };
};

let typed = (~root, src): Segment.t =>
  switch (CorpusUtil.typed_seg(~root, src)) {
  | Some(seg) => seg
  | None => fail("untypeable: " ++ src)
  };

let open_module = (seg: Segment.t): bool =>
  List.exists(Segment.incomplete_tiles_deep(seg), ~f=t =>
    Tile.label(t) == ["{", "}"] && Tile.r_shard(t) == 0
  );

/* completing item by item (complete_items) reads a segment as completing it
   whole (complete_segment_deep) does. completion leaves open what
   the design does. On forms that lost their opening word or bracket, whose
   place is found by reading back over the items before; what is left of them
   typed, and deleted from the finished program. Not where that leaves a
   module's `{` open: the two add the `in`s it then lacks at other places */
let deleted_differs = (~root: Sort.t, seed: int): option(string) => {
  let (tokens, gone) = Broken.source(~root, seed);
  let src = Broken.text(~without=gone, tokens);
  List.find_map(
    [
      ("typed", typed(~root, src)),
      ("deleted", Broken.deleted(~root, tokens, gone)),
    ],
    ~f=((how, seg)) =>
    switch (completion(~root, seg)) {
    | [] => None
    | _ when open_module(seg) => None
    | diffs =>
      Some(how ++ ":\n" ++ src ++ "\n" ++ String.concat(~sep="\n", diffs))
    }
  );
};

/* [differs] finds nothing at a random root and seed */
let holds = (~quick, ~count, ~differs, name) =>
  QuickAndSlow.law(
    ~quick,
    ~count,
    name,
    QCheck.(pair(bool, int_bound(0xffffff))),
    ((mod_root, seed)) =>
    switch (differs(~root=mod_root ? Sort.Mod : Exp, seed)) {
    | None => true
    | Some(why) => QCheck.Test.fail_report(why)
    }
  );

let law =
  holds(
    ~quick=15,
    ~count=2000,
    ~differs=deleted_differs,
    "completion by items is completion, openers deleted",
  );

/* what is kept from the keys before against what is computed from nothing:
   the same program under ids of its own SALT, which no cache has seen */
let rec under_fresh_ids = (~salt: string, seg: Segment.t): Segment.t => {
  let fresh = Util.Id.derive(~salt);
  List.map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      Piece.Tile({
        ...t,
        id: fresh(t.id),
        children: List.map(~f=under_fresh_ids(~salt), t.children),
      })
    | Grout(g) =>
      Grout({
        ...g,
        id: fresh(g.id),
      })
    | Secondary(w) =>
      Secondary({
        ...w,
        id: fresh(w.id),
      })
    | Projector(_) => fail("a program with a projector")
    }
  );
};
let cold_reads = ref(0);
let kept = (~root: Sort.t, source: Segment.t): list(string) => {
  let read = seg => {
    let r = CanonicalCompletion.complete_items(~sort=root, seg);
    (
      Printer.of_segment(~holes="?", ~concave_holes="~", r.completed_seg),
      List.map(r.shard_records, ~f=r =>
        (r.original_shards, List.length(r.prefixes))
      ),
      List.map(r.insertions, ~f=i =>
        (i.side, List.map(i.delimiters, ~f=d => d.text))
      ),
    );
  };
  let warm = read(source);
  /* another salt each time: under the one of the key before, what was kept
     then would answer here too */
  incr(cold_reads);
  let (cold_text, _, _) as cold =
    read(
      under_fresh_ids(~salt="cold" ++ string_of_int(cold_reads^), source),
    );
  warm == cold
    ? []
    : [
      {
        let (warm_text, _, _) = warm;
        "kept, not from nothing:\n"
        ++ warm_text
        ++ "\nfrom nothing:\n"
        ++ cold_text;
      },
    ];
};

/* ---- the law, after each key of an editing session ---- */

module Session = {
  type step = {
    at: Util.Point.t,
    keys: list(Action.t),
    what: string,
  };

  let words = [
    "(",
    ")",
    "[",
    "]",
    "{",
    "}",
    ";",
    "\n",
    " ",
    "1",
    " + ",
    "let ",
    "let c = ",
    " in ",
    "module N = {",
    "test ",
    " end",
    "type T = ",
    "fun x -> ",
  ];

  let act = (~root, z: Zipper.t, a: Action.t): Zipper.t =>
    switch (
      Perform.go(
        ~settings=Test_Editing.default_settings,
        ~statics=CachedStatics.empty,
        ~syntax=CachedSyntax.init(~root, z),
        ~root,
        a,
        {
          zipper: z,
          col_target: None,
        },
      )
    ) {
    | Ok(z) => z
    /* a key with no effect there */
    | Error(_) => z
    };

  /* somewhere in the program: keys typed or taken away */
  let step = (r, z: Zipper.t): step => {
    let lines =
      String.split(
        Printer.of_segment(~holes="?", MakeTerm.semantic_source(z)),
        ~on='\n',
      );
    let row = Broken.int(r, List.length(lines));
    let at: Util.Point.t = {
      row,
      col: Broken.int(r, 1 + String.length(List.nth_exn(lines, row))),
    };
    switch (Broken.int(r, 3)) {
    | 0 =>
      let n = 1 + Broken.int(r, 4);
      {
        at,
        keys: List.init(n, ~f=_ => Action.Destruct(Local(Left, ByChar))),
        what: Printf.sprintf("delete %d", n),
      };
    | _ =>
      let word = Broken.pick(r, words);
      {
        at,
        keys:
          List.map(String.to_list(word), ~f=c =>
            Action.Insert(String.of_char(c))
          ),
        what: "type \"" ++ word ++ "\"",
      };
    };
  };

  let show = (z: Zipper.t): string =>
    Printer.of_segment(
      ~holes="?",
      ~concave_holes="~",
      MakeTerm.semantic_source(z),
    );

  /* the first difference [differs] finds after a key, with how it came about */
  let run =
      (
        ~differs: (~root: Sort.t, Segment.t) => list(string),
        ~root: Sort.t,
        ~steps: int,
        seed: int,
      )
      : option(string) => {
    let r = Stdlib.Random.State.make([|seed|]);
    let z =
      Zipper.unzip(
        CorpusUtil.seg_of(~root, Broken.text(Broken.program(r, ~root))),
      );
    let rec go = (n, z) =>
      if (n == 0) {
        None;
      } else {
        let step = step(r, z);
        let rec keys = (z', ks) =>
          switch (ks) {
          | [] => go(n - 1, z')
          | [k, ...ks] =>
            switch (act(~root, z', k)) {
            /* a key the editor cannot take in a badly broken program, which
               it could not before either: the session ends */
            | exception (Assert_failure(_) | Invalid_argument(_)) => None
            | z' =>
              switch (differs(~root, MakeTerm.semantic_source(z'))) {
              | [] => keys(z', ks)
              | diffs =>
                Some(
                  Printf.sprintf(
                    "%s at %d:%d of\n%s\ngives\n%s\n%s",
                    step.what,
                    step.at.row,
                    step.at.col,
                    show(z),
                    show(z'),
                    String.concat(~sep="\n", diffs),
                  ),
                )
              }
            }
          };
        keys(act(~root, z, Move(Point(step.at, None))), step.keys);
      };
    go(steps, z);
  };
};

/* a stray `in`, and a form without its `=` that lacks one: the two may give the
   `in` to different forms */
let rec claimed_in = (seg: Segment.t): bool => {
  let binds = ["let", "type", "module", "theorem"];
  let tiles =
    List.filter_map(seg, ~f=(p: Piece.t) =>
      switch (p) {
      | Tile(t) => Some(t)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => None
      }
    );
  List.exists(tiles, ~f=t =>
    t.shards == [0]
    && List.mem(binds, Tile.token(t, 0), ~equal=String.equal)
  )
  && List.exists(tiles, ~f=t =>
       Tile.ends_with_in(t) && !Tile.has_end(Left, t)
     )
  || List.exists(tiles, ~f=t => List.exists(t.children, ~f=claimed_in));
};

let as_whole = (~root, seg) =>
  open_module(seg) || claimed_in(seg) ? [] : completion(~root, seg);

/* in a program with several broken places the whole reading of one depends on
   the others, which are other items: so one edit of a finished program */
let one_edit_law =
  holds(
    ~quick=30,
    ~count=3000,
    ~differs=Session.run(~differs=as_whole, ~steps=1),
    "completion by items is completion, after each key of an edit",
  );
let kept_law =
  holds(
    ~quick=7,
    ~count=1500,
    ~differs=Session.run(~differs=kept, ~steps=5),
    "what completion keeps is what it computes from nothing",
  );

/* a program typed key by key, and the same text loaded, are the same program */
let loads_otherwise = (~root: Sort.t, seed: int): option(string) => {
  let src =
    Broken.text(
      Broken.program(~loads=true, Stdlib.Random.State.make([|seed|]), ~root),
    );
  let read = seg =>
    term(~root, CanonicalCompletion.complete_items(~sort=root, seg));
  switch (CorpusUtil.parse(~root, src)) {
  /* loaded by the parser that reads it key by key */
  | None => None
  | Some(loaded) =>
    let typed =
      MakeTerm.semantic_source(CorpusUtil.typed_zipper(~root, src));
    Language.Equality.(syntactic.exp)(read(typed), read(loaded))
      ? None
      : Some(
          src
          ++ "\ntyped:\n"
          ++ Printer.of_segment(~holes="?", ~concave_holes="~", typed)
          ++ "\nloaded:\n"
          ++ Printer.of_segment(~holes="?", ~concave_holes="~", loaded),
        );
  };
};
let loaded_law =
  holds(
    ~quick=30,
    ~count=1500,
    ~differs=loads_otherwise,
    "a program typed, and the same text loaded, are the same program",
  );

/* the smallest of each kind, and where the opener goes */
let openers: list((string, Sort.t, string, string)) = [
  ("over a `;`", Exp, "1;\n2)", "(1;\n2)"),
  ("over a `;` in a list", Exp, "1; 2]", "[1; 2]"),
  ("over an `in` on its line", Exp, "let x = 1 in 2)", "(let x = 1 in 2)"),
  (
    "over an `in`, to a list's start",
    Exp,
    "let x = 1 in x, 2]",
    "[let x = 1 in x, 2]",
  ),
  ("not over a line's `let`", Exp, "let x = 1 in\n2)", "let x = 1 in\n(2)"),
  (
    "over the second `let` of a line, not the first",
    Exp,
    "let x = 1 in let y = 2 in\n3)",
    "let x = 1 in (let y = 2 in\n3)",
  ),
];

/* compared without the spaces, which an inserted word has none of */
let completes = (~root, seg, want) => {
  let squash = String.filter(~f=c => !Char.is_whitespace(c));
  check(
    string,
    "alike",
    "",
    String.concat(~sep="\n", completion(~root, seg)),
  );
  let got = CanonicalCompletion.complete_items(~sort=root, seg);
  check(
    string,
    "completed",
    squash(want),
    squash(Printer.of_segment(~holes="?", got.completed_seg)),
  );
};

let opener_case = ((name, root, src, want)) =>
  test_case("a lost opener: " ++ name, `Quick, () =>
    completes(~root, typed(~root, src), want)
  );

/* the opener of a member deleted: it goes back into its own member, not over
   the `;` that ends the one above */
let member_openers = [
  ("let a = [1];\n", "test", " 1 == 1 end;\nlet b = 2"),
  ("let a = 1; ", "test", " 1 == 1 end; let b = 2"),
  ("let a = 1;\n", "module", " N = { let c = 1 };\nlet b = 2"),
  ("let a = 1;\n", "case", " 2 | 1 => 2 end;\nlet b = 2"),
  ("let a = 1;\n", "(", "2 + 1);\nlet b = 2"),
  ("let a = 1;\n", "let", " b = (let c = 2 in\n  c);\n3"),
];

let member_case = ((above, opener, below)) =>
  test_case(
    "a member's lost opener: " ++ opener ++ below,
    `Quick,
    () => {
      let tokens = Broken.(word(above) @ delim(opener) @ word(below));
      completes(
        ~root=Mod,
        Broken.deleted(~root=Mod, tokens, [1]),
        Broken.text(tokens),
      );
    },
  );

/* a member that lost its `let` too: the bracket stays in its definition */
let member_two_case =
  test_case("a member's two lost openers", `Quick, () =>
    completes(
      ~root=Mod,
      Broken.deleted(
        ~root=Mod,
        Broken.(
          word("let a = 1;\n")
          @ delim("let")
          @ word(" b = ")
          @ delim("(")
          @ word("let c = 2 in\n  c);\n3")
        ),
        [1, 3],
      ),
      "let a = 1;\nlet b = let c = 2 in\n  (c);\n3",
    )
  );

/* where a level must not be cut, or not without what follows the cut: each
   program, the token deleted from it, and what completion makes of the rest */
let cuts =
  Broken.[
    (
      "a `let` without its body before a member",
      Sort.Mod,
      word("let a = let y = 2 in let z = y in ")
      @ delim("z")
      @ word(";\nlet b = 1;"),
      "let a = let y = 2 in let z = y in ?;\nlet b = 1;?",
    ),
    (
      "a bracket before a `let`, its body on the next line",
      Exp,
      word("let y = 1 in fun x -> (let x = x in\n 2") @ delim(")"),
      "let y = 1 in fun x -> (let x = x in\n 2)",
    ),
    (
      "a bracket before a member's `let`",
      Mod,
      word("1;\n  (let x = 1 in x") @ delim(")") @ word(";\nlet b = 2;"),
      "1;\n  (let x = 1 in x);\nlet b = 2;?",
    ),
    (
      "a `let` without its `in` in a member's chain",
      Mod,
      word("let a = let y = 1 in let x = 2 ")
      @ delim("in")
      @ word(" let z = 3 in z;\nlet b = 1;"),
      "let a = let y = 1 in let x = 2 in let z = 3 in z;\nlet b = 1;?",
    ),
  ];
let cut_case = ((name, root, tokens, want)) =>
  test_case("a cut: " ++ name, `Quick, () =>
    completes(~root, Broken.deleted(~root, tokens, [1]), want)
  );

/* a space typed where the editor puts a grout is owed until the grout goes,
   here for a `=`. A program is read after every key, and the completion of
   `type T` has no use for the grout */
let owed_space =
  test_case(
    "reading a program keeps the space the editor owes",
    `Quick,
    () => {
      let typed =
        List.fold_left(
          ["T", " ", "="],
          ~init=
            Session.act(
              ~root=Exp,
              Zipper.unzip(typed(~root=Exp, "type 2")),
              Move(Point(Util.Point.mk(~row=0, ~col=5), None)),
            ),
          ~f=(z, key) => {
            let z = Session.act(~root=Exp, z, Insert(key));
            ignore(MakeTerm.from_zip_for_sem(z, ~root=Exp));
            z;
          },
        );
      check(string, "typed", "type T =2", Session.show(typed));
    },
  );

/* edits after which an item alone was read otherwise than in its member */
let edits = [
  (
    "a `let` typed before the `in` of another, in a member's chain",
    "let b = let y = 1 in let x = 2 in 3;\nlet a = 1;",
    (0, 31),
    List.map(~f=c => Action.Insert(c), ["l", "e", "t", " ", "c"]),
  ),
  (
    "a bracket typed before a chain's last line",
    "let b = let y = 1 in let x = 2 in\n  x;",
    (1, 1),
    [Insert("[")],
  ),
  (
    "a member's `let` deleted into the slot of an `in`",
    "let b = let y = 1 in\n  let x = 2 in 1;\nlet a = 1;",
    (2, 1),
    List.init(3, ~f=_ => Action.Destruct(Local(Left, ByChar))),
  ),
];
let edit_case = ((name, program, (row, col), keys)) =>
  test_case(
    name,
    `Quick,
    () => {
      let z =
        List.fold_left(
          [Action.Move(Point(Util.Point.mk(~row, ~col), None)), ...keys],
          ~init=Zipper.unzip(CorpusUtil.seg_of(~root=Mod, program)),
          ~f=Session.act(~root=Mod),
        );
      check(
        string,
        "alike",
        "",
        String.concat(
          ~sep="\n",
          completion(~root=Mod, MakeTerm.semantic_source(z)),
        ),
      );
    },
  );

let tests = (
  "CompletionLaw",
  List.map(~f=opener_case, openers)
  @ List.map(~f=member_case, member_openers)
  @ List.map(~f=cut_case, cuts)
  @ List.map(~f=edit_case, edits)
  @ [member_two_case, owed_space]
  @ law
  @ one_edit_law
  @ kept_law
  @ loaded_law,
);
