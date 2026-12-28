open Alcotest;
open Haz3lcore;
open Poly;

/* ItemSpans at every level of the corpora (module members and definition
   bodies included): slices partition each level, base_col is the line's
   indentation, and the top level cuts only where ItemSpans.completion_slices does. Spans, cores and lines are checked directly on
   hand-written programs */

module S = ItemSpans;

/* Mod-rooted programs whose members open with a let-in, as List's
   enumerate and merge_sort do: a member ends at its `;`, never after an
   `in` */
let letin_members = [
  ("let-in member", "let f = let x = 1 in x;\nf"),
  (
    "enumerate",
    "let enumerate : [?] -> [(Int, ?)] = fun xs ->\n  let helper = fun (xs, index) ->\n    case xs\n    | [] => []\n    | x :: xs => (index, x) :: helper(xs, index + 1)\n    end\n  in\n  helper(xs, 0);\nlet n = 2;\nenumerate([n])",
  ),
  (
    "merge_sort",
    "let sort : ([Int], (Int, Int) -> Bool) -> [Int] = fun (xs, cmp) ->\n  let split = fun xs -> (xs, []) in\n  let merge = fun (l, r) -> l @ r in\n  let merge_sort = fun xs ->\n    case xs\n    | [] => []\n    | _ =>\n      let (left, right) = split(xs) in\n      merge(left, right)\n    end\n  in\n  merge_sort(xs);\nsort([2, 1], fun (a, b) -> a < b)",
  ),
  (
    "a fun's let-in, then a statement",
    "let f = fun x -> let y = x + 100 in y;\nf(1);\nlet z = 2",
  ),
  /* a member that is a let chain, whose items are a level of their own */
  ("a statement opening with a let-in", "let x = 1 in x;\nlet y = 2;\ny"),
  (
    "a module of a let chain",
    "module Holes = {\n  let a = 1 in\n  let b = 2 in\n  a + b\n};\nHoles",
  ),
  (
    "a let chain holding a module",
    "module H = {\n  let a = 1 in\n  module N = {\n    let c = 3\n  } in\n  a + N.c\n};\nH",
  ),
  (
    "a let chain among members",
    "module M = {\n  let x = 1;\n  let a = x in\n  a + 1;\n  let y = 2\n};\nM.y",
  ),
  (
    "a module of let-in members",
    "module M = {\n  let f = let x = 1 in x;\n  let g = fun y ->\n    let z = y in\n    z\n};\nM.f",
  ),
];

/* Exp-rooted shapes beyond the corpus */
let exp_shapes = [
  (
    "comment above a def",
    "# doc #\nlet a = 1 in\n# two #\n# lines #\nlet b = 2 in\na + b",
  ),
  ("same-line items", "let a = 1 in let b = 2 in\na + b"),
  ("same line after a multi-line def", "let a =\n  1\nin let b = 2 in\nb"),
  ("indented program", "  let a = 1 in\n  a"),
  ("a use and a filter", "use M in\nhide x in\nlet a = 1 in\na"),
  ("statements", "let f = fun x -> x in\nf(1);\ntest f(1) == 1 end;\nf(2)"),
  ("an if's else taking a `;`", "let c = true in\nif c then 1 else 2;\n3"),
  (
    "module literals",
    "module M = {\n  let x = 1;\n  module N = {\n    let y = 2\n  };\n  test x == 1 end\n} in\nlet m = { let a = 3 } in\nmodule E = {} in\nmodule S : T = {\n  let z = 4\n} in\nM.x",
  ),
  ("one-line module", "module M = { let x = 1; let y = 2 } in\nM.x"),
  (
    "a module of a let chain",
    "module Holes = {\n  let a = 1 in\n  a\n} in\nHoles",
  ),
  ("trailing comment", "let a = 1 in\na\n# end #"),
  (
    "a function body's lets",
    "let f = fun x ->\n  let a = x in\n  # note #\n  let b = a in\n  b\nin\nf(1)",
  ),
];

/* every piece's line indentation, in one walk */
let indents = (seg: Segment.t): Stdlib.Hashtbl.t(Id.t, int) => {
  let tbl = Stdlib.Hashtbl.create(1024);
  let ind = ref(0);
  let lead = ref(true);
  let rec go = (ps: Segment.t) =>
    List.iter(
      ~f=
        (p: Piece.t) => {
          Stdlib.Hashtbl.replace(tbl, Piece.id(p), ind^);
          switch (p) {
          | Secondary(w) when Secondary.is_linebreak(w) =>
            ind := 0;
            lead := true;
          | Secondary(w) when Secondary.is_space(w) =>
            if (lead^) {
              ind := ind^ + 1;
            }
          | Tile(t) =>
            lead := false;
            List.iter(
              ~f=
                ch => {
                  go(ch);
                  lead := false;
                },
              t.children,
            );
          | _ => lead := false
          };
        },
      ps,
    );
  go(seg);
  tbl;
};

type tally = {
  mutable programs: int,
  mutable levels: int,
  mutable spans: int,
  mutable diffs: list(string),
};

let tally = () => {
  programs: 0,
  levels: 0,
  spans: 0,
  diffs: [],
};

let kind_name = (k: S.kind) =>
  switch (k) {
  | Def => "def"
  | Use => "use"
  | Stmt => "stmt"
  | Tail => "tail"
  };

let sub = (arr: array(Piece.t), a: int, b: int): string =>
  CorpusUtil.text_of(
    Array.to_list(Array.sub(arr, ~pos=a, ~len=max(0, b - a))),
  );

/* The slices partition the level, each core lies in its slice and
   base_col is the indentation of the line the core starts on. A line
   claimed for layout belongs to at most one item. */
let check_level =
    (
      ~name: string,
      ~indent_of: Stdlib.Hashtbl.t(Id.t, int),
      t: tally,
      lv: S.level,
    ) => {
  t.levels = t.levels + 1;
  let len = Array.length(lv.pieces);
  let n = Array.length(lv.spans);
  t.spans = t.spans + n;
  let diff = what =>
    t.diffs = [
      Stdlib.Printf.sprintf(
        "%s [%s level]: %s",
        name,
        Sort.show(lv.sort),
        what,
      ),
      ...t.diffs,
    ];
  /* A blank module may have only a cursor hole and trivia. Every
     written token and projector belongs to an item. */
  if (n == 0
      && List.exists(lv.seg, ~f=p => !Segment.skip_secondary_and_grout(p))) {
    diff("no item for the written program");
  };
  let items = S.keyed(lv);
  if (!Segment.ptr_eq(lv.seg, Array.to_list(lv.pieces))
      || !Segment.ptr_eq(lv.seg, List.concat_map(items, ~f=snd))) {
    diff("joining the pieces did not recover the level");
  };
  /* A new item cannot need a left operand from the previous item. */
  List.iteri(items, ~f=(k, (_, seg)) =>
    if (k > 0
        && Segment.shape_affix(Right, seg, Nib.Shape.concave()) != Convex) {
      diff(Printf.sprintf("span %d needs a left operand", k));
    }
  );
  let line_end = ref(0);
  Array.iteri(
    ~f=
      (k, sp: S.span) => {
        let lo_ok = k == 0 ? sp.lo == 0 : sp.lo == lv.spans[k - 1].hi;
        let hi_ok = k < n - 1 || sp.hi == len;
        let (c0, c1) = sp.core;
        if (!lo_ok || !hi_ok || !(sp.lo <= c0 && c0 <= c1 && c1 <= sp.hi)) {
          diff(Stdlib.Printf.sprintf("span %d breaks the partition", k));
        };
        /* A cut can put the gap at the beginning of the next line.
           The separator belongs to the slice, outside its core. */
        if (k
            + 1 < n
            && c1 > c0
            && Poly.equal(lv.ends, Read)
            && Sort.equal(lv.sort, Mod)
            && MemberLines.is_member_sep(lv.pieces[c1 - 1])) {
          diff(
            Stdlib.Printf.sprintf(
              "span %d takes its separator into its core",
              k,
            ),
          );
        };
        Option.iter(
          sp.lines,
          ~f=((a, b)) => {
            if (a < line_end^ || a >= b) {
              diff(Stdlib.Printf.sprintf("span %d repeats a line", k));
            };
            line_end := b;
          },
        );
        let id = Piece.id(lv.pieces[c0]);
        if (Stdlib.Hashtbl.find_opt(indent_of, id) != Some(sp.base_col)) {
          diff(
            Stdlib.Printf.sprintf("span %d: base_col %d", k, sp.base_col),
          );
        };
      },
    lv.spans,
  );
};

/* every level of a program: members and definition bodies, recursively */
let check_program =
    (~ends=S.Written, t: tally, ~name: string, ~root: Sort.t, seg: Segment.t)
    : unit => {
  t.programs = t.programs + 1;
  let indent_of = indents(seg);
  let rec walk = (lv: S.level) => {
    check_level(~name, ~indent_of, t, lv);
    Array.iteri(
      ~f=(k, _) => {Option.iter(~f=walk, CorpusUtil.children(lv, k))},
      lv.spans,
    );
  };
  let top = S.top(~ends, ~root, seg);
  if (!Segment.ptr_eq(top.seg, seg)
      || !Segment.ptr_eq(List.concat(S.completion_slices(seg)), seg)) {
    t.diffs = [name ++ ": missing or remade pieces", ...t.diffs];
  };
  walk(top);
  /* an expression level cuts no worse than top_items: at its cuts only */
  if (!Sort.equal(root, Sort.Mod)) {
    let cuts =
      List.fold_left(
        ~f=
          ((acc, at), s) =>
            ([at + List.length(s), ...acc], at + List.length(s)),
        ~init=([], 0),
        ItemSpans.completion_slices(seg),
      )
      |> fst;
    Array.iter(
      ~f=
        (sp: S.span) =>
          if (sp.hi < List.length(seg)
              && !List.mem(cuts, sp.hi, ~equal=Poly.equal)) {
            t.diffs = [name ++ ": a cut top_items lacks", ...t.diffs];
          },
      top.spans,
    );
  };
};

let parse = (~root, src) =>
  switch (CorpusUtil.parse(~root, src)) {
  | Some(seg) => Some(seg)
  | None => CorpusUtil.typed_seg(~root, src)
  };

let report = (what: string, t: tally) => {
  Stdlib.Printf.printf(
    "ItemSpans %s: %d programs, %d levels, %d spans; %d diffs\n",
    what,
    t.programs,
    t.levels,
    t.spans,
    List.length(t.diffs),
  );
  List.iter(
    ~f=d => Stdlib.Printf.printf("DIFF %s\n", d),
    List.rev(t.diffs),
  );
};

let run = (programs: list((string, Sort.t, string))): tally => {
  let t = tally();
  List.iter(
    ~f=
      ((name, root, src)) =>
        switch (parse(~root, src)) {
        | Some(seg) => check_program(t, ~name, ~root, seg)
        | None => t.diffs = [name ++ ": unparseable", ...t.diffs]
        },
    programs,
  );
  t;
};

/* a program with a delimiter or two deleted, at a random root and seed, divides
   too, at its written ends and at those completion reads; and what separates a
   member level's items is what ends its spans, but for the holes that stand for
   a missing `;` */
let any_program =
  QuickAndSlow.law(
    ~quick=5,
    ~count=1500,
    "any program divides, finished or not",
    QCheck.(pair(bool, int_bound(0xffffff))),
    ((mod_root, seed)) => {
      let root = mod_root ? Sort.Mod : Exp;
      let (tokens, gone) = Test_CompletionLaw.Broken.source(~root, seed);
      let src = Test_CompletionLaw.Broken.text(~without=gone, tokens);
      let seg = Test_CompletionLaw.typed(~root, src);
      let t = tally();
      check_program(t, ~name="written", ~root, seg);
      check_program(~ends=Read, t, ~name="read", ~root, seg);
      let rec levels = (lv: S.level) => [
        lv,
        ...List.init(Array.length(lv.spans), ~f=k =>
             Option.value_map(
               ~default=[],
               ~f=levels,
               CorpusUtil.children(lv, k),
             )
           )
           |> List.concat,
      ];
      let separated = (lv: S.level) => {
        let semis =
          List.filter(S.separators(lv.seg), ~f=id =>
            List.exists(lv.seg, ~f=p =>
              Id.equal(Piece.id(p), id) && Piece.is_semi(p)
            )
          );
        let ends =
          Array.to_list(lv.spans)
          |> List.filter_map(~f=(sp: S.span) =>
               Option.map(~f=i => Piece.id(lv.pieces[i]), sp.sep)
             );
        if (Sort.equal(lv.sort, Mod) && !List.equal(Id.equal, semis, ends)) {
          t.diffs = ["separators", ...t.diffs];
        };
      };
      List.iter(~f=separated, levels(S.top(~root, seg)));
      List.is_empty(t.diffs)
      || QCheck.Test.fail_reportf(
           "%s\n%s",
           src,
           String.concat(~sep="\n", t.diffs),
         );
    },
  );

let shapes = () => {
  let t =
    run(
      List.map(~f=((n, s)) => (n, Sort.Exp, s), exp_shapes)
      @ List.map(
          ~f=((n, s)) => (n, Sort.Exp, s),
          CorpusUtil.edge_programs,
        )
      @ List.map(~f=((n, s)) => (n, Sort.Mod, s), letin_members),
    );
  report("shapes", t);
  check(int, "diffs", 0, List.length(t.diffs));
  /* a member opening with a let-in runs to its `;`, a statement */
  let seg = CorpusUtil.seg_of(~root=Mod, "let x = 1 in x;\nlet y = 2;\ny");
  let top = S.top(~root=Mod, seg);
  check(
    list(string),
    "kinds",
    ["stmt", "def", "stmt"],
    Array.to_list(
      Array.map(~f=(sp: S.span) => kind_name(sp.kind), top.spans),
    ),
  );
  check(
    list(string),
    "slices",
    ["let x = 1 in x;", "\nlet y = 2;", "\ny"],
    List.map(~f=CorpusUtil.text_of, CorpusUtil.slices(top)),
  );
  let stmt = top.spans[0];
  check(
    bool,
    "anchored at its `;`",
    true,
    Piece.is_semi(top.pieces[snd(stmt.core)])
    && Id.equal(stmt.anchor, Piece.id(top.pieces[snd(stmt.core)])),
  );
};

/* a member that is a let chain is a level of its items; a definition's
   let chain stays one item */
let chains = () => {
  let kinds = (lv: S.level) =>
    Array.to_list(
      Array.map(~f=(sp: S.span) => kind_name(sp.kind), lv.spans),
    );
  let seg =
    CorpusUtil.seg_of(
      ~root=Mod,
      "module Holes = {\n  let a = 1 in\n  let b = 2 in\n  a + b\n};\nHoles",
    );
  let top = S.top(~root=Mod, seg);
  let members = Option.value_exn(CorpusUtil.children(top, 0));
  check(list(string), "one member", ["stmt"], kinds(members));
  let chain = Option.value_exn(CorpusUtil.children(members, 0));
  check(bool, "an expression level", true, Sort.equal(chain.sort, Sort.Exp));
  check(
    bool,
    "under the member",
    true,
    chain.owner == Chain(members.spans[0].anchor),
  );
  check(list(string), "its items", ["def", "def", "tail"], kinds(chain));
  check(
    list(string),
    "its slices",
    ["let a = 1 in", "\n  let b = 2 in", "\n  a + b"],
    List.map(~f=CorpusUtil.text_of, CorpusUtil.slices(chain)),
  );
  check(
    bool,
    "a plain statement has none",
    true,
    Option.is_none(CorpusUtil.children(top, 1)),
  );
  /* a module literal in a let chain has its members */
  let seg =
    CorpusUtil.seg_of(
      ~root=Mod,
      "module H = {\n  let a = 1 in\n  module N = {\n    let c = 3\n  } in\n  a + N.c\n};\nH",
    );
  let members =
    Option.value_exn(CorpusUtil.children(S.top(~root=Mod, seg), 0));
  let chain = Option.value_exn(CorpusUtil.children(members, 0));
  check(list(string), "the chain", ["def", "def", "tail"], kinds(chain));
  check(
    list(string),
    "the module in it",
    ["def"],
    kinds(Option.value_exn(CorpusUtil.children(chain, 1))),
  );
  /* a definition's body is not split into items */
  let seg =
    CorpusUtil.seg_of(
      ~root=Mod,
      "module M = {\n  let summarize = fun xs ->\n    let total = 1 in\n    total;\n  let k = 2\n};\nM.k",
    );
  let members =
    Option.value_exn(CorpusUtil.children(S.top(~root=Mod, seg), 0));
  check(list(string), "members", ["def", "def"], kinds(members));
  check(
    bool,
    "no child level",
    true,
    Option.is_none(CorpusUtil.children(members, 0)),
  );
};

/* each span as (kind, core, its lines, base_col) */
let layout = (lv: S.level): list(string) =>
  Array.to_list(lv.spans)
  |> List.map(~f=(sp: S.span) => {
       let (c0, c1) = sp.core;
       Stdlib.Printf.sprintf(
         "%s `%s` %s %d",
         kind_name(sp.kind),
         sub(lv.pieces, c0, c1),
         switch (sp.lines) {
         | Some((lo, hi)) => "`" ++ sub(lv.pieces, lo, hi) ++ "`"
         | None => "shares a line"
         },
         sp.base_col,
       );
     });

let direct = () => {
  let spans = (~root=Sort.Exp, src) =>
    layout(S.top(~root, CorpusUtil.seg_of(~root, src)));
  let expect = (name, want, got) => check(list(string), name, want, got);
  expect(
    "comments above go with the item below",
    [
      "def `let a = 1 in` `# doc #\nlet a = 1 in\n` 0",
      "def `let b = 2 in` `# two #\n# lines #\nlet b = 2 in\n` 0",
      "tail `a + b` `a + b` 0",
    ],
    spans("# doc #\nlet a = 1 in\n# two #\n# lines #\nlet b = 2 in\na + b"),
  );
  expect(
    "items sharing a line are not whole lines",
    [
      "def `let a =\n  1\nin` shares a line 0",
      "def `let b = 2 in` shares a line 0",
      "tail `b` `b` 0",
    ],
    spans("let a =\n  1\nin let b = 2 in\nb"),
  );
  expect(
    "indentation",
    ["def `let a = 1 in` `  let a = 1 in\n` 2", "tail `a` `  a` 2"],
    spans("  let a = 1 in\n  a"),
  );
  expect(
    "statements end at their `;`",
    [
      "def `let f = fun x -> x in` `let f = fun x -> x in\n` 0",
      "stmt `f(1)` `f(1);\n` 0",
      "stmt `test f(1) == 1 end` `test f(1) == 1 end;\n` 0",
      "tail `f(2)` `f(2)` 0",
    ],
    spans("let f = fun x -> x in\nf(1);\ntest f(1) == 1 end;\nf(2)"),
  );
  expect(
    "a trailing comment is the tail's",
    ["def `let a = 1 in` `let a = 1 in\n` 0", "tail `a\n# end #` `a\n` 0"],
    spans("let a = 1 in\na\n# end #"),
  );
  let src = "let x = 1;\nmodule M = {\n  let y = 2;\n  let z = 3\n};\nM.z";
  let top = S.top(~root=Mod, CorpusUtil.seg_of(~root=Mod, src));
  expect(
    "members end at their `;`",
    [
      "def `let x = 1` `let x = 1;\n` 0",
      "def `module M = {\n  let y = 2;\n  let z = 3\n}` `module M = {\n  let y = 2;\n  let z = 3\n};\n` 0",
      "stmt `M.z` `M.z` 0",
    ],
    layout(top),
  );
  expect(
    "a module's members",
    [
      "def `let y = 2` `  let y = 2;\n` 2",
      "def `let z = 3` `  let z = 3\n` 2",
    ],
    layout(Option.value_exn(CorpusUtil.children(top, 1))),
  );
};

let incomplete = () => {
  let t =
    run(
      List.map(
        ~f=((n, s)) => (n, Sort.Exp, s),
        CorpusUtil.incomplete_programs,
      ),
    );
  /* Insert a stray closer before a comment. The missing semicolon
     before the comment and the blank line after it end one member. */
  let root = Sort.Mod;
  let z =
    Zipper.unzip(~direction=Left, CorpusUtil.seg_of(~root, "#h#\n\n1"));
  let z = Test_RoundtripFuzz.apply_at(~root, z, Insert("}"));
  check_program(
    ~ends=Read,
    t,
    ~name="closer before a comment",
    ~root,
    Zipper.unselect_and_zip(z),
  );
  report("incomplete", t);
  check(int, "diffs", 0, List.length(t.diffs));
};

/* Mega 2k and 4k repeat its shapes */
let corpus_programs = () =>
  List.map(~f=((p, s)) => (p, Sort.Exp, s), CorpusUtil.slide_corpus())
  @ List.map([Sort.Exp, Mod], ~f=root =>
      ("mega-1k.hz", root, CorpusUtil.mega_src(~root, "mega-1k.hz"))
    )
  @ List.map(~f=((p, s)) => (p, Sort.Mod, s), CorpusUtil.stdlib_modules());

let corpus = () => {
  let t = run(corpus_programs());
  report("corpus", t);
  check(int, "diffs", 0, List.length(t.diffs));
};

/* Pasting a new right-hand side can keep the same outer tile. Its
   last line determines the indentation of the following item, and a
   module literal introduces a new brace even for the same text. */
let replacement = () => {
  switch (CorpusUtil.seg_of("let x = 1 in let y = 2 in y")) {
  | [Tile({ children: [pat, _], _ } as head), ...rest] =>
    List.iter(
      ["1", "1;\n    2", "1", "{ let z = 0 }", "{ let z = 0 }"],
      ~f=src => {
        let body = CorpusUtil.seg_of(src);
        let seg = [
          Piece.Tile({
            ...head,
            children: [pat, body],
          }),
          ...rest,
        ];
        let kept = S.top(~ends=Read, ~root=Exp, seg);
        check(
          bool,
          src,
          true,
          Poly.equal(kept.seg, seg) && Poly.equal(kept, S.rebuild(kept)),
        );
      },
    )
  | _ => fail("missing let")
  };
};

/* A token and an empty module can have identical shapes. Only
   the latter owns a body. Check insertion and removal under one ID. */
let literal_body = () => {
  let replace = (seg, needle, repl) => {
    let (seg, changed) =
      CorpusUtil.edit_token(~keep_id=true, ~needle, ~repl, seg);
    check(bool, needle, true, changed);
    let lv = S.top(~root=Mod, seg);
    check(bool, repl, true, Poly.equal(lv, S.rebuild(lv)));
    seg;
  };
  let seg = CorpusUtil.seg_of(~root=Mod, "let x = 1; let y = x");
  ignore(S.top(~root=Mod, seg));
  ignore(replace(replace(seg, "1", "{}"), "{}", "1"));
};

/* A digit changed under the same ID leaves all written cuts
   intact. Every level must still equal a rebuild on the new pieces. */
let memo = seg => {
  /* every span, child levels included, as (level, index) */
  let all = (seg: Segment.t) => {
    let rec go = (acc, lv: S.level) =>
      Array.to_list(lv.spans)
      |> List.mapi(~f=(k, _) => k)
      |> List.fold_left(
           ~f=
             (acc, k) =>
               switch (CorpusUtil.children(lv, k)) {
               | Some(m) => go([(lv, k), ...acc], m)
               | None => [(lv, k), ...acc]
               },
           ~init=acc,
         );
    go([], S.top(~root=Mod, seg));
  };
  let before = all(seg);
  let b0 = S.built^;
  let again = all(List.map(~f=p => p, seg));
  check(int, "a fresh list of the same pieces builds nothing", b0, S.built^);
  check(
    bool,
    "the same levels",
    true,
    List.for_all2_exn(
      ~f=((l, _), (l', _)) => phys_equal(l, l'),
      before,
      again,
    ),
  );
  let (edited, found) =
    CorpusUtil.edit_token(
      ~at=`First,
      ~keep_id=true,
      ~needle="180",
      ~repl="181",
      seg,
    );
  check(bool, "a token to edit", true, found);
  let b1 = S.built^;
  let after = all(edited);
  check(int, "no new cuts for a digit", 0, S.built^ - b1);
  List.iter(after, ~f=((lv, k)) =>
    if (k == 0) {
      check(
        bool,
        "written spans after editing",
        true,
        Poly.equal(lv, S.rebuild(lv)),
      );
    }
  );
  let levels = l =>
    List.dedup_and_sort(
      ~compare=Poly.compare,
      List.map(~f=((lv: S.level, _)) => lv.owner, l),
    );
  check(
    int,
    "same levels",
    List.length(levels(before)),
    List.length(levels(after)),
  );
};

/* the Read division leaves a finished program as written: every level
   (members and let chains, recursively) has the same spans. Programs with an unfinished form are counted
   apart: there Read may cut */
let read_finished = () => {
  let programs =
    corpus_programs()
    @ List.map(~f=((n, s)) => (n, Sort.Mod, s), letin_members)
    @ List.map(~f=((n, s)) => (n, Sort.Exp, s), exp_shapes)
    @ List.map(~f=((n, s)) => (n, Sort.Exp, s), CorpusUtil.edge_programs);
  let levels = ref(0);
  let unfinished = ref(0);
  List.iter(
    ~f=
      ((name, root, src)) =>
        switch (parse(~root, src)) {
        | None => fail(name ++ ": unparseable")
        | Some(seg) when !List.is_empty(Segment.incomplete_tiles_deep(seg)) =>
          incr(unfinished)
        | Some(seg) =>
          let rec same = (w: S.level, r: S.level) => {
            incr(levels);
            check(
              bool,
              name ++ ": the same spans",
              true,
              w.spans == r.spans && w.owner == r.owner && !r.cut,
            );
            Array.iteri(
              ~f=
                (k, _) =>
                  switch (
                    CorpusUtil.children(w, k),
                    CorpusUtil.children(r, k),
                  ) {
                  | (Some(w), Some(r)) => same(w, r)
                  | (None, None) => ()
                  | _ => fail(name ++ ": a child level in one division only")
                  },
              w.spans,
            );
          };
          same(S.top(~root, seg), S.top(~ends=Read, ~root, seg));
        },
    programs,
  );
  Stdlib.Printf.printf(
    "Read division: %d finished programs, %d levels alike; %d unfinished skipped\n",
    List.length(programs) - unfinished^,
    levels^,
    unfinished^,
  );
};

let tests = (
  "ItemSpans",
  [
    test_case("shapes", `Quick, shapes),
    test_case("let chains", `Quick, chains),
    test_case("spans, cores and lines", `Quick, direct),
    test_case("incomplete programs", `Quick, incomplete),
    test_case("memoized on pieces", `Quick, () =>
      memo(
        CorpusUtil.seg_of(
          ~root=Mod,
          "module M = { let x = 180; let y = x }; module N = { let z = 1 }; M.y",
        ),
      )
    ),
    test_case("memoized on pieces in a long program", `Slow, () =>
      memo(CorpusUtil.mega_seg(~root=Mod, "mega-1k.hz"))
    ),
    test_case("replace a right-hand side", `Quick, replacement),
    test_case("a literal can appear under the same ID", `Quick, literal_body),
    test_case("corpus", `Slow, corpus),
    test_case("Read: a finished program as written", `Slow, read_finished),
    test_case("one boundary after an unfinished member", `Quick, () =>
      List.iter(
        ["(x\ny", "case x\n1", "(x\nlet y ="],
        ~f=src => {
          let seg = Test_CompletionLaw.typed(~root=Mod, src);
          let lv = S.top(~ends=Read, ~root=Mod, seg);
          check(int, src, 2, Array.length(lv.spans));
          let (first, _) = String.lsplit2_exn(src, ~on='\n');
          check(
            string,
            "the first core stops before its separator",
            first,
            Printer.of_segment(
              ~holes="?",
              ~concave_holes="~",
              S.core(lv, 0),
            ),
          );
          let (_, last) = List.last_exn(S.keyed(lv));
          ignore(Segment.skel(~sort=Mod, last));
        },
      )
    ),
  ]
  @ any_program,
);
