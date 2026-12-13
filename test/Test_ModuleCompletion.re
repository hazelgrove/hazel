open Alcotest;
open Haz3lcore;
open Language;
open Poly;

/* completion in module members (CanonicalCompletion's member boundaries):
   an unfinished member ends at the next member line, as an unfinished
   definition does at the top level, and gets the `;` a definition gets
   its `in` from */

let settings = CoreSettings.on;

/* [a] applied as the editor applies it; a refused action leaves [z] */
let perform = (~root: Sort.t, z: Zipper.t, a: Action.t): Zipper.t => {
  let statics =
    CachedStatics.init_from_term(
      ~settings,
      ~is_dynamic_term=true,
      MakeTerm.from_zip_for_sem(z, ~root).term,
    );
  switch (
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
    )
  ) {
  | Ok(z) => z
  | Error(_) => z
  };
};

/* [src] read, with the caret at the end of its line [line] */
let at_line = (~root: Sort.t, src: string, line: string): Zipper.t => {
  let rec row = (k, ls) =>
    switch (ls) {
    | [] => fail("no line: " ++ line)
    | [l, ..._] when l == line => k
    | [_, ...ls] => row(k + 1, ls)
    };
  perform(
    ~root,
    Zipper.unzip(CorpusUtil.seg_of(~root, src)),
    Move(
      Point(
        {
          row: row(0, Stdlib.String.split_on_char('\n', src)),
          col: String.length(line),
        },
        None,
      ),
    ),
  );
};

/* the program after each key of a new line typed at [z] */
let type_line = (~root: Sort.t, z: Zipper.t, keys: string): list(Zipper.t) =>
  Stdlib.String.fold_left(
    ((z, acc), c) => {
      let z = perform(~root, z, Insert(String.make(1, c)));
      (z, [z, ...acc]);
    },
    (z, []),
    "\n" ++ keys,
  )
  |> snd
  |> List.rev;

let text = (z: Zipper.t): string =>
  Printer.of_segment(
    ~holes="?",
    ~concave_holes="~",
    Zipper.unselect_and_zip(~erase_buffer=true, z),
  );

/* ---- the Modules slide's shapes ---- */

let counter = "module Counter = {\n  let start = 0;\n  let next = start + 1;\n  let after = next + 1\n} in\nCounter.after";

/* a member that is a let chain, between plain members */
let chained = "module H = {\n  let x = 1;\n  let a = 1 in\n  let b = a + x in\n  a + b;\n  let z = 4\n} in\nH.z + H.x";

/* what each unfinished member reads as: completed on its own line, ended
   with its `;` (printing drops it), the members below it kept */
let sibling_keys = [
  ("`let q`", "let q", "let q = ?;"),
  ("`let q =` (finished, its definition empty)", "let q =", "let q = ?;"),
  ("a trailing operator", "let q = 1 +", "let q = 1 + ?;"),
  ("`fun x` missing `->`", "let q = fun x", "let q = fun x -> ?;"),
  (
    "`if` missing `else`",
    "let q = if true then 1",
    "let q = if true then 1 else ?;",
  ),
  (
    "`if` missing `then`",
    "let q = if true",
    "let q = if true then ? else ?;",
  ),
  (
    "`case` missing `end`",
    "let q = case 1 | 1 => 2",
    "let q = case 1 | 1 => 2 end;",
  ),
  ("`[` missing `]`", "let q = [1, 2", "let q = [1, 2];"),
  ("`type T` missing `=`", "type T", "type T = ?;"),
  ("`module N` missing `=`", "module N", "module N = ?;"),
  ("`test` missing `end`", "test 1 == 1", "test 1 == 1 end;"),
];

/* the completed program's third line: a member typed after Counter's
   first */
let completed_line = (z: Zipper.t): string =>
  switch (
    Stdlib.String.split_on_char(
      '\n',
      Printer.of_segment(
        ~holes="?",
        ~concave_holes="~",
        CanonicalCompletion.complete_items(
          ~sort=Exp,
          MakeTerm.semantic_source(z),
        ).
          completed_seg,
      ),
    )
  ) {
  | [_, _, line, ..._] => line
  | lines => String.concat(~sep=" / ", lines)
  };

let sibling = ((name, keys, expect), ()) => {
  let z0 = at_line(~root=Exp, counter, "  let start = 0;");
  let z = Util.ListUtil.last(type_line(~root=Exp, z0, keys));
  /* spacing aside: the printer glues synthesized delimiters */
  let squash = s =>
    String.concat(~sep="", Stdlib.String.split_on_char(' ', s));
  check(
    string,
    name ++ ": completed",
    squash(expect),
    squash(completed_line(z)),
  );
};

/* a new link typed into a let-chain member is the chain's: its open `in`
   takes the line below as its body, as at the top level */
let chain_link = () => {
  let z0 = at_line(~root=Exp, chained, "  let a = 1 in");
  let z = Util.ListUtil.last(type_line(~root=Exp, z0, "let c = 2"));
  let seg = MakeTerm.semantic_source(z);
  let done_ = CanonicalCompletion.complete_items(~sort=Exp, seg);
  check(
    bool,
    "the link's `in` synthesized, no `;`",
    true,
    List.length(done_.shard_records) == 1,
  );
};

/* ---- a member started on its module's `{` line counts as indented at
   the module's member level, where Enter indents its own-line members: a
   member line below, at-or-left of it, ends it as it ends a member on a
   line of its own, and a line indented past it continues it. The syntax
   parse's cut follows ---- */

let brace_line = (name, (root, src, lines), ()) => {
  let typed = src =>
    switch (CorpusUtil.typed_seg(~root, src)) {
    | Some(seg) => seg
    | None => fail("untypeable: " ++ src)
    };
  let seg = typed(src);
  let completed =
    Printer.of_segment(
      ~holes="?",
      ~concave_holes="~",
      CanonicalCompletion.complete_items(~sort=root, seg).completed_seg,
    );
  let squash = s =>
    String.concat(~sep="", Stdlib.String.split_on_char(' ', s));
  check(
    list(string),
    name ++ ": completed",
    lines,
    Util.ListUtil.take(
      List.length(lines),
      List.map(~f=squash, Stdlib.String.split_on_char('\n', completed)),
    ),
  );
  /* the member's slice in the syntax parse: its own lines */
  let top = ItemSpans.top(~ends=Read, ~root, seg);
  let members = Option.value_exn(ItemSpans.children(top, 0));
  check(
    int,
    name ++ ": the syntax parse's member ends with its lines",
    List.length(lines),
    List.length(
      Stdlib.String.split_on_char(
        '\n',
        String.strip(CorpusUtil.text_of(ItemSpans.slice(members, 0))),
      ),
    ),
  );
};

let brace_line_cases = [
  (
    "at a Mod root",
    (
      Sort.Mod,
      "module M = {let q = (1\n  let next = 1;\n  let after = 2\n};\nM.next",
      ["moduleM={letq=(1);"],
    ),
  ),
  (
    "in an expression",
    (
      Sort.Exp,
      "module M = {let q = (1\n  let next = 1;\n  let after = 2\n} in\nM.next",
      ["moduleM={letq=(1);"],
    ),
  ),
  (
    "a line past the member level continues it",
    (
      Sort.Mod,
      "module M = {let q = (1 +\n    2\n  let next = 1\n};\nM.next",
      ["moduleM={letq=(1+", "2);"],
    ),
  ),
  (
    "a line past its start column continues it",
    (
      Sort.Mod,
      "module M = {let q = (1 +\n               2\n  let next = 1\n};\nM.next",
      ["moduleM={letq=(1+", "2);"],
    ),
  ),
];

/* a nested module started on the outer `{` line, its `}` deleted: its
   members below, at its member level, stay its own, as when it starts a
   line of its own; the outer module's next member line ends it */
let brace_nested = () => {
  let root = Sort.Mod;
  let deleted = (src: string) => {
    let z0 = Zipper.unzip(CorpusUtil.seg_of(~root, src));
    switch (ModHarness.point_of(~off=3, src, "  };")) {
    | Some(pt) =>
      List.fold_left(
        ~f=perform(~root),
        ~init=z0,
        [
          Action.Move(Point(pt, None)),
          Action.Destruct(Local(Left, ByChar)),
        ],
      )
    | None => fail("no `}`")
    };
  };
  let on_brace =
    deleted(
      "module M = {module N = {let a = 1;\n    let b = 2\n  };\n  let c = 3\n};\nM.c",
    );
  /* N's `}` closes after b, before the `;` */
  let completed =
    Printer.of_segment(
      ~holes="?",
      ~concave_holes="~",
      CanonicalCompletion.complete_items(
        ~sort=root,
        MakeTerm.semantic_source(on_brace),
      ).
        completed_seg,
    );
  check(
    list(string),
    "completed",
    ["module M = {module N = {let a = 1;", "let b = 2}", ";", "let c = 3"],
    Util.ListUtil.take(
      4,
      List.map(
        ~f=String.strip,
        Stdlib.String.split_on_char('\n', completed),
      ),
    ),
  );
  /* the syntax parse cuts M's members alike: N through its `;`, then c */
  let top =
    ItemSpans.top(~ends=Read, ~root, Zipper.unselect_and_zip(on_brace));
  let members = Option.value_exn(ItemSpans.children(top, 0));
  check(
    list(string),
    "the syntax parse's members",
    ["module N = {let a = 1; let b = 2 ;", "let c = 3"],
    List.map(
      ~f=
        s =>
          String.concat(
            ~sep=" ",
            List.filter(
              ~f=l => !String.equal(l, ""),
              List.map(
                ~f=String.strip,
                Stdlib.String.split_on_char('\n', CorpusUtil.text_of(s)),
              ),
            ),
          ),
      ItemSpans.slices(members),
    ),
  );
};

/* a module's members at a Mod root */
let counter_members = "let start = 0;\nlet next = start + 1;\nlet after = next + 1";

/* ---- deletion round-trips: each delimiter of a member, deleted as the
   editor deletes it, completes back to the program ---- */

let rec tokens = (seg: Segment.t): list(string) =>
  List.concat_map(
    ~f=
      (p: Piece.t) =>
        switch (p) {
        | Secondary(_)
        | Grout(_)
        | Projector(_) => []
        | Tile(t) =>
          let rec weave = (ls, chs) =>
            switch (ls, chs) {
            | ([], _) => []
            | ([l, ...ls], []) => [l, ...weave(ls, [])]
            | ([l, ...ls], [c, ...chs]) =>
              [l, ...tokens(c)] @ weave(ls, chs)
            };
          weave(Tile.effective_label(t), t.children);
        },
    seg,
  );

/* every shard of every multi-token tile: its token and the point after
   it */
let targets = (syntax: CachedSyntax.t): list((Token.t, Util.Point.t)) => {
  let acc = ref([]);
  let rec walk = (sg: Segment.t) =>
    List.iter(
      ~f=
        (p: Piece.t) =>
          switch (p) {
          | Tile(t) =>
            List.iter(~f=walk, t.children);
            if (Tile.arity(t) > 1) {
              switch (Measured.find_shards(~msg="sweep", t, syntax.measured)) {
              | shards =>
                List.iter(
                  ~f=
                    ((i, m: Measured.measurement)) =>
                      acc := [(Tile.token(t, i), m.last), ...acc^],
                  shards,
                )
              | exception _ => ()
              };
            };
          | _ => ()
          },
      sg,
    );
  walk(syntax.segment);
  List.rev(acc^);
};

/* the deletion left the original tokens less the deleted one (or its
   prefix): else the edit itself merged tokens, which no completion of
   the visible state can undo */
let evidence_intact =
    (~replacement: option(string), original, mutated, tok): bool => {
  let rec go = (pre, rest) =>
    switch (rest) {
    | [] => false
    | [x, ...tl] =>
      x == tok
      && List.rev_append(
           pre,
           switch (replacement) {
           | None => tl
           | Some(r) => [r, ...tl]
           },
         )
      == mutated
      || go([x, ...pre], tl)
    };
  go([], original);
};

type outcome = {
  restored: int,
  destroyed: int,
  total: int,
  misses: list(string),
};

/* delete each delimiter (whole, or ~prefix_only its last char), complete
   at the root as statics reads it, compare tokens */
let sweep = (~root: Sort.t, ~prefix_only=false, seg: Segment.t): outcome => {
  let settings = Test_Editing.default_settings;
  let z0 = Zipper.unzip(seg);
  let syntax = CachedSyntax.init(~root, z0);
  let original = tokens(seg);
  let act = (z, a) =>
    Option.bind(z, ~f=z =>
      switch (
        Perform.go(
          ~settings,
          ~statics=CachedStatics.empty,
          ~syntax,
          ~root,
          a,
          {
            zipper: z,
            col_target: None,
          },
        )
      ) {
      | Ok(z) => Some(z)
      | Error(_) => None
      | exception _ => None
      }
    );
  targets(syntax)
  |> List.filter(~f=((tok, _)) => !prefix_only || Token.length(tok) > 1)
  |> List.fold_left(
       ~f=
         (o, (tok, pt: Util.Point.t)) => {
           let k = prefix_only ? 1 : Token.length(tok);
           let acts =
             [Action.Move(Point(pt, None))]
             @ List.init(k, ~f=_ => Action.Destruct(Local(Left, ByChar)));
           let where =
             Stdlib.Printf.sprintf("%s at %d:%d", tok, pt.row, pt.col);
           switch (List.fold_left(~f=act, ~init=Some(z0), acts)) {
           | None => {
               ...o,
               total: o.total + 1,
               misses: ["INAPPLICABLE " ++ where, ...o.misses],
             }
           | Some(z) =>
             let seg = MakeTerm.semantic_source(z);
             let replacement =
               prefix_only
                 ? Some(
                     String.sub(tok, ~pos=0, ~len=Token.length(tok) - 1),
                   )
                 : None;
             if (!evidence_intact(~replacement, original, tokens(seg), tok)) {
               {
                 ...o,
                 destroyed: o.destroyed + 1,
                 total: o.total + 1,
               };
             } else {
               let got =
                 tokens(
                   CanonicalCompletion.complete_items(~sort=root, seg).
                     completed_seg,
                 );
               got == original
                 ? {
                   ...o,
                   restored: o.restored + 1,
                   total: o.total + 1,
                 }
                 : {
                   ...o,
                   total: o.total + 1,
                   misses: ["MISS " ++ where, ...o.misses],
                 };
             };
           };
         },
       ~init={
         restored: 0,
         destroyed: 0,
         total: 0,
         misses: [],
       },
     );
};

let show = (o: outcome) =>
  Stdlib.Printf.sprintf("%d/%d/%d", o.restored, o.destroyed, o.total);

/* every delimiter kind a member holds */
let kinds = "module M = {\n  type T = Int;\n  let f = fun x -> x + 1;\n  let g = if true then 1 else 2;\n  let h = (1, 2);\n  let l = [1, 2];\n  test 1 == 1 end;\n  let c = case 1 | 1 => 2 | _ => 3 end;\n  module N = {\n    let a = 1;\n    let b = 2\n  };\n  let k = let a = 1 in a + 1;\n  let a = 1 in\n  let b = a + 2 in\n  a + b;\n  let z = 0\n} in\nM.z";

let kinds_members = "type T = Int;\nlet f = fun x -> x + 1;\nlet g = if true then 1 else 2;\nlet h = (1, 2);\nlet l = [1, 2];\ntest 1 == 1 end;\nlet c = case 1 | 1 => 2 | _ => 3 end;\nmodule N = {\n  let a = 1;\n  let b = 2\n};\nlet k = let a = 1 in a + 1;\nlet a = 1 in\nlet b = a + 2 in\na + b;\nlet z = 0";

/* a module laid out as the standard library's are: multi-line members,
   blank lines between them, comments */
let option_shaped = "module Option = {\n  # the type #\n  type t = None + Some(?);\n\n  let map : (Option, ? -> ?) -> ? = fun (opt, f) ->\n    case opt\n    | None => None\n    | Some(x) => Some(f(x))\n    end;\n\n  let to_list : Option -> [?] = fun opt ->\n    if Option.is_none(opt) then [] else [1]\n};\nOption.to_list(None)";

/* the same definitions as a let-in chain: the control */
let option_chain = "# the type #\ntype t = None + Some(?) in\n\nlet map : (Option, ? -> ?) -> ? = fun (opt, f) ->\n  case opt\n  | None => None\n  | Some(x) => Some(f(x))\n  end in\n\nlet to_list : Option -> [?] = fun opt ->\n  if Option.is_none(opt) then [] else [1] in\nto_list(None)";

let option_members = "# the type #\ntype t = None + Some(?);\n\nlet map : (Option, ? -> ?) -> ? = fun (opt, f) ->\n  case opt\n  | None => None\n  | Some(x) => Some(f(x))\n  end;\n\nlet to_list : Option -> [?] = fun opt ->\n  if Option.is_none(opt) then [] else [1]";

/* (name, root, program, full, prefix): restored/destroyed/total, pinned.
   `kinds` misses `h`'s `=`: `let h (1, 2)` reads as an ap-pattern, as at
   the top level (CompletionScoreboard's tuple-list). Under Modules II it
   also misses the `in` of the let-chain member's first link: `let a = 1`
   is a finished member form, so completion parts it from `let b …` with a
   member separator instead of restoring the `in`. The library-style
   module misses what its let-in control misses (a type annotation's `(`,
   `)` or `[`, and `typ` for `type`): general, not member structure */
let round_trip_pins = [
  ("in a module", Sort.Exp, kinds, "53/0/55", "29/0/30"),
  ("at a Mod root", Sort.Mod, kinds_members, "48/0/50", "27/0/28"),
  (
    "in a library-style module",
    Sort.Mod,
    option_shaped,
    "33/6/43",
    "14/0/15",
  ),
  ("library-style members", Sort.Mod, option_members, "28/5/37", "13/0/14"),
  (
    "library-style let-in control",
    Sort.Exp,
    option_chain,
    "32/6/42",
    "16/0/17",
  ),
];

/* a member's deleted `case` restores inside its definition, as a let-in
   definition's does: multi-line exactly; on one line at the definition's
   start, never before the member's `let` */
let case_deleted = ((name, src, at, expect), ()) => {
  let root = Sort.Mod;
  let z0 = Zipper.unzip(CorpusUtil.seg_of(~root, src));
  let z =
    List.fold_left(
      ~f=perform(~root),
      ~init=z0,
      [Action.Move(Point(at, None))]
      @ List.init(4, ~f=_ => Action.Destruct(Local(Left, ByChar))),
    );
  let got =
    Printer.of_segment(
      ~holes="?",
      ~concave_holes="~",
      CanonicalCompletion.complete_items(
        ~sort=root,
        MakeTerm.semantic_source(z),
      ).
        completed_seg,
    );
  let squash = s =>
    String.concat(~sep="", Stdlib.String.split_on_char(' ', s))
    |> Stdlib.String.split_on_char('\n')
    |> String.concat(~sep="");
  check(string, name, squash(expect), squash(got));
};

let round_trip = ((name, root, src, full, prefix), ()) => {
  let seg = CorpusUtil.seg_of(~root, src);
  let f = sweep(~root, seg);
  let p = sweep(~root, ~prefix_only=true, seg);
  List.iter(~f=print_endline, List.rev(f.misses) @ List.rev(p.misses));
  print_endline(
    Stdlib.Printf.sprintf(
      "SCORE %s: full %s, prefix %s",
      name,
      show(f),
      show(p),
    ),
  );
  check(
    string,
    name,
    Stdlib.Printf.sprintf("full %s, prefix %s", full, prefix),
    Stdlib.Printf.sprintf("full %s, prefix %s", show(f), show(p)),
  );
};

/* ---- a finished level reads as written: layout never ends a finished
   member, as it never ends a finished definition at the top level ---- */

let as_written = [
  (
    "a definition on the line below, at the member's indentation",
    Sort.Exp,
    "module M = {\n  let f =\n  fun x -> x;\n  let g = f(1)\n} in\nM.g",
  ),
  ("an operator ending a line", Sort.Mod, "let total = 1 +\n2;\ntotal"),
  (
    "a sum type's variants below it",
    Sort.Mod,
    "type T =\n+ A\n+ B;\nlet t : T = A;\nt",
  ),
  /* MenhirFuzz's case: the fuzz broke the line before the sum's `+` */
  (
    "a sum, its line broken, ending a module",
    Sort.Exp,
    "let m = ({ type U = (); type V =\n+ Gx }) in [1]",
  ),
];

let reads_as_written = ((name, root, src), ()) => {
  let seg = CorpusUtil.seg_of(~root, src);
  let done_ = CanonicalCompletion.complete_items(~sort=root, seg);
  let print = Printer.of_segment(~holes="?", ~concave_holes="~");
  check(
    int,
    name ++ ": nothing synthesized",
    0,
    List.length(done_.shard_records),
  );
  check(
    string,
    name ++ ": as written",
    print(seg),
    print(done_.completed_seg),
  );
  if (Sort.equal(root, Sort.Exp)) {
    check(
      bool,
      name ++ ": MakeTerm agrees with Menhir",
      true,
      switch (
        Test_MenhirFuzz.make_term_parse(src),
        Test_MenhirFuzz.menhir_parse(src),
      ) {
      | (Some(mk), Some(mh)) => Test_MenhirFuzz.equal_terms(mk, mh)
      | _ => false
      },
    );
  };
};

/* ---- the chips read as semantics does: the display's completion reads
   a program's top level at its root, members an unclosed module literal
   spills into it aside ---- */

let display_cases = [
  (
    "a module typed into a let-in chain",
    Sort.Exp,
    "let start = 0 in\nlet next = start + 1 in\nnext",
    "let start = 0 in",
    "module N = { let z = 2 } in",
  ),
  (
    "a member typed at a Mod root",
    Sort.Mod,
    counter_members,
    "let start = 0;",
    "let q = (1 + 2",
  ),
  (
    "a module typed at a Mod root",
    Sort.Mod,
    counter_members,
    "let start = 0;",
    "module N = { let z = 2 };",
  ),
];

let display_agrees = ((name, root, src, after, keys), ()) =>
  List.iteri(
    ~f=
      (k, z) => {
        let source = MakeTerm.semantic_source(z);
        check(
          list(string),
          Stdlib.Printf.sprintf("%s, key %d (%S)", name, k, text(z)),
          tokens(fst(MakeTerm.semantic_segment(~root, source))),
          tokens(
            CanonicalCompletion.for_editor(~root, source).completed_seg,
          ),
        );
      },
    type_line(~root, at_line(~root, src, after), keys),
  );

/* the caret's chips, as the quiver draws them, at the end of [line]: read
   at the editor's [root], which the code alone doesn't tell when the top
   holds no member-level tile */
let chips_after = ((root, src, line, expect), ()) =>
  check(
    string,
    Sort.show(root) ++ ": " ++ String.escaped(src),
    expect,
    CompletionQuery.chips_at_caret(~root, at_line(~root, src, line))
    |> List.map(~f=(i: CanonicalCompletion.insertion) =>
         String.concat(
           ~sep=" ",
           List.map(
             ~f=(d: CanonicalCompletion.delimiter_info) => d.text,
             i.delimiters,
           ),
         )
       )
    |> String.concat(~sep=" | "),
  );

let chip_cases = [
  (Sort.Mod, "f(1\nlet y = 2", "f(1", ") ;"),
  (Sort.Exp, "f(1\nlet y = 2", "f(1", ")"),
  (Sort.Mod, "test 1 ==\nlet y = 2", "test 1 ==", "end ;"),
];

/* ---- the corpus sweep, behind HAZEL_COMPLETION_SWEEP=1 (minutes):
   every delimiter of mega-mod-1k, the Modules slide and mega-1k ---- */

let corpus_sweep = () =>
  if (Stdlib.Sys.getenv_opt("HAZEL_COMPLETION_SWEEP") == Some("1")) {
    let slide =
      switch (
        CorpusUtil.read_file("hazel-programs/docs/reference/modules.hz"),
        CorpusUtil.read_file("../hazel-programs/docs/reference/modules.hz"),
      ) {
      | (Some(s), _)
      | (None, Some(s)) => s
      | (None, None) => fail("no Modules slide")
      };
    List.iter(
      ~f=
        ((name, root, seg)) => {
          let f = sweep(~root, seg);
          let p = sweep(~root, ~prefix_only=true, seg);
          List.iter(
            ~f=m => print_endline(name ++ " " ++ m),
            List.rev(f.misses) @ List.rev(p.misses),
          );
          print_endline(
            Stdlib.Printf.sprintf(
              "SWEEP %s: full %s, prefix %s",
              name,
              show(f),
              show(p),
            ),
          );
        },
      [
        (
          "mega-mod-1k",
          Sort.Mod,
          CorpusUtil.mega_seg(~root=Mod, "mega-mod-1k.hz"),
        ),
        ("modules slide", Sort.Exp, CorpusUtil.seg_of(slide)),
        ("mega-1k", Sort.Exp, CorpusUtil.mega_seg("mega-1k.hz")),
      ],
    );
  };

/* ---- a member head typed at a member line after a member that isn't
   open on the right starts a member, as after the member's `;`: the
   missing `;` is the grout deleting one leaves, and nothing is
   synthesized ---- */

let counter_unfinished = "module Counter = {\n  let start = 0;\n  let next = (start + 1\n  let after = next + 1\n} in\nCounter.after";

/* a signature's members: `let` and `module` head a member only there */
let sig_counter = "module M : {\n  let x : Int\n} = {\n  let x = 1\n} in\nM.x";

/* the last sig member ends in a pattern (an unannotated `let`) or a
   module pattern's signature (a `module`), not a type */
let sig_unannotated = "module M : {\n  let x\n} = {\n  let x = 1\n} in\nM.x";
let sig_module = "module M : {\n  module N : {}\n} = {\n  module N = {}\n} in\n1";

/* a member head typed (a prefix of a keyword, `t` of `type`, starts a
   member as any variable does): the last state has [synth] shards
   synthesized (an unfinished member's), and the line [marked] holding the
   missing `;`'s grout */
let member_head = ((name, root, src, after, keys, synth, marked), ()) => {
  let z0 = at_line(~root, src, after);
  let z = Util.ListUtil.last(type_line(~root, z0, keys));
  check(
    int,
    name ++ ": synthesized",
    synth,
    List.length(
      CanonicalCompletion.complete_items(
        ~sort=root,
        MakeTerm.semantic_source(z),
      ).
        shard_records,
    ),
  );
  check(
    bool,
    name ++ ": the missing `;` marked",
    true,
    List.mem(
      List.map(~f=String.strip, Stdlib.String.split_on_char('\n', text(z))),
      marked,
      ~equal=Poly.equal,
    ),
  );
};

/* remold ignores layout: a sig `let` typed on the same line as a sig
   member, with no `;` between, also starts a member, as after a `;` */
let sig_member_same_line = () => {
  let z0 = at_line(~root=Sort.Exp, sig_counter, "  let x : Int");
  let z =
    Stdlib.String.fold_left(
      (z, c) => perform(~root=Sort.Exp, z, Insert(String.make(1, c))),
      z0,
      " let y : Int",
    );
  check(
    bool,
    "the missing `;` marked between the members",
    true,
    List.mem(
      List.map(~f=String.strip, Stdlib.String.split_on_char('\n', text(z))),
      "let x : Int ~let y : Int",
      ~equal=Poly.equal,
    ),
  );
};

let member_head_cases = [
  (
    "`let` after the last member",
    Sort.Exp,
    counter,
    "  let after = next + 1",
    "let z = 1",
    0,
    "~let z = 1",
  ),
  (
    "`let` after the last member at a Mod root",
    Sort.Mod,
    counter_members,
    "let after = next + 1",
    "let z = 1",
    0,
    "~let z = 1",
  ),
  (
    "`type` after the last member",
    Sort.Exp,
    counter,
    "  let after = next + 1",
    "type T = Int",
    0,
    "~type T = Int",
  ),
  (
    "`module` after the last member",
    Sort.Exp,
    counter,
    "  let after = next + 1",
    "module N = {}",
    0,
    "~module N = {}",
  ),
  (
    "a sig `let` after the last sig member",
    Sort.Exp,
    sig_counter,
    "  let x : Int",
    "let y : Int",
    0,
    "~let y : Int",
  ),
  (
    "a sig `module` after the last sig member",
    Sort.Exp,
    sig_counter,
    "  let x : Int",
    "module N : {}",
    0,
    "~module N : {}",
  ),
  (
    "a sig `let` after an unannotated sig `let`",
    Sort.Exp,
    sig_unannotated,
    "  let x",
    "let y : Int",
    0,
    "~let y : Int",
  ),
  (
    "a sig `let` after a sig `module`",
    Sort.Exp,
    sig_module,
    "  module N : {}",
    "let y : Int",
    0,
    "~let y : Int",
  ),
  /* the unfinished member gets its `)` and `;`; z and after are apart by
     the missing `;`'s grout */
  (
    "`let` between members, after an unfinished one",
    Sort.Exp,
    counter_unfinished,
    "  let next = (start + 1",
    "let z = 1",
    2,
    "~let z = 1~",
  ),
];

/* ---- a mid-form keyword's prefix at a member line, no form above
   expecting the keyword, starts a member as `l` does. An operator there,
   or the keyword a form above expects, still continues the line above
   ---- */

let lines = (z: Zipper.t): list(string) =>
  List.map(~f=String.strip, Stdlib.String.split_on_char('\n', text(z)));

let keyword_prefix = ((name, root, src, after), ()) => {
  let zs = type_line(~root, at_line(~root, src, after), "test 1 == 1 end");
  /* the line reads as after a missing `;`, as `l` there does */
  List.iter(
    ~f=
      k =>
        check(
          bool,
          Stdlib.Printf.sprintf(
            "%s: %S starts its own line",
            name,
            String.sub("test", ~pos=0, ~len=k),
          ),
          true,
          List.mem(
            lines(List.nth_exn(zs, k)),
            "~" ++ String.sub("test", ~pos=0, ~len=k),
            ~equal=Poly.equal,
          ),
        ),
    [1, 2, 3],
  );
};

let keyword_prefix_cases = [
  ("a module's last member", Sort.Exp, counter, "  let after = next + 1"),
  (
    "the last member at a Mod root",
    Sort.Mod,
    counter_members,
    "let after = next + 1",
  ),
];

/* what continues the line above joins its member at every key: no line
   reads as after a missing `;` */
let continues = ((name, root, src, after, keys), ()) => {
  let zs = type_line(~root, at_line(~root, src, after), keys);
  List.iteri(
    ~f=
      (k, z) =>
        check(
          list(string),
          Stdlib.Printf.sprintf(
            "%s, key %d (%S): no new member",
            name,
            k,
            text(z),
          ),
          [],
          List.filter(
            ~f=l => String.length(l) > 0 && Char.equal(l.[0], '~'),
            lines(z),
          ),
        ),
    zs,
  );
};

let continues_cases = [
  ("an operator", Sort.Exp, counter, "  let after = next + 1", "+ 2"),
  (
    "an operator at a Mod root",
    Sort.Mod,
    counter_members,
    "let after = next + 1",
    "+ 2",
  ),
  (
    "`then` and `else` at a Mod root",
    Sort.Mod,
    "let a = 1;\nlet x = if a == 1",
    "let x = if a == 1",
    "then 2\nelse 3;",
  ),
  (
    "`then` and `else` in a module",
    Sort.Exp,
    "module M = {\n  let a = 1;\n  let x = if a == 1\n} in\nM.x",
    "  let x = if a == 1",
    "then 2\nelse 3",
  ),
];

/* a line indented past the member continues it: the `let` there is an
   expression's, its `in` synthesized, no member */
let member_head_deeper = () => {
  let z0 = at_line(~root=Exp, counter, "  let after = next + 1");
  let z = Util.ListUtil.last(type_line(~root=Exp, z0, "  let z = 1"));
  check(
    bool,
    "its `in` synthesized",
    true,
    CanonicalCompletion.complete_items(
      ~sort=Exp,
      MakeTerm.semantic_source(z),
    ).
      shard_records
    != [],
  );
};

/* ---- a module typed whose `}` isn't typed yet: Enter starts each line of
   its body at its member level, nested modules included, so a member
   typed there is its own; completion closes it after its last member, and
   the members below stay outside. A literal is typed into: the text
   parser would pair its `}` with the unclosed `{` ---- */

/* [keys] typed at [z] */
let typed = (~root: Sort.t, z: Zipper.t, keys: string): Zipper.t =>
  Stdlib.String.fold_left(
    (z, c) => perform(~root, z, Insert(String.make(1, c))),
    z,
    keys,
  );

/* the caret's column */
let caret_col = (z: Zipper.t): int => {
  let printed =
    Printer.of_zipper(~holes="?", ~concave_holes="~", ~caret="¦", z);
  let line =
    List.find_exn(
      ~f=l => CorpusUtil.contains("¦", l),
      Stdlib.String.split_on_char('\n', printed),
    );
  Str.search_forward(Str.regexp_string("¦"), line, 0);
};

let counter_mod = ModHarness.counter_mod;

let unclosed_enter_cases = [
  /* name, root, program, the line typed after, keys, the caret's column */
  (
    "in a literal",
    Sort.Exp,
    counter,
    "  let start = 0;",
    "\nmodule N = {\nlet a = 1\n",
    4,
  ),
  (
    "in a literal at a Mod root",
    Sort.Mod,
    counter_mod,
    "  let start = 0;",
    "\nmodule N = {\nlet a = 1\n",
    4,
  ),
  (
    "nested, in a literal",
    Sort.Exp,
    counter,
    "  let start = 0;",
    "\nmodule N = {\nmodule O = {\nlet a = 1\n",
    6,
  ),
  (
    "after a blank line, in a literal",
    Sort.Exp,
    counter,
    "  let start = 0;",
    "\nmodule N = {\nlet a = 1\n\n",
    4,
  ),
];

let unclosed_enter = ((name, root, src, after, keys, col), ()) =>
  check(
    int,
    name,
    col,
    caret_col(typed(~root, at_line(~root, src, after), keys)),
  );

/* [n] lines of [text] from the one starting `module N` */
let n_lines = (n: int, text: string): list(string) => {
  let rec from = ls =>
    switch (ls) {
    | [] => []
    | [l, ..._] when CorpusUtil.contains("module N", l) =>
      Util.ListUtil.take(n, ls)
    | [_, ...ls] => from(ls)
    };
  from(Stdlib.String.split_on_char('\n', text));
};

let unclosed_flow = ((name, root, at, keys, lines, completed), ()) => {
  let z =
    typed(
      ~root,
      switch (at) {
      | None => Zipper.init()
      | Some((src, after)) => at_line(~root, src, after)
      },
      keys,
    );
  check(
    list(string),
    name ++ ": typed",
    lines,
    n_lines(List.length(lines), text(z)),
  );
  check(
    list(string),
    name ++ ": completed",
    completed,
    n_lines(
      List.length(completed),
      Printer.of_segment(
        ~holes="?",
        ~concave_holes="~",
        CanonicalCompletion.complete_items(
          ~sort=root,
          MakeTerm.semantic_source(z),
        ).
          completed_seg,
      ),
    ),
  );
};

let unclosed_flow_cases = [
  /* name, root, the program and the line typed after (none: an empty
     editor), keys; then N's lines as typed, N completed */
  (
    "at a Mod root",
    Sort.Mod,
    None,
    "module N = {\nlet a = 1\nlet b = 2;",
    ["module N = {", "  let a = 1", "  ~let b = 2;?"],
    ["module N = {", "  let a = 1", "  ~let b = 2;?}"],
  ),
  (
    "at a Mod root, members below",
    Sort.Mod,
    Some((counter_members, "let start = 0;")),
    "\nmodule N = {\nlet a = 1\nlet b = 2;",
    ["module N = {", "  let a = 1", "  ~let b = 2;", "let next = start + 1;"],
    [
      "module N = {",
      "  let a = 1",
      "  ~let b = 2};",
      "let next = start + 1;",
    ],
  ),
  (
    "in a literal",
    Sort.Exp,
    Some((counter, "  let start = 0;")),
    "\nmodule N = {\nlet a = 1\nlet b = 2;",
    [
      "  module N = {",
      "    let a = 1",
      "    ~let b = 2;",
      "  let next = start + 1;",
    ],
    [
      "  module N = {",
      "    let a = 1",
      "    ~let b = 2};",
      "  let next = start + 1;",
    ],
  ),
  (
    "in a literal at a Mod root",
    Sort.Mod,
    Some((counter_mod, "  let start = 0;")),
    "\nmodule N = {\nlet a = 1\nlet b = 2;",
    [
      "  module N = {",
      "    let a = 1",
      "    ~let b = 2;",
      "  let next = start + 1;",
    ],
    [
      "  module N = {",
      "    let a = 1",
      "    ~let b = 2};",
      "  let next = start + 1;",
    ],
  ),
  (
    "a blank line between members",
    Sort.Mod,
    None,
    "module N = {\nlet a = 1;\n\nlet b = 2;",
    ["module N = {", "  let a = 1;", "  ", "  let b = 2;?"],
    ["module N = {", "  let a = 1;", "  ", "  let b = 2;?}"],
  ),
  (
    "a blank line between members, in a literal",
    Sort.Exp,
    Some((counter, "  let start = 0;")),
    "\nmodule N = {\nlet a = 1;\n\nlet b = 2;",
    [
      "  module N = {",
      "    let a = 1;",
      "    ",
      "    let b = 2;",
      "  let next = start + 1;",
    ],
    [
      "  module N = {",
      "    let a = 1;",
      "    ",
      "    let b = 2};",
      "  let next = start + 1;",
    ],
  ),
  /* a member's `;` already put the line after it at the member level */
  (
    "`;` after each member",
    Sort.Mod,
    None,
    "module N = {\nlet a = 1;\nlet b = 2;",
    ["module N = {", "  let a = 1;", "  let b = 2;?"],
    ["module N = {", "  let a = 1;", "  let b = 2;?}"],
  ),
  (
    "`;` after each member, in a literal",
    Sort.Exp,
    Some((counter, "  let start = 0;")),
    "\nmodule N = {\nlet a = 1;\nlet b = 2;",
    [
      "  module N = {",
      "    let a = 1;",
      "    let b = 2;",
      "  let next = start + 1;",
    ],
    [
      "  module N = {",
      "    let a = 1;",
      "    let b = 2};",
      "  let next = start + 1;",
    ],
  ),
];

/* Format reads N's end as completion does: the members below stay outside
   it, and the literal's `}` at its braces */
let unclosed_format = () => {
  let root = Sort.Exp;
  let z =
    typed(
      ~root,
      at_line(~root, counter, "  let start = 0;"),
      "\nmodule N = {\nlet a = 1;\nlet b = 2;",
    );
  let formatted = perform(~root, z, Format(Indent));
  check(string, "formatted", text(z), text(formatted));
};

/* ---- what reads a fresh line's keyword prefix, and the sort a non-member
   head takes at a member line ---- */

/* each tile of [seg], outermost first, with its children's */
let rec all_tiles = (seg: Segment.t): list(Tile.t) =>
  List.concat_map(
    ~f=
      (p: Piece.t) =>
        switch (p) {
        | Tile(t) => [t, ...List.concat_map(~f=all_tiles, t.children)]
        | _ => []
        },
    seg,
  );

let tile_labeled = (z: Zipper.t, label: Label.t): Tile.t =>
  switch (
    List.find(
      ~f=(t: Tile.t) => Label.equal(Tile.label(t), label),
      all_tiles(Zipper.unselect_and_zip(z)),
    )
  ) {
  | Some(t) => t
  | None => fail("no tile " ++ String.concat(~sep=" ", label))
  };

/* a prefix of the keyword its parent still owes (`th` above a missing
   `then`, before a typed `else`) is not pinned as an operand: it reads
   on, as the keyword's prefix; with nothing owed, it starts its line */
let owed_prefix = () => {
  let root = Sort.Exp;
  let typed = (src, after) =>
    Util.ListUtil.last(type_line(~root, at_line(~root, src, after), "th"));
  let owed = typed("let c = true in\nif c\nelse 2", "if c");
  check(
    bool,
    "owed: `th` is `then`'s prefix",
    true,
    tile_labeled(owed, ["th"]).form == TokInfix("th"),
  );
  check(
    list(string),
    "owed: no line starts after a missing delimiter",
    [],
    List.filter(~f=l => String.length(l) > 0 && l.[0] == '~', lines(owed)),
  );
  let paid = typed("let c = true in\nif c then 1\nelse 2", "if c then 1");
  check(
    bool,
    "nothing owed: `th` an operand",
    true,
    tile_labeled(paid, ["th"]).form == Tok("th"),
  );
  check(
    bool,
    "nothing owed: `th` starts its line",
    true,
    List.mem(lines(paid), "~th", ~equal=Poly.equal),
  );
};

/* an expression form typed at a member line after a `type` member, which
   has no Mod form, is an Exp item of the module, not part of the type */
let exp_after_type = ((name, keys, label), ()) => {
  let root = Sort.Exp;
  let z =
    Util.ListUtil.last(
      type_line(
        ~root,
        at_line(
          ~root,
          "module M = {\n  type T = Int\n} in\nM",
          "  type T = Int",
        ),
        keys,
      ),
    );
  check(
    bool,
    name ++ ": Exp",
    true,
    Sort.equal(tile_labeled(z, label).sort, Sort.Exp),
  );
  check(
    bool,
    name ++ ": the type ends at its line",
    true,
    Sort.equal(tile_labeled(z, ["Int"]).sort, Sort.Typ),
  );
};

let exp_after_type_cases = [
  ("`fun`", "fun x -> x", ["fun", "->"]),
  ("`if`", "if true then 1 else 2", ["if", "then", "else"]),
];

/* in a module whose `}` isn't typed, each prefix of `type` starts its own
   line, as at a closed module's member line, and `type` a member */
let unclosed_keyword_prefix = () => {
  let root = Sort.Exp;
  let zs =
    type_line(
      ~root,
      at_line(
        ~root,
        "module M = {\n  let a = 1;\n  let b = 2",
        "  let b = 2",
      ),
      "type T = Int",
    );
  List.iter(
    ~f=
      k =>
        check(
          bool,
          Stdlib.Printf.sprintf(
            "%S starts its own line",
            String.sub("type", ~pos=0, ~len=k),
          ),
          true,
          List.mem(
            lines(List.nth_exn(zs, k)),
            "~" ++ String.sub("type", ~pos=0, ~len=k),
            ~equal=Poly.equal,
          ),
        ),
    [1, 2, 3],
  );
  let t = tile_labeled(Util.ListUtil.last(zs), ["type", "="]);
  check(bool, "`type` a member", true, Sort.equal(t.sort, Sort.Mod));
};

/* ---- a member typed at the outer level, below the `;`-less member of a
   module whose `}` isn't typed (Enter, then a dedent): the member line
   ends the module, through the grout its missing `;` leaves, so the
   syntax reads every part alone. Each key keeps every tile in the
   editor's syntax, with no whole parse, and the editor's view renders
   ---- */

/* the code view and decorations of an editor at [z] */
let render = (~root: Sort.t, z: Zipper.t): unit => {
  let globals = Web.Globals.Model.init();
  let statics =
    CachedStatics.init(
      ~settings,
      ~stitch=Fn.id,
      ~is_dynamic_term=false,
      ~root,
      z,
    );
  let model =
    Web.CodeWithStatics.Model.mk(~statics, Editor.Model.mk(~root, z));
  ignore(Web.CodeWithStatics.View.view(~globals, model));
  ignore(
    Web.CodeEditable.View.deco(
      ~root,
      ~syntax=model.editor.syntax,
      ~info_map=statics.info_map,
      ~globals,
      z,
    ),
  );
};

/* [z]'s tiles its syntax lacks */
let unparsed = (syntax: CachedSyntax.t, z: Zipper.t): list(string) =>
  List.filter_map(
    ~f=
      (t: Tile.t) =>
        Id.Map.mem(syntax.terms, t.id)
          ? None : Some(String.concat(~sep=" ", Tile.label(t))),
    all_tiles(Zipper.unselect_and_zip(z)),
  );

let outer_member_cases = [
  /* name, root, program, the line typed after */
  ("in a literal", Sort.Exp, counter, "  let start = 0;"),
  ("in a literal at a Mod root", Sort.Mod, counter_mod, "  let start = 0;"),
  ("at a Mod root", Sort.Mod, counter_members, "let start = 0;"),
];

let outer_member = ((name, root, src, after), ()) => {
  let z =
    perform(
      ~root,
      typed(
        ~root,
        at_line(~root, src, after),
        "\nmodule N = {\nlet a = 1\n",
      ),
      AdjustIndent(Left, Always),
    );
  ignore(
    List.fold_left(
      ~f=
        ((z, keys), c) => {
          let z = perform(~root, z, Insert(c));
          let keys = keys ++ c;
          let fell = MakeTerm.Incr.fell_back^;
          let syntax = CachedSyntax.init(~root, z);
          check(
            list(string),
            name ++ ", " ++ keys ++ ": every tile parsed",
            [],
            unparsed(syntax, z),
          );
          check(
            int,
            name ++ ", " ++ keys ++ ": no whole parse",
            fell,
            MakeTerm.Incr.fell_back^,
          );
          render(~root, z);
          (z, keys);
        },
      ~init=(z, ""),
      List.map(~f=String.make(1), String.to_list("let b = 2;")),
    ),
  );
};

/* a decoration of a tile the syntax lacks draws nothing */
let arms_without_term = () => {
  let root = Sort.Exp;
  let z = at_line(~root, counter, "  let next = start + 1;");
  let syntax = CachedSyntax.init(~root, z);
  let t =
    List.find_exn(
      ~f=(t: Tile.t) => Tile.label(t) == ["next"],
      all_tiles(Zipper.unselect_and_zip(z)),
    );
  let syntax = {
    ...syntax,
    terms: Id.Map.remove(syntax.terms, t.id),
  };
  let font_metrics = Web.FontMetrics.init;
  let completion = Web.Arms.lazy_completion(~root, ~syntax, z);
  check(
    int,
    "the term's arms",
    0,
    List.length(Web.Arms.term(~syntax, ~font_metrics, t)),
  );
  ignore(
    Web.Arms.Errors.of_ids(~font_metrics, ~syntax, ~completion, [t.id]),
  );
  /* the caret on the tile, after "  let next" */
  let z =
    perform(
      ~root,
      z,
      Move(
        Point(
          {
            row: 2,
            col: 10,
          },
          None,
        ),
      ),
    );
  check(
    bool,
    "the caret on the tile",
    true,
    switch (Haz3lcore.Indicated.for_decoration(z)) {
    | Some({piece, _}) => Id.equal(Piece.id(piece), t.id)
    | None => false
    },
  );
  List.iter(
    ~f=
      simple_indication =>
        ignore(
          Web.Arms.Indicated.term(
            ~simple_indication,
            ~font_metrics,
            ~syntax,
            ~completion,
            z,
          ),
        ),
    [false, true],
  );
};

/* ---- the member-line rule reads members the editor molded as members:
   typed into an existing module, as above. Text read whole (loaded or
   pasted) molds the `let` below an unfinished member as an expression's,
   inside its open slot, so it is swallowed there, as on dev (typing top
   to bottom is fixed in #2936; load and paste are a follow-up). Pinned so
   a change to it is seen ---- */

let unfinished_counter = "module Counter = {\n  let start = 0;\n  let q = 1 +\n  let next = start + 1;\n  let after = next + 1\n} in\nCounter.after";

let completed_lines = (~root: Sort.t, seg: Segment.t): list(string) =>
  Printer.of_segment(
    ~holes="?",
    ~concave_holes="~",
    CanonicalCompletion.complete_items(~sort=root, seg).completed_seg,
  )
  |> Stdlib.String.split_on_char('\n')
  |> List.map(~f=String.strip)
  |> List.filter(~f=l => !String.equal(l, ""));

/* the members below read as a let-in chain in `q`'s definition */
let swallowed = [
  "module Counter = {",
  "let start = 0;",
  "let q = 1 +",
  "let next = start + 1;?in",
  "let after = next + 1in?",
  "} in",
  "Counter.after",
];

let loaded = ((name, seg_of), ()) =>
  check(
    list(string),
    name,
    swallowed,
    completed_lines(~root=Exp, seg_of(unfinished_counter)),
  );

let loaded_cases = [
  ("read whole", src => CorpusUtil.seg_of(~root=Exp, src)),
  (
    "read by the text parser",
    src => Option.value_exn(CorpusUtil.typed_seg(~root=Exp, src)),
  ),
];

/* ---- members indented 4: a member typed on its own line ends at the
   next member line as at 2. MemberLines.member_level puts a member on the
   `{` line at the `{` line's indentation + 2, so there a member line at 4
   reads as past it and continues the member: `let next` and `let after`
   become a let-in chain inside its open paren. Pinned ---- */

let counter4 = "module Counter = {\n    let start = 0;\n    let next = start + 1;\n    let after = next + 1\n} in\nCounter.after";

let four_space_own_line = () => {
  let z0 = at_line(~root=Exp, counter4, "    let start = 0;");
  let z = Util.ListUtil.last(type_line(~root=Exp, z0, "let q = 1 +"));
  let squash = s =>
    String.concat(~sep="", Stdlib.String.split_on_char(' ', s));
  check(string, "completed", "letq=1+?;", squash(completed_line(z)));
};

let four_space_brace_line = () => {
  let root = Sort.Mod;
  let seg =
    Option.value_exn(
      CorpusUtil.typed_seg(
        ~root,
        "module M = {let q = (1\n    let next = 1;\n    let after = 2\n};\nM.next",
      ),
    );
  check(
    list(string),
    "completed",
    [
      "module M = {let q = (1",
      "~let next = 1;",
      "let after = 2in?in?)",
      "};",
      "M.next",
    ],
    completed_lines(~root, seg),
  );
};

let tests = (
  "ModuleCompletion",
  List.map(
    ~f=
      ((name, _, _) as c) =>
        test_case("unfinished member: " ++ name, `Quick, sibling(c)),
    sibling_keys,
  )
  @ [test_case("a new let-chain link", `Quick, chain_link)]
  @ [
    test_case("an owed keyword's prefix reads on", `Quick, owed_prefix),
    test_case(
      "a keyword's prefix at a member line: a module whose `}` isn't typed",
      `Quick,
      unclosed_keyword_prefix,
    ),
  ]
  @ List.map(
      ~f=
        ((name, _, _) as c) =>
          test_case(
            "an expression after a `type` member: " ++ name,
            `Quick,
            exp_after_type(c),
          ),
      exp_after_type_cases,
    )
  @ List.map(
      ~f=
        ((name, _, _, _, _, _, _) as c) =>
          test_case("a member head: " ++ name, `Quick, member_head(c)),
      member_head_cases,
    )
  @ [
    test_case(
      "a member head: a sig `let` on the same line as a sig member",
      `Quick,
      sig_member_same_line,
    ),
  ]
  @ List.map(
      ~f=
        ((name, _, _, _) as c) =>
          test_case(
            "a keyword's prefix at a member line: " ++ name,
            `Quick,
            keyword_prefix(c),
          ),
      keyword_prefix_cases,
    )
  @ List.map(
      ~f=
        ((name, _, _, _, _) as c) =>
          test_case(
            "continues the member above: " ++ name,
            `Quick,
            continues(c),
          ),
      continues_cases,
    )
  @ [
    test_case(
      "a member head on a line past its member",
      `Quick,
      member_head_deeper,
    ),
  ]
  @ List.map(
      ~f=
        ((name, _, _, _, _, _) as c) =>
          test_case(
            "Enter in a module whose `}` isn't typed: " ++ name,
            `Quick,
            unclosed_enter(c),
          ),
      unclosed_enter_cases,
    )
  @ List.map(
      ~f=
        ((name, _, _, _, _, _) as c) =>
          test_case(
            "a module typed, its `}` not yet: " ++ name,
            `Quick,
            unclosed_flow(c),
          ),
      unclosed_flow_cases,
    )
  @ [
    test_case(
      "Format keeps the members below a module whose `}` isn't typed",
      `Quick,
      unclosed_format,
    ),
  ]
  @ List.map(
      ~f=
        ((name, _, _, _) as c) =>
          test_case(
            "a member typed below a module whose `}` isn't typed, dedented: "
            ++ name,
            `Quick,
            outer_member(c),
          ),
      outer_member_cases,
    )
  @ [
    test_case(
      "the arms draw nothing for a tile the syntax lacks",
      `Quick,
      arms_without_term,
    ),
  ]
  @ List.map(
      ~f=
        ((name, c)) =>
          test_case(
            "a member on the `{` line: " ++ name,
            `Quick,
            brace_line(name, c),
          ),
      brace_line_cases,
    )
  @ [
    test_case(
      "a module on the outer `{` line, its `}` deleted",
      `Quick,
      brace_nested,
    ),
  ]
  @ List.map(
      ~f=
        ((name, _) as c) =>
          test_case(
            "an unfinished member in loaded text: " ++ name,
            `Quick,
            loaded(c),
          ),
      loaded_cases,
    )
  @ [
    test_case(
      "members indented 4: a member on its own line",
      `Quick,
      four_space_own_line,
    ),
    test_case(
      "members indented 4: a member on the `{` line",
      `Quick,
      four_space_brace_line,
    ),
  ]
  @ List.map(
      ~f=
        ((name, _, _, _, _) as c) =>
          test_case("deletion round-trips " ++ name, `Quick, round_trip(c)),
      round_trip_pins,
    )
  @ List.map(
      ~f=
        ((name, _, _, _) as c) =>
          test_case("a deleted `case`: " ++ name, `Quick, case_deleted(c)),
      [
        (
          "multi-line",
          "let f = fun x ->\n  case x\n  | 1 => 2\n  | _ => 3\n  end;\nlet g = 1;\ng",
          Util.Point.mk(~row=1, ~col=6),
          "let f = fun x ->\n  case x\n  | 1 => 2\n  | _ => 3\n  end;\nlet g = 1;\ng",
        ),
        (
          "one line",
          "let f = fun x -> case x | 1 => 2 | _ => 3 end;\nlet g = 1;\ng",
          Util.Point.mk(~row=0, ~col=21),
          "let f = case fun x -> x | 1 => 2 | _ => 3 end;\nlet g = 1;\ng",
        ),
      ],
    )
  @ List.map(
      ~f=
        ((name, _, _) as c) =>
          test_case(
            "reads as written: " ++ name,
            `Quick,
            reads_as_written(c),
          ),
      as_written,
    )
  @ List.map(
      ~f=
        ((name, _, _, _, _) as c) =>
          test_case(
            "the display reads as semantics: " ++ name,
            `Quick,
            display_agrees(c),
          ),
      display_cases,
    )
  @ List.map(
      ~f=
        ((root, src, _, _) as c) =>
          test_case(
            "the chips read at the editor's root: "
            ++ Sort.show(root)
            ++ " "
            ++ String.escaped(src),
            `Quick,
            chips_after(c),
          ),
      chip_cases,
    )
  @ [
    test_case("corpus sweep (HAZEL_COMPLETION_SWEEP=1)", `Slow, corpus_sweep),
  ],
);
