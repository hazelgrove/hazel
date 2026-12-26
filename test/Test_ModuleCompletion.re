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
      ~syntax=CachedSyntax.init(z),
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

/* the members the semantics reads of module Shop after [keys], typed at the end
   of the line [line] of [src] */
let shop =
    (~root: Sort.t, ~src: string, ~line: string, keys: string, names, ()) => {
  let z = List.last_exn(type_line(~root, at_line(~root, src, line), keys));
  let completed =
    CanonicalCompletion.complete_items(
      ~sort=root,
      MakeTerm.semantic_source(z),
    );
  check(
    list(option(string)),
    text(z)
    ++ "\nread as\n"
    ++ Printer.of_segment(~holes="?", completed.completed_seg),
    List.map(~f=Option.some, names),
    Test_CompletionLaw.(members_of(term(~root, completed))),
  );
};
let shops = [
  (
    "two unfinished members in a row",
    shop(
      ~root=Exp,
      ~src=
        "module Shop = {\n  let price = 3;\n  let count = 2\n} in\nShop.price",
      ~line="  let price = 3;",
      "let tax = (1\nlet z = (2",
      ["price", "tax", "z", "count"],
    ),
  ),
  /* the line after the blank one is indented like a member */
  (
    "a blank line in a top-level module not yet closed",
    shop(
      ~root=Exp,
      ~src="let a = 1 in\na",
      ~line="let a = 1 in",
      "module Shop = {\nlet price = 3;\n\n  let count = price",
      ["price", "count"],
    ),
  ),
];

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
  let z = List.last_exn(type_line(~root=Exp, z0, keys));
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
  let z = List.last_exn(type_line(~root=Exp, z0, "let c = 2"));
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
    List.take(
      List.map(~f=squash, Stdlib.String.split_on_char('\n', completed)),
      List.length(lines),
    ),
  );
  /* the member's slice in the syntax parse: its own lines */
  let top = ItemSpans.top(~ends=Read, ~root, seg);
  let members = Option.value_exn(CorpusUtil.children(top, 0));
  check(
    int,
    name ++ ": the syntax parse's member ends with its lines",
    List.length(lines),
    List.length(
      Stdlib.String.split_on_char(
        '\n',
        String.strip(
          CorpusUtil.text_of(List.hd_exn(CorpusUtil.slices(members))),
        ),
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
    switch (
      List.findi(String.split_lines(src), ~f=(_, l) =>
        String.equal(l, "  };")
      )
      |> Option.map(~f=((row, _)) => Util.Point.mk(~row, ~col=3))
    ) {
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
    List.take(
      List.map(
        ~f=String.strip,
        Stdlib.String.split_on_char('\n', completed),
      ),
      4,
    ),
  );
  /* the syntax parse cuts M's members alike: N through its `;`, then c */
  let top =
    ItemSpans.top(~ends=Read, ~root, Zipper.unselect_and_zip(on_brace));
  let members = Option.value_exn(CorpusUtil.children(top, 0));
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
      CorpusUtil.slices(members),
    ),
  );
};

/* a module's members at a Mod root */
let counter_members = "let start = 0;\nlet next = start + 1;\nlet after = next + 1";

/* ---- deletion round-trips: each delimiter of a member, deleted as the
   editor deletes it, completes back to the program ---- */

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

let round_trip = (~prefix_only, (name, root, src, full, prefix), ()) =>
  check(
    string,
    name,
    prefix_only ? prefix : full,
    CorpusUtil.seg_of(~root, src)
    |> Deletions.sweep(~root, ~prefix_only, name)
    |> Deletions.show,
  );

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
   every delimiter of mega-1k, at both roots, and the Modules slide ---- */

let corpus_sweep = () =>
  if (Stdlib.Sys.getenv_opt("HAZEL_COMPLETION_SWEEP") == Some("1")) {
    let slide =
      CorpusUtil.repo_file("hazel-programs/docs/reference/modules.hz");
    List.iter(
      ~f=
        ((name, root, seg)) => {
          let f = Deletions.sweep(~root, name, seg);
          let p = Deletions.sweep(~root, ~prefix_only=true, name, seg);
          print_endline(
            Stdlib.Printf.sprintf(
              "SWEEP %s: full %s, prefix %s",
              name,
              Deletions.show(f),
              Deletions.show(p),
            ),
          );
        },
      [
        (
          "mega-1k at a Mod root",
          Sort.Mod,
          CorpusUtil.mega_seg(~root=Mod, "mega-1k.hz"),
        ),
        ("modules slide", Sort.Exp, CorpusUtil.seg_of(slide)),
        ("mega-1k", Sort.Exp, CorpusUtil.mega_seg("mega-1k.hz")),
      ],
    );
  };

let lines = (z: Zipper.t): list(string) =>
  List.map(~f=String.strip, Stdlib.String.split_on_char('\n', text(z)));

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
  let z = List.last_exn(type_line(~root=Exp, z0, "  let z = 1"));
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

let loaded = () =>
  check(
    list(string),
    "completed",
    swallowed,
    completed_lines(~root=Exp, CorpusUtil.seg_of(unfinished_counter)),
  );

/* ---- members indented 4: a member typed on its own line ends at the
   next member line as at 2. MemberLines.member_level puts a member on the
   `{` line at the `{` line's indentation + 2, so there a member line at 4
   reads as past it and continues the member: `let next` and `let after`
   become a let-in chain inside its open paren. Pinned ---- */

let counter4 = "module Counter = {\n    let start = 0;\n    let next = start + 1;\n    let after = next + 1\n} in\nCounter.after";

let four_space_own_line = () => {
  let z0 = at_line(~root=Exp, counter4, "    let start = 0;");
  let z = List.last_exn(type_line(~root=Exp, z0, "let q = 1 +"));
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
  @ List.map(
      ~f=
        ((name, f)) => test_case("a module's members: " ++ name, `Quick, f),
      shops,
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
  @ [
    test_case("an unfinished member in loaded text", `Quick, loaded),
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
  @ List.concat_map(
      ~f=
        ((name, _, _, _, _) as c) =>
          List.map(
            [("", false), (", their last character", true)],
            ~f=((what, prefix_only)) =>
            test_case(
              "deletion round-trips " ++ name ++ what,
              /* each kind of delimiter once in the quick suite */
              String.equal(name, "at a Mod root") && !prefix_only
                ? `Quick : `Slow,
              round_trip(~prefix_only, c),
            )
          ),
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
