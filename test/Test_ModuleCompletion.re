open Alcotest;
open Haz3lcore;
open Language;
open Poly;

/* completion in module members (CanonicalCompletion's member boundaries):
   an unfinished member ends at the next member line, as an unfinished
   definition does at the top level, and gets the `;` a definition gets
   its `in` from */

let perform = Test_Editing.syntax_edit;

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

/* the program after each of [keys] typed at [z] */
let after_keys = (~root: Sort.t, z: Zipper.t, keys: string): list(Zipper.t) =>
  String.to_list(keys)
  |> List.folding_map(
       ~init=z,
       ~f=(z, c) => {
         let z = perform(~root, z, Insert(String.make(1, c)));
         (z, z);
       },
     );
let typed = (~root: Sort.t, z: Zipper.t, keys: string): Zipper.t =>
  List.last(after_keys(~root, z, keys)) |> Option.value(~default=z);
/* [keys] typed on a new line */
let type_line = (~root: Sort.t, z: Zipper.t, keys: string): list(Zipper.t) =>
  after_keys(~root, z, "\n" ++ keys);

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
  (
    "a `;` inside an open bracket",
    shop(
      ~root=Exp,
      ~src=
        "module Shop = {\n  let price = 3;\n  let count = 2\n} in\nShop.price",
      ~line="  let price = 3;",
      "let tax = (1;\nlet z = 2;",
      ["price", "tax", "z", "count"],
    ),
  ),
  /* `e` is a prefix of the `end` that the `case` waits for */
  (
    "a member `e` after a `case` without its `end`",
    shop(
      ~root=Mod,
      ~src="let price = 3;",
      ~line="let price = 3;",
      "let tax = case 1 | 1 => 2\nlet e = 1",
      ["price", "tax", "e"],
    ),
  ),
  /* Enter indents the line after the blank one like a member */
  (
    "a blank line in a top-level module not yet closed",
    shop(
      ~root=Exp,
      ~src="let a = 1 in\na",
      ~line="let a = 1 in",
      "module Shop = {\nlet price = 3;\n\nlet count = price",
      ["price", "count"],
    ),
  ),
  (
    "a blank line at a Mod root",
    shop(
      ~root=Mod,
      ~src="let a = 1;\na",
      ~line="let a = 1;",
      "module Shop = {\nlet price = 3;\n\nlet count = price",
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

/* the program as its file has it: the characters typed, no holes */
let unfinished = (z: Zipper.t): string =>
  Printer.of_segment(
    ~holes="",
    ~concave_holes="",
    Zipper.unselect_and_zip(~erase_buffer=true, z),
  );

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
  check(
    string,
    name ++ ": the same text loaded",
    squash(expect),
    squash(
      completed_line(
        Zipper.unzip(CorpusUtil.seg_of(~root=Exp, unfinished(z))),
      ),
    ),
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
  /* Count the member's own lines. The slice can also own the
     separator at the start of the following line. */
  let top = ItemSpans.top(~ends=Read, ~root, seg);
  let members = Option.value_exn(CorpusUtil.children(top, 0));
  check(
    int,
    name ++ ": the syntax parse's member ends with its lines",
    List.length(lines),
    List.length(
      Stdlib.String.split_on_char(
        '\n',
        CorpusUtil.text_of(ItemSpans.core(members, 0)),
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
  let z = List.last_exn(type_line(~root, z0, keys));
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
  let z = typed(~root=Sort.Exp, z0, " let y : Int");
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

/* ---- a module typed whose `}` isn't typed yet: Enter starts each line of
   its body at its member level, nested modules included, so a member
   typed there is its own; completion closes it after its last member, and
   the members below stay outside. A literal is typed into: the text
   parser would pair its `}` with the unclosed `{` ---- */

/* the caret's column */
let caret_col = (z: Zipper.t): int => {
  let printed =
    Printer.of_zipper(~holes="?", ~concave_holes="~", ~caret="¦", z);
  let line =
    List.find_exn(
      ~f=l => String.is_substring(~substring="¦", l),
      Stdlib.String.split_on_char('\n', printed),
    );
  Str.search_forward(Str.regexp_string("¦"), line, 0);
};

let counter_mod = "module Counter = {\n  let start = 0;\n  let next = start + 1;\n  let after = next + 1\n};\nCounter.after";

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
    | [l, ..._] when String.is_substring(~substring="module N", l) =>
      List.take(ls, n)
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

let tile_labeled = (z: Zipper.t, label: FormLabel.t): Tile.t =>
  switch (
    EditingPrelude.find_tiles(
      t => FormLabel.equal(Tile.label(t), label),
      Zipper.unselect_and_zip(z),
    )
  ) {
  | [t, ..._] => t
  | [] => fail("no tile " ++ String.concat(~sep=" ", label))
  };

/* a prefix of the keyword its parent still owes (`th` above a missing
   `then`, before a typed `else`) is not pinned as an operand: it reads
   on, as the keyword's prefix; with nothing owed, it starts its line */
let owed_prefix = () => {
  let root = Sort.Exp;
  let typed = (src, after) =>
    List.last_exn(type_line(~root, at_line(~root, src, after), "th"));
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

/* a prefix that starts its line is a variable also to what follows it: of
   these, `i` is the beginning of the `in` that the `let` expects, so an operand
   comes after it, and that operand is applied to `(2)` */
let applied_prefix = () => {
  let z = typed(~root=Exp, Zipper.init(), "let a = 1\nt\ni\nen (2)");
  check(
    bool,
    "applied",
    true,
    tile_labeled(z, ["(", ")"]).form == Compound(Ap),
  );
};

/* what a prefix is follows from what is before it when that is settled: with
   `th` read as going on from the line above, the `let` is a member's, which
   expects no `in`; it is an expression's, so `i` begins its `in` */
let settled_prefix = () => {
  let z = typed(~root=Mod, Zipper.init(), "y\nth\n= let y = 1\ni");
  check(
    bool,
    "expected",
    true,
    tile_labeled(z, ["i"]).form == TokInfix("i"),
  );
};

/* an expression form typed at a member line after a `type` member, which
   has no Mod form, is an Exp item of the module, not part of the type */
let exp_after_type = ((name, keys, label), ()) => {
  let root = Sort.Exp;
  let z =
    List.last_exn(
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
  let t = tile_labeled(List.last_exn(zs), ["type", "="]);
  check(bool, "`type` a member", true, Sort.equal(t.sort, Sort.Mod));
};

/* ---- an unfinished member ends at the next member line also in text read
   whole (loaded or pasted): a head at a member line is a member's, though
   the member above is open on its right ---- */

let unfinished_counter = "module Counter = {\n  let start = 0;\n  let q = 1 +\n  let next = start + 1;\n  let after = next + 1\n} in\nCounter.after";

let lines_of_completion = (result: CanonicalCompletion.completion_result) =>
  Printer.of_segment(~holes="?", ~concave_holes="~", result.completed_seg)
  |> Stdlib.String.split_on_char('\n')
  |> List.map(~f=String.strip)
  |> List.filter(~f=l => !String.equal(l, ""));

let completed_lines = (~root: Sort.t, seg: Segment.t): list(string) =>
  lines_of_completion(CanonicalCompletion.complete_items(~sort=root, seg));

let members_kept = [
  "module Counter = {",
  "let start = 0;",
  "let q = 1 +?;",
  "let next = start + 1;",
  "let after = next + 1",
  "} in",
  "Counter.after",
];

let loaded = () =>
  check(
    list(string),
    "completed",
    members_kept,
    completed_lines(~root=Exp, CorpusUtil.seg_of(unfinished_counter)),
  );

/* ---- members indented 4: a member typed on its own line ends at the
   next member line as at 2. MemberLines.member_level puts a member on the
   `{` line at the `{` line's indentation + 2, so there a member line at 4
   reads as past it. The parenthesis still extends over both lines,
   but the gap before `let next` no longer causes an invented `in`. ---- */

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
      "let after = 2)",
      "};",
      "M.next",
    ],
    completed_lines(~root, seg),
  );
};

/* ---- a missing `;` counts as a `;` (MemberLines.is_member_sep): in a module
   that is not closed, a line indented like a member stays in the module,
   whatever it starts with; a line back at the left edge ends the module ---- */

let after_missing_semi = ((line, states), ()) =>
  List.iter(
    [(Sort.Mod, "}"), (Exp, "}in?")],
    ~f=((root, closed)) => {
      let above = typed(~root, Zipper.init(), "module M = {\nlet a = 1\n");
      let typed = after_keys(~root, above, line);
      List.iter(states, ~f=state =>
        check(
          list(string),
          state ++ " at " ++ Sort.show(root),
          ["module M = {", "let a = 1", "~" ++ state ++ closed],
          completed_lines(
            ~root,
            MakeTerm.semantic_source(
              List.nth_exn(typed, String.length(state) - 1),
            ),
          ),
        )
      );
    },
  );

/* the lines typed, and after which of their keys */
let after_missing_semi_cases = [
  ("fun x -> x", ["fun x -> x"]),
  ("1 + 2", ["1 + 2"]),
  ("typ", ["t", "ty", "typ"]),
];

let left_edge_ends = () =>
  check(
    list(string),
    "completed",
    ["module M = {", "let a = 1}in", "1 + 2"],
    completed_lines(
      ~root=Exp,
      CorpusUtil.seg_of(~root=Exp, "module M = {\n  let a = 1\n1 + 2"),
    ),
  );

/* the price of the rule: with its `} in` deleted, a module on one line keeps
   what followed it. On the line of a definition it goes into that definition,
   as the `2` of `let x = 1 2` does (ItemSpans.grouped_body) */
let one_line_deleted = () =>
  check(
    list(string),
    "completed",
    ["module M = { let a = 1 ~M.a}in?"],
    completed_lines(
      ~root=Exp,
      CorpusUtil.seg_of(~root=Exp, "module M = { let a = 1 M.a"),
    ),
  );

/* ---- a program is the same typed key by key, pasted, and loaded: what is
   completed, and what it is read as, since the text can be the same where the
   program is not ---- */

/* A missing separator before a definition changes the mark at the gap,
   but the members must be the same as with a written separator. */
let gap_cases = [
  (Sort.Mod, "let x = 1", "let y = 2"),
  (Mod, "let x = 1", "type T = Int"),
  (Mod, "let x = 1", "module N = {}"),
  (Exp, "module M = {let x = 1", "let y = 2} in M.y"),
  (Mod, "module M : {let x : Int", "let y : Int} = {}"),
  (Mod, "module M : {let x : Int", "type T = Int} = {}"),
  (Mod, "module M : {let x : Int", "module N : {}} = {}"),
];

let entered_alike = (~expected=?, (name, root, src), ()) => {
  let complete = seg => CanonicalCompletion.complete_items(~sort=root, seg);
  let term = Test_CompletionLaw.term(~root);
  let loaded =
    MakeTerm.semantic_source(
      Option.value_exn(
        PersistentZipper.parse_text(~source=name, ~root, src),
      ),
    );
  let completed = complete(loaded);
  let lines = lines_of_completion(completed);
  let reference = term(completed);
  Option.iter(
    expected,
    ~f=source => {
      let written = CorpusUtil.seg_of(~root, source);
      let outline = seg =>
        OutlineHarness.show(Outline.build(~root, Outline.create(), seg));
      check(string, "outline", outline(written), outline(loaded));
      check(
        bool,
        "same members as " ++ source,
        true,
        Language.Equality.(syntactic.exp)(
          term(complete(written)),
          reference,
        ),
      );
    },
  );
  List.iter(
    [
      ("typed", typed(~root, Zipper.init(), src)),
      ("pasted", perform(~root, Zipper.init(), Paste(src))),
      /* as text is loaded that the fast parser does not take */
      ("read key by key", CorpusUtil.typed_zipper(~root, src)),
    ],
    ~f=((how, z)) => {
      let entered = complete(MakeTerm.semantic_source(z));
      check(list(string), how, lines, lines_of_completion(entered));
      check(
        bool,
        how ++ ": read alike",
        true,
        Language.Equality.(syntactic.exp)(reference, term(entered)),
      );
    },
  );
};

/* the head that a member's `let` has takes a typed `in`. No `;` after the last
   member, or the fast parser leaves the text to the one that reads it key by
   key */
let let_in_cases = [
  ("indented value", Sort.Mod, "let x =\n    let y = 2 in y"),
  ("indented operand", Mod, "let x = 1 +\n    let y = 2 in y"),
  ("indented body", Mod, "let x = let a = 1 in\n    let y = 2 in y"),
  ("indented in parentheses", Mod, "let x = (\n    let y = 2 in y)"),
  ("the only member", Sort.Exp, "module M = {\nlet b = 2 in b\n} in\n1"),
  (
    "after a member",
    Exp,
    "module M = {\nlet a = 1;\nlet b = 2 in b\n} in\n1",
  ),
  ("a chain", Mod, "let a = 1;\nlet b = 2 in let c = b in\nc;\nlet d = 3"),
  ("a type", Mod, "type T = Int in 1;\nlet d = 3"),
  ("a word that starts with `in`", Mod, "let b = 2 index;\nlet d = 3"),
  ("a type, and such a word", Mod, "type T = Int index;\nlet d = 3"),
  ("such a word after the `=`", Mod, "let b = index;\nlet d = 3"),
  ("such a word in a chain", Mod, "let b = 2 in let c = 3 index;\nlet d = 3"),
  (
    "such a word in a module in a program",
    Exp,
    "module M = {\nlet a = 1;\nlet b = 2 index\n} in\n1",
  ),
  /* a `let` on a member line, but where the member above wants an expression */
  (
    "the definition of the member above",
    Mod,
    "let a =\nlet b = 2 in\nb;\nlet d = 3",
  ),
  ("a function's body", Mod, "let f = fun x ->\nlet b = x in\nb;\nlet d = 3"),
  ("an operand", Mod, "let a = 1 +\nlet b = 2 in\nb;\nlet d = 3"),
  (
    "a definition in a module in a program",
    Exp,
    "module M = {\n  let a =\n  let b = 2 in\n  b\n} in\nM.a",
  ),
  (
    "what a `case` matches",
    Mod,
    "let b = case let x = 1 in x | 1 => 2 end;\nlet d = 3",
  ),
];

/* what is or is not the beginning of a keyword that a form still expects, and
   delimiters that no form expects */
let prefix_cases = [
  ("a prefix on each line", Sort.Mod, "let a = 1;\nt\nth\nte\nlet d = 3;"),
  ("prefixes in a program", Exp, "let a = 1 in\na\nt\nel\nth"),
  ("expected prefixes", Exp, "if true\nth 1\nel 2"),
  ("expected by the form around", Exp, "if (true\nth) else 2"),
  ("a closed form before", Mod, "let a = (1 + 2)\nth\nlet b = 2;"),
  ("in a form that is closed", Mod, "let a = (if true\nth);\nlet b = 2;"),
  ("a stray `)`", Mod, "let a = 1);\nlet b = 2;"),
  ("a stray `}`", Mod, "let a = 1};\nt\nlet b = 2;"),
  ("a stray `end`", Mod, "let a = 1 end;\nlet b = 2;"),
  ("a stray `then`", Exp, "let a = 1 then 2 in\nth"),
];

/* A new rule bar can need a left operand just after an item cut.
   The completed member must keep that hole and still parse. */
let cut_rule = (source, key, ()) => {
  let root = Sort.Mod;
  let start = Test_Editing.caret_at(~root, source);
  let act = Test_Editing.act_exn(~root, ~statics=CachedStatics.empty);
  let selected = act(start, Select(Resize(Line(Left))));
  check(
    bool,
    "pattern selected",
    false,
    Selection.is_empty(selected.selection),
  );
  let z = act(selected, key);
  let seg = MakeTerm.semantic_source(z);
  check(
    bool,
    "replacement",
    true,
    String.is_substring(Printer.of_segment(seg), ~substring="1=>"),
  );
  ignore(MakeTerm.from_zip_for_sem(z, ~root));
  check(
    list(string),
    "rule at member cut",
    [],
    Test_CompletionLaw.completion(~root, seg),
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
    test_case("what follows a fresh line's prefix", `Quick, applied_prefix),
    test_case("a prefix after an unsettled `let`", `Quick, settled_prefix),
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
      "an indented member typed in Counter",
      `Quick,
      shop(
        ~root=Exp,
        ~src=counter,
        ~line="  let after = next + 1",
        "  let z = 1",
        ["start", "next", "after", "z"],
      ),
    ),
  ]
  @ List.map(
      gap_cases,
      ~f=((root, before, after)) => {
        let src = before ++ "\n    " ++ after;
        test_case(
          "indented after " ++ before ++ " / " ++ after,
          `Quick,
          entered_alike(
            ~expected=before ++ "; " ++ after,
            ("gap", root, src),
          ),
        );
      },
    )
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
        ((line, _) as c) =>
          test_case(
            "a missing `;` counts as a `;`: " ++ line,
            `Quick,
            after_missing_semi(c),
          ),
      after_missing_semi_cases,
    )
  @ List.map(
      ~f=
        ((name, _, _) as c) =>
          test_case(
            "typed, pasted and loaded alike: " ++ name,
            `Quick,
            entered_alike(c),
          ),
      let_in_cases @ prefix_cases,
    )
  @ [
    test_case("an unfinished member in loaded text", `Quick, loaded),
    test_case(
      "a missing `;` counts as a `;`: the `} in` of a one-line module deleted",
      `Quick,
      one_line_deleted,
    ),
    test_case(
      "a line at the left edge ends an open module",
      `Quick,
      left_edge_ends,
    ),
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
              /* the quick suite has the shorter sweep of each delimiter kind */
              String.equal(name, "at a Mod root") && prefix_only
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
    test_case(
      "a rule after a member cut",
      `Quick,
      cut_rule("1;\ncase 1 | A¦=>\nx end", Insert("1")),
    ),
    test_case(
      "a rule without a body after a member cut",
      `Quick,
      cut_rule(";\ncase 1 | A ¦=>\n", Paste("1")),
    ),
  ],
);
