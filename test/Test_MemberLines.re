open Alcotest;
open Haz3lcore;
open Test_CompletionBoundaries;
module Order = Test_TypingOrder;
/* Type in the marked gap with indentation on. A refused key or a
   move to a different gap cannot count as a successful edit. */
let type_here = (~each=(_, _) => (), root, marked, keys) => {
  let (z, point) = Test_TabDispatch.marked_point(~root, marked);
  let at = move(~root, z, point);
  List.foldi(
    Token.to_list(keys),
    ~init=at,
    ~f=(i, z, k) => {
      let next =
        press(~settings=Language.CoreSettings.on, ~root, z, Insert(k));
      each(i, next);
      next;
    },
  );
};

/* Check the written line and the caret before completion. */
let enter_text =
    (~settings=Test_Editing.default_settings, root, input, expected) =>
  test_case(
    (settings.auto_reindent ? "Enter with reindent at " : "Enter at ")
    ++ name(input),
    `Quick,
    () => {
      let (z, point) = Test_TabDispatch.marked_point(~root, input);
      let next =
        press(~settings, ~root, move(~root, z, point), Insert("\n"));
      check(
        string,
        "new line",
        expected,
        Printer.of_zipper(~holes="?", ~caret="¦", next),
      );
    },
  );

let enter = (~settings=?, root, input, column) =>
  enter_text(
    ~settings?,
    root,
    input,
    String.substr_replace_first(
      input,
      ~pattern="¦",
      ~with_="\n" ++ String.make(column, ' ') ++ "¦",
    ),
  );

let format = (root, text, expected) =>
  test_case("Indent " ++ name(text), `Quick, () =>
    check(
      string,
      "after Format",
      expected,
      Test_MemberCompletion.indented(~root, text),
    )
  );

let formatted = [
  format(
    Mod,
    "let f = fun x ->\nx + 1;\nlet g = 2;\nlet h = 3",
    "let f = fun x ->\n  x + 1;\nlet g = 2;\nlet h = 3",
  ),
  test_case(
    "Format members with and without their separators",
    `Slow,
    () => {
      let program = "module M = {\ntype T = Int;\nlet f = fun x ->\ncase x\n| 1 => 2\n| _ => 3\nend;\ntest M.f(1) == 2 end;\nmodule N = {\nlet a = if true\nthen 1\nelse 2;\nlet b = a\n};\nlet g = 2\n} in\nM.g";
      let bare = String.filter(~f=c => !Char.equal(c, ';'));
      let indent = Test_MemberCompletion.indented(~root=Exp);
      check(
        string,
        "members",
        bare(indent(program)),
        indent(bare(program)),
      );
    },
  ),
  test_case(
    "A typed } with reindent on",
    `Quick,
    () => {
      let z = type_here(Exp, "¦", "module m = {\nlet x = 1\n} in\nm.x");
      check(
        string,
        "close",
        "module m = {\n  let x = 1\n} in\nm.x",
        Test_MemberCompletion.editor_text(z),
      );
    },
  ),
  enter(Exp, "module M = {\n  let a = 1;\n  let b = 2¦\n} in\nM.a", 2),
  enter(Mod, "module M = {\n  let a = 1¦\n};\nM.a", 2),
  enter(
    Mod,
    "module Outer = {\n  module Inner = {\n    let value = true¦\n  };\n  let w = 1\n};\nOuter.w",
    4,
  ),
  enter(
    Exp,
    "module M : {\n  let x : Int¦\n} = {\n  let x = 1\n} in\nM.x",
    2,
  ),
  enter(
    ~settings=Language.CoreSettings.on,
    Exp,
    "module M = {\n  let a = 1¦} in\nM.a",
    2,
  ),
  enter(
    ~settings=Language.CoreSettings.on,
    Exp,
    "module M = {\n  let a = 1¦\n} in\nM.a",
    2,
  ),
  enter(Exp, "module M = {\n  let a = 1¦} in\nM.a", 0),
  enter(
    ~settings=Language.CoreSettings.on,
    Mod,
    "module N = {\n  let a = 1¦",
    2,
  ),
  enter_text(
    ~settings=Language.CoreSettings.on,
    Mod,
    "let x = 0;\nmodule N = {\n  let a = 1¦\nlet c = 3",
    "let x = 0;\nmodule N = {\n  let a = 1\n  ¦\n let c = 3",
  ),
  enter(
    ~settings=Language.CoreSettings.on,
    Mod,
    "module N = {\n  module O = {\n    let a = 1¦",
    4,
  ),
  enter_text(
    ~settings=Language.CoreSettings.on,
    Mod,
    "module N = {\n  let a = 1;\n¦",
    "module N = {\n  let a = 1;\n\n  ¦?",
  ),
  enter(
    ~settings=Language.CoreSettings.on,
    Mod,
    "module N = {\n  let a = 1\n¦",
    2,
  ),
  format(
    Exp,
    "module M = {\n  let a = 1;\n  \n  let b = 2\n    \n} in\nM.a",
    "module M = {\n  let a = 1;\n\n  let b = 2\n\n} in\nM.a",
  ),
  format(
    Mod,
    "module Outer = {\nmodule Inner = {\nlet a = 1\n\n};\nlet w = 1\n};\nOuter.w",
    "module Outer = {\n  module Inner = {\n    let a = 1\n\n  };\n  let w = 1\n};\nOuter.w",
  ),
  format(
    Mod,
    "module M = {let xs = [\n1,\n2\n];\nlet g = 2\n};\nM.g",
    "module M = {let xs = [\n    1,\n    2\n  ];\n  let g = 2\n};\nM.g",
  ),
  format(
    Mod,
    "module Outer = {\nmodule Inner = {let xs = [\n1,\n2\n];\nlet g = 2\n};\nlet w = 1\n};\nOuter.w",
    "module Outer = {\n  module Inner = {let xs = [\n      1,\n      2\n    ];\n    let g = 2\n  };\n  let w = 1\n};\nOuter.w",
  ),
  format(
    Exp,
    "let m = {let f = fun x -> case x\n| 1 => 2\n| _ => 3\nend;\nlet g = 2\n} in\nm.g",
    "let m = {let f = fun x -> case x\n  | 1 => 2\n  | _ => 3\n  end;\n  let g = 2\n} in\nm.g",
  ),
  enter(
    ~settings=Language.CoreSettings.on,
    Mod,
    "module M={\n  let a=1;\n¦\nlet z=3",
    2,
  ),
  enter(Mod, "module M = {let f = fun x ->¦\n  let g = 2\n};\nM.g", 4),
  format(
    Exp,
    "module M = {\nlet f = fun x -> x + 1\nlet g = 2\n} in\nM.g",
    "module M = {\n  let f = fun x -> x + 1\n  let g = 2\n} in\nM.g",
  ),
  format(
    Mod,
    "let f = fun x ->\nx + 1\nlet g = 2\ntype T = Int",
    "let f = fun x ->\n  x + 1\nlet g = 2\ntype T = Int",
  ),
];

let outside = "let start = 0;¦\nlet next = 1";
let nested = root =>
  "module M = {\n  let start = 0;¦\n  let next = 1\n}"
  ++ (Sort.equal(root, Exp) ? " in M.next" : ";\nM.next");

/* Enter inside an unfinished module must indent relative to it. */
let within = (root, source, keys, col) =>
  test_case(
    Sort.show(root)
    ++ " column after "
    ++ name(keys)
    ++ " in "
    ++ name(source),
    `Slow,
    () => {
      let z = type_here(root, source, "\nmodule N = {\n" ++ keys);
      check(
        int,
        "caret column",
        col,
        Zipper.Caret.point(CachedSyntax.init(z).measured, z).col,
      );
    },
  );

/* Starting a module above a sibling leaves the sibling outside.
   Compare the actual indent before looking at the supplied brace. */
let start_module = (root, source, indent, between) =>
  test_case(
    Sort.show(root)
    ++ " unfinished module "
    ++ name(between)
    ++ " in "
    ++ name(source),
    `Slow,
    () => {
      let more = !String.equal(source, "¦");
      let line = "\n" ++ String.make(indent, ' ');
      let lead = more ? line : "";
      let inside = line ++ "  ";
      let code = (lead, indent, gap) =>
        lead ++ "module N = {" ++ indent ++ "let a = 1" ++ gap ++ "let b = 2";
      let keys = code(more ? "\n" : "", "\n", between);
      let z = type_here(root, source, keys ++ ";");
      let gap =
        String.substr_replace_all(between, ~pattern="\n", ~with_=inside);
      let insert = added =>
        String.substr_replace_first(source, ~pattern="¦", ~with_=added);
      let written = insert(code(lead, inside, gap) ++ ";");
      let text = Test_MemberCompletion.editor_text;
      check(string, "typed", written, text(z));
      let middle = String.equal(between, "\n") ? "~" : ";";
      placement(
        ~root,
        z,
        insert(code("", "", middle) ++ (more ? "};" : ";?}")),
      );
      if (String.equal(between, ";\n") && more) {
        check(
          string,
          "after Format",
          written,
          text(press(~root, z, Format(Indent))),
        );
      };
    },
  );

let open_forms =
  [
    within(Exp, nested(Exp), "let a = 1\n", 4),
    within(Mod, nested(Mod), "let a = 1\n", 4),
    within(Exp, nested(Exp), "module O = {\nlet a = 1\n", 6),
    within(Exp, nested(Exp), "let a = 1\n\n", 4),
    start_module(Mod, outside, 0, "\n"),
    start_module(Mod, nested(Mod), 2, "\n"),
    unfinished(
      Exp,
      "module M = {\n  let a = 1\n1 + 2",
      "module M={let a=1} in 1+2",
    ),
  ]
  @ List.concat_map(["\n", ";\n", ";\n\n"], ~f=gap =>
      [
        start_module(Mod, "¦", 0, gap),
        start_module(Exp, nested(Exp), 2, gap),
      ]
    );

/* Missing separators must meet multiline definitions at a variety of
   columns. Mark individual semicolons to erase in the actual editor. */
let gap = {
  open QCheck.Gen;
  let* depth = int_bound(6);
  let+ line = oneof_list(["\n", "\n", "\n\n"]);
  line ++ String.make(depth, ' ');
};

let at_columns = {
  open QCheck.Gen;
  let* row =
    oneof([
      Test_MemberCompletion.definition,
      oneof_list([
        "let a = 1 #c#",
        "let f = fun x ->\nx",
        "let g = case 1\n| 1 => 2\n| _ =>\n3\nend",
        "let h = if true then\n1\nelse\n(2 +\n3)",
      ]),
    ]);
  let+ indent = gap;
  String.substr_replace_all(row, ~pattern="\n", ~with_=indent);
};

let block = (~size, member) => {
  open QCheck.Gen;
  let* first = member;
  let rest = {
    let* item = member;
    let* sep = bool;
    let+ line = gap;
    (item, sep, line);
  };
  let+ rows = list_size(int_range(1, size - 1), rest);
  first
  ++ String.concat(
       List.mapi(rows, ~f=(i, (item, sep, line)) =>
         (i == 0 || sep ? "§;§" : ";") ++ line ++ item
       ),
     );
};

let layouts = size => {
  open QCheck.Gen;
  let* line = gap;
  let nested =
    map(
      body => "module N = {" ++ line ++ body ++ line ++ "}",
      block(~size, at_columns),
    );
  let row = size == 2 ? at_columns : oneof([at_columns, at_columns, nested]);
  let* body = block(~size, row);
  let+ root = oneof_list([Sort.Exp, Mod]);
  (
    root,
    Sort.equal(root, Mod)
      ? body : "module M = {" ++ line ++ body ++ "\n} in\n1",
  );
};

/* A visible operator hole before the semicolon takes a column.
   Each selected row has just one separator. Aim at its measured end. */
let end_of_separator = (z, token, point: Util.Point.t) => {
  let measured = CachedSyntax.init(z).measured;
  Test_Editing.find_tiles_by_label([token], MakeTerm.semantic_source(z))
  |> List.filter_map(~f=t => {
       let at = Measured.find_p(Tile(t), measured).last;
       at.row == point.row ? Some(at) : None;
     })
  |> (
    fun
    | [end_] => end_
    | _ => fail("expected one separator on the selected row")
  );
};

/* The indenter must propose the same columns before and after the
   deletion. Compare proposals even when Format would decline one to
   protect the reading of the unfinished program (PrettySegment.try_layout). */
let same_columns = ((root, marked)) => {
  let (z, missing, _) = erase(~end_at=end_of_separator, ~root, marked);
  let draw = z => {
    let laid_out = Perform.reindent_zipper(~root, z);
    Test_ItemCompletionLaw.after_key(~root, laid_out);
    let text = z => Order.print(MakeTerm.semantic_source(z));
    let content = z => String.filter(text(z), ~f=c => !Char.equal(c, ' '));
    check(
      string,
      "only indentation changed",
      content(z),
      content(laid_out),
    );
    String.filter(text(laid_out), ~f=c => !Char.equal(c, ';'));
  };
  let a = draw(z);
  let b = draw(missing);
  String.equal(a, b)
  || QCheck.Test.fail_reportf(
       "same_columns in %S\nwith %S\nwithout %S",
       marked,
       a,
       b,
     );
};

/* Break before a generated operand, including one at the member's
   own column. Surround the body with an optional signature. */
let programs = size => {
  open QCheck.Gen;
  let binding = {
    let* tree = Order.gen_tree(E, 2);
    let+ space = oneof([return(" "), gap]);
    "let a =" ++ space ++ Order.text_of(tree);
  };
  let* rows =
    list_size(
      int_range(1, size),
      oneof([Test_MemberCompletion.definition, binding]),
    );
  let* first = gap;
  let* signature = oneof_list(["", " : { let a : Int; type T = Int }"]);
  let+ root = oneof_list([Sort.Exp, Mod]);
  let body = String.concat(rows, ~sep=";" ++ first);
  (
    root,
    Sort.equal(root, Mod)
      ? body : "module M" ++ signature ++ " = {" ++ first ++ body ++ "\n} in M",
  );
};

/* Loading and typing the same text yield the same completed term,
   including at a module root. */
let loads_as_typed = ((root, source)) => {
  let read = z => {
    let z = Option.value_exn(z);
    Test_ItemCompletionLaw.after_key(~root, z);
    Test_ItemCompletionLaw.completed_term(~root, z);
  };
  let typed = read(Order.typed_zipper(~root, source));
  let loaded =
    read(PersistentZipper.parse_text(~source="loading", ~root, source));
  Language.Printed.equal.exp(typed, loaded)
  || QCheck.Test.fail_reportf(
       "loads_as_typed %S\ntyped %S\nloaded %S",
       source,
       Test_ModulePrinting.printed(typed),
       Test_ModulePrinting.printed(loaded),
     );
};

let examples = gen =>
  QCheck.make(gen, ~print=((root, source)) =>
    Sort.show(root) ++ " " ++ source
  );

let tests = (
  "MemberLines",
  formatted
  @ open_forms
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=1500,
      ~slow_cases=examples(layouts(4)),
      "Format lays out members alike, with each semicolon and without some",
      examples(layouts(2)),
      same_columns,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=1500,
      ~slow_cases=examples(programs(3)),
      "a program typed, and the same text loaded, are the same program",
      examples(programs(1)),
      loads_as_typed,
    ),
);
