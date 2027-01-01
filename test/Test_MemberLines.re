open Alcotest;
open Haz3lcore;
open Test_CompletionBoundaries;
open Test_ItemCompletionLaw;
module Order = Test_TypingOrder;
module Print = Test_CanonicalCompletion;

/* A line break before an operand or a variant needs no completion.
   At an expression root the text grammar must read it the same way. */
let as_written = (root, text) =>
  test_case(
    "as written " ++ name(text),
    `Quick,
    () => {
      let z = loaded(~root, text);
      after_key(~root, z);
      let source = MakeTerm.semantic_source(z);
      let result = CanonicalCompletion.complete_items(~sort=root, source);
      check(int, "no repair", 0, List.length(result.shard_records));
      check(
        string,
        "as written",
        Print.print_seg(source),
        Print.print_seg(result.completed_seg),
      );
      if (Sort.equal(root, Exp)) {
        ignore(Test_MenhirFuzz.parses_the_printed_program(text));
      };
    },
  );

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

/* Chips at the line break before the next member. */
let chips = (root, marked, expected, at_root) =>
  test_case(
    "chips at " ++ Sort.show(root) ++ " " ++ name(marked),
    `Quick,
    () => {
      let (z, point) = Test_TabDispatch.marked_point(~root, marked);
      let at = move(~root, z, point);
      let tokens = suggestions =>
        suggestions
        |> List.concat_map(~f=(c: CanonicalCompletion.insertion) =>
             List.map(
               c.delimiters, ~f=(d: CanonicalCompletion.delimiter_info) =>
               d.text
             )
           );
      /* The editor always previews an expression. Compare the body
         completion separately, at the declared sort of the pieces. */
      check(
        list(string),
        "editor",
        expected,
        tokens(CompletionQuery.chips_at_caret(at)),
      );
      let source = MakeTerm.semantic_source(at);
      let r = CanonicalCompletion.complete_items(~sort=root, source);
      check(
        list(string),
        "root",
        at_root,
        tokens(
          CanonicalCompletion.derive_insertions(
            ~original=source,
            ~records=r.shard_records,
            r.completed_seg,
          ),
        ),
      );
    },
  );

/* Deleting the inner brace keeps both siblings at their original levels.
   Compare the terms too. A single lost member can change M.c's meaning. */
let brace = (root, marked) =>
  test_case(
    "nested brace " ++ name(marked),
    `Quick,
    () => {
      let (z, erased, _) = erase(~root, marked);
      placement(~root, erased, Order.print(MakeTerm.semantic_source(z)));
      check(
        bool,
        "same members",
        true,
        Language.Printed.equal.exp(
          completed_term(~root, z),
          completed_term(~root, erased),
        ),
      );
    },
  );

/* Reindenting an unfinished nested body must leave the next member
   in its own column, even if its predecessor shared the brace line. */
let format_sibling = () => {
  let (_, z, _) = erase(~root=Exp, "{module N={let a=1§}§;\n  let b=2}");
  let proposed = Perform.reindent_zipper(~root=Exp, z);
  check(
    string,
    "sibling",
    Order.print(MakeTerm.semantic_source(z)),
    Order.print(MakeTerm.semantic_source(proposed)),
  );
};
/* A missing operator before the spaces has no width. A number on a
   deeper line still belongs to the open module after deleting its =. */
let after_operator_hole = (remove: Action.t) => {
  let root = Sort.Mod;
  let (z, point) = Test_TabDispatch.marked_point(~root, "{\n let x¦= 1");
  let zipper_init =
    List.fold(
      [remove, Action.Insert("2")],
      ~init=move(~root, z, point),
      ~f=press(~root),
    );
  let z = Order.typed_zipper(~zipper_init, "\n", ~root) |> Option.value_exn;
  after_key(~root, z);
  let source = MakeTerm.semantic_source(z);
  check(
    string,
    "a gap before the space",
    "{\n let x2\n~ 1",
    Print.print_seg(source),
  );
  let completed = CanonicalCompletion.complete_items(~sort=root, source);
  switch (completed.completed_seg) {
  | [Tile({ form: Compound(ModBody), children: [inside], _ })] =>
    let ones = Test_Editing.find_tiles_by_label(["1"], inside);
    check(int, "one number inside the module", 1, List.length(ones));
  /* The only opening brace precedes both lines. The indented 1
     must stay inside it when completion supplies the closing brace. */
  | _ => fail("expected a single braced module containing both lines")
  };
};

let boundaries = [
  test_case("operator hole before indentation", `Quick, () =>
    List.iter(
      [
        Action.Select(Resize(Local(Right, ByChar))),
        Destruct(Local(Right, ByChar)),
      ],
      ~f=after_operator_hole,
    )
  ),
  test_case(
    "Format a sibling after the missing inner brace",
    `Quick,
    format_sibling,
  ),
  brace(Exp, "{module N={module P={let x=1§}§;\n    let y=2};\n  let z=3}"),
  brace(Exp, "let a=1 in\n    {module N={let x=1§}§;\n      let y=2}"),
  brace(
    Exp,
    "let a=1 in\n  {module N={let x=1;\n      let y=2§}§;\n    let z=3}",
  ),
  brace(
    Mod,
    "module M = {module N = {let a = 1;\n    let b = 2\n  §}§;\n  let c = 3\n};\nM.c",
  ),
  brace(
    Mod,
    "module M = {\n  module N = {let a = 1;\n    let b = 2\n  §}§;\n  let c = 3\n};\nM.c",
  ),
  brace(Exp, "{module N={let a=1\n  §}§;\n  let b=2}"),
  brace(Exp, "1:{module N:{let a:Int\n  §}§;\n  let b:Int}"),
  brace(
    Exp,
    "module M = {module N = {let a = 1;\n    let b = 2§}§;\n  let c = 3\n} in M.c",
  ),
  brace(
    Exp,
    "module M = {\n  module N = {let a = 1;\n    let b = 2§}§;\n  let c = 3\n} in M.c",
  ),
  /* A line beyond the opening row continues an ordinary operand.
     A member starting on its own line has its own written indentation. */
  unfinished(Exp, "1:{let a:(\n  Int}", "1:{let a:(Int)}"),
  unfinished(Exp, "{type A=(\n  Int}", "{type A=(Int)}"),
  unfinished(
    Exp,
    "{\n  let a=if true then\n  1}",
    "{let a=if true then ? else 1}",
  ),
  unfinished(
    Mod,
    "module M = {let q = (1\n  let next = 1;\n  let after = 2\n};\nM.next",
    "module M={let q=(1);let next=1;let after=2};M.next",
  ),
  unfinished(
    Exp,
    "module M = {let q = (1\n  let next = 1;\n  let after = 2\n} in M.next",
    "module M={let q=(1);let next=1;let after=2} in M.next",
  ),
  unfinished(
    Mod,
    "module M = {let q = (1 +\n    2\n  let next = 1\n};\nM.next",
    "module M={let q=(1+2);let next=1};M.next",
  ),
  unfinished(
    Mod,
    "module M = {let q = (1 +\n               2\n  let next = 1\n};\nM.next",
    "module M={let q=(1+2);let next=1};M.next",
  ),
  unfinished(
    Mod,
    "module M = {let q = (1\n    let next = 1;\n    let after = 2\n};\nM.next",
    "module M={let q=(1);let next=1;let after=2};M.next",
  ),
  unfinished(
    Exp,
    "module M = { let a = 1 M.a",
    "module M = { let a = 1 }in M.a",
  ),
  unfinished(
    Exp,
    "module Counter = {\n  let start = 0;\n  let q = 1 +\n  let next = start + 1;\n  let after = next + 1\n} in\nCounter.after",
    "module Counter = { let start=0; let q=1+?; let next=start+1; let after=next+1 } in Counter.after",
  ),
  chips(Mod, "f(1¦\nlet y = 2", [")"], [")", ";"]),
  chips(Exp, "f(1¦\nlet y = 2", [")"], [")", "in"]),
  chips(Mod, "test 1 ==¦\nlet y = 2", ["end"], ["end", ";"]),
  chips(Exp, "{f(1¦\nlet y = 2}", [")", ";"], [")", ";"]),
  as_written(
    Exp,
    "module M = {\n  let f =\n  fun x -> x;\n  let g = f(1)\n} in\nM.g",
  ),
  as_written(Mod, "let total = 1 +\n2;\ntotal"),
  as_written(Mod, "type T =\n+ A\n+ B;\nlet t : T = A;\nt"),
  as_written(Exp, "let m = ({ type U = (); type V =\n+ Gx }) in [1]"),
];

let written = (root, marked, keys, expected) =>
  test_case(
    Sort.show(root) ++ " " ++ name(marked) ++ " add " ++ name(keys),
    Token.length(keys) > 14 ? `Slow : `Quick,
    () =>
    placement(~root, type_here(root, marked, keys), expected)
  );

let lines = z =>
  MakeTerm.semantic_source(z)
  |> Print.print_seg
  |> String.split_lines
  |> List.map(~f=String.strip);

/* An operator or the rest of an if continues the member at every key. */
let continues = (root, marked, keys) =>
  test_case(
    "continues " ++ name(marked) ++ " with " ++ name(keys),
    `Slow,
    () => {
      let each = (_, z) =>
        List.iter(lines(z), ~f=line =>
          check(bool, line, false, String.is_prefix(line, ~prefix="~"))
        );
      ignore(type_here(~each, root, marked, "\n" ++ keys));
    },
  );

let after = "let a = 1;\nlet x = a + 1¦";
let in_module = body =>
  "module M = {\n  "
  ++ String.substr_replace_all(body, ~pattern="\n", ~with_="\n  ")
  ++ "\n} in M.x";

let tile = (z, label) =>
  Test_Editing.find_tiles_by_label(label, MakeTerm.semantic_source(z))
  |> List.hd_exn;

/* A gap on the new line separates the two members even before Tab. */
let head = (~expected=?, root, marked, keys) =>
  test_case(
    Sort.show(root) ++ " new member " ++ keys ++ " in " ++ name(marked),
    `Quick,
    () => {
      let z = type_here(root, marked, "\n" ++ keys);
      let want = Option.value(expected, ~default="~" ++ keys);
      check(
        bool,
        String.concat(lines(z), ~sep="\n"),
        true,
        List.mem(lines(z), want, ~equal=String.equal),
      );
    },
  );

/* A partial word which can continue the line above keeps its
   infix form. Only an actual obligation may claim it as a prefix. */
let claimed = (~root, z, label) => {
  let word = tile(z, [label]);
  let r =
    CanonicalCompletion.complete_items(
      ~sort=root,
      MakeTerm.semantic_source(z),
    );
  List.exists(r.shard_records, ~f=(record: CanonicalCompletion.shard_record) =>
    List.exists(record.prefixes, ~f=(p: Language.IdTagged.IdTag.shard_prefix) =>
      Id.equal(p.token_id, word.id)
    )
  );
};

let prefix = (root, marked, text, lines_expected) =>
  test_case(
    Sort.show(root) ++ " prefix of " ++ text ++ " in " ++ name(marked),
    `Slow,
    () => {
      let each = (k, z) =>
        if (k >= 1 && k <= 3) {
          let expected = List.nth_exn(lines_expected, k - 1);
          let tok = String.prefix(text, k);
          check(
            bool,
            expected ++ " in " ++ String.concat(lines(z), ~sep="\n"),
            true,
            List.mem(lines(z), expected, ~equal=String.equal),
          );
          check(
            bool,
            "no delimiter expected",
            false,
            claimed(~root, z, tok),
          );
        };
      let z = type_here(~each, root, marked, "\n" ++ text);
      if (String.is_prefix(text, ~prefix="type")) {
        check(
          bool,
          "type member",
          true,
          Sort.equal(tile(z, ["type", "="]).sort, Mod),
        );
      } else {
        check(
          bool,
          "test member",
          true,
          List.mem(lines(z), "~test 1 == 1 end", ~equal=String.equal),
        );
      };
    },
  );

let after_type = (keys, label) =>
  test_case(
    "after type T = Int insert " ++ keys,
    `Slow,
    () => {
      let z =
        type_here(
          Exp,
          "module M = {\n  type T = Int¦\n} in\nM",
          "\n" ++ keys,
        );
      check(bool, "expression", true, Sort.equal(tile(z, label).sort, Exp));
      check(bool, "type", true, Sort.equal(tile(z, ["Int"]).sort, Typ));
    },
  );

/* A typed in can turn a member head into an expression. Compare
   completed lines and terms after typing, pasting, parsing and loading. */
let entered = (root, text) =>
  test_case(
    "entry " ++ Sort.show(root) ++ " " ++ name(text),
    Token.length(text) > 18 ? `Slow : `Quick,
    () => {
      let read = z => {
        after_key(~root, z);
        let source = MakeTerm.semantic_source(z);
        let result = CanonicalCompletion.complete_items(~sort=root, source);
        let printed =
          Print.print_seg(result.completed_seg)
          |> String.split_lines
          |> List.map(~f=String.strip)
          |> List.filter(~f=s => !String.is_empty(s));
        (printed, completed_term(~root, z));
      };
      let reference =
        PersistentZipper.parse_text(~source="members", ~root, text)
        |> Option.value_exn;
      let (written, term) = read(reference);
      let expect = (how, z) => {
        let (actual, got) = read(z);
        check(list(string), how, written, actual);
        check(bool, how, true, Language.Printed.equal.exp(term, got));
      };
      expect("keys", type_here(root, "¦", text));
      expect(
        "paste",
        press(
          ~root,
          ~settings=Language.CoreSettings.on,
          Zipper.init(),
          Paste(text),
        ),
      );
      expect("parser", loaded(~root, text));
    },
  );

let signature = "module M : {\n  let x : Int¦\n} = {\n  let x = 1\n} in M.x";

let heads = [
  head(Mod, after, "let z = 1"),
  head(Exp, in_module(after), "let z = 1"),
  head(Exp, in_module(after), "type T = Int"),
  head(Exp, in_module(after), "module N = {}"),
  head(Exp, signature, "let y : Int"),
  head(Exp, signature, "module N : {}"),
  head(Exp, "module M : {\n  let x¦\n} = {let x=1} in M.x", "let y : Int"),
  head(
    Exp,
    "module M : {\n  module N : {}¦\n} = {module N={}} in 1",
    "let y : Int",
  ),
  head(
    ~expected="~let z = 1~",
    Exp,
    "module M = {\n  let x = 1;\n  let next = (x + 1¦\n  let after = next + 1\n} in M.after",
    "let z = 1",
  ),
  test_case(
    "a second let in the same line of a signature",
    `Quick,
    () => {
      let z = type_here(Exp, signature, " let y : Int");
      check(
        bool,
        "missing separator",
        true,
        List.mem(lines(z), "let x : Int ~let y : Int", ~equal=String.equal),
      );
    },
  ),
  prefix(Exp, in_module(after), "test 1 == 1 end", ["t?", "te?", "tes?"]),
  prefix(Mod, after, "test 1 == 1 end", ["t?", "te?", "tes?"]),
  prefix(
    Exp,
    "module M = {\n  let a = 1;\n  let b = 2¦",
    "type T = Int",
    ["t?", "~ty", "~typ"],
  ),
  after_type("fun x -> x", ["fun", "->"]),
  after_type("if true then 1 else 2", ["if", "then", "else"]),
  test_case(
    "th under an if with and without then",
    `Quick,
    () => {
      let owed = type_here(Exp, "let c = true in\nif c¦\nelse 2", "\nth");
      let paid =
        type_here(Exp, "let c = true in\nif c then 1¦\nelse 2", "\nth");
      check(
        bool,
        "still expects then",
        true,
        Form.equal(tile(owed, ["th"]).form, Form.TokInfix("th")),
      );
      check(bool, "then written", true, !claimed(~root=Exp, paid, "th"));
      /* The middle delimiter needs an operand on each side before
         the reader can use this token for it. */
      let between =
        type_here(Exp, "let c = true in\nif c¦\nelse 2", "\nth 1");
      check(bool, "then claimed", true, claimed(~root=Exp, between, "th"));
      check(
        bool,
        "part of if",
        false,
        List.mem(lines(owed), "~th", ~equal=String.equal),
      );
      check(
        bool,
        "nothing owed",
        true,
        List.mem(lines(paid), "th?", ~equal=String.equal),
      );
    },
  ),
  test_case(
    "parentheses after a possible delimiter and after a name",
    `Quick,
    () => {
      let z = type_here(Exp, "¦", "let a = 1\nt\ni\nen (2)");
      check(
        bool,
        "grouped",
        true,
        Form.equal(tile(z, ["(", ")"]).form, Form.Compound(Parens)),
      );
      let applied = type_here(Exp, "¦", "en (2)");
      check(
        bool,
        "applied",
        true,
        Form.equal(tile(applied, ["(", ")"]).form, Form.Compound(Ap)),
      );
    },
  ),
  test_case(
    "i after a let in an unsettled line",
    `Quick,
    () => {
      let z = type_here(Mod, "¦", "y\nth\n= let y = 1\ni");
      check(
        bool,
        "prefix of in",
        true,
        Form.equal(tile(z, ["i"]).form, Form.TokInfix("i")),
      );
    },
  ),
  written(
    Exp,
    "let a = 1 in\nlet b = a + 1¦",
    "\nte",
    "let a=1 in let b=a+1 te ? in ?",
  ),
  written(
    Exp,
    "let a = 1 in\nlet b = a + 1¦",
    "\nl",
    "let a=1 in let b=a+1 in l",
  ),
  written(
    Exp,
    "let a = 1 in\nlet b = a + 1¦",
    "\ni",
    "let a=1 in let b=a+1 in ?",
  ),
  written(
    Exp,
    "let b = if true¦",
    "\nth",
    "let b=if true then ? else ? in ?",
  ),
  written(
    Exp,
    "let a = 1 in\nlet b = a + 1¦",
    "\n+ 2",
    "let a=1 in let b=a+1+2 in ?",
  ),
  written(
    Mod,
    "let price = 3;¦",
    "\nlet tax = case 1 | 1 => 2\nlet e = 1",
    "let price=3;let tax=case 1|1=>2 end;let e=1",
  ),
  written(
    Mod,
    "let a = 1;¦\na",
    "\nmodule Shop = {\nlet price = 3;\n\nlet count = price",
    "let a=1;module Shop={let price=3;let count=price}~a",
  ),
  written(
    Exp,
    "module Shop = {\n  let price = 3;¦\n  let count = 2\n} in Shop.price",
    "\nlet tax = (1;\nlet z = 2;",
    "module Shop={let price=3;let tax=(1);let z=2;let count=2} in Shop.price",
  ),
  written(
    Exp,
    in_module(after),
    "\n  let z = 1",
    "module M={let a=1; let x=a+1~let z=1} in M.x",
  ),
];

let entries = [
  entered(Exp, "module M = {\nlet b = 2 in b\n} in\n1"),
  entered(Exp, "module M = {\nlet a = 1;\nlet b = 2 in b\n} in\n1"),
  entered(Mod, "let a = 1;\nlet b = 2 in let c = b in\nc;\nlet d = 3"),
  entered(Mod, "type T = Int in 1;\nlet d = 3"),
  entered(Mod, "let b = 2 index;\nlet d = 3"),
  entered(Mod, "type T = Int index;\nlet d = 3"),
  entered(Mod, "let b = index;\nlet d = 3"),
  entered(Mod, "let b = 2 in let c = 3 index;\nlet d = 3"),
  entered(Exp, "module M = {\nlet a = 1;\nlet b = 2 index\n} in\n1"),
  entered(Mod, "let a =\nlet b = 2 in\nb;\nlet d = 3"),
  entered(Mod, "let f = fun x ->\nlet b = x in\nb;\nlet d = 3"),
  entered(Mod, "let a = 1 +\nlet b = 2 in\nb;\nlet d = 3"),
  entered(Exp, "module M = {\n  let a =\n  let b = 2 in\n  b\n} in\nM.a"),
  entered(Mod, "let b = case let x = 1 in x | 1 => 2 end;\nlet d = 3"),
  entered(Mod, "let a = 1;\nt\nth\nte\nlet d = 3;"),
  entered(Exp, "let a = 1 in\na\nt\nel\nth"),
  entered(Exp, "if true\nth 1\nel 2"),
  entered(Exp, "if (true\nth) else 2"),
  entered(Mod, "let a = (1 + 2)\nth\nlet b = 2;"),
  entered(Mod, "let a = (if true\nth);\nlet b = 2;"),
  entered(Mod, "let a = 1);\nlet b = 2;"),
  entered(Mod, "let a = 1};\nt\nlet b = 2;"),
  entered(Mod, "let a = 1 end;\nlet b = 2;"),
  entered(Exp, "let a = 1 then 2 in\nth"),
];

/* A letter can start a member while its enclosing brace is still open.
   The first t can continue the item above until it becomes ty. */
let fresh_line = (root, (line, result)) => {
  let end_ = Sort.equal(root, Mod) ? "}" : "} in ?";
  written(
    root,
    "module M = {\n  let a = 1¦",
    "\n" ++ line,
    "module M = {let a=1" ++ result ++ end_,
  );
};

let entering =
  [
    continues(Mod, after, "+ 2"),
    continues(Exp, in_module(after), "+ 2"),
    continues(Mod, "let a = 1;\nlet x = if a == 1¦", "then 2\nelse 3;"),
    continues(
      Exp,
      in_module("let a = 1;\nlet x = if a == 1¦"),
      "then 2\nelse 3",
    ),
    written(
      Exp,
      "module Shop = {\n  let price = 3;¦\n  let count = 2\n} in Shop.price",
      "\nlet tax = (1\nlet z = (2",
      "module Shop = {let price=3;let tax=(1);let z=(2);let count=2} in Shop.price",
    ),
    written(
      Exp,
      "let a = 1 in¦\na",
      "\nmodule Shop = {\nlet price = 3;\n\nlet count = price",
      "let a=1 in module Shop={let price=3;let count=price} in a",
    ),
    written(
      Exp,
      "module H={\n  let a=1 in¦\n  let b=a in\n  b;\n  let z=4\n} in H.z",
      "\nlet c = 2",
      "module H={let a=1 in let c=2 in let b=a in b;let z=4} in H.z",
    ),
    written(
      Exp,
      "module M = {\n    let a = 1;¦\n    let x = 2\n} in M.x",
      "\nlet q = 1 +",
      "module M={let a=1;let q=1+?;let x=2} in M.x",
    ),
  ]
  @ heads
  @ entries
  @ List.concat_map([Sort.Exp, Mod], ~f=root =>
      List.map(
        [
          ("fun x -> x", "~fun x -> x"),
          ("1 + 2", "~1 + 2"),
          ("t", "t?"),
          ("ty", "~ty"),
          ("typ", "~typ"),
        ],
        ~f=fresh_line(root),
      )
    );

let tests = (
  "MemberLines",
  entering
  @ boundaries
  @ formatted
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
