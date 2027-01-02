open Haz3lcore;
open Language;
module Order = Test_TypingOrder;

/* All five ways of entering an unfinished module yield the expected
   member value. Quick examples take turns trying two ways each. */
let value = (~speed=`Quick, source, expected) =>
  Alcotest.test_case(
    String.escaped(source),
    speed,
    () => {
      let check = (how, z) => {
        Test_ItemCompletionLaw.after_key(~root=Exp, z);
        Alcotest.(check(string))(how, expected, Order.value_of(z));
      };
      let ways = [
        ("keys", () => Order.enter(Typed, Zipper.init(), source)),
        ("paste", () => Order.enter(Pasted, Zipper.init(), source)),
        (
          "whole",
          () => Order.typed_zipper(source, ~root=Exp) |> Option.value_exn,
        ),
        ("read", () => Test_ItemCompletionLaw.loaded(~root=Exp, source)),
        (
          "load",
          () =>
            PersistentZipper.parse_text(~source="members", ~root=Exp, source)
            |> Option.value_exn,
        ),
      ];
      QuickAndSlow.share(~quick=2, ~key=source, ways)
      |> List.iter(~f=((how, read)) => check(how, read()));
    },
  );

let unfinished = [
  ("let a=", "let a=?"),
  ("let a=1+", "let a=1+?"),
  ("let a=let x=1", "let a=let x=1 in ?"),
  ("let a=type T=Int", "let a=type T=Int in ?"),
  ("let a=module N={}", "let a=module N={} in ?"),
  ("let a", "let a=?"),
  ("type T=", "type T=?"),
  ("module N=", "module N=?"),
  ("let a=fun x", "let a=fun x->?"),
  ("let a=if true then 1", "let a=if true then 1 else ?"),
  ("let a=if true", "let a=if true then ? else ?"),
  ("let a=(", "let a=(?)"),
  ("let a=[1,2", "let a=[1,2]"),
  ("let a=case 1 | _=>2", "let a=case 1 | _=>2 end"),
  ("test 1 == 1", "test 1 == 1 end"),
  ("type T", "type T=?"),
  ("module N", "module N=?"),
];

let specs = [
  ("let a:", "let a:?"),
  ("type T=", "type T=?"),
  ("module A:", "module A:?"),
  ("let a:Int ->", "let a:Int -> ?"),
];

let definition =
  QCheck.Gen.(
    map(
      Test_ReadBack.module_definition(1),
      pair(int_bound(7), int_bound(99)),
    )
  );
let specification =
  QCheck.Gen.oneof_list(["let b:Int", "type B=Int", "module B:{}"]);

let member_cases = (~deleting) => {
  open QCheck.Gen;
  let* (prefix, first, next) =
    oneof([
      map2((l, r) => ("", l, r), oneof_list(unfinished), definition),
      map2(
        (l, r) => ("1:", l, r),
        oneof_list(specs),
        oneof_list(["let b:Int", "type B=Int", "module N:{}"]),
      ),
    ]);
  let* semi = bool;
  let* trail = bool;
  let+ white = oneof_list(["\n", "\n  ", " #c#\n", "\n#c# ", "\n\n"]);
  let last =
    !trail ? "" : String.is_empty(prefix) ? ";\nlet z=3" : ";\nlet z:Int";
  let wrap = left => prefix ++ "{" ++ left ++ white ++ next ++ last ++ "}";
  let (start, full) = first;
  let ending = semi ? ";" : "";
  let cut =
    if (deleting) {
      let suffix =
        String.chop_prefix_exn(full, ~prefix=start)
        |> String.substr_replace_all(~pattern="?", ~with_="x");
      "§" ++ suffix ++ (semi ? "" : ";") ++ "§";
    } else {
      "";
    };
  (wrap(start ++ cut ++ ending), wrap(full ++ ";"));
};

/* Completing a member on the line above a declaration reads both as
   if the missing pieces of the first and the semicolon were written. */
let separate_members = (~deleting=false, (source, written)) => {
  let expect = AtOnce.exp(written);
  let check = (how, z) => {
    Test_ItemCompletionLaw.after_key(~root=Exp, z);
    let got = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
    Printed.equal.exp(expect, got)
    || QCheck.Test.fail_reportf(
         "%s separate_members %S gave %S, expected %S",
         how,
         source,
         Test_ModulePrinting.printed(got),
         written,
       );
  };
  if (deleting) {
    let (_, z, _) = Test_CompletionBoundaries.erase(~root=Exp, source);
    check("deleted", z);
  } else {
    check("typed", Order.typed_zipper(source, ~root=Exp) |> Option.value_exn)
    && check("pasted", Order.enter(Pasted, Zipper.init(), source))
    && check(
         "loaded",
         PersistentZipper.parse_text(~source="members", ~root=Exp, source)
         |> Option.value_exn,
       );
  };
};

/* Backspacing a separator and its left operand must not leave an
   already complete member in the operand's place. */
let deleted = (source, written) =>
  Alcotest.test_case(
    Test_CompletionBoundaries.name(source),
    `Quick,
    () => {
      let _ = separate_members(~deleting=true, (source, written));
      ();
    },
  );

let erased_members = [
  deleted("1:{let a:§x;§\nlet b:B}", "1:{let a:?;\nlet b:B}"),
  deleted("{let a=§x;§\nlet b=2}", "{let a=?;\nlet b=2}"),
  deleted("{let a=1+§x;§ #c#\nmodule N={}}", "{let a=1+?;\nmodule N={}}"),
  deleted("1:{type T=§A;§\ntype B=B}", "1:{type T=?;\ntype B=B}"),
];

/* Break several definitions at once, including a missing word inside
   a definition and a missing delimiter just before a separator. */
let damaged = size => {
  open QCheck.Gen;
  let line = {
    let* rhs =
      oneof_list([
        "(1§)§",
        "[1§]§",
        "[1,(2§)]§",
        "(1;2§)§",
        "if true then 1 §else§ 2",
        "case 1 | 1 => 2 §end§",
      ]);
    let* keep = int_bound(2);
    let* semicolon = oneof_list([";", ";", "§;§"]);
    let+ gap = oneof_list(["", "", "\n", " #c#"]);
    (rhs, keep, semicolon, gap);
  };
  let* rows = list_size(int_range(2, size), line);
  let+ (root, nested) =
    size == 2
      ? return((Sort.Mod, false))
      : oneof_list([(Sort.Exp, true), (Mod, true), (Mod, false)]);
  let names = List.init(List.length(rows), ~f=i => "a" ++ Int.to_string(i));
  let line = nested ? "\n  " : "\n";
  let block =
    List.mapi(
      rows,
      ~f=(i, (rhs, keep, sep, gap)) => {
        let intact = i > 0 && keep == 0;
        let rhs =
          intact
            ? String.substr_replace_all(rhs, ~pattern="§", ~with_="") : rhs;
        let ending =
          i == List.length(rows) - 1 ? "" : (intact ? ";" : sep) ++ gap;
        "let " ++ List.nth_exn(names, i) ++ "=" ++ rhs ++ ending;
      },
    )
    |> String.concat(~sep=line);
  let text =
    !nested
      ? block
      : "module M={"
        ++ line
        ++ block
        ++ "\n}"
        ++ (Sort.equal(root, Mod) ? ";\nlet z=M.a0" : " in M.a0");
  ((root, nested), text, names);
};

/* The three wrappers are exactly the choices made by damaged. */
let member_body = (~root, ~nested, z) => {
  let term = Test_ItemCompletionLaw.completed_term(~root, z);
  switch (root, nested, term.term) {
  | (Exp, true, ModuleExp(_, body, _))
  | (
      Mod,
      true,
      Module([{ term: ModuleMod(_, body), _ }, { term: ModLet(_), _ }]),
    ) => body
  | (Mod, false, Module(_)) => term
  | _ =>
    QCheck.Test.fail_reportf(
      "wrong wrapper for %s at %s in %S",
      nested ? "a nested module" : "bare members",
      Sort.show(root),
      Test_ModulePrinting.printed(term),
    )
  };
};

/* Even with several missing delimiters, each written binder is a
   separate member, in order, by deletion and by typing the surviving text. */
let every_member = (((root, nested), text, names)) => {
  let check = (how, z) => {
    let body = member_body(~root, ~nested, z);
    let actual =
      switch (body.term) {
      | Module(items) =>
        List.mapi(items, ~f=(i, item: Mod.t) =>
          switch (item.term) {
          | ModLet(_) => Mod.bound_names(item)
          /* Every generated row starts with let, including damaged rows. */
          | _ =>
            QCheck.Test.fail_reportf(
              "%s expected a let at item %d in %S, got %s",
              how,
              i,
              text,
              Mod.show_cls(Mod.cls_of_term(item.term)),
            )
          }
        )
      /* Damage is confined to the definitions and their separators. */
      | _ =>
        QCheck.Test.fail_reportf(
          "%s expected a module body in %S, got %S",
          how,
          text,
          Test_ModulePrinting.printed(body),
        )
      };
    List.equal(
      List.equal(String.equal),
      List.map(names, ~f=n => [n]),
      actual,
    )
    || QCheck.Test.fail_reportf(
         "%s every_member in %S gave %S",
         how,
         text,
         Test_ModulePrinting.printed(body),
       );
  };
  let (_, erased, _) = Test_CompletionBoundaries.erase(~root, text);
  let rest = Order.print(MakeTerm.semantic_source(erased));
  let typed = Order.typed_zipper(~root, rest) |> Option.value_exn;
  Test_ItemCompletionLaw.after_key(~root, typed);
  check("backspaced", erased) && check("typed", typed);
};

let damaged_cases = size =>
  QCheck.make(damaged(size), ~print=(((root, _), text, _)) =>
    Sort.show(root) ++ " " ++ text
  );

let key = (z, action) => {
  open Test_ItemCompletionLaw;
  let z = perform(~root=Exp, z, action);
  after_key(~root=Exp, z);
  z;
};

/* Check every prefix on a fresh line just after the first separator. */
let type_above = (z, input) => {
  open Test_ItemCompletionLaw;
  let at = before_token(z, ";");
  let start =
    key(
      z,
      Move(
        Point(
          {
            ...at,
            col: at.col + 1,
          },
          None,
        ),
      ),
    );
  List.fold(Token.to_list("\n" ++ input), ~init=start, ~f=(z, k) =>
    key(z, Insert(k))
  );
};

let accepted_cases = {
  open QCheck.Gen;
  let above = (source, forms) =>
    map(((input, _)) => (source, input), oneof_list(forms));
  QCheck.make(
    oneof([
      above("{let a=\nlet b=2}", unfinished),
      above("1:{let a:\nlet b:Int}", specs),
    ]),
    ~print=QCheck.Print.pair(QCheck.Print.string, QCheck.Print.string),
  );
};

/* A separator we accepted and the one suggested next must coexist. */
let accepted = (how, text, input) => {
  open Test_ItemCompletionLaw;
  let z = Order.enter(how, Zipper.init(), text);
  let start = perform(~root=Exp, z, ApplyCompletion(All));
  let semis = EditingPrelude.find_tiles(Tile.is_semi);
  let original = List.hd_exn(semis(MakeTerm.semantic_source(start)));
  let finish = type_above(start, input);
  let result = whole_read(~sort=Exp, MakeTerm.semantic_source(finish));
  let both = semis(result.completed_seg);
  List.length(both) == 2
  && List.exists(both, ~f=(t: Tile.t) => Id.equal(t.id, original.id))
  || QCheck.Test.fail_reportf("accepted %S above %S", input, text);
};

/* Check actual keys at the border, including every intermediate completion. */
let add_above = ((input, expected)) => {
  open Test_ItemCompletionLaw;
  let original = "module M={let p=3;\nlet b=4; let c=p*b} in M.c";
  let z = loaded(~root=Exp, original);
  let finish = type_above(z, input);
  let actual = MakeTerm.from_zip_for_sem(finish, ~root=Exp).term;
  let written =
    String.substr_replace_first(
      original,
      ~pattern=";\n",
      ~with_=";\n" ++ expected ++ ";\n",
    );
  Printed.equal.exp(AtOnce.exp(written), actual)
  || QCheck.Test.fail_reportf(
       "add_above %S in %S gave %S",
       input,
       original,
       Test_ModulePrinting.printed(actual),
     );
};

let open_body = (source, written) =>
  Alcotest.test_case(String.escaped(source), `Quick, () =>
    ignore(separate_members((source, written)))
  );

/* Tab at the supplied semicolon writes just this repair. */
let commit_separator = (left, right) => {
  let z = Test_ItemCompletionLaw.loaded(~root=Exp, left ++ "\n" ++ right);
  let shows_semi = z =>
    switch (CompletionQuery.chip_at_caret(z)) {
    | Some({ delimiters: [{ text: ";", _ }, ..._], _ }) => true
    | _ => false
    };
  let at = List.find_exn(Test_TabDispatch.positions(z), ~f=shows_semi);
  let result = key(at, Option.value_exn(CompletionQuery.tab_action(at)));
  let text = Order.print(MakeTerm.semantic_source(result));
  Alcotest.(check(string))("committed", left ++ ";\n" ++ right, text);
};

let indented = (~root, text) => {
  let z = Test_ItemCompletionLaw.loaded(~root, text);
  switch (
    Test_Editing.perform_one(
      ~settings=CoreSettings.on,
      ~statics=CachedStatics.empty,
      ~syntax=CachedSyntax.init(z),
      ~root,
      Format(Indent),
      z,
    )
  ) {
  | Ok(z) => Order.print(MakeTerm.semantic_source(z))
  | Error(_) => QCheck.Test.fail_reportf("Indent refused %S", text)
  };
};

let layouts = {
  open QCheck.Gen;
  let* (root, first, next) =
    oneof([
      map2(
        (a, b) => (Sort.Mod, a, b),
        oneof_list([
          "let a=1",
          "let a=",
          "let f=fun x ->\n  x",
          "type T=Int",
        ]),
        definition,
      ),
      map2(
        (a, b) => (Sort.Sig, a, b),
        oneof_list([
          "let a:Int",
          "type T=Int",
          "type T=\n  Int",
          "module N:{}",
        ]),
        specification,
      ),
    ]);
  let* n = int_bound(6);
  let+ nested = bool;
  let next = String.make(n, ' ') ++ next;
  nested
    ? (
      Sort.Exp,
      (Sort.equal(root, Mod) ? "{\n" : "1:{\n") ++ first,
      next ++ "\n}",
    )
    : (root, first, next);
};

/* The next member starts in the body's column, even if the previous
   definition or specification extends over several lines. */
let at_member_level = (~root, right, text) => {
  let indent = Sort.equal(root, Exp) ? "  " : "";
  let expected = "\n" ++ indent ++ String.lstrip(right);
  String.is_suffix(text, ~suffix=expected)
  || QCheck.Test.fail_reportf(
       "at_member_level expected suffix %S in %S",
       expected,
       text,
     );
};

/* Indenting an already indented body leaves even an unfinished member alone. */
let stable_indent = (~root, text) => {
  let again = indented(~root, text);
  String.equal(text, again)
  || QCheck.Test.fail_reportf("stable_indent changed %S to %S", text, again);
};

/* Removing a member separator at a line break leaves the indentation unchanged. */
let same_indentation = (~root, missing, written) =>
  String.equal(
    missing,
    String.substr_replace_first(written, ~pattern=";\n", ~with_="\n"),
  )
  || QCheck.Test.fail_reportf(
       "same_indentation at %s gave %S and %S",
       Sort.show(root),
       missing,
       written,
     );

let member_indentation = ((root, left, right)) => {
  let format = sep => indented(~root, left ++ sep ++ "\n" ++ right);
  let missing = format("");
  let written = format(";");
  at_member_level(~root, right, written)
  && same_indentation(~root, missing, written)
  && stable_indent(~root, written)
  && stable_indent(~root, missing);
};

/* With a written separator or without one, each member starts in
   its body's column. A top-level module has no enclosing braces. */
let indent_case = (root, left, right, expected) =>
  Alcotest.test_case(String.escaped(left ++ "\n" ++ right), `Quick, () => {
    List.iter(
      ["", ";"],
      ~f=sep => {
        let text = left ++ sep ++ "\n" ++ right;
        let output = indented(~root, text);
        Alcotest.(check(string))("indent " ++ text, expected(sep), output);
      },
    )
  });

let newline = (root, text, expected) =>
  Alcotest.test_case(
    "Enter after " ++ String.escaped(text),
    `Quick,
    () => {
      let actual =
        List.fold(
          Token.to_list(text ++ "\nlet"), ~init=Zipper.init(), ~f=(z, k) =>
          Test_ItemCompletionLaw.perform(~root, z, Insert(k))
        );
      Alcotest.(check(string))(
        "entered",
        expected,
        Order.print(MakeTerm.semantic_source(actual)),
      );
    },
  );

let editor_text = z => Order.print(MakeTerm.semantic_source(z));

/* Enter stays inside an open delimiter even when the module is closed. */
/* The first member owns the same column on the brace line and on
   a line of its own. Enter in its child goes one step deeper. */
let enter_inside = left =>
  Alcotest.test_case(
    "Enter in " ++ String.escaped(left),
    `Quick,
    () => {
      let z = Test_TabDispatch.padding_zipper(left ++ "¦\n}");
      let result = key(z, Insert("\n"));
      Alcotest.(check(string))(
        "indent",
        left ++ "\n    \n}",
        editor_text(result),
      );
    },
  );

let before_brace = {
  open QCheck.Gen;
  let* left =
    oneof([
      map(s => "{" ++ s, definition),
      map(s => "1:{" ++ s, specification),
    ]);
  let* semi = bool;
  let+ extra = bool;
  (left ++ (semi ? ";" : ""), extra);
};

/* Backspace removes one extra space and joins a fresh member line in one press. */
let join_member = ((left, extra)) => {
  /* A gap can have a visible column of its own, as in {let x=1 2}.
     Move from the closing brace, independently of the input width. */
  let z = Test_ItemCompletionLaw.loaded(~root=Exp, left ++ "}");
  let at = key(key(z, Move(End)), Move(Local(Left, ByChar)));
  let before = String.chop_suffix_exn(editor_text(at), ~suffix="}");
  let show = Test_TabDispatch.state_string;
  let back = z => key(z, Destruct(Local(Left, ByChar)));
  let fresh = key(at, Insert("\n"));
  let once = extra ? back(key(fresh, Insert(" "))) : fresh;
  let joined = back(once);
  String.equal(editor_text(fresh), before ++ "\n  }")
  && String.equal(show(once), show(fresh))
  && String.equal(show(joined), show(at))
  || QCheck.Test.fail_reportf(
       "join_member %S gave %S, %S, %S",
       show(at),
       show(fresh),
       show(once),
       show(joined),
     );
};

/* Tab realizes the offered completion. The next declaration is still a
   member, and the body filled at the caret survives text recovery. */
let tab_before_member = (((left, filled_body), white, right)) => {
  let tail = white ++ right ++ "}";
  let start = Test_TabDispatch.padding_zipper("{" ++ left ++ "¦" ++ tail);
  let preview = MakeTerm.from_zip_for_sem(start, ~root=Exp).term;
  let tab =
    switch (CompletionQuery.tab_action(start)) {
    | Some(a) => a
    | None =>
      QCheck.Test.fail_reportf(
        "tab_before_member has no Tab at %S",
        Test_Editing.printer(start),
      )
    };
  let accepted = key(start, tab);
  let filled = key(accepted, Insert("0"));
  let reads = (step, z, term) => {
    let actual = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
    Printed.equal.exp(actual, term)
    || QCheck.Test.fail_reportf(
         "tab_before_member %S after %s gave %S (%s), expected %s",
         Test_Editing.printer(start),
         step,
         Test_Editing.printer(z),
         Test_ModulePrinting.printed(actual),
         Test_ModulePrinting.printed(term),
       );
  };
  let expected = AtOnce.exp("{" ++ filled_body ++ ";" ++ tail);
  let backup = PersistentZipper.persist(filled).backup_text;
  reads("Tab", accepted, preview)
  && reads("filling the body", filled, expected)
  && reads(
       "text recovery",
       PersistentZipper.from_backup_text(backup, ~root=Exp),
       expected,
     );
};

let inner_definitions = {
  let with_in = header => {
    let filled = header ++ " in 0";
    [(header, filled), (header ++ " i", filled)];
  };
  [
    ("let a=let x=", "let a=let x=? in 0"),
    ("let a=let x=let y=1", "let a=let x=let y=1 in 0 in ?"),
  ]
  @ with_in("let a=theorem x=1")
  @ List.concat_map(unfinished, ~f=((header, complete)) =>
      String.equal(complete, header ++ " in ?") ? with_in(header) : []
    );
};

/* With the editor's statics Cmd+D grows through a member to the
   enclosing module. The term of a separator is its member list. */
let cmd_d = (~root, ~name, ~n, ~init, ~goal) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let (z, point) = Test_TabDispatch.marked_point(~root, init);
      let settings = Test_Editing.default_settings;
      let statics =
        CachedStatics.init(
          ~settings,
          ~stitch=Fun.id,
          ~is_dynamic_term=false,
          ~root,
          z,
        );
      let step = (z, action) =>
        Test_Editing.perform_one(~settings, ~root, ~statics, action, z);
      let must = (z, action) =>
        switch (step(z, action)) {
        | Ok(z) => z
        | Error(e) => Alcotest.fail(Action.Failure.show(e))
        };
      let start = must(z, Move(Point(point, None)));
      let press = Action.Select(Term(Current));
      let before = Fn.apply_n_times(~n=n - 1, must(_, press), start);
      let result =
        switch (step(before, press)) {
        | Error(e) => Action.Failure.show(e)
        | Ok(z) => Test_Editing.printer(z)
        };
      Alcotest.(check(string))(name, goal, result);
    },
  );

let counter = (~root) =>
  "module Counter = {\n  let start = 0;\n  let next = ¦start + 1;\n  let after = next + 1\n}"
  ++ (Sort.equal(root, Sort.Mod) ? ";\n" : " in\n")
  ++ "Counter.after";

/* a member grows to its module, as a definition grows to its body */
let module_select_tests = [
  cmd_d(
    ~root=Exp,
    ~name="Select term at a module member separator",
    ~n=1,
    ~init="module M = { let a = 1;¦ let b = 2 } in M.a",
    ~goal="module M = §{ let a = 1; let b = 2 }¦ in M.a",
  ),
  cmd_d(
    ~root=Mod,
    ~name="Select term at a separator in a file of members",
    ~n=1,
    ~init="let a = 1;¦ let b = 2",
    ~goal="§let a = 1; let b = 2¦",
  ),
  cmd_d(
    ~root=Exp,
    ~name="Module Cmd+D (editor statics): member to its module",
    ~n=4,
    ~init=counter(~root=Exp),
    ~goal=
      "module Counter = §{\n  let start = 0;\n  let next = start + 1;\n  let after = next + 1\n}¦ in\nCounter.after",
  ),
  cmd_d(
    ~root=Exp,
    ~name="Module Cmd+D (editor statics): module to its definition",
    ~n=5,
    ~init=counter(~root=Exp),
    ~goal=
      "§module Counter = {\n  let start = 0;\n  let next = start + 1;\n  let after = next + 1\n} in¦\nCounter.after",
  ),
  cmd_d(
    ~root=Mod,
    ~name="Module Cmd+D at a Mod root: member to its module",
    ~n=4,
    ~init=counter(~root=Mod),
    ~goal=
      "module Counter = §{\n  let start = 0;\n  let next = start + 1;\n  let after = next + 1\n}¦;\nCounter.after",
  ),
  cmd_d(
    ~root=Mod,
    ~name="Module Cmd+D at a Mod root: braces to file",
    ~n=5,
    ~init=counter(~root=Mod),
    ~goal=
      "§module Counter = {\n  let start = 0;\n  let next = start + 1;\n  let after = next + 1\n};\nCounter.after¦",
  ),
  cmd_d(
    ~root=Mod,
    ~name="Module Cmd+D at a Mod root: nothing encloses the program",
    ~n=6,
    ~init=counter(~root=Mod),
    ~goal="Cant_select",
  ),
];

let tests = (
  "MemberCompletion",
  [
    enter_inside("{let a=("),
    enter_inside("{\n  let a = ("),
    enter_inside("1:{\n  let a : ("),
    enter_inside("{\n  let a = ["),
    Alcotest.test_case(
      "Indent preserves the flush sibling of an unfinished if",
      `Quick,
      () => {
        let source = "{let a=if true then\n1}";
        let actual = indented(~root=Exp, source);
        Alcotest.(check(string))("indent", source, actual);
        Test_CompletionBoundaries.placement(
          ~root=Exp,
          Test_ItemCompletionLaw.loaded(~root=Exp, actual),
          "{let a=if true then ? else 1}",
        );
      },
    ),
    Alcotest.test_case(
      "Enter and Backspace before }",
      `Quick,
      () => {
        ignore(join_member(("{let a=1", false)));
        ignore(join_member(("{let x=1 2;", false)));
        ignore(join_member(("1:{let a:Int", true)));
      },
    ),
    Alcotest.test_case(
      "An indent unit before } depends on auto-reindent",
      `Quick,
      () => {
        let line = Test_TabDispatch.padding_zipper("{let a=1\n  ¦}");
        let back = auto_reindent =>
          Test_Editing.perform(
            ~settings={
              ...CoreSettings.on,
              indentation_ux: false,
              auto_reindent,
            },
            line,
            [Destruct(Local(Left, ByChar))],
          )
          |> editor_text;
        Alcotest.(check(string))(
          "one automatic indent",
          "{let a=1\n}",
          back(true),
        );
        Alcotest.(check(string))(
          "one typed space",
          "{let a=1\n }",
          back(false),
        );
      },
    ),
    Alcotest.test_case("Tab on in ? ; keeps the next member", `Quick, () =>
      ignore(
        tab_before_member((
          ("let a=let x=1", "let a=let x=1 in 0"),
          "\n",
          "let b=2",
        )),
      )
    ),
    Alcotest.test_case("Tab after i keeps the body on reload", `Quick, () =>
      ignore(
        tab_before_member((
          ("let a=let x=1 i", "let a=let x=1 in 0"),
          "\n",
          "let b=2",
        )),
      )
    ),
    indent_case(Mod, "let a=1", "let b=2", sep =>
      "let a=1" ++ sep ++ "\nlet b=2"
    ),
    indent_case(Mod, "let f=fun x ->\n  x", "1+2", sep =>
      "let f=fun x ->\n  x" ++ sep ++ "\n1+2"
    ),
    indent_case(Exp, "{\n  let a=", "let b=2\n}", sep =>
      "{\n  let a=" ++ sep ++ "\n  let b=2\n}"
    ),
    indent_case(Exp, "1:{\n  let a:Int", "let b:Bool\n}", sep =>
      "1:{\n  let a:Int" ++ sep ++ "\n  let b:Bool\n}"
    ),
    indent_case(Exp, "{\n  let f=fun x ->\n    x", "let b=2\n}", sep =>
      "{\n  let f=fun x ->\n    x" ++ sep ++ "\n  let b=2\n}"
    ),
    newline(Mod, "let a=1;", "let a=1;\nlet"),
    newline(Exp, "module N={\nlet a=1", "module N={\n  let a=1\n  let"),
    Alcotest.test_case(
      "commit the supplied separator",
      `Quick,
      () => {
        commit_separator("{let a=", "let b=2}");
        commit_separator("1:{let a:", "let b:Int}");
      },
    ),
    value("module M={let a=\nlet b=1} in M.b", "1"),
    value("module M={let a=if true then\n  1} in M.a", "1"),
    value("module M={let a=(\n  1} in M.a", "1"),
    value("module M={let a=[\n  1} in M.a", "[1]"),
    value(
      ~speed=`Slow,
      "module Counter = {\n  let start = 0;\n  let q = 1 +\n  let next = start + 1;\n  let after = next + 1\n} in\nCounter.after",
      "2",
    ),
    value("module M={let a=\nlet b=1 in b} in M.a", "1"),
    value("module M={let a=let x=1 in\nlet y=2\nlet b=3} in M.b", "3"),
    value("module M={let a=let x=1\nlet b=3} in M.b", "3"),
    value("module M={let a=type T=Int\nlet b=3} in M.b", "3"),
    value("module M={let a=module N={}\nlet b=3} in M.b", "3"),
    value("module M={let a=let x=1 in\nlet y=2 in y\nlet b=3} in M.a", "2"),
    value("module M={let a=let x=1 in\nlet y=2 in y\nlet b=3} in M.b", "3"),
    value("module M={let a=1+\nlet b=1 in b} in M.a", "2"),
    value("module M = { let a = 1 M.a", "1"),
    value("module M={let a=if true;\nlet b=1;\nlet c=b} in M.c", "1"),
    value("module M={let a=1\nlet b=2;\nlet c=b} in M.c", "2"),
    open_body(
      "module M={\n  let a=1\n  let b=2\nM.b",
      "module M={let a=1; let b=2} in M.b",
    ),
    open_body(
      "module M={\n  module N={\n    let a=\n\n    let b=2\n  let c=N.b\nM.c",
      "module M={module N={let a=?; let b=2}; let c=N.b} in M.c",
    ),
    open_body(
      "type S={\n  module N:{\n    let a:Int\n    let b:Bool\n  let c:Int\n0",
      "type S={module N:{let a:Int; let b:Bool}; let c:Int} in 0",
    ),
    Alcotest.test_case(
      "insert above a member after accepting its separator", `Quick, () =>
      ignore(accepted(Typed, "{let\nlet}", "let"))
    ),
    Alcotest.test_case(
      "inserting an unfinished member above a use", `Quick, () =>
      ignore(add_above(("let tax=", "let tax=?")))
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=40,
      "Backspace joins a fresh member line",
      QCheck.make(before_brace),
      join_member,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=60,
      "Tab on an inner definition preserves the next member",
      QCheck.make(
        QCheck.Gen.(
          triple(
            oneof_list(inner_definitions),
            oneof_list(["\n", "\n  ", "\n#c# ", "\n\n"]),
            definition,
          )
        ),
      ),
      tab_before_member,
    )
  @ QuickAndSlow.law(
      /* Each draw is typed, pasted and loaded. Keep all three routes
         together, with two draws in quick and the same 14 batches in full. */
      ~quick=2,
      ~count=200,
      ~parts=14,
      "an unfinished member leaves the next declaration alone",
      QCheck.make(member_cases(~deleting=false), ~print=((s, w)) =>
        Printf.sprintf("%S as %S", s, w)
      ),
      separate_members(~deleting=false),
    )
  @ erased_members
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=1500,
      ~slow_cases=damaged_cases(5),
      "a module has every member written, unfinished or not",
      damaged_cases(2),
      every_member,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=100,
      "deleting the end of a member leaves the next declaration alone",
      QCheck.make(member_cases(~deleting=true), ~print=((s, w)) =>
        Printf.sprintf("erase %S as %S", s, w)
      ),
      separate_members(~deleting=true),
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=50,
      "a new line typed above two members keeps both",
      QCheck.make(QCheck.Gen.oneof_list(unfinished)),
      add_above,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=40,
      "a new separator leaves the accepted separator with its own id",
      accepted_cases,
      ((text, input)) =>
      accepted(Pasted, text, input)
    )
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=100,
      "members return to their column and stay there with either separator",
      QCheck.make(layouts),
      member_indentation,
    )
  @ module_select_tests,
);
