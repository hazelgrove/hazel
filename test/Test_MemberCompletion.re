open Haz3lcore;
open Language;
module Order = Test_TypingOrder;

/* The value of a later member is unchanged even if the one above it
   needs an operand, a delimiter, or both. */
let value = (source, expected) =>
  Alcotest.test_case(
    String.escaped(source),
    `Quick,
    () => {
      let check = (how, z) => {
        Test_CompletionLaw.after_key(~root=Exp, z);
        Alcotest.(check(string))(how, expected, Order.value_of(z));
      };
      check("keys", Order.enter(Typed, Zipper.init(), source));
      check("paste", Order.enter(Pasted, Zipper.init(), source));
      check(
        "whole",
        Order.typed_zipper(source, ~root=Exp) |> Option.value_exn,
      );
      check("read", Test_CompletionLaw.loaded(~root=Exp, source));
      check(
        "load",
        PersistentZipper.parse_text(~source="members", ~root=Exp, source)
        |> Option.value_exn,
      );
    },
  );

let unfinished = [
  ("let a=", "let a=?"),
  ("let a=1+", "let a=1+?"),
  ("let a", "let a=?"),
  ("type T=", "type T=?"),
  ("module N=", "module N=?"),
  ("let a=fun x", "let a=fun x->?"),
  ("let a=if true then 1", "let a=if true then 1 else ?"),
  ("let a=if true", "let a=if true then ? else ?"),
  ("let a=(", "let a=(?)"),
  ("let a=[1,2", "let a=[1,2]"),
  ("let a=case 1 | _=>2", "let a=case 1 | _=>2 end"),
  ("type T", "type T=?"),
  ("module N", "module N=?"),
];

let member_cases = {
  open QCheck.Gen;
  let* (prefix, first, next) =
    oneof([
      map2(
        (l, r) => ("", l, r),
        oneof_list(unfinished),
        map(
          Test_ReadBack.module_definition(1),
          pair(int_bound(7), int_bound(99)),
        ),
      ),
      map2(
        (l, r) => ("1:", l, r),
        oneof_list([
          ("let a:", "let a:?"),
          ("type T=", "type T=?"),
          ("module A:", "module A:?"),
          ("let a:Int ->", "let a:Int -> ?"),
        ]),
        oneof_list(["let b:Int", "type B=Int", "module N:{}"]),
      ),
    ]);
  let* semi = bool;
  let* trail = bool;
  let+ white = oneof_list(["\n", "\n  ", " #c#\n", "\n#c# ", "\n\n"]);
  let last =
    !trail ? "" : String.is_empty(prefix) ? ";\nlet z=3" : ";\nlet z:Int";
  let wrap = left => prefix ++ "{" ++ left ++ white ++ next ++ last ++ "}";
  (wrap(fst(first) ++ (semi ? ";" : "")), wrap(snd(first) ++ ";"));
};

/* Completing a member on the line above a declaration reads both as
   if the missing pieces of the first and the semicolon were written. */
let separate_members = ((source, written)) => {
  let expect = AtOnce.exp(written);
  let check = (how, z) => {
    Test_CompletionLaw.after_key(~root=Exp, z);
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
  check("typed", Order.typed_zipper(source, ~root=Exp) |> Option.value_exn)
  && check("pasted", Order.enter(Pasted, Zipper.init(), source))
  && check(
       "loaded",
       PersistentZipper.parse_text(~source="members", ~root=Exp, source)
       |> Option.value_exn,
     );
};

/* Check actual keys at the border, including every intermediate completion. */
let add_above = ((input, expected)) => {
  open Test_CompletionLaw;
  let original = "module M={let p=3;\nlet b=4; let c=p*b} in M.c";
  let z = loaded(~root=Exp, original);
  let at = before_token(z, ";");
  let key = (z, action) => {
    let z = perform(~root=Exp, z, action);
    after_key(~root=Exp, z);
    z;
  };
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
  let finish =
    List.fold(Token.to_list("\n" ++ input), ~init=start, ~f=(z, k) =>
      key(z, Insert(k))
    );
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
let commit_separator = () => {
  let z = Test_CompletionLaw.loaded(~root=Exp, "{let a=\nlet b=2}");
  let shows_semi = z =>
    switch (CompletionQuery.chip_at_caret(z)) {
    | Some({ delimiters: [{ text: ";", _ }, ..._], _ }) => true
    | _ => false
    };
  let at = List.find_exn(Test_TabDispatch.positions(z), ~f=shows_semi);
  let key = Option.value_exn(CompletionQuery.tab_action(at));
  let result = Test_CompletionLaw.perform(~root=Exp, at, key);
  let text = Test_TypingOrder.print(MakeTerm.semantic_source(result));
  Alcotest.(check(string))("committed", "{let a=;\nlet b=2}", text);
};

let tests = (
  "MemberCompletion",
  [
    Alcotest.test_case(
      "commit the supplied separator",
      `Quick,
      commit_separator,
    ),
    value("module M={let a=\nlet b=1} in M.b", "1"),
    value("module M={let a=\nlet b=1 in b} in M.a", "1"),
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
      "inserting an unfinished member above a use", `Quick, () =>
      ignore(add_above(("let tax=", "let tax=?")))
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=3,
      ~count=200,
      "an unfinished member leaves the next declaration alone",
      QCheck.make(member_cases, ~print=((s, w)) =>
        Printf.sprintf("%S as %S", s, w)
      ),
      separate_members,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=50,
      "a new line typed above two members keeps both",
      QCheck.make(QCheck.Gen.oneof_list(unfinished)),
      add_above,
    ),
);
