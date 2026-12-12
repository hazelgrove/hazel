/* Rename (#1292): renaming the binder at the caret, or the one the
   reference at the caret resolves to, together with every reference. */
open Alcotest;
open Haz3lcore;

/* Perform Rename(name) on init (¦ marks the caret); the printed result
   (with caret) or the failure. */
let rename = (init: string, name: string): result(string, Action.Failure.t) =>
  Test_Editing.perform_one(
    Rename(name),
    Test_Editing.parse_with_caret(init),
  )
  |> Result.map(~f=Test_Editing.printer);

let result =
  result(
    string,
    testable(Fmt.of_to_string(Action.Failure.show), Action.Failure.equal),
  );

let renames = (~name, init, new_name, expected) =>
  test_case(name, `Quick, () =>
    check(result, name, Ok(expected), rename(init, new_name))
  );

let refuses = (~name, init, new_name) =>
  test_case(name, `Quick, () =>
    switch (rename(init, new_name)) {
    | Ok(printed) => fail("Expected a refusal, got " ++ printed)
    | Error(CantRename(_)) => ()
    | Error(e) => fail("Expected CantRename, got " ++ Action.Failure.show(e))
    }
  );

let tests = (
  "Rename",
  [
    renames(
      ~name="from a reference",
      "let x = 1 in x + ¦x",
      "count",
      "let count = 1 in count + ¦count",
    ),
    renames(
      ~name="from the binder",
      "let ¦x = 1 in x + x",
      "y",
      "let ¦y = 1 in y + y",
    ),
    renames(
      ~name="function parameter",
      "fun ¦x -> x + 1",
      "n",
      "fun ¦n -> n + 1",
    ),
    renames(
      ~name="binder inside a tuple pattern",
      "let (a, ¦b) = (1, 2) in a + b",
      "c",
      "let (a, ¦c) = (1, 2) in a + c",
    ),
    renames(
      ~name="only the indicated binding, not a shadowed one",
      "let ¦x = 1 in let y = x in let x = 2 in x + y",
      "z",
      "let ¦z = 1 in let y = z in let x = 2 in x + y",
    ),
    renames(
      ~name="the inner of two shadowing bindings",
      "let x = 1 in let x = x + 1 in ¦x",
      "x2",
      "let x = 1 in let x2 = x + 1 in ¦x2",
    ),
    renames(
      ~name="shadowing a name the scope does not use",
      "let y = 1 in let ¦x = 2 in x",
      "y",
      "let y = 1 in let ¦y = 2 in y",
    ),
    renames(
      ~name="constructor",
      "type T = ¦A + B in A",
      "C",
      "type T = ¦C + B in C",
    ),
    renames(
      ~name="caret inside a token is kept within the new name",
      "let abc = 1 in ab¦c",
      "xy",
      "let xy = 1 in x¦y",
    ),
    renames(
      ~name="caret inside a token falls back to before it",
      "let abc = 1 in a¦bc",
      "z",
      "let z = 1 in ¦z",
    ),
    renames(
      ~name="same name is a no-op",
      "let x = 1 in ¦x",
      "x",
      "let x = 1 in ¦x",
    ),
    refuses(~name="free variable", "let x = 1 in ¦y", "z"),
    refuses(~name="not a name", "let x = 1 in ¦x + 2", "1"),
    refuses(~name="keyword", "let x = 1 in ¦x", "let"),
    refuses(~name="delimiter", "let x = 1 in ¦x", "then"),
    refuses(~name="two tokens", "let x = 1 in ¦x", "a b"),
    refuses(~name="empty", "let x = 1 in ¦x", ""),
    refuses(~name="variable to constructor", "let x = 1 in ¦x", "X"),
    refuses(
      ~name="new name captures an inner reference",
      "let ¦x = 1 in let y = 2 in x + y",
      "y",
    ),
    refuses(
      ~name="new name captures an outer reference",
      "let x = 1 in let ¦y = 2 in x + y",
      "x",
    ),
  ],
);
