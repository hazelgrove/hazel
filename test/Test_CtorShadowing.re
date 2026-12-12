open Alcotest;
open Haz3lcore;
open Language;

/* A capitalized name parses as a constructor; when a MODULE (a variable
   binding) of that name is bound more recently than a constructor of the
   same name, the module must win at its use sites — the most recent
   binding, whichever kind. Before this rule, `module Text = … in Text.f`
   typed `Text` as the constructor whenever any constructor `Text` was in
   scope (found by modular-editors' corpus against an HTML builtin). */
let error_count = (code: string): int =>
  switch (Parser.to_zipper(~root=Exp, code)) {
  | None => fail("parse failed: " ++ code)
  | Some(z) =>
    let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
    let (info_map, _) =
      Statics.mk(
        CoreSettings.on,
        Builtins.ctx_init(Some(Operators.default_mode)),
        term,
      );
    List.length(Statics.Map.error_ids(info_map));
  };

let tests = (
  "Constructor shadowing",
  [
    test_case("module shadows a same-named constructor", `Quick, () =>
      check(
        int,
        "no static errors",
        0,
        error_count(
          "type T = + Text + Other in\nmodule Text = {\n  let f = fun n -> \"x\"\n} in\nText.f(0) == \"x\"",
        ),
      )
    ),
    test_case("constructor still resolves without a module", `Quick, () =>
      check(
        int,
        "no static errors",
        0,
        error_count(
          "type T = + Text + Other in\nlet t : T = Text in\nt == Text",
        ),
      )
    ),
    test_case("module without a colliding constructor", `Quick, () =>
      check(
        int,
        "no static errors",
        0,
        error_count(
          "module Foo = {\n  let f = fun n -> \"x\"\n} in\nFoo.f(0) == \"x\"",
        ),
      )
    ),
    test_case("sum constructors named like base types", `Quick, () =>
      check(
        int,
        "no static errors",
        0,
        error_count(
          "type V = + Int(Int) + Bool(Bool) + Nil in\nlet v : V = Int(3) in\ncase v\n| Int(n) => n\n| Bool(_) => 0\n| Nil => 0\nend",
        ),
      )
    ),
    test_case("bare base-type-named sum constructor", `Quick, () =>
      check(
        int,
        "no static errors",
        0,
        error_count("type V = + Int + Nil in\nlet v : V = Int in\nv == Int"),
      )
    ),
  ]
  /* Every base-type token (atoms, Void, Drv quote types) goes through
     the same BaseAtom path, so pin them all, bare and applied. */
  @ List.map(
      ~f=
        tok =>
          test_case(
            "sum constructor named " ++ tok,
            `Quick,
            () => {
              check(
                int,
                "bare: no static errors",
                0,
                error_count(
                  Printf.sprintf(
                    "type V = + %s + Nil in\nlet v : V = %s in\nv == %s",
                    tok,
                    tok,
                    tok,
                  ),
                ),
              );
              check(
                int,
                "applied: no static errors",
                0,
                error_count(
                  Printf.sprintf(
                    "type V = + %s(Int) + Nil in\nlet v : V = %s(3) in\ncase v\n| %s(n) => n\n| Nil => 0\nend",
                    tok,
                    tok,
                    tok,
                  ),
                ),
              );
            },
          ),
      Language.BaseAtom.base_typs,
    )
  /* Only a bare base-type token names a constructor: parenthesized or
     compound types in a sum entry must stay BadEntry, not quietly become
     constructor `Int`. */
  @ List.map(
      ~f=
        entry =>
          test_case(
            "non-name sum entry " ++ entry ++ " is an error", `Quick, () =>
            check(
              bool,
              "has static errors",
              true,
              error_count(Printf.sprintf("type V = + %s + Nil in\n?", entry))
              > 0,
            )
          ),
      ["(Int)", "[Int]", "(Int)(Bool)", "(Int, Bool)"],
    ),
);
