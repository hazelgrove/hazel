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
    test_case(
      "an unfinished constructor payload keeps its opening parenthesis",
      `Quick,
      () => {
        let e = AtOnce.exp("type V = + Int(Int in ?");
        switch (e.term) {
        | TyAlias(_, ty, _) =>
          switch (Typ.written_term(ty)) {
          | Sum([Variant("Int", { ids: [_, ap, ..._], _ }, Some(_))]) =>
            check(
              list(list(int)),
              "only the opening shard is present",
              [[0]],
              List.map(
                Grammar.written(ty).annotation.incomplete,
                ~f=((id, mask)) => {
                  check(
                    bool,
                    "the application owns the opener",
                    true,
                    Util.Id.equal(ap, id),
                  );
                  mask.present;
                },
              ),
            )
          | _ => fail("expected a single applied Int constructor")
          }
        /* Only this alias with one applied Int has the payload under test. */
        | _ => fail("expected a single applied Int constructor")
        };
      },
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
    ),
);
