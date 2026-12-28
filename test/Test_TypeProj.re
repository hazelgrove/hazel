/* The type probe as rendered: the types it shows. */

open Alcotest;
open Haz3lcore;
open Language;
open Test_Statics_Prelude;
open Virtual_dom.Vdom;

/* What the type probe shows on the last use of [x] in [code], or on its binder,
   with its syntax views written as text. */
let shown_on =
    (~checking=None, ~utility, ~on_binder=false, x: string, code: string)
    : string => {
  let last_use =
    Id.Map.fold(
      statics(parse_exp(code)), ~init=None, ~f=(~key as _, ~data, found) =>
      switch (data) {
      | InfoExp({ user_term: { term: Var(y), _ }, _ })
          when !on_binder && String.equal(x, y) =>
        Some(data)
      | InfoPat({ user_term: { term: Var(y), _ }, _ })
          when on_binder && String.equal(x, y) =>
        Some(data)
      /* Only the variable is probed. */
      | _ => found
      }
    );
  switch (last_use) {
  | None => failf("no use of %s in: %s", x, code)
  | Some(info) =>
    let model =
      switch (TypeProj.M.init(Exp(Exp.fresh(EmptyHole)))) {
      | Some(model) => model
      | None => fail("the type probe applies to expressions")
      };
    let ProjectorBase.View.{ offside, _ } =
      TypeProj.M.view({
        model,
        info: {
          program_value: false,
          id: Info.id_of(info),
          syntax: [],
          statics: Some(info),
          dynamics: None,
          checking,
          elaborated: None,
          utility,
        },
        local: _ => Effect.Ignore,
        parent: _ => Effect.Ignore,
        view_seg:
          (
            ~background as _=?,
            ~classes as _=?,
            ~text_only as _=?,
            ~bare as _=?,
            _,
            seg,
          ) =>
          Node.text(Printer.of_segment(~holes="?", seg)),
        status: {
          kind: Statics,
          sort: Exp,
          indication: None,
          selected: false,
          editor_active: false,
          read_only: false,
          error: false,
          warning: false,
        },
        core_settings: CoreSettings.on,
      });
    switch (offside) {
    | Some(node) =>
      Test_ContextInspector.text(
        Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn(node),
      )
    | None => fail("the type probe shows its type beside the code")
    };
  };
};

let shows =
    (~utility=ProjectorInfo.utility_shown, code: string, expected: string) =>
  test_case(code, `Quick, () =>
    check(string, "shown type", expected, shown_on(~utility, "q", code))
  );

let shows_on_binder = (~utility, code: string, expected: string) =>
  test_case("on the binder: " ++ code, `Quick, () =>
    check(
      string,
      "shown type",
      expected,
      shown_on(~utility, ~on_binder=true, "q", code),
    )
  );

let tests = (
  "TypeProj",
  [
    test_case("checking is distinct from unavailable", `Quick, () =>
      check(
        string,
        "waiting",
        "Number literal · Checking…",
        shown_on(
          ~checking=Some("Number literal · Checking…"),
          ~utility=ProjectorInfo.utility_shown,
          "q",
          "let q = 1 in q",
        ),
      )
    ),
    /* A type leaving the scope of its alias is an applied type function,
       which is shown applied, as the cursor inspector shows it. */
    shows(
      "let q = (type Pair(a) = (a, a) in ((1, 2) : Pair(Int))) in q",
      "⇒(Int, Int)",
    ),
    shows(
      "let q = (type Pair(a) = (a, Int) in ((1, 2) : Pair(?))) in q",
      "⇒(?, Int)",
    ),
    shows(
      "module M : { type Pair(a) = (a, Int); let q : Pair(?) } = { let q = (1, 2) } in let q = M.q in q",
      "⇒M.Pair(?)",
    ),
    shows(
      "let q = (type Pair(a) = (a, a) in ((1, 2) : Pair(Int))) in (q : ?)",
      "⇐?",
    ),
    shows(
      "type Pair(a) = (a, a) in let q : Pair(Int) = (1, 2) in q",
      "⇒Pair(Int)",
    ),
    /* With the implicit quantifiers hidden, one still shows where the type
       reads as another one without it. */
    shows(
      ~utility=ProjectorInfo.utility_hidden,
      "let q : a -> a = fun x -> x in q",
      "⇒a -> a",
    ),
    shows_on_binder(
      ~utility=ProjectorInfo.utility_hidden,
      "let q : a -> a = fun x -> x in q",
      "⇐a -> a",
    ),
    shows(
      ~utility=ProjectorInfo.utility_hidden,
      "let q : a -> a = fun x -> x in type a = Int in q",
      "⇒poly a -> a -> a",
    ),
    shows(
      ~utility=ProjectorInfo.utility_hidden,
      "let q(x : a) : Int = let g = q in g@<a>(x) in 1",
      "⇒poly a -> a -> Int",
    ),
    shows(
      ~utility=ProjectorInfo.utility_hidden,
      "module M = { type Const(x, y) = x; let f : Const(Int, a) -> Int = fun x -> x } in let q = M.f in q",
      "⇒M.Const(Int, a) -> Int",
    ),
  ],
);
