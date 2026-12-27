/* The type probe as rendered: the types it shows. */

open Alcotest;
open Haz3lcore;
open Language;
open Test_Statics_Prelude;
module H = Virtual_dom_test_helpers.Node_helpers;

/* Render a type projector on one term without editing the program to put it there. */
let offside = (~globals: Web.Globals.t, ~model, statics) => {
  let info = Test_TypeProjToggle.probe_info(statics);
  let id = info.id;
  let data: Web.ProjectorView.Model.projector_data = {
    p: {
      id,
      kind: Statics,
      syntax: Piece.mk_secondary(id, " "),
      model,
    },
    info,
    measurement: {
      origin: Util.Point.zero,
      last: Util.Point.zero,
    },
    offside_base: 0,
    status: {
      kind: Statics,
      sort: Info.sort_of(statics),
      indication: None,
      selected: false,
      editor_active: true,
      error: false,
      warning: false,
    },
    statics_map: Statics.Map.empty,
    dynamics_map: Dynamics.Map.empty,
    sample_focus: Sample.Focus.init,
    elaborated: None,
  };
  let view =
    Web.ProjectorView.mk_view(
      _ => fail("unexpected projector action"),
      Ui_effect.Ignore,
      ~globals,
      data,
      [id],
    );
  Web.ProjectorView.ViewCache.clear();
  view.offside |> Option.value_exn |> H.unsafe_convert_exn;
};

/* What the type probe shows on the last use of [x] in [code], or on its binder. */
let shown_on =
    (~show_implicit_quantifiers, ~on_binder=false, x: string, code: string)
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
    let globals =
      Test_ImplicitQuantificationDisplay.mk_globals(
        ~show_implicit_quantifiers,
        (),
      );
    offside(~globals, ~model="Expected", info)
    |> Test_ContextInspector.text
    |> String.substr_replace_all(~pattern="\u{200B}", ~with_="");
  };
};

let shows = (~show_implicit_quantifiers=true, code: string, expected: string) =>
  test_case(code, `Quick, () =>
    check(
      string,
      "shown type",
      expected,
      shown_on(~show_implicit_quantifiers, "q", code),
    )
  );

let shows_on_binder =
    (~show_implicit_quantifiers, code: string, expected: string) =>
  test_case("on the binder: " ++ code, `Quick, () =>
    check(
      string,
      "shown type",
      expected,
      shown_on(~show_implicit_quantifiers, ~on_binder=true, "q", code),
    )
  );

let tests = (
  "TypeProj",
  [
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
      "⇒(?, Int)",
    ),
    shows(
      "let q = (type Pair(a) = (a, a) in ((1, 2) : Pair(Int))) in (q : ?)",
      "⇐?",
    ),
    shows(
      "type Pair(a) = (a, a) in let q : Pair(Int) = (1, 2) in q",
      "⇒Pair(Int)",
    ),
    /* A hidden quantifier leaves primes where a name would be captured. */
    shows(
      ~show_implicit_quantifiers=false,
      "let q : a -> a = fun x -> x in q",
      "⇒a -> a",
    ),
    shows_on_binder(
      ~show_implicit_quantifiers=false,
      "let q : a -> a = fun x -> x in q",
      "⇐a -> a",
    ),
    shows(
      ~show_implicit_quantifiers=false,
      "let q : a -> a = fun x -> x in type a = Int in q",
      "⇒a' -> a'",
    ),
    shows(
      ~show_implicit_quantifiers=false,
      "let q(x : a) : Int = let g = q in g@<a>(x) in 1",
      "⇒a' -> Int",
    ),
    shows(
      ~show_implicit_quantifiers=false,
      "module M = { type Const(x, y) = x; let f : Const(Int, a) -> Int = fun x -> x } in let q = M.f in q",
      "⇒Int -> Int",
    ),
  ],
);
