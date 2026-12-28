/* The type projector shows each type as the inspector does at the same place.
   The law checks static readings on generated programs with implicit quantifiers
   hidden. Runtime samples and the setting that reveals quantifiers have their
   own examples. For reversed binder orders the full inspector message,
   the projector and the debug sidebar must all show the same distinction. */

open Alcotest;
open Haz3lcore;
open Language;
open Test_Statics_Prelude;
module H = Virtual_dom_test_helpers.Node_helpers;

/* Render a type projector on one term without editing the program to put it there. */
let cached_offside = (~globals: Web.Globals.t, ~model, ~dynamics=?, statics) => {
  let info = {
    ...Test_TypeProjToggle.probe_info(statics),
    dynamics,
  };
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
  view.offside |> Option.value_exn |> H.unsafe_convert_exn;
};

let offside = (~globals, ~model, ~dynamics=?, statics) => {
  let view = cached_offside(~globals, ~model, ~dynamics?, statics);
  Web.ProjectorView.ViewCache.clear();
  view;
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

let globals =
  Test_ImplicitQuantificationDisplay.mk_globals(
    ~show_implicit_quantifiers=false,
    (),
  );

let reading = (info, model) =>
  switch (offside(~globals, ~model, info)) {
  | Element({ children: [mode, cell], _ })
      when H.has_class(cell, ~cls="type-cell") => (
      H.inner_text(mode),
      Test_CursorInspector.text_content(cell),
    )
  /* Only the mode followed by its type cell is a reading. Any other
     node or layout means this test did not get one. */
  | _ => fail("expected a reading and its type cell")
  };

let same_text =
    (~of_constructor=false, ~together=?, info, ctx, projected, typ) => {
  let inspected =
    Web.CursorInspector.view_type(
      ~globals,
      ~ctx,
      ~of_constructor,
      ~together?,
      typ,
    )
    |> H.unsafe_convert_exn
    |> Test_CursorInspector.text_content;
  String.equal(projected, inspected)
  || QCheck.Test.fail_reportf(
       "projector_shows_what_the_inspector_shows at %s: %s vs %s",
       ErrorPrint.term_string_of(info),
       projected,
       inspected,
     );
};

let readings_match = (info: Info.t) =>
  switch (info) {
  | InfoExp({ typ_ctx: ctx, syn_ty, ana, _ })
  | InfoPat({ ctx, syn_ty, ana, _ }) =>
    let declaration = ConstructorStaticsHelpers.typ_if_unsaid(info);
    let self = Option.value(declaration, ~default=syn_ty);
    let of_constructor = Option.is_some(declaration);
    let (glyph, text) = reading(info, "Expected");
    switch (glyph) {
    | "⇐" =>
      let together = [self, ana];
      same_text(~together, info, ctx, text, ana)
      && same_text(
           ~of_constructor,
           ~together,
           info,
           ctx,
           snd(reading(info, "Self")),
           self,
         );
    /* The ↔ reading displays the self type, which can differ in spelling. */
    | "⇒"
    | "↔" => same_text(~of_constructor, info, ctx, text, self)
    | glyph => failf("unexpected static reading %s", glyph)
    };
  /* Only expressions and patterns have type readings. */
  | _ => true
  };

/* At every expression and pattern the projector shows the same type text as the inspector there. */
let projector_shows_what_the_inspector_shows =
    (program: Test_ImplicitQuantificationLaws.src) =>
  Test_ImplicitQuantificationLaws.checked(program.implicit)
  |> fst
  |> Test_CursorInspector.infos_in
  |> List.for_all(~f=readings_match);

let debug_fields = (~inject_global, info) => {
  let settings = globals.settings;
  let globals = {
    ...globals,
    inject_global,
    settings: {
      ...settings,
      sidebar: {
        ...settings.sidebar,
        debug_expanded: ["InfoExp"],
      },
    },
  };
  let sidebar =
    Web.DebugSidebar.view(
      ~globals,
      ~cursor={
        ...Web.Cursor.empty,
        info: Some(info),
      },
    )
    |> H.unsafe_convert_exn;
  H.select(sidebar, ~selector=".debug-field");
};
let debug_field = (fields, name) =>
  fields
  |> List.find_exn(~f=field =>
       H.select_first_exn(field, ~selector=".debug-field-name")
       |> H.inner_text
       |> String.equal(name)
     );

/* Expanding the alias leaves identical bodies with opposite binder orders. */
let reversed_binders =
  QCheck.make(
    ~print=Fn.id,
    QCheck.Gen.map(
      n => {
        let vars = List.init(n + 2, ~f=i => "t" ++ Int.to_string(i));
        let tuple = names => "(" ++ String.concat(names, ~sep=", ") ++ ")";
        let args = tuple(vars);
        let flipped = tuple(List.rev(vars));
        Printf.sprintf(
          "let f = (type Flip%s = %s in let g : Flip%s -> %s = ? in g) in let h : %s -> %s = f in h",
          args,
          flipped,
          args,
          args,
          flipped,
          args,
        );
      },
      QCheck.Gen.int_bound(5),
    ),
  );

let sidebar_readings = info => {
  let fields = debug_fields(~inject_global=globals.inject_global, info);
  List.map(["syn_ty", "ana"], ~f=name =>
    H.select_first_exn(
      debug_field(fields, name),
      ~selector=".debug-field-value",
    )
    |> Test_CursorInspector.text_content
  );
};

let inspector_readings = exp => {
  let inspector =
    Test_ImplicitQuantificationDisplay.inspect_exp(
      ~show_implicit_quantifiers=false,
      exp,
    );
  H.select(inspector, ~selector=".implicit-poly")
  |> List.map(~f=Test_CursorInspector.text_content);
};

/* The inspector, both projector readings and the sidebar must distinguish the same two types. */
let compared_readings_match = code => {
  let exp =
    Test_ImplicitQuantificationDisplay.(find_exp_info(code, ~f=is_var("f")));
  let inspected = inspector_readings(exp);
  let projected =
    List.map(["Self", "Expected"], ~f=model =>
      snd(reading(InfoExp(exp), model))
    );
  let sidebar = sidebar_readings(InfoExp(exp));
  let equal = List.equal(String.equal, inspected);
  (
    switch (inspected) {
    | [a, b] => !String.equal(a, b) && equal(projected) && equal(sidebar)
    | _ => false
    }
  )
  || QCheck.Test.fail_reportf(
       "compared_readings_match: inspector %s, projector %s, sidebar %s",
       String.concat(inspected, ~sep=" vs "),
       String.concat(projected, ~sep=" vs "),
       String.concat(sidebar, ~sep=" vs "),
     );
};

let compared_readings =
  QuickAndSlow.law(
    ~quick=2,
    ~count=30,
    "compared_readings_match",
    reversed_binders,
    compared_readings_match,
  );

let linked = (~hidden, code) =>
  test_case(
    code,
    `Quick,
    () => {
      open Test_CursorInspector;
      let info =
        Info.InfoExp(
          Test_ImplicitQuantificationDisplay.(
            find_exp_info(code, ~f=is_var("x"))
          ),
        );
      let project = (~inject_global, info) =>
        offside(
          ~globals={
            ...globals,
            inject_global,
          },
          ~model="Self",
          info,
        );
      let debug = (~inject_global, info) =>
        debug_field(debug_fields(~inject_global, info), "syn_ty");
      let expected =
        inspect(info) |> List.filter(~f=t => String.equal(t.text, "a"));
      switch (expected) {
      | [{ jumps_to: Some(_), tag, _ }] =>
        check(bool, "tagged", hidden, Option.is_some(tag))
      /* Each example has just one occurrence of a in the type of x.
         Any other count or an absent target invalidates the oracle. */
      | _ => fail("expected one linked a in the inspector")
      };
      check(
        list(token),
        "debug sidebar link and tag",
        expected,
        inspect(~render=debug, info),
      );
      check(
        list(token),
        "projector link and tag",
        expected,
        inspect(~render=project, info),
      );
    },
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
    test_case(
      "a cached type follows whitespace and quantifier settings through undo and redo",
      `Quick,
      () => {
        let info =
          Info.InfoExp(
            Test_ImplicitQuantificationDisplay.(
              find_exp_info(
                "let q : a -> a = fun x -> x in q",
                ~f=is_var("q"),
              )
            ),
          );
        let shown = (page: Web.History.Model.t, expected) => {
          let globals = page.current.globals;
          cached_offside(~globals, ~model="Self", info)
          |> Test_CursorInspector.text_content
          |> String.substr_replace_all(~pattern="\u{200B}", ~with_="")
          |> check(string, "type", expected);
        };
        let start = Test_Undo.mk_model();
        let toggle = (setting, expected) => {
          shown(start, "⇒a -> a");
          let toggled = Test_Undo.apply(start, Globals(Set(setting)));
          shown(toggled, expected);
          let undone = Test_Undo.apply(toggled, Globals(Undo));
          shown(undone, "⇒a -> a");
          shown(Test_Undo.apply(undone, Globals(Redo)), expected);
        };
        toggle(SecondaryIcons, "⇒a·->·a");
        toggle(ShowImplicitQuantifiers, "⇒poly a ->a -> a");
        Web.ProjectorView.ViewCache.clear();
      },
    ),
    test_case(
      "switching readings preserves the inspector's primes",
      `Quick,
      () => {
        let info =
          Info.InfoExp(
            Test_ImplicitQuantificationDisplay.(
              find_exp_info(
                "let f : (a, Int) = ? in typfun a -> let g : (a', ?) = f in g",
                ~f=is_var("f"),
              )
            ),
          );
        let text = model =>
          snd(reading(info, model)) |> Test_CursorInspector.squeeze;
        check(string, "expected", "(a',?)", text("Expected"));
        check(string, "self", "(a'',Int)", text("Self"));
      },
    ),
    test_case(
      "only the second tuple component comes from runtime",
      `Quick,
      () => {
        let (probes, statics) =
          Test_DynamicTypInfer.evaluate_probes(
            "let f = fun x -> ^^probe((1, x)) in f(true)",
          );
        let (id, samples) =
          switch (Id.Map.to_alist(probes)) {
          | [(id, [_] as samples)] => (id, samples)
          | _ => fail("expected a single probe with one sample")
          };
        let info = Statics.Map.lookup(id, statics) |> Option.value_exn;
        let view =
          offside(
            ~globals,
            ~model="Dynamic",
            ~dynamics={
              samples,
              sample_focus: Sample.Focus.init,
              pinned_interval: None,
            },
            info,
          );
        check(
          list(string),
          "runtime tokens",
          ["Bool"],
          H.select(view, ~selector=".dynamic > .token")
          |> List.map(~f=H.inner_text),
        );
      },
    ),
    test_case(
      "constructors show their declaration only at unknown arguments",
      `Quick,
      () => {
        let res = "type Res(err, ok) = + Bad(err) + Good(ok) in ";
        let check_use = (src, expected) => {
          let info =
            Test_CursorInspector.(
              find(
                infos(res ++ src),
                ~f=
                  fun
                  | InfoExp({ cls: Exp(Constructor), _ })
                  | InfoPat({ cls: Pat(Constructor), _ }) => true
                  | _ => false,
              )
            );
          check(
            string,
            src,
            expected,
            snd(reading(info, "Self")) |> Test_CursorInspector.squeeze,
          );
        };
        check_use("Bad", "err->Res(err,ok)");
        check_use("fun x -> case x | Bad(e) => 1 end", "err->Res(err,ok)");
        check_use("(Bad : Int -> Res(Int, Bool))", "Int->Res(Int,Bool)");
      },
    ),
    linked(~hidden=true, "let f = fun (x : a) -> type a = Bool in x in f"),
    linked(~hidden=false, "let f = fun (x : a) -> x in f"),
  ]
  @ compared_readings
  @ Test_ImplicitQuantificationLaws.law(
      ~quick=1,
      "projector_shows_what_the_inspector_shows",
      ~ill=false,
      projector_shows_what_the_inspector_shows,
    ),
);
