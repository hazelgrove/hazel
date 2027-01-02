/* For each expression and pattern, compare the whole projected type with
   the type in the cursor bar. Advice belongs only to the bar. Follow links
   to compare their targets. For runtime samples, inspect the value. */

open Alcotest;
open Haz3lcore;
open Language;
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

/* Draws frames of a page whose cells show type projectors, each with callbacks
   that hold the page they are made for, as the page's own do. */
module Frames = () => {
  module Js = Js_of_ocaml.Js;
  let _: Js.Unsafe.any =
    Js.Unsafe.js_expr(
      "globalThis.DrawnPage = class DrawnPage { constructor(name) { this.name = name } }, undefined",
    );
  let globals =
    Test_ImplicitQuantificationDisplay.mk_globals(
      ~show_implicit_quantifiers=false,
      (),
    );
  let id = Id.mk();
  let mk_data = (~statics_map=?, ()): Web.ProjectorView.Model.projector_data => {
    let (info_map, _) =
      Statics.mk(
        CoreSettings.on,
        Builtins.ctx_init(Some(Int)),
        AtOnce.exp("type A = Int in let x : A = 1 in x"),
      );
    let info =
      Id.Map.to_alist(info_map)
      |> List.map(~f=snd)
      |> Test_CursorInspector.find(
           ~f=
             fun
             | Info.InfoExp({ user_term: { term: Var("x"), _ }, _ }) => true
             | _ => false,
         );
    {
      p: {
        id,
        kind: Statics,
        syntax: Piece.mk_secondary(id, " "),
        model: "Self",
      },
      info: Test_TypeProjToggle.probe_info(info),
      measurement: {
        origin: Util.Point.zero,
        last: Util.Point.zero,
      },
      offside_base: 0,
      status: {
        kind: Statics,
        sort: Exp,
        indication: None,
        selected: false,
        editor_active: true,
        error: false,
        warning: false,
      },
      statics_map: Option.value(statics_map, ~default=info_map),
      dynamics_map: Dynamics.Map.empty,
      sample_focus: Sample.Focus.init,
      elaborated: None,
    };
  };
  let acted = ref([]);
  let draw = (page, data) => {
    let page: Js.Unsafe.any =
      Js.Unsafe.new_obj(
        Js.Unsafe.js_expr("DrawnPage"),
        [|Js.Unsafe.inject(Js.string(page))|],
      );
    let act = name =>
      Ui_effect.of_sync_fun(
        () => {
          let page = Js.to_string(Js.Unsafe.get(page, "name"));
          acted := acted^ @ [page ++ name];
        },
        (),
      );
    Web.ProjectorView.mk_view(
      _ => act(" edit"),
      act(" focus"),
      ~globals={
        ...globals,
        inject_global: _ => act(" jump"),
        export_submission: (~filename) => ignore(act(filename)),
      },
      data,
      [id],
    );
  };
  let frame = (n, ~hits, ~misses, datas) => {
    Web.ProjectorView.ViewCache.new_frame();
    let views =
      List.mapi(datas, ~f=(i, data) =>
        draw(sprintf("frame %d, cell %d:", n, i), data)
      );
    check(
      pair(int, int),
      sprintf("frame %d: hits and misses", n),
      (hits, misses),
      Web.ProjectorView.ViewCache.(hits^, misses^),
    );
    views;
  };
  let click = (view: ProjectorBase.View.t) => {
    acted := [];
    let root = view.offside |> Option.value_exn |> H.unsafe_convert_exn;
    H.trigger(
      H.select_first_exn(root, ~selector=".binding-link"),
      ~event_name="onclick",
      ~extra_fields=[
        ("stopPropagation", Js.Unsafe.inject(Js.wrap_callback(() => ()))),
      ],
    );
    acted^;
  };
  /* The cells of an exercise can draw one projector, with statics of their
     own, the same, or none. */
  let (a, b) = (mk_data(), mk_data());
  let cells = [a, b, a, mk_data(~statics_map=Id.Map.empty, ())];
};

/* Each example picks a variable that occurs once in the requested role. */
let shown_on = (~show_implicit_quantifiers, ~on_binder=false, x, code) => {
  /* Lifting a tuple entry also creates a copy with a fresh id. */
  let term = AtOnce.exp(code);
  let written = Test_Evaluator_Prelude.written_ids(term);
  let info =
    Test_CursorInspector.(
      find(
        List.filter(term_infos(term), ~f=info =>
          Id.Set.mem(written, Info.id_of(info))
        ),
        ~f=
          fun
          | InfoExp({ user_term: { term: Var(y), _ }, _ }) =>
            !on_binder && String.equal(x, y)
          | InfoPat({ user_term: { term: Var(y), _ }, _ }) =>
            on_binder && String.equal(x, y)
          /* Only a variable occurrence in the requested role matches. */
          | _ => false,
      )
    );
  let globals =
    Test_ImplicitQuantificationDisplay.mk_globals(
      ~show_implicit_quantifiers,
      (),
    );
  offside(~globals, ~model="Expected", info)
  |> Test_ContextInspector.text
  |> String.substr_replace_all(~pattern="\u{200B}", ~with_="");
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

/* What is written in a type, including holes drawn as pictures, titles and
   the destination of every link. Observe the destination by clicking. */
let observe = (globals: Web.Globals.t) => {
  let (inject_global, jumps_to) = Test_CursorInspector.binding_links();
  let rec read = (node: H.t) =>
    switch (node) {
    | Text(t) => t
    | Widget => ""
    | Element({ attributes, children, _ }) =>
      let contents =
        H.has_class(node, ~cls="empty-hole")
          ? "□" : String.concat(List.map(children, ~f=read));
      let title =
        List.Assoc.find(attributes, "title", ~equal=String.equal)
        |> Option.value_map(~default="", ~f=t => "[" ++ t ++ "]");
      let link =
        H.has_class(node, ~cls="binding-link")
          ? "@" ++ Id.to_string(jumps_to(node)) : "";
      contents ++ title ++ link;
    };
  (
    {
      ...globals,
      inject_global,
    },
    read,
  );
};

let suggestions =
  QuickAndSlow.aim(~minimum=50, "terms with advice in the bar");

/* The first status describes the term. A warning is in a separate line.
   A lifted tuple, if shown, follows the term's types and is not another
   reading of the term as written. */
let cursor_status = (~globals, info) => {
  let bar =
    Web.CursorInspector.view(
      ~globals,
      {
        ...Web.Cursor.empty,
        inspected: Some(info),
      },
    )
    |> H.unsafe_convert_exn;
  switch (bar) {
  | Element({ children: [Element({ children: [_, first, ..._], _ })], _ }) => first
  /* Any other outer DOM shape means the inspector did not render. */
  | _ => fail("missing inspector")
  };
};

let at_cursor = (~globals, read, info: Info.t) => {
  let rec status = (node: H.t) =>
    switch (node) {
    | Element({ children: [Element({ children: [nested], _ }), ..._], _ })
        when H.has_class(nested, ~cls="status") =>
      status(nested)
    | Element({ children, _ }) =>
      let boxes =
        List.filter(children, ~f=child =>
          H.has_class(child, ~cls="code-box-container")
        );
      if (List.exists(children, ~f=child =>
            H.has_class(child, ~cls="ci-note")
          )) {
        QuickAndSlow.reach(suggestions);
      };
      switch (children, info) {
      | ([Text(":"), ..._], _)
      | (
          _,
          InfoExp({ cls: Exp(EmptyHole), _ }) |
          InfoPat({ cls: Pat(EmptyHole), _ }),
        )
      | (_, InfoExp({ message: Exp(AnaDeferralConsistent(_)), _ })) =>
        switch (boxes, info) {
        | (
            [self, _],
            InfoExp({
              label_inference: Some(SingletonLabelInference(_)),
              _,
            }) |
            InfoPat({ label_inference: Some(SingletonLabelInference(_)), _ }),
          ) => [
            read(self),
          ]
        /* Every other layout shows all type boxes as rendered. */
        | _ => List.map(boxes, ~f=read)
        }
      /* Statuses without a type colon, hole, or deferral carry no term type. */
      | _ => []
      };
    /* A status bar entry must be an Element node. */
    | _ => fail("missing inspector status")
    };
  status(cursor_status(~globals, info));
};

/* A dot reports a failed selection at the label. Its cursor repeats
   that diagnostic instead of a type, even though only the label is
   marked. Require the two statuses to agree before using the fallback
   oracle, which still compares both types with the projector. */
let repeats_label_error = (~globals, map, info) =>
  switch (info) {
  | Info.InfoExp({ user_term: { term: Dot(_, label), _ }, _ }) =>
    Option.exists(
      Id.Map.find(map, Label.rep_id(label)),
      ~f=child => {
        let text = i => H.inner_text(cursor_status(~globals, i));
        Info.is_error(child) && String.equal(text(info), text(child));
      },
    )
  | _ => false
  };

let readings_match = (~globals, ~map, read, info) => {
  let projected = model =>
    switch (offside(~globals, ~model, info)) {
    | Element({ children: [mode, cell], _ })
        when H.has_class(cell, ~cls="type-cell") => (
        H.inner_text(mode),
        read(cell),
      )
    /* Only the mode followed by its type cell is a valid projector reading. */
    | _ => fail("missing projector type")
    };
  let check_reading = (model, inspected) => {
    let (glyph, shown) = projected(model);
    String.equal(shown, inspected)
    || QCheck.Test.fail_reportf(
         "%s %s at %s (%s): projector %s vs cursor %s",
         model,
         glyph,
         ErrorPrint.term_string_of(info),
         Cls.show(Info.cls_of(info)),
         shown,
         inspected,
       );
  };
  let pair = (self, expected) =>
    check_reading("Expected", expected) && check_reading("Self", self);
  switch (info) {
  | InfoExp({ syn_ty, ana, _ })
  | InfoPat({ syn_ty, ana, _ }) =>
    switch (at_cursor(~globals, read, info)) {
    | [self, expected, ..._] => pair(self, expected)
    | [only] => pair(only, only)
    | [] =>
      /* An unrestricted hole, a label, or a diagnostic about other
         terms has no type in the bar. Ask its type view about the
         available statics at that place. */
      switch (Info.cls_of(info), Typ.written_term(syn_ty)) {
      | (Exp(EmptyHole | MultiHole) | Pat(EmptyHole | MultiHole), _)
      | (_, Label(_)) => ()
      | _
          when
            Info.is_error(info) || repeats_label_error(~globals, map, info) =>
        ()
      | _ =>
        failf(
          "missing type in cursor bar for %s",
          ErrorPrint.term_string_of(info),
        )
      };
      let (ctx, syn_ty, ana) =
        switch (info) {
        | InfoExp(e) =>
          switch (Mark.highest(e.marks)) {
          | Some(ExpectationMismatch({ syn, ana, _ }) as m) => (
              Info.ctx_of_mark(e, m),
              syn,
              ana,
            )
          | Some(m) => (Info.ctx_of_mark(e, m), syn_ty, ana)
          | None => (Info.typ_ctx_of(info), syn_ty, ana)
          }
        | InfoPat(p) =>
          switch (Mark.highest(p.marks)) {
          | Some(ExpectationMismatch({ syn, ana, _ })) => (p.ctx, syn, ana)
          | Some(_)
          | None => (p.ctx, syn_ty, ana)
          }
        /* Handled only inside the InfoExp | InfoPat arm above. */
        | _ => (Info.typ_ctx_of(info), syn_ty, ana)
        };
      let inspect = (~together=?, ty) =>
        Web.CursorInspector.view_type(~globals, ~ctx, ~together?, ty)
        |> H.unsafe_convert_exn
        |> read;
      if (Typ.is_syn(ana) || Typ.fast_equal(syn_ty, ana)) {
        let text = inspect(syn_ty);
        pair(text, text);
      } else {
        let together = [syn_ty, ana];
        pair(inspect(~together, syn_ty), inspect(~together, ana));
      };
    }
  /* Type projectors only render types for expressions and patterns. */
  | InfoDrv(_)
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoHyp(_)
  | InfoMPat(_)
  | InfoLabel(_)
  | Secondary(_) => true
  };
};

/* A missing type argument can change which type the bar shows.
   Let the quantified name escape, be shadowed, or meet a lifted tuple. */
let applications = {
  QCheck.Gen.(
    map(
      ((i, use)) => {
        let a = "t" ++ Int.to_string(i);
        let q = "q" ++ Int.to_string(i);
        let arrow = a ++ " -> " ++ a;
        let def = "let " ++ q ++ " : " ++ arrow ++ " = fun x -> x in ";
        let shadow = "type " ++ a ++ " = Int in ";
        switch (use) {
        | 0 => def ++ shadow ++ q ++ "(1)"
        | 1 => def ++ "let t : (f=Int -> Int) = " ++ q ++ " in t"
        | 2 =>
          def
          ++ "let g : "
          ++ a
          ++ " -> Int = fun x -> let t : (f="
          ++ arrow
          ++ ") = "
          ++ q
          ++ " in 1 in g"
        | 3 =>
          "let "
          ++ q
          ++ " : ("
          ++ a
          ++ ", b) -> (b, "
          ++ a
          ++ ") = fun (x, y) -> (y, x) in "
          ++ q
          ++ "((1,2))"
        | 4 =>
          "let "
          ++ q
          ++ " : "
          ++ a
          ++ " -> ? = ? in "
          ++ shadow
          ++ "let t : (f=Int -> (poly "
          ++ a
          ++ "' -> "
          ++ a
          ++ "')) = "
          ++ q
          ++ " in t"
        | _ => def ++ q ++ "@<Int>(1)"
        };
      },
      pair(int_bound(99), int_bound(5)),
    )
  );
};

let programs = {
  let implicit = (~ill) =>
    QCheck.Gen.map(
      (p: Test_ImplicitQuantificationLaws.src) => p.implicit,
      Test_ImplicitQuantificationLaws.gen_program(~ill),
    );
  QCheck.make(
    ~print=Fn.id,
    QCheck.Gen.oneof([
      implicit(~ill=true),
      implicit(~ill=false),
      applications,
      Programs.gen({
        ...Programs.running,
        shadows: true,
        stuck: true,
        size: 3,
      }),
    ]),
  );
};

let settings = reveal => {
  ...globals,
  settings: {
    ...globals.settings,
    core: {
      ...globals.settings.core,
      show_implicit_quantifiers: reveal,
    },
  },
};

let holes = QuickAndSlow.aim(~minimum=20, "with holes");
let errors = QuickAndSlow.aim(~minimum=100, "with errors");
let warnings = QuickAndSlow.aim(~minimum=50, "with warnings");
let implicit = QuickAndSlow.aim(~minimum=100, "implicitly quantified");
let aliases = QuickAndSlow.aim(~minimum=50, "with aliases");

let projector_shows_what_the_inspector_shows = ((reveal, program)) => {
  let (globals, read) = observe(settings(reveal));
  let (map, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), program);
  let infos = Test_Statics_Prelude.infos_in(map);
  let count = (aim, f) =>
    if (List.exists(infos, ~f)) {
      QuickAndSlow.reach(aim);
    };
  count(errors, Info.is_error);
  count(warnings, Info.is_warning);
  count(
    holes,
    fun
    | InfoExp({ cls: Exp(EmptyHole), _ })
    | InfoPat({ cls: Pat(EmptyHole), _ }) => true
    /* Only expression and pattern empty holes satisfy the holes aim. */
    | _ => false,
  );
  count(
    aliases,
    fun
    | InfoExp({ cls: Exp(TyAlias), _ }) => true
    /* Only type-alias expressions satisfy the aliases aim. */
    | _ => false,
  );
  if (Test_ImplicitQuantificationLaws.inserts(elab)) {
    QuickAndSlow.reach(implicit);
  };
  List.for_all(infos, ~f=readings_match(~globals, ~map, read));
};

let debug_fields = (~expanded=["InfoExp"], ~inject_global, info) => {
  let settings = globals.settings;
  let globals = {
    ...globals,
    inject_global,
    settings: {
      ...settings,
      sidebar: {
        ...settings.sidebar,
        debug_expanded: expanded,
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
    /* Any count other than the two compared types fails the law. */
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

/* At runtime the unknown component takes the type of the argument.
   Compare the whole cell with the inspector on the resulting tuple, and
   check which of its tokens were learned by running the program. */
let sampled_readings =
  QuickAndSlow.law(
    ~quick=1,
    ~count=24,
    "the inspector on a value and the projector on its sample agree",
    QCheck.pair(
      QCheck.bool,
      QCheck.oneof_list([
        ("true", "Bool"),
        ("2.5", "Float"),
        ({|"hello"|}, "String"),
      ]),
    ),
    ((left, (arg, ty))) => {
      let tuple = x => left ? "(" ++ x ++ ", 1)" : "(1, " ++ x ++ ")";
      let observe_parts = wrap => {
        let (probes, statics) =
          Test_DynamicTypInfer.evaluate_probes(
            "let f = fun x -> ^^statics("
            ++ wrap("x")
            ++ ") in f("
            ++ arg
            ++ ")",
          );
        let (id, samples) =
          switch (Id.Map.to_alist(probes)) {
          | [(id, [_] as samples)] => (id, samples)
          /* Each generated program has one probe evaluated once. */
          | _ => fail("expected a single probe with one sample")
          };
        let info = Statics.Map.lookup(id, statics) |> Option.value_exn;
        let term = AtOnce.exp(wrap(arg));
        let value =
          Statics.Map.lookup(
            Exp.rep_id(term),
            Test_Statics_Prelude.statics(term),
          )
          |> Option.value_exn;
        let (globals, read) = observe(globals);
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
        let shown = H.select_first_exn(view, ~selector=".type-cell") |> read;
        let learned =
          H.select(view, ~selector=".dynamic > .token")
          |> List.map(~f=H.inner_text);
        check(
          list(string),
          "type of the value",
          at_cursor(~globals, read, value),
          [shown],
        );
        check(list(string), "runtime tokens", [ty], learned);
      };
      observe_parts(tuple);
      /* Keep the same single runtime contribution when a module
         supplies the surrounding structure. */
      observe_parts(x =>
        left ? "{let a=" ++ x ++ "; let b=1}" : "{let b=1; let a=" ++ x ++ "}"
      );
      observe_parts(x => "{module M={let p=" ++ tuple(x) ++ "}; let b=1}");
      true;
    },
  );
/* Exercise the copy button without touching the browser clipboard. */
let copied_text = field => {
  open Js_of_ocaml;
  let click = () =>
    H.trigger(
      H.select_first_exn(field, ~selector=".debug-copy-button"),
      ~event_name="onclick",
      ~extra_fields=[],
    );
  Js.Unsafe.fun_call(
    Js.Unsafe.pure_js_expr(
      {|(function(click) {
      const old = Object.getOwnPropertyDescriptor(navigator, "clipboard");
      let text;
      Object.defineProperty(navigator, "clipboard", {
        configurable: true, value: {writeText(s) {
          text = s;
          // Observe the request before a completed write would show a toast.
          return new Promise(() => {});
        }}
      });
      try { click(); } finally {
        if (old) Object.defineProperty(navigator, "clipboard", old);
        else delete navigator.clipboard;
      }
      if (text === undefined) throw new Error("copy button did not write");
      return text;
    })|},
    ),
    [|Js.Unsafe.inject(Js.wrap_callback(click))|],
  )
  |> Js.to_string;
};

/* A hole and a variable named $hole have distinct rows, on screen and in a copy. */
let check_co_ctx = ((source, hole, variable)) => {
  let exp = AtOnce.exp(source);
  let info =
    Statics.Map.lookup_exp(
      Exp.rep_id(exp),
      Test_Statics_Prelude.statics(exp),
    )
    |> Option.value_exn;
  let fields =
    debug_fields(
      ~expanded=["InfoExp", "co_ctx"],
      ~inject_global=globals.inject_global,
      Info.InfoExp(info),
    );
  let field = debug_field(fields, "co_ctx");
  let shown =
    H.select_first_exn(field, ~selector=".debug-field-value")
    |> Test_CursorInspector.text_content;
  let check_rows = (label, text) => {
    let has = sub => String.is_substring(text, ~substring=sub);
    check(
      triple(bool, bool, bool),
      source ++ " " ++ label,
      (hole, variable, !hole && !variable),
      (has("(contains a hole)"), has("$hole"), has("(empty)")),
    );
  };
  check_rows("rendered", shown);
  check_rows("copied", copied_text(field));
};

let tests = (
  "TypeProj",
  [
    test_case(
      "The sidebar renders and copies holes separately from names", `Quick, () =>
      List.iter(
        [
          ("1", false, false),
          ("?", true, false),
          ("$hole + 1", false, true),
          ("$hole + ?", true, true),
        ],
        ~f=check_co_ctx,
      )
    ),
    test_case(
      "a hole's alias definition explains its single reading", `Quick, () =>
      check(
        bool,
        "linked type in both modes",
        true,
        projector_shows_what_the_inspector_shows((
          false,
          AtOnce.exp("type t = Int in let x : t = ? in x"),
        )),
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
      "⇒M.Const(Int, a) -> Int",
    ),
    shows("let q = fun (x : Int) -> x in q(1)", "⇒Int -> Int"),
    shows(
      ~show_implicit_quantifiers=false,
      "let q : a -> a = fun x -> x in q(1)",
      "⇒a -> a",
    ),
    shows(
      ~show_implicit_quantifiers=false,
      "let q : a -> ? = ? in type a = Int in let t : (f=Int -> (poly a' -> a')) = q in t",
      "⇒a'' -> ?",
    ),
    test_case(
      "a pattern annotation with no other expectation shows what it declares",
      `Quick,
      () => {
        let info =
          Test_CursorInspector.(
            find(
              infos("(fun (x : Int) -> 1) : ? -> Int"),
              ~f=
                fun
                | InfoPat({ cls: Pat(Asc), _ }) => true
                /* Only the ascribed pattern matches. */
                | _ => false,
            )
          );
        check(
          string,
          "annotation",
          "Int",
          snd(reading(info, "Expected")) |> Test_CursorInspector.squeeze,
        );
      },
    ),
    test_case(
      "an equal constructor type shows the instance named by the inspector",
      `Quick,
      () => {
        let info =
          Test_CursorInspector.(
            find(
              infos("type P(a) = + E + F(a) in (E : P(?))"),
              ~f=
                fun
                | InfoExp({ cls: Exp(Constructor), _ }) => true
                /* Only the constructor expression matches. */
                | _ => false,
            )
          );
        let inspected =
          Test_CursorInspector.view_of(
            ~inject_global=_ => Ui_effect.Ignore,
            info,
          )
          |> H.select_first_exn(~selector=".code-box-container")
          |> Test_CursorInspector.text_content;
        check(string, "constructor", inspected, snd(reading(info, "Self")));
      },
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
                  /* Only constructor expressions and patterns match. */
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
    test_case(
      "redundant patterns keep their expected type",
      `Quick,
      () => {
        let var_info =
          Test_CursorInspector.(
            find(
              infos("case 1 | _ => 1 | x => 2 end"),
              ~f=
                fun
                | InfoPat({ user_term: { term: Var("x"), _ }, _ }) => true
                /* Only the redundant variable binding matches `x`. */
                | _ => false,
            )
          );
        let (glyph, ty) = reading(var_info, "Expected");
        check(string, "redundant var glyph", "⇐", glyph);
        check(
          string,
          "redundant var expected",
          "Int",
          Test_CursorInspector.squeeze(ty),
        );
        let lit_info =
          Test_CursorInspector.(
            find(
              infos("case 1 | _ => 1 | 2 => 3 end"),
              ~f=
                fun
                | InfoPat({ user_term: { term: Atom(Int(_)), _ }, _ }) =>
                  true
                /* Only the redundant integer literal pattern matches `2`. */
                | _ => false,
            )
          );
        let (glyph, ty) = reading(lit_info, "Expected");
        check(string, "redundant literal glyph", "↔", glyph);
        check(
          string,
          "redundant literal type",
          "Int",
          Test_CursorInspector.squeeze(ty),
        );
        check(
          bool,
          "redundant pattern law",
          true,
          projector_shows_what_the_inspector_shows((
            false,
            Programs.parse("case 1 | _ => 1 | x => 2 end"),
          )),
        );
      },
    ),
    test_case(
      "a failed selection reports the label and still has both projector readings",
      `Quick,
      () =>
      List.iter(
        [
          "module M = { let x=1 } in M.y",
          "module M = { let x=1 } in M.y + 1",
          "module M = { type T=Int } in (M.T : Int)",
        ],
        ~f=src =>
        List.iter([false, true], ~f=reveal =>
          check(
            bool,
            src,
            true,
            projector_shows_what_the_inspector_shows((
              reveal,
              Programs.parse(src),
            )),
          )
        )
      )
    ),
    test_case(
      "shape mismatch under implicit typfun matches in the fallback oracle",
      `Quick,
      () =>
      List.iter([false, true], ~f=reveal =>
        check(
          bool,
          Printf.sprintf("reveal=%b", reveal),
          true,
          projector_shows_what_the_inspector_shows((
            reveal,
            Programs.parse("let f : (x=a, y=a) = (1, 2, 3) in f"),
          )),
        )
      )
    ),
    test_case(
      "dynamic diff strips dimmed implicit poly from static comparison",
      `Quick,
      () => {
        let code = "let f : a -> Int = fun x -> 1 in let y = ^^statics(f) in y@<Int>(2)";
        let (probes, statics) = Test_DynamicTypInfer.evaluate_probes(code);
        let (id, samples) =
          switch (Id.Map.to_alist(probes)) {
          | [(id, [_] as samples)] => (id, samples)
          /* This program has one probe evaluated once. */
          | _ => fail("expected one probe with one sample")
          };
        let info = Statics.Map.lookup(id, statics) |> Option.value_exn;
        let (g, _) = observe(settings(true));
        let view =
          offside(
            ~globals=g,
            ~model="Dynamic",
            ~dynamics={
              samples,
              sample_focus: Sample.Focus.init,
              pinned_interval: None,
            },
            info,
          );
        let dyn_tokens =
          H.select(view, ~selector=".dynamic > .token")
          |> List.map(~f=H.inner_text);
        check(list(string), "dynamic tokens", ["a"], dyn_tokens);
      },
    ),
    test_case(
      "debug sidebar groups InfoPat fields together",
      `Quick,
      () => {
        let code = "let f = (type Flip(a, b) = (b, a) in let g : Flip(a, b) -> (a, b) = ? in g) in case f | (h : (b, a) -> (a, b)) => 1 end";
        let pat_info =
          Test_CursorInspector.(
            find(
              infos(code),
              ~f=
                fun
                | InfoPat({
                    user_term: { term: Asc({ term: Var("h"), _ }, _), _ },
                    _,
                  }) =>
                  true
                /* Only the ascribed `h` pattern matches. */
                | _ => false,
            )
          );
        let fields =
          debug_fields(
            ~expanded=["InfoPat"],
            ~inject_global=globals.inject_global,
            pat_info,
          );
        let shown = name =>
          H.select_first_exn(
            debug_field(fields, name),
            ~selector=".debug-field-value",
          )
          |> Test_CursorInspector.text_content;
        let syn_text = shown("syn_ty");
        let ana_text = shown("ana");
        check(
          bool,
          "InfoPat syn_ty and ana stay distinct",
          false,
          String.equal(syn_text, ana_text),
        );
      },
    ),
    test_case(
      "clicking a binding link in Implementation Validation targets that cell",
      `Quick,
      () => {
        open Web;
        let base_spec =
          CodeExercise.blank_spec(
            ~title="t",
            ~module_name="t",
            ~point_distribution={
              test_validation: 10,
              mutation_testing: 40,
              impl_grading: 50,
            },
            ~required_tests=0,
            ~provided_tests=0,
            ~num_wrong_impls=0,
          );
        let your_tests_zip =
          Parser.to_zipper(
            ~root=Sort.Exp,
            "type A = Int in let x : A = 1 in ^^statics(x)",
          )
          |> Option.value_exn;
        let spec: CodeExercise.spec = {
          ...base_spec,
          your_tests: {
            ...base_spec.your_tests,
            tests: your_tests_zip,
          },
        };
        let globals_model = Globals.Model.init();
        let core = {
          ...globals_model.settings.core,
          dynamics: false,
        };
        let ex =
          CodeExerciseMode.Model.of_spec(
            ~settings=core,
            ~instructor_mode=false,
            spec,
          )
          |> CodeExerciseMode.Update.calculate(
               ~settings=core,
               ~autoprobe_mode=globals_model.settings.autoprobe_mode,
               ~is_edited=true,
               ~schedule_action=_ =>
               ()
             );
        let editors: Editors.Model.t =
          Exercises({
            current: 0,
            exercises: [Code(ex)],
          });
        let page: Page.Model.t = {
          globals: globals_model,
          editors,
          explain_this: ExplainThisModel.init,
          selection: Exercises(Code(Cell(YourTestsValidation, MainEditor))),
        };
        let actions: ref(list(Page.Update.t)) = ref([]);
        let record = (a: Page.Update.t) =>
          Ui_effect.of_sync_fun(() => actions := actions^ @ [a], ());
        let globals_obs: Globals.t = {
          ...globals,
          settings: globals_model.settings,
          inject_global: a => record(Globals(a)),
        };
        let view_nodes =
          CodeExerciseMode.View.view(
            ~globals=globals_obs,
            ~signal=
              fun
              | MakeActive(s) => record(MakeActive(Exercises(Code(s)))),
            ~inject=a => record(Editors(Exercises(Exercise(a)))),
            ~inject_explainthis=_ => Ui_effect.Ignore,
            ~selection=Some(Cell(YourTestsValidation, MainEditor)),
            ex,
          );
        let root =
          Virtual_dom.Vdom.Node.div(view_nodes) |> H.unsafe_convert_exn;
        let links = H.select(root, ~selector=".binding-link");
        let impl_val_link =
          switch (links) {
          | [_, impl_val_link] => impl_val_link
          /* Both Test Validation and Implementation Validation render one link for A. */
          | _ => fail("expected two binding links across validation cells")
          };
        let stopped = ref(false);
        let stop = [
          (
            "stopPropagation",
            Js_of_ocaml.Js.Unsafe.inject(
              Js_of_ocaml.Js.wrap_callback(() => stopped := true),
            ),
          ),
        ];
        H.trigger(
          impl_val_link,
          ~event_name="onpointerdown",
          ~extra_fields=[
            ("button", Js_of_ocaml.Js.Unsafe.inject(0)),
            ...stop,
          ],
        );
        check(bool, "pointerdown stops propagation", true, stopped^);
        stopped := false;
        H.trigger(impl_val_link, ~event_name="onclick", ~extra_fields=stop);
        check(bool, "click stops propagation", true, stopped^);
        let after =
          List.fold_left(actions^, ~init=page, ~f=(m, a) =>
            Page.Update.update(
              ~import_log=_ => (),
              ~get_log_and=_ => (),
              ~schedule_action=_ => (),
              a,
              m,
            ).
              model
          );
        check(
          string,
          "selection switches to Implementation Validation",
          Editors.Selection.show(
            Exercises(Code(Cell(YourTestsTesting, MainEditor))),
          ),
          Editors.Selection.show(after.selection),
        );
        ProjectorView.ViewCache.clear();
      },
    ),
    test_case(
      "ViewCache reuses the views of the last frame, which act on the page as it is now",
      `Quick,
      () => {
        module Drawn = Frames();
        open Drawn;
        let expected = (n, cells) =>
          List.map(cells, ~f=i =>
            [
              sprintf("frame %d, cell %d: focus", n, i),
              sprintf("frame %d, cell %d: jump", n, i),
            ]
          );
        Web.ProjectorView.ViewCache.clear();
        let first = frame(1, ~hits=0, ~misses=4, cells);
        check(
          list(list(string)),
          "each acts for its cell",
          expected(1, [0, 1, 2, 3]),
          List.map(first, ~f=click),
        );
        let second = frame(2, ~hits=4, ~misses=0, cells);
        check(
          bool,
          "the views are reused",
          true,
          List.for_all2_exn(first, second, ~f=phys_equal),
        );
        check(
          list(list(string)),
          "and act on the page as it is now",
          expected(2, [0, 1, 2, 3]),
          List.map(second, ~f=click),
        );
        ignore(frame(3, ~hits=1, ~misses=0, [a]));
        ignore(frame(4, ~hits=1, ~misses=1, [a, b]));
        Web.ProjectorView.ViewCache.clear();
        ignore(frame(5, ~hits=0, ~misses=2, [a, b]));
        let note = Piece.mk_secondary(Id.mk(), "# change");
        let changed = {
          ...a,
          info: {
            ...a.info,
            syntax: a.info.syntax @ [note],
          },
        };
        ignore(frame(6, ~hits=0, ~misses=1, [changed]));
        ignore(frame(7, ~hits=1, ~misses=0, [changed]));
        Web.ProjectorView.ViewCache.clear();
      },
    ),
    /* Node takes seconds to count the pages. */
    test_case(
      "ViewCache holds no page but the last",
      `Slow,
      () => {
        module Drawn = Frames();
        open Drawn;
        Web.ProjectorView.ViewCache.clear();
        List.iter(
          [
            (1, 0, 4, cells),
            (2, 4, 0, cells),
            (3, 1, 0, [a]),
            (4, 1, 1, [a, b]),
          ],
          ~f=((n, hits, misses, cells)) =>
          ignore(frame(n, ~hits, ~misses, cells))
        );
        let pages_held: int =
          Js.Unsafe.js_expr(
            "require('v8').queryObjects(DrawnPage, {format: 'count'})",
          );
        check(int, "one for each cell of the last frame", 2, pages_held);
        Web.ProjectorView.ViewCache.clear();
      },
    ),
  ]
  @ compared_readings
  @ sampled_readings
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=1000,
      ~aims=[holes, errors, warnings, implicit, aliases, suggestions],
      ~slow_cases=QCheck.pair(QCheck.bool, programs),
      "projector_shows_what_the_inspector_shows",
      QCheck.pair(QCheck.bool, QCheck.make(~print=Fn.id, applications)),
      ((reveal, code)) =>
      projector_shows_what_the_inspector_shows((
        reveal,
        Programs.parse(code),
      ))
    ),
);
