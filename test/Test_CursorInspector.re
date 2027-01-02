/* The cursor inspector as rendered: which names it shows as links to their
   binding, where those links go, and the types it shows. */

open Alcotest;
open Language;
open Test_Statics_Prelude;
module H = Virtual_dom_test_helpers.Node_helpers;

let term_infos = term => infos_in(statics(term));
let infos = code => term_infos(parse_exp(code));

/* The one info in [infos] that [f] holds of. Ids are minted at parsing, so
   infos compared by id must come from one call to `infos`. */
let find = (infos: list(Info.t), ~f: Info.t => bool): Info.t =>
  switch (List.filter(infos, ~f)) {
  | [info] => info
  | found =>
    failf("expected one matching info, found %d", List.length(found))
  };

/* Whether [text] has each of [parts], one after the other. */
let rec in_order = (parts: list(string), text: string): bool =>
  switch (parts) {
  | [] => true
  | [part, ...parts] =>
    switch (String.substr_index(text, ~pattern=part)) {
    | None => false
    | Some(i) =>
      in_order(parts, String.drop_prefix(text, i + String.length(part)))
    }
  };

/* Whether [info] is of a type that has an error. */
let marked_type = (info: Info.t): bool =>
  Sort.equal(Info.sort_of(info), Typ) && Info.is_error(info);

/* A token as the inspector shows it: its text, the binding a click on it
   jumps to, and the tag shown after it. */
type token = {
  text: string,
  jumps_to: option(Id.t),
  tag: option(string),
};

let token: testable(token) =
  testable(
    (fmt, { text, jumps_to, tag }) =>
      Format.fprintf(
        fmt,
        "%s (jumps to %s, tag %s)",
        text,
        Option.value_map(jumps_to, ~default="nothing", ~f=Id.to_string),
        Option.value(tag, ~default="none"),
      ),
    (a, b) =>
      String.equal(a.text, b.text)
      && Option.equal(Id.equal, a.jumps_to, b.jumps_to)
      && Option.equal(String.equal, a.tag, b.tag),
  );

let plain = (text: string): token => {
  text,
  jumps_to: None,
  tag: None,
};

/* The whole bar the cursor inspector renders at [info]. */
let bar = (~inject_global, ~display_warnings=true, info: Info.t): H.t => {
  let settings = Web.Settings.Model.init;
  let settings = {
    ...settings,
    core: {
      ...settings.core,
      display_warnings,
    },
  };
  let globals =
    Web.Globals.Model.{
      ...init(~settings, ()),
      inject_global,
    };
  Web.CursorInspector.view(
    ~globals,
    {
      ...Web.Cursor.empty,
      inspected: Some(info),
    },
  )
  |> H.unsafe_convert_exn;
};

/* The status and any notes, without the cursor inspector's header. */
let statuses = (~inject_global, ~display_warnings=?, info: Info.t) =>
  bar(~inject_global, ~display_warnings?, info)
  |> H.select(~selector="#cursor-inspector > .status");

let view_of = (~inject_global, info) =>
  List.hd_exn(statuses(~inject_global, info));

/* A link in a type can also be inside a clickable projector or a
   Problems row. Follow it to its target and check that the click stops. */
let binding_links = (~check_pointer=false, ()) => {
  let injected = ref([]);
  let inject_global = (action: Web.Globals.Action.t) => {
    injected := [action, ...injected^];
    Ui_effect.Ignore;
  };
  let jumps_to = (link: H.t): Id.t => {
    injected := [];
    let stopped = ref(false);
    let extra_fields = [
      (
        "stopPropagation",
        Js_of_ocaml.Js.Unsafe.inject(
          Js_of_ocaml.Js.wrap_callback(() => stopped := true),
        ),
      ),
    ];
    let stops = (event_name, button, expected) => {
      stopped := false;
      H.trigger(
        link,
        ~event_name,
        ~extra_fields=[
          ("button", Js_of_ocaml.Js.Unsafe.inject(button)),
          ...extra_fields,
        ],
      );
      check(
        bool,
        Printf.sprintf("%s button %d stops at the link", event_name, button),
        expected,
        stopped^,
      );
    };
    if (check_pointer) {
      stops("onpointerdown", 0, true);
      stops("ondblclick", 0, true);
      /* The editor opens its context menu on right pointerdown. */
      stops("onpointerdown", 2, false);
    };
    stopped := false;
    H.User_actions.click_on(link, ~extra_event_fields=extra_fields);
    switch (injected^) {
    | [JumpToTileInActiveEditor(site)] when stopped^ => site
    | [JumpToTileInActiveEditor(_)] =>
      fail("a click on a binding link stops at the link")
    | _ => fail("a binding link jumps to one binding")
    };
  };
  (inject_global, jumps_to);
};

/* The tokens of the inspector's view of [info], in order. */
let inspect =
    (~render=view_of, ~sidebar=false, ~text_out=ref(""), info: Info.t)
    : list(token) => {
  let (inject_global, jumps_to) = binding_links(~check_pointer=true, ());
  let view =
    if (sidebar) {
      let globals =
        Web.Globals.Model.{
          ...init(~settings=Web.Settings.Model.init, ()),
          inject_global,
        };
      H.unsafe_convert_exn(
        Web.ProblemSidebar.problem_status_view(~globals, info),
      );
    } else {
      render(~inject_global, info);
    };
  let text = node => String.strip(H.inner_text(node));
  let rec go = (~jumps_to as link: option(Id.t), node: H.t): list(token) =>
    switch (node) {
    | Text(_)
    | Widget => []
    | Element({ children, _ }) =>
      let link =
        H.has_class(node, ~cls="binding-link")
          ? Some(jumps_to(node)) : link;
      /* A tag follows the token it tags, in the span around both. */
      let tag =
        List.find_map(children, ~f=child =>
          H.has_class(child, ~cls="binder-tag")
            ? Some(String.chop_prefix_if_exists(text(child), ~prefix="~"))
            : None
        );
      List.concat_map(children, ~f=child =>
        H.has_class(child, ~cls="token")
          ? [
            {
              text: text(child),
              jumps_to: link,
              tag,
            },
          ]
          : go(~jumps_to=link, child)
      );
    };
  text_out := H.inner_text(view);
  go(~jumps_to=None, view);
};

/* The id of the binder of type [name] that is bound where [name] already
   is, when [shadows], or where it is not. */
let binder = (infos: list(Info.t), name: string, ~shadows: bool): Id.t =>
  find(infos, ~f=info =>
    switch (info) {
    | InfoTPat({
        message:
          Some(
            TPatOk(
              TypeAlias({ name: n, _ }) | TypeParameter({ name: n, _ }),
            ),
          ),
        ctx,
        _,
      })
        when String.equal(n, name) =>
      Bool.equal(
        shadows,
        List.exists(ctx.entries, ~f=entry =>
          switch (entry) {
          | TVarEntry({ name: x, _ }) =>
            String.equal(TyVar.written(x), name)
          | VarEntry(_)
          | ConstructorEntry(_)
          | TheoremEntry(_)
          | LivelitEntry(_) => false
          }
        ),
      )
    | _ => false
    }
  )
  |> Info.id_of;

/* The token an inspector message is about: its first. */
let subject = (info: Info.t): token => List.hd_exn(inspect(info));

/* A second `Foo` alias, which statics renames apart from the first. */
let shadowed_foo = "type Foo = Int in type Foo = Foo(Int) + Bar in let v : Foo = Foo(3) in v";

/* The inspector's view for the one label in [code] that [f] holds of. */
let label_info_views = (code: string, ~f: Info.label => bool): list(H.t) =>
  List.filter_map(infos(code), ~f=info =>
    switch (info) {
    | InfoLabel(label) when f(label) =>
      Some(view_of(~inject_global=_ => Ui_effect.Ignore, InfoLabel(label)))
    | _ => None
    }
  );

let label_info_view_of = (code: string, ~f: Info.label => bool): H.t =>
  switch (label_info_views(code, ~f)) {
  | [view] => view
  | found =>
    failf("expected one matching label, found %d", List.length(found))
  };

/* Browser textContent: concatenates text nodes as written, without the
   extra spaces Node_helpers.inner_text inserts between sibling spans. */
let rec text_content = (node: H.t): string =>
  switch (node) {
  | Text(s) => s
  | Widget => ""
  | Element({ children, _ }) =>
    List.map(children, ~f=text_content) |> String.concat
  };

/* The inspector's text for the one label in [code] that [f] holds of. */
let label_message = (code: string, ~f: Info.label => bool): string =>
  label_info_view_of(code, ~f) |> text_content |> String.strip;

/* Inline code names inside a view wearing `.code .token.<cls>` (not those
   inside a type/term `.code-box-container`). */
let inline_names_with_class = (view: H.t, ~cls: string): list(string) => {
  let rec collect_tokens = (node: H.t): list(string) =>
    switch (node) {
    | Text(_)
    | Widget => []
    | Element({ children, _ }) =>
      if (H.has_class(node, ~cls="token") && H.has_class(node, ~cls)) {
        [String.strip(H.inner_text(node))];
      } else {
        List.concat_map(children, ~f=collect_tokens);
      }
    };
  let rec go = (node: H.t): list(string) =>
    switch (node) {
    | Text(_)
    | Widget => []
    | Element({ children, _ }) =>
      if (H.has_class(node, ~cls="code-box-container")) {
        [];
      } else if (H.has_class(node, ~cls="code")) {
        collect_tokens(node);
      } else {
        List.concat_map(children, ~f=go);
      }
    };
  go(view);
};
let named = (name: string, label: Info.label): bool =>
  switch (label.user_term.term) {
  | Label(n) => String.equal(n, name)
  | _ => false
  };

let inspector_node =
    (
      ~quiver=true,
      ~read_only=false,
      ~implied_hole=lazy(None),
      ~indicate=false,
      z,
      info_map,
    ) => {
  Web.CursorInspector.view(
    ~globals=
      Web.Globals.Model.init(
        ~settings={
          ...Web.Settings.Model.init,
          quiver,
        },
        (),
      ),
    {
      ...Web.Cursor.empty,
      editor_read_only: read_only,
      implied_hole,
      indicated_piece:
        indicate
          ? Haz3lcore.Indicated.for_decoration(z)
            |> Option.map(~f=({ piece, _ }: Haz3lcore.Indicated.piece) =>
                 piece
               )
          : None,
      inspected: Haz3lcore.Indicated.presented_ci(z, info_map),
      entry_value: Haz3lcore.Indicated.entry_value(z, info_map),
    },
  )
  |> H.unsafe_convert_exn;
};

let inspector_text = Test_ExplainThis.inspector_text;

let editor_statics =
    (~settings=CoreSettings.on, ~is_dynamic_term=false, ~stitch=Fn.id, z) =>
  Haz3lcore.CachedStatics.init(
    ~settings,
    ~is_dynamic_term,
    ~stitch,
    ~root=Exp,
    z,
  );

/* The inspector's bar with the caret at the ¦ in [code]. */
let bar_at =
    (
      ~projector_error: option(string)=?,
      ~zipper=Test_TabDispatch.padding_zipper,
      code,
    )
    : H.t => {
  let z = zipper(code);
  let statics = editor_statics(z);
  let model =
    Web.CodeWithStatics.Model.mk(
      ~statics,
      Haz3lcore.Editor.Model.mk(~root=Exp, z),
    );
  let cursor =
    Web.Cursor.map_opt(
      _ => None,
      Web.CodeWithStatics.Model.get_cursor_info(model),
    );
  /* Pretend the indicated projector reports [projector_error]. */
  let cursor =
    switch (projector_error, cursor.indicated_piece, cursor.editor) {
    | (Some(message), Some(Projector({ id, _ })), Some(editor)) =>
      let projector_errors =
        Id.Map.of_list([
          (id, { Haz3lcore.ProjectorBase.message: message }),
        ]);
      {
        ...cursor,
        editor:
          Some({
            ...editor,
            syntax: {
              ...editor.syntax,
              projector_errors,
            },
          }),
      };
    | (None, _, _) => cursor
    | (Some(_), _, _) => fail("expected a projector at the caret")
    };
  cursor
  |> Web.CursorInspector.view(
       ~globals=Web.Globals.Model.init(~settings=Web.Settings.Model.init, ()),
     )
  |> H.unsafe_convert_exn;
};

/* Whether the inspector in [bar] shows an error. */
let is_error = (bar: H.t): bool =>
  H.has_class(
    H.select_first_exn(bar, ~selector="#cursor-inspector"),
    ~cls="error",
  );

let check_fold = (~projector_error=?, ~zipper=?, code, expected) => {
  let bar = bar_at(~projector_error?, ~zipper?, code);
  check(bool, "marked as an error", true, is_error(bar));
  check(
    list(string),
    code,
    expected,
    H.select(bar, ~selector="#cursor-inspector > .status")
    |> List.map(~f=node =>
         H.inner_text(node)
         |> String.substr_replace_all(~pattern=" \u{200B}", ~with_="")
         |> String.strip
       ),
  );
};

/* The inspector's text with the caret at ¦ in [code] */
let at_caret = (code: string): string => {
  let z = Test_Editing.parse_zipper(code);
  inspector_node(z, editor_statics(z).info_map) |> inspector_text;
};

let bar_text = (~quiver=true, ~read_only=false, input) => {
  let z = Test_TabDispatch.padding_zipper(input);
  let statics = Test_ImpliedHole.checked(z);
  inspector_node(
    ~quiver,
    ~read_only,
    ~indicate=true,
    ~implied_hole=
      Lazy.from_fun(() => Haz3lcore.ImpliedHole.at_caret(~statics, z)),
    z,
    statics.info_map,
  )
  |> inspector_text;
};

/* The missing closing parenthesis adds a message and leaves the whole static report intact. */
let missing_delimiter_keeps_statics = term => {
  let z = Test_TabDispatch.padding_zipper("¦(" ++ Programs.show(term));
  let map = editor_statics(z).info_map;
  let ordinary = inspector_node(z, map) |> inspector_text;
  let missing = inspector_node(~indicate=true, z, map) |> inspector_text;
  !String.equal(ordinary, "Whitespace or Comment")
  && String.is_substring(missing, ~substring="Missing ) ")
  && String.equal(
       String.substr_replace_first(missing, ~pattern="Missing ) ", ~with_=""),
       ordinary,
     );
};

let delimiter_law =
  QuickAndSlow.law(
    ~quick=2,
    ~count=50,
    "missing_delimiter_keeps_statics",
    QCheck_Util.arb_exp(~minimal_idents=true, 2),
    missing_delimiter_keeps_statics,
  );

/* The inspector says which delimiters a tile at the caret lacks. */
let syntax_error_case =
    (~read_only=false, input: string, expected: option(string)) =>
  test_case(
    (read_only ? "read-only " : "")
    ++ "syntax error at "
    ++ String.escaped(input),
    `Quick,
    () => {
      let text = bar_text(~read_only, input);
      let says = message => String.is_substring(text, ~substring=message);
      switch (expected) {
      | Some(message) =>
        check(
          bool,
          Printf.sprintf("%S says %S", text, message),
          true,
          says(message),
        )
      | None =>
        check(
          bool,
          Printf.sprintf("%S says nothing is missing", text),
          false,
          says("Missing"),
        )
      };
    },
  );

/* Inspect the ids actually printed in the name slot, including its children. */
let check_name = (~wrong, code, z, cs: Haz3lcore.CachedStatics.t, cls, count) => {
  open Haz3lcore;
  let map = cs.info_map;
  let theorem =
    find(infos_in(map), ~f=info =>
      switch (Info.cls_of(info)) {
      | Exp(Theorem) => true
      | _ => false
      }
    );
  let name =
    switch (Segment.find_ctx(Zipper.zip(z), Info.id_of(theorem))) {
    | Some((_, _, Tile({ children: [name, _], _ }))) => name
    | _ => failf("missing theorem in %s", code)
    };
  let ids = Segment.IDs.all(name) |> List.filter(~f=Id.Map.mem(map));
  check(int, code ++ " name pieces", count, List.length(ids));
  check(bool, code ++ " theorem marked", false, Info.is_error(theorem));
  let root = Segment.root_id(Segment.skel(~sort=Hyp, name), name);
  let sort = Info.sort_of(Id.Map.find_exn(map, root));
  check(string, code ++ " name sort", "Hyp", Sort.to_string(sort));
  let marked = List.mem(cs.error_ids, root, ~equal=Id.equal);
  check(bool, code ++ " name marked", wrong, marked);
  let message = wrong ? "Not a valid theorem name" : cls;
  let expected = "Hyp / " ++ cls ++ " " ++ message;
  List.iter(
    ids,
    ~f=id => {
      let at = Move.jump_to_id_indicated(z, id) |> Option.value_exn;
      check(
        string,
        code,
        expected,
        inspector_node(at, map) |> inspector_text,
      );
    },
  );
};

let theorem_name = (~prefix="", ~wrong=false, name, cls, count) => {
  let code = prefix ++ "theorem " ++ name ++ " = true in 1";
  test_case(
    "code and result of " ++ code,
    `Quick,
    () => {
      let z = Test_Editing.parse_text(code);
      let settings = {
        ...CoreSettings.on,
        evaluation: {
          ...CoreSettings.on.evaluation,
          show_fn_bodies: true,
        },
      };
      let cs = editor_statics(~settings, z);
      let (result, _) =
        Evaluator.evaluate(~env=Builtins.env_init, cs.elaborated);
      let display =
        Web.CodeWithStatics.Model.mk_from_exp(
          ~settings,
          ~root=Exp,
          ~ctx=Haz3lcore.ExpToSegment.in_scope_everywhere,
          result,
        );
      let out = display.editor.state.zipper;
      let dynamic =
        editor_statics(
          ~settings,
          ~is_dynamic_term=true,
          ~stitch=_ => result,
          out,
        );
      check_name(~wrong, "result " ++ code, out, dynamic, cls, count);
      check_name(~wrong, code, z, cs, cls, count);
    },
  );
};

/* The inspector's text for the one expression or pattern of [code] that
   prints as [term]. */
let shown_on = (code: string, term: string): string => {
  let info =
    find(infos(code), ~f=info =>
      switch (info) {
      | InfoExp(_)
      | InfoPat(_) =>
        String.equal(Haz3lcore.ErrorPrint.term_string_of(info), term)
      | _ => false
      }
    );
  inspect(info) |> List.map(~f=t => t.text) |> String.concat;
};

/* (code, the term at the cursor, the tokens the inspector shows). A `?` is
   drawn as a hole, which is no token, so of `(?)` only its parentheses would
   show here. */
let unknown_entries = [
  (
    "let f : (Int, Int) -> Int = ? in fun x -> f(x, ?)",
    "x, ?",
    "(,)(Int,Int)",
  ),
  /* nested */
  (
    "let f : ((Int, Int), Int) -> Int = ? in fun x -> f((x, ?), ?)",
    "(x, ?), ?",
    "((,),)((Int,Int),Int)",
  ),
  /* a pattern, expected to be of a type written with `(?)` */
  ("let p : [((?), Int)] = ? in let [(a, b)] = p in 1", "a, b", "(?,Int)"),
  /* the user's own `(?)`, which the program keeps (below) */
  ("let x : ((?), Int) = ? in x, 1", "x, 1", "((?,Int),Int)"),
];

/* All three presentation routes must retain the same source diagnostics.
   Comparing tokens retains binding identity; inspect actually clicks links. */
let module_diagnostic_tests =
  List.map(
    [
      ("missing value", {|module M = {let x = 1} in M.absent|}),
      ("missing type", {|module M = {type T = Int} in (1 : M.Absent)|}),
      (
        "missing submodule",
        {|module M = {module N = {type T = Int}} in (1 : M.Absent.T)|},
      ),
      (
        "duplicate signature member",
        {|type S = {let x : Int; let x : Bool} in 1|},
      ),
      ("type used as value", {|module M = {type T = Int} in M.T|}),
      (
        "incompatible member",
        {|module M : {let x : Bool} = {let x = 1} in M.x|},
      ),
      (
        "shadowed module path",
        {|module M = {type T = Int} in let x : M.T = 1 in module M = {type T = Bool} in (x : M.T)|},
      ),
    ],
    ~f=((name, code)) =>
    test_case(
      name,
      `Quick,
      () => {
        let (_, problems) = Test_ProblemCollection.from_string_exn(code);
        let errors =
          List.filter_map(
            problems, ~f=(p: Haz3lcore.ProblemCollection.problem) =>
            switch (p.category, p.source) {
            | (Static, FromInfo(info)) => Some(info)
            | _ => None
            }
          );
        check(int, "exactly one static diagnostic", 1, List.length(errors));
        let ids = List.map(errors, ~f=Info.id_of);
        check(
          int,
          "one diagnostic per source",
          List.length(ids),
          List.length(List.dedup_and_sort(ids, ~compare=Id.compare)),
        );
        List.iter(
          errors,
          ~f=info => {
            let inspector_text = ref("");
            let sidebar_text = ref("");
            let tokens = inspect(~text_out=inspector_text, info);
            check(
              list(token),
              "sidebar and inspector preserve text, tags, and links",
              tokens,
              inspect(~sidebar=true, ~text_out=sidebar_text, info),
            );
            check(
              string,
              "complete diagnostic text",
              /* Only the inspector prefixes an expression's type with a colon. */
              String.chop_prefix_if_exists(inspector_text^, ~prefix=": "),
              sidebar_text^,
            );
            let subject =
              switch (name) {
              | "missing value" => "absent"
              | "missing type"
              | "missing submodule" => "Absent"
              | "type used as value" => "T"
              | "incompatible member" => "Bool"
              | "duplicate signature member" => "declared more than once"
              | _ => "M"
              };
            check(
              bool,
              "diagnostic names its subject: " ++ inspector_text^,
              true,
              String.is_substring(inspector_text^, ~substring=subject),
            );
            check(
              bool,
              "CLI error text is not empty",
              true,
              !
                String.is_empty(
                  Haz3lcore.ErrorPrint.string_of_marks(
                    info,
                    Info.marks_of(info),
                  ),
                ),
            );
          },
        );
      },
    )
  );

/* With the caret at each item that is broken, or has an operator that is */
let broken_signature_items =
  test_case("a broken item of a signature says what is wrong", `Quick, () =>
    List.iter(
      [
        ("1 ¦@@ 2", "A signature item begins with let, type or module"),
        ("¦1abc", "A signature item begins with let, type or module"),
        ("¦[1]", "Broken expression"),
      ],
      ~f=((item, says)) => {
        let shown =
          at_caret("let s : { let x : Int; " ++ item ++ " } = ? in s");
        check(
          bool,
          item ++ ": " ++ shown,
          true,
          String.is_substring(shown, ~substring=says),
        );
      },
    )
  );

let binding_spellings =
  test_case("a definition shows the names in its binding", `Quick, () =>
    List.iter(
      [
        (
          "module M = { type Point = (Int, Int); le¦t origin : Point = (0, 0) } in M.origin",
          "origin : Point",
        ),
        (
          "module M = { type Point = (Int, Int); le¦t (x : Point, y) = ((0, 0), true) } in M",
          "( Point , Bool )",
        ),
        (
          "type I = Int in type J = Int in module M = { le¦t x : I = (1:J) } in M",
          "x : I",
        ),
        (
          "module M = { type I = Int; mo¦dule N : {let x:I} = {let x=1} } in M",
          "N : { let x : I }",
        ),
        ("module M : {let x:Int} = {le¦t x = ?} in M", "x : Int"),
      ],
      ~f=((code, expected)) => {
        let shown = at_caret(code);
        check(
          bool,
          shown,
          true,
          String.is_substring(shown, ~substring=expected),
        );
      },
    )
  );

let path_signature_spellings =
  test_case(
    "viewing a module path keeps the names within its signature", `Quick, () =>
    List.iter(
      [
        "module M = { type Point = (Int, Int); let origin : Point = (0, 0) } in let p : M¦.Point = M.origin in p",
        "module M = { module I = { type Point = (Int, Int); let origin : Point = (0, 0) } } in let p : M.I¦.Point = M.I.origin in p",
        "type S = { type Point = (Int, Int); let origin : Point } in let p : S¦..Point = (0,0) in p",
        "module M : {type Point = (Int, Int); let origin : Point} = {type Point=(Int,Int); let origin=(0,0)} in module N=M in let p : N¦.Point = N.origin in p",
      ],
      ~f=code => {
        let shown = at_caret(code);
        check(
          bool,
          shown,
          true,
          String.is_substring(shown, ~substring="let origin : Point"),
        );
      },
    )
  );

let expected_member_labels =
  test_case(
    "a tuple pattern leaves its unwritten labels to the definition", `Quick, () =>
    List.iter(
      [
        (
          {|module P : {let a : Int; let b : Int} = {let (a, b) = ¦(1, "s")} in P|},
          "( Int , Int )",
        ),
        (
          "module P : {let a : Int; let b : Int} = {let (a, b) = ¦1} in P",
          "( Int , Int )",
        ),
        (
          "module P : {let a : Int; let b : Int} = {let (a,b)=¦(x=1,y=true)} in P",
          "( x = Int , y = Int )",
        ),
        (
          "module P : {let a : Int; let b : Int} = {let (?=a,b)=¦1} in P",
          "( = Int , Int )",
        ),
        (
          "module P : {let a : Int; let b : Int} = {let (_=a,b)=¦1} in P",
          "( _ = Int , Int )",
        ),
        (
          "module M : {let a : (?=Int, ?=Int); let b:Int}={let (a,b)=¦1} in M",
          "( ( ? = Int , ? = Int ) , Int )",
        ),
      ],
      ~f=((source, expected)) => {
        let shown = at_caret(source);
        check(
          bool,
          shown,
          true,
          String.is_substring(shown, ~substring="expected type " ++ expected),
        );
      },
    )
  );

let module_member_views =
  test_case(
    "module and signature members render their types",
    `Quick,
    () => {
      let all =
        infos(
          "module M : {type T = Int; let x : Int} = {type T = Int; let x = 1} in M.x",
        );
      List.iter(
        [true, false],
        ~f=is_sig => {
          let members =
            List.filter(all, ~f=info =>
              switch (info) {
              | InfoSig(_) => is_sig
              | InfoMod(_) => !is_sig
              | _ => false
              }
            );
          check(int, "two members", 2, List.length(members));
          List.iter(
            members,
            ~f=info => {
              let shown = ref("");
              let ts = inspect(~text_out=shown, info);
              check(
                bool,
                "member's Int type is visible: " ++ shown^,
                true,
                String.is_substring(shown^, ~substring="Int"),
              );
              check(
                list(token),
                "sidebar member links",
                ts,
                inspect(~sidebar=true, info),
              );
            },
          );
        },
      );
      let subject = (~badge, ~expected, all) => {
        let member =
          find(
            all,
            ~f=
              fun
              | InfoMod(_) => true
              | _ => false,
          );
        List.iter(
          [false, true],
          ~f=sidebar => {
            let shown = ref("");
            ignore(inspect(~sidebar, ~text_out=shown, member));
            check(bool, shown^, true, in_order(expected, shown^));
            check(
              bool,
              shown^,
              false,
              String.is_substring(shown^, ~substring=badge),
            );
          },
        );
      };
      subject(
        ~badge="Let definition",
        ~expected=["Int", "Bool"],
        infos("{ let (a,b) = (1,true) }"),
      );
      let value =
        Test_Evaluator_Prelude.(
          evaluate(
            elaborate(parse_exp("module M = { let answer = 1 } in M")),
          )
        );
      subject(
        ~badge="Module binding",
        ~expected=["answer", "Int"],
        term_infos(value),
      );
      /* Parameterized type members show their name, not "Type declaration". */
      let param_all = infos("{ type Box(a) = (a, a) }");
      let param_mod =
        find(param_all, ~f=info =>
          switch (info) {
          | InfoMod({ user_term: { term: ModType(_), _ }, _ }) => true
          | _ => false
          }
        );
      let shown = ref("");
      ignore(inspect(~text_out=shown, param_mod));
      check(
        bool,
        "parameterized type member shows its name: " ++ shown^,
        true,
        String.is_substring(shown^, ~substring="Box"),
      );
      check(
        bool,
        "parameterized type member does not fall back to class name: "
        ++ shown^,
        false,
        String.is_substring(shown^, ~substring="Type declaration"),
      );
    },
  );

/* Whether [text] has [name] as a word: a type's name or a path's last. */
let has_word = (text: string, ~name: string): bool =>
  String.split_on_chars(text, ~on=String.to_list(" .,:;()[]{}+\n"))
  |> List.mem(_, name, ~equal=String.equal);

/* A type that the signature does not list: the inspector shows its name in the
   module, and nowhere outside, whatever the cursor is on. */
let left_out_names =
  test_case(
    "the name of a type that is left out is not shown outside its module",
    `Quick,
    () => {
      let body = "{ type Gone = (Int, Int); let h : Gone = (3, 4); let y : Gone = (1, 2) }";
      List.iter(
        [
          "module M : { let y : (Int, Int) } = " ++ body ++ " in (M, M.y)",
          "module M : { let y : ? } = " ++ body ++ " in (M, M.y)",
          "let m : { let y : (Int, Int) } = " ++ body ++ " in (m, m.y)",
          "let f = fun (m : { let y : (Int, Int) }) -> m.y in f("
          ++ body
          ++ ")",
          "module P : { module I : { let y : (Int, Int) } } = { module I = "
          ++ body
          ++ " } in (P, P.I, P.I.y)",
        ],
        ~f=program => {
          let (inside, outside) =
            infos(program)
            |> List.filter(~f=(info: Info.t) =>
                 switch (info) {
                 | InfoExp(_)
                 | InfoPat(_)
                 | InfoHyp(_)
                 | InfoMPat(_)
                 | InfoTyp(_)
                 | InfoSig(_)
                 | InfoLabel(_) => true
                 /* The items say the name themselves. */
                 | InfoMod(_)
                 | InfoTPat(_)
                 | InfoDrv(_)
                 | Secondary(_) => false
                 }
               )
            |> List.partition_tf(~f=info =>
                 List.exists(Info.ctx_of(info).entries, ~f=entry =>
                   switch (entry) {
                   | TVarEntry({ name, _ }) =>
                     String.equal(TyVar.written(name), "Gone")
                   | VarEntry(_)
                   | ConstructorEntry(_)
                   | TheoremEntry(_)
                   | LivelitEntry(_) => false
                   }
                 )
               );
          let shows_it = info => {
            let shown = ref("");
            let _: list(token) = inspect(~text_out=shown, info);
            has_word(shown^, ~name="Gone") ? Some(shown^) : None;
          };
          check(
            bool,
            "shown in the module of " ++ program,
            true,
            List.exists(inside, ~f=info => Option.is_some(shows_it(info))),
          );
          check(
            list(string),
            "shown outside the module of " ++ program,
            [],
            List.filter_map(outside, ~f=shows_it),
          );
        },
      );
    },
  );

/* The inspector is one line, whatever the size of a module. */
let many_members =
  test_case(
    "a module of 200 members shows some of them, and how many there are more",
    `Quick,
    () => {
      let items = form =>
        String.concat(
          ~sep="; ",
          List.init(200, ~f=i =>
            String.substr_replace_all(
              form,
              ~pattern="#",
              ~with_=Int.to_string(i + 1),
            )
          ),
        );
      let shown = (program, ~is_at) => {
        let shown = ref("");
        ignore(inspect(~text_out=shown, find(infos(program), ~f=is_at)));
        shown^;
      };
      let at_label = (name, info: Info.t) =>
        switch (info) {
        | InfoLabel({ user_term: { term: Label(l), _ }, _ }) =>
          String.equal(l, name)
        | _ => false
        };
      let at_type = (info: Info.t) =>
        switch (info) {
        | InfoTyp({ user_term, _ }) =>
          Option.exists(Typ.var_of(user_term), ~f=x =>
            String.equal(TyVar.written(x), "M")
          )
        | _ => false
        };
      let values = "module M = { " ++ items("let v# = 1") ++ " } in ";
      let types = "module M = { " ++ items("type T# = Int") ++ " } in ";
      List.iter(
        [
          (
            values ++ "M.v7",
            at_label("v7"),
            "Module member v7 of a module with members: v1 , v2 , v3 , v4 , v5 and 195 more",
          ),
          (
            values ++ "M.none",
            at_label("none"),
            "Module has no member none ; its members are v1 , v2 , v3 , v4 , v5 and 195 more",
          ),
          (
            types ++ "(? : M)",
            at_type,
            "M is a module, not a type ; its types are M.T1 , M.T2 , M.T3 , M.T4 , M.T5 and 195 more",
          ),
        ],
        ~f=((program, is_at, expected)) => {
        check(
          string,
          "five members and the rest",
          expected,
          shown(program, ~is_at),
        )
      });
    },
  );

let module_path_links =
  test_case(
    "a path links to its module, and one of a module it shadows is written out",
    `Quick,
    () => {
      let all =
        infos(
          "module M = {type T = Int} in let x : M.T = 1 in module M = {type T = Bool} in (x : M.T)",
        );
      let roots =
        List.filter_map(all, ~f=info =>
          switch (info) {
          | InfoTyp({ user_term, expects: ProjectionExpected, _ })
              when
                Option.exists(Typ.var_of(user_term), ~f=v =>
                  String.equal(TyVar.written(v), "M")
                ) =>
            Info.get_binding_site(info)
          | _ => None
          }
        );
      let roots = List.dedup_and_sort(roots, ~compare=Id.compare);
      check(int, "two distinct source bindings", 2, List.length(roots));
      let error = find(all, ~f=info => !List.is_empty(Info.marks_of(info)));
      let inner =
        List.find_map(Info.ctx_of(error).entries, ~f=entry =>
          switch (entry) {
          | VarEntry({ name, id, _ })
              when String.equal(TyVar.written(name), "M") =>
            Some(id)
          | VarEntry(_)
          | TVarEntry(_)
          | ConstructorEntry(_)
          | TheoremEntry(_)
          | LivelitEntry(_) => None
          }
        );
      List.iter(
        [false, true],
        ~f=sidebar => {
          let names =
            List.filter(inspect(~sidebar, error), ~f=t =>
              String.equal(t.text, "M")
            );
          /* The outer module cannot be named here, so its type is `Int`. */
          check(int, "one module is named", 1, List.length(names));
          check(
            list(
              option(
                testable(Fmt.using(Id.to_string, Fmt.string), Id.equal),
              ),
            ),
            "by its binding, not the one it shadows",
            [inner],
            List.map(names, ~f=t => t.jumps_to),
          );
          check(
            bool,
            "without a tag",
            true,
            List.for_all(names, ~f=t => Option.is_none(t.tag)),
          );
        },
      );
    },
  );
/* The views put zero-width spaces in, which are not ASCII */
let squeeze =
  String.filter(~f=c => !Char.is_whitespace(c) && Char.to_int(c) < 128);

let without_warnings = (info: Info.t): Info.t =>
  switch (info) {
  | InfoPat(i) =>
    InfoPat({
      ...i,
      warnings: [],
    })
  | InfoExp(i) =>
    InfoExp({
      ...i,
      warnings: [],
    })
  | InfoTPat(_)
  | InfoTyp(_)
  | InfoDrv(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoHyp(_)
  | InfoMPat(_)
  | InfoLabel(_)
  | Secondary(_) => fail("unexpected warning")
  };

/* The tooltip preserves the whole note when the bar clips it. */
let tooltip_matches_note = (note: H.t) =>
  switch (note) {
  | Element({ attributes, _ }) =>
    List.Assoc.find(attributes, "title", ~equal=String.equal)
    |> Option.exists(~f=title =>
         String.equal(
           title,
           H.inner_text(note)
           |> String.substr_replace_all(~pattern=" \u{200B}", ~with_=""),
         )
       )
  | Text(_)
  | Widget => false
  };

/* The classes of [node], which colour it. */
let classes = (node: H.t): option(string) =>
  switch (node) {
  | Element({ attributes, _ }) =>
    List.Assoc.find(attributes, "class", ~equal=String.equal)
  | Text(_)
  | Widget => None
  };

/* A warning leaves the same type or kind, including its status class, tags and link targets, before the note. */
let a_warning_hides_no_type = info => {
  let bare = without_warnings(info);
  let render = statuses(~inject_global=_ => Ui_effect.Ignore);
  switch (render(bare), render(info)) {
  /* One status alone becomes that same status plus exactly one warning note. */
  | ([expected], [actual, note]) =>
    H.has_class(note, ~cls="warning")
    && !String.is_empty(text_content(expected))
    && !String.is_empty(text_content(note))
    && tooltip_matches_note(note)
    && Option.equal(String.equal, classes(expected), classes(actual))
    && String.equal(text_content(expected), text_content(actual))
    && List.equal(Alcotest.equal(token), inspect(bare), inspect(info))
  | _ => false
  };
};

/* Check every warned term in each draw, except where an error takes precedence. */
let warning_law =
  QuickAndSlow.law(
    ~quick=3,
    ~count=500,
    "a_warning_hides_no_type",
    Programs.arb({
      ...Programs.running,
      shadows: true,
    }),
    term => {
      let warned =
        List.filter(term_infos(term), ~f=info =>
          Info.is_warning(info) && !Info.is_error(info)
        );
      QCheck.assume(!List.is_empty(warned));
      List.for_all(warned, ~f=a_warning_hides_no_type);
    },
  );

/* Each `x` is a duplicate, which is an error, and unused, which is a warning. */
let error_and_warning = "let (x, x) = (1, 2) in 3";

let an_error_hides_the_warning = () => {
  let marked =
    List.filter(infos(error_and_warning), ~f=info =>
      Info.is_error(info) && Info.is_warning(info)
    );
  check(
    list(list(option(string))),
    "the inspector shows each x's error alone",
    [[Some("error status")], [Some("error status")]],
    List.map(marked, ~f=info =>
      statuses(~inject_global=_ => Ui_effect.Ignore, info)
      |> List.map(~f=classes)
    ),
  );
  Test_ProblemCollection.check_row_statuses(
    ~rows=
      ".problem-row."
      ++ Web.SidebarModel.Settings.category_row_cls(
           Haz3lcore.ProblemCollection.Static,
         ),
    error_and_warning,
    ["Duplicate Variable: x", "Duplicate Variable: x"],
  );
};

let warnings_switched_off = () => {
  let info = find(infos("let x = 1 in 2"), ~f=Info.is_warning);
  let enabled = bar(~inject_global=_ => Ui_effect.Ignore, info);
  check(
    int,
    "before switching warnings off, the header indicates a warning",
    1,
    List.length(
      H.select(
        enabled,
        ~selector="#cursor-inspector.warning > .ci-header.warning",
      ),
    ),
  );
  let shown =
    bar(~inject_global=_ => Ui_effect.Ignore, ~display_warnings=false, info);
  check(
    list(string),
    "the type alone",
    [":Int"],
    H.select(shown, ~selector="#cursor-inspector > .status")
    |> List.map(~f=node => squeeze(text_content(node))),
  );
  check(
    int,
    "nothing is coloured as a warning",
    0,
    List.length(H.select(shown, ~selector=".warning")),
  );
};

/* Only a failed lookup can be a reference to the module being defined. */
let module_self_reference = () => {
  let cases = [
    ("M", true, "module M = { let f = fun n -> M.f(n) } in 1"),
    (
      "M",
      false,
      "module M = { let f = fun n -> case n | M.A => 1 end } in M",
    ),
    ("m", true, "let m = ({ let f = fun n -> m.f(n) }) in m"),
    ("N", false, "{ module N = { module X = { let x = N } } }"),
    ("A", false, "module A : { let x : Int } = { let x = A.x } in A"),
  ];
  let check_case = (~syntax_errors=0, (name, call, code)) => {
    let expected =
      [name, "own definition"]
      @ (call ? ["For example", "f(n)", name ++ ".f(n)"] : []);
    let (syntax, rest) =
      List.partition_tf(infos(code), ~f=Info.is_syntax_error);
    check(int, code, syntax_errors, List.length(syntax));
    let marked = find(rest, ~f=Info.is_error);
    let text =
      Haz3lcore.ErrorPrint.string_of_marks(marked, Info.marks_of(marked));
    let shown =
      H.inner_text(view_of(~inject_global=_ => Ui_effect.Ignore, marked));
    List.iter([text, shown], ~f=message =>
      check(
        bool,
        code ++ " — " ++ message,
        true,
        in_order(expected, message),
      )
    );
  };
  List.iter(cases, ~f=case => check_case(case));
  /* The stray x breaks the pattern, but M still has its own diagnostic. */
  check_case(
    ~syntax_errors=1,
    (
      "M",
      false,
      "module M = { let f = fun n -> case n | M.A x => 1 end } in M",
    ),
  );
  /* A misplaced expression or pattern keeps its own errors alongside
     the error on the label or theorem name that hosts it. */
  List.iter(
    [
      ("(M.x = 1)", "Invalid label"),
      ("fun n -> case n | (M.A = x) => 1 end", "Invalid label"),
      ("theorem M.A = true in 1", "Not a valid theorem name"),
    ],
    ~f=((body, error)) => {
      let code = "module M = { let f = " ++ body ++ " } in M";
      Test_ErrorPrint.check_has(code, error);
      Test_ErrorPrint.check_has(code, "Module M is out of scope");
    },
  );
  let outer = "module M = { let x = 1 } in module M = { let x = M.x } in M";
  check(bool, outer, false, List.exists(infos(outer), ~f=Info.is_error));
  let other = "module M = { let x = N.x } in M";
  Test_ErrorPrint.says(other, "Constructor is not defined");
};

/* Adding a fragment to a pattern cannot change the scope of its qualifier.
   An earlier M, when present, exports the constructor being matched. */
let unfinished_pattern_scope =
  QuickAndSlow.law(
    ~quick=4,
    ~count=40,
    "a stray pattern fragment preserves the qualifier's diagnostic",
    QCheck.pair(QCheck.int_range(0, 3), QCheck.int_range(0, 3)),
    ((depth, extra)) => {
      let rec nest = (n, item) =>
        n == 0
          ? item
          : nest(
              n - 1,
              "module N" ++ Int.to_string(n) ++ " = { " ++ item ++ " }",
            );
      let check_scope = (prefix, expected) => {
        let check_pattern = (suffix, broken) => {
          let item = "let f = fun n -> case n | M.A" ++ suffix ++ " => 1 end";
          let code =
            prefix ++ "module M = { " ++ nest(depth, item) ++ " } in M";
          let (syntax, rest) =
            List.partition_tf(infos(code), ~f=Info.is_syntax_error);
          check(bool, code, broken, !List.is_empty(syntax));
          check(
            list(testable(Mark.pp, equal_mark)),
            code,
            expected,
            List.concat_map(rest, ~f=Info.marks_of),
          );
        };
        check_pattern("", false);
        check_pattern(
          String.concat(
            List.init(1 + extra, ~f=i => " x" ++ Int.to_string(i)),
          ),
          true,
        );
      };
      check_scope("", [ModuleSelfReference("M")]);
      check_scope("module M = { type T = + A } in ", []);
      true;
    },
  );

let check_reading = ((code, expected)) =>
  check(
    string,
    code,
    expected,
    /* After the form's name, and without the zero-width spaces that end
       a line of code. */
    at_caret(code)
    |> String.substr_replace_all(~pattern="\u{200B}", ~with_="")
    |> String.lsplit2_exn(~on=':')
    |> snd
    |> String.split(~on=' ')
    |> List.filter(~f=word => !String.is_empty(word))
    |> String.concat(~sep=" "),
  );

let cursor_of = (statics, z) => {
  Haz3lcore.(
    Web.CodeWithStatics.Model.(
      mk(~statics, Editor.Model.mk(~root=Exp, z)) |> get_cursor_info
    )
  );
};

/* Selecting the whole program inspects its root from either end. */
let selection_inspects_the_root = code => {
  open Haz3lcore;
  let z = Test_Editing.perform(AtOnce.zipper(code), [Select(All)]);
  let statics = editor_statics(z);
  let root = Exp.rep_id(statics.term);
  let presented =
    Indicated.presented(
      statics.info_map,
      Statics.Map.lookup(root, statics.info_map),
    )
    |> Option.value_exn;
  let sees_root = z => {
    let cursor = cursor_of(statics, z);
    Option.exists(cursor.inspected, ~f=info =>
      Id.equal(Info.id_of(presented), Info.id_of(info))
      && Cls.equal(Info.cls_of(presented), Info.cls_of(info))
    );
  };
  !Selection.is_empty(z.selection)
  && sees_root(z)
  && sees_root({
       ...z,
       selection: Selection.toggle_focus(z.selection),
     });
};

let selected_programs = {
  let edge = QCheck.Gen.oneof_list([" ", "\n", "#(outer)# ", " #(end)#\n"]);
  QCheck.make(
    ~print=Fn.id,
    QCheck.Gen.map3(
      (left, code, right) => left ++ code ++ right,
      edge,
      Programs.gen(
        ~one_result=true,
        {
          ...Programs.running,
          size: 1,
        },
      ),
      edge,
    ),
  );
};

let selection_law =
  QuickAndSlow.law(
    ~quick=1,
    ~count=40,
    "selection_inspects_the_root",
    selected_programs,
    selection_inspects_the_root,
  );

let goto_def =
    (info_map, syntax: Haz3lcore.CachedSyntax.t, z: Haz3lcore.Zipper.t) =>
  Haz3lcore.Move.go(
    ~statics=info_map,
    ~problem_ids=Sequence.empty,
    ~col_target=0,
    ~measured=syntax.measured,
    ~refractor_rows=Id.Map.empty,
    Goal(BindingSiteOfIndicatedVar),
    z,
  );

let called_int = ": Int inconsistent with expected type ->";

let tests = (
  "CursorInspector",
  warning_law
  @ unfinished_pattern_scope
  @ selection_law
  @ delimiter_law
  @ [
    test_case(
      "A module name in its own definition",
      `Quick,
      module_self_reference,
    ),
    test_case(
      "a dynamic type is complete",
      `Quick,
      () => {
        let text = at_caret("1 : " ++ BaseAtom.dynamic_token ++ "¦");
        check(
          bool,
          text,
          true,
          String.is_substring(text, ~substring="checks its uses at run time"),
        );
      },
    ),
    test_case(
      "select all presents wrapped terms and ignores outer trivia", `Quick, () =>
      List.iter(["1 + 2 ", "1 + 2\n", "#(first)# (1, 2) #(last)#"], ~f=src =>
        check(bool, src, true, selection_inspects_the_root(src))
      )
    ),
    test_case(
      "cursor reads reuse the selection but consult current statics",
      `Quick,
      () => {
        open Haz3lcore;
        open Web.CodeWithStatics.Model;
        let z = Test_Editing.parse_zipper("§1 + 2 + 3¦");
        let model =
          mk(~statics=editor_statics(z), Editor.Model.mk(~root=Exp, z));
        let first = get_cursor_info(model);
        let again = get_cursor_info(model);
        let term = Option.map(~f=ErrorPrint.term_string_of);
        check(
          option(string),
          "selected root",
          Some("1 + 2 + 3"),
          term(first.inspected),
        );
        check(
          bool,
          "selected piece",
          true,
          Option.is_some(first.indicated_piece),
        );
        check(
          bool,
          "reuse range lookup",
          true,
          phys_equal(first.indicated_piece, again.indicated_piece),
        );
        let stale =
          get_cursor_info({
            ...model,
            statics: CachedStatics.empty,
          });
        check(bool, "no stale info", true, Option.is_none(stale.inspected));
        let editor = model.editor;
        let syntax = {
          ...editor.syntax,
          term_data: TermData.empty,
        };
        let changed =
          get_cursor_info({
            ...model,
            editor: {
              ...editor,
              syntax,
            },
          });
        check(
          option(string),
          "new syntax, same selection",
          Some("3"),
          term(changed.inspected),
        );
      },
    ),
    test_case(
      "an unmatched opener marks the header and keeps the type",
      `Quick,
      () => {
        let z = Test_TabDispatch.padding_zipper("¦(1");
        let node =
          inspector_node(~indicate=true, z, editor_statics(z).info_map);
        check(
          int,
          "error header",
          1,
          List.length(H.select(node, ~selector=".ci-header.error")),
        );
        check(
          bool,
          "type",
          true,
          String.is_substring(H.inner_text(node), ~substring="Int"),
        );
      },
    ),
    test_case(
      "a buffer keeps the caret reading",
      `Quick,
      () => {
        open Haz3lcore;
        /* Hold syntax and statics fixed so that only the selection mode
           changes. Rechecking would discard the buffer and its ids. */
        let normal = Test_Editing.parse_zipper("§1 + 2¦");
        let statics = editor_statics(normal);
        let term = Option.map(~f=ErrorPrint.term_string_of);
        check(
          option(string),
          "normal",
          Some("1 + 2"),
          term(cursor_of(statics, normal).inspected),
        );
        let z = {
          ...normal,
          selection: {
            ...normal.selection,
            mode: Buffer(Parsed),
          },
        };
        let caret = term(Indicated.presented_ci(z, statics.info_map));
        check(option(string), "caret", Some("2"), caret);
        check(
          option(string),
          "buffer",
          caret,
          term(cursor_of(statics, z).inspected),
        );
      },
    ),
    test_case(
      "a pattern hole explains its alias",
      `Quick,
      () => {
        let shown = at_caret("type t = Int in let ¦? : t = 1 in 1");
        check(
          bool,
          shown,
          true,
          in_order(["pattern", "of type", "t", "=", "Int"], shown),
        );
      },
    ),
    test_case("only annotations supply expectations across a let", `Quick, () =>
      List.iter(
        [
          ("let ¦(x, y) = (1, 2) in ?", "( Int , Int )"),
          ("let (x, y) = ¦(1, 2) in ?", "( Int , Int )"),
          (
            "let ((x, y), z) = ¦((1, true), 2) in z",
            "( ( Int , Bool ) , Int )",
          ),
          ("let (x : Int, y) = (¦1, 2) in y", "Int equals expected type"),
          (
            "let (x, y) : (Int, Int) = ¦(1, 2) in y",
            "( Int , Int ) equals expected type",
          ),
        ],
        ~f=check_reading,
      )
    ),
    test_case(
      "a complete selection inspects its term from either end",
      `Quick,
      () => {
        open Haz3lcore;
        let check_selection = (src, expected) => {
          let z = Test_Editing.parse_zipper(src);
          check(bool, src, false, Selection.is_empty(z.selection));
          let statics = editor_statics(z);
          let cursor = cursor_of(statics, z);
          let term = info => Option.map(info, ~f=ErrorPrint.term_string_of);
          let expected =
            switch (expected) {
            | Some(_) => expected
            | None => term(Indicated.presented_ci(z, statics.info_map))
            };
          check(option(string), src, expected, term(cursor.inspected));
        };
        List.iter(["§1 + 2¦", "¦1 + 2§", "(§1 + 2¦) * 3"], ~f=src =>
          check_selection(src, Some("1 + 2"))
        );
        List.iter(
          ["§string_compare(?¦", "¦string_compare(?§"],
          ~f=src => {
            let z = Test_Editing.parse_zipper(src);
            let statics = editor_statics(z);
            let cursor = cursor_of(statics, z);
            check(
              bool,
              src,
              true,
              switch (cursor.inspected) {
              | Some(InfoExp({ user_term: { term: Ap(_), _ }, _ })) => true
              /* Only the application spans this selection. Any other form
                 means the inspector missed the selected term. */
              | _ => false
              },
            );
          },
        );
        List.iter(["§1 + 2¦ * 3", "1 + §2 *¦ 3", "1¦23 + 4§"], ~f=src =>
          check_selection(src, None)
        );
      },
    ),
    test_case(
      "a hole shows a visible alias and just its definition",
      `Quick,
      () => {
        let hole = "type t = Int in let x : t = ¦? in x";
        let shown = at_caret(hole);
        let z = Test_Editing.parse_zipper(hole);
        let map = editor_statics(z).info_map;
        let info =
          Haz3lcore.Indicated.presented_ci(z, map) |> Option.value_exn;
        let site = binder(infos_in(map), "t", ~shadows=false);
        check(
          list(token),
          "linked name and definition",
          [
            {
              ...plain("t"),
              jumps_to: Some(site),
            },
            plain("Int"),
          ],
          inspect(info),
        );
        check(
          bool,
          shown,
          true,
          in_order(["of type", "t", "=", "Int"], shown),
        );
        let chain =
          at_caret("type u = Int in type t = u in let x : t = ¦? in x");
        check(
          bool,
          chain,
          true,
          in_order(["of type", "t", "=", "u"], chain),
        );
        check(
          bool,
          chain,
          false,
          String.is_substring(chain, ~substring="Int"),
        );
        let annotated = at_caret("let x : Int = ¦? in ?");
        check(
          bool,
          annotated,
          true,
          in_order(["of type", "Int"], annotated),
        );
        let recursive =
          at_caret("type T = + Z + S(T) in let x : T = ¦? in x");
        check(
          bool,
          recursive,
          false,
          String.is_substring(recursive, ~substring="Z"),
        );
      },
    ),
    test_case(
      "the defining name supplies only its own recursive binder",
      `Quick,
      () => {
        let shown =
          at_caret(
            "type List = + Nil + Cons(Int, List) in let x : ¦List = ? in x",
          );
        check(
          bool,
          shown,
          true,
          in_order(["List", "is equal to", "Nil", "Cons", "List"], shown),
        );
        check(
          bool,
          shown,
          false,
          String.is_substring(shown, ~substring="rec "),
        );
        let inside = at_caret("type List = + Nil + Cons(Int, ¦List) in Nil");
        check(
          bool,
          inside,
          true,
          in_order(["is equal to", "Nil", "Cons", "List"], inside),
        );
        check(
          bool,
          inside,
          false,
          String.is_substring(inside, ~substring="rec "),
        );
        let explicit =
          at_caret(
            "type Other = rec List -> (Int, List) in let x : ¦Other = ? in x",
          );
        check(
          bool,
          explicit,
          true,
          String.is_substring(explicit, ~substring="rec "),
        );
      },
    ),
    test_case(
      "only the broken part of an enclosing type is marked",
      `Quick,
      () => {
        let marked = src => {
          let z = Test_Editing.parse_zipper(src);
          let statics = editor_statics(z);
          let info =
            Haz3lcore.Indicated.presented_ci(z, statics.info_map)
            |> Option.value_exn;
          check(
            bool,
            "no new mark on the enclosing term",
            false,
            Info.is_error(info),
          );
          let view = inspector_node(z, statics.info_map);
          H.select(view, ~selector=".type-syntax-error .token")
          |> List.map(~f=node => String.strip(H.inner_text(node)));
        };
        check(
          list(string),
          "function",
          ["Int", "Int"],
          marked("let ¦f : Int -> (Int Int) = fun x -> x in f"),
        );
        check(
          list(string),
          "arrow",
          ["Int", "Int"],
          marked("let f : Int ¦-> (Int Int) = fun x -> x in f"),
        );
        check(
          list(string),
          "hole",
          [],
          marked("let ¦f : Int -> ? = fun x -> x in f"),
        );
      },
    ),
    test_case(
      "the editable implied hole takes precedence over missing delimiters",
      `Quick,
      () => {
        let input = "let x : Int =¦ \nlet y = 2 in y";
        let hole = bar_text(input);
        let ordinary = bar_text(~quiver=false, input);
        check(
          bool,
          hole,
          false,
          String.is_substring(hole, ~substring="Missing"),
        );
        check(
          bool,
          hole,
          true,
          String.is_substring(
            hole,
            ~substring="Fillable by any expression of type Int",
          ),
        );
        check(
          bool,
          ordinary,
          true,
          String.is_substring(ordinary, ~substring="Missing in"),
        );
      },
    ),
    syntax_error_case("l¦et x = 1", Some("Missing in")),
    syntax_error_case("1 + 2)¦", Some("Missing (")),
    syntax_error_case("case¦ x | 1 => 2", Some("Missing end")),
    syntax_error_case("if¦ true then 1", Some("Missing else")),
    syntax_error_case("fun¦ x", Some("Missing ->")),
    syntax_error_case("l¦et x", Some("Missing = and in")),
    syntax_error_case(
      ~read_only=true,
      "let x : Int =¦ \nlet y = 2 in y",
      Some("Missing in"),
    ),
    syntax_error_case("l¦et x = 1 in x", None),
    syntax_error_case("¦(1 + 2", Some("Missing )")),
    syntax_error_case("¦(", Some("Missing )")),
    test_case(
      "A module reference in a copied function points into its own copy",
      `Quick,
      () => {
        open Haz3lcore;
        let src = "let f = fun x -> (module M = {let a = x} in M.a) in (f,f)";
        let result =
          Test_Evaluator_Prelude.(evaluate(elaborate(parse_exp(src))));
        let settings = {
          ...CoreSettings.on,
          evaluation: {
            ...CoreSettings.Evaluation.init,
            show_ascriptions: true,
            show_fn_bodies: true,
          },
        };
        /* As in EvalResult, the tiles come from printing the result, but
           statics sees the result itself. */
        let view =
          Web.CodeSelectable.(
            Model.mk_from_exp(
              ~ctx=Builtins.ctx_init(Some(Int)),
              ~settings,
              ~root=Exp,
              result,
            )
            |> Update.calculate(
                 ~settings,
                 ~stitch=_ => result,
                 ~is_dynamic_term=true,
                 ~is_edited=true,
                 ~dynamics=Dynamics.Map.empty,
               )
          );
        let m = view.statics.info_map;
        let sources = ref(Id.Map.empty);
        Exp.each_tag(
          (tag: IdTagged.IdTag.t) =>
            switch (tag.ids) {
            | [id, place, ..._]
                when Id.is_implicit(id) && !Id.is_implicit(place) =>
              sources := Id.Map.set(sources^, ~key=id, ~data=place)
            | _ => ()
            },
          result,
        );
        let local = name => {
          let names =
            EditingPrelude.find_tiles(
              t => String.equal(Tile.token(t, 0), name),
              view.editor.syntax.segment,
            );
          switch (names) {
          | [first, first_use, second, second_use] =>
            let source = Id.Map.find_exn(sources^, first.id);
            check(
              testable(Id.pp, Id.equal),
              "both binders remember one source",
              source,
              Id.Map.find_exn(sources^, second.id),
            );
            check(
              bool,
              "the original place is not a second tile in the copy",
              false,
              Option.is_some(Statics.Map.lookup(source, m)),
            );
            let pair = (binding: Tile.t, use: Tile.t) => {
              let z =
                Option.value_exn(
                  Move.jump_to_tile(view.editor.state.zipper, use.id),
                );
              let ref_info = Option.value_exn(Indicated.ci_of(z, m));
              let ids = Statics.Map.var_highlight_ids(m, ref_info);
              let dest = goto_def(m, view.editor.syntax, z);
              let landed =
                Option.bind(dest, ~f=z => Indicated.ci_of(z, m))
                |> Option.map(~f=Info.id_of);
              check(
                option(testable(Id.pp, Id.equal)),
                "jump to the local " ++ name,
                Some(binding.id),
                landed,
              );
              check(
                list(testable(Id.pp, Id.equal)),
                "highlight just this pair",
                List.sort([binding.id, use.id], ~compare=Id.compare),
                List.sort(ids, ~compare=Id.compare),
              );
            };
            pair(second, second_use);
            pair(first, first_use);
          | _ => fail("expected two bindings and two uses of " ++ name)
          };
        };
        local("M");
        local("x");
      },
    ),
    test_case(
      "Copied module items and module patterns do not register their source site",
      `Quick,
      () => {
        let id_testable = testable(Id.pp, Id.equal);
        let statics = e =>
          fst(
            Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), e),
          );
        /* Two evaluated copies of one module: ModVal items in Module (add_item). */
        let evaluated =
          Test_Evaluator_Prelude.(
            evaluate(elaborate(parse_exp("let m = {let a = 1} in (m, m)")))
          );
        let m_eval = statics(evaluated);
        let mod_vals =
          switch (evaluated.term) {
          | Tuple([
              Unlabeled({ term: Module([m1]), _ }),
              Unlabeled({ term: Module([m2]), _ }),
            ]) => (
              m1,
              m2,
            )
          /* Input evaluates to a pair of single-item modules. */
          | _ => fail("expected a pair of modules")
          };
        let (m1, m2) = mod_vals;
        let place1 = Option.value_exn(IdTagged.place(m1));
        let place2 = Option.value_exn(IdTagged.place(m2));
        check(id_testable, "shared ModVal source", place1, place2);
        check(
          option(id_testable),
          "first ModVal resolves to itself",
          Some(Mod.rep_id(m1)),
          Statics.Map.lookup(Mod.rep_id(m1), m_eval)
          |> Option.map(~f=Info.id_of),
        );
        check(
          option(id_testable),
          "second ModVal resolves to itself",
          Some(Mod.rep_id(m2)),
          Statics.Map.lookup(Mod.rep_id(m2), m_eval)
          |> Option.map(~f=Info.id_of),
        );
        check(
          bool,
          "ModVal source site is absent",
          false,
          Option.is_some(Statics.Map.lookup(place1, m_eval)),
        );
        /* Misplaced ModVal copy (mod_to_info_map). */
        let loose =
          Exp.replace_all_ids(
            Exp.fresh(
              MultiHole([
                Mod(
                  Mod.fresh(
                    ModVal("a", Exp.fresh(Atom(Int(Bigint.one)))),
                  ),
                ),
              ]),
            ),
          );
        let m_loose = statics(loose);
        let loose_mod =
          switch (loose.term) {
          | MultiHole([Mod(item)]) => item
          /* Constructed MultiHole has one ModVal item; copying preserves it. */
          | _ => fail("expected copied loose ModVal")
          };
        let loose_place = Option.value_exn(IdTagged.place(loose_mod));
        check(
          option(id_testable),
          "loose ModVal resolves to itself",
          Some(Mod.rep_id(loose_mod)),
          Statics.Map.lookup(Mod.rep_id(loose_mod), m_loose)
          |> Option.map(~f=Info.id_of),
        );
        check(
          bool,
          "loose ModVal source site is absent",
          false,
          Option.is_some(Statics.Map.lookup(loose_place, m_loose)),
        );
        /* Copied signature module name (mpat_to_info_map). */
        let asc = AtOnce.exp("? : { module M : { let a : Int } }");
        let copy1 = Exp.replace_all_ids(asc);
        let copy2 = Exp.replace_all_ids(asc);
        let pair = IdTagged.FreshGrammar.Exp.tuple([copy1, copy2]);
        let m_sig = statics(pair);
        let mpat_var = (e: Exp.t) =>
          switch (e.term) {
          | Asc(_, t) =>
            switch (Typ.written_term(t)) {
            | Sig(Open([{ term: SigModule({ term: Asc(mp, _), _ }), _ }])) => mp
            | _ => fail("expected one annotated module item")
            }
          /* Input parses to an ascription whose signature has one annotated module item. */
          | _ => fail("expected signature module pattern")
          };
        let mp1 = mpat_var(copy1);
        let mp2 = mpat_var(copy2);
        let mp_place1 = Option.value_exn(IdTagged.place(mp1));
        let mp_place2 = Option.value_exn(IdTagged.place(mp2));
        check(id_testable, "shared MPat source", mp_place1, mp_place2);
        check(
          option(id_testable),
          "first MPat resolves to itself",
          Some(MPat.rep_id(mp1)),
          Statics.Map.lookup(MPat.rep_id(mp1), m_sig)
          |> Option.map(~f=Info.id_of),
        );
        check(
          option(id_testable),
          "second MPat resolves to itself",
          Some(MPat.rep_id(mp2)),
          Statics.Map.lookup(MPat.rep_id(mp2), m_sig)
          |> Option.map(~f=Info.id_of),
        );
        check(
          bool,
          "MPat source site is absent",
          false,
          Option.is_some(Statics.Map.lookup(mp_place1, m_sig)),
        );
      },
    ),
    theorem_name(~wrong=true, "3", "Invalid theorem name", 1),
    theorem_name(~wrong=true, "(a, b)", "Invalid theorem name", 4),
    theorem_name(~wrong=true, "Foo", "Invalid theorem name", 1),
    theorem_name(~wrong=true, "_", "Invalid theorem name", 1),
    theorem_name(~wrong=true, "t : Int", "Invalid theorem name", 3),
    theorem_name("?", "Theorem name hole", 1),
    /* A valid theorem survives evaluation in a function body. */
    theorem_name(~prefix="fun _ -> ", "t", "Theorem name", 1),
    test_case(
      "a module path distinguishes an unknown alias from a known signature",
      `Quick,
      () =>
      List.iter(
        [
          ("?", "may be a module"),
          ("{ type T = Int }", "is a module with signature"),
        ],
        ~f=((s, expected)) => {
          let shown =
            at_caret(
              "type S = " ++ s ++ " in let m : S = ? in let x : m¦.T = ? in x",
            );
          check(
            bool,
            shown,
            true,
            String.is_substring(shown, ~substring=expected),
          );
        },
      )
    ),
    test_case(
      "a call in a path shows the result signature",
      `Quick,
      () => {
        let program = "let make : poly a -> Int -> { type Item = a } = ? in let x : make@<Bool>(1).Item = true in x";
        let info =
          find(
            infos(program),
            ~f=
              fun
              | InfoTyp({ user_term, _ }) =>
                switch (Typ.written_term(user_term)) {
                | Path(Call(_)) => true
                | _ => false
                }
              | _ => false,
          );
        let shown = ref("");
        ignore(inspect(~text_out=shown, info));
        check(
          bool,
          shown^,
          true,
          in_order(
            [
              "make",
              "Bool",
              "1",
              "is a module with signature",
              "Item",
              "Bool",
            ],
            shown^,
          ),
        );
      },
    ),
    test_case(
      "type parameters at both the delimiters and the name", `Quick, () =>
      List.iter(
        ["let id@<a>(x:a) = x in id", "module M@<a>(x:a) = x in M"],
        ~f=code => {
          let is_param: Info.t => bool =
            fun
            | InfoTPat({ user_term: { term: Var(_), _ }, _ })
            | InfoPat({ user_term: { term: TypeParams(_), _ }, _ }) => true
            | _ => false;
          check(
            list(string),
            code,
            ["Type parameter", "Type parameter"],
            List.filter(infos(code), ~f=is_param)
            |> List.map(~f=Info.cls_label),
          );
        },
      )
    ),
    module_path_links,
    module_member_views,
    binding_spellings,
    expected_member_labels,
    path_signature_spellings,
    left_out_names,
    many_members,
    broken_signature_items,
    ...module_diagnostic_tests,
  ]
  @ [
    test_case(
      "a module says what it lacks, and one with members too many what helps",
      `Quick,
      () => {
        let shows = (program, ~is_at, substrings) => {
          let info = find(infos(program), ~f=is_at);
          List.iter(
            [false, true],
            ~f=sidebar => {
              let shown = ref("");
              ignore(inspect(~sidebar, ~text_out=shown, info));
              List.iter(substrings, ~f=substring =>
                check(
                  bool,
                  (sidebar ? "sidebar: " : "inspector: ") ++ shown^,
                  true,
                  String.is_substring(shown^, ~substring),
                )
              );
            },
          );
        };
        shows(
          "let g : Int = [{let x=1}] in g",
          ~is_at=
            fun
            | InfoExp({ user_term: { term: ListLit(_), _ }, _ }) => true
            | _ => false,
          ["inconsistent with expected type", "x", "Int"],
        );
        let at_module: Info.t => bool =
          fun
          | InfoExp({ user_term: { term: Module(_), _ }, _ }) => true
          | _ => false;
        shows(
          "let m : { let x : Int; let y : Int } = { let x = 1 } in m",
          ~is_at=at_module,
          ["signature: y"],
        );
        let both = "type T = + A(Int) in let m : { let x : Bool; let y : Int } = { let A(x) = A(1) } in m.x && true";
        shows(both, ~is_at=at_module, ["signature: y"]);
        shows(
          both,
          ~is_at=
            fun
            | InfoPat({
                user_term: { term: Var("x"), _ },
                marks: [_, ..._],
                _,
              }) =>
              true
            | _ => false,
          ["inconsistent with expected type", "Int", "Bool"],
        );
        shows(
          "module A = { type T = Int; let x = 1 } in let f = fun (m : { type T; let x : T }) -> 0 in f(A)",
          ~is_at=
            fun
            | InfoExp({ user_term: { term: Constructor("A", _), _ }, _ }) =>
              true
            | _ => false,
          ["f(A : { ... })", "module B : S = A", "call f(B)"],
        );
        shows(
          "let w = { let x = 1; let z = 2 } in let f = fun (m : { let x : Int }) -> m.x in f(w)",
          ~is_at=
            info =>
              Info.is_error(info)
              && (
                switch (info) {
                | InfoExp({ user_term: { term: Var("w"), _ }, _ }) => true
                | _ => false
                }
              ),
          [
            "inconsistent with expected type",
            "to leave out its other members, write the signature at the module",
          ],
        );
      },
    ),
    test_case(
      "an error hides the warning",
      `Quick,
      an_error_hides_the_warning,
    ),
    test_case("warnings switched off", `Quick, warnings_switched_off),
    test_case("types and kinds precede warnings", `Quick, () =>
      List.iter(
        [
          ("let x = 1 in 2", ": Int x is unused"),
          ("fun (y : Bool) -> 1", ": Bool y is unused"),
          ("case 1 | z => 2 end", ": Int z is unused"),
          ("let f : a -> a = fun x -> x in 2", ": a -> a f is unused"),
          ("module M = { let x = 1 } in 2", ": { let x : Int } M is unused"),
          (
            "module M : { let x : Int } = { let x = 1 } in 2",
            ": { let x : Int } M is unused",
          ),
          ("let (x, _) = (1, true) in 2", ": Int x is unused"),
          ("let (x) = 1 in 2", ": Int x is unused"),
          ("let x : [Int] = [] in 2", ": [Int] x is unused"),
        ],
        ~f=((code, expected)) => {
          let info = find(infos(code), ~f=Info.is_warning);
          let shown =
            statuses(~inject_global=_ => Ui_effect.Ignore, info)
            |> List.map(~f=text_content)
            |> String.concat;

          check(string, code, squeeze(expected), squeeze(shown));
          check(
            bool,
            "a_warning_hides_no_type",
            true,
            a_warning_hides_no_type(info),
          );
        },
      )
    ),
    test_case(
      "What stands for a wrong name in a signature says its error",
      `Quick,
      () => {
        let error = "Expected a variable name in a signature";
        let item = p => "type S = { let start : Int; let " ++ p ++ " } in 1";
        let says = (expected, p) => {
          let shown = at_caret(item(p));
          check(
            bool,
            p ++ " shows: " ++ shown,
            expected,
            String.is_substring(shown, ~substring=error),
          );
        };
        List.iter(
          ~f=says(true),
          [
            "(even,¦ odd) : Int",
            "¦(even, odd) : Int",
            "(even, odd)¦ : Int",
            "(even, odd) :¦ Int",
            "¦((even, odd)) : Int",
            "((even, odd))¦ : Int",
            "(even, odd)¦",
            "¦(3) : Int",
            "(f(x))¦ : Int",
            "((_)¦ : Int) : Bool",
            "((_) :¦ Int) : Bool",
            "((_) : Int)¦ : Bool",
            "((_) : Int) :¦ Bool",
            "^^fold(3)¦ : Int",
            "^^fold((even, odd))¦ : Int",
            "(^^fold(3))¦ : Int",
            "^^probe(3)¦ : Int",
            "^^probe((even, odd))¦ : Int",
          ],
        );
        /* A part, the type and a right name say what they are. */
        List.iter(
          ~f=says(false),
          [
            "(¦even, odd) : Int",
            "(even, ¦odd) : Int",
            "((even)¦, odd) : Int",
            "(even, odd) : ¦Int",
            "¦(x) : Int",
            "(x) :¦ Int",
          ],
        );
      },
    ),
    test_case(
      "a projection shows its type at its label, an entry's label its value's, and a constructor its error",
      `Quick,
      () =>
      List.iter(
        [
          ("let x : + U = U¦(3) in 1", "U takes no argument"),
          (
            "let x : + A = A in case x | A¦(n) => 1 end",
            "A takes no argument",
          ),
          ("let p = (a=1, b=(c=\"s\")) in p.a¦", ": Int"),
          ("let p = (a=1, b=(c=\"s\")) in p.b¦.c", ": (c=String)"),
          ("let p = (a=1, b=(c=\"s\")) in p.b.¦c", ": String"),
          (
            "let p = (a=1, b=2) in p.a¦ ++ \"s\"",
            ": Int inconsistent with expected type String",
          ),
          ("let p = (a=1, b=2) in p.z¦", "Label z not found"),
          ("module M = { let x = 1 } in M.x¦", ": Int"),
          (
            "module M = { type T = Int } in let y : M.T¦ = 1 in y",
            "is equal to Int",
          ),
          ("(b¦=3, c=\"x\")", "b : Int"),
          ("let (b¦=q, c=r) = (b=3, c=\"x\") in q", "b : Int"),
          ("let t : (b¦=Int, c=String) = ? in t", "b : Int"),
        ],
        ~f=((code, expected)) => {
          let shown = at_caret(code);
          check(
            bool,
            code ++ " shows: " ++ shown,
            true,
            String.is_substring(
              squeeze(shown),
              ~substring=squeeze(expected),
            ),
          );
        },
      )
    ),
    test_case(
      "a hole or a wrong item in a module or a signature says what goes there",
      `Quick,
      () => {
        let shows = (program, ~is_at: Info.t => bool, expected) => {
          let shown = ref("");
          ignore(inspect(~text_out=shown, find(infos(program), ~f=is_at)));
          /* How far the tokens of a type stand apart is not the matter here. */
          let close = String.filter(~f=c => !Char.is_whitespace(c));
          check(
            bool,
            program ++ ": " ++ shown^,
            true,
            String.is_substring(close(shown^), ~substring=close(expected)),
          );
        };
        shows(
          "{ let x = 1; ? }",
          ~is_at=
            fun
            | InfoMod({ user_term: { term: EmptyHole, _ }, _ }) => true
            | _ => false,
          "Fillable by any module item",
        );
        let at_sig = (is_it, info: Info.t) =>
          switch (info) {
          | InfoSig({ user_term, _ }) => is_it(user_term.term)
          | _ => false
          };
        shows(
          "let m : { type T(a) } = ? in m",
          ~is_at=
            at_sig(
              fun
              | SigType(_, None) => true
              | _ => false,
            ),
          "Hidden type T(a)",
        );
        shows(
          "let m : { type T(a, b) } = ? in m",
          ~is_at=
            at_sig(
              fun
              | SigType(_, None) => true
              | _ => false,
            ),
          "Hidden type T(a, b)",
        );
        shows(
          "let m : { let x : Int; ? } = ? in m",
          ~is_at=
            at_sig(
              fun
              | EmptyHole => true
              | _ => false,
            ),
          "Fillable by any signature item",
        );
        shows(
          "let m : { ty } = ? in m",
          ~is_at=
            at_sig(
              fun
              | Invalid("ty") => true
              | _ => false,
            ),
          "A signature item begins with let, type or module",
        );
        shows(
          "let m : { let x = Int } = ? in m",
          ~is_at=
            info =>
              List.exists(
                Info.marks_of(info),
                ~f=Mark.is_expectedsignaturename,
              ),
          "Expected a variable name in a signature",
        );
        /* Its type is called as in the signature, not `T'`. */
        let at_member = (name, info: Info.t) =>
          switch (info) {
          | InfoSig({ member: Some(Val(x, _)), _ }) =>
            String.equal(x, name)
          | _ => false
          };
        let in_sig = "let m : { type T = Int; let x : (T, T); module I : { let y : T } } = ? in m";
        shows(in_sig, ~is_at=at_member("x"), "(T, T)");
        shows(in_sig, ~is_at=at_member("I"), "{ let y:T }");
        /* As its line quantifies it. */
        shows(
          "let m : { type T = Int; let f : a -> T } = ? in m",
          ~is_at=at_member("f"),
          "a -> T",
        );
        shows(
          in_sig,
          ~is_at=
            fun
            | InfoMPat({ user_term: { term: Var("I"), _ }, _ }) => true
            | _ => false,
          "names a module",
        );
        let at_type = (name, info: Info.t) =>
          switch (info) {
          | InfoTyp({ user_term, _ }) =>
            Option.exists(Typ.var_of(user_term), ~f=x =>
              String.equal(TyVar.written(x), name)
            )
          | _ => false
          };
        shows(
          "module M = { type T = Int; type U = Bool; let x = 1 } in let y : M = M in y",
          ~is_at=at_type("M"),
          "is a module, not a type ; its types are M.T , M.U",
        );
        shows(
          "module M = { let x = 1 } in let y : M = M in y",
          ~is_at=at_type("M"),
          "is a module, not a type",
        );
        shows(
          "let m = 1 in type T = m in 1",
          ~is_at=at_type("m"),
          "not found",
        );
      },
    ),
    test_case(
      "a hint that is not a string literal says so",
      `Quick,
      () => {
        let marked =
          find(infos({|hint "a" ++ "b" test false end|}), ~f=Info.is_error);
        let shown =
          H.inner_text(
            view_of(~inject_global=_ => Ui_effect.Ignore, marked),
          );
        check(
          bool,
          shown,
          true,
          String.is_substring(shown, ~substring="Expected a string literal"),
        );
      },
    ),
    test_case("an empty hint still expects a String", `Quick, () =>
      List.iter(["hint ? test false end", "hint (?) test false end"], ~f=code =>
        ignore(
          find(
            infos(code),
            ~f=
              fun
              | InfoExp({ user_term: { term: EmptyHole, _ }, ana, _ }) =>
                switch (Typ.written_term(ana)) {
                | Atom(String) => true
                | _ => false
                }
              | _ => false,
          ),
        )
      )
    ),
    test_case("an unknown entry that takes no label shows as `?`", `Quick, () =>
      List.iter(unknown_entries, ~f=((code, term, shown)) =>
        check(string, code, shown, shown_on(code, term))
      )
    ),
    test_case("a `(?)` of the program's text stays as written", `Quick, () =>
      check(
        string,
        "the annotated pattern",
        "x:((?), Int)",
        find(infos("let x : ((?), Int) = ? in x"), ~f=info =>
          switch (info) {
          | InfoPat({ user_term: { term: Asc(_), _ }, _ }) => true
          | _ => false
          }
        )
        |> Haz3lcore.ErrorPrint.term_string_of,
      )
    ),
    test_case(
      "a selected fold counts its errors through surrounding comments",
      `Quick,
      () =>
      check_fold(
        ~zipper=
          code =>
            Test_Editing.perform(
              Test_TabDispatch.padding_zipper(code),
              [Select(All)],
            ),
        {|¦#(first)# ^^fold((1 + "s", 2 + "t")) #(last)#|},
        ["2 hidden errors"],
      )
    ),
    test_case("a fold that hides errors says how many", `Quick, () =>
      check_fold(
        {|let a = ¦^^fold((1 + "s", 2 + "t")) in a|},
        ["2 hidden errors"],
      )
    ),
    test_case(
      "a fold that hides one error says so in the singular", `Quick, () =>
      check_fold({|let a = ¦^^fold((1 + "s", 2)) in a|}, ["1 hidden error"])
    ),
    test_case(
      "a fold over a pattern says how many errors it hides", `Quick, () =>
      check_fold(
        {|let ¦^^fold((a, "s")) : (Int, Int) = (1, 2) in a|},
        ["1 hidden error"],
      )
    ),
    test_case("a fold over a type says how many errors it hides", `Quick, () =>
      check_fold(
        {|let a : ¦^^fold((Int, Nope)) = ? in a|},
        ["1 hidden error"],
      )
    ),
    test_case("a folded type shows its copied error only once", `Quick, () =>
      check_fold({|let a : ¦^^fold(Nope) = ? in a|}, ["Nope not found"])
    ),
    test_case(
      "parentheses do not add copies of a folded type error", `Quick, () =>
      check_fold({|let a : ¦^^fold((Nope)) = ? in a|}, ["Nope not found"])
    ),
    test_case(
      "the signature name error shown after a fold is not hidden", `Quick, () =>
      check_fold(
        ~zipper=code => Test_Editing.parse_zipper(code),
        {|type S = { let start : Int; let ^^fold(3)¦ : Int } in 1|},
        ["Expected a variable name in a signature"],
      )
    ),
    test_case("a hidden error and its copy are one", `Quick, () =>
      check_fold(
        {|let a : ¦^^fold(((Nope), Int)) = ? in a|},
        ["1 hidden error"],
      )
    ),
    test_case("two uses of the same unknown type are two errors", `Quick, () =>
      check_fold(
        {|let a : ¦^^fold((Nope, Nope)) = ? in a|},
        ["2 hidden errors"],
      )
    ),
    test_case(
      "a constructor error differs from the unknown type inside", `Quick, () =>
      check_fold(
        {|type T = A + ¦^^fold((Nope)) in 1|},
        ["Expected a constructor", "(+1 hidden error)"],
      )
    ),
    test_case("a fold's type error precedes one hidden error", `Quick, () =>
      check_fold(
        {|let a = (¦^^fold(1 + "s"))(3) in a|},
        [called_int, "(+1 hidden error)"],
      )
    ),
    test_case("a fold's type error precedes two hidden errors", `Quick, () =>
      check_fold(
        {|let a = (¦^^fold(1 + "s" + "t"))(3) in a|},
        [called_int, "(+2 hidden errors)"],
      )
    ),
    test_case(
      "a type error still takes priority over a projector error", `Quick, () =>
      check_fold(
        ~projector_error="boom",
        {|let a = (¦^^fold((1 + "s")))(3) in a|},
        [called_int, "(+1 hidden error)"],
      )
    ),
    test_case("a projector error precedes the hidden count", `Quick, () =>
      check_fold(
        ~projector_error="boom",
        {|let a = ¦^^fold((1 + "s", 2 + "t")) in a|},
        ["boom", "(+2 hidden errors)"],
      )
    ),
    test_case("a fold's type error stands alone with none hidden", `Quick, () =>
      check_fold({|let a = (¦^^fold(1 + 2))(3) in a|}, [called_int])
    ),
    test_case(
      "the outer fold counts an error inside another fold once", `Quick, () =>
      check_fold(
        {|let a = ¦^^fold((^^fold(1 + "s"), 2)) in a|},
        ["1 hidden error"],
      )
    ),
    test_case("a fold that hides no errors is ok", `Quick, () =>
      check(
        bool,
        "not marked as an error",
        false,
        is_error(bar_at({|let a = ¦^^fold((1 + 1, 2 + 2)) in a|})),
      )
    ),
    test_case(
      "a part of an ascribed type that does not fit shows both types",
      `Quick,
      () => {
        let marked =
          find(
            infos("let x : (Int, Int) = (? : (String, Int)) in x"),
            ~f=marked_type,
          );
        check(
          list(string),
          "the types shown",
          ["String", "Int"],
          inspect(marked)
          |> List.map(~f=t => t.text)
          |> List.filter(~f=t =>
               String.equal(t, "String") || String.equal(t, "Int")
             ),
        );
      },
    ),
    test_case(
      "an ascribed tuple type of the wrong size says so in words",
      `Quick,
      () => {
        let marked =
          find(
            infos("let x : (Int, Int) = (? : (Int, Int, Int)) in x"),
            ~f=marked_type,
          );
        let shown =
          H.inner_text(
            view_of(~inject_global=_ => Ui_effect.Ignore, marked),
          );
        check(
          bool,
          "shows the size mismatch in: " ++ shown,
          true,
          String.is_substring(
            shown,
            ~substring="Expecting a tuple of 2 elements but got 3 elements",
          ),
        );
      },
    ),
    test_case(
      "a tuple of the wrong size is counted with its repeated labels",
      `Quick,
      () => {
        let message = "Expecting a tuple of 3 elements but got 2 elements";
        let tuple =
          find(infos("let x : (Int, Int, Int) = (a=1, a=2) in x"), ~f=info =>
            String.equal(
              message,
              Haz3lcore.ErrorPrint.string_of_marks(
                info,
                Info.marks_of(info),
              ),
            )
          );
        let shown =
          H.inner_text(view_of(~inject_global=_ => Ui_effect.Ignore, tuple));
        check(
          bool,
          "shows the size mismatch in: " ++ shown,
          true,
          String.is_substring(shown, ~substring=message),
        );
      },
    ),
    test_case(
      "a type variable shadowed at the cursor shows its tag",
      `Quick,
      () => {
        let infos = infos("typfun T -> fun (x : T) -> typfun T -> x");
        /* At the use of `x`, a written `T` means the second variable, so
           the type of `x`, the first, is told apart by a tag. */
        let outer_t =
          find(infos, ~f=info =>
            switch (info) {
            | InfoExp({ user_term: { term: Var("x"), _ }, _ }) => true
            | _ => false /* filter predicate: only the target case; all else is false */
            }
          )
          |> inspect
          |> List.find_exn(~f=t => String.equal(t.text, "T"));
        check(
          bool,
          "jumps to the first T",
          true,
          Option.equal(
            Id.equal,
            outer_t.jumps_to,
            Some(binder(infos, "T", ~shadows=false)),
          ),
        );
        check(bool, "tagged", true, Option.is_some(outer_t.tag));
      },
    ),
    test_case(
      "a shadowed builtin type is written out",
      `Quick,
      () => {
        /* At `u : U`, a written `Option` means the user's alias, so U's
           `Option`, the builtin, is shown as what it is. */
        let shown =
          find(
            infos(
              "type U = [Option(Int)] in type Option = Bool in let u : U = [] in u",
            ),
            ~f=info =>
            switch (info) {
            | InfoTyp({ message: Some(TypOk(TypeAlias(name, _))), _ }) =>
              String.equal(TyVar.written(name), "U")
            | _ => false /* filter predicate: only the target case; all else is false */
            }
          )
          |> inspect
          |> List.map(~f=t => t.text);
        let has = List.mem(shown, ~equal=String.equal);
        check(bool, "no Option", false, has("Option"));
        check(bool, "its constructors", true, has("None") && has("Some"));
      },
    ),
    test_case(
      "a linked tag shows the binder's id after one `~`",
      `Quick,
      () => {
        let infos = infos("typfun T -> fun (x : T) -> typfun T -> x");
        let first_t = binder(infos, "T", ~shadows=false);
        check(
          option(string),
          "tag",
          Some(Id.str3(first_t)),
          find(infos, ~f=info =>
            switch (info) {
            | InfoExp({ user_term: { term: Var("x"), _ }, _ }) => true
            | _ => false /* filter predicate: only the target case; all else is false */
            }
          )
          |> inspect
          |> List.find_exn(~f=t => String.equal(t.text, "T"))
          |> (t => t.tag),
        );
      },
    ),
    test_case(
      "a constructor named like a type in scope is not a link to it",
      `Quick,
      () =>
      check(
        token,
        "constructor",
        plain("Foo"),
        find(infos(shadowed_foo), ~f=info =>
          switch (info) {
          | InfoTyp({ message: Some(TypOk(Variant("Foo", _))), _ }) => true
          | _ => false
          }
        )
        |> subject,
      )
    ),
    test_case(
      "a duplicate constructor named like a type in scope is not a link to it",
      `Quick,
      () =>
      check(
        token,
        "duplicate constructor",
        plain("Foo"),
        find(
          infos("type Foo = Int in type Foo = Foo(Int) + Foo in 1"), ~f=info =>
          List.exists(Info.marks_of(info), ~f=mark =>
            switch (mark) {
            | Mark.TypDuplicateConstructor(_) => true
            | _ => false
            }
          )
        )
        |> subject,
      )
    ),
    test_case(
      "a re-export links to the alias in scope before it",
      `Quick,
      () => {
        let infos = infos("type T = Int in type T = T in 1");
        check(
          token,
          "re-export",
          {
            text: "T",
            jumps_to: Some(binder(infos, "T", ~shadows=false)),
            tag: None,
          },
          find(infos, ~f=info =>
            switch (info) {
            | InfoTyp({ message: Some(TypOk(TypeAlias(_))), _ }) => true
            /* Only the alias use can witness the jump under test. */
            | _ => false
            }
          )
          |> subject,
        );
      },
    ),
    test_case(
      "a type variable links to the binding it refers to",
      `Quick,
      () => {
        let infos = infos(shadowed_foo);
        let second_binder = binder(infos, "Foo", ~shadows=true);
        check(
          token,
          "alias",
          {
            text: "Foo",
            jumps_to: Some(second_binder),
            tag: None,
          },
          find(infos, ~f=info =>
            switch (info) {
            | InfoTyp({ message: Some(TypOk(TypeAlias(_))), _ }) => true
            | _ => false
            }
          )
          |> subject,
        );
      },
    ),
    test_case(
      "abs( call suggests abs_int in cursor inspector",
      `Quick,
      () => {
        let check_abs_hint = code => {
          let info =
            find(infos(code), ~f=info =>
              switch (info) {
              | InfoExp({ user_term: { term: Var("abs"), _ }, _ }) => true
              /* Only the info of the `abs` variable is sought. */
              | _ => false
              }
            );
          switch (info) {
          | InfoExp(exp_info) =>
            let globals =
              Web.Globals.Model.init(~settings=Web.Settings.Model.init, ());
            let view = Web.CursorInspector.exp_view(~globals, exp_info);
            let rendered = H.inner_text(H.unsafe_convert_exn(view));
            check(
              bool,
              "mentions abs_int: " ++ rendered,
              true,
              String.is_substring(rendered, ~substring="abs_int"),
            );
          /* The hint under test is shown for an expression, so any other info
             is a failure. */
          | _ => fail("expected InfoExp")
          };
        };
        check_abs_hint("abs(0 - 3)");
        check_abs_hint("type F = Int -> Int in let f : F = abs in f");
      },
    ),
    test_case(
      "abs/poly/rec highlight as keywords only in Typ sort, not Exp/Pat",
      `Quick,
      () => {
        let render_delim = (token, sort) =>
          Web.Code.of_delim'((
            token,
            1,
            sort,
            true,
            false,
            true,
            false,
            Web.FontMetrics.init,
          ))
          |> H.unsafe_convert_exn;
        List.iter(
          ["abs", "poly", "rec"],
          ~f=tok => {
            let exp_node = render_delim(tok, Sort.Exp);
            let pat_node = render_delim(tok, Sort.Pat);
            let typ_node = render_delim(tok, Sort.Typ);
            check(
              bool,
              tok ++ " in Exp is not keyword",
              false,
              H.has_class(exp_node, ~cls="keyword"),
            );
            check(
              bool,
              tok ++ " in Exp is ref",
              true,
              H.has_class(exp_node, ~cls="ref"),
            );
            check(
              bool,
              tok ++ " in Pat is not keyword",
              false,
              H.has_class(pat_node, ~cls="keyword"),
            );
            check(
              bool,
              tok ++ " in Typ is keyword",
              true,
              H.has_class(typ_node, ~cls="keyword"),
            );
            check(
              bool,
              tok ++ " in Typ is not ref",
              false,
              H.has_class(typ_node, ~cls="ref"),
            );
          },
        );
        let typfun_exp = render_delim("typfun", Sort.Exp);
        check(
          bool,
          "typfun in Exp is keyword",
          true,
          H.has_class(typfun_exp, ~cls="keyword"),
        );
      },
    ),
    test_case(
      "cursor inspector displays kinds for parameterized types and kind errors",
      `Quick,
      () => {
        let globals =
          Web.Globals.Model.init(~settings=Web.Settings.Model.init, ());
        let render_typ = (info: Info.t): string =>
          switch (info) {
          | InfoTyp(info) =>
            Web.CursorInspector.typ_view(~globals, info)
            |> H.unsafe_convert_exn
            |> H.inner_text
          | InfoTPat({ cls, marks, message, ctx, _ }) =>
            Web.CursorInspector.tpat_view(
              ~globals,
              ~ctx,
              cls,
              ~marks,
              ~message,
            )
            |> H.unsafe_convert_exn
            |> H.inner_text
          /* The renderer handles only the two infos this test passes it. */
          | _ => fail("expected InfoTyp or InfoTPat")
          };
        /* Type-level function shows its kind */
        let abs_infos = infos("type F = abs a -> [a] in 1");
        let abs_typ =
          find(abs_infos, ~f=info =>
            switch (info) {
            | InfoTyp({ user_term, _ }) =>
              switch (Typ.written_term(user_term)) {
              | TypAbs(_) => true
              | _ => false
              }
            /* Only the info of the type function itself is sought. */
            | _ => false
            }
          );
        let abs_text = render_typ(abs_typ);
        check(
          bool,
          "abs shows type function kind: " ++ abs_text,
          true,
          String.is_substring(abs_text, ~substring="type function of kind")
          && String.is_substring(abs_text, ~substring="Type -> Type"),
        );
        /* Unapplied parameterized alias reports kind mismatch */
        let unapplied_infos = infos("let x : Option = 1 in x");
        let unapplied_opt =
          find(unapplied_infos, ~f=info =>
            switch (info) {
            | InfoTyp({ user_term, _ }) =>
              Option.exists(Typ.var_of(user_term), ~f=v =>
                String.equal(TyVar.written(v), "Option")
              )
            /* Only the info of the `Option` reference is sought. */
            | _ => false
            }
          );
        let unapplied_text = render_typ(unapplied_opt);
        check(
          bool,
          "unapplied Option shows kind mismatch: " ++ unapplied_text,
          true,
          String.is_substring(
            unapplied_text,
            ~substring="Expected a type, found a type function of kind",
          )
          && String.is_substring(unapplied_text, ~substring="Type -> Type"),
        );
        /* Wrong arity reports expected vs actual arguments */
        let arity_infos = infos("let x : Either(Int) = 1 in x");
        let arity_ap =
          find(arity_infos, ~f=info =>
            switch (info) {
            | InfoTyp({ user_term, _ }) =>
              switch (Typ.written_term(user_term)) {
              | TypParamAp(_) => true
              | _ => false
              }
            /* Only the info of the type application is sought. */
            | _ => false
            }
          );
        let arity_text = render_typ(arity_ap);
        check(
          bool,
          "Either(Int) shows arity mismatch: " ++ arity_text,
          true,
          in_order(["expects", "2", "got", "1"], arity_text),
        );
        /* Parameterized alias head distinguishes Type alias vs Type parameter */
        let param_infos =
          infos(
            "type Pair(a, b) = (a, b) in let x : Pair(Int, Bool) = (1, true) in x",
          );
        let param_a =
          find(param_infos, ~f=info =>
            switch (info) {
            | InfoTPat({ user_term: { term: Var(v), _ }, _ }) =>
              String.equal(TyVar.written(v), "a")
            /* Only the info of the binder `a` is sought. */
            | _ => false
            }
          );
        check(
          string,
          "parameter a cls_label",
          "Type parameter",
          Info.cls_label(param_a),
        );
        let alias_pair =
          find(param_infos, ~f=info =>
            switch (info) {
            | InfoTPat({ user_term: { term: Var(v), _ }, _ }) =>
              String.equal(TyVar.written(v), "Pair")
            /* Only the info of the binder `Pair` is sought. */
            | _ => false
            }
          );
        check(
          string,
          "alias Pair cls_label",
          "Type alias",
          Info.cls_label(alias_pair),
        );
        let pair_text = render_typ(alias_pair);
        check(
          bool,
          "Pair alias shows (Type, Type) -> Type kind: " ++ pair_text,
          true,
          String.is_substring(pair_text, ~substring="has kind")
          && String.is_substring(pair_text, ~substring="(Type, Type) -> Type"),
        );
        let param_a_text = render_typ(param_a);
        check(
          bool,
          "param a shows type parameter kind Type: " ++ param_a_text,
          true,
          String.is_substring(param_a_text, ~substring="is a type parameter")
          && String.is_substring(param_a_text, ~substring="has kind")
          && String.is_substring(param_a_text, ~substring="Type"),
        );
        /* Applying a non-function type reports TypParamApplyNonArrowKind */
        let non_arrow_infos = infos("let x : Int(Bool) = 1 in x");
        let non_arrow_ap =
          find(non_arrow_infos, ~f=info =>
            switch (info) {
            | InfoTyp({ user_term, _ }) =>
              switch (Typ.written_term(user_term)) {
              | TypParamAp(_) => true
              | _ => false
              }
            /* Only the info of the type application is sought. */
            | _ => false
            }
          );
        let non_arrow_text = render_typ(non_arrow_ap);
        check(
          bool,
          "Int(Bool) explains only type functions take arguments: "
          ++ non_arrow_text,
          true,
          String.is_substring(
            non_arrow_text,
            ~substring="Only type functions take type arguments",
          )
          && !String.is_substring(non_arrow_text, ~substring="e@<T>"),
        );
        /* Value-level TypAp arity mismatch reports TypFunApplyArityMismatch */
        let typap_arity_infos =
          infos(
            "let f : poly a, b -> a -> b -> a = typfun a, b -> fun x -> fun _ -> x in f@<Int>",
          );
        let typap_arity =
          find(typap_arity_infos, ~f=info =>
            switch (info) {
            | InfoExp({ user_term: { term: TypAp(_), _ }, _ }) => true
            /* Only the info of the `@<…>` application is sought. */
            | _ => false
            }
          );
        let typap_arity_text =
          switch (typap_arity) {
          | InfoExp(ie) =>
            Web.CursorInspector.exp_view(~globals, ie)
            |> H.unsafe_convert_exn
            |> H.inner_text
          /* `f@<Int>` is an expression, so any other info is a failure. */
          | _ => fail("expected InfoExp")
          };
        check(
          bool,
          "f@<Int> shows the arity mismatch: " ++ typap_arity_text,
          true,
          in_order(
            ["The polymorphic value takes", "2", "got", "1"],
            typap_arity_text,
          ),
        );
        /* Module parameterized type M.L(Int): M links to module binding */
        let mod_infos =
          infos(
            "module M = { type L(a) = + Nil + Cons(a, L(a)) } in let x : M.L(Int) = Nil in x",
          );
        let m_binding =
          find(mod_infos, ~f=info =>
            switch (info) {
            | InfoPat({ user_term: { term: Var("M"), _ }, _ }) => true
            /* Only the info of the pattern binding `M` is sought. */
            | _ => false
            }
          )
          |> Info.id_of;
        let m_typ_use =
          find(mod_infos, ~f=info =>
            switch (info) {
            | InfoTyp({ user_term, _ }) =>
              Option.exists(Typ.var_of(user_term), ~f=v =>
                String.equal(TyVar.written(v), "M")
              )
            /* Only the info of the type reference `M` is sought. */
            | _ => false
            }
          );
        check(
          option(testable(Id.pp, Id.equal)),
          "M in M.L(Int) jumps to module M",
          Some(m_binding),
          Info.get_binding_site(m_typ_use),
        );
        let ml_proj =
          find(mod_infos, ~f=info =>
            switch (info) {
            | InfoTyp({ user_term, _ }) =>
              switch (Typ.written_term(user_term)) {
              | Path(Select(_, TypeStep, _)) => true
              | _ => false
              }
            /* Only the info of the projection `M.L` is sought. */
            | _ => false
            }
          );
        let ml_proj_text = render_typ(ml_proj);
        check(
          bool,
          "M.L shows kind Type -> Type: " ++ ml_proj_text,
          true,
          String.is_substring(ml_proj_text, ~substring="has kind")
          && String.is_substring(ml_proj_text, ~substring="Type -> Type"),
        );
      },
    ),
    test_case(
      "jump-to-definition on M and L in M.L(Int) via Move and ContextMenu",
      `Quick,
      () => {
        open Haz3lcore;
        let src = "module M = { type L(a) = + Nil + Cons(a, L(a)) } in let x : M.L(Int) = Nil in x";
        let z0 =
          switch (PersistentZipper.parse_text(~source="test", ~root=Exp, src)) {
          | Some(z) => z
          | None => fail("failed to parse M.L(Int) program")
          };
        let syntax = CachedSyntax.init(z0);
        let exp = MakeTerm.go(syntax.segment).term;
        let (info_map, elab) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        let all_infos = infos_in(info_map);
        let l_binding_id =
          find(all_infos, ~f=info =>
            switch (info) {
            | InfoTPat({ user_term: { term: Var(v), _ }, _ }) =>
              String.equal(TyVar.written(v), "L")
            /* Only the info of the binder `L` is sought. */
            | _ => false
            }
          )
          |> Info.id_of;
        let l_use_id =
          find(all_infos, ~f=info =>
            switch (info) {
            | InfoLabel({ user_term: { term: Label("L"), _ }, _ }) => true
            /* Only the info of the projected label `L` is sought. */
            | _ => false
            }
          )
          |> Info.id_of;
        let projection_id =
          find(all_infos, ~f=info =>
            switch (info) {
            | InfoTyp({ user_term, _ }) =>
              switch (Typ.written_term(user_term)) {
              | Path(Select(_, TypeStep, _)) => true
              | _ => false
              }
            /* Only the info of the projection M.L is sought. */
            | _ => false
            }
          )
          |> Info.id_of;
        let m_binding_id =
          find(all_infos, ~f=info =>
            switch (info) {
            | InfoPat({ user_term: { term: Var("M"), _ }, _ }) => true
            /* Only the info of the pattern binding `M` is sought. */
            | _ => false
            }
          )
          |> Info.id_of;
        let m_use_id =
          find(all_infos, ~f=info =>
            switch (info) {
            | InfoTyp({ user_term, _ }) =>
              Option.exists(Typ.var_of(user_term), ~f=v =>
                String.equal(TyVar.written(v), "M")
              )
            /* Only the info of the type reference `M` is sought. */
            | _ => false
            }
          )
          |> Info.id_of;
        let goto_def = goto_def(info_map, syntax);
        /* Jump from L in M.L(Int) to type L(a) = ... */
        let z_on_l =
          switch (Move.jump_to_tile(z0, l_use_id)) {
          | Some(z) => z
          | None => fail("could not move caret to L in M.L(Int)")
          };
        check(
          list(testable(Id.pp, Id.equal)),
          "At L, its binding and its uses are highlighted, not the projection",
          List.sort([l_binding_id, l_use_id], ~compare=Id.compare),
          Indicated.ci_of(z_on_l, info_map)
          |> Option.value_map(
               ~default=[],
               ~f=Statics.Map.var_highlight_ids(info_map),
             )
          |> List.filter(~f=id =>
               List.mem(
                 [l_binding_id, l_use_id, projection_id],
                 id,
                 ~equal=Id.equal,
               )
             )
          |> List.sort(~compare=Id.compare),
        );
        let l_menu_text =
          Web.ContextMenu.view(
            ~inject=_ => Ui_effect.Ignore,
            ~inject_menu=_ => Ui_effect.Ignore,
            ~syntax,
            ~info_map,
            ~elaborated=elab,
            ~font_metrics=Web.FontMetrics.init,
            ~model=Web.ContextMenu.Model.opened,
            z_on_l,
          )
          |> H.unsafe_convert_exn
          |> H.inner_text;
        check(
          bool,
          "ContextMenu on L offers Goto definition: " ++ l_menu_text,
          true,
          String.is_substring(l_menu_text, ~substring="Goto definition"),
        );
        let z_after_l =
          switch (goto_def(z_on_l)) {
          | Some(z) => z
          | None => fail("Goto definition on L in M.L(Int) returned None")
          };
        let landed_l_id =
          Indicated.ci_of(z_after_l, info_map) |> Option.map(~f=Info.id_of);
        check(
          option(testable(Id.pp, Id.equal)),
          "Goto definition on L lands on type L(a) binding",
          Some(l_binding_id),
          landed_l_id,
        );
        /* Jump from M in M.L(Int) to module M = ... */
        let z_on_m =
          switch (Move.jump_to_tile(z0, m_use_id)) {
          | Some(z) => z
          | None => fail("could not move caret to M in M.L(Int)")
          };
        let z_after_m =
          switch (goto_def(z_on_m)) {
          | Some(z) => z
          | None => fail("Goto definition on M in M.L(Int) returned None")
          };
        let landed_m_id =
          Indicated.ci_of(z_after_m, info_map) |> Option.map(~f=Info.id_of);
        check(
          option(testable(Id.pp, Id.equal)),
          "Goto definition on M lands on module M binding",
          Some(m_binding_id),
          landed_m_id,
        );
      },
    ),
    test_case(
      "a label's message",
      `Quick,
      () => {
        let is_term = (term: Label.term, label: Info.label) =>
          Label.equal(
            {
              ...label.user_term,
              term,
            },
            label.user_term,
          );
        List.iter(
          [
            ("(x=1)", named("x"), "Label x"),
            (
              "(a=1, b=2).b",
              l =>
                named("b", l) && !List.is_empty(Lazy.force(l.dot_labels)),
              "Label b of a tuple with labels: a, b",
            ),
            (
              "(a=1, b=2).c",
              named("c"),
              "Label c not found; the tuple's labels are a, b",
            ),
            (
              "(1, 2).a",
              named("a"),
              "Label a not found; the tuple has no labels",
            ),
            (
              "().a",
              named("a"),
              "Label a not found; the tuple has no labels",
            ),
            (
              "[(1, 2)].a",
              named("a"),
              "Label a not found; the tuple has no labels",
            ),
            (
              "module M = { let y = 1 } in M.x",
              named("x"),
              "Module has no member x; its members are y",
            ),
            ("module M = { } in M.x", named("x"), "Module has no member x"),
            (
              "module M = { module N = { let y = 1 } } in M.N.x",
              named("x"),
              "Module has no member x; its members are y",
            ),
            (
              "let x : (a=Int, b=Int) = (a=1, c=2) in x",
              named("c"),
              "Invalid label: c is not part of the expected labels: a, b",
            ),
            (
              "let x : (Int, Int) = (a=1, 2) in x",
              named("a"),
              "Invalid label: a. No labels were expected.",
            ),
            ("(?=1)", is_term(EmptyHole), "Fillable by any label"),
            (
              "(_=1)",
              is_term(ExplicitNonlabel),
              "Explicitly unlabeled entry",
            ),
          ],
          ~f=((code, f, expected)) =>
          check(string, code, expected, label_message(code, ~f))
        );
      },
    ),
    test_case(
      "each entry with a repeated label says so, the first too",
      `Quick,
      () => {
        let views = label_info_views("(x=1, x=2)", ~f=named("x"));
        check(
          list(string),
          "messages",
          ["Duplicate label: x", "Duplicate label: x"],
          List.map(views, ~f=view => String.strip(text_content(view))),
        );
        check(
          list(list(string)),
          "the names in them",
          [["x"], ["x"]],
          List.map(views, ~f=inline_names_with_class(~cls="Label")),
        );
      },
    ),
    test_case(
      "labels and module members in inspector messages wear their sort class",
      `Quick,
      () => {
        let exp_view_for = (code: string, ~f: Info.t => bool): H.t =>
          view_of(
            ~inject_global=_ => Ui_effect.Ignore,
            find(infos(code), ~f),
          );
        /* InfoLabel messages: errors and ok messages alike */
        List.iter(
          [
            ("(c=1)", named("c"), "Label", ["c"]),
            (
              "(a=1, b=2).a",
              l =>
                named("a", l) && !List.is_empty(Lazy.force(l.dot_labels)),
              "Label",
              ["a", "a", "b"],
            ),
            ("(a=1, b=2).c", named("c"), "Label", ["c", "a", "b"]),
            ("(1, 2).a", named("a"), "Label", ["a"]),
            (
              "let x : (a=Int, b=Int) = (a=1, c=2) in x",
              named("c"),
              "Label",
              ["c", "a", "b"],
            ),
            (
              "let x : (Int, Int) = (a=1, 2) in x",
              named("a"),
              "Label",
              ["a"],
            ),
            (
              "module M = { let y = 1 } in M.x",
              named("x"),
              "Mod",
              ["x", "y"],
            ),
          ],
          ~f=((code, f, cls, expected)) =>
          check(
            list(string),
            code,
            expected,
            inline_names_with_class(label_info_view_of(code, ~f), ~cls),
          )
        );
        /* Shape mismatch: size + missing label */
        let size_missing =
          exp_view_for(
            "let x : (a=Int, b=Int) = (a=1, 2, 3) in x",
            ~f=
              fun
              | InfoExp({ user_term: { term: Tuple(_), _ }, _ }) => true
              | _ => false,
          );
        check(
          string,
          "size + missing label text",
          "Expecting a tuple of 2 elements but got 3 elements; missing label b",
          String.strip(text_content(size_missing)),
        );
        check(
          list(string),
          "size + missing label classes",
          ["b"],
          inline_names_with_class(size_missing, ~cls="Label"),
        );
        /* Shape mismatch: missing label + expecting labels */
        let missing_expected =
          exp_view_for(
            "let x : (a=Int, b=Int) = (a=1, _=2) in x",
            ~f=
              fun
              | InfoExp({ user_term: { term: Tuple(_), _ }, _ }) => true
              | _ => false,
          );
        check(
          string,
          "missing + expected labels text",
          "Missing label b; expecting labels a, b",
          String.strip(text_content(missing_expected)),
        );
        check(
          list(string),
          "missing + expected labels classes",
          ["b", "a", "b"],
          inline_names_with_class(missing_expected, ~cls="Label"),
        );
        /* Hidden label message */
        let hidden =
          exp_view_for(
            "let x : ((?), (?)) = ? in let z : (a=Int, b=Int) = x in z",
            ~f=
              fun
              | InfoExp({ user_term: { term: Var("x"), _ }, _ }) => true
              | _ => false,
          );
        check(
          bool,
          "hidden label text: " ++ text_content(hidden),
          true,
          String.is_substring(
            text_content(hidden),
            ~substring="; missing labels a, b",
          ),
        );
        check(
          list(string),
          "hidden label classes",
          ["a", "b"],
          inline_names_with_class(hidden, ~cls="Label"),
        );
        /* Automatically added labels & inferred label in ok messages */
        let added =
          exp_view_for(
            "let x : (a=Int, b=Int) = (1, 2) in x",
            ~f=
              fun
              | InfoExp({ user_term: { term: Tuple(_), _ }, _ }) => true
              | _ => false,
          );
        check(
          bool,
          "added labels text: " ++ text_content(added),
          true,
          String.is_substring(
            text_content(added),
            ~substring=
              "equals expected type by automatically adding labels a, b",
          ),
        );
        check(
          list(string),
          "added labels classes",
          ["a", "b"],
          inline_names_with_class(added, ~cls="Label"),
        );
        let inferred =
          exp_view_for(
            "let x : (a=Int, b=Int) = (1, 2) in x",
            ~f=
              fun
              | InfoExp(
                  { user_term: { term: Atom(Int(_)), _ }, _ } as info,
                ) =>
                Option.equal(String.equal, info.inferred_label, Some("a"))
              | _ => false,
          );
        check(
          bool,
          "inferred label text: " ++ text_content(inferred),
          true,
          String.is_substring(
            text_content(inferred),
            ~substring="equals expected type for label a",
          ),
        );
        check(
          list(string),
          "inferred label classes",
          ["a"],
          inline_names_with_class(inferred, ~cls="Label"),
        );
      },
    ),
    /* #2177: a fold is how the editor shows a written type, not part of the
       type, so the inspector shows what it hides. */
    test_case(
      "an expected type written under a fold shows as the type it hides",
      `Quick,
      () =>
      List.iter(
        [
          ("(3 : ^^fold(String))", ["Int", "String"]),
          ("(3 : [^^fold(String)])", ["Int", "[", "String", "]"]),
          (
            "let f : Int -> ^^fold(String) = fun x -> x in f",
            ["Int", "String"],
          ),
          /* ...and when the fold is in a type alias's definition */
          ("type T = [^^fold(String)] in ([3] : T)", ["Int", "String"]),
          /* ...and in the position of the type found, which comes first.
             Kept as a behavior guard there, though another path already strips folds. */
          (
            "let f : ^^fold(Bool) = true in (f : String)",
            ["Bool", "String"],
          ),
        ],
        ~f=((code, expected)) =>
        check(
          list(string),
          code,
          expected,
          find(infos(code), ~f=info =>
            switch (info) {
            | InfoExp(_) when Info.is_error(info) => true
            | _ => false /* filter predicate: only the target case; all else is false */
            }
          )
          |> inspect
          |> List.map(~f=t => t.text),
        )
      )
    ),
    test_case(
      "'a is called b' links to the typfun's b, whatever else is called b",
      `Quick,
      () => {
        /* The first binder of the outermost typfun, which is `b` in each. */
        let typfun_binder = infos =>
          List.filter_map(infos, ~f=(info: Info.t) =>
            switch (info) {
            | InfoExp({ user_term: { term: TypFun(tp, _, _), _ }, _ }) =>
              Some((List.length(Info.ancestors_of(info)), tp))
            /* only the typfuns, of all the forms */
            | _ => None
            }
          )
          |> List.min_elt(~compare=((m, _), (n, _)) => Int.compare(m, n))
          |> Option.bind(~f=((_, tp)) => List.hd(TPat.binders_of(tp)))
          |> Option.map(~f=TPat.rep_id);
        List.iter(
          [
            "let f : poly a -> a -> a = typfun b -> fun (x : a) -> x in 1",
            "type b = Int in let f : poly a -> a -> a = typfun b -> fun (x : a) -> x in 1",
            "let f : poly a -> a -> a = typfun b -> fun x -> (type b = Int in (x : a)) in 1",
            "let f : poly a -> a -> a = typfun b -> fun x -> (let g = typfun b -> (x : a) in x) in 1",
            "let f : poly a, b -> a -> b -> a = typfun b, c -> fun (x : a) -> fun y -> x in 1",
          ],
          ~f=code => {
            let infos = infos(code);
            let error =
              find(infos, ~f=info =>
                List.exists(Info.marks_of(info), ~f=m =>
                  switch (m) {
                  | TypVariableCalled(_) => true
                  /* only this message is asked for */
                  | _ => false
                  }
                )
              );
            check(
              list(option(testable(Id.pp, Id.equal))),
              code,
              [typfun_binder(infos)],
              inspect(error)
              |> List.filter(~f=t => String.equal(t.text, "b"))
              |> List.map(~f=t => t.jumps_to),
            );
          },
        );
      },
    ),
    test_case(
      "a pattern mentions an expected type only where it is another than what is written",
      `Quick,
      () =>
      List.iter(
        [
          (
            "module M : { let passing :¦ Int } = { let passing = 1 } in M",
            "Int",
          ),
          ("let x :¦ Int = 5 in x", "Int"),
          ("fun v -> case v | (x :¦ Int) => x end", "Int"),
          (
            "let p : (Int, ?) = ? in case p | (q :¦ (Int, Int)) => 1 end",
            "( Int , Int ) consistent with expected type ( Int , ? )",
          ),
          (
            "case true | (x :¦ Int) => x end",
            "Int inconsistent with expected type Bool",
          ),
          ("let ((x :¦ Int) : ?) = 5 in x", "Int"),
          ("let ((x :¦ Int) : (?)) = 5 in x", "Int"),
          (
            "case (a=1, b=2) | (1,¦ 2) => 1 end",
            "( a = Int , b = Int ) equals expected type by automatically adding labels a , b",
          ),
          (
            "case (a=1, b=2) | (b=2,¦ a=1) => 1 end",
            "( a = Int , b = Int ) equals expected type after reordering by labels",
          ),
          (
            "let x : (a=Int, b=Bool) = (b=1,¦ a=2) in x",
            "( a = Int , b = Int ) inconsistent with expected type ( a = Int , b = Bool ) after reordering by labels",
          ),
          /* At the function the label has yet to be added, also inside
             an implicit type function. */
          (
            "let g : (l=Int -> ?) = fun¦ x -> x in g",
            "Int -> Int consistent with expected type Int -> ? lifted to ( l = Int -> Int ) by automatically adding label l",
          ),
          (
            "let g : (l=a -> ?) = fun¦ x -> x in g",
            "a -> a consistent with expected type a -> ? lifted to ( l = a -> a ) by automatically adding label l",
          ),
          (
            "let v : (poly p -> (x=Int)) = 1¦ in v",
            "Int equals expected type lifted to ( x = Int ) by automatically adding label x",
          ),
          /* An expression says it. */
          ("let x : Int = 5¦ in x", "Int equals expected type"),
        ],
        ~f=check_reading,
      )
    ),
    test_case(
      "a type variable from outside links to where its name is written",
      `Quick,
      () => {
        /* Where the program writes a type name, in the order of the text. */
        let places = (e: Exp.t, ~order: list(Id.t), name: string) => {
          let found = ref([]);
          let note = (id, x) =>
            if (String.equal(TyVar.written(x), name)) {
              found := [id, ...found^];
            };
          let _ =
            Exp.map_term(
              ~f_typ=
                (continue, t) => {
                  switch (Typ.written_term(t)) {
                  | Var(x) => note(Typ.rep_id(t), x)
                  /* No other form is a name. */
                  | _ => ()
                  };
                  continue(t);
                },
              ~f_tpat=
                (continue, tp) => {
                  switch (tp.term) {
                  | Var(x) => note(TPat.rep_id(tp), x)
                  /* No other form is a name. */
                  | _ => ()
                  };
                  continue(tp);
                },
              ~f_pat=
                (continue, p) => {
                  switch (p.term) {
                  | Var(x) => note(Pat.rep_id(p), TyVar.of_written(x))
                  /* No other form is a name. */
                  | _ => ()
                  };
                  continue(p);
                },
              ~f_mpat=
                (continue, mp) => {
                  switch (mp.term) {
                  | Var(x) => note(MPat.rep_id(mp), TyVar.of_written(x))
                  /* No other form is a name. */
                  | _ => ()
                  };
                  continue(mp);
                },
              e,
            );
          List.filter(order, ~f=List.mem(found^, ~equal=Id.equal));
        };
        /* The type variables `a` and `b`, and a module `M`, that the inspector shows at the caret:
           the name with its primes, or with `~` for a tag, and which of the
           places where the program writes the name a click goes to. */
        let shown = (code: string): list((string, option(int))) => {
          let z = Test_Editing.parse_zipper(code);
          let e = Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
          let order = Haz3lcore.(Segment.ids(Zipper.unselect_and_zip(z)));
          Haz3lcore.Indicated.presented_ci(z, statics(e))
          |> Option.value_exn(~message="nothing at the caret: " ++ code)
          |> inspect
          |> List.filter(~f=({ text, _ }) =>
               List.mem(["a", "b", "M"], text, ~equal=String.equal)
             )
          |> List.map(~f=({ text, jumps_to, tag }) =>
               (
                 text
                 ++ (
                   switch (tag) {
                   | None => ""
                   | Some(tag) when String.for_all(tag, ~f=Char.equal('\'')) => tag
                   | Some(_) => "~"
                   }
                 ),
                 Option.map(jumps_to, ~f=id =>
                   List.findi(places(e, ~order, text), ~f=(_, place) =>
                     Id.equal(id, place)
                   )
                   |> Option.value_map(~default=-1, ~f=fst)
                 ),
               )
             );
        };
        List.iter(
          [
            (
              "two that a type hides: an annotation's, and a written poly's",
              "let f : a -> Int = fun x -> let g : poly a -> (a, a -> Int) -> Int = fun (y, h) -> type a = Bool in h(x¦) in 1 in f",
              [("a~", Some(0)), ("a~", Some(1))],
            ),
            (
              "one of a definition without an annotation",
              "let f = fun (x : a) -> type a = Bool in let n : Int = x¦ in n in f",
              [("a~", Some(0))],
            ),
            (
              "one whose name still means it",
              "let f : a -> a = fun x -> x¦ in f",
              [("a", Some(0))],
            ),
            (
              "beside one that the type binds",
              "let f : a -> Int = fun x -> let g(y : b) = (x, y) in type a = Bool in type b = Int in let h = g¦ in 1 in f",
              [("b'", None), ("a~", Some(0)), ("b'", None)],
            ),
            (
              "one that the type binds by a written poly",
              "let id : poly a -> a -> a = typfun a -> fun x -> x in id¦",
              [("a", None), ("a", None), ("a", None)],
            ),
            (
              "one of a written typfun, which is where it is bound",
              "let id : poly a -> a -> a = typfun a -> fun x -> x¦ in id",
              [("a", Some(3))],
            ),
            (
              "one that a hole of a typfun binds",
              "let f : poly a -> a -> a = typfun ? -> fun x -> (x¦ : a) in 1",
              [("a", Some(0))],
            ),
            (
              "one that a hole of a typfun binds, hidden",
              "let f : poly a -> a -> a = typfun ? -> fun x -> let y : a = x in type a = Bool in y¦ in 1",
              [("a~", Some(0))],
            ),
            (
              "one whose binder has parentheses",
              "let f : poly (a), (b) -> (a, b) -> Int = fun (x, y) -> y¦ in f",
              [("b", Some(0))],
            ),
            (
              "one whose binder has parentheses, hidden",
              "let f : poly ((a), b) -> (a, b) -> Int = fun (x, y) -> type a = Bool in x¦ in f",
              [("a~", Some(0))],
            ),
            (
              "one of a line of a signature",
              "module M : { let f : a -> Int } = { let f = fun x -> type a = Bool in x¦ } in M",
              [("a~", Some(0))],
            ),
            (
              "a module with a signature",
              "module M : { type T = +A } = { type T = +A } in let x : M.T = ? in x¦",
              [("M", Some(0))],
            ),
          ],
          ~f=((msg, code, expected)) =>
          check(
            list(pair(string, option(int))),
            msg,
            expected,
            shown(code),
          )
        );
      },
    ),
    test_case(
      "the binder of an inserted typfun hides no info of the program",
      `Quick,
      () =>
      List.iter(
        [
          "((fun x -> x) : (poly a -> a -> a))",
          "((fun x -> x) : (poly a, b -> a -> a))",
          "let f : a -> a = fun x -> x in f",
        ],
        ~f=code =>
        check(
          bool,
          code,
          true,
          Id.Map.for_alli(statics(parse_exp(code)), ~f=(~key, ~data) =>
            Id.is_implicit(key) || !Id.is_implicit(Info.id_of(data))
          ),
        )
      )
    ),
    test_case("a binder is a type parameter whatever it shadows", `Quick, () =>
      List.iter(
        [
          "type a = Int in typfun a -> ?",
          "type a = Int in typfun a, b -> ?",
          "type a = Int in let f : poly a -> a = ? in f",
          "type a = Int in type T(a) = a in ?",
        ],
        ~f=src => {
          let messages =
            List.filter_map(infos(src), ~f=info =>
              switch (info) {
              /* Not the binder of the implicit typfun around `?`, which the
                 program does not show. */
              | InfoTPat({
                  user_term: { term: Var(x), _ } as binder,
                  message: Some(TPatOk(message)),
                  _,
                })
                  when
                    String.equal(TyVar.written(x), "a")
                    && !ImplicitQuantification.is_implicit_tpat(binder) =>
                Some(message)
              /* Only the binders named `a` are sought. */
              | _ => None
              }
            );
          check(
            int,
            src ++ ": the alias and the parameter",
            2,
            List.length(messages),
          );
          check(
            int,
            src ++ ": one is a parameter",
            1,
            List.count(messages, ~f=message =>
              switch (message) {
              | TypeParameter({ kind, _ }) => TypKind.equal(kind, Type)
              /* Only a parameter counts, whatever else a binder may be. */
              | _ => false
              }
            ),
          );
        },
      )
    ),
    test_case("the variable of a `rec` shows the kind of the type", `Quick, () =>
      List.iter(
        [
          ("type T = rec R -> + Z + S(R) in ?", TypKind.Type),
          (
            "type T = rec R -> abs a, b -> + Z + S(R(b, a)) in ?",
            TypKind.of_param_count(2),
          ),
        ],
        ~f=((src, expected)) => {
          let kinds =
            List.filter_map(infos(src), ~f=info =>
              switch (info) {
              | InfoTPat({
                  message: Some(TPatOk(TypeParameter({ name: "R", kind }))),
                  _,
                }) =>
                Some(kind)
              | InfoTyp({ user_term, typ_kind, _ })
                  when
                    Option.exists(Typ.var_of(user_term), ~f=x =>
                      String.equal(TyVar.written(x), "R")
                    ) =>
                Some(typ_kind)
              /* Only the binder `R` and its use are sought. */
              | _ => None
              }
            );
          check(
            list(
              testable(Fmt.using(TypKind.show, Fmt.string), TypKind.equal),
            ),
            src,
            [expected, expected],
            kinds,
          );
        },
      )
    ),
    test_case(
      "a module's type shows with its type function applied",
      `Quick,
      () => {
        let info =
          find(
            infos(
              "module M = { type F(a) = + N + C(a); type I = F(Int) } in let x : M.I = N in x",
            ),
            ~f=info =>
            switch (info) {
            | InfoTyp({ message: Some(TypOk(WHNormalizedTo(_))), _ }) =>
              true
            /* Only the info of the projection `M.I` is sought. */
            | _ => false
            }
          );
        check(
          string,
          "M.I and what it is",
          "M . I + N + C ( Int )",
          String.concat(~sep=" ", List.map(inspect(info), ~f=t => t.text)),
        );
      },
    ),
    test_case(
      "a type function's message gives as many arguments as it takes",
      `Quick,
      () => {
        let shows = (example, src) => {
          let info = find(infos(src), ~f=Info.is_error);
          let text =
            H.inner_text(
              view_of(~inject_global=_ => Ui_effect.Ignore, info),
            );
          check(bool, src ++ ": " ++ text, true, in_order([example], text));
        };
        shows("T(Int)", "type F(a) = [a] in let x : F = ? in x");
        shows("T(Int, Int)", "type F(a, b) = (a, b) in let x : F = ? in x");
        shows(
          "T(Int)(Int, Int)",
          "type F = abs a -> abs b, c -> (a, b, c) in let x : F = ? in x",
        );
      },
    ),
    test_case(
      "a signature's type is not taken for a type parameter",
      `Quick,
      () => {
        let names = src =>
          List.filter_map(infos(src), ~f=info =>
            switch (info) {
            | InfoTPat({ user_term: { term: Var(name), _ }, _ }) =>
              Some((TyVar.written(name), Info.cls_label(info)))
            /* Only the names bound are sought. */
            | _ => None
            }
          );
        check(
          list(pair(string, string)),
          "An abstract type and its parameter",
          [("T", "Type alias"), ("a", "Type parameter")],
          names("let x : { type T(a) } = ? in x")
          |> List.sort(~compare=Poly.compare),
        );
        check(
          list(pair(string, string)),
          "T and its parameter",
          [("T", "Type alias"), ("a", "Type parameter")],
          names("let x : { type T(a) = [a]; let v : Int } = ? in x")
          |> List.sort(~compare=Poly.compare),
        );
        check(
          list(pair(string, string)),
          "T",
          [("T", "Type alias")],
          names("let x : { type T = Int; let v : Int } = ? in x"),
        );
      },
    ),
    test_case(
      "a mistaken type parameter is not taken for an alias",
      `Quick,
      () => {
        let label = src =>
          List.filter_map(infos(src), ~f=info =>
            switch (info) {
            | InfoTPat({ marks: [DuplicateVar(_), ..._], _ }) =>
              Some(Info.cls_label(info))
            /* Only the repeated parameters are sought. */
            | _ => None
            }
          );
        let both = ["Type parameter", "Type parameter"];
        check(
          list(string),
          "T(a, a)",
          both,
          label("type T(a, a) = a in ?"),
        );
        check(
          list(string),
          "poly a, a",
          both,
          label("let x : poly a, a -> a = ? in x"),
        );
        let marks = src =>
          List.concat_map(infos(src), ~f=info =>
            switch (info) {
            | InfoTPat({ marks, _ }) => marks
            /* Only marks on type names are sought. */
            | _ => []
            }
          );
        let mark = testable(Mark.pp, equal_mark);
        let shows = (err, src) =>
          check(list(mark), src, [TPatNotAVar(err)], marks(src));
        shows(NotAParameter, "type T(1) = Int in ?");
        shows(NotAParameter, "let x : poly 1 -> Int = ? in x");
        shows(NotAParameter, "typfun 1 -> 2");
        shows(NotCapitalized, "type 1 = Int in ?");
      },
    ),
    test_case(
      "an invalid type name is said to be one, as a small letter is fine",
      `Quick,
      () => {
        let src = "type 1a = Int in 1";
        let info =
          find(infos(src), ~f=info =>
            Sort.equal(Info.sort_of(info), TPat) && Info.is_error(info)
          );
        let text =
          H.inner_text(view_of(~inject_global=_ => Ui_effect.Ignore, info));
        check(
          bool,
          src ++ ": " ++ text,
          true,
          in_order(["Not a valid type name"], text),
        );
        check(
          bool,
          "type a = Int in 1",
          false,
          List.exists(infos("type a = Int in 1"), ~f=Info.is_error),
        );
      },
    ),
    test_case(
      "a signature's and a module's items are called what they are", `Quick, () =>
      List.iter(
        [
          ("type S = { 3¦ } in 1", {|"3" isn't a valid token|}),
          ("type S = { le¦t x : Int } in 1", "Let declaration"),
          ("type S = { ty¦pe T = Int } in 1", "Type declaration"),
          (
            "type S = { mod¦ule M : { let x : Int } } in 1",
            "Module declaration",
          ),
          ("type S = { module M¦ : { let x : Int } } in 1", "Module name"),
          ("let m = { le¦t x = 1 } in m", "Let definition"),
          ("let m = { ty¦pe T = Int } in m", "Type definition"),
          ("let m = { mod¦ule M = { let x = 1 } } in m", "Module definition"),
        ],
        ~f=((code, called)) => {
          let shown = at_caret(code);
          check(
            bool,
            code ++ " shows: " ++ shown,
            true,
            String.is_substring(shown, ~substring=called),
          );
        },
      )
    ),
    test_case(
      "signature items show their error or class",
      `Quick,
      () => {
        let items = infos("type S = { 3; ?; let x : Int } in 1");
        let status = cls => {
          let item =
            find(
              items,
              ~f=
                fun
                | InfoSig({ cls: Sig(c), _ }) => Sig.equal_cls(c, cls)
                | _ => false,
            );
          view_of(~inject_global=_ => Ui_effect.Ignore, item)
          |> H.inner_text
          |> String.strip;
        };
        check(
          string,
          "invalid",
          {|"3" isn't a valid token. A signature item begins with let, type or module|},
          status(Invalid),
        );
        check(
          string,
          "unfinished",
          "Fillable by any signature item",
          status(EmptyHole),
        );
        check(string, "valid", "x:Int", squeeze(status(SigLet)));
      },
    ),
    test_case(
      "the inspector explains a duplicate at the declared name",
      `Quick,
      () => {
        let says_duplicate = (expected, code) => {
          let shown = at_caret(code);
          check(
            bool,
            code ++ " shows " ++ shown,
            expected,
            String.is_substring(shown, ~substring="declared more than once"),
          );
        };
        List.iter(
          [
            "let m : { let x : Int; let x¦ : Bool } = { let x = 1 } in m",
            "type S = { let x; let x¦ } in 1",
            "type S = { let x : Int; let (x¦ : Bool) } in 1",
            "type S = { let x : Int; let (x¦) : Bool } in 1",
            "type S = { type T = Int; type T¦ = Bool } in 1",
            "type S = { type T = Int; type T¦(a) = a } in 1",
            "type S = { module M : {}; module M¦ : {} } in 1",
            "type S = { module x : {}; let x¦ } in 1",
          ],
          ~f=says_duplicate(true),
        );
        says_duplicate(false, "type S = { let x¦; let x } in 1");
        says_duplicate(
          false,
          "type S = { type T = Int; type T(a¦) = a } in 1",
        );
      },
    ),
    test_case(
      "a member that a signature has already is an error at the second",
      `Quick,
      () =>
      switch (
        find(infos("type S = { let x : Int; module x : Int } in 1"), ~f=info =>
          Info.is_error(info) && Sort.equal(Info.sort_of(info), Sig)
        )
      ) {
      | InfoSig(_) as info =>
        let shown =
          H.inner_text(
            view_of(~inject_global=_ => Virtual_dom.Vdom.Effect.Ignore, info),
          );
        check(
          bool,
          shown,
          true,
          in_order(["Member", "x", "is declared more than once"], shown),
        );
      | info => failf("expected a member, found %s", Info.class_of(info))
      }
    ),
    test_case(
      "an alias's name and its whole head show one kind",
      `Quick,
      () => {
        let kinds = src =>
          List.filter_map(infos(src), ~f=info =>
            switch (info) {
            | InfoTPat({
                message: Some(TPatOk(TypeAlias({ name: "F", kind }))),
                _,
              }) =>
              Some(TypKind.to_string(kind))
            /* Only the binders of the alias `F` are sought. */
            | _ => None
            }
          );
        let shows = (kind, src) =>
          check(list(string), src, [kind, kind], kinds(src));
        shows("Type -> Type", "type F(a) = a in ?");
        shows("Type -> Type -> Type", "type F(a) = abs b -> a in ?");
        shows(
          "Type -> (Type, Type) -> Type",
          "type F(a) = abs b, c -> a in ?",
        );
      },
    ),
    /* The value's own type comes first (and the field's, where it says more
       or disagrees), then the type the value is lifted to, then the labels
       added. */
    test_case(
      "a value lifted into a one-field labeled tuple shows the tuple's type",
      `Quick,
      () => {
        let words = String.split(~on=' ');
        let lifted = (info: Info.t): bool =>
          switch (info) {
          | InfoExp({ label_inference: Some(SingletonLabelInference(_)), _ })
          | InfoPat({ label_inference: Some(SingletonLabelInference(_)), _ }) =>
            true
          | _ => false /* filter predicate: only the target case; all else is false */
          };
        List.iter(
          [
            (
              "let r : (a=Int) = 1 in r.a",
              ["Int", "(", "a", "=", "Int", ")", "a"],
            ),
            /* the field's expectation refines the value's type */
            (
              "let r : (a=[Int]) = [] in r.a",
              [
                "[",
                "]",
                "[",
                "Int",
                "]",
                "(",
                "a",
                "=",
                "[",
                "Int",
                "]",
                ")",
                "a",
              ],
            ),
            (
              "let r : (a=(b=Int)) = 1 in r.a",
              [
                "Int",
                "(",
                "a",
                "=",
                "(",
                "b",
                "=",
                "Int",
                ")",
                ")",
                "a",
                "b",
              ],
            ),
            (
              "module M : { let x : (l = Int) } = { let x = fun y : a -> y } in M.x",
              words("a -> a Int ( l = Int ) l"),
            ),
            (
              "module M : { let x : (l = (k = Int)) } = { let x = fun y : a -> y } in M.x",
              words("a -> a Int ( l = ( k = Int ) ) l k"),
            ),
            (
              "module M : { let x : (l = poly a -> a -> a) } = { let x = fun y : a -> y } in M.x",
              words("a -> a ( l = poly a -> a -> a ) l"),
            ),
            /* the pair's own labels are not lifted into */
            (
              "let r : (a=(b=Int, c=Int)) = (1, 2) in r.a",
              [
                "(",
                "b",
                "=",
                "Int",
                ",",
                "c",
                "=",
                "Int",
                ")",
                "(",
                "a",
                "=",
                "(",
                "b",
                "=",
                "Int",
                ",",
                "c",
                "=",
                "Int",
                ")",
                ")",
                "a",
              ],
            ),
            (
              "let r : (a=Int) = true in r.a",
              ["Bool", "Int", "(", "a", "=", "Int", ")", "a"],
            ),
            (
              "let f : (a=Int) -> Int = fun (a : Int) -> a in f((a=1))",
              ["Int", "(", "a", "=", "Int", ")", "a"],
            ),
            /* Every label missing around a literal with one of its own */
            (
              "let r : (a=(c=Int)) = (c=1) in r",
              words("( c = Int ) ( a = ( c = Int ) ) a"),
            ),
            (
              "let r : (a=(b=(c=Int))) = (c=1) in r",
              words("( c = Int ) ( a = ( b = ( c = Int ) ) ) a b"),
            ),
            (
              "let r : (a=(b=(d=(c=Int)))) = (c=1) in r",
              words("( c = Int ) ( a = ( b = ( d = ( c = Int ) ) ) ) a b d"),
            ),
            (
              "(fun (c=1) -> 1) : (a=(c=Int)) -> Int",
              words("( c = Int ) ( a = ( c = Int ) ) a"),
            ),
            (
              "(fun (c=1) -> 1) : (a=(b=(c=Int))) -> Int",
              words("( c = Int ) ( a = ( b = ( c = Int ) ) ) a b"),
            ),
            (
              "(fun (c=1) -> 1) : (a=(b=(d=(c=Int)))) -> Int",
              words("( c = Int ) ( a = ( b = ( d = ( c = Int ) ) ) ) a b d"),
            ),
          ],
          ~f=((code, expected)) => {
            let program = parse_exp(code);
            /* Where the cursor can be. Statics also records the values that
               it copies into the tuples. */
            let written = ref([]);
            let _: Exp.t =
              Exp.map_term(
                ~f_exp=
                  (continue, e: Exp.t) => {
                    written := [Exp.rep_id(e), ...written^];
                    continue(e);
                  },
                ~f_pat=
                  (continue, p: Pat.t) => {
                    written := [Pat.rep_id(p), ...written^];
                    continue(p);
                  },
                program,
              );
            let map = statics(program);
            check(
              list(string),
              code,
              expected,
              find(
                List.filter_map(written^, ~f=Id.Map.find(map)),
                ~f=lifted,
              )
              |> inspect
              |> List.map(~f=t => t.text),
            );
          },
        );
        /* The error is the value's, and not also that of the copy in the tuple. */
        List.iter(
          [
            "let r : (a=Int) = true in r.a",
            "let r : (a=(b=Int)) = true in r",
          ],
          ~f=code =>
          check(
            int,
            code ++ ": errors",
            1,
            List.length(
              Haz3lcore.ErrorPrint.all(statics(parse_exp(code))),
            ),
          )
        );
      },
    ),
    test_case(
      "where names for one type disagree, they are said beside the type",
      `Quick,
      () => {
        let text = (src, ~of_) =>
          find(infos(src), ~f=info =>
            switch (info) {
            | InfoExp({ user_term: { term, _ }, _ }) => of_(term)
            /* Only the one expression is sought. */
            | _ => false
            }
          )
          |> view_of(~inject_global=_ => Virtual_dom.Vdom.Effect.Ignore)
          |> H.inner_text
          |> String.split(~on=' ')
          |> List.filter(~f=word => !String.is_empty(word))
          |> String.concat(~sep=" ");
        let is_if = (term: Exp.term) =>
          switch (term) {
          | If(_) => true
          /* Only that form is sought. */
          | _ => false
          };
        let is_list = (term: Exp.term) =>
          switch (term) {
          | ListLit(_) => true
          /* Only that form is sought. */
          | _ => false
          };
        let ages = "type Age = Int in type Size = Int in let a : Age = 1 in let s : Size = 2 in ";
        let shows = (src, of_, parts, ~note) => {
          let text = text(ages ++ src, ~of_);
          check(bool, text, true, in_order(parts, text));
          check(
            bool,
            "a note: " ++ text,
            note,
            String.is_substring(text, ~substring="names for"),
          );
        };
        shows(
          "if true then a else s",
          is_if,
          ["Int", "Age", "and", "Size", "are two names for this type"],
          ~note=true,
        );
        shows("[s, a]", is_list, ["Int"], ~note=false);
        shows(
          "(if true then a else s) : Bool",
          is_if,
          ["Int", "inconsistent with expected type", "Bool"],
          ~note=false,
        );
        shows("[a, a, 3]", is_list, ["Age"], ~note=false);
        shows("[1, 2]", is_list, ["Int"], ~note=false);
      },
    ),
    test_case(
      "Dynamic unmatched-value mark renders rejected value message",
      `Quick,
      () => {
        let render_unmatched = code => {
          let (_, elab) =
            StandaloneProgram.statics_and_elab(parse_exp(code));
          let (result, _) = Evaluator.evaluate(~env=Builtins.env_init, elab);
          let cs =
            Haz3lcore.CachedStatics.init_from_term(
              ~settings=CoreSettings.on,
              ~is_dynamic_term=true,
              result,
            );
          let marked =
            List.filter_map(cs.error_ids, ~f=id =>
              switch (Id.Map.find(cs.info_map, id)) {
              | Some(
                  (InfoExp({ marks, _ }) | InfoMod({ marks, _ })) as info,
                )
                  when
                    List.exists(
                      marks,
                      ~f=
                        fun
                        | InexhaustiveMatch(_, Exp(_)) => true
                        | _ => false,
                    ) =>
                Some(info)
              | _ => None
              }
            );
          switch (marked) {
          | [info] =>
            view_of(~inject_global=_ => Ui_effect.Ignore, info)
            |> H.inner_text
          | found =>
            failf(
              "expected one dynamic unmatched mark in %s, got %d",
              code,
              List.length(found),
            )
          };
        };
        let types = "type T = + C(?) in type U = + K in type V = + L(Int) in ";
        let plain_msg = render_unmatched(types ++ "(fun K : ? -> 3)(L(2))");
        check(
          bool,
          "plain dynamic unmatched message: " ++ plain_msg,
          true,
          String.is_substring(
            plain_msg,
            ~substring="No pattern matches the value",
          )
          && String.is_substring(plain_msg, ~substring="2"),
        );
        let member = render_unmatched(types ++ "{ let C(K) = C(L(2)) }");
        check(
          bool,
          "a module item displays the rejected value " ++ member,
          true,
          String.is_substring(
            member,
            ~substring="No pattern matches the value",
          )
          && String.is_substring(member, ~substring="2"),
        );
        let ctr_msg =
          render_unmatched(types ++ "case C(L(2)) | C(K) => 0 end");
        check(
          bool,
          "constructor dynamic unmatched message: " ++ ctr_msg,
          true,
          String.is_substring(
            ctr_msg,
            ~substring="No pattern matches the value",
          )
          && String.is_substring(ctr_msg, ~substring="C"),
        );
        let static_nomeet =
          find(
            infos("case 1 | 2 => 0 | 3 => true end"),
            ~f=
              fun
              | InfoExp({ cls: Exp(Match), _ }) => true
              | _ => false,
          )
          |> view_of(~inject_global=_ => Ui_effect.Ignore)
          |> H.inner_text;
        check(
          bool,
          "static inexhaustive with NoMeet: " ++ static_nomeet,
          true,
          String.is_substring(
            static_nomeet,
            ~substring=
              ". Case expression is inexhaustive. An example of a missing pattern is",
          ),
        );
      },
    ),
    test_case(
      "a signature declares a module, not a function that gives one",
      `Quick,
      () => {
        let name =
          find(
            infos("? : { module F(X) : { let x : Int } }"),
            ~f=Info.is_error,
          );
        check(
          pair(string, string),
          "printed, and at the cursor",
          ("Expected a variable name in a signature", "Invalid module name"),
          (
            Haz3lcore.ErrorPrint.string_of_marks(name, Info.marks_of(name)),
            view_of(~inject_global=_ => Ui_effect.Ignore, name)
            |> H.inner_text
            |> String.strip,
          ),
        );
      },
    ),
    /* Closing the parameter before the label's "=" gives two wrappers of
       x one id. Looking for the declaration of x used to go round them. */
    test_case(
      "a name inside wrappers with one id",
      `Quick,
      () => {
        let (_, z) =
          Test_RoundtripFuzz.edit_program(
            "fun(x=)",
            ~left=3,
            [Insert(")")],
          );
        let before_x =
          Haz3lcore.Zipper.unselect_and_zip(z)
          |> Haz3lcore.Segment.ids
          |> List.filter_map(~f=id =>
               Haz3lcore.Move.jump_to_side_of_id(Left, z, id)
             )
          |> List.find_exn(~f=z =>
               Poly.equal(
                 Haz3lcore.Zipper.neighbor_token(Right, z),
                 Some("x"),
               )
             );
        check(
          option(string),
          "the inspector is about x",
          Haz3lcore.Siblings.neighbor(Right, before_x.relatives.siblings)
          |> Option.map(~f=p => Id.show(Haz3lcore.Piece.id(p))),
          Haz3lcore.Indicated.presented_ci(
            before_x,
            editor_statics(z).info_map,
          )
          |> Option.map(~f=ci => Id.show(Info.id_of(ci))),
        );
      },
    ),
  ],
);
