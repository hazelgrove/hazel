/* The cursor inspector as rendered: which names it shows as links to their
   binding, where those links go, and the types it shows. */

open Alcotest;
open Language;
open Test_Statics_Prelude;
module H = Virtual_dom_test_helpers.Node_helpers;

/* Each info statics gives [code], once. */
let infos = (code: string): list(Info.t) =>
  Id.Map.fold(
    statics(parse_exp(code)),
    ~init=[],
    ~f=(~key as id, ~data as info, infos) =>
    Id.equal(id, Info.id_of(info)) ? [info, ...infos] : infos
  );

/* The one info in [infos] that [f] holds of. Ids are minted at parsing, so
   infos compared by id must come from one call to `infos`. */
let find = (infos: list(Info.t), ~f: Info.t => bool): Info.t =>
  switch (List.filter(infos, ~f)) {
  | [info] => info
  | found =>
    failf("expected one matching info, found %d", List.length(found))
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

/* The inspector's view of [info], which reports what is clicked in it to
   [inject_global]. In the panel ([expanded]), a type is laid out over lines
   first, and what its aliases stand for follows it. */
let view_of = (~expanded=false, ~inject_global, info: Info.t): H.t => {
  let globals =
    Web.Globals.Model.{
      ...
        init(
          ~settings={
            ...Web.Settings.Model.init,
            inspector_expanded: expanded,
          },
          (),
        ),
      inject_global,
    };
  H.unsafe_convert_exn(
    switch (info) {
    | _ when expanded =>
      Web.CursorInspector.expanded_view(
        ~globals,
        {
          ...Web.Cursor.empty,
          info: Some(info),
          inspected: Some(info),
        },
      )
    | InfoTyp({ cls, marks, message, ctx, warnings, _ }) =>
      Web.CursorInspector.typ_view(
        ~globals,
        ~draw=Web.CursorInspector.bar_draw(),
        ~ctx,
        cls,
        ~marks,
        ~message,
        ~warnings,
      )
    | InfoTPat({ cls, marks, message, ctx, warnings, user_term, _ }) =>
      Web.CursorInspector.tpat_view(
        ~globals,
        ~draw=Web.CursorInspector.bar_draw(),
        ~ctx,
        ~binder=user_term,
        cls,
        ~marks,
        ~message,
        ~warnings,
      )
    | InfoExp({ cls, message, _ } as info) =>
      Web.CursorInspector.exp_view(
        ~globals,
        ~draw=Web.CursorInspector.bar_draw(),
        cls,
        message,
        info,
      )
    | InfoPat(_)
    | InfoDrv(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoMPat(_)
    | Secondary(_) =>
      fail("only the inspector's expression and type views are tested")
    },
  );
};

/* The tokens of the inspector's view of [info], in order. A link's target
   is read by clicking it, and the click must go no further than the link:
   the view is also shown inside things that are themselves clicked. */
let inspect = (~expanded=false, info: Info.t): list(token) => {
  let injected = ref([]);
  let view =
    view_of(
      ~expanded,
      ~inject_global=
        action => {
          injected := [action, ...injected^];
          Ui_effect.Ignore;
        },
      info,
    );
  let jumps_to = (link: H.t): Id.t => {
    injected := [];
    let stopped = ref(false);
    H.User_actions.click_on(
      link,
      ~extra_event_fields=[
        (
          "stopPropagation",
          Js_of_ocaml.Js.Unsafe.inject(
            Js_of_ocaml.Js.wrap_callback(() => stopped := true),
          ),
        ),
      ],
    );
    switch (injected^) {
    | [JumpToTileInActiveEditor(site)] when stopped^ => site
    | [JumpToTileInActiveEditor(_)] =>
      fail("a click on a binding link stops at the link")
    | _ => fail("a binding link jumps to one binding")
    };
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
  go(~jumps_to=None, view);
};

/* The id of the binder of type [name] that is bound where [name] already
   is, when [shadows], or where it is not. */
let binder = (infos: list(Info.t), name: string, ~shadows: bool): Id.t =>
  find(infos, ~f=info =>
    switch (info) {
    /* a type alias's binder says what it stands for (Alias); any other
       binder, only its name (Var) */
    | InfoTPat({ message: Some(TPatOk(Var(n) | Alias(n, _))), ctx, _ })
        when String.equal(n, name) =>
      Bool.equal(
        shadows,
        List.exists(ctx.entries, ~f=entry =>
          switch (entry) {
          | TVarEntry({ name: x, _ }) =>
            String.equal(TyVar.written(x), name)
          | VarEntry(_)
          | ConstructorEntry(_)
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

/* The globals the bar and the panel are drawn with: the panel open or
   closed, statics on or off. */
let panel_globals = (~expanded: bool, ~statics=true, ()): Web.Globals.t => {
  let settings = Web.Settings.Model.init;
  Web.Globals.Model.init(
    ~settings={
      ...settings,
      inspector_expanded: expanded,
      core: {
        ...settings.core,
        statics,
      },
    },
    (),
  );
};

/* A caret on [info], or on nothing (whitespace) */
let caret_on =
    (info: option(Info.t)): Web.Cursor.cursor(Web.Editors.Update.t) => {
  ...Web.Cursor.empty,
  info,
  inspected: info,
};

/* The elements of [view] with class [cls], outermost first */
let with_class = (cls: string, view: Virtual_dom.Vdom.Node.t): list(H.t) => {
  let rec go = (node: H.t): list(H.t) =>
    switch (node) {
    | Text(_)
    | Widget => []
    | Element({ children, _ }) =>
      (H.has_class(node, ~cls) ? [node] : [])
      @ List.concat_map(children, ~f=go)
    };
  go(H.unsafe_convert_exn(view));
};

/* All of [node]'s text, as drawn: unlike H.inner_text, its line breaks
   and indentation kept */
let rec raw_text = (node: H.t): string =>
  switch (node) {
  | Text(s) => s
  | Widget => ""
  | Element({ children, _ }) =>
    String.concat(List.map(children, ~f=raw_text))
  };

/* The panel's view of the alias named [name] where the program uses it */
let alias_use = (code: string, name: string): Info.t =>
  find(infos(code), ~f=info =>
    switch (info) {
    | InfoTyp({ message: Some(TypOk(TypeAlias(n, _))), _ }) =>
      String.equal(TyVar.written(n), name)
    | _ => false
    }
  );

/* [f]'s result with the window [px] pixels wide, as the panel measures
   it. Node has no window width of its own; the test runtime's window is
   its global object (idb_stub.js). */
let at_window_width = (px: int, f: unit => 'a): 'a => {
  open Js_of_ocaml;
  let key = Js.string("innerWidth");
  let before = Js.Unsafe.get(Dom_html.window, key);
  Js.Unsafe.set(Dom_html.window, key, px);
  Exn.protect(~f, ~finally=() => Js.Unsafe.set(Dom_html.window, key, before));
};

/* An alias whose 62-column expansion fits a wide panel but not a narrow
   one */
let long_shape = "type Shape = Circle(Float) + Rect(Float, Float) + Tri(Float, Float, Float) in type P = [Shape] in let p : P = [] in p";

/* A second `Foo` alias, which statics renames apart from the first. */
let shadowed_foo = "type Foo = Int in type Foo = Foo(Int) + Bar in let v : Foo = Foo(3) in v";

let tests = (
  "CursorInspector",
  [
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
              | InfoExp({
                  user_term: { term: EmptyHole, _ },
                  ana: { term: Atom(String), _ },
                  _,
                }) =>
                true
              | _ => false,
          ),
        )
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
        let infos =
          infos(
            "type T = Int in type U = [T] in type T = Bool in let u : U = [1] in u",
          );
        /* At `u : U`, a written `T` means the second alias, so U's `T`,
           the first, is told apart by a tag. */
        let outer_t =
          find(infos, ~f=info =>
            switch (info) {
            | InfoTyp({ message: Some(TypOk(TypeAlias(name, _))), _ }) =>
              String.equal(TyVar.written(name), "U")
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
      "a shadowed builtin shows a prime tag and is not a link",
      `Quick,
      () => {
        /* At `u : U`, a written `Option` means the user's alias, so U's
           `Option`, the builtin, is told apart; a builtin is bound nowhere
           in the program, so there is nowhere to jump. */
        let builtin =
          find(
            infos(
              "type U = [Option] in type Option = Bool in let u : U = [] in u",
            ),
            ~f=info =>
            switch (info) {
            | InfoTyp({ message: Some(TypOk(TypeAlias(name, _))), _ }) =>
              String.equal(TyVar.written(name), "U")
            | _ => false /* filter predicate: only the target case; all else is false */
            }
          )
          |> inspect
          |> List.find_exn(~f=t => String.equal(t.text, "Option"));
        check(
          token,
          "Option",
          {
            text: "Option",
            jumps_to: None,
            tag: Some("'"),
          },
          builtin,
        );
      },
    ),
    test_case(
      "a linked tag shows the binder's id after one `~`",
      `Quick,
      () => {
        let infos =
          infos(
            "type T = Int in type U = [T] in type T = Bool in let u : U = [1] in u",
          );
        let first_t = binder(infos, "T", ~shadows=false);
        check(
          option(string),
          "tag",
          Some(Id.str3(first_t)),
          find(infos, ~f=info =>
            switch (info) {
            | InfoTyp({ message: Some(TypOk(TypeAlias(name, _))), _ }) =>
              String.equal(TyVar.written(name), "U")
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
      "an alias defined as itself is not a link to the alias it shadows",
      `Quick,
      () =>
      check(
        token,
        "alias defined as itself",
        plain("T"),
        find(infos("type T = Int in type T = T in 1"), ~f=info =>
          switch (info) {
          | InfoTPat({ warnings: [_, ..._], _ }) => true
          | _ => false
          }
        )
        |> subject,
      )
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
      "the panel shows what the bar says of the item, not its header",
      `Quick,
      () => {
        let alias =
          find(infos("type T = Int in 1"), ~f=info =>
            switch (info) {
            | InfoTPat({ message: Some(TPatOk(Alias("T", _))), _ }) => true
            | _ => false
            }
          );
        let panel =
          Web.CursorInspector.expanded_view(
            ~globals=panel_globals(~expanded=true, ()),
            caret_on(Some(alias)),
          );
        check(
          int,
          "the bar's header",
          1,
          List.length(
            with_class(
              "ci-header",
              Web.CursorInspector.view(
                ~globals=panel_globals(~expanded=true, ()),
                caret_on(Some(alias)),
              ),
            ),
          ),
        );
        check(
          int,
          "no header",
          0,
          List.length(with_class("ci-header", panel)),
        );
        check(
          bool,
          "the alias and its definition",
          true,
          String.is_prefix(
            String.filter(raw_text(H.unsafe_convert_exn(panel)), ~f=c =>
              !Char.is_whitespace(c)
            ),
            ~prefix="T=Int",
          ),
        );
      },
    ),
    test_case("an alias's expansion shows once in the panel", `Quick, ()
      /* `P is equal to [Shape]`: P and [Shape] both expand to the same
         list of the sum, which the panel prints once */
      =>
        check(
          int,
          "expansions",
          1,
          List.length(
            with_class(
              "ci-alias-expansion",
              Web.CursorInspector.expanded_view(
                ~globals=panel_globals(~expanded=true, ()),
                caret_on(Some(alias_use(long_shape, "P"))),
              ),
            ),
          ),
        )
      ),
    test_case(
      "the panel does not repeat an alias's definition as its expansion",
      `Quick,
      () => {
        /* 2676/F25. `T is equal to (a = Int, b = Bool)`: T expands to the
           record the panel prints beside it, so no expansion is shown */
        let panel = code =>
          Web.CursorInspector.expanded_view(
            ~globals=panel_globals(~expanded=true, ()),
            caret_on(Some(alias_use(code, "T"))),
          );
        check(
          int,
          "a definition with no alias in it has no expansion",
          0,
          List.length(
            with_class(
              "ci-alias-expansion",
              panel(
                "type T = (a = Int, b = Bool) in let x : T = (a = 1, b = true) in x",
              ),
            ),
          ),
        );
        /* `T is equal to [S] = [Int]`: the one expansion follows the
           definition, not T */
        let expanded =
          with_class(
            "ci-type-expanded",
            panel("type S = Int in type T = [S] in let x : T = [] in x"),
          );
        check(int, "one expansion", 1, List.length(expanded));
        check(
          bool,
          "under the definition",
          true,
          String.is_prefix(
            String.filter(raw_text(List.hd_exn(expanded)), ~f=c =>
              !Char.is_whitespace(c)
            ),
            ~prefix="[S]",
          ),
        );
      },
    ),
    test_case(
      "a long expansion is laid out over several lines in the panel",
      `Quick,
      () => {
        /* at the default 10px columns, 480px is 37 columns and 1100px is
           99, both above the panel's 30-column floor */
        let broken = px =>
          at_window_width(px, () =>
            Web.CursorInspector.expanded_view(
              ~globals=panel_globals(~expanded=true, ()),
              caret_on(Some(alias_use(long_shape, "P"))),
            )
          )
          |> with_class("ci-alias-expansion")
          |> List.hd_exn
          |> raw_text
          |> String.strip
          |> String.mem(_, '\n');
        check(
          bool,
          "a narrow panel breaks it over lines",
          true,
          broken(480),
        );
        check(
          bool,
          "a wide panel leaves it on one line",
          false,
          broken(1100),
        );
        check(
          bool,
          "closed, the panel is not drawn",
          true,
          List.is_empty(
            with_class(
              "ci-expanded",
              Web.CursorInspector.expanded_view(
                ~globals=panel_globals(~expanded=false, ()),
                caret_on(Some(alias_use(long_shape, "P"))),
              ),
            ),
          ),
        );
      },
    ),
    test_case(
      "a long type is laid out over lines in the panel, its links kept",
      `Quick,
      () => {
        let infos =
          infos(
            "type T = Int in type U = A(T) + B(T, T) + C(T, T, T) + D(T, T, T, T) in 1",
          );
        let u =
          find(infos, ~f=info =>
            switch (info) {
            | InfoTPat({ message: Some(TPatOk(Alias("U", _))), _ }) => true
            | _ => false
            }
          );
        /* the definition's own box, the first to print D: the expansion
           of T to Int follows it, in a box of its own */
        let broken = px =>
          at_window_width(px, () =>
            Web.CursorInspector.expanded_view(
              ~globals=panel_globals(~expanded=true, ()),
              caret_on(Some(u)),
            )
          )
          |> with_class("code-box-container")
          |> List.map(~f=raw_text)
          |> List.find_exn(~f=String.is_substring(~substring="D("))
          |> String.strip
          |> String.mem(_, '\n');
        check(
          bool,
          "a narrow panel breaks it over lines",
          true,
          broken(480),
        );
        check(
          bool,
          "a wide panel leaves it on one line",
          false,
          broken(1100),
        );
        let ts =
          at_window_width(480, () => inspect(~expanded=true, u))
          |> List.filter(~f=t => String.equal(t.text, "T"));
        check(int, "every T is shown", 10, List.length(ts));
        check(
          bool,
          "every T jumps to T's binder",
          true,
          List.for_all(ts, ~f=t =>
            Option.equal(
              Id.equal,
              t.jumps_to,
              Some(binder(infos, "T", ~shadows=false)),
            )
          ),
        );
      },
    ),
    test_case(
      "the bar's toggle is drawn in the bar and nowhere else",
      `Quick,
      () => {
        let toggles = view => List.length(with_class("ci-expand", view));
        check(
          int,
          "at the end of a bar that prints no type",
          1,
          toggles(
            Web.CursorInspector.view(
              ~globals=panel_globals(~expanded=false, ()),
              caret_on(None),
            ),
          ),
        );
        /* with statics off the bar is not drawn, so nothing takes the
           toggle; a type drawn next, elsewhere, must not */
        let _: Virtual_dom.Vdom.Node.t =
          Web.CursorInspector.view(
            ~globals=panel_globals(~expanded=false, ~statics=false, ()),
            caret_on(None),
          );
        switch (alias_use(long_shape, "P")) {
        | InfoTyp({ cls, marks, message, ctx, warnings, _ }) =>
          check(
            int,
            "in a type drawn after",
            0,
            toggles(
              Web.CursorInspector.typ_view(
                ~globals=panel_globals(~expanded=false, ()),
                ~draw=Web.CursorInspector.bar_draw(),
                ~ctx,
                cls,
                ~marks,
                ~message,
                ~warnings,
              ),
            ),
          )
        | _ => fail("expected a type")
        };
      },
    ),
    test_case(
      "the full view opens from the keyboard: a button, and a command",
      `Quick,
      () => {
        let toggle =
          Web.CursorInspector.view(
            ~globals=panel_globals(~expanded=false, ()),
            caret_on(None),
          )
          |> with_class("ci-expand")
          |> List.hd_exn;
        check(
          string,
          "the toggle is a button",
          "button",
          switch (toggle) {
          | Element({ tag_name, _ }) => tag_name
          | Text(_)
          | Widget => ""
          },
        );
        /* the command palette's entry sets the same setting */
        let fired = ref([]);
        let model = Web.Page.Model.reset();
        let cursor =
          Web.Page.Selection.get_cursor_info(
            ~inject=
              action =>
                Ui_effect.of_sync_fun(
                  () => fired := [action, ...fired^],
                  (),
                ),
            ~selection=model.selection,
            model,
          );
        switch (
          List.find(cursor.contextual_actions, ~f=entry =>
            Poly.equal(entry.id, Web.ShortcutAction.ToggleInspectorExpanded)
          )
        ) {
        | Some({ update_action: Some(effect), _ }) =>
          Ui_effect.Expert.handle(~on_exn=raise, effect)
        | Some({ update_action: None, _ })
        | None => fail("the palette has Toggle Full Type View")
        };
        check(
          bool,
          "it toggles the full view",
          true,
          switch (fired^) {
          | [Globals(Set(InspectorExpanded))] => true
          | _ => false
          },
        );
      },
    ),
    test_case(
      "a bar drawing prints on one line with the panel open",
      `Quick,
      () => {
        /* the last `p`, of type P: the panel would expand P */
        let p =
          find(infos(long_shape), ~f=info =>
            switch (info) {
            | InfoExp({ cls: Exp(Var), _ }) => true
            | _ => false
            }
          );
        let view =
          switch (p) {
          | InfoExp({ cls, message, _ } as ie) =>
            at_window_width(480, () =>
              Web.CursorInspector.exp_view(
                ~globals=panel_globals(~expanded=true, ()),
                ~draw=Web.CursorInspector.bar_draw(),
                cls,
                message,
                ie,
              )
            )
          | _ => fail("expected an expression")
          };
        check(
          int,
          "no expansion",
          0,
          List.length(with_class("ci-alias-expansion", view)),
        );
        check(
          int,
          "no toggle",
          0,
          List.length(with_class("ci-expand", view)),
        );
        check(
          bool,
          "on one line",
          false,
          String.mem(raw_text(H.unsafe_convert_exn(view)), '\n'),
        );
      },
    ),
    test_case(
      "an alias's definition names the types in scope where it is bound",
      `Quick,
      () => {
        /* U's `T` is the second alias, Bool: not the first, which it
           shadows */
        let infos =
          infos("type T = Int in type T = Bool in type U = [T] in 1");
        let tokens =
          find(infos, ~f=info =>
            switch (info) {
            | InfoTPat({ message: Some(TPatOk(Alias("U", _))), _ }) => true
            | _ => false
            }
          )
          |> inspect(~expanded=true);
        check(
          token,
          "T",
          {
            text: "T",
            jumps_to: Some(binder(infos, "T", ~shadows=true)),
            tag: None,
          },
          List.find_exn(tokens, ~f=t => String.equal(t.text, "T")),
        );
        check(
          list(string),
          "expanded to the second T",
          ["Bool"],
          List.filter_map(tokens, ~f=t =>
            List.mem(["Int", "Bool"], t.text, ~equal=String.equal)
              ? Some(t.text) : None
          ),
        );
      },
    ),
    test_case(
      "a recursive alias's definition names the alias, unexpanded",
      `Quick,
      () => {
        let chain_infos = infos("type Chain = End + Link(Chain) in 1");
        let chain =
          find(chain_infos, ~f=info =>
            switch (info) {
            | InfoTPat({ message: Some(TPatOk(Alias("Chain", _))), _ }) =>
              true
            | _ => false
            }
          );
        check(
          option(token),
          "Chain in its definition",
          Some({
            text: "Chain",
            jumps_to: Some(binder(chain_infos, "Chain", ~shadows=false)),
            tag: None,
          }),
          inspect(~expanded=true, chain)
          |> List.filter(~f=t => String.equal(t.text, "Chain"))
          |> List.last,
        );
        let expansions = info =>
          with_class(
            "ci-alias-expansion",
            Web.CursorInspector.expanded_view(
              ~globals=panel_globals(~expanded=true, ()),
              caret_on(Some(info)),
            ),
          )
          |> List.length;
        check(int, "nothing to expand", 0, expansions(chain));
        check(
          int,
          "an unbound name is not expanded",
          0,
          expansions(
            find(infos("type U = [Missing] in 1"), ~f=info =>
              switch (info) {
              | InfoTPat({ message: Some(TPatOk(Alias("U", _))), _ }) =>
                true
              | _ => false
              }
            ),
          ),
        );
      },
    ),
    test_case(
      "a type variable in an expansion links to its binding",
      `Quick,
      () => {
        let infos =
          infos(
            "typfun A -> type S = [A] in type P = (S, Int) in fun (x : P) -> x",
          );
        let p =
          find(infos, ~f=info =>
            switch (info) {
            | InfoTyp({ message: Some(TypOk(TypeAlias(n, _))), _ }) =>
              String.equal(TyVar.written(n), "P")
            | _ => false
            }
          );
        /* `P is equal to (S, Int) = ([A], Int)`: the only A is the
           expansion's */
        let a = {
          text: "A",
          jumps_to: Some(binder(infos, "A", ~shadows=false)),
          tag: None,
        };
        check(
          list(token),
          "each A",
          [a],
          inspect(~expanded=true, p)
          |> List.filter(~f=t => String.equal(t.text, "A")),
        );
      },
    ),
    test_case(
      "the problems sidebar prints a type on one line with the panel open",
      `Quick,
      () => {
        let one =
          find(
            infos(
              "let x : Circle(Float) + Rect(Float, Float) + Tri(Float, Float, Float) = 1 in x",
            ),
            ~f=info =>
            switch (info) {
            | InfoExp(_) => !List.is_empty(Info.marks_of(info))
            | _ => false
            }
          );
        check(
          bool,
          "on one line",
          false,
          at_window_width(480, () =>
            Web.ProblemSidebar.problem_status_view(
              ~globals=panel_globals(~expanded=true, ()),
              one,
            )
          )
          |> H.unsafe_convert_exn
          |> raw_text
          |> String.mem(_, '\n'),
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
  ],
);
