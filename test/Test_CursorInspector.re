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
   [inject_global]. */
let view_of = (~inject_global, info: Info.t): H.t => {
  let globals =
    Web.Globals.Model.{
      ...init(~settings=Web.Settings.Model.init, ()),
      inject_global,
    };
  H.unsafe_convert_exn(
    switch (info) {
    | InfoTyp({ cls, marks, message, ctx, warnings, _ }) =>
      Web.CursorInspector.typ_view(
        ~globals,
        ~ctx,
        cls,
        ~marks,
        ~message,
        ~warnings,
      )
    | InfoTPat({ cls, marks, message, ctx, warnings, _ }) =>
      Web.CursorInspector.tpat_view(
        ~globals,
        ~ctx,
        cls,
        ~marks,
        ~message,
        ~warnings,
      )
    | InfoExp({ cls, message, _ } as info) =>
      Web.CursorInspector.exp_view(~globals, cls, message, info)
    | InfoPat({ cls, message, _ } as info) =>
      Web.CursorInspector.pat_view(~globals, cls, message, info)
    | InfoDrv(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoMPat(_)
    | InfoLabel(_)
    | Secondary(_) => fail("this kind of info is not tested")
    },
  );
};

/* The tokens of the inspector's view of [info], in order. A link's target
   is read by clicking it, and the click must go no further than the link:
   the view is also shown inside things that are themselves clicked. */
let inspect = (info: Info.t): list(token) => {
  let injected = ref([]);
  let view =
    view_of(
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
    | InfoTPat({ message: Some(TPatOk(Var(n))), ctx, _ })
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

/* A second `Foo` alias, which statics renames apart from the first. */
let shadowed_foo = "type Foo = Int in type Foo = Foo(Int) + Bar in let v : Foo = Foo(3) in v";

/* The inspector's bar with the caret at the ¦ in [code]. */
let bar = (~projector_error: option(string)=?, code: string): H.t => {
  let z = Test_TabDispatch.padding_zipper(code);
  let statics =
    Haz3lcore.CachedStatics.init(
      ~settings=CoreSettings.on,
      ~is_dynamic_term=false,
      ~stitch=Fn.id,
      ~root=Exp,
      z,
    );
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
    | _ => cursor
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

/* The inspector's view for the one label in [code] that [f] holds of. */
let label_info_view_of = (code: string, ~f: Info.label => bool): H.t =>
  switch (
    List.filter_map(infos(code), ~f=info =>
      switch (info) {
      | InfoLabel(label) when f(label) => Some(label)
      | _ => None
      }
    )
  ) {
  | [label] =>
    Web.CursorInspector.label_info_view(label) |> H.unsafe_convert_exn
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

/* The inspector's text with the caret at ¦ in [code] */
let at_caret = (code: string): string => {
  let z = Test_Editing.parse_zipper(code);
  let { info_map, _ }: Haz3lcore.CachedStatics.t =
    Haz3lcore.CachedStatics.init(
      ~settings=CoreSettings.on,
      ~is_dynamic_term=false,
      ~stitch=Fn.id,
      ~root=Exp,
      z,
    );
  Web.CursorInspector.view(
    ~globals=Web.Globals.Model.init(~settings=Web.Settings.Model.init, ()),
    {
      ...Web.Cursor.empty,
      inspected: Haz3lcore.Indicated.presented_ci(z, info_map),
      entry_value: Haz3lcore.Indicated.entry_value(z, info_map),
    },
  )
  |> H.unsafe_convert_exn
  |> H.inner_text
  |> String.split_on_chars(~on=[' ', '\n'])
  |> List.filter(~f=word => !String.is_empty(word))
  |> String.concat(~sep=" ");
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
  ("let p : [((?), Int)] = ? in let [(a, b)] = p in 1", "a, b", "(,)(?,Int)"),
  /* the user's own `(?)`, which the program keeps (below) */
  ("let x : ((?), Int) = ? in x, 1", "x, 1", "((?,Int),Int)"),
];

let tests = (
  "CursorInspector",
  [
    test_case(
      "a projection shows its type at its label, and an entry's label its value's",
      `Quick,
      () =>
      List.iter(
        [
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
          /* The views put zero-width spaces in, which are not ASCII */
          let squeeze =
            String.filter(~f=c =>
              !Char.is_whitespace(c) && Char.to_int(c) < 128
            );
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
      "a fold that hides errors says how many",
      `Quick,
      () => {
        let bar = bar({|let a = ¦^^fold((1 + "s", 2 + "t")) in a|});
        check(bool, "marked as an error", true, is_error(bar));
        check(
          bool,
          "says how many",
          true,
          String.is_substring(
            H.inner_text(bar),
            ~substring="2 hidden errors",
          ),
        );
      },
    ),
    test_case(
      "a fold that hides one error says so in the singular",
      `Quick,
      () => {
        let text = H.inner_text(bar({|let a = ¦^^fold((1 + "s", 2)) in a|}));
        check(
          bool,
          "says one",
          true,
          String.is_substring(text, ~substring="1 hidden error"),
        );
        /* "1 hidden error" is also a substring of the plural. */
        check(
          bool,
          "not in the plural",
          false,
          String.is_substring(text, ~substring="hidden errors"),
        );
      },
    ),
    test_case(
      "a fold over a pattern says how many errors it hides",
      `Quick,
      () => {
        let bar = bar({|let ¦^^fold((a, "s")) : (Int, Int) = (1, 2) in a|});
        check(bool, "marked as an error", true, is_error(bar));
        check(
          bool,
          "says one",
          true,
          String.is_substring(
            H.inner_text(bar),
            ~substring="1 hidden error",
          ),
        );
      },
    ),
    test_case(
      "a fold over a type says how many errors it hides",
      `Quick,
      () => {
        let bar = bar({|let a : ¦^^fold((Int, Nope)) = ? in a|});
        check(bool, "marked as an error", true, is_error(bar));
        check(
          bool,
          "says one",
          true,
          String.is_substring(
            H.inner_text(bar),
            ~substring="1 hidden error",
          ),
        );
      },
    ),
    test_case(
      "a fold with its own error does not count hidden ones",
      `Quick,
      () => {
        let bar = bar({|let a = (¦^^fold(1 + "s"))(3) in a|});
        check(bool, "marked as an error", true, is_error(bar));
        check(
          bool,
          "no hidden count",
          false,
          String.is_substring(H.inner_text(bar), ~substring="hidden error"),
        );
      },
    ),
    test_case(
      "a projector's own error takes priority over hidden errors",
      `Quick,
      () => {
        let bar =
          bar(
            ~projector_error="boom",
            {|let a = ¦^^fold((1 + "s", 2 + "t")) in a|},
          );
        let text = H.inner_text(bar);
        check(
          bool,
          "shows the projector error",
          true,
          String.is_substring(text, ~substring="boom"),
        );
        check(
          bool,
          "not the hidden count",
          false,
          String.is_substring(text, ~substring="hidden error"),
        );
      },
    ),
    test_case("a fold that hides no errors is ok", `Quick, () =>
      check(
        bool,
        "not marked as an error",
        false,
        is_error(bar({|let a = ¦^^fold((1 + 1, 2 + 2)) in a|})),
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
              l => named("b", l) && !List.is_empty(l.dot_labels),
              "Label b of a tuple with labels: a, b",
            ),
            (
              "(a=1, b=2).c",
              named("c"),
              "Label c not found in tuple's labels: a, b",
            ),
            (
              "(1, 2).a",
              named("a"),
              "Label a not found: this tuple has no labels",
            ),
            (
              "().a",
              named("a"),
              "Label a not found: this tuple has no labels",
            ),
            (
              "[(1, 2)].a",
              named("a"),
              "Label a not found: this tuple has no labels",
            ),
            (
              "module M = { let y = 1 } in M.x",
              named("x"),
              "Member x not found in the module's members: y",
            ),
            (
              "module M = { } in M.x",
              named("x"),
              "Member x not found: this module has no members",
            ),
            (
              "module M = { module N = { let y = 1 } } in M.N.x",
              named("x"),
              "Member x not found in the module's members: y",
            ),
            (
              "(x=1, x=2)",
              l => named("x", l) && !List.is_empty(l.marks),
              "Duplicate label: x",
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
              l => named("a", l) && !List.is_empty(l.dot_labels),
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
              "(x=1, x=2)",
              l => named("x", l) && !List.is_empty(l.marks),
              "Label",
              ["x"],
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
