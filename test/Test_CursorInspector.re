/* The cursor inspector as rendered: which names it shows as links to their
   binding, and where those links go. */

open Alcotest;
open Language;
open Test_Statics_Prelude;
module H = Virtual_dom_test_helpers.Node_helpers;

/* Each info statics gives [code], once. */
let infos = (code: string): list(Info.t) =>
  Id.Map.fold(
    (id, info, infos) =>
      Id.equal(id, Info.id_of(info)) ? [info, ...infos] : infos,
    statics(parse_exp(code)),
    [],
  );

/* The one info in [infos] that [f] holds of. Ids are minted at parsing, so
   infos compared by id must come from one call to `infos`. */
let find = (infos: list(Info.t), ~f: Info.t => bool): Info.t =>
  switch (List.filter(infos, ~f)) {
  | [info] => info
  | found =>
    failf("expected one matching info, found %d", List.length(found))
  };

/* A token as the inspector shows it: its text, the binding a click on it
   jumps to, and the tag shown after it. */
type token = {
  text: string,
  jumps_to: option(Id.t),
  tag: option(string),
};

let token: testable(token) =
  testable(
    (fmt, {text, jumps_to, tag}) =>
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

/* The tokens of the inspector's view of [info], in order. A link's target
   is read by clicking it, and the click must go no further than the link:
   the view is also shown inside things that are themselves clicked. */
let inspect = (info: Info.t): list(token) => {
  let injected = ref([]);
  let globals =
    Web.Globals.Model.{
      ...init(~settings=Web.Settings.Model.init, ()),
      inject_global: action => {
        injected := [action, ...injected^];
        Ui_effect.Ignore;
      },
    };
  let view =
    switch (info) {
    | InfoTyp({cls, marks, message, ctx, warnings, _}) =>
      Web.CursorInspector.typ_view(
        ~globals,
        ~ctx,
        cls,
        ~marks,
        ~message,
        ~warnings,
      )
    | InfoTPat({cls, marks, message, ctx, warnings, _}) =>
      Web.CursorInspector.tpat_view(
        ~globals,
        ~ctx,
        cls,
        ~marks,
        ~message,
        ~warnings,
      )
    | InfoExp(_)
    | InfoPat(_)
    | InfoDrv(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoMPat(_)
    | Secondary(_) =>
      fail("the inspector's type views show types and binders")
    };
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
    | Element({children, _}) =>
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
  go(~jumps_to=None, H.unsafe_convert_exn(view));
};

/* The id of the binder of type [name] that is bound where [name] already
   is, when [shadows], or where it is not. */
let binder = (infos: list(Info.t), name: string, ~shadows: bool): Id.t =>
  find(infos, ~f=info =>
    switch (info) {
    /* a type alias's binder says what it stands for (Alias); any other
       binder, only its name (Var) */
    | InfoTPat({message: Some(TPatOk(Var(n) | Alias(n, _))), ctx, _})
        when String.equal(n, name) =>
      Bool.equal(
        shadows,
        List.exists(ctx.entries, ~f=entry =>
          switch (entry) {
          | TVarEntry({name: x, _}) => String.equal(TyVar.written(x), name)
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
   closed, statics on or off, the window [window_width] pixels wide. */
let panel_globals =
    (~expanded: bool, ~statics=true, ~window_width=?, ()): Web.Globals.t => {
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
    ~window_width?,
    (),
  );
};

/* A caret on [info], or on nothing (whitespace) */
let caret_on =
    (info: option(Info.t)): Web.Cursor.cursor(Web.Editors.Update.t) => {
  ...Web.Cursor.empty,
  info,
};

/* The elements of [view] with class [cls], outermost first */
let rec with_class_in = (cls: string, node: H.t): list(H.t) =>
  switch (node) {
  | Text(_)
  | Widget => []
  | Element({children, _}) =>
    (H.has_class(node, ~cls) ? [node] : [])
    @ List.concat_map(children, ~f=with_class_in(cls))
  };
let with_class = (cls: string, view: Virtual_dom.Vdom.Node.t): list(H.t) =>
  with_class_in(cls, H.unsafe_convert_exn(view));

/* All of [node]'s text, as drawn: unlike H.inner_text, its line breaks
   and indentation kept */
let rec raw_text = (node: H.t): string =>
  switch (node) {
  | Text(s) => s
  | Widget => ""
  | Element({children, _}) => String.concat(List.map(children, ~f=raw_text))
  };

/* The info of the alias named [name] where the program uses it */
let alias_use_in = (infos: list(Info.t), name: string): Info.t =>
  find(infos, ~f=info =>
    switch (info) {
    | InfoTyp({message: Some(TypOk(TypeAlias(n, _))), _}) =>
      String.equal(TyVar.written(n), name)
    | _ => false
    }
  );

/* The panel's view of the alias named [name] where [code] uses it */
let alias_use = (code: string, name: string): Info.t =>
  alias_use_in(infos(code), name);

/* An alias whose 62-column expansion fits a wide panel but not a narrow
   one */
let long_shape = "type Shape = Circle(Float) + Rect(Float, Float) + Tri(Float, Float, Float) in type P = [Shape] in let p : P = [] in p";

/* A second `Foo` alias, which statics renames apart from the first. */
let shadowed_foo = "type Foo = Int in type Foo = Foo(Int) + Bar in let v : Foo = Foo(3) in v";

let tests = (
  "CursorInspector",
  [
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
            | InfoTyp({message: Some(TypOk(TypeAlias(name, _))), _}) =>
              String.equal(TyVar.written(name), "U")
            | _ => false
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
            | InfoTyp({message: Some(TypOk(TypeAlias(name, _))), _}) =>
              String.equal(TyVar.written(name), "U")
            | _ => false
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
            | InfoTyp({message: Some(TypOk(TypeAlias(name, _))), _}) =>
              String.equal(TyVar.written(name), "U")
            | _ => false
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
          | InfoTyp({message: Some(TypOk(Variant("Foo", _))), _}) => true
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
          | InfoTPat({warnings: [_, ..._], _}) => true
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
            | InfoTyp({message: Some(TypOk(TypeAlias(_))), _}) => true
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
            | InfoTPat({message: Some(TPatOk(Alias("T", _))), _}) => true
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
      "a long expansion is laid out over several lines in the panel",
      `Quick,
      () => {
        /* at the default 10px columns, 480px is 37 columns and 1100px is
           99, both above the panel's 30-column floor */
        let broken = px =>
          Web.CursorInspector.expanded_view(
            ~globals=panel_globals(~expanded=true, ~window_width=px, ()),
            caret_on(Some(alias_use(long_shape, "P"))),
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
      "the bar's toggle is the inspector's last child, and nowhere else",
      `Quick,
      () => {
        let toggles = view => List.length(with_class("ci-expand", view));
        let last_is_toggle = view =>
          switch (
            H.select_first_exn(
              H.unsafe_convert_exn(view),
              ~selector="#cursor-inspector",
            )
          ) {
          | Element({children, _}) =>
            switch (List.last(children)) {
            | Some(last) => H.has_class(last, ~cls="ci-expand")
            | None => false
            }
          | Text(_)
          | Widget => false
          };
        let bar = info =>
          Web.CursorInspector.view(
            ~globals=panel_globals(~expanded=false, ()),
            caret_on(info),
          );
        let exp = (code, ~f) =>
          Some(
            find(infos(code), ~f=info =>
              switch (info) {
              | InfoExp(_) => f(info)
              | _ => false
              }
            ),
          );
        List.iter(
          [
            ("nothing inspected", None),
            ("a typed term", exp("1", ~f=_ => true)),
            ("a hole", exp("?", ~f=_ => true)),
            (
              "an error with two types",
              exp("let x : Bool = 1 in x", ~f=Info.is_error),
            ),
          ],
          ~f=((what, info)) => {
            check(int, what ++ ": one toggle", 1, toggles(bar(info)));
            check(bool, what ++ ": last", true, last_is_toggle(bar(info)));
          },
        );
        switch (alias_use(long_shape, "P")) {
        | InfoTyp({cls, marks, message, ctx, warnings, _}) =>
          check(
            int,
            "a type drawn on its own, as the problems sidebar does",
            0,
            toggles(
              Web.CursorInspector.typ_view(
                ~globals=panel_globals(~expanded=false, ()),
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
      "a long type the panel shows is laid out over several lines",
      `Quick,
      () => {
        /* the definition printed beside an alias's binder: a type the
           panel draws itself, not an alias expansion under one */
        let long_def = "type R = (first = String, age = Int, last = String, shape = (Float, Float, Float)) in 1";
        let binder_info =
          find(infos(long_def), ~f=info =>
            switch (info) {
            | InfoTPat({message: Some(TPatOk(Alias("R", _))), _}) => true
            | _ => false
            }
          );
        let broken =
          Web.CursorInspector.expanded_view(
            ~globals=panel_globals(~expanded=true, ~window_width=480, ()),
            caret_on(Some(binder_info)),
          )
          |> with_class("code-box-container")
          |> List.hd_exn
          |> raw_text
          |> String.strip
          |> String.mem(_, '\n');
        check(bool, "the definition is broken over lines", true, broken);
      },
    ),
    test_case(
      "an alias's expansion links and tags its type variables as the type does",
      `Quick,
      () => {
        /* U stands for [T] with the outer T, which the inner alias T
           shadows where U is used: the expansion must say so */
        let code = "typfun T -> (type U = [T] in type T = Bool in let u : U = [] in u)";
        let tags =
          Web.CursorInspector.expanded_view(
            ~globals=panel_globals(~expanded=true, ()),
            caret_on(Some(alias_use(code, "U"))),
          )
          |> with_class("ci-alias-expansion")
          |> List.concat_map(~f=with_class_in("binder-tag"));
        check(int, "the shadowed T is tagged", 1, List.length(tags));
      },
    ),
    test_case(
      "a recursive alias's binder shows no expansion of its own name",
      `Quick,
      () => {
        let binder_info =
          find(infos("type Tree = Leaf + Node(Tree, Tree) in 0"), ~f=info =>
            switch (info) {
            | InfoTPat({message: Some(TPatOk(Alias("Tree", _))), _}) =>
              true
            | _ => false
            }
          );
        let panel =
          Web.CursorInspector.expanded_view(
            ~globals=panel_globals(~expanded=true, ()),
            caret_on(Some(binder_info)),
          );
        check(
          int,
          "no expansion",
          0,
          List.length(with_class("ci-alias-expansion", panel)),
        );
        check(
          bool,
          "no hole",
          false,
          String.mem(raw_text(H.unsafe_convert_exn(panel)), '?'),
        );
      },
    ),
    test_case(
      "an alias's definition in the panel names the types it was written with",
      `Quick,
      () => {
        /* U's T is the second T: the definition must not read as the
           first, shadowed one */
        let code = "type T = Int in type T = Bool in type U = [T] in 0";
        let binder_info =
          find(infos(code), ~f=info =>
            switch (info) {
            | InfoTPat({message: Some(TPatOk(Alias("U", _))), _}) => true
            | _ => false
            }
          );
        check(
          int,
          "no shadow tag",
          0,
          List.length(
            with_class(
              "binder-tag",
              Web.CursorInspector.expanded_view(
                ~globals=panel_globals(~expanded=true, ()),
                caret_on(Some(binder_info)),
              ),
            ),
          ),
        );
      },
    ),
    test_case(
      "only the panel's own draw expands aliases",
      `Quick,
      () => {
        let globals = panel_globals(~expanded=true, ());
        let expansions = view =>
          List.length(with_class("ci-alias-expansion", view));
        let panel = () =>
          Web.CursorInspector.expanded_view(
            ~globals,
            caret_on(Some(alias_use(long_shape, "P"))),
          );
        check(int, "the panel", 1, expansions(panel()));
        /* each draw has its own record of what it has shown */
        check(int, "the panel drawn again", 1, expansions(panel()));
        switch (alias_use(long_shape, "P")) {
        | InfoTyp({cls, marks, message, ctx, warnings, _}) =>
          check(
            int,
            "a type drawn on its own while the panel is open",
            0,
            expansions(
              Web.CursorInspector.typ_view(
                ~globals,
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
      "with the panel open, a type drawn elsewhere stays on one line",
      `Quick,
      () => {
        /* as the problems sidebar draws: the panel's layout and an
           alias's definition are the panel's own */
        let globals = panel_globals(~expanded=true, ~window_width=480, ());
        let infos =
          infos(
            "type R = (first = String, age = Int, last = String, shape = (Float, Float, Float)) in let r : R = ? in r",
          );
        let one_line = view =>
          !
            String.mem(
              String.strip(raw_text(H.unsafe_convert_exn(view))),
              '\n',
            );
        switch (
          find(infos, ~f=info =>
            switch (info) {
            | InfoTPat({message: Some(TPatOk(Alias("R", _))), _}) => true
            | _ => false
            }
          )
        ) {
        | InfoTPat({cls, marks, message, ctx, warnings, _}) as info =>
          let view =
            Web.CursorInspector.tpat_view(
              ~globals,
              ~ctx,
              cls,
              ~marks,
              ~message,
              ~warnings,
            );
          check(bool, "the binder: one line", true, one_line(view));
          check(
            bool,
            "the binder: no definition",
            false,
            String.mem(raw_text(H.unsafe_convert_exn(view)), '='),
          );
          /* the panel itself does show it */
          check(
            bool,
            "the panel shows the definition",
            true,
            String.mem(
              raw_text(
                H.unsafe_convert_exn(
                  Web.CursorInspector.expanded_view(
                    ~globals,
                    caret_on(Some(info)),
                  ),
                ),
              ),
              '=',
            ),
          );
        | _ => fail("expected a type binder")
        };
        switch (alias_use_in(infos, "R")) {
        | InfoTyp({cls, marks, message, ctx, warnings, _}) =>
          check(
            bool,
            "a type: one line",
            true,
            one_line(
              Web.CursorInspector.typ_view(
                ~globals,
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
  ],
);
