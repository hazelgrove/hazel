/* The cursor inspector as rendered: which names it shows as links to their
   binding, and where those links go. */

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
  let definition = (source: H.t): option(Id.t) => {
    injected := [];
    let callback =
      Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.wrap_callback(() => ()));
    H.trigger(
      source,
      ~event_name="oncontextmenu",
      ~extra_fields=[
        ("clientX", Js_of_ocaml.Js.Unsafe.inject(0)),
        ("clientY", Js_of_ocaml.Js.Unsafe.inject(0)),
        ("stopPropagation", callback),
        ("preventDefault", callback),
      ],
    );
    switch (injected^) {
    | [OpenTypeSourceMenu(_, _, _, site, _)] => site
    | _ => fail("a type source opens its menu")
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
          ? Some(jumps_to(node))
          : H.has_class(node, ~cls="type-source")
              ? Option.first_some(definition(node), link) : link;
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
    | InfoTPat({message: Some(TPatOk(Var(n))), ctx, _})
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

/* A second `Foo` alias, which statics renames apart from the first. */
let shadowed_foo = "type Foo = Int in type Foo = Foo(Int) + Bar in let v : Foo = Foo(3) in v";

let recording = (~inert=false, injected) =>
  Web.Globals.Model.{
    ...init(~settings=Web.Settings.Model.init, ()),
    inert_type_sources: inert,
    inject_global: action => {
      injected := [action, ...injected^];
      Ui_effect.Ignore;
    },
  };

let rec with_class = (cls: string, node: H.t): list(H.t) =>
  switch (node) {
  | Text(_)
  | Widget => []
  | Element({children, _}) =>
    (H.has_class(node, ~cls) ? [node] : [])
    @ List.concat_map(children, ~f=with_class(cls))
  };

let sources_shown = (view: Virtual_dom.Vdom.Node.t): list(H.t) =>
  with_class("type-source", H.unsafe_convert_exn(view));

let right_click = (injected, node: H.t) => {
  injected := [];
  let callback =
    Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.wrap_callback(() => ()));
  H.trigger(
    node,
    ~event_name="oncontextmenu",
    ~extra_fields=[
      ("clientX", Js_of_ocaml.Js.Unsafe.inject(0)),
      ("clientY", Js_of_ocaml.Js.Unsafe.inject(0)),
      ("stopPropagation", callback),
      ("preventDefault", callback),
    ],
  );
  injected^;
};

let hole_ctx = (code: string): Ctx.t =>
  find(infos(code), ~f=info =>
    switch (info) {
    | InfoExp({user_term: {term: EmptyHole, _}, _}) => true
    | _ => false
    }
  )
  |> Info.ctx_of;

let var_entry = (ctx: Ctx.t, name: string): Ctx.entry =>
  switch (Ctx.lookup_var(ctx, name)) {
  | Some(entry) => VarEntry(entry)
  | None => failf("%s is in scope", name)
  };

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
      "a context entry's type opens the menu from its own binder",
      `Quick,
      () => {
        let injected = ref([]);
        let ctx = hole_ctx("let x = 1 in ?");
        let entry = var_entry(ctx, "x");
        let view =
          Web.ContextInspector.context_entry_view(
            ~globals=recording(injected),
            ~ctx,
            entry,
          );
        switch (sources_shown(view)) {
        | [source, ..._] =>
          switch (right_click(injected, source)) {
          | [OpenTypeSourceMenu(_, _, _, _, Some(binder))] =>
            check(bool, "binder", true, Id.equal(binder, Ctx.get_id(entry)))
          | _ => fail("the menu opens from the entry's binder")
          }
        | [] => fail("the entry's type has a source")
        };
      },
    ),
    test_case(
      "an alias in the context shows its definition's sources",
      `Quick,
      () => {
        let ctx = hole_ctx("type T = Int in ?");
        let entry =
          List.find_exn(ctx.entries, ~f=entry =>
            switch (entry) {
            | TVarEntry(_) => true
            | VarEntry(_)
            | ConstructorEntry(_)
            | LivelitEntry(_) => false
            }
          );
        check(
          bool,
          "sourced",
          false,
          Web.ContextInspector.context_entry_view(
            ~globals=recording(ref([])),
            ~ctx,
            entry,
          )
          |> sources_shown
          |> List.is_empty,
        );
      },
    ),
    test_case(
      "inert views show no type sources",
      `Quick,
      () => {
        let ctx = hole_ctx("let x = 1 in ?");
        check(
          int,
          "context",
          0,
          Web.ContextInspector.ctx_view(
            ~globals=recording(~inert=true, ref([])),
            ctx,
          )
          |> sources_shown
          |> List.length,
        );
        let problem =
          find(infos("1 + true"), ~f=info =>
            switch (info) {
            | InfoExp({user_term: {term: Atom(Bool(_)), _}, _}) => true
            | _ => false
            }
          );
        check(
          int,
          "problem",
          0,
          Web.ProblemSidebar.problem_status_view(
            ~globals=recording(ref([])),
            problem,
          )
          |> sources_shown
          |> List.length,
        );
      },
    ),
  ],
);
