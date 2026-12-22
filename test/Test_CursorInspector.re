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

let make_globals = () => {
  let injected = ref([]);
  let globals =
    Web.Globals.Model.{
      ...init(~settings=Web.Settings.Model.init, ()),
      inject_global: action => {
        injected := [action, ...injected^];
        Ui_effect.Ignore;
      },
    };
  (globals, injected);
};

let tokens_of_node =
    (~injected: ref(list(Web.Globals.Update.t)), node: H.t): list(token) => {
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
  go(~jumps_to=None, node);
};

/* The tokens of the inspector's view of [info], in order. A link's target
   is read by clicking it, and the click must go no further than the link:
   the view is also shown inside things that are themselves clicked. */
let inspect = (info: Info.t): list(token) => {
  let (globals, injected) = make_globals();
  let view =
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
    | InfoExp({ cls, message, _ } as ie) =>
      Web.CursorInspector.exp_view(~globals, cls, message, ie)
    | InfoPat({ cls, message, _ } as ip) =>
      Web.CursorInspector.pat_view(~globals, cls, message, ip)
    | InfoDrv(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoMPat(_)
    | Secondary(_) =>
      fail("the inspector view only supports exp, pat, typ, and tpat infos")
    };
  tokens_of_node(~injected, H.unsafe_convert_exn(view));
};

/* Each entry rendered by ContextInspector for [ctx] (abbreviating types
   against [~scope_ctx] when given), as (name, sep, tokens), where [sep]
   is ":" for value/constructor entries and "::" for type aliases. */
let inspect_ctx =
    (~scope_ctx: option(Ctx.t)=?, ctx: Ctx.t)
    : list((string, string, list(token))) => {
  let (globals, injected) = make_globals();
  let view = Web.ContextInspector.ctx_view(~globals, ~scope_ctx?, ctx);
  switch (H.unsafe_convert_exn(view)) {
  | Element({ children, _ }) =>
    List.filter_map(children, ~f=entry =>
      switch (entry) {
      | H.Element({ children: [name_node, sep_node, type_node], _ })
          when H.has_class(entry, ~cls="context-entry") =>
        Some((
          String.strip(H.inner_text(name_node)),
          String.strip(H.inner_text(sep_node)),
          tokens_of_node(~injected, type_node),
        ))
      | _ => None
      }
    )
  | _ => fail("expected context-inspector root element")
  };
};

let inspect_context = (info: Info.t): list((string, string, list(token))) =>
  inspect_ctx(Info.ctx_of(info));

let context_entry =
    (~sep=":", entries: list((string, string, list(token))), name: string)
    : list(token) =>
  switch (
    List.find(entries, ~f=((n, s, _)) =>
      String.equal(n, name) && String.equal(s, sep)
    )
  ) {
  | Some((_, _, tokens)) => tokens
  | None => failf("missing context inspector entry %S (%s)", name, sep)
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

/* The texts of the tokens rendered in the inspector's view of [info]. */
let token_texts = (info: Info.t): list(string) =>
  List.map(inspect(info), ~f=t => t.text);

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
    test_case(
      "hole with anonymous rec expected type prints the full rec", `Quick, () =>
      check(
        list(string),
        "tokens on ?",
        ["rec", "A", "->", "(", "Int", ",", "A", ")"],
        find(infos("let p : rec A -> (Int, A) = ? in p"), ~f=info =>
          switch (info) {
          | InfoExp({ user_term: { term: EmptyHole, _ }, _ }) => true
          | _ => false
          }
        )
        |> token_texts,
      )
    ),
    test_case(
      "constructor of in-scope recursive alias abbreviates to linked alias",
      `Quick,
      () => {
        let infos = infos("type List = + Nil + Cons(Int, List) in Cons");
        let list_binder = binder(infos, "List", ~shadows=false);
        let cons_tokens =
          find(infos, ~f=info =>
            switch (info) {
            | InfoExp({ user_term: { term: Constructor("Cons", _), _ }, _ }) =>
              true
            | _ => false
            }
          )
          |> inspect;
        check(
          list(string),
          "Cons tokens",
          ["(", "Int", ",", "List", ")", "->", "List"],
          List.map(cons_tokens, ~f=t => t.text),
        );
        let list_tokens =
          List.filter(cons_tokens, ~f=t => String.equal(t.text, "List"));
        check(
          list(token),
          "both List tokens link to the alias",
          [
            {
              text: "List",
              jumps_to: Some(list_binder),
              tag: None,
            },
            {
              text: "List",
              jumps_to: Some(list_binder),
              tag: None,
            },
          ],
          list_tokens,
        );
      },
    ),
    test_case(
      "recursive alias definition still expands its outermost rec",
      `Quick,
      () => {
        let expected = [
          "List",
          "rec",
          "List",
          "->",
          "(",
          "+",
          "Nil",
          "+",
          "Cons",
          "(",
          "Int",
          ",",
          "List",
          ")",
          ")",
        ];
        let alias_views =
          infos(
            "type List = + Nil + Cons(Int, List) in let t : List = Nil in t",
          )
          |> List.filter(~f=(info: Info.t) =>
               switch (info) {
               | InfoTyp({ message: Some(TypOk(TypeAlias(_))), _ }) => true
               | _ => false
               }
             )
          |> List.map(~f=token_texts);
        check(
          list(list(string)),
          "TypeAlias tokens (in definition and annotation)",
          [expected, expected],
          alias_views,
        );
      },
    ),
    test_case(
      "out-of-scope recursive alias prints in full on x and [x]",
      `Quick,
      () => {
        let infos =
          infos(
            "let x = (type List = + Nil + Cons(Int, List) in Cons(1, Nil)) in [x]",
          );
        let full_rec = [
          "rec",
          "List",
          "->",
          "(",
          "+",
          "Nil",
          "+",
          "Cons",
          "(",
          "Int",
          ",",
          "List",
          ")",
          ")",
        ];
        check(
          list(string),
          "tokens on x",
          full_rec,
          find(infos, ~f=info =>
            switch (info) {
            | InfoExp({ user_term: { term: Var("x"), _ }, _ }) => true
            | _ => false
            }
          )
          |> token_texts,
        );
        check(
          list(string),
          "tokens on [x]",
          ["["] @ full_rec @ ["]"],
          find(infos, ~f=info =>
            switch (info) {
            | InfoExp({ user_term: { term: ListLit(_), _ }, _ }) => true
            | _ => false
            }
          )
          |> token_texts,
        );
      },
    ),
    test_case(
      "two hand-written rec T types with same binder name both print in full",
      `Quick,
      () =>
      check(
        list(string),
        "tokens on ?",
        [
          "(",
          "(",
          "rec",
          "T",
          "->",
          "(",
          "Int",
          ",",
          "T",
          ")",
          ")",
          ",",
          "(",
          "rec",
          "T",
          "->",
          "(",
          "Bool",
          ",",
          "T",
          ")",
          ")",
          ")",
        ],
        find(
          infos("let p : (rec T -> (Int, T), rec T -> (Bool, T)) = ? in p"),
          ~f=info =>
          switch (info) {
          | InfoExp({ user_term: { term: EmptyHole, _ }, _ }) => true
          | _ => false
          }
        )
        |> token_texts,
      )
    ),
    test_case(
      "shadowed recursive alias in scope abbreviates with tag and link",
      `Quick,
      () => {
        let infos =
          infos(
            "type List = + Nil + Cons(Int, List) in let c = Cons in type List = Int in c",
          );
        let first_list = binder(infos, "List", ~shadows=false);
        let c_tokens =
          find(infos, ~f=info =>
            switch (info) {
            | InfoExp({ user_term: { term: Var("c"), _ }, _ }) => true
            | _ => false
            }
          )
          |> inspect;
        let list_tokens =
          List.filter(c_tokens, ~f=t => String.equal(t.text, "List"));
        check(
          list(token),
          "both List tokens are tagged and jump to the outer List",
          [
            {
              text: "List",
              jumps_to: Some(first_list),
              tag: Some(Id.str3(first_list)),
            },
            {
              text: "List",
              jumps_to: Some(first_list),
              tag: Some(Id.str3(first_list)),
            },
          ],
          list_tokens,
        );
      },
    ),
  ],
);

let context_tests = (
  "ContextInspector",
  [
    test_case(
      "abbreviates in-scope recursive alias in constructors and variables while keeping alias definition expanded",
      `Quick,
      () => {
        let infos =
          infos(
            "type List = + Nil + Cons(Int, List) in let xs = Cons(1, Nil) in xs",
          );
        let list_binder = binder(infos, "List", ~shadows=false);
        let entries =
          find(infos, ~f=info =>
            switch (info) {
            | InfoExp({ user_term: { term: Var("xs"), _ }, _ }) => true
            | _ => false
            }
          )
          |> inspect_context;
        let cons_tokens = context_entry(entries, "Cons");
        check(
          list(string),
          "Cons type",
          ["(", "Int", ",", "List", ")", "->", "List"],
          List.map(cons_tokens, ~f=t => t.text),
        );
        check(
          list(token),
          "Cons List tokens link to List binder",
          [
            {
              text: "List",
              jumps_to: Some(list_binder),
              tag: None,
            },
            {
              text: "List",
              jumps_to: Some(list_binder),
              tag: None,
            },
          ],
          List.filter(cons_tokens, ~f=t => String.equal(t.text, "List")),
        );
        check(
          list(token),
          "Nil type",
          [
            {
              text: "List",
              jumps_to: Some(list_binder),
              tag: None,
            },
          ],
          context_entry(entries, "Nil"),
        );
        check(
          list(token),
          "xs type",
          [
            {
              text: "List",
              jumps_to: Some(list_binder),
              tag: None,
            },
          ],
          context_entry(entries, "xs"),
        );
        check(
          list(string),
          "List definition keeps outermost rec",
          [
            "rec",
            "List",
            "->",
            "(",
            "+",
            "Nil",
            "+",
            "Cons",
            "(",
            "Int",
            ",",
            "List",
            ")",
            ")",
          ],
          List.map(context_entry(~sep="::", entries, "List"), ~f=t => t.text),
        );
      },
    ),
    test_case(
      "alias definition keeps its own outer rec while abbreviating inner in-scope recursive aliases",
      `Quick,
      () => {
        let infos =
          infos(
            "type List = + Nil + Cons(Int, List) in type Tree = + Leaf + Node(List, Tree) in Leaf",
          );
        let list_binder = binder(infos, "List", ~shadows=false);
        let entries =
          find(infos, ~f=info =>
            switch (info) {
            | InfoExp({ user_term: { term: Constructor("Leaf", _), _ }, _ }) =>
              true
            | _ => false
            }
          )
          |> inspect_context;
        let tree_tokens = context_entry(~sep="::", entries, "Tree");
        check(
          list(string),
          "Tree definition",
          [
            "rec",
            "Tree",
            "->",
            "(",
            "+",
            "Leaf",
            "+",
            "Node",
            "(",
            "List",
            ",",
            "Tree",
            ")",
            ")",
          ],
          List.map(tree_tokens, ~f=t => t.text),
        );
        check(
          list(token),
          "inner List inside Tree definition links to List binder",
          [
            {
              text: "List",
              jumps_to: Some(list_binder),
              tag: None,
            },
          ],
          List.filter(tree_tokens, ~f=t => String.equal(t.text, "List")),
        );
        check(
          list(string),
          "Node constructor",
          ["(", "List", ",", "Tree", ")", "->", "Tree"],
          List.map(context_entry(entries, "Node"), ~f=t => t.text),
        );
      },
    ),
    test_case(
      "out-of-scope recursive alias prints in full in context inspector",
      `Quick,
      () => {
        let entries =
          find(
            infos(
              "let x = (type List = + Nil + Cons(Int, List) in Cons(1, Nil)) in x",
            ),
            ~f=info =>
            switch (info) {
            | InfoExp({ user_term: { term: Var("x"), _ }, _ }) => true
            | _ => false
            }
          )
          |> inspect_context;
        check(
          list(string),
          "x type prints full rec",
          [
            "rec",
            "List",
            "->",
            "(",
            "+",
            "Nil",
            "+",
            "Cons",
            "(",
            "Int",
            ",",
            "List",
            ")",
            ")",
          ],
          List.map(context_entry(entries, "x"), ~f=t => t.text),
        );
      },
    ),
    test_case(
      "shadowed recursive alias is tagged and linked in context inspector",
      `Quick,
      () => {
        let infos =
          infos(
            "type List = + Nil + Cons(Int, List) in case Cons(1, Nil) | Cons(_, x) => type List = Int in x end",
          );
        let first_list = binder(infos, "List", ~shadows=false);
        let entries =
          find(infos, ~f=info =>
            switch (info) {
            | InfoExp({ user_term: { term: Var("x"), _ }, _ }) => true
            | _ => false
            }
          )
          |> inspect_context;
        check(
          list(token),
          "x type shows tagged outer List",
          [
            {
              text: "List",
              jumps_to: Some(first_list),
              tag: Some(Id.str3(first_list)),
            },
          ],
          context_entry(entries, "x"),
        );
      },
    ),
    test_case(
      "ctx_view uses scope_ctx to abbreviate recursive aliases omitted from a suffix context",
      `Quick,
      () => {
        /* Mirrors CodeExerciseMode: prelude binds List, suffix binds only xs.
           xs is annotated with the unrolled type, since an unannotated
           `Cons(1, Nil)` is typed by the alias name. */
        let infos =
          infos(
            "type List = + Nil + Cons(Int, List) in let xs : rec List -> + Nil + Cons(Int, List) = Cons(1, Nil) in xs",
          );
        let list_binder = binder(infos, "List", ~shadows=false);
        let prelude_ctx =
          find(infos, ~f=info =>
            switch (info) {
            | InfoExp({ user_term: { term: Constructor("Cons", _), _ }, _ }) =>
              true
            | _ => false
            }
          )
          |> Info.ctx_of;
        let full_ctx =
          find(infos, ~f=info =>
            switch (info) {
            | InfoExp({ user_term: { term: Var("xs"), _ }, _ }) => true
            | _ => false
            }
          )
          |> Info.ctx_of;
        let suffix_ctx =
          switch (Ctx.subtract_prefix(full_ctx, prelude_ctx)) {
          | Some(ctx) => ctx
          | None => fail("expected prelude_ctx to be a prefix of full_ctx")
          };
        let without_scope = inspect_ctx(suffix_ctx);
        check(
          list(string),
          "without scope_ctx, xs prints full rec",
          [
            "rec",
            "List",
            "->",
            "(",
            "+",
            "Nil",
            "+",
            "Cons",
            "(",
            "Int",
            ",",
            "List",
            ")",
            ")",
          ],
          List.map(context_entry(without_scope, "xs"), ~f=t => t.text),
        );
        let with_scope = inspect_ctx(~scope_ctx=full_ctx, suffix_ctx);
        check(
          list(string),
          "only suffix entries are shown",
          ["xs"],
          List.map(with_scope, ~f=((name, _, _)) => name),
        );
        check(
          list(token),
          "with scope_ctx, xs abbreviates to List and links to prelude binder",
          [
            {
              text: "List",
              jumps_to: Some(list_binder),
              tag: None,
            },
          ],
          context_entry(with_scope, "xs"),
        );
      },
    ),
  ],
);
