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

/* The inspector's view of [info], or with [sidebar] the problem sidebar's,
   which reports what is clicked in it to [inject_global]. */
let view_of = (~sidebar=false, ~inject_global, info: Info.t): H.t => {
  let globals =
    Web.Globals.Model.{
      ...init(~settings=Web.Settings.Model.init, ()),
      inject_global,
    };
  H.unsafe_convert_exn(
    sidebar
      ? Web.ProblemSidebar.problem_status_view(~globals, info)
      : (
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
          Web.CursorInspector.exp_view(
            ~globals,
            ~show_type_colon=false,
            cls,
            message,
            ie,
          )
        | InfoMod({ cls, user_term, marks, ty, ctx, _ }) =>
          Web.CursorInspector.mod_view(
            ~globals,
            ~ctx,
            cls,
            ~user_term,
            ~marks,
            ~ty,
          )
        | InfoSig({ cls, marks, member, ctx, _ }) =>
          Web.CursorInspector.sig_view(~globals, ~ctx, cls, ~marks, ~member)
        | InfoPat(_)
        | InfoDrv(_)
        | InfoMPat(_)
        | Secondary(_) =>
          fail("the inspector's type views show types and binders")
        }
      ),
  );
};

/* The tokens of the inspector's view of [info], in order. A link's target
   is read by clicking it, and the click must go no further than the link:
   the view is also shown inside things that are themselves clicked. */
let inspect = (~sidebar=false, ~text_out=ref(""), info: Info.t): list(token) => {
  let injected = ref([]);
  let view =
    view_of(
      ~sidebar,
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
  text_out := H.inner_text(view);
  go(~jumps_to=None, view);
};

/* The id of the binder of type [name] that is bound where [name] already
   is, when [shadows], or where it is not. */
let binder = (infos: list(Info.t), name: string, ~shadows: bool): Id.t =>
  find(infos, ~f=info =>
    switch (info) {
    /* The branch's statics tells a binder with a definition apart as
       `Alias`, for the inspector's full view (#2674). */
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

/* A second `Foo` alias, which statics renames apart from the first. */
let shadowed_foo = "type Foo = Int in type Foo = Foo(Int) + Bar in let v : Foo = Foo(3) in v";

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
              inspector_text^,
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
    },
  );

let module_path_links =
  test_case(
    "shadowed paths link to two distinct module bindings",
    `Quick,
    () => {
      let all =
        infos(
          "module M = {type T = Int} in let x : M.T = 1 in module M = {type T = Bool} in (x : M.T)",
        );
      let roots =
        List.filter_map(all, ~f=info =>
          switch (info) {
          | InfoTyp({
              user_term: { term: Var(v), _ },
              expects: ProductExpected,
              _,
            })
              when String.equal(TyVar.written(v), "M") =>
            Info.get_binding_site(info)
          | _ => None
          }
        );
      let roots = List.dedup_and_sort(roots, ~compare=Id.compare);
      check(int, "two distinct source bindings", 2, List.length(roots));
      let error = find(all, ~f=info => !List.is_empty(Info.marks_of(info)));
      List.iter(
        [false, true],
        ~f=sidebar => {
          let names =
            List.filter(inspect(~sidebar, error), ~f=t =>
              String.equal(t.text, "M")
            );
          check(int, "both module roots are printed", 2, List.length(names));
          let sites =
            List.filter_map(names, ~f=t => t.jumps_to)
            |> List.dedup_and_sort(~compare=Id.compare);
          check(
            bool,
            "links resolve to the two source declarations",
            true,
            List.equal(Id.equal, roots, sites),
          );
          check(
            int,
            "only the outer binding needs a distinguishing tag",
            1,
            List.count(names, ~f=t => Option.is_some(t.tag)),
          );
        },
      );
    },
  );

let tests = (
  "CursorInspector",
  [module_path_links, module_member_views, ...module_diagnostic_tests]
  @ [
    /* A member mismatch beside missing members reads as ErrorPrint has
       it, joined by "; " (#2493/F37). Extra members are sealed away at a
       coercion site (modules II part 2), so they are not reported. */
    test_case(
      "a module's missing members are reported, its extra ones not",
      `Quick,
      () => {
        let module_info =
          find(
            infos(
              "let m : { let x : Int; let y : Int } = { let x = 1; let z = 2 } in m",
            ),
            ~f=info =>
            switch (info) {
            | InfoExp({ user_term: { term: Module(_), _ }, _ }) => true
            | _ => false
            }
          );
        List.iter(
          [false, true],
          ~f=sidebar => {
            let shown = ref("");
            ignore(inspect(~sidebar, ~text_out=shown, module_info));
            check(
              bool,
              (sidebar ? "sidebar: " : "inspector: ") ++ shown^,
              true,
              String.is_substring(shown^, ~substring="signature: y")
              && !String.is_substring(shown^, ~substring="does not declare"),
            );
          },
        );
      },
    ),
    test_case(
      "a module's member mismatch is reported without its extra members",
      `Quick,
      () => {
        let module_info =
          find(
            infos(
              "type T = + A(Int) in let m : { let x : Bool } = { let A(x) = A(1); let z = 2 } in m.x && true",
            ),
            ~f=info =>
            switch (info) {
            | InfoExp({ user_term: { term: Module(_), _ }, _ }) => true
            | _ => false
            }
          );
        List.iter(
          [false, true],
          ~f=sidebar => {
            let shown = ref("");
            ignore(inspect(~sidebar, ~text_out=shown, module_info));
            check(
              bool,
              (sidebar ? "sidebar: " : "inspector: ") ++ shown^,
              true,
              !String.is_substring(shown^, ~substring="does not declare")
              && String.is_substring(
                   shown^,
                   ~substring="inconsistent with expected type",
                 ),
            );
          },
        );
      },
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
  ],
);
