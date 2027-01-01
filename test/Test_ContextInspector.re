/* The context panel shows the visible bindings in order. Clicking a row
   visits its binding site. The law draws variables, the examples cover aliases. */

open Alcotest;
open Language;
open Test_Statics_Prelude;

/* As in Test_Statics_Prelude, but read at once: the tests are of what is
   shown of a program. */
let parse_exp = AtOnce.exp;
module H = Virtual_dom_test_helpers.Node_helpers;

let globals = Web.Globals.Model.init(~settings=Web.Settings.Model.init, ());

/* The text of [node], as the code view writes it: its text nodes in order,
   with no space added between them. */
let rec text = (node: H.t): string =>
  switch (node) {
  | Text(s) => s
  | Widget => ""
  | Element({ children, _ }) => String.concat(List.map(children, ~f=text))
  };

/* The text the context panel shows for [entry], alone in its context: its
   columns (name, separator, type), each trimmed, a space apart. */
let render = (entry: Ctx.entry): string =>
  switch (
    Web.ContextInspector.ctx_view(~globals, Ctx.of_entries([entry]))
    |> H.unsafe_convert_exn
  ) {
  | Element({ children: [Element({ children: columns, _ })], _ }) =>
    columns
    |> List.map(~f=column =>
         text(column)
         /* The code view ends a line with a zero-width space. */
         |> String.substr_replace_all(~pattern="\u{200B}", ~with_="")
         |> String.strip
       )
    |> String.concat(~sep=" ")
  /* Any other layout is not the one-entry panel under test. */
  | _ => fail("the context panel shows one entry")
  };

/* The alias entry [code] binds [name] to, as seen in any context. */
let alias_entry = (code: string, name: string): Ctx.tvar_entry =>
  Id.Map.fold(
    statics(parse_exp(code)),
    ~init=None,
    ~f=(~key as _, ~data as info, found) =>
    switch (found) {
    | Some(_) => found
    | None =>
      List.find_map(Info.ctx_of(info).entries, ~f=entry =>
        switch (entry) {
        | TVarEntry({ name: x, kind: Singleton(_), _ } as entry)
            when String.equal(TyVar.written(x), name) =>
          Some(entry)
        | TVarEntry(_)
        | VarEntry(_)
        | ConstructorEntry(_)
        | TheoremEntry(_)
        | LivelitEntry(_) => None
        }
      )
    }
  )
  |> Option.value_or_thunk(~default=() =>
       failf("no alias entry for %s", name)
     );

/* The entry statics gives the value [name] in [code] */
let value_entry = (code: string, name: string): Ctx.var_entry =>
  Id.Map.fold(
    statics(parse_exp(code)),
    ~init=None,
    ~f=(~key as _, ~data as info, found) =>
    Option.first_some(found, Ctx.lookup_var(Info.ctx_of(info), name))
  )
  |> Option.value_or_thunk(~default=() => failf("no value %s", name));

/* A recursive alias of two parameters: stored as
   `Rec(Tree, TypAbs((a, b), body))`. */
let tree = "type Tree(a, b) = + Leaf(a) + Node(b, Tree(a, b)) in 1";

/* A module exporting a family applied, applied in part, and recursive, and
   names for two of its types. */
let exporting = "module M = { type F(a) = + N + C(a); type I = F(Int); type P(a, b) = (a, b); type D = P(Int, _); type L(a) = + Nil + Cons(a, L(a)); type LI = L(Int) } in type T = M.I in type U = M.L in 1";

/* What the context panel shows for the type of each of [names], at the use of
   [at] in [code]. */
let types_at =
    (code: string, ~at: string, names: list(string)): list(string) => {
  let is_use = (info: Info.t) =>
    switch (info) {
    | InfoExp({ user_term: { term: Var(x), _ }, _ }) => String.equal(x, at)
    /* Every other info is of something that is no variable's use. */
    | _ => false
    };
  let info =
    Id.Map.fold(
      statics(parse_exp(code)), ~init=None, ~f=(~key as _, ~data, found) =>
      is_use(data) ? Some(data) : found
    )
    |> Option.value_or_thunk(~default=() => failf("no use of %s", at));
  let ctx = Info.ctx_of(info);
  /* The builtins, which are many, are the outermost, and are left out. */
  let builtins = List.length(Builtins.ctx_init(Some(Int)).entries);
  let own =
    Ctx.of_entries(
      ~use_mode=ctx.use_mode,
      List.take(ctx.entries, List.length(ctx.entries) - builtins),
    );
  let globals =
    Web.Globals.Model.init(
      ~settings={
        ...Web.Settings.Model.init,
        context_inspector: true,
      },
      (),
    );
  let shown =
    switch (
      Web.ContextInspector.view(
        ~globals,
        Info.map_ctx(_ => Some(own), info),
      )
      |> H.unsafe_convert_exn
    ) {
    | Element({ children, _ }) =>
      List.map(children, ~f=row =>
        text(row)
        |> String.substr_replace_all(~pattern="\u{200B}", ~with_="")
        |> String.strip
      )
    | Text(_)
    | Widget => fail("the context panel is an element")
    };
  List.map(names, ~f=name =>
    List.find(shown, ~f=String.is_prefix(~prefix=name))
    |> Option.value(~default="no row " ++ name)
  );
};

/* Each row with its tags without the start of an id, which differs by the run. */
let kinds_of_tag = List.map(~f=text_without_tag_ids);

/* The row gives the name and type of the binding a click jumps to. */
let rows = ctx => {
  let actions = ref([]);
  let globals =
    Web.Globals.Model.{
      ...globals,
      inject_global: action => {
        actions := [action, ...actions^];
        Ui_effect.Ignore;
      },
    };
  let panel =
    Web.ContextInspector.ctx_view(~globals, ctx) |> H.unsafe_convert_exn;
  H.select(panel, ~selector=".context-entry")
  |> List.map(~f=row => {
       actions := [];
       H.User_actions.click_on(row);
       switch (actions^) {
       | [Web.Globals.Action.JumpToTile(id)] => (
           Test_CursorInspector.squeeze(text(row)),
           id,
         )
       /* Any other action list violates the single-jump invariant. */
       | _ => fail("one jump from a context row")
       };
     });
};

/* Each visible binding occurs once in declaration order and goes to the
   same site as a use of the name. A dollar in a user name does not make it a stepper binding. */
let visible_bindings = (names, ctx) => {
  let expected =
    List.filter_map(
      names,
      ~f=((name, ty, id)) => {
        let binding = Ctx.lookup_var(ctx, name) |> Option.value_exn;
        Option.some_if(Id.equal(id, binding.id), (name ++ ":" ++ ty, id));
      },
    );
  List.equal(Poly.equal, expected, rows(ctx));
};

let context_law = {
  open QCheck.Gen;
  let names =
    list_size(0 -- 9, pair(Test_CtxIndex.gen_name, Test_CtxIndex.gen_atom));
  let shadowed = QuickAndSlow.aim(~minimum=1, "contexts with repeated names");
  let bind = ((name, atom)) => {
    let entry = Test_CtxIndex.var(~atom, name);
    ((name, Atom.show_cls(atom), Ctx.get_id(entry)), entry);
  };
  QuickAndSlow.law(
    ~quick=4,
    ~count=100,
    ~aims=[shadowed],
    "visible_bindings",
    QCheck.make(
      ~print=QCheck.Print.(list(pair(string, Atom.show_cls))),
      names,
    ),
    input => {
      if (List.contains_dup(List.map(input, ~f=fst), ~compare=String.compare)) {
        QuickAndSlow.reach(shadowed);
      };
      let (declared, entries) = List.map(input, ~f=bind) |> List.unzip;
      visible_bindings(
        declared,
        Test_CtxIndex.extend_all(Ctx.empty, entries),
      );
    },
  );
};

let tests = (
  "ContextInspector",
  context_law
  @ [
    test_case("built-in recursive aliases display as declarations", `Quick, () =>
      List.iter(
        [
          ("JSON", "JSON"),
          ("ColorValue", "ColorValue"),
          ("Html", "Html(m)"),
        ],
        ~f=((name, head)) => {
          let shown = render(TVarEntry(alias_entry("1", name)));
          check(
            bool,
            shown,
            true,
            String.is_prefix(shown, ~prefix="type " ++ head ++ " = + "),
          );
        },
      )
    ),
    test_case(
      "only the stepper's dollar names stay hidden",
      `Quick,
      () => {
        List.iter(
          ["$foo", "$e", "$v", "$Meta"],
          ~f=name => {
            let code = "let " ++ name ++ " = 1 in " ++ name ++ " + 1";
            check(
              list(string),
              code,
              [name ++ ":Int"],
              types_at(code, ~at=name, [name ++ ":"]),
            );
          },
        );
        let builtins = Builtins.ctx_init(Some(Int));
        let filtered = Ctx.filter_stepper_filter_variables(builtins);
        check(
          bool,
          "stepper type present",
          true,
          Option.is_some(Ctx.lookup_tvar_as_written(builtins, "$Meta")),
        );
        check(
          bool,
          "stepper type",
          true,
          Option.is_none(Ctx.lookup_tvar_as_written(filtered, "$Meta")),
        );
        List.iter(
          ["$e", "$v"],
          ~f=name => {
            check(
              bool,
              name,
              true,
              Option.is_some(Ctx.lookup_ctr(builtins, name)),
            );
            check(
              bool,
              name,
              true,
              Option.is_none(Ctx.lookup_ctr(filtered, name)),
            );
          },
        );
      },
    ),
    test_case(
      "a multi-binder recursive alias shows its head and its self-reference",
      `Quick,
      () => {
        let entry = alias_entry(tree, "Tree");
        check(
          string,
          "rendered entry",
          "type Tree(a, b) = + Leaf(a) + Node(b, Tree(a, b))",
          render(TVarEntry(entry)),
        );
      },
    ),
    test_case(
      "a recursive binder other than the alias's own is kept",
      `Quick,
      () => {
        let entry = alias_entry(tree, "Tree");
        /* The same definition under another name: its `Rec` binds `Tree`,
           not `Other`, so stripping it would leave `Tree` unbound. */
        let other = {
          ...entry,
          name: TyVar.of_written("Other"),
        };
        check(
          string,
          "rendered entry",
          "type Other = rec Tree -> abs a, b -> (+ Leaf(a) + Node(b, Tree(a, b)))",
          render(TVarEntry(other)),
        );
      },
    ),
    test_case(
      "a recursive binder of the alias's name but another binding is kept",
      `Quick,
      () => {
        let entry = alias_entry(tree, "Tree");
        let other = {
          ...entry,
          id: Util.Id.mk(),
        };
        check(
          string,
          "rendered entry",
          "type Tree = rec Tree -> abs a, b -> (+ Leaf(a) + Node(b, Tree(a, b)))",
          render(TVarEntry(other)),
        );
      },
    ),
    test_case(
      "a module's types show with their type functions applied",
      `Quick,
      () => {
        let shows = (name, expected) =>
          check(
            string,
            name,
            expected,
            render(TVarEntry(alias_entry(exporting, name))),
          );
        check(
          string,
          "M",
          "M : { type F = abs a -> (+ N + C(a)); type I = F(Int); type P = abs a, b -> (a, b); type D = P(Int, _); type L = rec L -> abs a -> (+ Nil + Cons(a, L(a))); type LI = L(Int) }",
          render(VarEntry(value_entry(exporting, "M"))),
        );
        /* Applying them expands no name. */
        shows("T", "type T = M.I");
        shows("U", "type U = M.L");
      },
    ),
    test_case(
      "binders written in parentheses are shown in one pair",
      `Quick,
      () => {
        let shows = (code, expected) =>
          check(
            string,
            code,
            expected,
            render(TVarEntry(alias_entry(code, "P"))),
          );
        shows("type P = abs (a, b) -> (a, b) in 1", "type P(a, b) = (a, b)");
        shows("type P = abs a, b -> (a, b) in 1", "type P(a, b) = (a, b)");
        shows("type P = abs (a) -> [a] in 1", "type P(a) = [a]");
      },
    ),
    test_case(
      "a variable that the definition calls otherwise shows that name",
      `Quick,
      () =>
      check(
        string,
        "rendered entry",
        "a :: called b",
        render(
          TVarEntry({
            name: TyVar.of_written("a"),
            in_term: TyVar.of_written("a"),
            id: Util.Id.mk(),
            written_at: IdTagged.place_of_id(Util.Id.mk()),
            kind: Called("b"),
            typ_kind: Unknown,
          }),
        ),
      )
    ),
    test_case(
      "abstract type-level functions show their arrow kind",
      `Quick,
      () => {
        let abstract_entry = (code: string, name: string): Ctx.tvar_entry =>
          Id.Map.fold(
            statics(parse_exp(code)),
            ~init=None,
            ~f=(~key as _, ~data as info, found) =>
            switch (found) {
            | Some(_) => found
            | None =>
              List.find_map(Info.ctx_of(info).entries, ~f=entry =>
                switch (entry) {
                | TVarEntry({ name: x, kind: Abstract, _ } as entry)
                    when String.equal(TyVar.written(x), name) =>
                  Some(entry)
                | TVarEntry(_)
                | VarEntry(_)
                | ConstructorEntry(_)
                | TheoremEntry(_)
                | LivelitEntry(_) => None
                }
              )
            }
          )
          |> Option.value_or_thunk(~default=() =>
               failf("no abstract entry for %s", name)
             );
        check(
          string,
          "Pair inside its own RHS",
          "Pair :: (Type, Type) -> Type",
          render(
            TVarEntry(
              abstract_entry("type Pair(a, b) = (a, b) in 1", "Pair"),
            ),
          ),
        );
        check(
          string,
          "RecF inside its own RHS",
          "RecF :: Type -> Type",
          render(
            TVarEntry(
              abstract_entry(
                "type RecF = rec R -> abs a -> + Leaf + Node(R(a)) in 1",
                "RecF",
              ),
            ),
          ),
        );
      },
    ),
    test_case(
      "a type variable whose name means another one here is tagged",
      `Quick,
      () => {
        let inner = "let g : poly c -> c -> c = typfun b -> fun z -> z in x in 1";
        check(
          list(string),
          "implicit and free variables",
          ["x:a", "y:b~", "z:b", "f:a' -> b' -> a'"],
          types_at(
            "let f : a -> b -> a = fun x -> fun y -> " ++ inner,
            ~at="z",
            ["x:", "y:", "z:", "f:"],
          )
          |> kinds_of_tag,
        );
        check(
          list(string),
          "a constructor's type, without the parameters that nobody wrote",
          [
            "Bad:err -> Res(err, ok)",
            "Good:ok -> Res(err, ok)",
            "Nope:Opt(a')",
          ],
          types_at(
            "type Res(err, ok) = + Bad(err) + Good(ok) in type Opt(a) = + Nope + Has(a) in type a = Int in let z = 1 in z",
            ~at="z",
            ["Bad:", "Good:", "Nope:"],
          )
          |> kinds_of_tag,
        );
        check(
          bool,
          "one that a written typfun binds",
          true,
          types_at(
            "let f : poly a, b -> a -> b -> a = typfun a, b -> fun x -> fun y -> "
            ++ inner,
            ~at="z",
            ["y:"],
          )
          |> List.for_all(~f=String.is_prefix(~prefix="y:b~")),
        );
        check(
          list(string),
          "but not an alias's parameter",
          ["type R(b)=+ C(b)", "y:b~"],
          types_at(
            "type R(b) = + C(b) in let f : a -> b -> a = fun x -> fun y -> "
            ++ inner,
            ~at="z",
            ["type R", "y:"],
          )
          |> kinds_of_tag,
        );
      },
    ),
    test_case(
      "two shadowed variables with the same name get distinct tags",
      `Slow,
      () => {
        let two =
          types_at(
            "let f : a -> Int = fun x -> let g : poly a -> (a, a -> Int) -> Int = fun (y, h) -> type a = Bool in let z = 1 in z in 1 in f",
            ~at="z",
            ["x:", "y:"],
          );
        check(
          list(string),
          "two of one name",
          ["x:a~", "y:a~"],
          kinds_of_tag(two),
        );
        check(
          bool,
          "with a tag each",
          false,
          two
          |> List.map(~f=String.drop_prefix(_, 2))
          |> List.contains_dup(~compare=String.compare),
        );
        List.iter(
          [
            "let f : a -> Int = fun x -> let g : poly a -> a -> Int = fun y -> type a = Bool in let z = 1 in z in 1 in f",
            /* One place for both, so each row by itself has the same tag. */
            "type P = poly a -> a -> Int in let f : P = fun x -> let g : P = fun y -> type a = Bool in let z = 1 in z in 1 in f",
          ],
          ~f=code => {
            let rows = types_at(code, ~at="z", ["x:", "y:"]);
            let types = List.map(rows, ~f=String.drop_prefix(_, 2));
            check(
              list(bool),
              "each has a tag: " ++ String.concat(~sep=", ", rows),
              [true, true],
              List.map2_exn(["x:a~", "y:a~"], rows, ~f=(prefix, row) =>
                String.is_prefix(row, ~prefix)
              ),
            );
            check(
              list(string),
              "no row looks like another: " ++ String.concat(~sep=", ", rows),
              [],
              List.find_all_dups(types, ~compare=String.compare),
            );
          },
        );
      },
    ),
  ],
);
