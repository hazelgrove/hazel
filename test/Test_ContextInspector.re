/* The context panel as rendered: how it shows a type alias entry. */

open Alcotest;
open Language;
open Test_Statics_Prelude;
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

/* The text the context panel shows for [entry] of [ctx], by default alone in it:
   its columns (name, separator, type), each trimmed, a space apart. */
let render = (~ctx: option(Ctx.t)=?, entry: Ctx.entry): string => {
  let ctx = Option.value(ctx, ~default=Ctx.of_entries([entry]));
  switch (
    Web.ContextInspector.context_entry_view(~globals, ~ctx, entry)
    |> H.unsafe_convert_exn
  ) {
  | Element({ children: columns, _ }) =>
    columns
    |> List.map(~f=column =>
         text(column)
         /* The code view ends a line with a zero-width space. */
         |> String.substr_replace_all(~pattern="\u{200B}", ~with_="")
         |> String.strip
       )
    |> String.concat(~sep=" ")
  | Text(_)
  | Widget => fail("the context panel shows an entry as an element")
  };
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
      List.find_map(Ctx.entries(Info.ctx_of(info)), ~f=entry =>
        switch (entry) {
        | TVarEntry({ name: x, kind: Singleton(_), _ } as entry)
            when String.equal(TyVar.written(x), name) =>
          Some(entry)
        | TVarEntry(_)
        | VarEntry(_)
        | ConstructorEntry(_)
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

let tests = (
  "ContextInspector",
  [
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
          "type Other = rec Tree -> (abs a, b -> (+ Leaf(a) + Node(b, Tree(a, b))))",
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
          "type Tree = rec Tree -> (abs a, b -> (+ Leaf(a) + Node(b, Tree(a, b))))",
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
          "M : { type F = abs a -> (+ N + C(a)); type I = F(Int); type P = abs a, b -> (a, b); type D = P(Int, _); type L = rec L -> (abs a -> (+ Nil + Cons(a, L(a)))); type LI = L(Int) }",
          render(VarEntry(value_entry(exporting, "M"))),
        );
        /* Applying them expands no name. */
        shows("T", "type T = M.I");
        shows("U", "type U = M.L");
      },
    ),
    test_case(
      "a name that means another type there has a tag",
      `Quick,
      () => {
        let shows = (code, name, expected) => {
          let (ctx, _) = Test_Statics_Naming.last(code);
          let entry =
            Ctx.lookup_var(ctx, name)
            |> Option.value_exn(~message="no value " ++ name);
          check(
            string,
            code,
            expected,
            Test_Statics_Naming.without_sites(
              render(~ctx, VarEntry(entry)),
            ),
          );
        };
        let stack = Test_Statics_Naming.hidden_start;
        shows(stack ++ "let s = A.start in let it = 1 in it", "s", "s : A.T");
        shows(
          stack ++ "let s = A.start in " ++ stack ++ "let it = 1 in it",
          "s",
          "s : A~.T",
        );
        shows(
          "typfun a -> fun (x : a) -> typfun a -> fun (y : a) -> let it = 1 in it",
          "x",
          "x : a~",
        );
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
  ],
);
