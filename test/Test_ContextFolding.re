/* Gamma as rendered: an entry too long for its line gets a toggle, and
   unfolded, shows its type whole, over several lines; a short one stays
   on its line. */

open Alcotest;
open Language;
module H = Virtual_dom_test_helpers.Node_helpers;
module CI = Test_InspectorPanel;

/* A short alias, then one (Shape) whose 62-column definition is too long
   for a line of Gamma, and too long for an unfolded entry's 60 columns */
let program = "type T = Int in " ++ CI.long_shape;

/* Gamma's context where the program uses P: T, Shape and P are in it */
let ctx = (): Ctx.t => Info.ctx_of(CI.alias_use(program, "P"));

let alias_entry = (ctx: Ctx.t, name: string): Ctx.entry =>
  List.find_exn(ctx.entries, ~f=entry =>
    switch (entry) {
    | TVarEntry({ name: x, _ }) => String.equal(TyVar.written(x), name)
    | VarEntry(_)
    | ConstructorEntry(_)
    | LivelitEntry(_)
    | TheoremEntry(_) => false
    }
  );

let key = (ctx: Ctx.t, name: string): string =>
  Web.ContextInspector.entry_key(alias_entry(ctx, name));

/* [text] without its whitespace, and without the zero-width spaces the
   code view draws after a line */
let compact = (text: string): string =>
  String.filter(text, ~f=c => !Char.is_whitespace(c))
  |> String.substr_replace_all(~pattern="\u{200B}", ~with_="");

/* Gamma's row for the alias [name], drawn with the entries [unfolded]
   unfolded, and the actions its clicks inject */
let row = (~unfolded: list(string), ctx: Ctx.t, name: string) => {
  let injected: ref(list(Web.Globals.Action.t)) = ref([]);
  let plain = CI.panel_globals(~expanded=false, ());
  let globals =
    Web.Globals.Model.{
      ...plain,
      live: {
        ...plain.live,
        context_unfolded: unfolded,
      },
      inject_global: action => {
        injected := [action, ...injected^];
        Ui_effect.Ignore;
      },
    };
  let row =
    Web.ContextInspector.ctx_view(~globals, ctx)
    |> CI.with_class("context-entry")
    |> List.find_exn(~f=row =>
         List.exists(H.select(row, ~selector=".name"), ~f=n =>
           String.equal(compact(CI.raw_text(n)), "type" ++ name)
         )
       );
  (row, injected);
};

let with_class = (cls: string, node: H.t): list(H.t) =>
  H.select(node, ~selector="." ++ cls);

let tests = (
  "ContextFolding",
  [
    test_case(
      "a long entry has a toggle, and folded, stays on one line",
      `Quick,
      () => {
        let ctx = ctx();
        let (shape, injected) = row(~unfolded=[], ctx, "Shape");
        let toggle =
          switch (with_class("unfold", shape)) {
          | [toggle] => toggle
          | found =>
            failf("expected one toggle, found %d", List.length(found))
          };
        check(bool, "a toggle", false, H.has_class(toggle, ~cls="none"));
        check(
          bool,
          "on one line",
          false,
          String.mem(String.strip(CI.raw_text(shape)), '\n'),
        );
        /* the toggle's click unfolds the entry, and goes no further: the
           row's own click jumps to the binding */
        let stopped = ref(false);
        H.User_actions.click_on(
          toggle,
          ~extra_event_fields=[
            (
              "stopPropagation",
              Js_of_ocaml.Js.Unsafe.inject(
                Js_of_ocaml.Js.wrap_callback(() => stopped := true),
              ),
            ),
          ],
        );
        check(bool, "the click stops at the toggle", true, stopped^);
        check(
          list(string),
          "unfolds Shape",
          [key(ctx, "Shape")],
          List.filter_map(injected^, ~f=action =>
            switch (action) {
            | ToggleContextUnfold(k) => Some(k)
            | _ => None
            }
          ),
        );
      },
    ),
    test_case(
      "an unfolded long entry shows its type whole, on several lines",
      `Quick,
      () => {
        let ctx = ctx();
        let (shape, _) =
          CI.at_window_width(1100, () =>
            row(~unfolded=[key(ctx, "Shape")], ctx, "Shape")
          );
        check(bool, "unfolded", true, H.has_class(shape, ~cls="unfolded"));
        let typ =
          switch (with_class("entry-typ", shape)) {
          | [typ] => CI.raw_text(typ)
          | found => failf("expected one type, found %d", List.length(found))
          };
        check(
          bool,
          "on several lines",
          true,
          String.mem(String.strip(typ), '\n'),
        );
        check(
          bool,
          "whole",
          true,
          List.for_all(
            ["Circle(Float)", "Rect(Float,Float)", "Tri(Float,Float,Float)"],
            ~f=substring =>
            String.is_substring(compact(typ), ~substring)
          ),
        );
      },
    ),
    test_case(
      "a short entry has no toggle and stays on one line",
      `Quick,
      () => {
        let ctx = ctx();
        /* even listed as unfolded: only a long entry unfolds */
        let (t, _) = row(~unfolded=[key(ctx, "T")], ctx, "T");
        check(bool, "not unfolded", false, H.has_class(t, ~cls="unfolded"));
        check(
          list(bool),
          "an empty toggle column",
          [true],
          List.map(with_class("unfold", t), ~f=H.has_class(~cls="none")),
        );
        check(
          bool,
          "on one line",
          false,
          String.mem(String.strip(CI.raw_text(t)), '\n'),
        );
        check(
          string,
          "its definition",
          "typeT=Int",
          compact(CI.raw_text(t)),
        );
      },
    ),
  ],
);
