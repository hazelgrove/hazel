/* Gamma as rendered: an entry too long for its line gets a toggle, and
   unfolded, shows its type whole, over several lines; a short one stays
   on its line. Also: which entry a toggle unfolds, how wide an unfolded
   entry is laid out, the page's record of the unfolded entries, and the
   caches' bound. */

open Alcotest;
open Language;
module H = Virtual_dom_test_helpers.Node_helpers;
module CI = Test_CursorInspector;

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
    | LivelitEntry(_) => false
    }
  );

let key = (ctx: Ctx.t, name: string): string =>
  Web.ContextInspector.entry_key(~name, ~sep="::", alias_entry(ctx, name));

/* [text] without its whitespace, and without the zero-width spaces the
   code view draws after a line */
let compact = (text: string): string =>
  String.filter(text, ~f=c => !Char.is_whitespace(c))
  |> String.substr_replace_all(~pattern="\u{200B}", ~with_="");

/* Gamma's rows for [ctx], drawn with the entries [unfolded] unfolded and
   a code column [col_width] px wide, and the actions their clicks inject,
   latest first */
let rows = (~unfolded: list(string), ~col_width=10., ctx: Ctx.t) => {
  let injected: ref(list(Web.Globals.Action.t)) = ref([]);
  let globals =
    Web.Globals.Model.{
      ...CI.panel_globals(~expanded=false, ()),
      font_metrics:
        Web.FontMetrics.{
          row_height: 10.,
          col_width,
        },
      context_unfolded: unfolded,
      inject_global: action => {
        injected := [action, ...injected^];
        Ui_effect.Ignore;
      },
    };
  let rows =
    Web.ContextInspector.ctx_view(~globals, ctx)
    |> CI.with_class("context-entry");
  (rows, injected);
};

let with_class = (cls: string, node: H.t): list(H.t) =>
  H.select(node, ~selector="." ++ cls);

/* Gamma's row for the alias [name], and the actions its clicks inject */
let row = (~unfolded: list(string), ~col_width=?, ctx: Ctx.t, name: string) => {
  let (rows, injected) = rows(~unfolded, ~col_width?, ctx);
  let row =
    List.find_exn(rows, ~f=row =>
      List.exists(with_class("name", row), ~f=n =>
        String.equal(compact(CI.raw_text(n)), name)
      )
    );
  (row, injected);
};

/* Click [toggle]; whether the click stopped there, going no further */
let click = (toggle: H.t): bool => {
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
  stopped^;
};

/* The [actions] as text, latest first, to compare whole: an action that
   is not the toggle's then shows in the failure */
let shown = (actions: list(Web.Globals.Action.t)): list(string) =>
  List.map(actions, ~f=Web.Globals.Action.show);

let toggle_of = (key: string): string =>
  Web.Globals.Action.show(Web.Globals.Action.ToggleContextUnfold(key));

/* Shape's unfolded type as drawn, in a window [px] wide */
let unfolded_shape = (~col_width=?, px: int): string => {
  let ctx = ctx();
  let (shape, _) =
    CI.at_window_width(px, () =>
      row(~unfolded=[key(ctx, "Shape")], ~col_width?, ctx, "Shape")
    );
  check(bool, "unfolded", true, H.has_class(shape, ~cls="unfolded"));
  switch (with_class("entry-typ", shape)) {
  | [typ] => CI.raw_text(typ)
  | found => failf("expected one type, found %d", List.length(found))
  };
};

let is_whole = (typ: string): bool =>
  List.for_all(
    ["Circle(Float)", "Rect(Float,Float)", "Tri(Float,Float,Float)"],
    ~f=substring =>
    String.is_substring(compact(typ), ~substring)
  );

/* How many columns an unfolded entry is laid out to, in a window [px]
   wide */
let unfold_columns = (~col_width=10., px: int): int =>
  CI.at_window_width(px, () =>
    Web.ContextInspector.unfold_columns(
      Web.Globals.Model.init(
        ~font_metrics=
          Web.FontMetrics.{
            row_height: 10.,
            col_width,
          },
        (),
      ),
    )
  );

/* The page's unfolded entries after toggling [key] */
let page_toggle =
    (model: Web.History.Model.t, key: string): Web.History.Model.t =>
  Test_Undo.apply(
    model,
    Web.Page.Update.Globals(Web.Globals.Action.ToggleContextUnfold(key)),
  );

let tests = (
  "ContextInspector",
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
        check(bool, "the click stops at the toggle", true, click(toggle));
        check(
          list(string),
          "unfolds Shape, and does nothing else",
          [toggle_of(key(ctx, "Shape"))],
          shown(injected^),
        );
      },
    ),
    test_case(
      "an unfolded long entry shows its type whole, on several lines",
      `Quick,
      () => {
        let typ = unfolded_shape(1100);
        check(
          bool,
          "on several lines",
          true,
          String.mem(String.strip(typ), '\n'),
        );
        check(bool, "whole", true, is_whole(typ));
      },
    ),
    test_case(
      "an unfolded entry is laid out to the window, 27 to 60 columns",
      `Quick,
      () => {
        check(int, "a wide window", 60, unfold_columns(1100));
        check(int, "a window 39 columns wide", 39, unfold_columns(500));
        check(
          int,
          "a narrow window: never under a line of Gamma",
          Web.ContextInspector.line_columns,
          unfold_columns(200),
        );
        /* before the font is measured a column is 0px wide, and the count
           is of 1px columns, not a division by zero */
        check(
          int,
          "an unmeasured font",
          60,
          unfold_columns(~col_width=0., 1100),
        );
        /* and the entry still draws whole in both */
        List.iter(
          [unfolded_shape(200), unfolded_shape(~col_width=0., 1100)],
          ~f=typ => {
            check(
              bool,
              "on several lines",
              true,
              String.mem(String.strip(typ), '\n'),
            );
            check(bool, "whole", true, is_whole(typ));
          },
        );
      },
    ),
    test_case(
      "each of the prelude's toggles unfolds an entry of its own",
      `Quick,
      () => {
        /* the prelude's entries all have one id, so an entry's key needs
           its name too */
        let (rows, injected) = rows(~unfolded=[], Builtins.ctx_init(None));
        let toggles =
          List.concat_map(rows, ~f=with_class("unfold"))
          |> List.filter(~f=toggle => !H.has_class(toggle, ~cls="none"));
        check(
          bool,
          "the prelude has long entries",
          false,
          List.is_empty(toggles),
        );
        List.iter(toggles, ~f=toggle =>
          check(bool, "the click stops at the toggle", true, click(toggle))
        );
        let actions = shown(injected^);
        check(
          int,
          "one action a toggle",
          List.length(toggles),
          List.length(actions),
        );
        check(
          list(string),
          "each an unfold",
          [],
          List.filter(actions, ~f=action =>
            !String.is_prefix(action, ~prefix="(ToggleContextUnfold")
          ),
        );
        check(
          option(string),
          "no two toggles unfold the same entry",
          None,
          List.find_a_dup(actions, ~compare=String.compare),
        );
      },
    ),
    test_case(
      "a value and a type of one name and one id unfold apart",
      `Quick,
      () => {
        let ctx = ctx();
        let alias = alias_entry(ctx, "Shape");
        let (id, typ) =
          switch (alias) {
          | TVarEntry({ id, kind: Singleton(typ), _ }) => (id, typ)
          | TVarEntry({ kind: Abstract, _ })
          | VarEntry(_)
          | ConstructorEntry(_)
          | LivelitEntry(_) => fail("Shape is not an alias")
          };
        let value: Ctx.entry =
          VarEntry({
            name: "Shape",
            id,
            typ,
            custom_statics: None,
          });
        let both: Ctx.t = {
          ...ctx,
          entries: [value, ...ctx.entries],
        };
        /* the separators of the rows drawn unfolded */
        let unfolded = (key: string): list(string) =>
          CI.at_window_width(1100, () => rows(~unfolded=[key], both))
          |> fst
          |> List.filter(~f=H.has_class(~cls="unfolded"))
          |> List.concat_map(~f=with_class("seperator"))
          |> List.map(~f=sep => compact(CI.raw_text(sep)));
        check(
          list(string),
          "the type alone",
          ["::"],
          unfolded(key(ctx, "Shape")),
        );
        check(
          list(string),
          "the value alone",
          [":"],
          unfolded(
            Web.ContextInspector.entry_key(~name="Shape", ~sep=":", value),
          ),
        );
      },
    ),
    test_case(
      "the page unfolds an entry on one toggle and folds it on the next",
      `Quick,
      () => {
        let unfolded = (model: Web.History.Model.t): list(string) =>
          model.current.globals.context_unfolded;
        let model = Test_Undo.mk_model();
        check(list(string), "none at first", [], unfolded(model));
        let model = page_toggle(model, "::A@1");
        check(list(string), "A unfolded", ["::A@1"], unfolded(model));
        let model = page_toggle(model, ":b@2");
        check(
          list(string),
          "b unfolded too",
          [":b@2", "::A@1"],
          unfolded(model),
        );
        let model = page_toggle(model, "::A@1");
        check(list(string), "A folded, b not", [":b@2"], unfolded(model));
        let model = page_toggle(model, ":b@2");
        check(list(string), "both folded", [], unfolded(model));
      },
    ),
    test_case(
      "a full cache is emptied for a new entry, not grown",
      `Quick,
      () => {
        let cache: Stdlib.Hashtbl.t(string, int) = Stdlib.Hashtbl.create(4);
        let remember = (key: string, row: int): unit =>
          Web.ContextInspector.remember(cache, ~bound=4, key, row);
        List.iter(["a", "b", "c", "d"], ~f=key => remember(key, 1));
        check(int, "full", 4, Stdlib.Hashtbl.length(cache));
        /* a new row for an entry it holds takes no room */
        remember("d", 2);
        check(int, "still full", 4, Stdlib.Hashtbl.length(cache));
        check(
          option(int),
          "d's new row",
          Some(2),
          Stdlib.Hashtbl.find_opt(cache, "d"),
        );
        check(
          option(int),
          "a's row kept",
          Some(1),
          Stdlib.Hashtbl.find_opt(cache, "a"),
        );
        remember("e", 3);
        check(int, "emptied for e", 1, Stdlib.Hashtbl.length(cache));
        check(
          option(int),
          "e's row",
          Some(3),
          Stdlib.Hashtbl.find_opt(cache, "e"),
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
        check(string, "its definition", "T::Int", compact(CI.raw_text(t)));
      },
    ),
  ],
);
