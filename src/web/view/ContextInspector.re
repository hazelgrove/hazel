open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;

let alias_view = (s: string): Node.t => div_c("typ-alias-view", [text(s)]);

let jump_to = entry => Globals.Update.JumpToTile(Language.Ctx.get_id(entry));

/* How types print in Gamma: on one line, as the bar prints them */
let print_settings: Haz3lcore.ExpToSegment.Settings.t = {
  secondary: AutoFormat,
  parenthesization: Defensive,
  label_format: QuoteWhenNecessary,
  inline: true,
  fold_case_clauses: false,
  fold_fn_bodies: `NoFold,
  hide_fixpoints: false,
  show_ascriptions: true,
  show_filters: false,
  show_unknown_as_hole: true,
  use_literal_lexemes: false,
  hole_tiles: false,
  project_tables: false,
};

/* About how many columns of code an entry shows on its one line: the
   CSS's max-width (18em) in code columns, less the unfold toggle's. An
   entry longer than this is cut off, and gets a toggle to show it whole. */
let line_columns = 27;

/* An unfolded entry lays its type out to this many columns. Gamma's box
   has no width of its own (it is as wide as its entries), so an unfolded
   entry widens it: up to 60 columns, fewer on a narrow window. */
let unfold_columns = (globals: Globals.t): int =>
  max(line_columns, min(60, CodeViewable.window_columns(globals)));

/* The caches below are by entry (entry_key), one row per entry, and a row
   holds while the entry's type stays the same object, as statics keeps an
   unchanged context's types. So a redraw prints no type again, and a big
   context lays nothing out until an entry is opened.

   An entry's row outlives the entry: renamed or deleted bindings, and other
   slides' bindings, leave theirs behind. So each cache has a bound, and
   remember empties a full one before adding a new entry's row. The entries
   on screen then fill it again, each printed or laid out once more. */
let remember = (cache: Stdlib.Hashtbl.t(string, 'row), ~bound: int, key, row) => {
  if (Stdlib.Hashtbl.length(cache) >= bound
      && !Stdlib.Hashtbl.mem(cache, key)) {
    Stdlib.Hashtbl.reset(cache);
  };
  Stdlib.Hashtbl.replace(cache, key, row);
};

/* The most rows each cache holds: several times a Gamma with the whole
   prelude in it (about 250 entries), and more unfolded entries than fit
   on a screen. */
let one_line_bound = 2048;
let laid_out_bound = 128;

/* Each entry's type on one line, and whether the entry is long: too long
   for its line, so it gets a toggle. */
let one_line:
  Stdlib.Hashtbl.t(string, (Language.Typ.t, Haz3lcore.Segment.t, bool)) =
  Stdlib.Hashtbl.create(256);

let on_one_line =
    (~key, ~name, ~sep, typ: Language.Typ.t): (Haz3lcore.Segment.t, bool) =>
  switch (Stdlib.Hashtbl.find_opt(one_line, key)) {
  | Some((typ', seg, long)) when phys_equal(typ', typ) => (seg, long)
  | Some(_)
  | None =>
    let seg =
      Haz3lcore.TypToSegment.typ_to_segment(~settings=print_settings, typ);
    let columns =
      Util.Unicode.length(name)
      + String.length(sep)
      + 2
      + Util.Unicode.length(
          Haz3lcore.Printer.of_segment(~is_single_line=true, seg),
        );
    let long = columns > line_columns;
    remember(one_line, ~bound=one_line_bound, key, (typ, seg, long));
    (seg, long);
  };

/* Each unfolded entry's type laid out, with the width it was laid out to:
   a row is used only when both its type and its width match. */
let laid_out:
  Stdlib.Hashtbl.t(string, (Language.Typ.t, int, Haz3lcore.Segment.t)) =
  Stdlib.Hashtbl.create(16);

let lay_out = (~key, ~width, typ: Language.Typ.t): Haz3lcore.Segment.t =>
  switch (Stdlib.Hashtbl.find_opt(laid_out, key)) {
  | Some((typ', width', seg)) when phys_equal(typ', typ) && width' == width => seg
  | Some(_)
  | None =>
    let seg =
      typ
      |> Haz3lcore.TypToSegment.typ_to_segment(
           ~settings={
             ...print_settings,
             inline: false,
           },
         )
      |> CodeViewable.lay_out(~width);
    remember(laid_out, ~bound=laid_out_bound, key, (typ, width, seg));
    seg;
  };

/* Which entry an unfold is for. Not the binding's id alone: the prelude's
   entries share one. The separator tells a type's name from a value's. */
let entry_key = (~name, ~sep, entry: Language.Ctx.entry): string =>
  sep ++ name ++ "@" ++ Haz3lcore.Id.to_string(Language.Ctx.get_id(entry));

/* An entry with a type: its name, a separator and the type on one line,
   cut off if it is long. A long one gets a toggle (not the row, whose
   click jumps to the binding) that shows the type whole, laid out under
   the name, so the names stay in a column. */
let typ_entry_view =
    (
      ~globals: Globals.t,
      ~classes=[],
      ~name: string,
      ~name_node: Node.t,
      ~sep: string,
      entry: Language.Ctx.entry,
      typ: Language.Typ.t,
    )
    : Node.t => {
  let key = entry_key(~name, ~sep, entry);
  let (seg, long) = on_one_line(~key, ~name, ~sep, typ);
  let unfolded =
    long && List.mem(globals.context_unfolded, key, ~equal=String.equal);
  let toggle =
    long
      ? div(
          ~attrs=[
            clss(["unfold"]),
            Attr.title(
              unfolded
                ? "Show the type on one line"
                : "Show the whole type, on several lines",
            ),
            Attr.on_click(_ =>
              Effect.Many([
                Effect.Stop_propagation,
                globals.inject_global(ToggleContextUnfold(key)),
              ])
            ),
          ],
          [text(unfolded ? "\u{25BE}" : "\u{25B8}")],
        )
      : div(~attrs=[clss(["unfold", "none"])], []);
  let sep = div(~attrs=[clss(["seperator"])], [text(sep)]);
  let attrs = unfolded_class => [
    Attr.on_click(_ => globals.inject_global(jump_to(entry))),
    clss(["context-entry", "code"] @ classes @ unfolded_class),
  ];
  unfolded
    ? div(
        ~attrs=attrs(["unfolded"]),
        [
          div(~attrs=[clss(["entry-head"])], [toggle, name_node, sep]),
          div(
            ~attrs=[clss(["entry-typ"])],
            [
              CodeViewable.view_segment(
                ~globals,
                lay_out(~key, ~width=unfold_columns(globals), typ),
              ),
            ],
          ),
        ],
      )
    : div(
        ~attrs=attrs([]),
        [toggle, name_node, sep, CodeViewable.view_segment(~globals, seg)],
      );
};

let context_entry_view = (~globals, entry: Language.Ctx.entry): Node.t => {
  let div_name = div(~attrs=[clss(["name"])]);
  switch (entry) {
  | VarEntry({ name, typ, _ })
  | ConstructorEntry({ name, typ, _ }) =>
    typ_entry_view(
      ~globals,
      ~name,
      ~name_node=div_name([text(name)]),
      ~sep=":",
      entry,
      typ,
    )
  | TVarEntry({ name, kind: Singleton(ty), _ }) =>
    /* an alias, with what it stands for */
    let name = Language.TyVar.written(name);
    typ_entry_view(
      ~globals,
      ~name,
      ~name_node=div_name([alias_view(name)]),
      ~sep="::",
      entry,
      ty,
    );
  | TVarEntry({ name, kind: Abstract, _ }) =>
    div(
      ~attrs=[
        Attr.on_click_js_of_ocaml(_ =>
          globals.inject_global(jump_to(entry))
        ),
        clss(["context-entry", "code"]),
      ],
      [
        div(~attrs=[clss(["unfold", "none"])], []),
        div_name([alias_view(Language.TyVar.written(name))]),
        div(~attrs=[clss(["seperator"])], [text("::")]),
        div(~attrs=[clss(["kind-view"])], [text("Type")]),
      ],
    )
  | LivelitEntry({ name, expansion_t, _ }) =>
    typ_entry_view(
      ~globals,
      ~classes=["livelit-entry"],
      ~name="^" ++ name,
      ~name_node=div_name([text("^" ++ name)]),
      ~sep=":",
      entry,
      expansion_t,
    )
  };
};

let ctx_view = (~globals, ctx: Language.Ctx.t): Node.t =>
  div_c(
    "context-inspector",
    List.map(
      ~f=context_entry_view(~globals),
      ctx
      |> Language.Ctx.filter_shadowed
      |> Language.Ctx.filter_stepper_filter_variables
      |> (x => x.entries)
      |> List.rev,
    ),
  );

let ctx_sorts_view = (~globals, ci: Language.Statics.Info.t) =>
  Language.Info.ctx_of(ci)
  |> Language.Ctx.filter_shadowed
  |> Language.Ctx.filter_stepper_filter_variables
  |> (x => x.entries)
  |> List.rev
  |> List.map(~f=context_entry_view(~globals));

let view = (~globals: Globals.t, ci: option(Language.Statics.Info.t)): Node.t => {
  let clss =
    clss(
      ["context-inspector"]
      @ (globals.settings.context_inspector ? ["visible"] : []),
    );
  switch (ci) {
  | Some(ci) when globals.settings.context_inspector =>
    div(~attrs=[clss], ctx_sorts_view(~globals, ci))
  | _ => div([])
  };
};
