open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;

let alias_view = (s: string): Node.t => div_c("typ-alias-view", [text(s)]);

let jump_to = entry => Globals.Update.JumpToTile(Language.Ctx.get_id(entry));

let context_entry_view =
    (~globals, ~ctx: Language.Ctx.t, entry: Language.Ctx.entry): Node.t => {
  let view_type =
    CodeViewable.view_typ_shown(
      ~globals,
      ~ctx,
      ~settings={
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
      },
    );
  let div_name = div(~attrs=[clss(["name"])]);
  switch (entry) {
  | VarEntry({ name, typ, _ })
  | ConstructorEntry({ name, typ, _ }) =>
    div(
      ~attrs=[
        Attr.on_click_js_of_ocaml(_ =>
          globals.inject_global(jump_to(entry))
        ),
        clss(["context-entry", "code"]),
      ],
      [
        div_name([text(name)]),
        div_c("seperator", [text(":")]),
        view_type(typ),
      ],
    )
  | TVarEntry({ name, kind, _ }) =>
    div(
      ~attrs=[
        Attr.on_click_js_of_ocaml(_ =>
          globals.inject_global(jump_to(entry))
        ),
        clss(["context-entry", "code"]),
      ],
      [
        div_name([alias_view(Language.TyVar.written(name))]),
        div_c("seperator", [text("::")]),
        Kind.view(~globals, ~ctx, kind),
      ],
    )
  | LivelitEntry({ name, expansion_t, _ }) =>
    div(
      ~attrs=[
        Attr.on_click_js_of_ocaml(_ =>
          globals.inject_global(jump_to(entry))
        ),
        clss(["context-entry", "code", "livelit-entry"]),
      ],
      [
        div_name([text("^" ++ name)]),
        div_c("seperator", [text(":")]),
        view_type(expansion_t),
      ],
    )
  };
};

let ctx_view =
    (~globals, ~scope_ctx: option(Language.Ctx.t)=?, ctx: Language.Ctx.t)
    : Node.t => {
  let scope_ctx = Option.value(scope_ctx, ~default=ctx);
  div_c(
    "context-inspector",
    List.map(
      ~f=context_entry_view(~globals, ~ctx=scope_ctx),
      ctx
      |> Language.Ctx.filter_shadowed
      |> Language.Ctx.filter_stepper_filter_variables
      |> (x => x.entries)
      |> List.rev,
    ),
  );
};

let ctx_sorts_view = (~globals, ci: Language.Statics.Info.t) => {
  let ctx = Language.Info.ctx_of(ci);
  ctx
  |> Language.Ctx.filter_shadowed
  |> Language.Ctx.filter_stepper_filter_variables
  |> (x => x.entries)
  |> List.rev
  |> List.map(~f=context_entry_view(~globals, ~ctx));
};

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
