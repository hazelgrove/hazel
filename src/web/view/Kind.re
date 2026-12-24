open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;

let view = (~globals, ~ctx, kind: Language.Ctx.kind): Node.t =>
  switch (kind) {
  | Singleton(ty) =>
    div_c(
      "kind-view",
      [
        CodeViewable.view_typ(
          ~globals,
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
            show_implicit_quantifiers: true,
            cut_types: true,
            project_tables: false,
          },
          ~ctx,
          ty,
        ),
      ],
    )
  | Abstract => div_c("kind-view", [text("Type")])
  | Called(name) => div_c("kind-view", [text("called " ++ name)])
  };
