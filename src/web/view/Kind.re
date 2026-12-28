open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;

let view =
    (~globals, ~ctx, ~typ_kind: Language.TypKind.t, kind: Language.Ctx.kind)
    : Node.t =>
  switch (kind) {
  | Singleton(ty) =>
    div_c(
      "kind-view",
      [
        CodeViewable.view_typ(
          ~globals,
          ~settings=CodeViewable.code_view_settings,
          ~ctx,
          ty,
        ),
      ],
    )
  | Abstract =>
    div_c("kind-view", [text(Language.TypKind.to_string(typ_kind))])
  | Called(name) => div_c("kind-view", [text("called " ++ name)])
  };
