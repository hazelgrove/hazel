/* Draws an HTML value (Language.Html): the one place that turns one into
   page elements. What HtmlSanitize refuses is not drawn; a text in its place
   says so. An event hands the action it stands for to `inject`. */
let render:
  (
    ~inject: Language.Exp.t => Virtual_dom.Vdom.Effect.t(unit),
    Language.Exp.t
  ) =>
  list(Virtual_dom.Vdom.Node.t);
