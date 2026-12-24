open Virtual_dom.Vdom;
open Language;

/* Without elaboration: a view is a value, whose handlers may hold closures. */
let safe_evaluate = (exp: Exp.t): result(Exp.t, string) =>
  try(Ok(fst(Evaluator.evaluate(~env=Builtins.env_init, exp)))) {
  | exn => Error(Exn.to_string(exn))
  };

let refused = (why: string): Node.t => Node.text("[" ++ why ++ "]");

/* What to set on the element, or why it is refused. */
let render_attr =
    (~inject: Exp.t => Effect.t(unit), ~tag: string, attr: Exp.t)
    : result(Attr.t, string) =>
  switch (Html.attr_of_exp(attr)) {
  | Attribute(name, value) =>
    HtmlSanitize.check_attr(~tag, name, value)
    |> Result.map(~f=((name, value)) => Attr.create(name, value))
  | Value(s) => Ok(Attr.value(s))
  | OnClick(action) => Ok(Attr.on_click(_ => inject(action)))
  | OnInput(handler) =>
    Ok(
      Attr.on_input((_, s) =>
        switch (
          safe_evaluate(
            IdTagged.FreshGrammar.Exp.(ap(Forward, handler, string(s))),
          )
        ) {
        | Ok(action) => inject(action)
        | Error(why) =>
          prerr_endline("HazelDOM: input handler failed: " ++ why);
          Effect.Ignore;
        }
      ),
    )
  | NotAttr(name) => Error("attribute not allowed: " ++ name)
  };

let rec render = (~inject, html: Exp.t): list(Node.t) =>
  switch (Html.elem_of_exp(html)) {
  | Text(s) => [Node.text(s)]
  | NotElement(name) => [refused("element not allowed: " ++ name)]
  | Element(tag, attrs, children) =>
    switch (HtmlSanitize.classify_tag(tag)) {
    | None => [refused("element not allowed: " ++ tag)]
    | Some(kind) =>
      let (create, tag) =
        switch (kind) {
        | Html(tag) => (Node.create(tag, ~key=?None), tag)
        | Svg(tag) => (Node.create_svg(tag, ~key=?None), tag)
        };
      let (attrs, whys) =
        List.map(attrs, ~f=render_attr(~inject, ~tag))
        |> List.partition_result;
      /* Beside the element, as an input has no inside. */
      List.map(whys, ~f=refused)
      @ [create(~attrs, List.concat_map(children, ~f=render(~inject)))];
    }
  };
