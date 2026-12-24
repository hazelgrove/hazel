/* What a livelit may draw. Two layers: the lists of what is allowed
   (HtmlSanitize), and what HazelDOM builds from hostile Hazel values, checked
   on the virtual DOM, so nothing that runs or loads can reach the page
   however the value was written. */

open Alcotest;
open Language;
open Test_Evaluator_Prelude;
module H = Virtual_dom_test_helpers.Node_helpers;
module S = Haz3lcore.HtmlSanitize;

// == Rendering harness ==

let action_t = Typ.fresh(Unknown(Internal));

/* Written as a program, and evaluated. The type is in no context, so the
   constructors are found by the type expected. */
let html_of = (program: string): Exp.t => {
  let (info_map, elaborated) =
    Statics.mk(
      ~ana=Html.typ(~action=action_t),
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      parse_exp(program),
    );
  check(
    int,
    "no type errors in " ++ program,
    0,
    List.length(Statics.Map.error_ids(info_map)),
  );
  evaluate(elaborated);
};

let render_exp = (~inject=_ => Ui_effect.Ignore, html: Exp.t): H.t =>
  Virtual_dom.Vdom.Node.div(Haz3lcore.HazelDOM.render(~inject, html))
  |> H.unsafe_convert_exn;

let render = (program: string): H.t => render_exp(html_of(program));

let rec elements = (t: H.t): list(H.element) =>
  switch (t) {
  | Element(e) => [e, ...List.concat_map(~f=elements, e.children)]
  | Text(_)
  | Widget => []
  };

/* Without the div of the harness. */
let tags = (t: H.t): list(string) =>
  List.map(~f=(e: H.element) => String.lowercase(e.tag_name), elements(t))
  |> List.tl_exn;

let attrs = (t: H.t): list((string, string)) =>
  List.concat_map(~f=(e: H.element) => e.attributes, elements(t));

let rec texts = (t: H.t): list(string) =>
  switch (t) {
  | Text(s) => [s]
  | Element(e) => List.concat_map(~f=texts, e.children)
  | Widget => []
  };

/* The tags, attributes and texts of what a program draws, in order. */
let draws = (program, ~tags as ts, ~attrs as ats, ~texts as txts) => {
  let t = render(program);
  check(list(string), "elements of " ++ program, ts, tags(t));
  check(
    list(pair(string, string)),
    "attributes of " ++ program,
    ats,
    attrs(t),
  );
  check(list(string), "texts of " ++ program, txts, texts(t));
};

// == The lists ==

let tag_allowlist =
  test_case(
    "Tags: dangerous elements are refused",
    `Quick,
    () => {
      List.iter(
        ~f=
          t =>
            check(
              bool,
              t ++ " refused",
              true,
              Option.is_none(S.classify_tag(t)),
            ),
        Html.words(
          {|script SCRIPT Script style iframe IFRAME frame frameset object
            embed applet link meta base template noscript foreignObject
            foreignobject feImage math portal svg:script x-custom form audio
            video source animate animateTransform set|},
        )
        @ ["", "div onclick"],
      );
      let is = (tag, expected) =>
        check(
          bool,
          tag ++ " allowed",
          true,
          Poly.equal(S.classify_tag(tag), Some(expected)),
        );
      is("div", Html("div"));
      is("DIV", Html("div"));
      is("a", Html("a"));
      is("circle", Svg("circle"));
      is("linearGradient", Svg("linearGradient"));
    },
  );

let allowed = (~tag="div", name, value, canonical) =>
  check(
    result(pair(string, string), string),
    tag ++ " " ++ name ++ "=" ++ value,
    Ok((canonical, value)),
    S.check_attr(~tag, name, value),
  );
let refused = (~tag="div", name, value) =>
  check(
    bool,
    "refused: " ++ tag ++ " " ++ name ++ "=" ++ value,
    true,
    Result.is_error(S.check_attr(~tag, name, value)),
  );

let address_policy =
  test_case(
    "Addresses: only what is part of the page",
    `Quick,
    () => {
      List.iter(
        ~f=
          url => {
            refused(~tag="img", "src", url);
            refused(~tag="a", "href", url);
            refused(~tag="image", "xlink:href", url);
          },
        [
          "javascript:alert(1)",
          "  javascript:alert(1)",
          "java\tscript:alert(1)",
          "vbscript:msgbox(1)",
          "data:text/html,<script>alert(1)</script>",
          "data:image/svg+xml;base64,PHN2Zz48L3N2Zz4=",
          "data:image/png;base64,<script>",
          "data:image/png;base64,",
          "file:///etc/passwd",
          "https://hazel.org/x.png",
          "HTTP://EXAMPLE.COM",
          "//cdn.example.com/x.png",
          "/abs/path",
          "relative/path.png",
          "?q=1",
          "",
        ],
      );
      let png = "data:image/png;base64,iVBORw0KGgo=";
      allowed(~tag="img", "src", png, "src");
      allowed(~tag="image", "href", png, "href");
      allowed(~tag="a", "HREF", "#top", "href");
      allowed(~tag="use", "xlink:href", "#icon", "xlink:href");
      refused(~tag="img", "src", "#top");
      refused(~tag="use", "href", png);
    },
  );

let style_policy =
  test_case(
    "Styles: no function that could load something",
    `Quick,
    () => {
      List.iter(
        ~f=
          css => {
            refused("style", "background: " ++ css);
            refused(~tag="circle", "fill", css);
            refused(~tag="circle", "cursor", css);
          },
        [
          "url(https://evil.example/x.png)",
          "url('https://evil.example/x.png')",
          "URL(//evil.example/x)",
          "u\\72l(https://evil.example/x)",
          "red url(#a)",
          "image-set('https://evil.example/x' 1x)",
          "-webkit-image-set('https://evil.example/x' 1x)",
          "linear-gradient(red, blue), url(x)",
          "src('https://evil.example/x')",
          "/**/url(x)",
        ],
      );
      allowed("style", "color: red", "style");
      allowed("style", "width: calc((1px + 2px) * 3)", "style");
      allowed("style", "color: rgb(1, 2, 3); font: 12px serif", "style");
      allowed(~tag="g", "transform", "translate(1,2) rotate(3)", "transform");
      /* Not CSS */
      allowed("title", "url(x)", "title");
    },
  );

let attr_policy =
  test_case(
    "Attributes: handlers and exotic names are refused",
    `Quick,
    () => {
      List.iter(
        ~f=n => refused(n, "alert(1)"),
        Html.words(
          {|onerror onclick ONLOAD onMouseOver on srcdoc srcset poster xmlns
            xmlns:xlink action formaction method formtarget target is
            http-equiv ping background data- data-<x> aria- foo|},
        )
        @ ["", "data-x y"],
      );
      allowed("data-role", "x", "data-role");
      allowed("aria-label", "x", "aria-label");
      allowed("VIEWBOX", "0 0 1 1", "viewBox");
      allowed("disabled", "", "disabled");
    },
  );

// == What HazelDOM builds ==

let refused_elements =
  test_case(
    "Render: a refused element is a text that says so",
    `Quick,
    () => {
      List.iter(
        ~f=
          tag =>
            draws(
              Printf.sprintf(
                {|Node("div", [], [Node("%s", [Create("src", "https://evil.example")], [Text("alert(1)")]), Text("after")])|},
                tag,
              ),
              ~tags=["div"],
              ~attrs=[],
              ~texts=["[element not allowed: " ++ tag ++ "]", "after"],
            ),
        ["script", "ScRiPt", "style", "iframe", "object", "foreignObject"],
      );
      check(
        list(string),
        "a value that is no HTML",
        ["[element not allowed: not a constructor]"],
        texts(render_exp(Exp.fresh(Atom(Bool(true))))),
      );
      check(
        list(string),
        "an unknown constructor",
        ["[element not allowed: Widget]"],
        texts(render_exp(Html.ctor("Widget"))),
      );
    },
  );

let refused_attributes =
  test_case(
    "Render: a refused attribute is a text beside its element",
    `Quick,
    () => {
      draws(
        {|Node("div", [Create("onerror", "alert(1)"), Create("data-x", "1")], [Node("img", [Create("src", "https://evil.example/x.png")], [])])|},
        ~tags=["div", "img"],
        ~attrs=[("data-x", "1")],
        ~texts=[
          "[attribute not allowed: onerror]",
          "[address not allowed in src]",
        ],
      );
      draws(
        {|Node("p", [Create("style", "color: red; background: url(//evil.example)")], [Text("a")])|},
        ~tags=["p"],
        ~attrs=[],
        ~texts=["[style not allowed in style]", "a"],
      );
      check(
        list(string),
        "an unknown constructor",
        ["[attribute not allowed: OnKeyDown]"],
        texts(render_exp(Html.(node("br", [ctor("OnKeyDown")], [])))),
      );
    },
  );

let allowed_drawn =
  test_case(
    "Render: what is allowed is drawn",
    `Quick,
    () => {
      draws(
        {|let color = "red" in Node("div", [Create("class", "c"), Create("style", "color: " ++ color)], [Node("a", [Create("href", "#top")], [Text("up" ++ "!")]), Node("input", [Create("disabled", ""), Create("TYPE", "text")], [])])|},
        ~tags=["div", "a", "input"],
        ~attrs=[
          ("class", "c"),
          ("style", "color: red"),
          ("href", "#top"),
          ("disabled", ""),
          ("type", "text"),
        ],
        ~texts=["up!"],
      );
      draws(
        {|Node("svg", [Create("viewbox", "0 0 10 10")], [Node("circle", [Create("r", "4"), Create("fill", "red")], [])])|},
        ~tags=["svg", "circle"],
        ~attrs=[("viewBox", "0 0 10 10"), ("r", "4"), ("fill", "red")],
        ~texts=[],
      );
    },
  );

// == Events ==

let events =
  test_case(
    "Click and input send their action",
    `Quick,
    () => {
      let sent = ref([]);
      let inject = action => {
        sent := [action, ...sent^];
        Ui_effect.Ignore;
      };
      let view =
        render_exp(
          ~inject,
          html_of(
            {|let n = 2 in Node("div", [], [Node("button", [OnClick(n + 1)], []), Node("input", [OnInput(fun s -> s ++ "!")], []), Node("input", [Create("class", "bad"), OnInput(fun s -> int_of_string(s))], [])])|},
          ),
        );
      let input = selector =>
        H.User_actions.input_text(H.select_first_exn(view, ~selector));
      H.User_actions.click_on(H.select_first_exn(view, ~selector="button"));
      input("input", ~text="a");
      check(
        list(dhexp_typ),
        "actions",
        [parse_exp({|"a!"|}), parse_exp("3")],
        sent^,
      );
      /* The handler fails: what it sends is no action, which update refuses. */
      input(".bad", ~text="x");
      check(
        bool,
        "no livelit takes it for an action",
        true,
        List.for_all(Livelit.livelits, ~f=ll =>
          Option.is_none(ll.update(List.hd_exn(sent^), ll.model_default))
        ),
      );
    },
  );

let builtin_views =
  test_case("The views of the built-in livelits are HTML", `Quick, () =>
    List.iter(
      Livelit.livelits,
      ~f=ll => {
        let html = ll.view(ll.model_default) |> Option.value_exn;
        let (info_map, _) =
          Statics.mk(
            ~ana=Html.typ(~action=ll.action_t),
            CoreSettings.on,
            Builtins.ctx_init(Some(Int)),
            html,
          );
        check(
          int,
          ll.name ++ ": type errors",
          0,
          List.length(Statics.Map.error_ids(info_map)),
        );
        check(
          bool,
          ll.name ++ ": nothing refused",
          false,
          List.exists(
            texts(render_exp(html)),
            ~f=String.is_substring(~substring="not allowed"),
          ),
        );
      },
    )
  );

let tests = (
  "HtmlSafety",
  [
    tag_allowlist,
    address_policy,
    style_policy,
    attr_policy,
    refused_elements,
    refused_attributes,
    allowed_drawn,
    events,
    builtin_views,
  ],
);
