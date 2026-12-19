/* The DOM security boundary for Hazel HTML values (HtmlSanitize, applied by
   HazelDOM). Two layers: the allowlists themselves, and what HazelDOM
   actually builds from hostile Hazel values — checked on the rendered
   virtual DOM, so nothing executable can reach the page however the value
   was written. */

open Alcotest;
open Test_Evaluator_Prelude;
module H = Virtual_dom_test_helpers.Node_helpers;
module S = Haz3lcore.HtmlSanitize;

// == Rendering harness ==

/* A refused element renders through view_term (as syntax); here, as a
   recognizable inert marker. */
let refused_marker = "refused-term";

let mvu: Haz3lcore.HazelDOM.t = {
  inject: _ => Ui_effect.Ignore,
  view_term: _ =>
    Virtual_dom.Vdom.Node.span(
      ~attrs=[Virtual_dom.Vdom.Attr.class_(refused_marker)],
      [],
    ),
  commit: State,
};

let render = (program: string): H.t =>
  Haz3lcore.HazelDOM.render_elem(mvu, parse_and_evaluate(program))
  |> H.unsafe_convert_exn;

let rec elements = (t: H.t): list(H.element) =>
  switch (t) {
  | Element(e) => [e, ...List.concat_map(~f=elements, e.children)]
  | Text(_)
  | Widget => []
  };

let tags = (t: H.t): list(string) =>
  List.map(~f=(e: H.element) => String.lowercase(e.tag_name), elements(t));

let attr_names = (t: H.t): list(string) =>
  List.concat_map(
    ~f=(e: H.element) => List.map(~f=fst, e.attributes),
    elements(t),
  );

let attr = (name: string, t: H.t): option(string) =>
  List.find_map(
    ~f=
      (e: H.element) =>
        List.Assoc.find(e.attributes, name, ~equal=String.equal),
    elements(t),
  );

let refused = (t: H.t): bool =>
  List.exists(
    ~f=
      (e: H.element) =>
        List.exists(
          ~f=
            ((k, v)) =>
              String.equal(k, "class") && String.equal(v, refused_marker),
          e.attributes,
        ),
    elements(t),
  );

let has_text = (needle: string, t: H.t): bool => {
  let rec texts = (t: H.t) =>
    switch (t) {
    | Text(s) => [s]
    | Element(e) => List.concat_map(~f=texts, e.children)
    | Widget => []
    };
  List.exists(~f=s => String.is_substring(s, ~substring=needle), texts(t));
};

let no_tag = (what, tag, t) =>
  check(
    bool,
    what ++ ": no <" ++ tag ++ ">",
    false,
    List.mem(tags(t), tag, ~equal=String.equal),
  );

let no_attr = (what, name, t) =>
  check(
    bool,
    what ++ ": no " ++ name ++ " attribute",
    false,
    List.exists(
      ~f=n => String.equal(String.lowercase(n), name),
      attr_names(t),
    ),
  );

// == Allowlist units ==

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
        [
          "script",
          "SCRIPT",
          "Script",
          "style",
          "iframe",
          "IFRAME",
          "frame",
          "frameset",
          "object",
          "embed",
          "applet",
          "link",
          "meta",
          "base",
          "template",
          "noscript",
          "foreignObject",
          "foreignobject",
          "feImage",
          "math",
          "portal",
          "svg:script",
          "",
          "div onclick",
          "x-custom",
        ],
      );
      let ok = (t, expected) =>
        check(
          option(string),
          t ++ " allowed",
          Some(expected),
          Option.map(~f=S.tag_name, S.classify_tag(t)),
        );
      ok("div", "div");
      ok("DIV", "div");
      ok("canvas", "canvas");
      ok("form", "form");
      ok("svg", "svg");
      ok("linearGradient", "linearGradient");
      check(
        bool,
        "svg tags go to the SVG namespace",
        true,
        Poly.equal(S.classify_tag("circle"), Some(S.Svg("circle"))),
      );
      check(
        bool,
        "`a` stays HTML",
        true,
        Poly.equal(S.classify_tag("a"), Some(S.Html("a"))),
      );
    },
  );

let url_policy =
  test_case(
    "URLs: only safe schemes pass",
    `Quick,
    () => {
      List.iter(
        ~f=u => check(bool, "refused: " ++ u, false, S.is_safe_url(u)),
        [
          "javascript:alert(1)",
          "JavaScript:alert(1)",
          "  javascript:alert(1)",
          "java\tscript:alert(1)",
          "java\nscript:alert(1)",
          "\x01javascript:alert(1)",
          "vbscript:msgbox(1)",
          "data:text/html,<script>alert(1)</script>",
          "data:text/html;base64,PHNjcmlwdD5hbGVydCgxKTwvc2NyaXB0Pg==",
          "data:image/svg+xml;base64,PHN2Zz48L3N2Zz4=",
          "data:image/svg+xml,<svg onload=alert(1)>",
          "data:image/png;base64,<script>",
          "data:image/png;base64,",
          "file:///etc/passwd",
          "blob:https://x/1",
          "filesystem:x",
          "about:blank",
          "weird:x",
        ],
      );
      List.iter(
        ~f=u => check(bool, "allowed: " ++ u, true, S.is_safe_url(u)),
        [
          "https://hazel.org/",
          "http://example.com/a?b=c#d",
          "HTTPS://EXAMPLE.COM",
          "mailto:someone@example.com",
          "//cdn.example.com/x.png",
          "/abs/path",
          "relative/path.png",
          "#fragment",
          "?q=1",
          "",
          "a/b:c",
          "data:image/png;base64,iVBORw0KGgo=",
          "data:image/jpeg;base64,/9j/4AAQ",
          "data:image/gif;base64,R0lGODlh",
          "data:image/webp;base64,UklGRg==",
        ],
      );
    },
  );

let attr_policy =
  test_case(
    "Attributes: handlers and exotic names are refused",
    `Quick,
    () => {
      let refused = (~tag="div", name, value) =>
        check(
          bool,
          "refused: " ++ name ++ "=" ++ value ++ " on " ++ tag,
          true,
          Result.is_error(S.check_attr(~tag, name, value)),
        );
      let allowed = (~tag="div", name, value, canonical) =>
        check(
          bool,
          "allowed: " ++ name ++ " on " ++ tag,
          true,
          switch (S.check_attr(~tag, name, value)) {
          | Ok((n, v)) =>
            String.equal(n, canonical) && String.equal(v, value)
          | Error(_) => false
          },
        );
      List.iter(
        ~f=n => refused(n, "alert(1)"),
        [
          "onerror",
          "onclick",
          "ONLOAD",
          "onMouseOver",
          "on",
          "srcdoc",
          "srcset",
          "xmlns",
          "xmlns:xlink",
          "action",
          "formaction",
          "method",
          "formtarget",
          "is",
          "http-equiv",
          "ping",
          "background",
          "data-",
          "data-x y",
          "data-<x>",
          "aria-",
          "foo",
          "",
        ],
      );
      refused("href", "javascript:alert(1)");
      refused("HREF", "javascript:alert(1)");
      refused("xlink:href", "javascript:alert(1)");
      refused("src", "data:text/html,<script>alert(1)</script>");
      refused("poster", "javascript:alert(1)");
      refused("cite", "vbscript:x");
      /* <use> clones what it references: same document only */
      refused(~tag="use", "href", "https://evil.example/sprite.svg#x");
      allowed(~tag="use", "href", "#icon", "href");
      /* SVG animation may not retarget a URL or handler attribute */
      refused(~tag="animate", "attributeName", "href");
      refused(~tag="animate", "attributeName", " HREF ");
      refused(~tag="animate", "attributeName", "xlink:href");
      refused(~tag="animateTransform", "attributeName", "onclick");
      refused(~tag="animate", "attributeName", "style");
      allowed(~tag="animate", "attributeName", "r", "attributeName");
      allowed("href", "https://hazel.org", "href");
      allowed("data-role", "x", "data-role");
      allowed("aria-label", "x", "aria-label");
      allowed("VIEWBOX", "0 0 1 1", "viewBox");
      allowed("style", "color: red", "style");
      allowed("disabled", "disabled", "disabled");
    },
  );

// == What HazelDOM builds ==

let script_tag_not_rendered =
  test_case(
    "Render: Node(\"script\") builds no script element",
    `Quick,
    () => {
      let t = render({|Div([], [Node("script", [], [Text("alert(1)")])])|});
      no_tag("script", "script", t);
      check(
        bool,
        "script body not in the DOM",
        false,
        has_text("alert(1)", t),
      );
      check(bool, "refused node shown as syntax", true, refused(t));
      check(
        bool,
        "the enclosing div still renders",
        true,
        List.mem(tags(t), "div", ~equal=String.equal),
      );
    },
  );

let script_tag_case_insensitive =
  test_case(
    "Render: tag case does not smuggle script/iframe",
    `Quick,
    () => {
      no_tag("SCRIPT", "script", render({|Node("SCRIPT", [], [])|}));
      no_tag("ScRiPt", "script", render({|Node("ScRiPt", [], [])|}));
      no_tag("IFRAME", "iframe", render({|Node("IFRAME", [], [])|}));
    },
  );

let style_tag_not_rendered =
  test_case(
    "Render: Node(\"style\") builds no style element",
    `Quick,
    () => {
      let t = render({|Node("style", [], [Text("body { display: none }")])|});
      no_tag("style", "style", t);
      check(bool, "css not in the DOM", false, has_text("display: none", t));
      check(bool, "refused", true, refused(t));
    },
  );

let embedding_tags_not_rendered =
  test_case(
    "Render: iframe/object/embed/link/meta/base/foreignObject refused",
    `Quick,
    () =>
    List.iter(
      ~f=
        tag => {
          let t =
            render(
              Printf.sprintf(
                {|Node("%s", [Create("src", "https://evil.example"), Create("srcdoc", "<script>alert(1)</script>")], [])|},
                tag,
              ),
            );
          no_tag(tag, String.lowercase(tag), t);
          no_attr(tag, "srcdoc", t);
          check(bool, tag ++ " refused", true, refused(t));
        },
      [
        "iframe",
        "object",
        "embed",
        "link",
        "meta",
        "base",
        "foreignObject",
        "template",
      ],
    )
  );

let event_handler_attrs_dropped =
  test_case(
    "Render: on* attributes are never set",
    `Quick,
    () => {
      let t =
        render(
          {|Div([Create("onerror", "alert(1)"), Create("ONCLICK", "alert(2)"), BoolAttr("onload", true), Data("x", "1")], [Img([Src("x"), Create("onerror", "alert(3)")])])|},
        );
      List.iter(
        ~f=n => no_attr("handler", n, t),
        ["onerror", "onclick", "onload"],
      );
      check(
        option(string),
        "safe data-* kept",
        Some("1"),
        attr("data-x", t),
      );
      check(
        option(string),
        "safe relative src kept",
        Some("x"),
        attr("src", t),
      );
    },
  );

let javascript_urls_dropped =
  test_case(
    "Render: javascript:/vbscript:/data:text/html URLs are never set",
    `Quick,
    () => {
      let t =
        render(
          {|Div([], [
            A([Href("javascript:alert(1)")], [Text("a")]),
            A([Href(" JaVaScRiPt:alert(1)")], [Text("b")]),
            A([Create("href", "vbscript:msgbox(1)")], [Text("c")]),
            Img([Src("data:text/html,<script>alert(1)</script>")]),
            Img([Src("data:image/svg+xml;base64,PHN2Zz48L3N2Zz4=")]),
            Node("svg", [], [Node("image", [Create("xlink:href", "javascript:alert(1)")], [])])
          ])|},
        );
      no_attr("javascript", "href", t);
      no_attr("javascript", "xlink:href", t);
      no_attr("data", "src", t);
      /* the elements themselves still render */
      check(
        int,
        "all three links render",
        3,
        List.count(tags(t), ~f=String.equal("a")),
      );
    },
  );

let safe_urls_kept =
  test_case(
    "Render: http(s), relative and raster data URLs are kept",
    `Quick,
    () => {
      check(
        option(string),
        "https href",
        Some("https://hazel.org"),
        attr(
          "href",
          render({|A([Href("https://hazel.org")], [Text("hazel")])|}),
        ),
      );
      check(
        option(string),
        "fragment href",
        Some("#top"),
        attr("href", render({|A([Href("#top")], [])|})),
      );
      check(
        option(string),
        "png data src",
        Some("data:image/png;base64,iVBORw0KGgo="),
        attr(
          "src",
          render({|Img([Src("data:image/png;base64,iVBORw0KGgo=")])|}),
        ),
      );
    },
  );

let svg_animation_hijack_dropped =
  test_case(
    "Render: SVG animate cannot retarget href; use is same-document",
    `Quick,
    () => {
      let t =
        render(
          {|Node("svg", [], [
            Node("animate", [Create("attributeName", "href"), Create("to", "javascript:alert(1)")], []),
            Node("use", [Href("https://evil.example/x.svg#a")], [])
          ])|},
        );
      no_attr("animate", "attributename", t);
      no_attr("use", "href", t);
      check(
        bool,
        "animate element itself renders",
        true,
        List.mem(tags(t), "animate", ~equal=String.equal),
      );
    },
  );

let safe_svg_renders =
  test_case(
    "Render: ordinary SVG still renders with its attributes",
    `Quick,
    () => {
      let t =
        render(
          {|Node("svg", [Create("viewBox", "0 0 10 10")], [Node("circle", [Create("cx", "5"), Create("cy", "5"), Create("r", "4"), Create("fill", "red")], [])])|},
        );
      check(
        bool,
        "svg present",
        true,
        List.mem(tags(t), "svg", ~equal=String.equal),
      );
      check(
        bool,
        "circle present",
        true,
        List.mem(tags(t), "circle", ~equal=String.equal),
      );
      check(
        option(string),
        "viewBox",
        Some("0 0 10 10"),
        attr("viewBox", t),
      );
      check(option(string), "fill", Some("red"), attr("fill", t));
      check(bool, "nothing refused", false, refused(t));
    },
  );

let tests = (
  "HtmlSafety",
  [
    tag_allowlist,
    url_policy,
    attr_policy,
    script_tag_not_rendered,
    script_tag_case_insensitive,
    style_tag_not_rendered,
    embedding_tags_not_rendered,
    event_handler_attrs_dropped,
    javascript_urls_dropped,
    safe_urls_kept,
    svg_animation_hijack_dropped,
    safe_svg_renders,
  ],
);
