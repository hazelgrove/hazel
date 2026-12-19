/* The security boundary between Hazel HTML values and the live DOM.
 *
 * HazelDOM renders values built by arbitrary Hazel programs (including
 * programs pasted in or loaded from elsewhere), and the generic constructors
 * `Node(tag, attrs, children)`, `Create(name, value)`, `BoolAttr(name, b)`,
 * `Data(name, value)`, `Href(url)` and `Src(url)` reach the DOM with
 * user-chosen strings. Everything those strings can name is checked here
 * against POSITIVE allowlists: anything not explicitly known to be inert is
 * refused. In particular:
 *
 * - tags: no script, style, iframe, object, embed, link, meta, base,
 *   template, foreignObject, ... (only the elements listed below);
 * - attributes: never an event handler (`on*`), never srcdoc, xmlns,
 *   action/formaction, srcset, ... (only the names listed below, plus
 *   `data-*` and `aria-*` with conservative character sets);
 * - URLs (href, src, xlink:href, poster, cite): only http(s), mailto,
 *   scheme-less (relative, fragment, protocol-relative) and base64 raster
 *   `data:image/(png|jpeg|gif|webp)` URLs; javascript:, vbscript:,
 *   data:text/html, data:image/svg+xml and every other scheme are refused;
 * - SVG animation elements may not retarget a URL or handler attribute
 *   (`<animate attributeName="href" to="javascript:...">`), and `<use>` may
 *   only reference fragments of the current document.
 *
 * Pure (no DOM), so it is unit-tested directly; see Test_HtmlSanitize. */

/* === Tags === */

/* HTML elements, lowercase. Deliberately absent: script, noscript, style,
   link, meta, base, title (as HTML), head, body, html, iframe, frame,
   frameset, object, embed, applet, param, portal, template, slot, math. */
let html_tags = [
  "a",
  "abbr",
  "address",
  "article",
  "aside",
  "audio",
  "b",
  "bdi",
  "bdo",
  "blockquote",
  "br",
  "button",
  "canvas",
  "caption",
  "cite",
  "code",
  "col",
  "colgroup",
  "data",
  "datalist",
  "dd",
  "del",
  "details",
  "dfn",
  "div",
  "dl",
  "dt",
  "em",
  "fieldset",
  "figcaption",
  "figure",
  "footer",
  "form",
  "h1",
  "h2",
  "h3",
  "h4",
  "h5",
  "h6",
  "header",
  "hgroup",
  "hr",
  "i",
  "img",
  "input",
  "ins",
  "kbd",
  "label",
  "legend",
  "li",
  "main",
  "mark",
  "menu",
  "meter",
  "nav",
  "ol",
  "optgroup",
  "option",
  "output",
  "p",
  "picture",
  "pre",
  "progress",
  "q",
  "rp",
  "rt",
  "ruby",
  "s",
  "samp",
  "section",
  "select",
  "small",
  "source",
  "span",
  "strong",
  "sub",
  "summary",
  "sup",
  "table",
  "tbody",
  "td",
  "textarea",
  "tfoot",
  "th",
  "thead",
  "time",
  "tr",
  "track",
  "u",
  "ul",
  "var",
  "video",
  "wbr",
];

/* SVG elements, in their canonical (case-sensitive) spelling. createElement
   on these yields an inert HTMLUnknownElement, so they are created with
   createElementNS. Names shared with HTML that matter (a, script, style) are
   absent; script and style are refused outright, `a` stays HTML.
   Deliberately absent: script, style, foreignObject (embeds arbitrary
   HTML), feImage (loads arbitrary URLs), set, mpath, switch, view. */
let svg_tags = [
  "svg",
  "g",
  "defs",
  "symbol",
  "use",
  "circle",
  "ellipse",
  "rect",
  "line",
  "polyline",
  "polygon",
  "path",
  "text",
  "tspan",
  "textPath",
  "image",
  "marker",
  "pattern",
  "mask",
  "clipPath",
  "linearGradient",
  "radialGradient",
  "stop",
  "filter",
  "feBlend",
  "feColorMatrix",
  "feComposite",
  "feDropShadow",
  "feFlood",
  "feGaussianBlur",
  "feMerge",
  "feMergeNode",
  "feMorphology",
  "feOffset",
  "feTurbulence",
  "desc",
  "title",
  "animate",
  "animateMotion",
  "animateTransform",
];

let mem = (l, x) => List.mem(l, x, ~equal=String.equal);

let is_svg_tag = (tag: string): bool => mem(svg_tags, tag);

[@deriving (show({with_path: false}), eq)]
type tag =
  | Html(string)
  | Svg(string);

/* SVG first (exact spelling: createElementNS is case-sensitive), then HTML
   (case-insensitive, as createElement is). None: refuse to render. */
let classify_tag = (tag: string): option(tag) =>
  if (is_svg_tag(tag)) {
    Some(Svg(tag));
  } else {
    let lower = String.lowercase(tag);
    mem(html_tags, lower) ? Some(Html(lower)) : None;
  };

let tag_name =
  fun
  | Html(t)
  | Svg(t) => t;

/* === URLs === */

let url_attrs = ["href", "xlink:href", "src", "poster", "cite"];

/* Raster image payloads only: SVG images can carry markup, and
   data:text/html is a document. */
let data_image_prefixes = [
  "data:image/png;base64,",
  "data:image/jpeg;base64,",
  "data:image/jpg;base64,",
  "data:image/gif;base64,",
  "data:image/webp;base64,",
];

let is_base64_char = (c: char): bool =>
  Char.is_alphanum(c)
  || Char.equal(c, '+')
  || Char.equal(c, '/')
  || Char.equal(c, '=');

/* Browsers drop ASCII whitespace and C0 controls around a URL and remove
   tab/newline inside it ("java\tscript:" is javascript:). Decide the scheme
   on the string with all of them removed, which is at least as strict. */
let squash = (s: string): string =>
  String.filter(s, ~f=c => Char.to_int(c) > 0x20 && Char.to_int(c) != 0x7f);

let is_safe_url = (url: string): bool => {
  let s = squash(url);
  let lower = String.lowercase(s);
  /* A scheme is whatever precedes the first ':' unless a '/', '?' or '#'
     comes first (then the colon is inside a relative path/query/fragment). */
  let first = chars =>
    String.lfindi(lower, ~f=(_, c) => List.mem(chars, c, ~equal=Char.equal));
  switch (first([':']), first(['/', '?', '#'])) {
  | (None, _) => true /* relative, fragment or empty */
  | (Some(colon), Some(sep)) when sep < colon => true
  | (Some(colon), _) =>
    switch (String.prefix(lower, colon)) {
    | "http"
    | "https"
    | "mailto" => true
    | "data" =>
      switch (
        List.find(data_image_prefixes, ~f=prefix =>
          String.is_prefix(lower, ~prefix)
        )
      ) {
      | Some(prefix) =>
        let payload = String.drop_prefix(s, String.length(prefix));
        String.length(payload) > 0
        && String.for_all(payload, ~f=is_base64_char);
      | None => false
      }
    | _ => false
    }
  };
};

/* === Attributes === */

/* Allowed attribute names, in canonical spelling (SVG attributes are
   case-sensitive). Matched case-insensitively. Deliberately absent: every
   on* handler, srcdoc, srcset, action, formaction, method, formmethod,
   formtarget, xmlns and xmlns:*, is, http-equiv, ping, background, data
   (object), codebase, manifest, nonce, integrity. */
let allowed_attrs = [
  // Global
  "id",
  "class",
  "style",
  "title",
  "lang",
  "dir",
  "hidden",
  "tabindex",
  "role",
  "translate",
  "draggable",
  "spellcheck",
  "contenteditable",
  "accesskey",
  // Forms & inputs
  "type",
  "name",
  "value",
  "placeholder",
  "disabled",
  "checked",
  "selected",
  "readonly",
  "required",
  "autofocus",
  "autocomplete",
  "min",
  "max",
  "step",
  "maxlength",
  "minlength",
  "pattern",
  "size",
  "multiple",
  "rows",
  "cols",
  "wrap",
  "for",
  "list",
  "accept",
  "inputmode",
  "label",
  "open",
  "high",
  "low",
  "optimum",
  // Links & media (URL-valued ones are also in url_attrs)
  "href",
  "xlink:href",
  "src",
  "poster",
  "cite",
  "alt",
  "target",
  "rel",
  "download",
  "hreflang",
  "referrerpolicy",
  "loading",
  "decoding",
  "width",
  "height",
  "controls",
  "autoplay",
  "loop",
  "muted",
  "playsinline",
  "preload",
  "kind",
  "srclang",
  "default",
  // Tables & lists
  "colspan",
  "rowspan",
  "headers",
  "scope",
  "span",
  "start",
  "reversed",
  "datetime",
  "abbr",
  // SVG: geometry & presentation
  "viewBox",
  "preserveAspectRatio",
  "x",
  "y",
  "x1",
  "y1",
  "x2",
  "y2",
  "cx",
  "cy",
  "r",
  "rx",
  "ry",
  "fx",
  "fy",
  "fr",
  "d",
  "points",
  "pathLength",
  "transform",
  "transform-origin",
  "fill",
  "fill-opacity",
  "fill-rule",
  "stroke",
  "stroke-width",
  "stroke-linecap",
  "stroke-linejoin",
  "stroke-dasharray",
  "stroke-dashoffset",
  "stroke-opacity",
  "stroke-miterlimit",
  "opacity",
  "color",
  "visibility",
  "display",
  "cursor",
  "pointer-events",
  "overflow",
  "vector-effect",
  "shape-rendering",
  "text-rendering",
  "image-rendering",
  "paint-order",
  "clip-path",
  "clip-rule",
  "clipPathUnits",
  "mask",
  "maskUnits",
  "maskContentUnits",
  "marker-start",
  "marker-mid",
  "marker-end",
  "markerWidth",
  "markerHeight",
  "markerUnits",
  "refX",
  "refY",
  "orient",
  // SVG: text
  "font-family",
  "font-size",
  "font-weight",
  "font-style",
  "text-anchor",
  "dominant-baseline",
  "alignment-baseline",
  "baseline-shift",
  "letter-spacing",
  "word-spacing",
  "text-decoration",
  "dx",
  "dy",
  "rotate",
  "textLength",
  "lengthAdjust",
  "startOffset",
  // SVG: paint servers
  "offset",
  "stop-color",
  "stop-opacity",
  "gradientUnits",
  "gradientTransform",
  "spreadMethod",
  "patternUnits",
  "patternContentUnits",
  "patternTransform",
  // SVG: filters
  "filter",
  "filterUnits",
  "primitiveUnits",
  "in",
  "in2",
  "result",
  "stdDeviation",
  "mode",
  "operator",
  "k1",
  "k2",
  "k3",
  "k4",
  "values",
  "flood-color",
  "flood-opacity",
  "lighting-color",
  "baseFrequency",
  "numOctaves",
  "seed",
  "stitchTiles",
  "radius",
  "scale",
  "edgeMode",
  // SVG: animation (attributeName is further restricted below)
  "attributeName",
  "attributeType",
  "begin",
  "dur",
  "end",
  "repeatCount",
  "repeatDur",
  "restart",
  "from",
  "to",
  "by",
  "calcMode",
  "keyTimes",
  "keySplines",
  "keyPoints",
  "additive",
  "accumulate",
  "path",
];

let canonical_attrs: Stdlib.Hashtbl.t(string, string) = {
  let table = Stdlib.Hashtbl.create(List.length(allowed_attrs));
  List.iter(allowed_attrs, ~f=a =>
    Stdlib.Hashtbl.replace(table, String.lowercase(a), a)
  );
  table;
};

/* `data-` / `aria-` followed by a non-empty run of [a-z0-9_.-]: what
   setAttribute accepts in an HTML document, minus anything exotic. */
let is_prefixed_attr = (~prefix: string, lower: string): bool =>
  String.is_prefix(lower, ~prefix)
  && String.length(lower) > String.length(prefix)
  && String.for_all(String.drop_prefix(lower, String.length(prefix)), ~f=c =>
       Char.is_lowercase(c)
       || Char.is_digit(c)
       || List.mem(['-', '_', '.'], c, ~equal=Char.equal)
     );

/* The attribute name to set, if `name` may be set at all. */
let canonical_attr_name = (name: string): option(string) => {
  let lower = String.lowercase(name);
  if (String.is_prefix(lower, ~prefix="on")) {
    None; /* event handlers: never (none is on the allowlist anyway) */
  } else if (is_prefixed_attr(~prefix="data-", lower)
             || is_prefixed_attr(~prefix="aria-", lower)) {
    Some(lower);
  } else {
    Stdlib.Hashtbl.find_opt(canonical_attrs, lower);
  };
};

let animation_tags = ["animate", "animateMotion", "animateTransform", "set"];

/* The local name an animation would write, e.g. "href" for "xlink:href". */
let local_name = (name: string): string =>
  switch (String.rsplit2(name, ~on=':')) {
  | Some((_, local)) => local
  | None => name
  };

/* Check one attribute in the context of the element (tag as it will be
   created; "" when unknown). Returns the (canonical name, value) to set, or
   an explanation of the refusal. */
let check_attr =
    (~tag: string, name: string, value: string)
    : result((string, string), string) =>
  switch (canonical_attr_name(name)) {
  | None => Error("attribute not allowed: " ++ name)
  | Some(canonical) =>
    if (mem(url_attrs, canonical) && !is_safe_url(value)) {
      Error("unsafe URL in " ++ canonical ++ ": " ++ value);
    } else if (String.equal(tag, "use")
               && mem(["href", "xlink:href"], canonical)
               && !String.is_prefix(String.strip(value), ~prefix="#")) {
      /* <use> clones whatever it references; same-document only. */
      Error(
        "<use> may only reference a fragment: " ++ value,
      );
    } else if (mem(animation_tags, tag)
               && String.equal(canonical, "attributeName")) {
      let target = value |> String.strip |> String.lowercase |> local_name;
      if (String.is_prefix(target, ~prefix="on")
          || mem(url_attrs, target)
          || String.equal(target, "style")) {
        Error("animation may not target " ++ value);
      } else {
        Ok((canonical, value));
      };
    } else {
      Ok((canonical, value));
    }
  };
