open Language;

/* HTML elements, in lower case. Deliberately absent: what runs, embeds or
   restyles (script, style, iframe, object, embed, link, meta, base, template),
   what loads (audio, video, source, track) and form, which reloads the page. */
let html_tags =
  Html.words(
    {|a abbr address article aside b bdi bdo blockquote br button caption cite
      code col colgroup data datalist dd del details dfn div dl dt em fieldset
      figcaption figure footer h1 h2 h3 h4 h5 h6 header hgroup hr i img input
      ins kbd label legend li main mark menu meter nav ol optgroup option output
      p pre progress q rp rt ruby s samp section select small span strong sub
      summary sup table tbody td textarea tfoot th thead time tr u ul var wbr|},
  );

/* SVG elements, in their case-sensitive spelling. Deliberately absent:
   script, style, foreignObject (embeds HTML), feImage (loads an address) and
   the animations, which could write an attribute after it was checked. */
let svg_tags =
  Html.words(
    {|svg g defs symbol use circle ellipse rect line polyline polygon path text
      tspan textPath image marker pattern mask clipPath linearGradient
      radialGradient stop filter feBlend feColorMatrix feComposite feDropShadow
      feFlood feGaussianBlur feMerge feMergeNode feMorphology feOffset
      feTurbulence desc title|},
  );

let mem = (l, x) => List.mem(l, x, ~equal=String.equal);

type tag =
  | Html(string)
  | Svg(string);

/* SVG first, by exact spelling, then HTML in any case, as createElementNS
   and createElement take them. */
let classify_tag = (tag: string): option(tag) => {
  let lower = String.lowercase(tag);
  if (mem(svg_tags, tag)) {
    Some(Svg(tag));
  } else if (mem(html_tags, lower)) {
    Some(Html(lower));
  } else {
    None;
  };
};

/* === Addresses === */

/* Raster images only: an SVG image can carry markup. */
let data_image_prefixes =
  List.map(["png", "jpeg", "gif", "webp"], ~f=kind =>
    "data:image/" ++ kind ++ ";base64,"
  );

let is_data_image = (url: string): bool =>
  List.exists(data_image_prefixes, ~f=prefix =>
    switch (String.chop_prefix(url, ~prefix)) {
    | Some(payload) =>
      !String.is_empty(payload)
      && String.for_all(payload, ~f=c =>
           Char.is_alphanum(c)
           || List.mem(['+', '/', '='], c, ~equal=Char.equal)
         )
    | None => false
    }
  );

/* Part of the page itself: a fragment of it, or an image written out in the
   address. Everything else, a relative path too, would be fetched. */
let is_page_address = (~tag: string, name: string, url: string): bool =>
  switch (name) {
  | "src" => is_data_image(url)
  | _ =>
    String.is_prefix(url, ~prefix="#")
    || String.equal(tag, "image")
    && is_data_image(url)
  };

/* === Styles === */

/* The CSS functions that load nothing. A list of these rather than of the
   others, as url() is only one: image-set(), src(), ... */
let css_functions =
  Html.words(
    {|rgb rgba hsl hsla hwb lab lch oklab oklch color color-mix light-dark var
      env calc min max clamp minmax repeat fit-content linear-gradient
      radial-gradient conic-gradient repeating-linear-gradient
      repeating-radial-gradient repeating-conic-gradient translate translatex
      translatey translate3d scale scalex scaley rotate rotatex rotatey rotatez
      skew skewx skewy matrix matrix3d perspective blur brightness contrast
      drop-shadow grayscale hue-rotate invert opacity saturate sepia
      cubic-bezier steps inset circle ellipse polygon|},
  );

let is_css_name_char = (c: char): bool =>
  Char.is_alphanum(c)
  || List.mem(['-', '_'], c, ~equal=Char.equal)
  || Char.to_int(c) >= 0x80;

/* Whether every function called is a known one. A backslash could spell a
   name another way (`u\72l(`), so there may be none. */
let is_safe_css = (css: string): bool =>
  !String.mem(css, '\\')
  && String.split(String.lowercase(css), ~on='(')
  |> List.drop_last
  |> Option.value(~default=[])
  |> List.for_all(~f=before => {
       let rest = String.rstrip(before, ~drop=is_css_name_char);
       let name = String.drop_prefix(before, String.length(rest));
       String.is_empty(name) || mem(css_functions, name);
     });

/* === Attributes === */

/* Deliberately absent from the lists below: on* handlers, srcdoc, srcset,
   poster, action, formaction, xmlns, is, ping, background, target. */
let url_attrs = Html.words("href xlink:href src");

/* Attributes that hold plain text, which nothing interprets. */
let text_attrs =
  Html.words(
    {|id class title lang dir hidden tabindex role translate draggable
      spellcheck type name value placeholder disabled checked selected readonly
      required autocomplete min max step maxlength minlength size multiple rows
      cols wrap for list inputmode label open high low optimum alt colspan
      rowspan headers scope span start reversed datetime abbr|},
  );

/* Attributes whose value can be CSS: style, and those of SVG. */
let css_attrs =
  Html.words(
    {|style width height viewBox preserveAspectRatio x y x1 y1 x2 y2 cx cy r rx
      ry fx fy fr d points pathLength transform transform-origin fill
      fill-opacity fill-rule stroke stroke-width stroke-linecap stroke-linejoin
      stroke-dasharray stroke-dashoffset stroke-opacity stroke-miterlimit
      opacity color visibility display cursor pointer-events overflow
      vector-effect shape-rendering text-rendering image-rendering paint-order
      clip-path clip-rule clipPathUnits mask maskUnits maskContentUnits
      marker-start marker-mid marker-end markerWidth markerHeight markerUnits
      refX refY orient font-family font-size font-weight font-style text-anchor
      dominant-baseline alignment-baseline baseline-shift letter-spacing
      word-spacing text-decoration dx dy rotate textLength lengthAdjust
      startOffset offset stop-color stop-opacity gradientUnits
      gradientTransform spreadMethod pattern patternUnits patternContentUnits
      patternTransform filter filterUnits primitiveUnits in in2 result
      stdDeviation mode operator k1 k2 k3 k4 values flood-color flood-opacity
      lighting-color baseFrequency numOctaves seed stitchTiles radius scale|},
  );

/* data-* and aria-*, of plain characters. */
let is_prefixed_attr = (lower: string): bool =>
  List.exists(["data-", "aria-"], ~f=prefix =>
    switch (String.chop_prefix(lower, ~prefix)) {
    | Some(rest) =>
      !String.is_empty(rest)
      && String.for_all(rest, ~f=c =>
           Char.is_lowercase(c)
           || Char.is_digit(c)
           || List.mem(['-', '_', '.'], c, ~equal=Char.equal)
         )
    | None => false
    }
  );

let check_attr =
    (~tag: string, name: string, value: string)
    : result((string, string), string) => {
  let lower = String.lowercase(name);
  /* The spelling to set: SVG attributes are case-sensitive. */
  let listed = List.find(~f=a => String.equal(String.lowercase(a), lower));
  switch (listed(url_attrs), listed(css_attrs)) {
  | (Some(name), _) =>
    is_page_address(~tag, name, value)
      ? Ok((name, value)) : Error("address not allowed in " ++ name)
  | (None, Some(name)) =>
    is_safe_css(value)
      ? Ok((name, value)) : Error("style not allowed in " ++ name)
  | (None, None) =>
    mem(text_attrs, lower) || is_prefixed_attr(lower)
      ? Ok((lower, value)) : Error("attribute not allowed: " ++ name)
  };
};
