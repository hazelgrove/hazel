open Virtual_dom.Vdom;
open Node;
open Util;

/* For Unicode graphemes (emoji, CJK, fullwidth forms) which do not conform
   to the character grid, we render them as a single cell with a width
   that matches the number of columns they occupy. This is currently
   limited to either one or two columns. Widths come from Unicode.Width,
   the same source Measured and the caret arithmetic use, so what is drawn
   and what is measured cannot drift apart.

   Invisible clusters (zero-width and bidi controls, exotic spaces) also
   get an explicit cell, labeled with their codepoint: they are measured
   as a column but would otherwise render as nothing, silently shifting
   the rest of the row off the measured grid. */

type segment =
  | Text(string)
  | Grapheme(string, Unicode.Width.t)
  | Invisible(string, Unicode.Width.t);

let px = (value: float): string => sprintf("%.3fpx", value);

let segments_for_token = (token: string): list(segment) => {
  let clusters = Unicode.Width.graphemes(token);
  clusters
  |> List.fold_left(
       ~f=
         (acc, cluster) =>
           if (String.equal(cluster, "")) {
             acc;
           } else {
             let width = Unicode.Width.classify_cluster(cluster);
             if (Unicode.is_invisible_cluster(cluster)) {
               [Invisible(cluster, width), ...acc];
             } else {
               switch (width) {
               /* A join can start with a narrow base such as a text heart. */
               | One when !Unicode.Width.has_zwj(cluster) =>
                 switch (acc) {
                 | [Text(existing), ...rest] => [
                     Text(existing ++ cluster),
                     ...rest,
                   ]
                 | []
                 | [Grapheme(_) | Invisible(_), ..._] => [
                     Text(cluster),
                     ...acc,
                   ]
                 }
               | One
               | Two => [Grapheme(cluster, width), ...acc]
               };
             };
           },
       ~init=[],
     )
  |> List.rev;
};

let to_class = (width: Unicode.Width.t): string =>
  switch (width) {
  | One => "grapheme-1col"
  | Two => "grapheme-2col"
  };

/* Chromium inserts line breaks around selected SVG text. Keep ordinary
   inline text and fit its advance after shaping, including font changes.
   The computed width excludes the transform, so scaling cannot feed back
   into the measurement. */
let fit = (run: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)) => {
  open Js_of_ocaml;
  let style = Dom_html.window##getComputedStyle(run);
  let natural = Js.to_float(Js.parseFloat(style##.width));
  let target =
    Js.to_float(
      Js.parseFloat(style##getPropertyValue(Js.string("--grapheme-width"))),
    );
  () =>
    if (Float.(natural > 0. && target > 0.)) {
      run##.style##.transform :=
        Js.string(sprintf("scaleX(%g)", target /. natural));
    };
};

let watcher =
  AfterLayout.watcher(
    Place,
    runs => {
      let writes = List.map(runs, ~f=fit);
      () => List.iter(writes, ~f=apply => apply());
    },
  );

module Fit =
  Attr.Hooks.Make_js_of_ocaml({
    module State = Unit;
    module Input = {
      type t = unit;
      let sexp_of_t = Sexplib0.Sexp_conv.sexp_of_unit;
      let combine = ((), ()) => ();
    };
    let init = ((), el) => AfterLayout.watch(watcher, el);
    let on_mount = `Do_nothing;
    let update = (~old_input as (), ~new_input as (), (), _el) => ();
    let destroy = ((), (), el) => AfterLayout.unwatch(watcher, el);
  });

let render = (~font_metrics: FontMetrics.t, token: string): list(Node.t) =>
  segments_for_token(token)
  |> List.map(~f=segment =>
       switch (segment) {
       | Text(str) => Node.text(str)
       | Grapheme(grapheme, width) =>
         let cols = Unicode.Width.columns_of_width(width);
         let width_px = font_metrics.col_width *. float_of_int(cols);
         span(
           ~attrs=[
             Attr.classes(["grapheme-cell", to_class(width)]),
             Attr.create("style", "--grapheme-width: " ++ px(width_px)),
           ],
           [
             /* A new grid width needs a fit even if the font is unchanged. */
             span(
               ~key=px(width_px),
               ~attrs=[Attr.create_hook("fit-grapheme", Fit.create())],
               [Node.text(grapheme)],
             ),
           ],
         );
       | Invisible(cluster, width) =>
         let cols = Unicode.Width.columns_of_width(width);
         let width_px = font_metrics.col_width *. float_of_int(cols);
         let hex = Printf.sprintf("%04X", Unicode.codepoint_at(cluster, 0));
         span(
           ~attrs=[
             Attr.classes([
               "grapheme-cell",
               "invisible-cell",
               to_class(width),
             ]),
             Attr.create("style", "width: " ++ px(width_px)),
             Attr.create("title", "Invisible character U+" ++ hex),
           ],
           [Node.text(hex)],
         );
       }
     );
