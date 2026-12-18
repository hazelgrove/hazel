open Alcotest;

/* #2211: the fold projector's hover view is absolutely positioned inside the
   projector's own stacking context, so it can only rise above later folds and
   code text if the projector itself is raised, and only while it shows that
   view. A permanent z-index on every fold makes them tie (later wins). */

let candidates = [
  "src/web/www/style/projectors/proj-fold.css",
  "../src/web/www/style/projectors/proj-fold.css",
  "../../src/web/www/style/projectors/proj-fold.css",
  "../../../src/web/www/style/projectors/proj-fold.css",
  "../../../../src/web/www/style/projectors/proj-fold.css",
];

let read_file = (path: string): string => {
  let ic = Stdlib.open_in_bin(path);
  let n = Stdlib.in_channel_length(ic);
  let s = Stdlib.really_input_string(ic, n);
  Stdlib.close_in(ic);
  s;
};

/* The declaration block following the first occurrence of `selector`. */
let block_after = (css: string, selector: string): option(string) =>
  switch (String.substr_index(css, ~pattern=selector)) {
  | None => None
  | Some(i) =>
    let rest = String.drop_prefix(css, i);
    switch (String.lsplit2(rest, ~on='}')) {
    | Some((block, _)) => Some(block)
    | None => Some(rest)
    };
  };

let contains = (s, sub) => String.is_substring(s, ~substring=sub);

let with_css = (f: string => unit, ()) =>
  switch (List.find(candidates, ~f=Stdlib.Sys.file_exists)) {
  | Some(path) => f(read_file(path))
  | None => fail("proj-fold.css not reachable (missing dune dep?)")
  };

let fold_not_always_raised =
  with_css(css =>
    switch (block_after(css, ".projector.fold {")) {
    | Some(b) =>
      check(
        bool,
        "base .projector.fold has no z-index",
        false,
        contains(b, "z-index"),
      )
    | None => fail("missing .projector.fold rule")
    }
  );

let fold_raised_when_open =
  with_css(css =>
    switch (block_after(css, ".projector.fold:hover")) {
    | Some(b) =>
      check(
        bool,
        "hovered fold uses the overlay z-index",
        true,
        contains(b, "z-index: var(--projector-overlay-z)"),
      )
    | None => fail("missing .projector.fold:hover rule")
    }
  );

let fold_raised_when_expanded =
  with_css(css =>
    check(
      bool,
      "double-click expanded fold (hover view without always-render) is raised",
      true,
      contains(css, ".projector.fold:has(.hover-view:not(.always-render))"),
    )
  );

let hover_above_expanded =
  with_css(css =>
    switch (
      block_after(
        css,
        ".projector.fold:has(.hover-view:not(.always-render))",
      ),
      block_after(css, ".projector.fold:hover {"),
    ) {
    | (Some(expanded), Some(hover)) =>
      check(
        bool,
        "expanded fold sits below the hovered fold",
        true,
        contains(expanded, "var(--projector-overlay-z) - 1")
        && contains(hover, "z-index: var(--projector-overlay-z);"),
      )
    | _ => fail("missing expanded or hover fold rule")
    }
  );

let tests = (
  "FoldProjectorCss",
  [
    test_case(
      "fold is not permanently raised",
      `Quick,
      fold_not_always_raised,
    ),
    test_case("open fold is raised", `Quick, fold_raised_when_open),
    test_case("expanded fold is raised", `Quick, fold_raised_when_expanded),
    test_case("hovered fold above expanded", `Quick, hover_above_expanded),
  ],
);
