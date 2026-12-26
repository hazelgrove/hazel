open Language;

module C = Language.BuiltinsADT.Color;
module CS = Language.BuiltinsColorScheme;

/* The Colors config slide.

   The program itself is `hazel-programs/config/colors.hz` -- plain, committed,
   hand-editable Hazel text, embedded here at compile time the way the
   documentation slides are. It is not generated: a generator cannot emit
   comments, and the layering is much easier to read stated directly.

   The SHAPE of the theme that program produces lives in
   Language.BuiltinsColorScheme, decomposed into named types the slide can
   annotate with. This module is the CSS side of the same contract: the
   `aliases` table below fans each of those fields out to the custom
   properties the stylesheets actually read, `all_targets` is that output list,
   and the read-back walks the evaluated slide from one to the other.

   Test_ColorConfiguration pins the join -- both that the slide type-checks
   against the contract with no static errors, and that evaluating it yields
   exactly these variables. */

let source: Haz3lcore.PersistentZipper.t =
  Haz3lcore.PersistentZipper.of_slide_text([%blob "../colors.hz"]);

/* ── Hazel field -> CSS custom properties ───────────────────────────────

   A field sets the properties listed against it, and a field with no entry
   sets the single property of its own name, so the slide's names need not be
   the CSS names.

   A PALETTE field never sets a property of its own name: the palette reaches
   CSS only through the semantic names below, which makes "components consume
   roles, not the palette" true by construction rather than by lint. The palette is still a first-class layer in the slide
   and in `ColorPalette`; it is just not a CSS namespace.

   That indirection is what lets one semantic field stand in for a family of
   CSS names -- `token-inconsistent`, `token-rul` and `token-exp` are three
   properties carrying one decision -- without the slide having to name all
   three. It also pins the properties whose names would otherwise follow a
   role's: renaming a role must not rename a CSS variable, so a renamed role
   keeps a row here naming the property it always wrote. */
let aliases: list(((string, string), list(string))) = [
  (
    ("palette", "surface-2"),
    [
      "shard_projector",
      "token-secondary",
      "shard-caret-exp",
      "shard-exp",
      "shard-rul",
      "shard-any",
      "border-raised",
      "surface-raised",
      "df-zebra-bg",
      "table-header-bg",
      "cell-result",
    ],
  ),
  (
    ("palette", "error-1"),
    [
      "shadow-selected",
      "shadow-any",
      "eval-exception",
      "ci-status-error-bkg",
      "test-fail-active",
      "shadow-error-soft",
      "surface-error-soft",
    ],
  ),
  (
    ("palette", "ink"),
    [
      "menu-item-text",
      "token-exp",
      "token-inconsistent",
      "token-rul",
      "surface-inverse",
      "text-default",
      "border-inverse",
      "code-text",
      "token-mod",
    ],
  ),
  (
    ("palette", "error-2"),
    [
      "cell-selected-accent",
      "caret-color",
      "error-hole-stroke",
      "test-fail",
      "border-error",
      "shadow-error",
      "surface-error",
      "text-error",
    ],
  ),
  (
    ("palette", "code-background"),
    [
      "toggle-knob",
      "textarea-indicated",
      "test-percent-text",
      "border-seam",
      "surface-code",
      "text-inverse",
      "df-bg",
    ],
  ),
  (
    ("palette", "frame-1"),
    [
      "menu-scroll-track",
      "cell-result-hidden",
      "cell-idle-accent",
      "test-indet-active",
      "border-soft",
      "shadow-soft",
      "surface-shard",
      "text-faint",
    ],
  ),
  (
    ("palette", "frame-2"),
    [
      "menu-outline",
      "menu-scroll-thumb",
      "test-indet",
      "border-default",
      "surface-shard-strong",
    ],
  ),
  (
    ("palette", "frame-4"),
    [
      "menu-icon",
      "menu-group-name",
      "cell-result-text",
      "border-stronger",
      "surface-accent-strong",
      "text-strong",
      "context-meter-track",
      "editor-mode-text",
      "select-text",
    ],
  ),
  (
    ("palette", "surface-3"),
    [
      "main-bkg",
      "live-env-bkg",
      "surface-sunken",
      "text-sunken",
      "border-sunken",
    ],
  ),
  (
    ("palette", "error-3"),
    [
      "token-any",
      "eval-exception-stroke",
      "ci-status-error-text",
      "border-error-strong",
      "surface-error-strong",
      "text-error-strong",
    ],
  ),
  (
    ("palette", "success"),
    [
      "primary-accent",
      "test-pass",
      "exp-indicated",
      "dynamic-token",
      "border-success",
      "shadow-success",
      "surface-success",
      "text-success",
      "fold-accent",
    ],
  ),
  (
    ("palette", "type"),
    [
      "token-typ",
      "main-indicated",
      "border-typ",
      "shadow-typ",
      "text-typ",
      "token-sig",
    ],
  ),
  (
    ("palette", "pattern"),
    [
      "token-pat",
      "pat-indicated",
      "shadow-pat",
      "text-pat",
      "surface-pat",
      "token-mpat",
    ],
  ),
  (("palette", "none"), ["main-scroll-track", "surface-none", "text-none"]),
  (
    ("palette", "black"),
    [
      "token-explicit-hole-shadow",
      "border-black",
      "text-black",
      "surface-black",
    ],
  ),
  (
    ("palette", "attention-3"),
    [
      "token-explicit-hole",
      "border-highlight-strong",
      "surface-highlight-strong",
    ],
  ),
  (("palette", "type-pattern"), ["token-tpat", "text-tpat"]),
  (("palette", "label"), ["token-label", "surface-label"]),
  (
    ("palette", "success-soft"),
    ["test-pass-active", "surface-success-soft"],
  ),
  (("menu", "background"), ["menu-bkg", "test-panel-bkg"]),
  (("menu", "divider"), ["menu-divider"]),
  (("palette", "divider"), ["CREASE"]),
  (("menu", "shadow"), ["menu-shadow"]),
  (("palette", "overlay-shadow"), ["SHADOW"]),
  (("cursor", "connector"), ["shard-lines-exp", "shard-lines-rul"]),
  (("cursor", "pattern"), ["shard-caret-pat", "shard-pat"]),
  (("cursor", "type"), ["shard-caret-typ", "shard-typ"]),
  (("cursor", "type-pattern"), ["shard-caret-tpat", "shard-tpat"]),
  (("hole", "error"), ["error-hole-fill"]),
  (("palette", "error-hole"), ["ERRHOLE"]),
  (("menu", "nut"), ["nut-menu"]),
  (("menu", "hover"), ["menu-item-hover-bkg", "light-page-color"]),
  (("chrome", "background"), ["ui-bkg"]),
  (("chrome", "heading"), ["ui-header-text"]),
  (("chrome", "muted-text"), ["text-muted"]),
  (("chrome", "toggle-track"), ["toggle-track"]),
  (("chrome", "meter"), ["context-meter-fill"]),
  (("chrome", "table-row-hover"), ["df-hover-bg"]),
  (("editor", "cell"), ["cell-active"]),
  (("editor", "scrollbar"), ["main-scroll-thumb"]),
  (("editor", "buffer"), ["token-buffer"]),
  (("editor", "derivation"), ["token-drv"]),
  (("editor", "locked-cell"), ["cell-exercises-border"]),
  (("cursor", "derivation"), ["shard-drv"]),
  (("cursor", "module"), ["shard-caret-mod", "shard-mod"]),
  (("cursor", "signature"), ["shard-caret-sig", "shard-sig"]),
  (("cursor", "module-pattern"), ["shard-caret-mpat", "shard-mpat"]),
  (("hole", "empty"), ["empty-hole-fill"]),
  (("hole", "empty-edge"), ["empty-hole-stroke"]),
  (("hole", "warning"), ["warning-hole-fill", "ci-status-warning-bkg"]),
  (
    ("hole", "warning-edge"),
    ["warning-hole-stroke", "ci-status-warning-text"],
  ),
  (("problems", "row"), ["hole-fill"]),
  (("problems", "row-edge"), ["hole-stroke"]),
  (("problems", "row-active"), ["hole-active"]),
  (("results", "divider"), ["cell-result-border"]),
  (("results", "reused"), ["incremental-frozen"]),
  (("results", "reused-edge"), ["incremental-frozen-edge"]),
  (("results", "sweep"), ["incremental-active-sweep"]),
  (("results", "pending"), ["incremental-pending"]),
  (("results", "pending-edge"), ["incremental-pending-edge"]),
  (("results", "step-next"), ["step-next-fill"]),
  (("inspector", "badge"), ["ci-icon-bkg"]),
  (("inspector", "text"), ["ci-status-text"]),
  (("inspector", "separator"), ["context-inspector-colon"]),
  (("palette", "probe-value"), ["exp-base"]),
  (("palette", "probe-value-edge"), ["exp-shadow"]),
  (("palette", "probe-pattern"), ["pat-base"]),
  (("palette", "probe-pattern-edge"), ["pat-shadow"]),
  (("palette", "probe-application"), ["exp-ap"]),
  (("palette", "probe-timeline"), ["pat-cell"]),
  (("probe", "depth"), ["depth-shadow"]),
  (("probe", "caller"), ["sample-above-bg"]),
  (("probe", "caller-text"), ["sample-above-text"]),
  (("probe", "caller-edge"), ["sample-above-shadow"]),
  (("probe", "caller-related-text"), ["sample-above-related-text"]),
  (("probe", "callee"), ["sample-below-bg"]),
  (("probe", "callee-text"), ["sample-below-text"]),
  (("probe", "callee-edge"), ["sample-below-shadow"]),
  (("probe", "other"), ["sample-neutral-bg"]),
  (("probe", "other-text"), ["sample-neutral-text"]),
  (("probe", "other-edge"), ["sample-neutral-shadow"]),
  (("probe", "focus-text"), ["sample-focus-text"]),
  (("probe", "focus-keyboard"), ["sample-focus-keyboard-bg"]),
  (("probe", "off"), ["sample-off-bg"]),
  (("probe", "off-text"), ["sample-off-text"]),
  (("probe", "off-edge"), ["sample-off-shadow"]),
  (("probe", "drawer-edge"), ["probe-drawer-edge"]),
  (("probe", "drawer-fade"), ["probe-drawer-fade"]),
  (("editor", "waiting-1"), ["llm-waiting-1"]),
  (("editor", "waiting-2"), ["llm-waiting-2"]),
  (("editor", "waiting-3"), ["llm-waiting-3"]),
  (("editor", "waiting-4"), ["llm-waiting-4"]),
  (("editor", "waiting-5"), ["llm-waiting-5"]),
  (("editor", "waiting-6"), ["llm-waiting-6"]),
  (("results", "reused-glow"), ["incremental-frozen-glow"]),
  (("agent", "banner"), ["agent-banner"]),
  (("agent", "banner-edge"), ["agent-banner-edge"]),
  (("hole", "error-backing"), ["simple-error-backing"]),
  (("hole", "warning-backing"), ["simple-warning-backing"]),
  (("palette", "statics-background"), ["main-base"]),
  (("palette", "statics-edge"), ["main-shadow"]),
  (("projector", "fold-background"), ["fold-bkg"]),
  (("completion", "chip-text"), ["quiver-chip-text"]),
  (("completion", "later-text"), ["quiver-chip-text-faded"]),
  (
    ("completion", "later-text-at-caret"),
    ["quiver-chip-text-faded-atcaret"],
  ),
  (("palette", "textarea-margin"), ["textarea-v-stripe"]),
  (("palette", "textarea-rule"), ["textarea-h-stripe"]),
  (("palette", "textarea-rule-selected"), ["textarea-h-strip-selected"]),
  (("editor", "string"), ["token-string-lit", "token-incomplete"]),
  (("editor", "comment"), ["token-comment"]),
  (("editor", "selection"), ["shard-selected"]),
  (
    ("palette", "attention-1"),
    ["surface-highlight-soft", "shard-selected-expanded"],
  ),
  (
    ("palette", "attention-2"),
    ["border-highlight", "shadow-highlight", "surface-highlight"],
  ),
  (
    ("palette", "attention-4"),
    ["border-warning", "surface-warning", "text-warning"],
  ),
  (("palette", "doc-1"), ["surface-highlight-a", "text-doc-1"]),
  (("palette", "doc-2"), ["surface-highlight-b", "text-doc-2"]),
  (("palette", "doc-3"), ["surface-highlight-c", "text-doc-3"]),
  (("palette", "doc-6"), ["surface-highlight-f", "text-doc-6"]),
  (("palette", "doc-5"), ["surface-highlight-e", "text-doc-5"]),
  (("palette", "doc-4"), ["surface-highlight-d", "text-doc-4"]),
  (
    ("palette", "frame-3"),
    [
      "border-strong",
      "shadow-strong",
      "surface-accent",
      "text-accent",
      "explain-this-expander",
    ],
  ),
  (("palette", "info"), ["text-info"]),
  (
    ("palette", "info-strong"),
    ["border-info", "surface-info", "text-info-strong"],
  ),
  (
    ("palette", "success-muted"),
    ["border-success-muted", "shadow-success-muted", "text-success-muted"],
  ),
  (
    ("palette", "surface-1"),
    ["border-surface", "surface-default", "text-surface"],
  ),
  (("palette", "surface-4"), ["surface-deep"]),
];

/* Every field a themer can set, as (group, name). The pair is the key: short
   names are the point -- `menu.background` and `chrome.background` are two
   different colors and should not have to be spelled apart. */
let field_names: list((string, string)) =
  List.map(~f=n => ("palette", n), CS.palette)
  @ List.concat_map(
      ~f=((group, members)) => List.map(~f=n => (group, n), members),
      CS.role_groups,
    );

let targets_of = (group: string, name: string): list(string) =>
  List.Assoc.find(
    aliases,
    (group, name),
    ~equal=Tuple2.equal(~eq1=String.equal, ~eq2=String.equal),
  )
  |> Option.value(~default=[name]);

/* Not colors: the two flags the theme declares (see BuiltinsColorScheme).

   Polarity is forwarded to the standard `color-scheme` property, so native
   controls -- scrollbars, <select> popups, the caret in text inputs -- invert
   with the theme instead of staying light on a dark editor. Contrast has no
   standard property behind it, so it is published for stylesheets to read. */
let polarity_target = "hazel-color-scheme";
let contrast_target = "hazel-contrast";

/* Not a color: the livelit syntax toggle's look (BuiltinsColorScheme's
   reveal_field, + Eye + Triangle + Chevron + Nut). Published as the glyphs themselves, so a stylesheet draws
   them with `content: var(...)`; [reveal_style] names the choice, for
   anything that wants to branch on it. An unknown name is the eye. */
let reveal_style_target = "hazel-livelit-reveal";
let reveal_closed_target = "livelit-reveal-closed";
let reveal_open_target = "livelit-reveal-open";
let reveal_strike_target = "livelit-reveal-strike";
/* How far the open glyph is turned, and how large the glyph is drawn:
   a text glyph is smaller than the eye's emoji. */
let reveal_turn_target = "livelit-reveal-turn";
let reveal_size_target = "livelit-reveal-size";
let reveal_targets = [
  reveal_style_target,
  reveal_closed_target,
  reveal_open_target,
  reveal_strike_target,
  reveal_turn_target,
  reveal_size_target,
];
let reveal_vars = (style: string): list((string, string)) => {
  let eye = "\"\xF0\x9F\x91\x81\xEF\xB8\x8F\"";
  let (style, closed, opened, strike, turn, size) =
    switch (style) {
    /* right while hidden, down while shown: the disclosure triangle */
    | "triangle" => (
        "triangle",
        "\"\xE2\x96\xB8\"",
        "\"\xE2\x96\xBE\"",
        "0px",
        "0deg",
        "1.3em",
      )
    /* the same, lighter: one angle, turned down while shown */
    | "chevron" => (
        "chevron",
        "\"\xE2\x9D\xAF\"",
        "\"\xE2\x9D\xAF\"",
        "0px",
        "90deg",
        "0.9em",
      )
    /* the hazelnut: shut, then its cap lifted off (RevealNut) */
    | "nut" => ("nut", RevealNut.shut, RevealNut.open_, "0px", "0deg", "1em")
    | _ => ("eye", eye, eye, "1.5px", "0deg", "1em")
    };
  [
    (reveal_style_target, style),
    (reveal_closed_target, closed),
    (reveal_open_target, opened),
    (reveal_strike_target, strike),
    (reveal_turn_target, turn),
    (reveal_size_target, size),
  ];
};

/* Not a color: how Gamma offers a long type in full (BuiltinsColorScheme's
   gamma_unfold_field, + Always + OnHover + RightClick), published as
   always, hover or right-click. Gamma reads the applied value back
   (gamma_unfold, set by ConfigurationMode.apply_colors) to class its box,
   and the stylesheet branches on the class: a custom property's value is
   not something a selector can test. An unknown name is always. */
let gamma_unfold_target = "hazel-gamma-unfold";
let gamma_unfold_style = (ctor: string): string =>
  switch (String.lowercase(ctor)) {
  | "onhover"
  | "hover" => "hover"
  | "rightclick"
  | "right-click" => "right-click"
  | _ => "always"
  };
let gamma_unfold_vars = (ctor: string): list((string, string)) => [
  (gamma_unfold_target, gamma_unfold_style(ctor)),
];
let gamma_unfold: ref(string) = ref("always");

/* Every CSS custom property the slide is responsible for. This, not
   `field_names`, is the output contract: it is what the stylesheets consume,
   what the tests check against, and what `theme_key` must be salted with. */
let all_targets: list(string) =
  [polarity_target, contrast_target, gamma_unfold_target]
  @ reveal_targets
  @ List.concat_map(~f=((g, n)) => targets_of(g, n), field_names);

/* The type the editor threads in as `~ana`, so a slide that stops matching
   the contract goes red in the buffer. */
let expected_type = CS.typ_with_reveal;

/* A part of the value under the ascription the analysis gave it, of a
   type it does not have: evaluation leaves that ascription stuck. So it
   is for a slide saved before a field existed, whose scheme lacks the
   toggle, or with the toggle as a string. The value under it is still
   the slide's, and is read as it is. */
let rec unascribed = (v: Exp.t): Exp.t =>
  switch (v.term) {
  | Asc(e, _) => unascribed(e)
  | _ => v
  };

let entries_of = (v: Exp.t): list(Exp.t) =>
  switch (unascribed(v).term) {
  | Tuple(es) => es
  | _ => []
  };

/* One pair per CSS property a labeled field is responsible for -- usually
   one, but a field standing in for a family sets several. */
let colors_of_group =
    (group_name: string, group: Exp.t): list((string, string)) =>
  List.concat_map(
    ~f=
      (entry: Exp.t) =>
        switch (entry.term) {
        | TupLabel(l, v) =>
          switch (l.term, C.of_exp(v)) {
          | (Label(name), Some(c)) =>
            let css = C.to_css(c);
            List.map(~f=t => (t, css), targets_of(group_name, name));
          | _ => []
          }
        | _ => []
        },
    entries_of(group),
  );

/* Read the evaluated slide back out as the CSS custom properties to write.
   Both layers are emitted: stylesheets consume the role names, and the
   palette is published too, because it is what a saved user theme writes. */
let decoded_vars = (value: Exp.t): list((string, string)) =>
  List.concat_map(
    ~f=
      (section: Exp.t) =>
        switch (unascribed(section).term) {
        | TupLabel(l, body) =>
          switch (l.term) {
          | Label("palette") => colors_of_group("palette", body)
          | Label(l) when String.equal(l, CS.polarity_field) =>
            switch (Unboxing.unbox(Atom(Bool), body)) {
            | Matches(b) => [(polarity_target, b ? "dark" : "light")]
            | _ => []
            }
          | Label(l) when String.equal(l, CS.contrast_field) =>
            switch (Unboxing.unbox(Atom(Bool), body)) {
            | Matches(b) => [(contrast_target, b ? "high" : "normal")]
            | _ => []
            }
          | Label(l) when String.equal(l, CS.reveal_field) =>
            switch (unascribed(body).term) {
            /* + Eye + Triangle (CS.reveal_type) */
            | Constructor(c, _) => reveal_vars(String.lowercase(c))
            | _ =>
              /* a slide saved while the choice was a string, "triangle" */
              switch (Unboxing.unbox(Atom(String), unascribed(body))) {
              | Matches(style) => reveal_vars(style)
              | _ => []
              }
            }
          | Label(l) when String.equal(l, CS.gamma_unfold_field) =>
            switch (body.term) {
            | Constructor(c, _) => gamma_unfold_vars(c)
            | _ => []
            }
          /* roles nest one level deeper: group -> entries */
          | Label("roles") =>
            List.concat_map(
              ~f=
                (g: Exp.t) =>
                  switch (g.term) {
                  | TupLabel({ term: Label(gname), _ }, members) =>
                    colors_of_group(gname, members)
                  | _ => []
                  },
              entries_of(body),
            )
          | _ => []
          }
        | _ => []
        },
    entries_of(value),
  );

/* All of the properties, or none of them.

   A slide that yields most of a theme is worse than one that yields none: the
   editor ends up half in the user's colors and half in the stylesheet
   defaults, with no indication which is which. `apply_theme_at_startup`
   already reads `[]` as "leave the last theme up", so the empty list is the
   honest answer to a slide that cannot fill the contract. */
let css_vars_of_value = (value: Exp.t): list((string, string)) => {
  let vars = decoded_vars(value);
  /* The toggle's look is the one optional part: a Colors slide saved
     before it was a field still yields its colors, with the eye. */
  let vars =
    List.exists(vars, ~f=((t, _)) => String.equal(t, reveal_style_target))
      ? vars : vars @ reveal_vars("eye");
  /* ...and Gamma's unfold, a slide saved before it was a field: always. */
  let vars =
    List.exists(vars, ~f=((t, _)) => String.equal(t, gamma_unfold_target))
      ? vars : vars @ gamma_unfold_vars("always");
  let produced =
    List.dedup_and_sort(~compare=String.compare, List.map(~f=fst, vars));
  List.equal(
    String.equal,
    produced,
    List.dedup_and_sort(~compare=String.compare, all_targets),
  )
    ? vars : [];
};

/* The whole load path for a Colors slide: parse, analyze, evaluate, read
   back. Product code rather than a test helper because the startup path
   needs it too — and if the two ran different pipelines, the theme applied
   on load could differ from the one the slide shows.

   Total: any slide the user can save, including one that does not typecheck.
   A broken slide yields no variables (the stylesheet defaults stand); it must
   never take the app down on startup. */
let vars_of_source =
    (slide: Haz3lcore.PersistentZipper.t): list((string, string)) =>
  try({
    let zipper = Haz3lcore.PersistentZipper.unpersist(slide, ~root=Exp);
    let term = Haz3lcore.MakeTerm.from_zip_for_sem(zipper, ~root=Exp).term;
    let (_, elaborated) =
      Statics.mk(
        ~ana=expected_type,
        CoreSettings.on,
        Builtins.ctx_init(Some(Int)),
        term,
      );
    let (result, _) = Evaluator.evaluate(~env=Builtins.env_init, elaborated);
    css_vars_of_value(result);
  }) {
  | _ => []
  };
