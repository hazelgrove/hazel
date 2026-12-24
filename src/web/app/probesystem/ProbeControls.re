open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;
open Haz3lcore;

/* Controls and reference entries shared by the probe sidebar and tutorials. */
[@deriving eq]
type feature =
  /* toggles */
  | AutoProbe
  | SamplesToggle
  /* print console mode switch */
  | Console
  /* quick-ref: actions */
  | AddProbe
  | SeeVars
  | Pin
  | StepInto
  /* quick-ref: navigation */
  | NavSamples
  | NavProbes
  | Resize
  /* quick-ref: focus */
  | ExpandProbe
  | FocusProbe
  | FocusEditor
  /* quick-ref icon legend */
  | IconEmpty
  | IconPinHidden
  | IconOutsideFocus
  /* color legend panel */
  | Legend;

let mem = (flags: list(feature), f: feature) =>
  List.mem(flags, f, ~equal=equal_feature);

let kbd = (shortcut: string) => span_c("kbd-badge", [text(shortcut)]);

let arrow_icon =
    (
      direction: [
        | `Left
        | `Right
        | `Up
        | `Down
      ],
    ) => {
  let dir_cls =
    switch (direction) {
    | `Left => "left"
    | `Right => "right"
    | `Up => "up"
    | `Down => "down"
    };
  span(~attrs=[clss(["arrow-icon", dir_cls])], []);
};

/* The key that runs an action now, whether the default or the user's own */
let key_of = (~globals: Globals.t): (ShortcutAction.t => option(string)) =>
  ShortcutAction.key_label(~overrides=globals.settings.shortcut_overrides);

let auto_probe_toggle = (~globals: Globals.t, ~is_new: bool) => {
  let mode_now = globals.settings.autoprobe_mode;
  let segment = (label, mode: AutoProbe.t) =>
    div(
      ~attrs=[
        clss(
          ["segment"] @ (AutoProbe.equal(mode, mode_now) ? ["active"] : []),
        ),
        Attr.on_pointerdown_js_of_ocaml(_ =>
          globals.inject_global(Set(SetAutoprobe(mode)))
        ),
      ],
      [text(label)],
    );
  div(
    ~attrs=[clss(["toggle-group"] @ (is_new ? ["qr-new"] : []))],
    [
      div_c(
        "toggle-label",
        [
          text("Auto Probe"),
          ...key_of(~globals, AutoProbe)
             |> Option.map(~f=kbd)
             |> Option.to_list,
        ],
      ),
      /* Caret (follow-the-cursor) mode still exists in the logic but is
       * hidden from the toggle for now. */
      div_c(
        "segmented-control",
        [segment("Off", Off), segment("All", All)],
      ),
      div_c(
        "legend-tooltip",
        [text("Off, or probe the whole program (All).")],
      ),
    ],
  );
};

let samples_toggle = (~explain_this_inject, ~is_new: bool) => {
  /* Each segment sets its mode, like Auto Probe's: a toggle flipped the
     mode on a click of the segment already active */
  let segment = (label, mode: Language.Sample.Window.mode) => {
    let active =
      switch (ProbeProj.Settings.s^.window, mode) {
      | (Single, Single)
      | (Many, Many) => true
      | (Single, Many)
      | (Many, Single) => false
      };
    div(
      ~attrs=[
        clss(["segment"] @ (active ? ["active"] : [])),
        Attr.on_pointerdown_js_of_ocaml(_ =>
          if (active) {
            Effect.Ignore;
          } else {
            ProbeProj.Settings.go(SetWindow(mode));
            explain_this_inject(ExplainThisUpdate.SpecificityOpen(true));
          }
        ),
      ],
      [text(label)],
    );
  };
  div(
    ~attrs=[clss(["toggle-group"] @ (is_new ? ["qr-new"] : []))],
    [
      div_c(
        "toggle-label",
        [
          text("Samples"),
          span(
            ~attrs=[clss(["qr-when-focused", "kbd-badge"])],
            [text({js|␣|js})],
          ),
        ],
      ),
      div(
        ~attrs=[clss(["segmented-control"])],
        [segment("One", Single), segment("Many", Many)],
      ),
      div_c(
        "legend-tooltip",
        [text("Show at most one sample per probe, or all at once.")],
      ),
    ],
  );
};

let quick_ref_row =
    (
      ~shortcut=?,
      ~click_shortcut=?,
      ~click_shortcut2=?,
      ~badge_cls=?,
      ~row_clss: list(string)=[],
      action: string,
      how: list(Node.t),
    ) => {
  let wrap_cls = (nodes: list(Node.t)) =>
    switch (badge_cls) {
    | Some(cls) => [span(~attrs=[clss([cls])], nodes)]
    | None => nodes
    };
  let badge_nodes =
    switch (shortcut, click_shortcut) {
    | (Some(s), _) => wrap_cls([kbd(s)])
    | (_, Some(s)) =>
      wrap_cls(
        [kbd(s)]
        @ (
          switch (click_shortcut2) {
          | Some(s2) => [kbd(s2)]
          | None => []
          }
        ),
      )
    | _ => []
    };
  Node.tr(
    ~attrs=[clss(row_clss)],
    [
      Node.td(~attrs=[clss(["qr-action"])], [text(action)]),
      Node.td(
        ~attrs=[clss(["qr-how"])],
        [span_c("qr-how-text", how)] @ badge_nodes,
      ),
    ],
  );
};

let quick_ref_divider =
  Node.tr([
    Node.td(
      ~attrs=[Attr.create("colspan", "2"), clss(["qr-divider"])],
      [],
    ),
  ]);

let qr_row =
    (~globals, ~meta, ~new_flags: list(feature), f: feature): option(Node.t) => {
  let row_clss = mem(new_flags, f) ? ["qr-new"] : [];
  switch (f) {
  | AddProbe =>
    Some(
      quick_ref_row(
        ~row_clss,
        ~shortcut=?key_of(~globals, Probe),
        ~badge_cls="qr-add-probe",
        "Add/remove probe",
        [text("Right-click term")],
      ),
    )
  | SeeVars =>
    Some(
      quick_ref_row(
        ~row_clss,
        ~click_shortcut="/",
        ~badge_cls="qr-when-focused",
        "See env/args",
        [text("Alt-click sample")],
      ),
    )
  | Pin =>
    Some(
      quick_ref_row(
        ~row_clss,
        ~click_shortcut="P",
        ~badge_cls="qr-when-focused",
        "Pin call",
        [text({js|Right-click sample › Pin|js})],
      ),
    )
  | StepInto =>
    Some(
      quick_ref_row(
        ~row_clss,
        ~click_shortcut={js|↩|js},
        ~badge_cls="qr-when-focused",
        "Step into call",
        [text({js|Right-click sample › Step|js})],
      ),
    )
  | NavSamples =>
    Some(
      quick_ref_row(
        ~row_clss,
        ~click_shortcut={js|←|js},
        ~click_shortcut2={js|→|js},
        ~badge_cls="qr-when-focused",
        "Navigate samples",
        [text("Click "), arrow_icon(`Left), arrow_icon(`Right)],
      ),
    )
  | NavProbes =>
    Some(
      quick_ref_row(
        ~row_clss,
        ~click_shortcut={js|↑|js},
        ~click_shortcut2={js|↓|js},
        ~badge_cls="qr-when-focused",
        "Navigate probes",
        [text("Click sample")],
      ),
    )
  | Resize =>
    Some(
      quick_ref_row(
        ~row_clss,
        ~click_shortcut={js|⇧←|js},
        ~click_shortcut2={js|⇧→|js},
        ~badge_cls="qr-when-focused",
        "Resize sample",
        [text("Drag sample")],
      ),
    )
  | ExpandProbe =>
    Some(
      quick_ref_row(
        ~row_clss,
        ~click_shortcut=meta ++ {js|↓|js},
        ~click_shortcut2=meta ++ {js|↑|js},
        ~badge_cls="qr-when-focused",
        "Expand probe",
        [text("Click "), arrow_icon(`Down)],
      ),
    )
  | FocusProbe =>
    Some(
      quick_ref_row(
        ~row_clss,
        ~shortcut=meta ++ {js|↩|js},
        ~badge_cls="qr-focus-probe",
        "Focus probe",
        [text("Click sample")],
      ),
    )
  | FocusEditor =>
    Some(
      quick_ref_row(
        ~row_clss,
        ~click_shortcut=meta ++ {js|↩|js},
        ~click_shortcut2="Esc",
        ~badge_cls="qr-when-focused",
        "Focus editor",
        [text("Click editor")],
      ),
    )
  /* Shown elsewhere: as toggles, or in the icon and color legends */
  | AutoProbe
  | SamplesToggle
  | Console
  | IconEmpty
  | IconPinHidden
  | IconOutsideFocus
  | Legend => None
  };
};

let qr_table_rows =
    (~globals, ~new_flags: list(feature), flags: list(feature))
    : list(Node.t) => {
  let meta = Util.Os.is_mac^ ? {js|⌘|js} : "Ctrl+";
  let group = (features: list(feature)) =>
    features
    |> List.filter(~f=f => mem(flags, f))
    |> List.filter_map(~f=qr_row(~globals, ~meta, ~new_flags));
  let groups =
    [
      group([AddProbe, SeeVars, Pin, StepInto]),
      group([NavSamples, NavProbes, Resize]),
      group([ExpandProbe, FocusProbe, FocusEditor]),
    ]
    |> List.filter(~f=g => !List.is_empty(g));
  switch (groups) {
  | [] => []
  | [first, ...rest] =>
    first @ List.concat_map(rest, ~f=g => [quick_ref_divider, ...g])
  };
};

let quick_ref_panel =
    (
      ~globals: Globals.t,
      ~context_clss: list(string),
      ~new_flags: list(feature)=[],
      flags: list(feature),
    )
    : list(Node.t) => {
  let rows = qr_table_rows(~globals, ~new_flags, flags);
  let icon = (f, glyph) =>
    mem(flags, f)
      ? [
        div(
          ~attrs=[clss(mem(new_flags, f) ? ["qr-new"] : [])],
          [text(glyph)],
        ),
      ]
      : [];
  let icons =
    icon(IconEmpty, {js|∅ = never evaluated|js})
    @ icon(IconPinHidden, {js|⍟ = hidden by pin|js})
    @ icon(IconOutsideFocus, {js|⊖ = outside focus|js});
  List.is_empty(rows) && List.is_empty(icons)
    ? []
    : [
      div(
        ~attrs=[clss(["quick-ref", "panel"] @ context_clss)],
        [
          div_c("title", [text("Quick Reference")]),
          Node.table(~attrs=[clss(["qr-table"])], rows),
        ]
        @ (List.is_empty(icons) ? [] : [div_c("qr-icons", icons)]),
      ),
    ];
};
