/* The slicing bar: every type probe, then the explanation settings. */

open Poly;
open Virtual_dom.Vdom;
open Node;
open Haz3lcore;
open Language;

let last_effort: ref(JointExplain.effort) = ref(JointExplain.Med);

let view =
    (
      ~globals: Globals.t,
      ~probe: Action.probe => Ui_effect.t(unit),
      ~edit: Action.t => Ui_effect.t(unit),
      ~refresh: unit => Ui_effect.t(unit),
      ~folds_changed: bool,
      ~reset_folds: unit => Ui_effect.t(unit),
      ~dynamics: Dynamics.Map.t,
      ~syntax: CachedSyntax.t,
      z: Zipper.t,
      info_map: Statics.Map.t,
    )
    : Node.t =>
  switch (JointSlicing.current(z, info_map)) {
  | Some(_) when JointSlicing.has_probes(z) =>
    let s = JointSlicing.settings^;
    let put = (s': JointExplain.settings) => {
      JointSlicing.settings := s';
      switch (s'.mode) {
      | Minimal(e) => last_effort := e
      | Full => ()
      };
      refresh();
    };
    let switch_ = (~title, ~locked=false, label, on, act) =>
      span(
        ~attrs=[
          Attr.classes(["sb-switch"] @ (locked ? ["locked"] : [])),
          Attr.title(title),
          Attr.on_click(_ => locked ? Effect.Ignore : act()),
        ],
        [
          Widgets.toggle("", on, _ => Effect.Ignore),
          span(~attrs=[Attr.classes(["sb-switch-label"])], [text(label)]),
        ],
      );
    let segment = (~title, label, on, act) =>
      span(
        ~attrs=[
          Attr.classes(["sb-segment"] @ (on ? ["on"] : [])),
          Attr.title(title),
          Attr.on_click(_ => act()),
        ],
        [text(label)],
      );
    let minimal = s.mode != Full;
    let effort =
      switch (s.mode) {
      | Minimal(e) => e
      | Full => last_effort^
      };
    let index = (e: JointExplain.effort) =>
      switch (e) {
      | Min => 0
      | Med => 1
      | Max => 2
      };
    let of_index = i =>
      List.nth_exn(JointExplain.efforts, max(0, min(2, i)));
    let effort_title = (
      fun
      | JointExplain.Min => "min: first arm in source order, monotone by construction"
      | Med => "med: refined arm choice"
      | Max => "max: greedy pruning to a minimal slice"
    );
    let slider =
      span(
        ~attrs=[
          Attr.classes(["sb-effort"] @ (minimal ? [] : ["off"])),
          Attr.title(effort_title(effort)),
        ],
        [
          span(~attrs=[Attr.classes(["sb-label"])], [text("effort")]),
          input(
            ~attrs=[
              Attr.type_("range"),
              Attr.min(0.),
              Attr.max(2.),
              Attr.create("step", "1"),
              Attr.value(Int.to_string(index(effort))),
              Attr.on_input((_, v) =>
                put({
                  ...s,
                  mode: Minimal(of_index(int_of_string(v))),
                })
              ),
            ],
            (),
          ),
          span(
            ~attrs=[Attr.classes(["sb-ticks"])],
            List.map(JointExplain.efforts, ~f=(e: JointExplain.effort) =>
              span(
                ~attrs=[
                  Attr.classes(
                    ["sb-tick"] @ (minimal && e == effort ? ["on"] : []),
                  ),
                  Attr.on_click(_ =>
                    put({
                      ...s,
                      mode: Minimal(e),
                    })
                  ),
                ],
                [text(JointExplain.effort_name(e))],
              )
            ),
          ),
        ],
      );
    let locked = !JointExplain.toggleable(s.mode);
    let monotonic =
      switch_(
        ~title=
          locked
            ? "always monotone in this mode: narrowing a query only shrinks the slice"
            : "keep slices monotone across query changes, using the history of earlier slices",
        ~locked,
        "monotonic",
        JointExplain.monotonic(s),
        () =>
        put({
          ...s,
          monotonic: !s.monotonic,
        })
      );
    div(
      ~attrs=[Attr.id("slicing-bar"), Attr.classes(["slicing-bar"])],
      [
        ProbeShelf.view(
          ~globals,
          ~probe,
          ~refresh,
          ProbeShelf.items(~edit, ~dynamics, ~syntax, z, info_map),
        ),
        div(
          ~attrs=[Attr.classes(["sb-toggles"])],
          [
            span(
              ~attrs=[Attr.classes(["sb-group"])],
              [
                switch_(
                  ~title=
                    "fold the code outside the pinned slice; with nothing pinned, fold everything",
                  "fold",
                  JointSlicing.fold_mode^,
                  () => {
                    JointSlicing.fold_mode := ! JointSlicing.fold_mode^;
                    JointProbeMarks.bump();
                    refresh();
                  },
                ),
                folds_changed
                  ? span(
                      ~attrs=[
                        Attr.classes(["sb-action", "sb-reset"]),
                        Attr.title(
                          "folds changed by hand; click to fold to the slice again",
                        ),
                        Attr.on_click(_ => reset_folds()),
                      ],
                      [text("↺")],
                    )
                  : Node.none,
              ],
            ),
            span(
              ~attrs=[Attr.classes(["sb-group", "sb-mode"])],
              [
                segment(
                  ~title="every type source that can explain the probes",
                  "full",
                  !minimal,
                  () =>
                  put({
                    ...s,
                    mode: Full,
                  })
                ),
                segment(
                  ~title="one sufficient source per position",
                  "minimal",
                  minimal,
                  () =>
                  put({
                    ...s,
                    mode: Minimal(effort),
                  })
                ),
              ],
            ),
            slider,
            monotonic,
          ],
        ),
      ],
    );
  | _ => div([])
  };
