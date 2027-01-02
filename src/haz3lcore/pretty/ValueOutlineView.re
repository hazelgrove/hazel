/* From #2865. A fold owns its pointer and keyboard gestures. It never sends
   an edit, selection or focus action to the editor surrounding the outline. */
[@alert "-deprecated"];
open Virtual_dom.Vdom;
open Node;
open Js_of_ocaml;
open ValueOutline;

/* The last count disappears. Return to its parent's disclosure then. */
let refocus = (head: Js.t(Dom_html.element), key, more) =>
  Js.Opt.iter(
    head##closest(Js.string(".fold-outline")),
    root => {
      let frame = f =>
        Dom_html.window##requestAnimationFrame(Js.wrap_callback(_ => f()))
        |> ignore;
      let find = kind =>
        Js.Opt.to_option(
          root##querySelector(
            Js.string(
              Printf.sprintf(".%s[data-fold-head=\"%s\"]", kind, key),
            ),
          ),
        );
      let focus = () => {
        let target =
          Option.first_some(more ? find("more") : None, find("disclosure"));
        Option.iter(target, ~f=FocusEffect.focus_no_scroll);
      };
      frame(() => frame(focus));
    },
  );

let mk =
    (~tabbable=true, ~view_inline=?, ~change, ~view_seg, o: out('source)) => {
  let head = (~definition=false, ~content=?, key, choice, label) => {
    let (kind, attrs, caret) =
      switch (choice) {
      | Open(opening) => (
          "disclosure",
          [Attr.create("aria-expanded", Bool.to_string(!opening))],
          definition ? "" : opening ? "▸" : "−",
        )
      | Show(_) => ("more", [], "")
      };
    let activate = target => {
      Js.Opt.iter(target, el =>
        refocus(el, key, String.equal(kind, "more"))
      );
      Effect.Many([
        Effect.Stop_propagation,
        Effect.Prevent_default,
        change(key, choice),
      ]);
    };
    let pointer = evt =>
      !Js.to_bool(evt##.altKey)
      && !Util.Key.ctrl_held(evt)
      && !Util.Key.meta_held(evt)
      && !Js.to_bool(evt##.shiftKey);
    let name =
      switch (choice) {
      | Show(_) => label
      | Open(_) when definition => "Definition of " ++ label
      | Open(opening) =>
        let action = opening ? "Expand " : "Collapse ";
        action ++ (String.is_empty(label) ? "this entry" : "entry " ++ label);
      };
    span(
      ~attrs=[
        Attr.create("aria-label", name),
        Attr.classes(
          ["fold-head", kind] @ (definition ? ["definition-name"] : []),
        ),
        Attr.tabindex(tabbable ? 0 : (-1)),
        Attr.create("role", "button"),
        Attr.create("data-fold-head", key),
        Attr.on_pointerdown_js_of_ocaml(evt =>
          pointer(Js.Unsafe.coerce(evt))
          &&
          Js.Unsafe.coerce(evt)##.button == 0
            ? Effect.Stop_propagation : Effect.Ignore
        ),
        Attr.on_click_js_of_ocaml(evt =>
          pointer(evt) ? activate(evt##.currentTarget) : Effect.Ignore
        ),
        Attr.on_double_click_js_of_ocaml(_ => Effect.Stop_propagation),
        Attr.on_keydown_js_of_ocaml(evt =>
          switch (Util.Key.mk(KeyDown, evt)) {
          | {
              key: D("Enter" | " "),
              shift: Up,
              meta: Up,
              ctrl: Up,
              alt: Up,
              _,
            } =>
            activate(evt##.currentTarget)
          | _ => Effect.Ignore
          }
        ),
        ...attrs,
      ],
      [
        span(
          ~attrs=[
            Attr.classes(["fold-caret"]),
            Attr.create("aria-hidden", "true"),
            Attr.create("data-caret", caret),
          ],
          [],
        ),
        ...Option.value(content, ~default=[text(label)]),
      ],
    );
  };
  let row = nodes => div(~attrs=[Attr.classes(["fold-row"])], nodes);
  let prefix_nodes = (label, label_seg: option(_), extra) =>
    switch (label_seg) {
    | None => [text(label ++ extra)]
    | Some((seg, sep)) => [view_seg(seg), text(sep ++ extra)]
    };
  let rec view = o =>
    switch (o) {
    | Row(label, label_seg, Text(s, source), suffix) =>
      switch (Option.both(view_inline, source)) {
      | None => row(prefix_nodes(label, label_seg, s ++ suffix))
      | Some((render, t)) =>
        row(
          prefix_nodes(label, label_seg, "") @ [render(t), text(suffix)],
        )
      }
    | Row(label, label_seg, Segment(seg), suffix) =>
      row(
        prefix_nodes(label, label_seg, "") @ [view_seg(seg), text(suffix)],
      )
    | Row(label, label_seg, Summary(key, s), suffix) =>
      row([
        head(
          ~content=prefix_nodes(label, label_seg, s),
          key,
          Open(true),
          label ++ s,
        ),
        text(suffix),
      ])
    | Row(label, label_seg, Reference(key, s, seg, _), suffix) =>
      row(
        prefix_nodes(label, label_seg, "")
        @ [
          head(
            ~definition=true,
            ~content=?Option.map(seg, ~f=seg => [view_seg(seg)]),
            key,
            Open(true),
            s,
          ),
          text(suffix),
        ],
      )
    | Row(label, label_seg, Pretty(key, seg, _), suffix) =>
      row([
        head(
          ~content=prefix_nodes(label, label_seg, ""),
          key,
          Open(false),
          label,
        ),
        div(~attrs=[Attr.classes(["fold-pretty"])], [view_seg(seg)]),
        text(suffix),
      ])
    | Row(_, _, More(key, hidden, next, noun), _) =>
      row([head(key, Show(next), count_note(hidden, noun))])
    | Block(b) =>
      div(
        ~attrs=[Attr.classes(["fold-block"])],
        [
          row([
            head(
              ~content=prefix_nodes(b.label, b.label_seg, b.opener),
              b.key,
              Open(false),
              b.label ++ b.opener,
            ),
          ]),
          div(
            ~attrs=[Attr.classes(["fold-kids"])],
            List.map(~f=view, b.kids),
          ),
          row([text(b.closer ++ b.suffix)]),
        ],
      )
    };
  div(
    ~attrs=[Attr.classes(["code", "fold-outline"])],
    [div(~attrs=[Attr.classes(["code-text"])], [view(o)])],
  );
};
