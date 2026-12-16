open Virtual_dom.Vdom;
open Node;
open Js_of_ocaml;
open ValueOutline;

/* Draws a ValueOutline layout. A head is the part of a row a click acts
   on: a summary opens its group, an opening or closing delimiter (with its
   label) folds it, a count shows more items. The caret beside a head shows
   only while that head is hovered (proj-probe.css). */

let closest = (el: Js.t(Dom_html.element), sel: string) =>
  Js.Opt.to_option(
    Js.Unsafe.meth_call(
      el,
      "closest",
      [|Js.Unsafe.inject(Js.string(sel))|],
    ),
  );

/* Once an open has re-rendered, scroll the drawer so the opened group
   shows, without scrolling its head out of view. */
let reveal_later = (head: Js.t(Dom_html.element), key: string): unit =>
  switch (closest(head, ".value"), closest(head, ".below-wrapper")) {
  | (Some(chip), Some(wrapper)) =>
    let reveal = () =>
      switch (
        Js.Opt.to_option(
          chip##querySelector(
            Js.string(sprintf("[data-fold=\"%s\"]", key)),
          ),
        )
      ) {
      | Some(el) =>
        let r = el##getBoundingClientRect;
        let c = wrapper##getBoundingClientRect;
        let below = r##.bottom -. c##.bottom;
        if (Float.(below > 0.)) {
          Util.JsUtil.adjust_scroll(
            wrapper,
            Float.min(below, Float.max(0., r##.top -. c##.top)),
          );
        };
      | None => ()
      };
    /* the open renders on the next frame; measure on the one after */
    let frame = f =>
      Dom_html.window##requestAnimationFrame(Js.wrap_callback(_ => f()))
      |> ignore;
    frame(() => frame(reveal));
  | _ => ()
  };

let tok = (s: string): Node.t =>
  span(~attrs=[Attr.classes(["token", "Exp"])], [text(s)]);

let head =
    (
      ~kind: string,
      ~bare=false,
      ~cursor=false,
      ~caret: option(string),
      ~on_click,
      parts: list(Node.t),
    ) =>
  span(
    ~attrs=[
      Attr.classes(
        ["fold-head", kind]
        @ (bare ? ["bare"] : [])
        @ (cursor ? ["cursor"] : []),
      ),
      /* Alt, Cmd and Ctrl clicks are the sample's (menu, pin) */
      Attr.on_click(e =>
        Js.to_bool(e##.altKey)
        || Util.Key.meta_held(e)
        || Util.Key.ctrl_held(e)
          ? Effect.Ignore : on_click(e)
      ),
      /* a quick second click must not reach the sample's dbl-click
         (which toggles One/Many), nor select a word */
      Attr.on_double_click(_ => Effect.Stop_propagation),
      Attr.on_mousedown(evt => {
        let detail: int = Js.Unsafe.get(evt, "detail");
        detail > 1 ? Effect.Prevent_default : Effect.Ignore;
      }),
    ],
    (
      switch (caret) {
      | Some(c) => [
          span(~attrs=[Attr.classes(["fold-caret"])], [text(c)]),
        ]
      | None => []
      }
    )
    @ parts,
  );

let row = (nodes: list(Node.t)) =>
  div(~attrs=[Attr.classes(["fold-row"])], nodes);

let rec view =
        (
          ~cursor: option(string)=None,
          ~on_fold: (string, bool) => Effect.t(unit),
          ~on_show: (string, int) => Effect.t(unit),
          ~view_seg: Segment.t => Node.t,
          o: out,
        )
        : Node.t => {
  let recur = view(~cursor, ~on_fold, ~on_show, ~view_seg);
  let is_cursor = (id: string): bool =>
    Option.equal(String.equal, cursor, Some(id));
  let label_tok = l =>
    Option.to_list(Option.map(l, ~f=l => tok(prefix(Some(l)))));
  let suffix_tok = s => String.is_empty(s) ? [] : [tok(s)];
  let more = (key, hidden, next) =>
    head(
      ~kind="more",
      ~cursor=is_cursor(key ++ "#more"),
      ~caret=None,
      ~on_click=_ => on_show(key, next),
      [tok(count_note(hidden))],
    );
  let open_ = (key, e: Js.t(Dom_html.mouseEvent)) => {
    /* read now: currentTarget is unset once dispatch ends */
    let head = Js.Opt.to_option(e##.currentTarget);
    Effect.Many([
      on_fold(key, true),
      Effect.of_sync_fun(
        () => Option.iter(head, ~f=h => reveal_later(h, key)),
        (),
      ),
    ]);
  };
  switch (o) {
  | Row(label, Text(t), suffix) =>
    row(label_tok(label) @ [tok(Lazy.force(t))] @ suffix_tok(suffix))
  | Row(label, Summary(key, t), suffix) =>
    row(
      [
        head(
          ~kind="summary",
          ~cursor=is_cursor(key),
          ~caret=Some({js|▸|js}),
          ~on_click=open_(key),
          label_tok(label) @ [tok(Lazy.force(t))],
        ),
      ]
      @ suffix_tok(suffix),
    )
  | Row(label, Pretty(key, seg, _), suffix) =>
    /* an unlabeled item's head is only its caret, which then always shows */
    let fold =
      can_fold_leaf(key)
        ? [
          head(
            ~kind="opener",
            ~bare=Option.is_none(label),
            ~cursor=is_cursor(key),
            ~caret=Some({js|▾|js}),
            ~on_click=_ => on_fold(key, false),
            label_tok(label),
          ),
        ]
        : [];
    div(
      ~attrs=[Attr.classes(["fold-row"]), Attr.create("data-fold", key)],
      fold
      @ [div(~attrs=[Attr.classes(["fold-pretty"])], [view_seg(seg)])]
      @ suffix_tok(suffix),
    );
  | Row(_, More(key, hidden, next), suffix) =>
    row([more(key, hidden, next)] @ suffix_tok(suffix))
  | Block(b) =>
    let fold = _ => on_fold(b.key, false);
    let has_opener = block_has_opener(b);
    let has_closer = block_has_closer(b);
    let opener_cursor = is_cursor(b.key);
    let opener_node =
      if (has_opener) {
        row([
          head(
            ~kind="opener",
            ~cursor=opener_cursor,
            ~caret=Some({js|▾|js}),
            ~on_click=fold,
            label_tok(b.label)
            @ (String.is_empty(b.opener) ? [] : [tok(b.opener)]),
          ),
        ]);
      } else {
        /* delimiterless chain without a label: bare caret anchored at row 0 */
        div(
          ~attrs=[Attr.classes(["fold-row", "bare-opener"])],
          [
            head(
              ~kind="opener",
              ~bare=true,
              ~cursor=opener_cursor,
              ~caret=Some({js|▾|js}),
              ~on_click=fold,
              [],
            ),
          ],
        );
      };
    let kids_nodes =
      has_opener
        ? [
          div(
            ~attrs=[Attr.classes(["fold-kids"])],
            List.map(~f=recur, b.kids),
          ),
        ]
        : List.map(~f=recur, b.kids);
    let closer_nodes =
      has_closer
        ? [
          row(
            [
              head(
                ~kind="closer",
                ~caret=None,
                ~on_click=fold,
                [tok(b.closer)],
              ),
            ]
            @ suffix_tok(b.suffix),
          ),
        ]
        : [];
    div(
      ~attrs=[
        Attr.classes(["fold-block"]),
        Attr.create("data-fold", b.key),
      ],
      [opener_node] @ kids_nodes @ closer_nodes,
    );
  | Packed(rows) =>
    div(
      ~attrs=[Attr.classes(["fold-packed"])],
      List.map(rows, ~f=toks =>
        row(
          List.mapi(toks, ~f=(i, t) =>
            (i > 0 ? [tok(" ")] : [])
            @ [
              switch (t) {
              | Item(s) => tok(s)
              | PackedMore(key, hidden, next) => more(key, hidden, next)
              },
            ]
          )
          |> List.concat,
        )
      ),
    )
  };
};

/* The root has class `code` so ProbeProj.pos_rel_to_target measures
   shift-drags from it, as it does for printed samples. */
let mk =
    (~cursor: option(string)=None, ~on_fold, ~on_show, ~view_seg, o: out)
    : Node.t =>
  div(
    ~attrs=[Attr.classes(["code", "fold-outline"])],
    [
      div(
        ~attrs=[Attr.classes(["code-text"])],
        [view(~cursor, ~on_fold, ~on_show, ~view_seg, o)],
      ),
    ],
  );
