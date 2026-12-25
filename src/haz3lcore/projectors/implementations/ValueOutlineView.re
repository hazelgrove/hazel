/* Uses Effect.Prevent_default, deprecated in virtual_dom v0.18 (#3124). */
[@alert "-deprecated"];

open Virtual_dom.Vdom;
open Node;
open Js_of_ocaml;
open ValueOutline;

/* Draws a ValueOutline layout. A head is the part of a row a click acts
   on: a summary opens its group, an opening or closing delimiter (with its
   label) folds it, a count shows more items. The caret beside a head shows
   only while that head is hovered or has keyboard focus (proj-probe.css).

   Tab goes from the probe through its heads, and Enter or Space does what a
   click does. The sample around the outline handles the press of a click:
   `on_key` does the same for a key. A closing delimiter repeats its opening
   one, so it is no stop. */

let closest = (el: Js.t(Dom_html.element), sel: string) =>
  Js.Opt.to_option(
    Js.Unsafe.meth_call(
      el,
      "closest",
      [|Js.Unsafe.inject(Js.string(sel))|],
    ),
  );

/* Encoded, as it is also put in quotes in a selector and a label can have any
   character. */
let path_attr = (key: path): string =>
  sexp_of_path(key) |> Sexplib.Sexp.to_string_mach |> Util.StringUtil.compress;

/* Once an open has re-rendered, scroll the drawer so the opened group
   shows, without scrolling its head out of view. */
let reveal_later = (head: Js.t(Dom_html.element), key: path): unit =>
  switch (closest(head, ".value"), closest(head, ".below-wrapper")) {
  | (Some(chip), Some(wrapper)) =>
    let reveal = () =>
      switch (
        Js.Opt.to_option(
          chip##querySelector(
            Js.string(sprintf("[data-fold=\"%s\"]", path_attr(key))),
          ),
        )
      ) {
      | Some(el) =>
        let r = el##getBoundingClientRect;
        let c = wrapper##getBoundingClientRect;
        let below = Js.to_float(r##.bottom) -. Js.to_float(c##.bottom);
        if (Float.(below > 0.)) {
          Util.JsUtil.adjust_scroll(
            wrapper,
            Float.min(
              below,
              Float.max(0., Js.to_float(r##.top) -. Js.to_float(c##.top)),
            ),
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

/* A re-render replaces the head acted on. Hands focus to its successor: for
   a group, the head that undoes the change; for a count, the next count, or
   the head of its group once every item shows. */
let refocus = (head: Js.t(Dom_html.element), ~kind: string, mark: string) =>
  Option.iter(closest(head, ".value"), ~f=chip =>
    FocusEffect.schedule_found(() => {
      let find = sel =>
        Js.Opt.to_option(
          chip##querySelector(
            Js.string(sprintf("%s[data-fold-head=\"%s\"]", sel, mark)),
          ),
        );
      let group = () => find(".fold-head:not(.more)");
      String.equal(kind, "more")
        ? Option.first_some(find(".fold-head.more"), group()) : group();
    })
  );

/* Once clicked, a head hands focus to its probe, whose keys (Space for
   One/Many, Enter to step in) then mean what they do after any click. */
let focus_probe = (head: Js.t(Dom_html.element)): unit =>
  Option.iter(
    closest(head, ".live-offside"),
    ~f=FocusEffect.focus_no_scroll,
  );

/* What the keyboard needs of a head: the path_attr it acts on, whether it is a
   Tab stop, and whether its group is open (a count has no such state). */
type stop = {
  mark: string,
  tabbable: bool,
  expanded: option(bool),
  on_key: unit => Effect.t(unit),
};

let stop_attrs = ({ mark, tabbable, expanded, _ }: stop): list(Attr.t) =>
  [
    Attr.create("data-fold-head", mark),
    Attr.create("role", "button"),
    Attr.tabindex(tabbable ? 0 : (-1)),
  ]
  @ (
    switch (expanded) {
    | Some(b) => [Attr.create("aria-expanded", Bool.to_string(b))]
    | None => []
    }
  );

/* What a click on the caret of an opened leaf without a label does. */
let fold_name = (key: path): string =>
  switch (key.up) {
  | [] => "Fold"
  | [{ through, nth, _ }, ..._] =>
    let item =
      switch (through) {
      | List => "item"
      | Tuple => "entry"
      | Ctor(_) => "argument"
      };
    sprintf("Fold %s %d", item, nth + 1);
  };

/* [name] is for a head with only its caret, which says nothing.
   [act] gets the head's element, which is unset once dispatch ends. */
let head =
    (
      ~read_only: bool,
      ~kind: string,
      ~name: option(string)=?,
      ~caret: option(string),
      ~stop: option(stop),
      ~act: option(Js.t(Dom_html.element)) => Effect.t(unit),
      parts: list(Node.t),
    ) =>
  if (read_only) {
    span(parts);
  } else {
    let on_keydown = ({ mark, on_key, _ }: stop) =>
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
          let head = Js.Opt.to_option(evt##.currentTarget);
          Option.iter(head, ~f=h => refocus(h, ~kind, mark));
          Effect.Many([
            on_key(),
            act(head),
            Effect.Stop_propagation,
            Effect.Prevent_default,
          ]);
        | _ => Effect.Ignore /* the probe's */
        }
      );
    span(
      ~attrs=
        [
          Attr.classes(
            ["fold-head", kind] @ (Option.is_some(name) ? ["bare"] : []),
          ),
          /* Alt, Cmd, Ctrl and Shift clicks are the sample's (menu, pin, width) */
          Attr.on_click_js_of_ocaml(e => {
            let head = Js.Opt.to_option(e##.currentTarget);
            Option.iter(head, ~f=focus_probe);
            Js.to_bool(e##.altKey)
            || Js.to_bool(e##.shiftKey)
            || Util.Key.meta_held(e)
            || Util.Key.ctrl_held(e)
              ? Effect.Ignore : act(head);
          }),
          /* a quick second click must not reach the sample's dbl-click
             (which toggles One/Many), nor select a word */
          Attr.on_double_click_js_of_ocaml(_ => Effect.Stop_propagation),
          Attr.on_mousedown_js_of_ocaml(evt => {
            let detail: int = Js.Unsafe.get(evt, "detail");
            detail > 1 ? Effect.Prevent_default : Effect.Ignore;
          }),
        ]
        @ Option.to_list(Option.map(name, ~f=Attr.create("aria-label")))
        @ (
          switch (stop) {
          | Some(s) => stop_attrs(s) @ [on_keydown(s)]
          | None => []
          }
        ),
      (
        switch (caret) {
        | Some(c) => [
            span(
              ~attrs=[
                Attr.classes(["fold-caret"]),
                Attr.create("aria-hidden", "true"),
              ],
              [text(c)],
            ),
          ]
        | None => []
        }
      )
      @ parts,
    );
  };

let row = (nodes: list(Node.t)) =>
  div(~attrs=[Attr.classes(["fold-row"])], nodes);

/* A line of a string, which may be empty: it is as tall as any other. */
let line = (l: string): Node.t =>
  row([tok(String.is_empty(l) ? {js|\u{200B}|js} : l)]);

let rec view =
        (
          ~read_only: bool,
          ~tabbable: bool,
          ~on_key: unit => Effect.t(unit),
          ~on_fold: (path, bool) => Effect.t(unit),
          ~on_show: (path, int) => Effect.t(unit),
          ~view_seg: Segment.t => Node.t,
          o: out,
        )
        : Node.t => {
  let recur =
    view(~read_only, ~tabbable, ~on_key, ~on_fold, ~on_show, ~view_seg);
  let label_tok = l =>
    Option.to_list(Option.map(l, ~f=l => tok(prefix(Some(l)))));
  let suffix_tok = s => String.is_empty(s) ? [] : [tok(s)];
  let stop = (~expanded=?, mark) =>
    Some({
      mark,
      tabbable,
      expanded,
      on_key,
    });
  let more = (key, hidden, next) =>
    head(
      ~read_only,
      ~kind="more",
      ~caret=None,
      ~stop=stop(path_attr(key)),
      ~act=_ => on_show(key, next),
      [tok(count_note(hidden))],
    );
  let open_ = (key, head) =>
    Effect.Many([
      on_fold(key, true),
      Effect.of_sync_fun(
        () => Option.iter(head, ~f=h => reveal_later(h, key)),
        (),
      ),
    ]);
  let opened_leaf = (label, key, code: list(Node.t)) => {
    let mark = path_attr(key);
    /* an unlabeled item's head is only its caret, which then always shows */
    let fold =
      read_only
        ? label_tok(label)
        : can_fold_leaf(key)
            ? [
              head(
                ~read_only,
                ~kind="opener",
                ~name=?Option.is_none(label) ? Some(fold_name(key)) : None,
                ~caret=Some({js|▾|js}),
                ~stop=stop(~expanded=true, mark),
                ~act=_ => on_fold(key, false),
                label_tok(label),
              ),
            ]
            : [];
    div(
      ~attrs=[Attr.classes(["fold-row"]), Attr.create("data-fold", mark)],
      fold @ [div(~attrs=[Attr.classes(["fold-pretty"])], code)],
    );
  };
  switch (o) {
  | Row(label, Text(t), suffix) =>
    row(label_tok(label) @ [tok(Lazy.force(t))] @ suffix_tok(suffix))
  | Row(label, Summary(key, t), suffix) =>
    row(
      [
        head(
          ~read_only,
          ~kind="summary",
          ~caret=Some({js|▸|js}),
          ~stop=stop(~expanded=false, path_attr(key)),
          ~act=open_(key),
          label_tok(label) @ [tok(Lazy.force(t))],
        ),
      ]
      @ suffix_tok(suffix),
    )
  | Row(label, Pretty(key, seg, _), _) =>
    opened_leaf(label, key, [view_seg(seg)])
  | Row(label, Cut(key, lines), _) =>
    opened_leaf(label, key, List.map(lines, ~f=line))
  | Row(_, More(key, hidden, next), _) => row([more(key, hidden, next)])
  | Block(b) =>
    let fold = _ => on_fold(b.key, false);
    let mark = path_attr(b.key);
    div(
      ~attrs=[Attr.classes(["fold-block"]), Attr.create("data-fold", mark)],
      [
        row([
          head(
            ~read_only,
            ~kind="opener",
            ~caret=Some({js|▾|js}),
            ~stop=stop(~expanded=true, mark),
            ~act=fold,
            label_tok(b.label) @ [tok(b.opener)],
          ),
        ]),
        div(
          ~attrs=[Attr.classes(["fold-kids"])],
          List.map(~f=recur, b.kids),
        ),
      ]
      @ (
        switch (b.closer) {
        | Some(closer) => [
            row(
              [
                head(
                  ~read_only,
                  ~kind="closer",
                  ~caret=None,
                  ~stop=None,
                  ~act=fold,
                  [tok(closer)],
                ),
              ]
              @ suffix_tok(b.suffix),
            ),
          ]
        | None => []
        }
      ),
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
    (
      ~read_only=false,
      ~tabbable,
      ~on_key,
      ~on_fold,
      ~on_show,
      ~view_seg,
      { outline, left_out }: drawn,
    )
    : Node.t =>
  div(
    ~attrs=[Attr.classes(["code", "fold-outline"])],
    [
      /* The outline is in the same place in a preview as when it is whole: a
         press on one of its folds focuses the sample, which is then whole,
         and the click needs the element that was pressed. */
      div(
        ~attrs=[Attr.classes(["code-text"])],
        [
          view(
            ~read_only,
            ~tabbable,
            ~on_key,
            ~on_fold,
            ~on_show,
            ~view_seg,
            outline,
          ),
        ]
        @ (
          left_out == 0
            ? []
            : [
              div(
                ~attrs=[Attr.classes(["fold-row", "rows-left-out"])],
                [
                  text(
                    sprintf(
                      "+%d %s",
                      left_out,
                      left_out == 1 ? "row" : "rows",
                    ),
                  ),
                ],
              ),
            ]
        ),
      ),
    ],
  );
