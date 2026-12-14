open Virtual_dom.Vdom;
open Node;
open Poly;

/* the collapsible module/definition outline. a click jumps; the cell
   button toggles a definition in the focus stack (stacked cells replace
   the master editor), and with a stack open a click adds or moves to that
   cell. without a stack (~stack_controls=false) it only navigates, and
   collapse is the native <details> toggle. With a stack, names are typed
   in text mode (OutlineEdit): the outline as a text area of names */

let clss = cs => Attr.classes(cs);

module TestStatus = Language.TestStatus;
module E = OutlineEdit;

/* the level above in trouble: its crumb becomes an alarm pill holding,
   past a divider, the chip's way out; why, and that way out's glyph and
   title */
type alarm = {
  al_why: string,
  al_act: string,
  al_act_title: string,
};

/* a level above the slide, whose outline is another document's, for
   navigating only: its crumb's label, the crumb's title from the slide
   and at the level, a chip shown at it (label, title), and an alarm */
type above = {
  a_label: string,
  a_out: string,
  a_here: string,
  a_chip: option((string, string)),
  a_alarm: option(alarm),
};

/* where the outline is: a slide's, with a level above to zoom out to;
   that level's, in the slide's place (its name); or neither */
type level =
  | Plain
  | InSlide(above)
  | Enclosing(above, string);

/* the header row: the program and the zoom trail as a breadcrumb, and
   how many pins the current level shows or keeps parked */
type header = {
  h_level: level,
  h_program: string,
  h_trail: list((Language.Id.t, string)),
  h_open: int,
  h_parked: int,
};

let kind_glyph = (k: OutlineTree.kind): string =>
  switch (k) {
  | KModule => {js|⛁|js}
  | KFn => {js|ƒ|js}
  | KConst => {js|·|js}
  | KType => {js|τ|js}
  | KTest
  | KTests => {js|◦|js} /* overridden by the test's live status */
  | KStmt => {js|;|js}
  | KUse => {js|↓|js}
  | KTrail => {js|⇒|js}
  };

let kind_cls = (k: OutlineTree.kind): string =>
  switch (k) {
  | KModule => "ol-module"
  | KFn => "ol-fn"
  | KConst => "ol-const"
  | KType => "ol-type"
  | KTest => "ol-test"
  | KTests => "ol-tests"
  | KStmt => "ol-stmt"
  | KUse => "ol-use"
  | KTrail => "ol-trail"
  };

/* text mode's state, which the handlers keep (OutlineControl) */
type text_ctl = {
  /* as drawn */
  current: option(E.t),
  /* at the keypress: keys can outrun renders */
  get: unit => option(E.t),
  /* the same line, typed on, or its caret [placed] */
  set: (~placed: bool=?, option(E.t)) => Effect.t(unit),
  /* text mode, or a new definition's line in it ([kw] picks its kind):
     the line the caret leaves saved first */
  start: (~kw: string=?, E.line, int) => Effect.t(unit),
  /* the caret to another line, the one it leaves saved (or [discard]ed) */
  go: (~discard: bool=?, E.line, int, option(int)) => Effect.t(unit),
  /* save the caret's line, then as [after] says */
  save: E.after => Effect.t(unit),
  /* row mode, what's typed dropped (a new definition with it) */
  abandon: unit => Effect.t(unit),
  /* a new definition dropped, with the line it's on now */
  discard: Language.Id.t => Effect.t(unit),
  /* a key on a new definition's line, for the editor */
  type_: E.edit => Effect.t(unit),
  /* the clipboard's text, typed into the new definition's name */
  paste: unit => Effect.t(unit),
  /* the new definition remade as a keyword's kind */
  rekind: string => Effect.t(unit),
  /* the new definition's line moved a level in or out, to a line */
  shift: E.line => Effect.t(unit),
  /* an op on an item: what's typed saved first (a delete drops it) */
  op: (E.def_op, Language.Id.t) => Effect.t(unit),
  flash: Effect.t(unit),
  /* the caret's line drawn elsewhere than its own (which vanished) */
  relocate: E.t => unit,
  /* the line the caret was last drawn on, for when its own vanishes */
  note: int => unit,
  last: unit => option(int),
};

/* what the outline shows */
type props = {
  /* rows fold from an arrow; without, from their sigil */
  arrows: bool,
  /* pins, zoom and item edits: only where a slide has cells */
  stack_controls: bool,
  /* why a row's item opens no cell, if it doesn't: the cell code's rule */
  refusal: Language.Id.t => option(ScratchFocus.refusal),
  /* a branch's rows hidden: by hand, else by its kind (OutlineTree) */
  folded: (OutlineTree.path, OutlineTree.node) => bool,
  header,
  zoom_root: option(Language.Id.t),
  cursor: option(OutlineTree.path),
  created: option((Language.Id.t, string)),
  /* refusals flashed on text mode's line: each new one replays it */
  flash: int,
  /* row mode: a row op refused, the row and why */
  refused: option((Language.Id.t, string)),
  /* every pin, shown or not: a hidden one gets a quiet mark */
  pinned: list(Language.Id.t),
  focused_entries: list((Language.Id.t, option(string))),
  error_items: list(Language.Id.t),
  error_subtree: list(Language.Id.t),
  menu: option((E.menu_at, float, float)),
  /* the menu row the keys have selected */
  menu_sel: int,
  test_status: Language.Id.t => option(TestStatus.t),
  /* an item whose definition is only holes: Backspace removes it */
  blank: Language.Id.t => bool,
  /* a new definition's name and caret, as the program has them */
  live: option(E.live),
  /* why a line's name can't be saved as it stands, if it can't */
  check: E.t => option(string),
};

/* what the outline asks for */
type handlers = {
  jump: Language.Id.t => Effect.t(unit),
  focus: Language.Id.t => Effect.t(unit),
  toggle: Language.Id.t => Effect.t(unit),
  toggle_run: Language.Id.t => Effect.t(unit),
  toggle_collapse: OutlineTree.path => Effect.t(unit),
  zoom_to: option(Language.Id.t) => Effect.t(unit),
  zoom_in: Language.Id.t => Effect.t(unit),
  show_whole: bool => Effect.t(unit),
  discard: Effect.t(unit),
  zoom_out: Effect.t(unit),
  /* up to the level above (true), or back into the slide */
  go_above: bool => Effect.t(unit),
  above_chip: Effect.t(unit),
  get_cursor: unit => option(OutlineTree.path),
  set_cursor: option(OutlineTree.path) => Effect.t(unit),
  focused: Effect.t(unit),
  leave: Effect.t(unit),
  text: text_ctl,
  menu_open: (E.menu_at, float, float) => Effect.t(unit),
  menu_close: Effect.t(unit),
  menu_select: int => Effect.t(unit),
  get_menu: unit => option((E.menu_at, float, float)),
  get_menu_sel: unit => int,
  def_op: (E.def_op, Language.Id.t) => Effect.t(unit),
};

type visible_row =
  E.visible_row = {
    r_path: OutlineTree.path,
    r_node: OutlineTree.node,
    r_name: string,
    r_parent: option(OutlineTree.path),
    r_expanded: bool,
  };

let nameable = E.nameable;

/* whether focus is moving within the row list (into a name's field, or
   back out to the list), not arriving from or leaving for elsewhere */
let within_rows = evt => {
  open Js_of_ocaml;
  let e = Js.Unsafe.coerce(evt);
  let rows = e##.currentTarget##closest(Js.string(".outline-body"));
  let other = e##.relatedTarget;
  Js.Opt.test(rows)
  && Js.Opt.test(other)
  && Js.to_bool(rows##contains(other));
};

/* focus leaving the outline for elsewhere on the page, not for another
   window (it comes back) */
let leaving = evt =>
  !within_rows(evt)
  && Js_of_ocaml.(Js.to_bool(Js.Unsafe.coerce(Dom_html.document)##hasFocus));

let focus_without_scroll = (el): unit =>
  Js_of_ocaml.Js.Unsafe.coerce(el)##focus(
    Js_of_ocaml.Js.Unsafe.obj([|
      ("preventScroll", Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js._true)),
    |]),
  );

/* a line's field holds the keys while it shows: it takes focus whenever
   focus is in the row list (after a save it refused, say) or nowhere (the
   body, or the page itself), but not from a selection made in the list
   (a refusal's text), which focus would end. Its caret goes where the
   keys put it ([col]), as it shows and as they put it there again
   ([seq]) */
module FieldFocus =
  Attr.Hooks.Make({
    module State = Unit;
    module Input = {
      type t = (int, int);
      let sexp_of_t =
        Sexplib0.Sexp_conv.(sexp_of_pair(sexp_of_int, sexp_of_int));
      let combine = (_, b) => b;
    };
    let take = el => {
      open Js_of_ocaml;
      let active = Js.Unsafe.coerce(Dom_html.document)##.activeElement;
      let rows = Js.Unsafe.coerce(el)##closest(Js.string(".outline-body"));
      if ((
            !Js.Opt.test(active)
            || active ==
            Js.Unsafe.coerce(Dom_html.document)##.body
            || String.equal(Js.to_string(active##.id), "page")
            || Js.Opt.test(
                 active##closest(
                   Js.string("#outline-sidebar .outline-body"),
                 ),
               )
            && active != el
          )
          && !(Js.Opt.test(rows) && Util.JsUtil.selection_within(rows))) {
        focus_without_scroll(el);
      };
    };
    let place = (el, col) =>
      Js_of_ocaml.Js.Unsafe.coerce(el)##setSelectionRange(col, col);
    let init = (_, _) => ();
    let on_mount = ((_, col), (), el) => {
      take(el);
      place(el, col);
    };
    let update = (~old_input as (seq, _), ~new_input as (seq', col), (), el) => {
      take(el);
      if (seq != seq') {
        place(el, col);
      };
    };
    let destroy = (_, (), _) => ();
  });

/* the keys to the row list, as a field goes */
let focus_rows = Effect.of_sync_fun(Util.JsUtil.focus_outline, ());

/* a refusal's bubble hangs under its line, or over it when the list would
   clip it there: placed once the frame's patch is done ([later]), and as
   the list scrolls or resizes ([watch], which returns what stops it) */
let hint_js: Js_of_ocaml.Js.Unsafe.any =
  Js_of_ocaml.Js.Unsafe.js_expr(
    {|(function () {
  function place(el) {
    if (!el.isConnected || !el.classList.contains('outline-hint-on')) return;
    var body = el.closest('.outline-body');
    if (!body) return;
    el.removeAttribute('data-above');
    var r = el.getBoundingClientRect(), b = body.getBoundingClientRect();
    var top = b.top + body.clientTop, bottom = top + body.clientHeight;
    var row = el.parentElement.getBoundingClientRect();
    if (r.bottom > bottom && row.top - 1 - r.height >= top)
      el.setAttribute('data-above', '');
  }
  return {
    later: function (el) { queueMicrotask(function () { place(el); }); },
    watch: function (el) {
      var body = el.closest('.outline-body');
      var go = function () { place(el); };
      var sized = body && typeof ResizeObserver === 'function'
        ? new ResizeObserver(go) : null;
      if (body) body.addEventListener('scroll', go, { passive: true });
      if (sized) sized.observe(body);
      return function () {
        if (body) body.removeEventListener('scroll', go);
        if (sized) sized.disconnect();
      };
    }
  };
})()|},
  );

module HintPlace =
  Attr.Hooks.Make({
    module State = {
      type t = ref(option(unit => unit));
    };
    module Input = {
      type t = unit;
      let sexp_of_t = Sexplib0.Sexp_conv.sexp_of_unit;
      let combine = ((), ()) => ();
    };
    let later = el =>
      ignore(
        Js_of_ocaml.Js.Unsafe.meth_call(
          hint_js,
          "later",
          [|Js_of_ocaml.Js.Unsafe.inject(el)|],
        ),
      );
    let init = ((), _) => ref(Stdlib.Option.none);
    let on_mount = ((), stop, el) => {
      let off =
        Js_of_ocaml.Js.Unsafe.meth_call(
          hint_js,
          "watch",
          [|Js_of_ocaml.Js.Unsafe.inject(el)|],
        );
      stop := Some(() => ignore(Js_of_ocaml.Js.Unsafe.fun_call(off, [||])));
      later(el);
    };
    let update = (~old_input as (), ~new_input as (), _, el) => later(el);
    let destroy = ((), stop, _) => Option.iter(~f=f => f(), stop^);
  });

/* why the line's name can't be saved, in a bubble once a save has tried
   it, or why a row op was refused. Set before the name, its own place is
   where the line's text starts; there all the while the line is typed on,
   so the field keeps its place among the row's nodes */
let hint = (error: option(string)): Node.t =>
  span(
    ~attrs=[
      clss(
        ["outline-edit-hint"]
        @ (Option.is_none(error) ? [] : ["outline-hint-on"]),
      ),
      Attr.create_hook("outline-hint-place", HintPlace.create()),
      /* its text is selectable: a press there is its own, not the line's
         (which keeps the keys in the field) */
      Attr.on_mousedown(_ => Effect.Stop_propagation),
      /* a click that selected nothing gives the field the keys back */
      Attr.on_click(evt => {
        open Js_of_ocaml;
        let hint = Js.Unsafe.coerce(evt)##.currentTarget;
        let rows = hint##closest(Js.string(".outline-body"));
        if (!(Js.Opt.test(rows) && Util.JsUtil.selection_within(rows))) {
          Js.Opt.iter(
            hint##.parentElement##querySelector(
              Js.string(".outline-edit-input"),
            ),
            focus_without_scroll,
          );
        };
        Effect.Ignore;
      }),
    ],
    [text(Option.value(error, ~default=""))],
  );
let edit_hint = (t: E.t): Node.t => hint(t.error);

/* [t] as typed: a refusal shown follows it, gone once the name will do */
let rechecked = (~check: E.t => option(string), t: E.t): E.t => {
  ...t,
  error: Option.bind(t.error, ~f=_ => check(t)),
};

/* the field a row's name is typed in, after any kind keyword typed first,
   underlined while the name won't do */
let edit_field = (~props: props, ~on: handlers, t: E.t, typed: string) => {
  let (kw, field) = E.split_typed(typed);
  [
    edit_hint(t),
    span(~attrs=[clss(["outline-edit-kw"])], [text(kw)]),
    input(
      ~attrs=[
        clss(
          ["outline-edit-input"]
          @ (
            Option.is_none(props.check(t))
            || Option.is_none(t.error)
            && E.kind_pending(typed)
              ? [] : ["outline-invalid"]
          ),
        ),
        Attr.value_prop(field),
        /* the width where field-sizing isn't supported */
        Attr.create("size", string_of_int(max(3, E.units(field) + 1))),
        Attr.create("spellcheck", "false"),
        Attr.create("autocomplete", "off"),
        Attr.create("autocorrect", "off"),
        Attr.create("autocapitalize", "off"),
        Attr.create_hook(
          "outline-field-focus",
          FieldFocus.create((t.seq, t.col)),
        ),
        /* a click in the field moves its caret, nothing else */
        Attr.on_mousedown(_ => Effect.Stop_propagation),
        Attr.on_click(_ => Effect.Stop_propagation),
        /* a space (after a keyword) coming up in a branch's <summary>
           would click it, folding the row */
        Attr.on_keyup(evt =>
          Js_of_ocaml.Js.to_string(Js_of_ocaml.Js.Unsafe.coerce(evt)##.key)
          == " "
            ? Effect.Prevent_default : Effect.Ignore
        ),
        /* a keyword typed at the field's start moves out of it */
        Attr.on_input((evt, s) =>
          switch (on.text.get()) {
          | Some(cur) when E.same_line(cur.line, t.line) =>
            let at: int =
              Js_of_ocaml.Js.Unsafe.coerce(evt)##.target##.selectionStart;
            let (kw, _) =
              E.split_typed(Option.value(cur.pending, ~default=""));
            let (typed, col) = E.retyped(kw, s, at);
            on.text.set(
              ~placed=fst(E.split_typed(typed)) != kw,
              Some(
                rechecked(
                  ~check=props.check,
                  {
                    ...cur,
                    pending: Some(typed),
                    col,
                    col_target: None,
                  },
                ),
              ),
            );
          | _ => Effect.Ignore
          }
        ),
        /* leaving the outline saves the name */
        Attr.on_blur(evt =>
          switch (on.text.get()) {
          | Some(cur) when E.same_line(cur.line, t.line) && leaving(evt) =>
            Effect.Many([Effect.Stop_propagation, on.text.save(Leave)])
          | _ => Effect.Stop_propagation
          }
        ),
      ],
      (),
    ),
  ];
};

/* a refusal flashes the caret's line; alternating names replay it */
let flash_cls = (n: int): list(string) =>
  n == 0 ? [] : [n mod 2 == 0 ? "outline-flash-b" : "outline-flash-a"];

/* a run's tests' statuses, as their rows show them */
let run_statuses =
    (
      ~test_status: Language.Id.t => option(TestStatus.t),
      n: OutlineTree.node,
    )
    : list(option(TestStatus.t)) =>
  List.map(
    ~f=(c: OutlineTree.node) => Option.bind(c.o_test, ~f=test_status),
    n.o_children,
  );

/* live glyph + status class for test rows; the container joins its
   children's statuses (any fail => ✗) */
let test_glyph =
    (
      ~test_status: Language.Id.t => option(TestStatus.t),
      n: OutlineTree.node,
    )
    : option((string, string)) => {
  let of_status = (s: TestStatus.t) =>
    switch (s) {
    | Pass => ({js|✓|js}, "ol-pass")
    | Fail => ({js|✗|js}, "ol-fail")
    | Indet => ({js|?|js}, "ol-indet")
    };
  switch (n.o_kind) {
  | KTest => Option.map(~f=of_status, Option.bind(n.o_test, ~f=test_status))
  | KTests =>
    switch (List.filter_map(~f=Fun.id, run_statuses(~test_status, n))) {
    | [] => None
    | sts => Some(of_status(TestStatus.join_all(sts)))
    }
  | _ => None
  };
};

/* a run's tally from its tests' statuses: N/N all passing, "K failing"
   when any fail, else P/N (some can't run yet); with it, whether any
   fail. None: no results yet */
let run_tally =
    (statuses: list(option(TestStatus.t))): option((string, bool)) => {
  let count = s => List.length(List.filter(~f=(==)(Some(s)), statuses));
  switch (count(TestStatus.Fail)) {
  | _ when List.for_all(~f=Option.is_none, statuses) => None
  | 0 =>
    Some((
      Printf.sprintf(
        "%d/%d",
        count(TestStatus.Pass),
        List.length(statuses),
      ),
      false,
    ))
  | k => Some((Printf.sprintf("%d failing", k), true))
  };
};

/* drag-to-resize: pointerdown attaches DOCUMENT-level move/up
   listeners (pointer events — canceled pointerdown suppresses compat
   mouseup); width rides a ROOT css variable */
let resize_attrs: list(Attr.t) = [
  Attr.on_pointerdown(_ => {
    let listen = (name, f) =>
      Js_of_ocaml.(
        Dom_html.addEventListener(
          Dom_html.document,
          Dom.Event.make(name),
          Dom_html.handler(e => {
            f(e);
            Js._true;
          }),
          Js._false,
        )
      );
    let move =
      listen("pointermove", e =>
        Util.JsUtil.set_css_custom_property(
          "--outline-w",
          string_of_int(
            max(140, min(420, Js_of_ocaml.Js.Unsafe.coerce(e)##.clientX)),
          )
          ++ "px",
        )
      );
    let up = ref(Stdlib.Option.none);
    up :=
      Some(
        listen("pointerup", _ => {
          Js_of_ocaml.Dom_html.removeEventListener(move);
          Option.iter(~f=Js_of_ocaml.Dom_html.removeEventListener, up^);
        }),
      );
    Effect.Prevent_default;
  }),
];

/* the keyboard to the outline: a click anywhere in it takes focus */
let take_focus =
  Effect.of_sync_fun(
    () =>
      if (!Util.JsUtil.outline_has_focus()) {
        Util.JsUtil.focus_outline();
      },
    (),
  );

/* the cursor to [c], with the keys: after the focus event's own cursor
   (the caret's row), so set at the event's end */
let take_cursor = (on: handlers, c: option(OutlineTree.path)) =>
  Effect.Many([
    Effect.Prevent_default,
    take_focus,
    Effect.lazy_(lazy(on.set_cursor(c))),
  ]);

/* this event only: no default action, no other listeners */
let stop = eff =>
  Effect.Many([Effect.Prevent_default, Effect.Stop_propagation, eff]);

let in_stack = (props: props, id: Language.Id.t): bool =>
  List.Assoc.mem(props.focused_entries, id, ~equal=Poly.equal);

/* an open cell's row shows its header's live text */
let live_label = (props: props, n: OutlineTree.node): OutlineTree.node =>
  switch (
    Option.bind(n.o_id, ~f=id =>
      List.Assoc.find(props.focused_entries, id, ~equal=Poly.equal)
    )
  ) {
  | Some(Some(live)) when live != n.o_label => {
      ...n,
      o_label: live,
      o_more: [],
    }
  | _ => n
  };

/* a hinted test's name, past 24 characters cut short */
let clipped = (s: string): string => {
  let gs = Util.HazelString.graphemes(s);
  Array.length(gs) <= 24
    ? s
    : String.concat(~sep="", Array.to_list(Array.sub(gs, ~pos=0, ~len=23)))
      ++ {js|…|js};
};

/* documentation slides are named "Folder / Name": the name */
let short_name = (s: string): string => {
  let n = String.length(s);
  let rec last = (i, found) =>
    i + 3 > n
      ? found
      : last(
          i + 1,
          String.equal(String.sub(s, ~pos=i, ~len=3), " / ")
            ? Some(i) : found,
        );
  switch (last(0, None)) {
  | Some(i) => String.sub(s, ~pos=i + 3, ~len=n - i - 3)
  | None => s
  };
};

/* the outline is the level above's, in the slide's place */
let above_shown = (props: props): bool =>
  switch (props.header.h_level) {
  | Enclosing(_) => true
  | Plain
  | InSlide(_) => false
  };

/* the rows have keys, and a cursor and folds the model keeps: a slide's
   rows, or the level above's, which has no stack */
let keyed = (props: props): bool =>
  props.stack_controls || above_shown(props);

/* a way between the levels: up, back into the slide, the chip's, or none
   (the crumb of where the outline is) */
type level_go =
  | Up
  | Back
  | Chip
  | Here;

let level_effect = (on: handlers, go: level_go): Effect.t(unit) =>
  switch (go) {
  | Up => on.go_above(true)
  | Back => on.go_above(false)
  | Chip => on.above_chip
  | Here => Effect.Ignore
  };

/* the crumbs a level draws (label, title, click): in a slide before its
   own, above it in their place */
let level_crumbs = (level: level): list((string, string, level_go)) =>
  switch (level) {
  | Plain => []
  | InSlide(a) => [(a.a_label, a.a_out, Up)]
  | Enclosing(a, slide) => [
      (a.a_label, a.a_here, Here),
      (short_name(slide), "back into " ++ slide, Back),
    ]
  };

let level_alarm = (level: level): option(alarm) =>
  switch (level) {
  | InSlide(a)
  | Enclosing(a, _) => a.a_alarm
  | Plain => None
  };

/* an alarm's pill holds the way out the chip would */
let level_chip = (level: level): option((string, string)) =>
  switch (level) {
  | Enclosing({a_alarm: None, _} as a, _) => a.a_chip
  | Enclosing(_)
  | Plain
  | InSlide(_) => None
  };

/* the level above's rows after its document's (label, title): the
   slide, to go back into */
let level_rows = (level: level): list((string, string)) =>
  switch (level) {
  | Enclosing(_, slide) => [(short_name(slide), "back into " ++ slide)]
  | Plain
  | InSlide(_) => []
  };

let level_rows_view = (~on: handlers, level: level): list(Node.t) =>
  List.map(
    ~f=
      ((label, title)) =>
        div(
          ~attrs=[clss(["outline-leaf"])],
          [
            div(
              ~attrs=[
                clss(["outline-label", "ol-slide"]),
                Attr.title(title),
                Attr.on_click(_ => stop(level_effect(on, Back))),
              ],
              [
                span(
                  ~attrs=[clss(["outline-glyph"])],
                  [text({js|⊞|js})],
                ),
                text(label),
              ],
            ),
          ],
        ),
    level_rows(level),
  );

/* a row's click: with a stack open, add or move to its cell (a jump would
   target the hidden master) */
let show = (props: props, on: handlers, id: Language.Id.t): Effect.t(unit) =>
  !List.is_empty(props.focused_entries) ? on.focus(id) : on.jump(id);

/* why a row opens no cell, if it doesn't; a tests container's run goes by
   its first test */
let refusal =
    (props: props, n: OutlineTree.node): option(ScratchFocus.refusal) =>
  switch (n.o_id, n.o_kind) {
  | (Some(id), _) => props.refusal(id)
  | (None, KTests) =>
    Option.bind(
      List.find_map(~f=(c: OutlineTree.node) => c.o_id, n.o_children),
      ~f=props.refusal,
    )
  | (None, _) => None
  };

/* the cell button's act: open or close the row's cell; a tests container
   opens its whole run as one cell, at any depth. None: nothing to open */
let open_close =
    (props: props, on: handlers, n: OutlineTree.node)
    : option(unit => Effect.t(unit)) => {
  let opens = Option.is_none(refusal(props, n));
  switch (n.o_id, n.o_kind) {
  | (Some(id), _) when in_stack(props, id) || opens =>
    Some(() => on.toggle(id))
  | (None, KTests) =>
    switch (
      List.filter_map(~f=(c: OutlineTree.node) => c.o_id, n.o_children)
    ) {
    | [first, ..._] as kids
        when opens || List.exists(~f=in_stack(props), kids) =>
      Some(() => on.toggle_run(first))
    | _ => None
    }
  | _ => None
  };
};

/* a tests label's menu: its first and last tests */
let run_menu = (n: OutlineTree.node, ~expanded: bool): option(E.menu_at) =>
  switch (List.filter_map(~f=(c: OutlineTree.node) => c.o_id, n.o_children)) {
  | [first, ..._] as ids =>
    Some(On_run(first, Util.ListUtil.last(ids), expanded))
  | [] => None
  };

/* the editor shows the item at a line the caret goes to */
let follow = (e: option(E.entry)) =>
  Effect.of_sync_fun(
    () => OutlineFollow.wanted := Option.bind(e, ~f=E.shown),
    (),
  );

/* text mode at a row: at its name's end, or a ghost line's start */
let start_text = (~on: handlers, ~col=?, r: visible_row): Effect.t(unit) =>
  Effect.Many([
    follow(Some(Of_row(r))),
    on.text.start(
      E.line_of(Of_row(r)),
      nameable(r.r_node)
        ? Option.value(col, ~default=E.units(r.r_name)) : 0,
    ),
  ]);

/* the column a click lands at in a row's name: the letter under it, else
   its start or end (-1) */
let offset_at: Js_of_ocaml.Js.Unsafe.any =
  Js_of_ocaml.Js.Unsafe.js_expr(
    {|(function (span, x, y) {
  var n = null, o = 0;
  if (document.caretRangeFromPoint) {
    var r = document.caretRangeFromPoint(x, y);
    if (r) { n = r.startContainer; o = r.startOffset; }
  } else if (document.caretPositionFromPoint) {
    var p = document.caretPositionFromPoint(x, y);
    if (p) { n = p.offsetNode; o = p.offset; }
  }
  if (n && span.contains(n)) return o;
  return x < span.getBoundingClientRect().left ? 0 : -1;
})|},
  );

let click_col = (evt, name: string): int => {
  open Js_of_ocaml;
  let len = E.units(name);
  let e = Js.Unsafe.coerce(evt);
  let label = e##.currentTarget##closest(Js.string(".outline-label"));
  let span =
    Js.Opt.test(label)
      ? label##querySelector(Js.string(".outline-name")) : Js.null;
  if (Js.Opt.test(span)) {
    let at: int =
      Js.Unsafe.fun_call(
        offset_at,
        [|
          Js.Unsafe.inject(span),
          Js.Unsafe.inject(e##.clientX),
          Js.Unsafe.inject(e##.clientY),
        |],
      );
    at < 0 ? len : min(at, len);
  } else {
    len;
  };
};

/* a new definition on text mode's line: its own row stands aside for
   the line */
let fresh_id = (on: handlers): option(Language.Id.t) =>
  switch (on.text.current) {
  | Some({line: New(_), fresh: Some(f), _}) => Some(f.f_id)
  | _ => None
  };

/* text mode as drawn: its lines, the caret's, and the caret */
type drawn = {
  d_lines: array(E.entry),
  d_at: int,
  d_text: E.t,
};

let caret_entry = (d: drawn): E.entry => d.d_lines[d.d_at];

/* the row a drawn caret is on, if it's on a row */
let caret_path = (d: option(drawn)): option(OutlineTree.path) =>
  switch (Option.map(~f=caret_entry, d)) {
  | Some(Of_row(r)) => Some(r.r_path)
  | _ => None
  };

/* a new definition's line: its keyword, then its name as the program has
   it, the caret and the selection where the editor's are, underlined
   while the name won't do ([invalid]) */
let new_row_view =
    (~live: option(E.live), ~flash: int, ~invalid: bool, t: E.t): Node.t => {
  let kw = Option.value_map(t.fresh, ~default="", ~f=(f: E.fresh) => f.f_kw);
  let line =
    switch (t.line) {
    | New(a, p) => [Attr.create("data-line", E.new_key(a, p))]
    | Row(_) => []
    };
  let (k, _) = E.new_kind(kw);
  let (name, at, anchor) =
    switch (live) {
    | Some(l) => (l.l_name, l.l_at, l.l_anchor)
    | None => ("", 0, 0)
    };
  let (lo, hi) = (min(at, anchor), max(at, anchor));
  /* keyed by the text: each edit restarts its blink */
  let caret =
    span(
      ~key=name ++ "|" ++ string_of_int(at) ++ "|" ++ string_of_int(anchor),
      ~attrs=[clss(["outline-live-caret"])],
      [],
    );
  div(
    ~attrs=[clss(["outline-leaf"])],
    [
      div(
        ~attrs=
          [
            clss(
              [
                "outline-label",
                "outline-editing",
                "outline-new",
                kind_cls(k),
              ]
              @ flash_cls(flash),
            ),
            /* a click on the line leaves the keys where they are */
            Attr.on_mousedown(_ => Effect.Prevent_default),
          ]
          @ line,
        [
          span(~attrs=[clss(["outline-glyph"])], [text(kind_glyph(k))]),
          edit_hint(t),
        ]
        @ (
          String.equal(kw, "")
            ? [] : [span(~attrs=[clss(["outline-edit-kw"])], [text(kw)])]
        )
        @ [
          span(
            ~attrs=[
              clss(["outline-live"] @ (invalid ? ["outline-invalid"] : [])),
            ],
            [text(E.slice(name, 0, lo))]
            @ (at == lo ? [caret] : [])
            @ (
              hi > lo
                ? [
                  span(
                    ~attrs=[clss(["outline-live-sel"])],
                    [text(E.slice(name, lo, hi))],
                  ),
                ]
                : []
            )
            @ (at == hi && hi > lo ? [caret] : [])
            @ [text(E.slice(name, hi, E.units(name)))],
          ),
        ],
      ),
    ],
  );
};

/* text mode's new definition line, as drawn */
let new_row_of = (~props: props, d: drawn): Node.t => {
  /* a value's name typed as `module`, before the space that makes it one
     and before any save has tried it */
  let kind_pending =
    switch (props.live, d.d_text.fresh) {
    | (Some(l), Some(f)) =>
      Option.is_none(d.d_text.error)
      && fst(E.new_kind(f.f_kw)) == OutlineTree.KConst
      && E.kind_pending(l.l_name)
    | _ => false
    };
  new_row_view(
    ~live=props.live,
    ~flash=props.flash,
    ~invalid=Option.is_some(props.check(d.d_text)) && !kind_pending,
    d.d_text,
  );
};

let rec node_view =
        (
          ~props: props,
          ~on: handlers,
          ~tm: option(drawn),
          ~path: OutlineTree.path,
          ~seg: OutlineTree.path_seg, /* this row's name among its siblings */
          n: OutlineTree.node,
        )
        : Node.t => {
  let status = test_glyph(~test_status=props.test_status, n);
  /* a subtree's error: badge shown by CSS only while COLLAPSED (the
     deepest visible row owns the error otherwise) */
  let (has_err, has_roll_err, stacked) =
    switch (n.o_id) {
    | Some(id) =>
      let has_err = List.mem(props.error_items, id, ~equal=Poly.equal);
      (
        has_err,
        !has_err && List.mem(props.error_subtree, id, ~equal=Poly.equal),
        in_stack(props, id),
      );
    | None => (false, false, false)
    };
  let name = n.o_label;
  /* the focused row's name tracks its header editor LIVE */
  let n = live_label(props, n);
  /* paths name the row by its outline label, not the live header text
     (`inc(x)` for `inc`): collapse state and the cursor survive pinning */
  let row_path = path @ [seg];
  /* the row as the keys see it, for its line */
  let row: visible_row = {
    r_path: row_path,
    r_node: n,
    r_name: name,
    r_parent: None,
    r_expanded: !List.is_empty(n.o_children) && !props.folded(row_path, n),
  };
  /* text mode's caret on this row */
  let caret =
    switch (tm) {
    | Some(d) when Poly.equal(caret_path(tm), Some(row_path)) => Some(d)
    | _ => None
    };
  let cursor =
    switch (tm) {
    | Some(_) => Option.is_some(caret)
    | None => Poly.equal(props.cursor, Some(row_path))
    };
  /* a double-click on the name types it */
  let name_view = label =>
    span(
      ~attrs=
        [clss(["outline-name"])]
        @ (
          props.stack_controls && nameable(n)
            ? [
              Attr.on_double_click(evt =>
                stop(
                  Option.is_none(on.text.get())
                    ? start_text(~on, ~col=click_col(evt, name), row)
                    : Effect.Ignore,
                )
              ),
            ]
            : []
        ),
      [text(label)],
    );
  let badge = (cls, title) =>
    span(
      ~attrs=[clss(["outline-err-badge", ...cls]), Attr.title(title)],
      [text({js|●|js})],
    );
  /* a folded run's tally, after its word: it sums up the tests the fold
     hides (open, the rows show them), so it also says the run is folded */
  let tally =
    switch (
      Poly.equal(n.o_kind, KTests) && !row.r_expanded
        ? run_tally(run_statuses(~test_status=props.test_status, n)) : None
    ) {
    | Some((s, failing)) => [
        span(
          ~attrs=[
            clss(
              ["outline-tally"] @ (failing ? ["outline-tally-fail"] : []),
            ),
          ],
          [text(s)],
        ),
      ]
    | None => []
    };
  /* an unfinished item's button waits, disabled; a row under a projector
     has none */
  let cell_button = (~cls, ~title) =>
    switch (open_close(props, on, n), refusal(props, n)) {
    | (Some(act), _) => [
        span(
          ~attrs=[
            clss(["outline-focus-btn", ...cls]),
            Attr.title(title),
            Attr.on_click(_ => stop(act())),
          ],
          [],
        ),
      ]
    | (None, Some(Unfinished)) => [
        span(
          ~attrs=[
            clss(["outline-focus-btn", "outline-btn-disabled"]),
            Attr.title("finish the definition to open it"),
          ],
          [],
        ),
      ]
    | (None, _) => []
    };
  /* the row's own menu, if any: every block level but the ⇒ */
  let menu_at: option(E.menu_at) =
    switch (n.o_id, n.o_kind) {
    | (_, KTrail) => None
    | (Some(id), k) => Some(E.On_item(id, k))
    | (None, KTests) => run_menu(n, ~expanded=row.r_expanded)
    | (None, _) => None
    };
  let label =
    div(
      /* a hinted test's whole name, which its row may clip; every name
         a definition binds */
      ~attrs=
        Option.to_list(Option.map(~f=Attr.title, n.o_hint))
        @ (
          List.is_empty(n.o_more)
            ? []
            : [
              Attr.title(
                String.concat(~sep=", ", [n.o_label, ...n.o_more]),
              ),
            ]
        )
        @ [
          clss(
            ["outline-label", kind_cls(n.o_kind)]
            @ (cursor ? ["outline-cursor"] : [])
            @ (Option.is_some(caret) ? ["outline-editing"] : [])
            /* a refusal flashes the caret's line, or in row mode the
               cursor's row (a name dropped as text mode ended) */
            @ (
              Option.is_some(caret) || Option.is_none(tm) && cursor
                ? flash_cls(props.flash) : []
            )
            @ (stacked ? ["outline-focused"] : [])
            @ (has_err ? ["outline-has-err"] : [])
            @ (
              switch (status) {
              | Some((_, cls)) => [cls]
              | None => []
              }
            ),
          ),
          /* a click takes the keyboard to the outline, at this row: focus
             first, so the focus event's cursor lands before this one.
             without keys there is no cursor. In text mode
             the caret goes to the click, the line it leaves saved */
          Attr.on_mousedown(evt =>
            switch (tm, caret) {
            | (Some(_), Some(_)) => Effect.Prevent_default
            | (Some(_), None) =>
              Effect.Many([
                Effect.Prevent_default,
                focus_rows,
                follow(Some(Of_row(row))),
                on.text.go(
                  E.line_of(Of_row(row)),
                  nameable(n) ? click_col(evt, name) : 0,
                  None,
                ),
              ])
            | (None, _) =>
              keyed(props)
                ? take_cursor(on, Some(row_path))
                : Effect.Many([Effect.Prevent_default, take_focus])
            }
          ),
        ]
        @ (
          switch (E.key_of_node(n)) {
          | Some(Item(id)) => [
              Attr.create("data-ol-id", Language.Id.to_string(id)),
            ]
          /* a run's label, by its first test, for the caret's mark */
          | Some(Run(first)) => [
              Attr.create("data-ol-run", Language.Id.to_string(first)),
            ]
          | None => []
          }
        )
        /* Prevent_default: label clicks must not toggle the row's
           <details>. In text mode a click only places the caret */
        @ (
          switch (n.o_id, tm) {
          | (_, Some(_)) => [Attr.on_click(_ => stop(Effect.Ignore))]
          | (Some(id), None) => [
              Attr.on_click(_ => stop(show(props, on, id))),
            ]
          | (None, None) => []
          }
        )
        @ (
          switch (menu_at) {
          | Some(at) when props.stack_controls => [
              Attr.on_contextmenu(evt =>
                Effect.Many([
                  Effect.Prevent_default,
                  on.menu_open(
                    at,
                    float_of_int(evt##.clientX),
                    float_of_int(evt##.clientY),
                  ),
                ])
              ),
            ]
          | _ => []
          }
        ),
      [
        span(
          ~attrs=
            [clss(["outline-glyph"])]
            /* without arrows a branch's sigil folds it */
            @ (
              !props.arrows && !List.is_empty(n.o_children)
                ? [
                  Attr.on_click(evt =>
                    stop(
                      keyed(props)
                        ? fold(~on, ~tm, row)
                        : Effect.of_sync_fun(
                            () => {
                              let details =
                                Js_of_ocaml.Js.Unsafe.meth_call(
                                  Js_of_ocaml.Js.Unsafe.coerce(evt)##.currentTarget,
                                  "closest",
                                  [|
                                    Js_of_ocaml.Js.Unsafe.inject(
                                      Js_of_ocaml.Js.string("details"),
                                    ),
                                  |],
                                );
                              Js_of_ocaml.Js.Unsafe.set(
                                details,
                                "open",
                                Js_of_ocaml.Js.bool(
                                  !
                                    Js_of_ocaml.Js.to_bool(
                                      Js_of_ocaml.Js.Unsafe.get(
                                        details,
                                        "open",
                                      ),
                                    ),
                                ),
                              );
                            },
                            (),
                          ),
                    )
                  ),
                ]
                : []
            ),
          [
            text(
              switch (status) {
              | Some((g, _)) => g
              | None => kind_glyph(n.o_kind)
              },
            ),
          ],
        ),
      ]
      @ (
        switch (tm, props.refused) {
        | (None, Some((id, why)))
            when Option.equal(Language.Id.equal, n.o_id, Some(id)) => [
            hint(Some(why)),
          ]
        | _ => []
        }
      )
      @ (
        switch (caret, props.created) {
        | (Some(d), _) when nameable(n) =>
          edit_field(
            ~props,
            ~on,
            d.d_text,
            Option.value(d.d_text.pending, ~default=name),
          )
        /* a ghost line's one caret position, at its start */
        | (Some(_), _) => [
            span(~attrs=[clss(["outline-ghost-caret"])], []),
            ...words(n, name_view),
          ]
        | (None, Some((id, kw)))
            when Option.equal(Language.Id.equal, n.o_id, Some(id)) => [
            /* the keyword typed to make it a type or module, leaving */
            span(~attrs=[clss(["outline-kw-leaving"])], [text(kw)]),
            name_view(n.o_label),
          ]
        | _ => words(n, name_view)
        }
      )
      @ tally
      @ (has_err ? [badge([], "contains type errors")] : [])
      @ (
        has_roll_err
          ? [
            badge(["outline-err-roll"], "contains type errors (collapsed)"),
          ]
          : []
      )
      @ (
        switch (n.o_id) {
        | _ when !props.stack_controls => []
        | None when Poly.equal(n.o_kind, KTests) =>
          let kid_ids =
            List.filter_map(
              ~f=(c: OutlineTree.node) => c.o_id,
              n.o_children,
            );
          let all_pinned =
            !List.is_empty(kid_ids)
            && List.for_all(~f=in_stack(props), kid_ids);
          cell_button(
            ~cls=all_pinned ? ["outline-btn-on"] : [],
            ~title=
              all_pinned
                ? "close the tests cell" : "open the tests as one cell",
          );
        | Some(id) =>
          cell_button(
            ~cls=
              stacked
                ? ["outline-btn-on"]
                : List.mem(props.pinned, id, ~equal=Poly.equal)
                    ? ["outline-btn-parked"] : [],
            ~title=stacked ? "close this cell" : "open in the editor stack",
          )
        | None => []
        }
      ),
    );
  /* a new member being named first or last inside this module: shown
     open, even when collapsed or empty */
  let inside =
    switch (tm) {
    | Some(d) =>
      switch (caret_entry(d)) {
      | Of_new(a, (First | Last) as place)
          when Option.equal(Language.Id.equal, n.o_id, Some(a)) =>
        Some((place, new_row_of(~props, d)))
      | _ => None
      }
    | None => None
    };
  switch (n.o_children, inside) {
  | ([], None) => div(~attrs=[clss(["outline-leaf"])], [label])
  | (kids, _) =>
    let kids = rows_view(~props, ~on, ~tm, ~path=row_path, kids);
    create(
      "details",
      ~attrs=
        [clss(["outline-branch"])]
        @ (
          props.folded(row_path, n) && Option.is_none(inside)
            ? [] : [Attr.create("open", "")]
        ),
      [
        create(
          "summary",
          ~attrs=
            [clss(["outline-summary"])]
            /* with keys collapse is MODEL state (a slide's persisted):
               the summary click dispatches the toggle and suppresses the
               native one */
            @ (
              keyed(props)
                ? [
                  Attr.on_click(_ =>
                    Effect.Many([
                      Effect.Prevent_default,
                      fold(~on, ~tm, row),
                    ])
                  ),
                  /* the chevron too: the summary would take focus
                     itself */
                  Attr.on_mousedown(_ =>
                    Option.is_none(tm)
                      ? take_cursor(on, Some(row_path))
                      : Effect.Prevent_default
                  ),
                ]
                : []
            ),
          [label],
        ),
        div(
          ~attrs=[clss(["outline-kids"])],
          switch (inside, Util.ListUtil.split_last_opt(kids)) {
          | (Some((First, row)), _) => [row, ...kids]
          /* last inside a function: above its ⇒ */
          | (Some((_, row)), Some((init, trail)))
              when
                Util.ListUtil.last_opt(n.o_children)
                |> Option.map(~f=(c: OutlineTree.node) => c.o_kind)
                == Some(KTrail) =>
            init @ [row, trail]
          | (Some((_, row)), _) => kids @ [row]
          | (None, _) => kids
          },
        ),
      ],
    );
  };
}

/* a row's words: its name, or, for rows without one of their own, a word
   for what they are, set apart from real names */
and words = (n: OutlineTree.node, name_view) =>
  switch (n.o_kind) {
  | KTrail when String.equal(n.o_label, "") => [
      span(~attrs=[clss(["outline-synthetic"])], [text("result")]),
    ]
  | KTests => [
      span(~attrs=[clss(["outline-synthetic"])], [text(n.o_label)]),
    ]
  | KTest when Option.is_some(n.o_hint) => [name_view(clipped(n.o_label))]
  | _ when !List.is_empty(n.o_more) => [
      name_view(n.o_label),
      span(~attrs=[clss(["outline-more"])], [text({js|…|js})]),
    ]
  | _ => [name_view(n.o_label)]
  }

/* a row folded or unfolded by a click: text mode's caret, folded away,
   comes up to the row first */
and fold = (~on: handlers, ~tm: option(drawn), row: visible_row) => {
  let hides =
    row.r_expanded
    && (
      switch (Option.map(~f=caret_entry, tm)) {
      | Some(Of_row(r)) => E.under(row.r_path, r.r_path)
      | Some(Of_new(a, _)) =>
        switch (tm) {
        | Some(d) =>
          Array.exists(
            d.d_lines,
            ~f=
              fun
              | E.Of_row(r) =>
                Option.equal(Language.Id.equal, r.r_node.o_id, Some(a))
                && (r.r_path == row.r_path || E.under(row.r_path, r.r_path))
              | Of_new(_) => false,
          )
        | None => false
        }
      | None => false
      }
    );
  hides
    ? Effect.Many([
        focus_rows,
        follow(Some(Of_row(row))),
        on.text.go(
          E.line_of(Of_row(row)),
          nameable(row.r_node) ? E.units(row.r_name) : 0,
          None,
        ),
        on.toggle_collapse(row.r_path),
      ])
    : on.toggle_collapse(row.r_path);
}

/* sibling rows under [path], each followed by a new definition typed
   below it */
and rows_view =
    (
      ~props: props,
      ~on: handlers,
      ~tm: option(drawn),
      ~path: OutlineTree.path,
      ns,
    )
    : list(Node.t) => {
  let fresh = fresh_id(on);
  List.concat_map(
    ~f=
      ((n: OutlineTree.node, seg)) =>
        /* a bare statement (`e;`) is no definition: no row */
        Option.is_some(n.o_id) && n.o_id == fresh || n.o_kind == KStmt
          ? []
          : [node_view(~props, ~on, ~tm, ~path, ~seg, n)]
            @ new_row_after(~props, ~tm, n),
    OutlineTree.segs(ns),
  );
}

/* a new definition typed below [n] */
and new_row_after =
    (~props: props, ~tm: option(drawn), n: OutlineTree.node): list(Node.t) =>
  switch (tm) {
  | Some(d) =>
    switch (caret_entry(d)) {
    | Of_new(a, Below) when Option.equal(Language.Id.equal, n.o_id, Some(a)) => [
        new_row_of(~props, d),
      ]
    | _ => []
    }
  | None => []
  };

/* the context menu's rows, as data: the menu draws them and the keys
   walk them. An item's act is a thunk: [text.start] takes effect when
   called, so drawing the menu must not call it */
type menu_row =
  | Item(string, option(string), unit => Effect.t(unit)) /* label, shortcut, act */
  | Divider;

let menu_rows = (~on: handlers, at: E.menu_at): list(menu_row) => {
  let mac = Util.Os.is_mac^;
  /* a new definition's line, its keyword ([kw]) picking its kind */
  let new_row = (~place=E.Below, id, label, kw) =>
    Item(
      label,
      None,
      () =>
        Effect.Many([
          follow(Some(Of_new(id, place))),
          on.text.start(~kw, New(id, place), 0),
        ]),
    );
  let test = (op, id) =>
    Item("New test below", None, () => on.text.op(op, id));
  /* an item's own ops */
  let ops = id => {
    let op = (~keys=?, o, label) =>
      Item(label, keys, () => on.text.op(o, id));
    [
      Divider,
      op(~keys=mac ? {js|⌘D|js} : "Ctrl+D", Duplicate, "Duplicate"),
      op(~keys=mac ? {js|⌥↑|js} : {js|Alt+↑|js}, MoveUp, "Move up"),
      op(~keys=mac ? {js|⌥↓|js} : {js|Alt+↓|js}, MoveDown, "Move down"),
      Divider,
      op(~keys=mac ? {js|⌘⌫|js} : "Del", Delete, "Delete"),
    ];
  };
  switch (at) {
  /* a run of one's label acts on its test */
  | On_run(first, last, expanded) =>
    [expanded ? test(NewTestAbove, first) : test(NewTestBelow, last)]
    @ (first == last ? ops(first) : [])
  | On_item(id, kind) =>
    (
      Poly.equal(kind, KModule)
        ? [
          Item(
            "Zoom in",
            Some(mac ? {js|⌥→|js} : {js|Alt+→|js}),
            () => on.zoom_in(id),
          ),
          new_row(~place=Last, id, "New definition inside", ""),
          Divider,
        ]
        : []
    )
    @ [
      new_row(id, "New definition below", ""),
      new_row(id, "New type below", "type "),
      new_row(id, "New module below", "module "),
    ]
    @ (Poly.equal(kind, KTest) ? [test(NewTestBelow, id)] : [])
    @ ops(id)
  };
};

/* the rows that act, in order: the keyboard's selection counts these */
let menu_items = (rows: list(menu_row)) =>
  List.filter_map(
    ~f=
      fun
      | Item(_, _, act) => Some(act)
      | Divider => None,
    rows,
  );

/* the right-click menu: the editor's context menu (its classes, flip,
   dividers and key chips), fixed at the click */
let menu_view =
    (
      ~menu_close: Effect.t(unit),
      ~rows: list(menu_row),
      ~selected: int,
      (x: float, y: float),
    )
    : list(Node.t) => {
  let (_, nodes) =
    List.fold_map(rows, ~init=0, ~f=(i, r) =>
      switch (r) {
      | Item(label, keys, act) => (
          i + 1,
          div(
            ~attrs=[
              clss(
                ["named-menu-item"] @ (i == selected ? ["selected"] : []),
              ),
              Attr.on_click(_ =>
                Effect.Many([menu_close, focus_rows, act()])
              ),
            ],
            [text(label)]
            @ (
              switch (keys) {
              | Some(k) => [
                  span(~attrs=[clss(["menu-shortcut"])], [text(k)]),
                ]
              | None => []
              }
            ),
          ),
        )
      | Divider => (i, div(~attrs=[clss(["menu-divider"])], []))
      }
    );
  /* its height, for which way it opens: about 23px a row, 8 a divider */
  let height =
    List.fold(rows, ~init=0., ~f=(h, r) =>
      switch (r) {
      | Item(_) => h +. 23.
      | Divider => h +. 8.
      }
    );
  let dir =
    Util.Menu.direction_of(
      ~menu_height=height,
      ~menu_width=230.,
      Util.Menu.space_from(
        ~anchor_top=y,
        ~anchor_bot=y,
        ~anchor_left=x,
        ~anchor_right=x,
      ),
    );
  [
    div(
      ~attrs=[
        clss(["outline-menu-backdrop"]),
        /* the keys stay in the outline through the menu */
        Attr.on_mousedown(_ => Effect.Prevent_default),
        Attr.on_click(_ => menu_close),
        Attr.on_wheel(_ => menu_close),
        Attr.on_contextmenu(_ =>
          Effect.Many([Effect.Prevent_default, menu_close])
        ),
      ],
      [],
    ),
    div(
      ~attrs=[
        clss([
          "context-menu",
          "outline-menu",
          ContextMenu.direction_class(dir),
        ]),
        Attr.create(
          "style",
          Printf.sprintf("position: fixed; left: %.0fpx; top: %.0fpx;", x, y),
        ),
        Attr.on_mousedown(_ => Effect.Prevent_default),
      ],
      [
        div(
          ~attrs=[clss(["group"])],
          [div(~attrs=[clss(["contents"])], nodes)],
        ),
      ],
    ),
  ];
};

/* how the outline takes a key: it acts (nothing else sees the key), or
   leaves it to the field it was typed in, or to the page */
type verdict =
  | Act(Effect.t(unit))
  | Own(Effect.t(unit))
  | Pass(Effect.t(unit));

/* text mode's lines and caret, as the keys find them: the caret's line
   drawn elsewhere if its own vanished, with nothing typed carried over */
let text_lines =
    (~on: handlers, ~visible: array(visible_row), t: E.t)
    : option((array(E.entry), int, E.t)) => {
  let lines = E.lines(~text=Some(t), visible);
  Option.map(
    ~f=
      at => {
        let line = E.line_of(lines[at]);
        (
          lines,
          at,
          E.same_line(t.line, line)
            ? t
            : {
              ...E.at(line, ~col=t.col),
              seq: t.seq,
            },
        );
      },
    E.find(~last=?on.text.last(), lines, t.line),
  );
};

/* the outline's keys: arrows move and fold, Page keys move a screenful,
   Enter shows, Space opens as a cell; Alt with arrows moves rows and
   zooms; ⌥F folds; ⌘D duplicates, ⌘⌫ deletes; Esc (or Alt+O) returns;
   ⌘Enter, F2 type names (text mode). Each on its exact modifiers, ⌘ being
   Ctrl off the Mac (E.press_of) */
let keys =
    (~props: props, ~on: handlers, ~visible: array(visible_row), evt)
    : Effect.t(unit) => {
  let n = Array.length(visible);
  let idx =
    Option.bind(on.get_cursor(), ~f=p =>
      Array.findi(visible, ~f=(_, r) => r.r_path == p) |> Option.map(~f=fst)
    )
    |> Option.value(~default=-1);
  let target = (i): option(OutlineTree.path) =>
    i < 0 || n == 0 ? None : Some(visible[min(i, n - 1)].r_path);
  let go = i => on.set_cursor(target(i));
  let cur = idx >= 0 ? Some(visible[idx]) : None;
  /* mid-composition (an IME's, a dead key's) the field has the key */
  let composing =
    Js_of_ocaml.Js.Optdef.case(
      Js_of_ocaml.Js.Unsafe.coerce(evt)##.isComposing,
      () => false,
      Js_of_ocaml.Js.to_bool,
    );
  let press = E.press_of(~composing, Util.Key.mk(KeyDown, evt));
  let key = press.key;
  let (bare, cmd, alt) = (
    E.only(press),
    E.only(~meta=true, press),
    E.only(~alt=true, press),
  );
  let is_field = el =>
    Js_of_ocaml.Js.to_bool(
      el##.classList##contains(Js_of_ocaml.Js.string("outline-edit-input")),
    );
  let target = Js_of_ocaml.Js.Unsafe.coerce(evt)##.target;
  let rows = Js_of_ocaml.Js.Unsafe.coerce(evt)##.currentTarget;
  /* text selected in the list (a refusal's), the field lacking the keys */
  let list_selection = () =>
    !is_field(target) && Util.JsUtil.selection_within(rows);
  let id_of = (r: visible_row) => r.r_node.o_id;
  /* what the ops act on: a run of one's row, its test */
  let item_of = (r: visible_row) => OutlineTree.item_of(r.r_node);
  let is_module = (r: visible_row) => r.r_node.o_kind == OutlineTree.KModule;
  /* the context menu at a row, as the editor opens its own */
  let open_menu = (r: visible_row) => {
    let at: option(E.menu_at) =
      switch (id_of(r), r.r_node.o_kind) {
      | (_, KTrail) => None
      | (Some(id), k) => Some(E.On_item(id, k))
      | (None, KTests) => run_menu(r.r_node, ~expanded=r.r_expanded)
      | (None, _) => None
      };
    Option.map(
      ~f=
        at => {
          let (x, y) =
            Option.value(
              Util.JsUtil.outline_cursor_anchor(),
              ~default=(0., 0.),
            );
          on.menu_open(at, x, y);
        },
      at,
    );
  };
  let nav_key = () =>
    switch (E.structural(press), key, cur) {
    | (Some(Item(o)), _, Some(r)) =>
      Option.map(~f=id => on.def_op(o, id), item_of(r))
    | (Some(Item(_) | Menu), _, None) => None
    /* ⌥F folds, as the editor's Fold does */
    | (Some(Fold), _, _) =>
      Some(
        switch (cur) {
        | Some(r) when !List.is_empty(r.r_node.o_children) =>
          on.toggle_collapse(r.r_path)
        | _ => Effect.Ignore
        },
      )
    | (Some(Menu), _, Some(r)) => open_menu(r)
    | (Some(Leave), _, _)
    | (None, "Escape", _) => Some(on.leave)
    | (None, "ArrowRight", Some(r)) when alt && is_module(r) =>
      Option.map(~f=on.zoom_in, id_of(r))
    /* out of the slide's top: the level above, if any */
    | (None, "ArrowLeft", _)
        when
          alt
          && List.is_empty(props.header.h_trail)
          && Poly.(props.header.h_level != Plain) =>
      Some(on.go_above(true))
    | (None, "ArrowLeft", _) when alt => Some(on.zoom_out)
    /* the cursor moves only once the delete lands (DefOp); text mode's
       Delete is a character's */
    | (None, "Delete", Some(r)) when bare =>
      Option.map(~f=id => on.def_op(Delete, id), item_of(r))
    | (None, _, _) when !bare => None
    | (None, "ArrowDown", _) =>
      Some(idx + 1 < n ? go(idx + 1) : Effect.Ignore)
    | (None, "ArrowUp", _) => Some(idx >= 0 ? go(idx - 1) : Effect.Ignore)
    | (None, "Home", _) => Some(go(-1))
    | (None, "End", _) => Some(go(n - 1))
    | (None, "PageDown", _) =>
      Some(go(min(n - 1, idx + Util.JsUtil.outline_page_rows())))
    | (None, "PageUp", _) =>
      Some(
        go(idx > 0 ? max(0, idx - Util.JsUtil.outline_page_rows()) : (-1)),
      )
    | (None, "ArrowRight", None) => Some(go(0))
    | (None, "ArrowRight", Some(r)) =>
      Some(
        List.is_empty(r.r_node.o_children)
          ? Effect.Ignore
          : r.r_expanded ? go(idx + 1) : on.toggle_collapse(r.r_path),
      )
    | (None, "ArrowLeft", Some(r)) =>
      Some(
        r.r_expanded
          ? on.toggle_collapse(r.r_path) : on.set_cursor(r.r_parent),
      )
    | (None, "Enter", None) =>
      Some(
        props.header.h_open > 0
          ? on.show_whole(true)
          : props.header.h_parked > 0 ? on.show_whole(false) : Effect.Ignore,
      )
    | (None, "Enter", Some(r)) =>
      Some(
        switch (id_of(r)) {
        | Some(id) => show(props, on, id)
        | None => on.toggle_collapse(r.r_path)
        },
      )
    | (None, " ", Some(r)) =>
      Some(
        switch (open_close(props, on, r.r_node)) {
        | Some(act) => act()
        | None => Effect.Ignore
        },
      )
    | (None, _, _) => None
    };
  /* the level above navigates only: no menus, opens, moves or deletes,
     nothing above it, and ⌥→ from any row goes back into the slide */
  let above_key = () =>
    switch (E.structural(press), key) {
    | (Some(Item(_) | Menu), _)
    | (None, " " | "Backspace" | "Delete") => Some(Effect.Ignore)
    | (None, "ArrowLeft") when alt => Some(Effect.Ignore)
    | (None, "ArrowRight") when alt => Some(on.go_above(false))
    | _ => None
    };
  let row_key = () =>
    switch (above_shown(props) ? above_key() : None) {
    | Some(_) as eff => eff
    | None => nav_key()
    };
  /* text mode: the outline as a text area of names (OutlineEdit) */
  let text_key = (t: E.t): verdict =>
    switch (t.line, t.fresh, text_lines(~on, ~visible, t)) {
    /* a new line whose definition isn't in yet: its keys wait for it */
    | (New(a, p), None, _) when !composing =>
      OutlineFollow.hold(E.new_key(a, p), evt);
      Act(Effect.Ignore);
    | (_, _, None) => Pass(Effect.Ignore)
    | (_, _, Some((lines, at, t'))) =>
      /* a key (not a modifier) ends a selection in the list: the field
         takes the keys back, this one first */
      let modifier =
        List.mem(
          ["Shift", "Alt", "Meta", "Control", "CapsLock"],
          key,
          ~equal=Poly.equal,
        );
      let field =
        if (!modifier && list_selection()) {
          Util.JsUtil.clear_page_selection();
          switch (
            Js_of_ocaml.Js.Opt.to_option(
              rows##querySelector(
                Js_of_ocaml.Js.string(".outline-edit-input"),
              ),
            )
          ) {
          | Some(f) =>
            focus_without_scroll(f);
            f;
          | None => target
          };
        } else {
          target;
        };
      let in_field = is_field(field);
      let (start, stop): (int, int) =
        in_field
          ? (field##.selectionStart, field##.selectionEnd) : (t'.col, t'.col);
      let outcome =
        E.decide(
          ~lines,
          ~at,
          ~t=t',
          ~caret={
            in_field,
            c_col: start,
            c_sel: start != stop,
          },
          ~blank=props.blank,
          ~page=Util.JsUtil.outline_page_rows,
          ~live=?props.live,
          press,
        );
      let entry_of = (line: E.line) =>
        switch (line) {
        | New(a, p) => Some(E.Of_new(a, p))
        | Row(_) =>
          Array.find(lines, ~f=e => E.same_line(E.line_of(e), line))
        };
      /* the caret's line, where its own vanished, takes its place */
      let relocated =
        phys_equal(t', t) ? Effect.Ignore : on.text.set(Some(t'));
      /* any key but ↑↓ forgets the column they aim for */
      let forget =
        Option.is_none(t'.col_target)
          ? Effect.Ignore
          : on.text.set(
              Some({
                ...t',
                col_target: None,
              }),
            );
      let go = (~discard=false, line, col, target) =>
        Effect.Many([
          focus_rows,
          follow(entry_of(line)),
          on.text.go(~discard, line, col, target),
        ]);
      switch (outcome) {
      /* what the field types arrives as input */
      | Field => Own(Effect.Many([relocated, forget]))
      | Page =>
        Pass(
          List.mem(
            ["Shift", "Alt", "Meta", "Control", "CapsLock"],
            key,
            ~equal=Poly.equal,
          )
            ? Effect.Ignore : Effect.Many([relocated, forget, focus_rows]),
        )
      | Swallow => Act(Effect.Many([relocated, forget]))
      | Flash => Act(Effect.Many([relocated, forget, on.text.flash]))
      | Go(line, col, target) =>
        Act(Effect.Many([relocated, go(line, col, target)]))
      | Place(col) =>
        Act(
          on.text.set(
            ~placed=true,
            Some({
              ...t',
              col,
              col_target: None,
            }),
          ),
        )
      | Edit(text, col) =>
        Act(
          on.text.set(
            ~placed=true,
            Some(
              rechecked(
                ~check=props.check,
                {
                  ...t',
                  pending: Some(text),
                  col,
                  col_target: None,
                },
              ),
            ),
          ),
        )
      | Revert =>
        let saved =
          switch (lines[at]) {
          | Of_row(r) => E.units(r.r_name)
          | Of_new(_) => 0
          };
        Act(
          on.text.set(
            ~placed=true,
            Some({
              ...t',
              pending: None,
              error: None,
              col: saved,
              col_target: None,
            }),
          ),
        );
      | Save(after) =>
        Act(Effect.Many([relocated, focus_rows, on.text.save(after)]))
      | NewTest(op, id)
      | Op(op, id) =>
        Act(Effect.Many([relocated, focus_rows, on.text.op(op, id)]))
      | Remove(id, to_) =>
        Act(
          Effect.Many([
            relocated,
            switch (to_) {
            | Some((line, col)) => go(~discard=true, line, col, None)
            | None => Effect.Many([focus_rows, on.text.abandon()])
            },
            on.def_op(Delete, id),
          ]),
        )
      | Fold(path) =>
        Act(Effect.Many([relocated, forget, on.toggle_collapse(path)]))
      | Menu =>
        Act(
          switch (lines[at]) {
          | Of_row(r) => Option.value(open_menu(r), ~default=Effect.Ignore)
          | Of_new(_) => Effect.Ignore
          },
        )
      | Exit => Act(Effect.Many([relocated, on.text.save(Leave), on.leave]))
      | Type(edit) =>
        Act(Effect.Many([relocated, forget, on.text.type_(edit)]))
      | Paste => Act(Effect.Many([relocated, forget, on.text.paste()]))
      | Copy(s, cut) =>
        Act(
          Effect.Many([
            relocated,
            forget,
            Util.JsUtil.write_clipboard(s),
            cut ? on.text.type_(Cut) : Effect.Ignore,
          ]),
        )
      | Rekind(kw) =>
        Act(Effect.Many([relocated, forget, on.text.rekind(kw)]))
      | Shift(line) =>
        Act(Effect.Many([relocated, forget, on.text.shift(line)]))
      | Drop(d, Some((line, col))) =>
        /* the line it's on, before the caret leaves it */
        let drop = on.text.discard(d);
        Act(
          Effect.Many([relocated, drop, go(~discard=true, line, col, None)]),
        );
      /* the first line: row mode, which drops it */
      | Drop(_, None) =>
        Act(Effect.Many([relocated, focus_rows, on.text.abandon()]))
      /* the key goes on to the page, whose undo it is */
      | Undo(line, col) => Pass(go(~discard=true, line, col, None))
      };
    };
  /* text mode, on the cursor's row */
  let start = () =>
    switch (cur, n) {
    | (Some(r), _) => Act(start_text(~on, r))
    | (None, 0) => Pass(Effect.Ignore)
    | (None, _) => Act(start_text(~on, visible[0]))
    };
  /* a thunk: building a key's effect can move the cursor at once, so
     keys the menu takes must not build it */
  let act = (): verdict =>
    switch (on.text.get(), key) {
    /* the browser copies it */
    | (Some(_), "c" | "C") when cmd && list_selection() => Own(Effect.Ignore)
    | (Some(t), _) => text_key(t)
    | (None, "Enter") when cmd && !above_shown(props) => start()
    | (None, "F2") when bare && !above_shown(props) => start()
    | (None, _) =>
      switch (row_key()) {
      | Some(eff) => Act(eff)
      | None => Pass(Effect.Ignore)
      }
    };
  /* an open menu takes ↑↓, Enter and Esc; any other key closes it, then
     acts */
  let menu = on.get_menu();
  let menu_sel = on.get_menu_sel();
  let items =
    switch (menu) {
    | Some((at, _, _)) => menu_items(menu_rows(~on, at))
    | None => []
    };
  let n_items = List.length(items);
  switch (menu, key) {
  | (Some(_), "Escape") => stop(on.menu_close)
  | (Some(_), "ArrowDown") when n_items > 0 =>
    stop(on.menu_select((menu_sel + 1) mod n_items))
  | (Some(_), "ArrowUp") when n_items > 0 =>
    stop(on.menu_select((menu_sel + n_items - 1) mod n_items))
  | (Some(_), "Enter") =>
    switch (List.nth(items, menu_sel)) {
    | Some(item) => stop(Effect.Many([on.menu_close, focus_rows, item()]))
    | None => stop(on.menu_close)
    }
  | (Some(_), "Shift" | "Alt" | "Meta" | "Control") => Effect.Ignore
  | (Some(_), _) =>
    switch (act()) {
    | Act(eff) => stop(Effect.Many([on.menu_close, eff]))
    | Own(eff) => Effect.Many([Effect.Stop_propagation, on.menu_close, eff])
    | Pass(eff) => Effect.Many([on.menu_close, eff])
    }
  | (None, _) =>
    switch (act()) {
    | Act(eff) => stop(eff)
    | Own(eff) => Effect.Many([Effect.Stop_propagation, eff])
    | Pass(eff) => eff
    }
  };
};

/* the breadcrumb: the program, then each zoomed module. An ancestor
   crumb zooms out to it; the last one shows its level's whole */
let header_view =
    (~on: handlers, ~typing: bool, header: header): list(Node.t) => {
  /* no program crumb: the level above's crumb is the program (a world) */
  let crumbs =
    (
      String.equal(header.h_program, "")
        ? [] : [(Stdlib.Option.none, short_name(header.h_program))]
    )
    @ List.map(~f=((id, l)) => (Option.some(id), l), header.h_trail);
  let n = List.length(crumbs);
  let sep =
    span(~attrs=[clss(["outline-crumb-sep"])], [text({js|›|js})]);
  let crumb_nodes =
    List.concat(
      List.mapi(
        ~f=
          (i, (id, label)) => {
            let last = i == n - 1;
            let node =
              span(
                ~attrs=[
                  clss(
                    ["outline-crumb"] @ (last ? ["outline-crumb-here"] : []),
                  ),
                  Attr.title(
                    last
                      ? header.h_open > 0 ? "show all of it" : label
                      : "zoom out to " ++ label,
                  ),
                  Attr.on_click(_ =>
                    stop(
                      last
                        ? header.h_open > 0
                            ? on.show_whole(true) : Effect.Ignore
                        : on.zoom_to(id),
                    )
                  ),
                ],
                [text(label)],
              );
            i == 0 ? [node] : [sep, node];
          },
        crumbs,
      ),
    );
  /* a level above: its crumb leads, or at it its crumbs and chip are all */
  let level_nodes =
    List.mapi(
      ~f=
        (i, (label, title, go)) => {
          let here = go == Here ? ["outline-crumb-here"] : [];
          switch (level_alarm(header.h_level)) {
          /* the level's own crumb, alarmed: the pill */
          | Some(al) when i == 0 =>
            span(
              ~attrs=[
                clss(["outline-crumb", "outline-crumb-alarm"] @ here),
              ],
              [
                span(
                  ~attrs=[
                    clss(["outline-alarm-go"]),
                    Attr.title(al.al_why),
                    Attr.on_click(_ => stop(level_effect(on, go))),
                  ],
                  [text({js|⚠ |js} ++ label)],
                ),
                span(
                  ~attrs=[
                    clss(["outline-alarm-act"]),
                    Attr.title(al.al_act_title),
                    Attr.on_click(_ => stop(level_effect(on, Chip))),
                  ],
                  [text(al.al_act)],
                ),
              ],
            )
          | Some(_)
          | None =>
            span(
              ~attrs=[
                clss(["outline-crumb"] @ here),
                Attr.title(title),
                Attr.on_click(_ => stop(level_effect(on, go))),
              ],
              [text(label)],
            )
          };
        },
      level_crumbs(header.h_level),
    );
  let chip =
    switch (level_chip(header.h_level)) {
    | Some((label, title)) => [
        span(
          ~attrs=[
            clss(["outline-crumb-chip"]),
            Attr.title(title),
            Attr.on_click(_ => stop(level_effect(on, Chip))),
          ],
          [text(label)],
        ),
      ]
    | None => []
    };
  let crumb_nodes =
    switch (header.h_level) {
    | Plain => crumb_nodes
    | InSlide(_) =>
      List.concat_map(~f=c => [c, sep], level_nodes) @ crumb_nodes
    | Enclosing(_) =>
      List.concat(
        List.mapi(~f=(i, c) => i == 0 ? [c] : [sep, c], level_nodes),
      )
      @ chip
    };
  let tail =
    header.h_open > 0
      ? [
        sep,
        span(
          ~attrs=[clss(["outline-crumb-count"])],
          [text(string_of_int(header.h_open) ++ " open")],
        ),
        span(
          ~attrs=[
            clss(["outline-crumb-btn"]),
            Attr.title("close these cells"),
            Attr.on_click(_ => stop(on.discard)),
          ],
          [text({js|×|js})],
        ),
      ]
      : header.h_parked > 0
          ? [
            span(
              ~attrs=[
                clss(["outline-crumb-chip"]),
                Attr.title("back to the cells"),
                Attr.on_click(_ => stop(on.show_whole(false))),
              ],
              [
                text(
                  {js|↩ |js} ++ string_of_int(header.h_parked) ++ " open",
                ),
              ],
            ),
          ]
          : [];
  let mac = Util.Os.is_mac^;
  [
    /* text mode, said quietly: a pencil for the menu glyph, taking no
       room from the crumbs; its keys on hover */
    typing
      ? span(
          ~attrs=[
            clss(["outline-menu-glyph", "outline-mode-glyph"]),
            Attr.title(
              mac
                ? {js|Enter new below · Tab / ⇧Tab into / out of a module · ⌥F fold · ⌥↑↓ move · ⌘D duplicate · ⌘⌫ delete · Esc done|js}
                : {js|Enter new below · Tab / Shift+Tab into / out of a module · Alt+F fold · Alt+↑↓ move · Ctrl+D duplicate · Ctrl+Backspace delete · Esc done|js},
            ),
          ],
          [text({js|✎|js})],
        )
      : span(~attrs=[clss(["outline-menu-glyph"])], [text({js|☰|js})]),
    span(~attrs=[clss(["outline-word"])], [text("outline")]),
    span(~attrs=[clss(["outline-crumbs"])], crumb_nodes @ tail),
  ];
};

/* the rows on screen under [root_path], in order: the keyboard's list.
   [folded]: a branch's rows hidden; [skip]: a row standing aside (for a
   new definition's line); [relabel]: a row's label as shown */
let visible_rows =
    (
      ~folded: (OutlineTree.path, OutlineTree.node) => bool,
      ~skip: option(Language.Id.t)=None,
      ~relabel: OutlineTree.node => OutlineTree.node=n => n,
      ~root_path: OutlineTree.path=[],
      roots: list(OutlineTree.node),
    )
    : array(visible_row) => {
  let rec walk = (parent, prefix, ns: list(OutlineTree.node)) =>
    List.concat_map(
      ~f=
        ((n: OutlineTree.node, seg)) =>
          /* a bare statement (`e;`) is no definition: no row */
          Option.is_some(n.o_id) && n.o_id == skip || n.o_kind == KStmt
            ? []
            : {
              let path = prefix @ [seg];
              let expanded =
                !List.is_empty(n.o_children) && !folded(path, n);
              [
                {
                  r_path: path,
                  r_node: relabel(n),
                  r_name: n.o_label,
                  r_parent: parent,
                  r_expanded: expanded,
                },
              ]
              @ (expanded ? walk(Some(path), path, n.o_children) : []);
            },
      OutlineTree.segs(ns),
    );
  Array.of_list(walk(None, root_path, roots));
};

let view = (~props: props, ~on: handlers, outline: OutlineTree.t): Node.t => {
  /* zoomed, the module's members are the top level; collapse paths
     stay rooted at the program */
  let (roots, root_path) =
    switch (props.zoom_root) {
    | Some(m) =>
      switch (
        OutlineTree.node_of(m, outline),
        OutlineTree.label_path(m, outline),
      ) {
      | (Some(n), Some(path)) => (n.o_children, path)
      | _ => (OutlineTree.rows(outline), [])
      }
    | None => (OutlineTree.rows(outline), [])
    };
  /* a new member typed first or last inside a module shows it open */
  let opened =
    switch (on.text.current) {
    | Some({line: New(a, First | Last), _}) => Some(a)
    | _ => None
    };
  let visible =
    visible_rows(
      ~folded=
        (path, n) =>
          props.folded(path, n)
          && (Option.is_none(opened) || !Poly.equal(n.o_id, opened)),
      ~skip=fresh_id(on),
      ~relabel=live_label(props),
      ~root_path,
      roots,
    );
  /* text mode, where its caret is drawn */
  let tm =
    switch (on.text.current) {
    | Some(t) when props.stack_controls =>
      Option.map(
        ~f=
          ((lines, at, t')) => {
            if (!phys_equal(t', t)) {
              on.text.relocate(t');
            };
            on.text.note(at);
            {
              d_lines: lines,
              d_at: at,
              d_text: t',
            };
          },
        text_lines(~on, ~visible, t),
      )
    | _ => None
    };
  /* the level above has no stack, but its keys and its crumbs back */
  let keyed = keyed(props);
  create(
    "details",
    ~attrs=
      [Attr.id("outline-sidebar"), Attr.create("open", "")]
      @ (props.arrows ? [] : [clss(["no-arrows"])]),
    [
      create(
        "summary",
        ~attrs=
          [
            clss(
              ["outline-title"]
              @ (
                Option.is_none(tm) && Option.is_none(props.cursor)
                  ? ["outline-cursor"] : []
              ),
            ),
          ]
          @ (
            keyed
              ? [
                Attr.on_mousedown(_ =>
                  Option.is_none(tm)
                    ? take_cursor(on, None) : Effect.Prevent_default
                ),
              ]
              : []
          ),
        keyed
          ? header_view(~on, ~typing=Option.is_some(tm), props.header)
          : [text({js|☰ outline|js})],
      ),
      div(~attrs=[clss(["outline-resize"]), ...resize_attrs], []),
      div(
        ~attrs=
          [
            clss(
              ["outline-body"] @ (Option.is_none(tm) ? [] : ["text-mode"]),
            ),
          ]
          @ (
            keyed
              ? [
                Attr.tabindex(0),
                Attr.on_keydown(keys(~props, ~on, ~visible)),
                Attr.on_focus(evt =>
                  within_rows(evt)
                    ? Effect.Stop_propagation
                    : Effect.Many([Effect.Stop_propagation, on.focused])
                ),
                /* leaving the outline saves a name being typed */
                Attr.on_blur(evt =>
                  switch (on.text.get()) {
                  | Some(_) when leaving(evt) =>
                    Effect.Many([
                      Effect.Stop_propagation,
                      on.text.save(Leave),
                    ])
                  | _ => Effect.Stop_propagation
                  }
                ),
                /* in text mode a click on the list's background (not
                   its scrollbar) leaves the keys where they are */
                Attr.on_mousedown(evt => {
                  let e = Js_of_ocaml.Js.Unsafe.coerce(evt);
                  Option.is_some(on.text.get())
                  && phys_equal(e##.target, e##.currentTarget)
                  &&
                  e##.offsetX <
                  e##.currentTarget##.clientWidth
                    ? Effect.Prevent_default : Effect.Ignore;
                }),
              ]
              : []
          ),
        (
          List.is_empty(roots)
            ? [
              div(
                ~attrs=[clss(["outline-empty"])],
                [text("no definitions")],
              ),
            ]
            : rows_view(~props, ~on, ~tm, ~path=root_path, roots)
        )
        @ level_rows_view(~on, props.header.h_level),
      ),
    ]
    @ (
      switch (props.menu) {
      | Some((at, x, y)) when props.stack_controls =>
        menu_view(
          ~menu_close=on.menu_close,
          ~rows=menu_rows(~on, at),
          ~selected=props.menu_sel,
          (x, y),
        )
      | _ => []
      }
    ),
  );
};
