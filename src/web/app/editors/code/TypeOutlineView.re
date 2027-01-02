open Virtual_dom.Vdom;
open Language;
open Haz3lcore;
open Util;

type place =
  | Bar
  | Context(Id.t)
  | Probe(Id.t)
  | Scope({
      key: string,
      width: int,
      rows: int,
      budget: int,
      modules: bool,
      reveal: Id.Set.t,
    })
  | Panel(string, int, int)
  | Comparison(string, int, int, OutlineDifference.side, Typ.t);
type activate = (Ctx.t, Typ.t) => list(Attr.t);
type choices = {
  mutable folds: ValueOutline.folds,
  mutable selected: option((Ctx.t, Typ.t, choices)),
};
let fresh = () => {
  folds: ValueOutline.no_folds,
  selected: None,
};

/* Separate a probe's view, an entry's view and the sides of an error
   even if they point to exactly the same type. Nothing is serialized. */
let by_type: PhysMemo.t(Typ.t, ref(list((string, choices)))) =
  PhysMemo.create();
/* The switch belongs to this pair. Replacing either type drops it. */
let selected = Util.PhysMemo.create();
let comparison_open = (expected, actual) => {
  let right =
    Util.PhysMemo.find_or_add(
      selected,
      expected,
      ~compute=Util.PhysMemo.create,
    );
  Util.PhysMemo.find_or_add(right, actual, ~compute=() => ref(false));
};

let editor = ref("");
let in_editor = key =>
  if (!String.equal(editor^, key)) {
    PhysMemo.clear(by_type);
    PhysMemo.clear(selected);
    editor := key;
  };
let for_type = (original, key) => {
  let uses = PhysMemo.find_or_add(by_type, original, ~compute=() => ref([]));
  switch (List.Assoc.find(uses^, key, ~equal=String.equal)) {
  | Some(state) => state
  | None =>
    let state = fresh();
    uses := [(key, state), ...uses^];
    state;
  };
};

let dimensions = (globals: Globals.t, place) => {
  open Js_of_ocaml;
  let px: float =
    Js.Optdef.get(Js.Unsafe.get(Dom_html.window, "innerWidth"), _ => 1024.);
  let columns =
    Int.of_float(px /. Float.max(1., globals.live.font_metrics.col_width));
  let line = max(20, columns - 28);
  switch (place) {
  | Bar => ("cursor", line, 1)
  | Context(id) => (
      "context:" ++ Id.to_string(id),
      max(20, min(55, columns - 24)),
      5,
    )
  | Probe(id) => ("probe:" ++ Id.to_string(id), line, 8)
  | Comparison(key, width, rows, _, _)
  | Scope({ key, width, rows, _ })
  | Panel(key, width, rows) => (key, width, rows)
  };
};

let mk =
    (
      ~globals: Globals.t,
      ~settings,
      ~ctx,
      ~place,
      ~original,
      ~view_inline,
      ~view_seg,
      ty,
    ) => {
  let (key, width, rows) = dimensions(globals, place);
  let (compare, reveal, original) =
    switch (place) {
    | Comparison(_, _, _, side, root) => (true, side.reveal, root)
    | Scope({ reveal, _ }) => (false, reveal, original)
    | Bar
    | Context(_)
    | Probe(_)
    | Panel(_) => (false, Id.Set.empty, original)
    };
  let (modules, fit_rows) =
    switch (place) {
    | Scope({ modules, budget, _ }) => (modules, budget)
    /* Like a scope entry, a projector can open a full page from
       a single line. It starts with the same reading as the bar. */
    | Probe(_) => (false, 1)
    | Bar
    | Context(_)
    | Panel(_)
    | Comparison(_) => (false, rows)
    };
  let redraw = () => {
    switch (place) {
    | Probe(_) => incr(ProbeProj.Settings.version)
    | Bar
    | Context(_)
    | Scope(_)
    | Panel(_)
    | Comparison(_) => ()
    };
    globals.inject_global(Redraw);
  };
  let rec draw = (~close=?, state, ctx, ty) => {
    let change = (key, choice) => {
      switch (close, key, choice) {
      | (Some(close), "", ValueOutline.Open(false)) => close()
      | (Some(_) | None, _, _) =>
        state.folds = ValueOutline.change(state.folds, key, choice)
      };
      redraw();
    };
    let activate = (ctx, name) => {
      let opened =
        Option.exists(state.selected, ~f=((_, shown, _)) =>
          Typ.fast_equal(shown, name)
        );
      let toggle = () => {
        let next = fresh();
        next.folds = ValueOutline.change(next.folds, "", Open(true));
        state.selected = opened ? None : Some((ctx, name, next));
        Effect.Many([Effect.Stop_propagation, redraw()]);
      };
      [
        Attr.class_("definition-name"),
        Attr.create("role", "button"),
        Attr.tabindex(0),
        Attr.create("aria-expanded", Bool.to_string(opened)),
        Attr.create("aria-description", "Show or hide this definition"),
        Attr.on_pointerdown_js_of_ocaml(evt =>
          switch (Pointer.Event.button(evt)) {
          | Right => Effect.Ignore
          | Left
          | MiddleWheel
          | Back
          | Forward
          | Unknown(_) => Effect.Stop_propagation
          }
        ),
        Attr.on_double_click_js_of_ocaml(_ => Effect.Stop_propagation),
        Attr.on_click(_ => toggle()),
        Attr.on_keydown_js_of_ocaml(evt =>
          switch (Key.mk(KeyDown, evt)) {
          | {
              key: D("Enter" | " "),
              shift: Up,
              ctrl: Up,
              meta: Up,
              alt: Up,
              _,
            } =>
            Js_of_ocaml.Dom.preventDefault(evt);
            toggle();
          | _ => Effect.Ignore
          }
        ),
      ];
    };
    let view_inline = view_inline(~activate);
    let layout =
      OutlineType.make(~compare, ~modules, ~reveal, ~settings, ~ctx, ty)
      |> ValueOutline.layout(~width, ~rows, ~fit_rows, ~folds=state.folds);
    let main =
      switch (layout) {
      | Row("", Text(_, Some(t)) | Reference(_, _, Some(t)), "") =>
        view_inline(t)
      | Row(_, Summary(_, s), _) when Poly.(place == Bar) =>
        Node.span(
          ~attrs=[Attr.classes(["code", "compact-type"])],
          [Node.text(s)],
        )
      | Row(
          _,
          Text(_, _) | Segment(_) | Reference(_, _, _) | Summary(_, _) |
          Pretty(_, _, _) |
          More(_, _, _, _),
          _,
        )
      | Block(_) =>
        ValueOutlineView.mk(~change, ~view_inline, ~view_seg, layout)
      };
    switch (state.selected) {
    | None => main
    | Some((ctx, name, below)) =>
      Node.div(
        ~attrs=[Attr.class_("with-definition")],
        [main, draw(~close=() => state.selected = None, below, ctx, name)],
      )
    };
  };
  draw(for_type(original, key), ctx, ty);
};
