/* Drag-to-refactor: the pointer session, its overlay, and its previews. */
/* The session's types are exported because three of its fields
   (last_z, last_term, down_at) are written but not read, or never
   mutated: hidden, they are unused-field errors in release */
type vec = {
  x: float,
  y: float,
};
type deco_step =
  | Shift(float, float)
  | Into(float, float)
  | Gone;
type rung = {
  kind: Haz3lcore.Action.refactor,
  label: string,
  at: Haz3lcore.Id.t,
  tgt: vec,
  scroll_rows: int,
  moved:
    list(
      (CodeFlip.key, Js_of_ocaml.Js.t(Js_of_ocaml.Dom.node), float, float),
    ),
  deco_delta: ((Haz3lcore.Id.t, option(int))) => option(deco_step),
  exits:
    list(
      (
        CodeFlip.key,
        Js_of_ocaml.Js.t(Js_of_ocaml.Dom.node),
        option((float, float)),
      ),
    ),
  enters: list((CodeFlip.key, string, string, vec, option(vec))),
  absorb_into: list((CodeFlip.key, vec)),
  emerge_src: list(Haz3lcore.Id.t),
  caret_delta: option((float, float)),
  piece_delta: option((float, float)),
  cand: Haz3lcore.RefactorDrag.DragCandidate.t,
  held: (Haz3lcore.Id.t, option(int)),
};
type cand = {
  kind: Haz3lcore.Action.refactor,
  label: string,
  cur: vec,
  mutable rungs: list(rung),
  mutable exhausted: bool,
};
type pending =
  | Idle
  | AwaitGoal(Util.Point.t, option(Haz3lcore.Zipper.t))
  | AwaitChange(option(Haz3lcore.Zipper.t), option(Language.Exp.t));
type session = {
  commit: list((Haz3lcore.Action.refactor, Haz3lcore.Id.t)) => unit,
  focus: Haz3lcore.Id.t => unit,
  click: unit => unit,
  pointer_id: int,
  readout: bool,
  ladders: bool,
  push: bool,
  show_labels: bool,
  show_tracks: bool,
  text_box: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element),
  mutable cands: list(cand),
  mutable winner: option(int),
  mutable u: float,
  mutable began: bool,
  mutable had_cands: bool,
  mutable segment: option(Haz3lcore.Segment.t),
  mutable pending,
  mutable last_z: option(Haz3lcore.Zipper.t),
  mutable last_term: option(Language.Exp.t),
  mutable down_at: vec,
  mutable extend: option(cand => option(rung)),
  mutable extending: bool,
  mutable grab_node: option(Js_of_ocaml.Js.t(Js_of_ocaml.Dom.node)),
  mutable grab_ids: option((Haz3lcore.Id.t, option(int))),
  mutable held: option(Haz3lcore.RefactorDrag.held),
  mutable local_give: list(Js_of_ocaml.Js.Unsafe.any),
  mutable local_give_g: vec,
  mutable listeners: list(Js_of_ocaml.Dom.event_listener_id),
  mutable scrub_anims: list((int, list(Js_of_ocaml.Js.Unsafe.any))),
  mutable scrub_active: option(int),
};
let active: unit => bool;
/* Not used anywhere at present */
let now_ms: unit => float;
let arm:
  (
    ~commit: list((Haz3lcore.Action.refactor, Haz3lcore.Id.t)) => unit,
    ~focus: Haz3lcore.Id.t => unit,
    ~click: unit => unit,
    ~pointer_id: int,
    ~readout: bool,
    ~ladders: bool,
    ~push: bool,
    ~show_labels: bool,
    ~show_tracks: bool,
    ~text_box: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element),
    ~client: (float, float),
    ~goal: Util.Point.t
  ) =>
  unit;
let hold: (~pointer_id: int, ~client: (float, float), unit => unit) => unit;
let install_touch_guard: unit => unit;
let sync:
  (
    ~settings: Language.CoreSettings.t,
    ~info_map: Language.Statics.Map.t,
    ~term: Language.Exp.t,
    ~measured: Haz3lcore.Measured.t,
    ~segment: Haz3lcore.Segment.t,
    ~shape_map: Haz3lcore.Id.Map.t(Util.ProjectorShape.t),
    ~font_metrics: FontMetrics.t,
    Haz3lcore.Zipper.t
  ) =>
  unit;
