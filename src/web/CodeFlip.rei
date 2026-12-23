/* FLIP animations of code tokens across an edit. */
let slow_mo: ref(bool);
let dur: int => int;
type key =
  | Shard(Haz3lcore.Id.t, int)
  | GroutK(Haz3lcore.Id.t)
  | CommentK(Haz3lcore.Id.t);
type entry =
  | Elem(key)
  | Txt
  | Opaque;
let entries_of_segment: Haz3lcore.Segment.t => list(entry);
let find_meas:
  (Haz3lcore.Measured.t, key) => option(Haz3lcore.Measured.measurement);
let find_meas_end_aligned:
  (
    ~m_seg: Haz3lcore.Segment.t=?,
    ~other_seg: Haz3lcore.Segment.t=?,
    ~other: Haz3lcore.Measured.t,
    Haz3lcore.Measured.t,
    key
  ) =>
  option(Haz3lcore.Measured.measurement);
let pair:
  (list(entry), list(Js_of_ocaml.Js.t(Js_of_ocaml.Dom.node))) =>
  option(list((key, Js_of_ocaml.Js.t(Js_of_ocaml.Dom.node))));
let set_merge: ((list(Haz3lcore.Id.t), list(Haz3lcore.Id.t))) => unit;
let set_drag_enter: float => unit;
let set_emerge_src: list(Haz3lcore.Id.t) => unit;
let request_shake: list(Haz3lcore.Id.t) => unit;
let shake_insist: unit => unit;
let request: (~enters: bool=?, Haz3lcore.CachedSyntax.t) => unit;
let set_drag_offsets: list((key, (float, float))) => unit;
let adopt: list(Js_of_ocaml.Js.Unsafe.any) => unit;
let anchored_decos:
  unit =>
  list(
    (Haz3lcore.Id.t, option(int), Js_of_ocaml.Js.t(Js_of_ocaml.Dom.node)),
  );
let anchor_meas:
  (Haz3lcore.Measured.t, Haz3lcore.Id.t, option(int)) =>
  option(Haz3lcore.Measured.measurement);
let shake_dead_press:
  (
    ~segment: Haz3lcore.Segment.t=?,
    ~axis:
      [
        | `X
        | `Y
      ]
        =?,
    unit
  ) =>
  unit;
let set_scroll_bump:
  (~rows: int, ~near: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)) => unit;
let go:
  (~syntax: Haz3lcore.CachedSyntax.t, ~font_metrics: FontMetrics.t) => unit;
