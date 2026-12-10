/* Bonsai components: an alarm, an effect run on startup, and an element
   size observer. */

module Alarm: {
  module Action: {
    [@deriving sexp]
    type t =
      | SetAlarm(Core.Time_ns.Alternate_sexp.t)
      | SnoozeAlarm(Core.Time_ns.Alternate_sexp.t)
      | UnsetAlarm;
  };
  let alarm:
    Bonsai.Computation.t(
      (Core.Time_ns.Alternate_sexp.t, Action.t => Bonsai.Effect.t(unit)),
    );
  let listen:
    (
      Bonsai.Value.t((Core.Time_ns.t, Action.t => Bonsai.Effect.t(unit))),
      ~event: Bonsai.Value.t(Bonsai.Effect.t(unit))
    ) =>
    Bonsai.Computation.t(unit);
};
module OnStartup: {
  let on_startup:
    Bonsai.Value.t(Bonsai.Effect.t(unit)) => Bonsai.Computation.t(unit);
};
module SizeObserver: {
  module Size: {
    [@deriving sexp]
    type t = {
      width: float,
      height: float,
    };
    let equal: ('a, 'a) => bool;
  };
  let observer:
    (
      unit => Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element),
      ~default: Size.t
    ) =>
    Bonsai.Computation.t(Size.t);
};
