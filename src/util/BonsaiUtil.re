open Core;
/* The legacy Value/Computation ("proc") API, which jane street keeps
   supporting alongside the graph-passing [Bonsai.Cont] API. */
module Bonsai = Bonsai_web_proc.Bonsai;
open Bonsai;
open Bonsai.Let_syntax;

module Alarm = {
  module Action = {
    [@deriving sexp]
    type t =
      | SetAlarm(Time_ns.Alternate_sexp.t)
      | SnoozeAlarm(Time_ns.Alternate_sexp.t)
      | UnsetAlarm;
  };

  let alarm =
    state_machine(
      ~sexp_of_model=Time_ns.Alternate_sexp.sexp_of_t,
      ~sexp_of_action=Action.sexp_of_t,
      ~equal=Time_ns.equal,
      ~default_model=Time_ns.max_value_representable,
      ~apply_action=
        (_ctx, model, action) => {
          switch (action) {
          | SetAlarm(time) => time
          | SnoozeAlarm(time) => Time_ns.max(time, model)
          | UnsetAlarm => Time_ns.max_value_representable
          }
        },
      (),
    );

  let listen = (alarm, ~event) => {
    let%sub before_or_after = Clock.at(alarm |> Value.map(~f=fst));
    Edge.on_change(
      ~sexp_of_model=Clock.Before_or_after.sexp_of_t,
      ~equal=Clock.Before_or_after.equal,
      before_or_after,
      ~callback={
        open Clock.Before_or_after;
        let%map (_, inject) = alarm
        and event = event;
        fun
        | After => Effect.Many([inject(Action.UnsetAlarm), event])
        | Before => Effect.Ignore;
      },
    );
  };
};

module OnStartup = {
  let on_startup = (effect: Value.t(Effect.t(unit))) => {
    let%sub startup_completed = Bonsai.toggle'(~default_model=false, ());
    let%sub after_display = {
      switch%sub (startup_completed) {
      | { state: false, set_state, _ } =>
        let%arr effect = effect
        and set_state = set_state;
        Bonsai.Effect.Many([set_state(true), effect]);
      | { state: true, _ } => Bonsai.const(Ui_effect.Ignore)
      };
    };
    Edge.after_display(after_display);
  };
};
