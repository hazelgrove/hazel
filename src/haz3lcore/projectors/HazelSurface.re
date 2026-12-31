open Language;
open Virtual_dom.Vdom;
module Js = Js_of_ocaml.Js;

module Input = {
  type t = {
    driver: string,
    protocol: int,
    view: HazelJitValue.view,
    snapshot: Exp.t,
    emit: string => unit,
  };
  let sexp_of_t = (input: t) => Sexp.Atom(input.driver);
  /* Like an ordinary DOM property, one surface per element, last wins. */
  let combine = (_, next) => next;
};

module State = {
  type t = {
    mutable input: Input.t,
    mutable mounted: bool,
    mutable instance: option(Js.Unsafe.any),
    mutable generation: int,
    mutable owner: int,
  };
};

let method_ = (instance, name, args): Js.Unsafe.any =>
  Js.Unsafe.meth_call(instance, name, args);
let text = s => Js.Unsafe.inject(Js.string(s));
let report = exn => prerr_endline("Hazel surface: " ++ Exn.to_string(exn));

let dispose = (state: State.t) => {
  state.owner = state.owner + 1;
  state.generation = state.generation + 1;
  Option.iter(
    state.instance,
    ~f=instance => {
      state.instance = None;
      try(ignore(method_(instance, "destroy", [||]))) {
      | exn => report(exn)
      };
    },
  );
};

let mount = (state: State.t, element) => {
  let factory = Js.Unsafe.get(Js.Unsafe.global, "hazelMountSurface");
  let owner = state.owner;
  let emit =
    Js.wrap_callback(value =>
      if (state.mounted
          && owner == state.owner
          && Option.is_some(state.instance)
          && String.equal(Js.to_string(Js.typeof(value)), "string")) {
        state.input.emit(Js.to_string(Js.Unsafe.coerce(value)));
      }
    );
  let instance =
    Js.Unsafe.fun_call(
      factory,
      [|
        Js.Unsafe.inject(element),
        text(state.input.driver),
        Js.Unsafe.inject(state.input.protocol),
        Js.Unsafe.inject(emit),
      |],
    );
  state.instance = Some(instance);
  instance;
};

/* The same compiled definition can come back on undo. Only this particular
   configuration may still deliver effects, even if the revision matches. */
let configure = (state: State.t, instance) => {
  state.generation = state.generation + 1;
  let generation = state.generation;
  let current = () => state.mounted && state.generation == generation;
  let deliver =
    Js.wrap_callback(batch =>
      if (current()) {
        ignore(method_(instance, "deliver", [|batch|]));
      }
    );
  let bindings =
    Js.wrap_callback(() =>
      current()
        ? method_(instance, "bindings", [||]) : Js.Unsafe.inject(Js.null)
    );
  Js.Unsafe.set(deliver, "bindings", bindings);
  switch (HazelJitValue.surface(state.input.view, Js.Unsafe.inject(deliver))) {
  | Error(why) => failwith(why)
  | Ok(respond) => ignore(method_(instance, "configure", [|respond|]))
  };
};

let sync = (state: State.t, element, ~reconfigure) =>
  try({
    let snapshot =
      Result.ok_or_failwith(
        HazelJitValue.surface_snapshot(state.input.snapshot),
      );
    ignore(
      method_(element, "removeAttribute", [|text("data-surface-error")|]),
    );
    let instance =
      switch (state.instance) {
      | Some(instance) => instance
      | None => mount(state, element)
      };
    if (reconfigure) {
      configure(state, instance);
    };
    ignore(method_(instance, "update", [|snapshot|]));
  }) {
  | exn =>
    dispose(state);
    report(exn);
    ignore(
      method_(
        element,
        "setAttribute",
        [|text("data-surface-error"), text("unavailable")|],
      ),
    );
  };

module Hook =
  Attr.Hooks.Make_js_of_ocaml({
    module Input = Input;
    module State = State;
    let init = (input, _) =>
      State.{
        input,
        mounted: false,
        instance: None,
        generation: 0,
        owner: 0,
      };
    /* An update can arrive between init and the scheduled frame. */
    let on_mount =
      `Schedule_animation_frame(
        (_, state: State.t, element) => {
          state.mounted = true;
          sync(state, element, ~reconfigure=true);
        },
      );
    let update =
        (
          ~old_input as old: Input.t,
          ~new_input as next: Input.t,
          state: State.t,
          element,
        ) => {
      state.input = next;
      if (state.mounted) {
        if (!String.equal(old.driver, next.driver)
            || old.protocol != next.protocol) {
          dispose(state);
        };
        let reconfigure =
          Option.is_none(state.instance)
          || HazelJitValue.revision(old.view)
          != HazelJitValue.revision(next.view);
        if (reconfigure || !Exp.fast_equal(old.snapshot, next.snapshot)) {
          sync(state, element, ~reconfigure);
        };
      };
    };
    let destroy = (_, state: State.t, _) => {
      state.mounted = false;
      dispose(state);
    };
  });

let attr = input => Attr.create_hook("hazel-surface", Hook.create(input));
