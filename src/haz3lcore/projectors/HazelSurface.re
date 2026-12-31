open Language;
open Virtual_dom.Vdom;
module Js = Js_of_ocaml.Js;

module Input = {
  type t = {
    scope: HazelEvents.scope,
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
    mutable loading: bool,
    mutable stop_frames: option(unit => unit),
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
  state.input.scope.active = None;
  state.loading = false;
  Option.iter(state.stop_frames, ~f=stop => stop());
  state.stop_frames = None;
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

let mount = (state: State.t, element, factory) => {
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
  let watch_frames =
    Js.wrap_callback((node, draw) => {
      if (!state.mounted
          || owner != state.owner
          || Option.is_some(state.stop_frames)) {
        invalid_arg("inactive or duplicate surface frame subscription");
      };
      let (device, stop) = HazelFrames.watch(node, draw);
      state.stop_frames = Some(stop);
      device;
    });
  let instance =
    Js.Unsafe.fun_call(
      factory,
      [|
        Js.Unsafe.inject(element),
        Js.Unsafe.inject(emit),
        Js.Unsafe.inject(Js.wrap_callback(HazelSvg.bind)),
        Js.Unsafe.inject(watch_frames),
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
  | Ok(respond) =>
    ignore(method_(instance, "configure", [|respond|]));
    state.input.scope.active =
      Some({
        instance,
        respond,
      });
  };
};

let failed = (state, element, exn) => {
  dispose(state);
  report(exn);
  ignore(method_(element, "removeAttribute", [|text("data-ready")|]));
  ignore(
    method_(
      element,
      "setAttribute",
      [|text("data-surface-error"), text("unavailable")|],
    ),
  );
};

let sync = (state: State.t, element, ~reconfigure) => {
  let apply = (instance, ~configure_driver) => {
    let snapshot =
      Result.ok_or_failwith(
        HazelJitValue.surface_snapshot(state.input.snapshot),
      );
    if (configure_driver) {
      configure(state, instance);
    };
    ignore(method_(instance, "update", [|snapshot|]));
    if (configure_driver) {
      ignore(
        method_(element, "removeAttribute", [|text("data-surface-error")|]),
      );
      ignore(
        method_(element, "setAttribute", [|text("data-ready"), text("")|]),
      );
    };
  };
  try(
    switch (state.instance) {
    | Some(instance) => apply(instance, ~configure_driver=reconfigure)
    | None when state.loading => ()
    | None =>
      /* Import a driver once. If the owner survives, mount with the newest
         snapshot and definition, even if they changed during the import. */
      let owner = state.owner;
      let current = () => state.mounted && owner == state.owner;
      let ready =
        Js.wrap_callback(factory =>
          if (current()) {
            state.loading = false;
            try(
              apply(mount(state, element, factory), ~configure_driver=true)
            ) {
            | exn => failed(state, element, exn)
            };
          }
        );
      let reject =
        Js.wrap_callback(_ =>
          if (current()) {
            failed(state, element, Failure("surface driver unavailable"));
          }
        );
      state.loading = true;
      let promise =
        Js.Unsafe.fun_call(
          Js.Unsafe.get(Js.Unsafe.global, "hazelLoadSurface"),
          [|
            text(state.input.driver),
            Js.Unsafe.inject(state.input.protocol),
          |],
        );
      ignore(
        method_(
          promise,
          "then",
          [|Js.Unsafe.inject(ready), Js.Unsafe.inject(reject)|],
        ),
      );
    }
  ) {
  | exn => failed(state, element, exn)
  };
};

module Hook =
  Attr.Hooks.Make_js_of_ocaml({
    module Input = Input;
    module State = State;
    let init = (input, _) =>
      State.{
        input,
        mounted: false,
        loading: false,
        stop_frames: None,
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
      if (!phys_equal(old.scope, next.scope)) {
        next.scope.active = old.scope.active;
        old.scope.active = None;
      };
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
