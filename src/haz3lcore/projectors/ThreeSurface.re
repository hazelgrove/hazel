/* One device per mounted canvas. The program owns the scene description,
   the order of draws and the choice of which inputs require another frame. */
open Js_of_ocaml;
open ThreeBindings;

let js = U.inject;
let fn = f => js(Js.wrap_callback(f));
let nil = js(Js.null);
let missing = v => U.equals(v, Js.null);
let invoke = (v, k, args): U.any => U.meth_call(v, k, args);
let run = (f, args): U.any => U.fun_call(f, args);
let perform = (v, k, args) => ignore(invoke(v, k, args));
let children = v => Js.to_array(U.get(v, "children"));
let flag = (v, k) => U.strict_equals(get(v, k), Js._true);
let count = (v): int => U.get(v, "count");
let dispose = v =>
  if (!missing(v)) {
    perform(v, "dispose", [||]);
  };

/* Group children borrow their parent's material. Only the scene owns it. */
let rec clear = parent => {
  Array.iter(
    children(parent),
    ~f=child => {
      if (flag(child, "isGroup")) {
        clear(child);
      };
      if (flag(parent, "isScene")) {
        dispose(get(child, "material"));
      };
      dispose(get(child, "geometry"));
    },
  );
  perform(parent, "clear", [||]);
};

let validate = mesh => {
  let geometry = get(mesh, "geometry");
  let position = get(get(geometry, "attributes"), "position");
  let index = get(geometry, "index");
  if (missing(position) || missing(index)) {
    invalid_arg("Incomplete mesh");
  };
  /* Separately valid columns may have come from different batches. */
  let indices = get(index, "array");
  let size = count(position);
  for (i in 0 to count(index) - 1) {
    if (Float.(number(U.get(indices, i)) >= of_int(size))) {
      invalid_arg("Index outside mesh");
    };
  };
  let ids = get(get(geometry, "userData"), "targets");
  if (!missing(ids) && (U.get(ids, "length"): int) * 3 != count(index)) {
    invalid_arg("Expected a target per face");
  };
};

let layer = group => {
  let material = get(group, "material");
  let add = mesh => {
    if (Array.length(children(group)) >= 128
        || !U.strict_equals(get(mesh, "material"), material)) {
      invalid_arg("Invalid layer mesh");
    };
    validate(mesh);
    perform(group, "add", [|mesh|]);
  };
  let target =
    obj([|
      ("material", material),
      ("clear", fn(() => clear(group))),
      ("add", fn(add)),
    |]);
  let setter = fn(v => U.set(group, "visible", v));
  perform(
    get(js(U.global), "Object"),
    "defineProperty",
    [|target, string("visible"), obj([|("set", setter)|])|],
  );
  obj([|
    ("target", target),
    methods([|("clear", [||]), ("add", [|Handle("local_mesh")|])|]),
    fields([|("visible", Boolean)|]),
    reads([|("material", obj([|kind("flat")|]))|]),
  |]);
};

/* Outlets are confined to this mount. Only plain labels and the checked
   SVG patcher are available, with no lookup of arbitrary DOM properties. */
let outlets = (element, bind_svg, bindings) => {
  let nodes =
    invoke(element, "querySelectorAll", [|string("[data-outlet]")|]);
  for (i in 0 to (U.get(nodes, "length"): int) - 1) {
    let node: U.any = U.get(nodes, i);
    let name =
      Js.to_string(
        U.coerce(invoke(node, "getAttribute", [|string("data-outlet")|])),
      );
    let key = "Outlet." ++ name;
    if (String.is_empty(name)
        || String.length(name) > 128
        || !String.for_all(name, ~f=Char.is_alphanum)
        || !missing(get(bindings, key))) {
      invalid_arg("Invalid or duplicate surface outlet");
    };
    let grant =
      switch (Js.to_string(U.coerce(get(node, "localName")))) {
      | "b"
      | "span" =>
        obj([|
          ("target", node),
          fields([|("textContent", Text(_ => true))|]),
        |])
      | "svg" =>
        let valid =
          check(v =>
            !missing(v) && U.strict_equals(get(v, "c"), string("Node"))
          );
        obj([|
          ("target", obj([|("render", run(bind_svg, [|node|]))|])),
          ("methods", obj([|("render", js(Js.array([|valid|])))|])),
        |]);
      | _ => invalid_arg("Unsupported outlet")
      };
    U.set(bindings, key, grant);
  };
};

let mount = (three, orbit, element, emit, bind_svg, watch_frames) => {
  let canvas = invoke(element, "querySelector", [|string("canvas")|]);
  let camera: U.any = U.new_obj(get(three, "PerspectiveCamera"), [||]);
  let controls: U.any = U.new_obj(orbit, [|camera, canvas|]);
  let motion =
    invoke(
      U.global,
      "matchMedia",
      [|string("(prefers-reduced-motion: reduce)")|],
    );
  let scene = ref(nil);
  let renderer = ref(nil);
  let previous = ref(nil);
  let responder = ref(nil);
  let bindings =
    obj([|
      ("effectLimit", js(2048)),
      /* Only unpublished phases can replay. A Tick can stall while
         painting a transition after the camera has already advanced. */
      (
        "retryEvents",
        obj([|
          ("Build", js(Js._true)),
          ("Sync", js(Js._true)),
          ("Tick", js(Js._true)),
        |]),
      ),
      (
        "continuations",
        /* Sync draws the visible fan in batches, then aligns and paints. */
        obj([|("Build", js(6000)), ("Sync", js(20)), ("Tick", js(2))|]),
      ),
    |]);
  let install = entries =>
    Array.iter(entries, ~f=((k, v)) => U.set(bindings, k, v));
  let remove = k => U.delete(bindings, k);
  install(ThreeBindings.camera(camera, controls));
  install(overlays(three));
  outlets(element, bind_svg, bindings);
  let ask = (tag, payload) =>
    get(
      run(responder^, [|obj([|("c", string(tag)), ("v", payload)|])|]),
      "v",
    );
  let sample = contact =>
    ThreeRay.sample(
      three,
      camera,
      U.coerce(canvas),
      scene^,
      responder^,
      contact,
    );
  let init = (alpha, antialias, density) => {
    if (missing(renderer^)) {
      let options =
        obj([|
          ("canvas", canvas),
          ("alpha", alpha),
          ("antialias", antialias),
        |]);
      renderer := U.new_obj(get(three, "WebGLRenderer"), [|options|]);
    };
    let ratio =
      Float.(
        max(
          0.5,
          min(
            2.,
            min(
              number(get(js(U.global), "devicePixelRatio")),
              number(density),
            ),
          ),
        )
      );
    perform(renderer^, "setPixelRatio", [|js(ratio)|]);
  };
  let names = ref([]);
  let show = next => {
    if (missing(renderer^) || U.strict_equals(next, scene^)) {
      invalid_arg("Invalid scene");
    };
    let groups =
      Array.filter_map(
        children(next),
        ~f=child => {
          if (flag(child, "isMesh")) {
            validate(child);
          };
          if (flag(child, "isGroup")) {
            let name = Js.to_string(U.coerce(get(child, "name")));
            if (String.is_empty(name) || missing(get(child, "material"))) {
              invalid_arg("Incomplete group");
            };
            Some(("Group." ++ name, layer(child)));
          } else {
            None;
          };
        },
      );
    let keys = Array.to_list(Array.map(groups, ~f=fst));
    if (List.contains_dup(keys, ~compare=String.compare)) {
      invalid_arg("Duplicate group");
    };
    List.iter(names^, ~f=remove);
    if (!missing(scene^)) {
      clear(scene^);
    };
    names := keys;
    install(groups);
    scene := next;
  };
  let configure = (respond): unit => {
    responder := respond;
    let grants = imports(three);
    install(grants);
    U.set(
      bindings,
      "Display",
      obj([|
        ("target", obj([|("configure", fn(init)), ("show", fn(show))|])),
        methods([|
          ("configure", [|Boolean, Boolean, positive|]),
          ("show", [|Handle("scene")|]),
        |]),
        limits([|("configure", 1), ("show", 1)|]),
      |]),
    );
    Exn.protect(
      ~finally=
        () => {
          remove("Display");
          Array.iter(grants, ~f=((key, _)) => remove(key));
        },
      ~f=() => previous := ask("Build", previous^),
    );
  };
  let fit = () =>
    perform(
      renderer^,
      "setSize",
      [|
        get(canvas, "clientWidth"),
        get(canvas, "clientHeight"),
        js(Js._false),
      |],
    );
  let advance = seconds => perform(controls, "update", [|seconds|]);
  let render = () => perform(renderer^, "render", [|scene^, camera|]);
  let pick = (pointer, x, y) => {
    remove("Viewport");
    ignore(
      ask(
        "Sample",
        sample(obj([|("pointer", pointer), ("x", x), ("y", y)|])),
      ),
    );
  };
  let coord = bounded(2147483648.);
  let viewport =
    obj([|
      (
        "target",
        obj([|
          ("fit", fn(fit)),
          ("advance", fn(advance)),
          ("render", fn(render)),
          ("sample", fn(pick)),
        |]),
      ),
      methods([|
        ("fit", [||]),
        ("advance", [|unit_interval|]),
        ("render", [||]),
        ("sample", [|coord, coord, coord|]),
      |]),
      limits([|
        ("fit", 1),
        ("advance", 1),
        ("render", 1),
        ("sample", 1),
      |]),
    |]);
  let draw = (clock): unit => {
    U.set(clock, "reduced", get(motion, "matches"));
    U.set(bindings, "Viewport", viewport);
    Exn.protect(
      ~finally=() => remove("Viewport"),
      ~f=() => ignore(ask("Tick", clock)),
    );
  };
  let frames = run(watch_frames, [|canvas, fn(draw)|]);
  let change = [|string("change"), get(frames, "invalidate")|];
  perform(controls, "addEventListener", change);
  let deliver = batch => {
    Array.iter(Js.to_array(batch), ~f=effect =>
      if (has_type(effect, "function")) {
        ignore(run(effect, [||]));
      } else {
        switch (Js.to_string(U.coerce(get(effect, "method")))) {
        | "select" => ignore(run(emit, [|get(effect, "id")|]))
        | "requestDraw" => perform(frames, "request", [||])
        | _ => invalid_arg("Unknown surface effect")
        };
      }
    );
    perform(frames, "invalidate", [||]);
  };
  let update = snapshot => {
    let now = invoke(get(js(U.global), "performance"), "now", [||]);
    ignore(
      ask(
        "Sync",
        obj([|
          ("snapshot", snapshot),
          ("now", now),
          ("reduced", get(motion, "matches")),
        |]),
      ),
    );
    perform(frames, "restart", [||]);
  };
  let destroy = () => {
    perform(controls, "removeEventListener", change);
    dispose(controls);
    if (!missing(scene^)) {
      clear(scene^);
    };
    dispose(renderer^);
  };
  obj([|
    ("bindings", fn(() => bindings)),
    ("configure", fn(configure)),
    ("sample", fn(sample)),
    ("deliver", fn(deliver)),
    ("update", fn(update)),
    ("destroy", fn(destroy)),
  |]);
};
