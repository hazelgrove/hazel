/* Delay loading the Three.js library until a compatible surface mounts.
   Never accept a script URL, global name or import path from a slide. */
open Js_of_ocaml;

let js = Js.Unsafe.inject;
let global = Js.Unsafe.global;
let text = s => js(Js.string(s));
let send = (f, value) =>
  ignore(Js.Unsafe.fun_call(f, [|value|]): Js.Unsafe.any);

/* Resolve from the page location, independent of any document base tag.
   Branch previews serve the same files at a different path prefix. */
let bundle_url = () => {
  let loc = Dom_html.window##.location;
  let path = Js.to_string(loc##.pathname);
  let dir =
    String.rsplit2(path, ~on='/') |> Option.value_map(~default="", ~f=fst);
  Js.string(Js.to_string(loc##.origin) ++ dir ++ "/three.js");
};

let install = (~on_mount, mount) => {
  let pending = ref(None);
  let reveal =
    lazy(
      Option.is_some(Util.JsUtil.QueryParams.get_param("scene"))
      || Option.is_some(Util.JsUtil.QueryParams.get_param("sample"))
    );
  let centered = ref(false);
  let factory = (three: Js.Unsafe.any) => {
    let orbit: Js.Unsafe.any = Js.Unsafe.get(three, "OrbitControls");
    js(
      Js.wrap_callback(
        (
          element: Js.Unsafe.any,
          emit: Js.Unsafe.any,
          bind_svg: Js.Unsafe.any,
          watch_frames: Js.Unsafe.any,
        ) => {
        on_mount();
        if (! centered^ && Lazy.force(reveal)) {
          centered := true;
          let options = Js.Unsafe.obj([|("block", text("center"))|]);
          ignore(
            Js.Unsafe.meth_call(element, "scrollIntoView", [|js(options)|]): Js.Unsafe.any,
          );
        };
        (
          mount(three, orbit, element, emit, bind_svg, watch_frames): Js.Unsafe.any
        );
      }),
    );
  };
  let promise: Js.Unsafe.any = Js.Unsafe.get(global, "Promise");
  let load = (resolve, reject) => {
    let doc = Dom_html.document;
    let script = Dom_html.createScript(doc);
    let fail = () => {
      pending := None;
      send(reject, text("Three.js failed to load"));
    };
    let listen = (key, finish) =>
      Js.Unsafe.set(
        script,
        key,
        Js.wrap_callback(_ => {
          Dom.removeChild(doc##.head, script);
          finish();
        }),
      );
    listen("onerror", fail);
    listen("onload", () => {
      let three: Js.Unsafe.any = Js.Unsafe.get(global, "HazelThree");
      if (Js.Unsafe.equals(three, Js.null)) {
        fail();
      } else {
        send(resolve, factory(three));
      };
    });
    script##.src := bundle_url();
    Dom.appendChild(doc##.head, script);
  };
  let request = (driver: Js.Unsafe.any, version: Js.Unsafe.any): Js.Unsafe.any =>
    if (!Js.Unsafe.strict_equals(driver, text("Three"))
        || !Js.Unsafe.strict_equals(version, js(1))) {
      Js.Unsafe.meth_call(
        promise,
        "reject",
        [|text("Unsupported surface driver or version")|],
      );
    } else {
      switch (pending^) {
      | Some(p) => p
      | None =>
        let p = Js.Unsafe.new_obj(promise, [|js(Js.wrap_callback(load))|]);
        pending := Some(p);
        p;
      };
    };
  Js.Unsafe.set(global, "hazelLoadSurface", Js.wrap_callback(request));
  /* Only this bundled sample is known to need Three. Overlap its download
     with parsing. A failed preload is retried by the normal mount path. */
  if (Option.equal(
        String.equal,
        Util.JsUtil.QueryParams.get_param("sample"),
        Some("tree"),
      )
      && Option.is_none(Util.JsUtil.QueryParams.get_param("share"))) {
    let preload = request(text("Three"), js(1));
    ignore(
      Js.Unsafe.meth_call(
        preload,
        "catch",
        [|js(Js.wrap_callback(_ => ()))|],
      ): Js.Unsafe.any,
    );
  };
};
