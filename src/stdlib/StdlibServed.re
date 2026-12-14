open Js_of_ocaml;

/* The baked library as files served beside the app (src/web/www): fetched
   once and cached apart from the code, rather than embedded in both
   bundles, so a bigger library doesn't make a first load compile more
   script. Node entry points use StdlibBaked. */

let blob_file = "stdlib.blob";
let source_file = "stdlib.hz";

/* each step timed as a performance measure, for the boot benchmark */
let timed = (name: string, f: unit => 'a): 'a => {
  let perf = Js.Unsafe.global##.performance;
  let start = "stdlib:" ++ name ++ ":start";
  perf##mark(Js.string(start)) |> ignore;
  let r = f();
  perf##measure(Js.string("stdlib:" ++ name), Js.string(start)) |> ignore;
  r;
};

/* [url]'s text, or None */
let get = (url: string, k: option(Js.t(Js.js_string)) => unit) => {
  let xhr = XmlHttpRequest.create();
  xhr##_open(Js.string("GET"), Js.string(url), Js._true);
  xhr##.onreadystatechange :=
    Js.wrap_callback(() =>
      if (Poly.equal(xhr##.readyState, XmlHttpRequest.DONE)) {
        k(xhr##.status == 200 ? Js.Opt.to_option(xhr##.responseText) : None);
      }
    );
  xhr##send(Js.null);
};

/* why the library isn't installed, if it isn't: shown at the program
   level, since every program then reads as unbound `List` */
let failure: ref(option(string)) = ref(None);

let fail = (why: string): unit => {
  failure := Some(why);
  Js.Unsafe.global##.console##error(Js.string("stdlib: " ++ why));
};

/* the blob is base64. A blob from another build (a cached one) is
   refused: Marshal would misread it. Installed, its decoded bytes (a
   Marshal of Library.baked), for the worker */
let install = (b64: Js.t(Js.js_string)): option(string) => {
  let raw =
    timed("atob", () => Js.to_bytestring(Js.Unsafe.global##atob(b64)));
  if (String.equal(
        Stdlib.Digest.to_hex(Stdlib.Digest.string(raw)),
        StdlibStamp.blob,
      )) {
    let baked = timed("decode", () => Language.Library.decode(raw));
    timed("install", () => Language.Library.install_baked(baked));
    Some(raw);
  } else {
    fail(blob_file ++ " is from another build of the app");
    None;
  };
};

let missing = (file: string): unit => fail("could not load " ++ file);

/* installed on this thread, then [k] with the shipped source ("" if it
   didn't load) and the installed blob's bytes (None if it wasn't). Only
   the main thread loads: the worker gets the library it installed
   (WorkerClient.install_library), so the code statics checked is the code
   that runs */
let load = (k: (string, option(string)) => unit) => {
  let source = ref(None);
  let installed = ref(None);
  let ready = () =>
    switch (source^, installed^) {
    | (Some(text), Some(raw)) => k(text, raw)
    | (None, _)
    | (_, None) => ()
    };
  get(
    blob_file,
    b64 => {
      installed :=
        Some(
          switch (b64) {
          | Some(b64) => install(b64)
          | None =>
            missing(blob_file);
            None;
          },
        );
      ready();
    },
  );
  get(
    source_file,
    text => {
      if (Option.is_none(text)) {
        missing(source_file);
      };
      source := Some(Option.value_map(text, ~default="", ~f=Js.to_string));
      ready();
    },
  );
};
