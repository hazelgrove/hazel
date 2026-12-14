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

/* [url]'s text, or None; synchronous only off the main thread */
let get = (~sync=false, url: string, k: option(Js.t(Js.js_string)) => unit) => {
  let xhr = XmlHttpRequest.create();
  let finish = () =>
    k(xhr##.status == 200 ? Js.Opt.to_option(xhr##.responseText) : None);
  xhr##_open(Js.string("GET"), Js.string(url), Js.bool(!sync));
  if (!sync) {
    xhr##.onreadystatechange :=
      Js.wrap_callback(() =>
        if (Poly.equal(xhr##.readyState, XmlHttpRequest.DONE)) {
          finish();
        }
      );
  };
  xhr##send(Js.null);
  if (sync) {
    finish();
  };
};

/* why the library isn't installed, if it isn't: shown at the program
   level, since every program then reads as unbound `List` */
let failure: ref(option(string)) = ref(None);

let fail = (why: string) => {
  failure := Some(why);
  Js.Unsafe.global##.console##error(Js.string("stdlib: " ++ why));
};

/* the blob installed, decoded (a Marshal of Library.baked) */
let installed_blob: ref(option(string)) = ref(None);

/* the blob is base64: atob is fast in browsers and workers alike. A blob
   from another build (a cached one) is refused: Marshal would misread it */
let install = (b64: Js.t(Js.js_string)) => {
  let raw =
    timed("atob", () => Js.to_bytestring(Js.Unsafe.global##atob(b64)));
  if (String.equal(
        Stdlib.Digest.to_hex(Stdlib.Digest.string(raw)),
        StdlibStamp.blob,
      )) {
    let baked = timed("decode", () => Language.Library.decode(raw));
    timed("install", () => Language.Library.install_baked(baked));
    installed_blob := Some(raw);
  } else {
    fail(blob_file ++ " is from another build of the app");
  };
};

let missing = file => fail("could not load " ++ file);

/* for the worker, before it takes requests */
let load_sync = () =>
  get(~sync=true, blob_file, b64 =>
    switch (b64) {
    | Some(b64) => install(b64)
    | None => missing(blob_file)
    }
  );

/* installed, then [k] with the shipped source (None if it didn't load:
   only the library's document needs it, so that is no failure) */
let load = (k: option(string) => unit) => {
  let source = ref(None);
  let installed = ref(false);
  let ready = () =>
    switch (source^) {
    | Some(text) when installed^ => k(text)
    | _ => ()
    };
  get(
    blob_file,
    b64 => {
      switch (b64) {
      | Some(b64) => install(b64)
      | None => missing(blob_file)
      };
      installed := true;
      ready();
    },
  );
  get(
    source_file,
    text => {
      if (Option.is_none(text)) {
        Js.Unsafe.global##.console##error(
          Js.string("stdlib: could not load " ++ source_file),
        );
      };
      source := Some(Option.map(text, ~f=Js.to_string));
      ready();
    },
  );
};
