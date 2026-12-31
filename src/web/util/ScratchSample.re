/* A Scratch sample link identifies a bundled file, never an arbitrary URL.
   Only the names enter the editor bundle. The source loads on demand. */
open Util;
open Js_of_ocaml;

let bundled = lazy(String.split([%blob "../scratch-samples.txt"], ~on=' '));
let valid = name => {
  let basename =
    String.for_all(name, ~f=c =>
      Char.is_alphanum(c) || Char.equal(c, '-') || Char.equal(c, '_')
    );
  basename
  && !String.is_empty(name)
  && List.mem(
       Lazy.force(bundled),
       "www/" ++ name ++ ".hz",
       ~equal=String.equal,
     );
};

let requested = () =>
  switch (JsUtil.QueryParams.get_param("share")) {
  /* Existing compressed links and share= with a source fragment take precedence. */
  | Some(_) => None
  | None => JsUtil.QueryParams.get_param("sample")
  };

let loaded = ref(None);
let current = () =>
  switch (requested(), loaded^) {
  | (Some(name), Some((key, text))) when String.equal(name, key) =>
    Some((name, text))
  | _ => None
  };

/* Replace the startup spinner with a way back to the editor. Never put
   the response body or a user-supplied filename into markup. */
let unavailable = reason => {
  let doc = Dom_html.document;
  Js.Opt.iter(
    doc##getElementById(Js.string("container")),
    box => {
      box##.textContent :=
        Js.some(
          Js.string(
            "Could not open this Scratch sample (" ++ reason ++ "). ",
          ),
        );
      let link = Dom_html.createA(doc);
      link##.href := Js.string("./");
      link##.textContent := Js.some(Js.string("Open Hazel"));
      Dom.appendChild(box, link);
    },
  );
};

/* Large scenes can outlive the initial loading spinner. For links that
   contain their own source, offer a way to open the current sample without
   replacing any edits in the shared copy. */
let notice = ref(None);
let dismiss = () => {
  Option.iter(notice^, ~f=node =>
    Dom.removeChild(Dom_html.document##.body, node)
  );
  notice := None;
};
let opening = () =>
  switch (JsUtil.QueryParams.get_param("scene")) {
  | Some(name) when valid(name) =>
    let doc = Dom_html.document;
    let box = Dom_html.createDiv(doc);
    box##.className := Js.string("sample-progress");
    box##setAttribute(Js.string("role"), Js.string("status"));
    box##.textContent :=
      Js.some(Js.string("Preparing the interactive view… "));
    if (Option.is_some(JsUtil.QueryParams.get_param("share"))) {
      let link = Dom_html.createA(doc);
      link##.href := Js.string("./?sample=" ++ name ++ "&scene=" ++ name);
      link##.target := Js.string("_blank");
      link##setAttribute(Js.string("rel"), Js.string("noopener"));
      link##.textContent :=
        Js.some(Js.string("Open the current sample in a new tab"));
      Dom.appendChild(box, link);
    };
    notice := Some(box);
    Dom.appendChild(doc##.body, box);
    ignore(
      Dom_html.window##setTimeout(
        Js.wrap_callback(dismiss),
        Js.float(60000.),
      ),
    );
  | _ => ()
  };

let load_then = start => {
  let boot = () => {
    opening();
    start();
  };
  switch (requested()) {
  | None => boot()
  | Some(name) when !valid(name) => unavailable("unknown sample")
  | Some(name) =>
    let request = XmlHttpRequest.create();
    request##_open(
      Js.string("GET"),
      Js.string("./" ++ name ++ ".hz"),
      Js._true,
    );
    /* A static server may leave .hz untyped. Firefox otherwise tries XML. */
    request##overrideMimeType(Js.string("text/plain;charset=UTF-8"));
    request##setRequestHeader(
      Js.string("Cache-Control"),
      Js.string("no-cache"),
    );
    Js.Unsafe.set(request, "timeout", 30000);
    request##.onreadystatechange :=
      Js.wrap_callback(() =>
        switch (request##.readyState) {
        | DONE =>
          if (request##.status != 200) {
            unavailable(
              request##.status == 0
                ? "network error" : "HTTP " ++ Int.to_string(request##.status),
            );
          } else {
            let text =
              Js.Opt.get(request##.responseText, () => Js.string(""))
              |> Js.to_string;
            let mime =
              Js.Opt.get(
                request##getResponseHeader(Js.string("Content-Type")), () =>
                Js.string("")
              )
              |> Js.to_string;
            if (String.is_empty(text)
                || String.is_prefix(
                     String.lowercase(mime),
                     ~prefix="text/html",
                   )) {
              unavailable("expected Hazel source");
            } else {
              loaded := Some((name, text));
              boot();
            };
          }
        | _ => ()
        }
      );
    request##send(Js.null);
  };
};
