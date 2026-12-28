open Js_of_ocaml;
type write = unit => unit;
type read = unit => write;
type watcher = list(Js.t(Dom_html.element)) => write;
let schedule: read => unit;
let watcher: watcher => int;
let watch: (int, Js.t(Dom_html.element)) => unit;
let unwatch: Js.t(Dom_html.element) => unit;
